test_that("A: price baskets hold physical quantities fixed as inside sales change", {
  fit <- reporting_fit()
  policy <- as_vertical_trade_fit(fit)
  hybrid <- simulate(fit, counterfactual(ownership = list(
    up = c(Prod2 = "U1"), down = c(Prod1 = "U1", Prod2 = "U1"))))
  tariff <- simulate(policy, counterfactual(tariff = list(up = .02)))
  quota <- simulate(policy, counterfactual(quota = list(down = c(.8, Inf, Inf, Inf))))
  invisible(capture.output(screen <- summary(hybrid, market = TRUE, revenue = FALSE)))
  expect_equal(screen[["Downstream HHI Change"]], as.integer(20000 * 15 * 20 / 65^2))
  qty <- calcQuantities(hybrid, FALSE)
  concentration <- function(q) 1e4 * sum((q/sum(q))^2)
  expect_equal(hhi(hybrid, FALSE, tier = "downstream"),
    concentration(c(sum(qty[1:2]), qty[3:4])))
  expect_equal(calcPriceDelta(hybrid, party = TRUE)$down,
    sum(qty[1:2] * stored_prices(hybrid, FALSE)$down[1:2]) /
    sum(qty[1:2] * stored_prices(fit)$down[1:2]) - 1)
  expect_lt(calcPriceDelta(hybrid, market = TRUE)$down, 0)
  expect_gt(calcPriceDelta(tariff, market = TRUE)$down, 0)
  expect_gt(calcPriceDelta(quota, market = TRUE)$down, 0)
  for (r in list(hybrid, tariff, quota)) {
    for (idx in c("paasche", "laspeyres")) {
      q <- calcQuantities(r, preMerger = idx == "laspeyres")
      invisible(capture.output(report <- summary(r, market = TRUE, index = idx)))
      for (tier in c("up", "down")) {
        old <- stored_prices(fit)[[tier]]
        new <- stored_prices(r, FALSE)[[tier]]
        ratio <- sum(q * new) / sum(q * old) - 1
        expect_equal(calcPriceDelta(r, market = TRUE, index = idx)[[tier]], ratio)
        expect_equal(calcPriceDelta(r, market = TRUE, levels = TRUE, index = idx)[[tier]],
          sum(q * (new - old)) / sum(q))
        expect_equal(report[[paste0(if (tier == "up") "Up" else "Down",
          " Price Change (%)")]], 100 * ratio)
      }
    }
  }
  exit <- simulate(fit, counterfactual(exit = 2L))
  expect_true(is.na(calcPriceDelta(exit)$down[2]))
  keep <- c(1,3,4)
  q <- calcQuantities(fit)[keep]
  expect_equal(calcPriceDelta(exit, market = TRUE, index = "laspeyres")$down,
    sum(q * stored_prices(exit, FALSE)$down[keep]) /
      sum(q * stored_prices(fit)$down[keep]) - 1)
})

test_that("A: checks detect stale transfers, retail prices and violated caps without solving", {
  fit <- reporting_fit()
  cases <- lapply(c("flat_vertical", "nested_bertrand", "second_score"), vertical_make_case)
  q <- simulate(as_vertical_trade_fit(fit),
    counterfactual(quota = list(down = c(.8, Inf, Inf, Inf))))
  testthat::local_mocked_bindings(.vertical_solver_attempt = function(...) {
    stop("unexpected equilibrium solve during diagnostics")
  }, .package = "vertical")
  expect_true(all(checkEquilibrium(fit)$status == "pass"))
  for (r in cases) {
    expect_true(all(antitrust::checkEquilibrium(r)$status == "pass"))
    r@up@pricePost[1] <- r@up@pricePost[1] + .2
    checks <- checkEquilibrium(r)
    expect_true(any(checks$status[checks$stage == "post"] == "fail"))
    expect_true(all(checks$status[checks$stage == "pre"] == "pass"))
  }
  expect_gt(vertical_policy_diagnostics(q)$down$shadow_value[1], 0)
  expect_true(all(checkEquilibrium(q)$status == "pass"))
  q@down@pricePost[1] <- q@down@pricePost[1] - .2
  checks <- checkEquilibrium(q)
  expect_true(any(checks$check == "capacity" & checks$status == "fail"))
  expect_true(any(checks$check == "complementarity" & checks$status == "fail"))
})

test_that("A: incomplete nests cannot silently select flat demand", {
  a <- vertical_case_args("nested_bertrand")
  for (n in list(c("a",NA,"b","b"), c("a","b"), c("a","b","b"," "))) {
    a$nests <- n
    expect_error(do.call(vertical.barg, a), "nest label")
    expect_error(calibrate("logit_nests", prices = a$pricesDown,
      shares = a$sharesDown, margins = a$marginsDown, ownerPre = a$ownerPreDown,
      nests = n, pricesUp = a$pricesUp, marginsUp = a$marginsUp,
      ownerPreUp = a$ownerPreUp), "nest label")
  }
})

test_that("A: nested inversion recovers portfolio gains, shares and inside volume response", {
  # The old flat inversion missed the observed shares on this archived market.
  x <- vertical_make_case("nested_bertrand")
  expect_equal(unname(calcShares(x)), unname(vertical_inputs()$shares_down), tolerance = 1e-7)
  fit <- nested_policy_fit()
  expect_equal(unname(fit@parameters$bargpowerPre), rep(.5, 4), tolerance = 1e-5)
  expect_equal(fit@parameters$down$alpha, -1/9.5, tolerance = 1e-5)
  for (pre in c(TRUE, FALSE)) {
    volume <- function(h) {
      if (pre) x@down@pricePre <- x@down@pricePre * exp(h) else
        x@down@pricePost <- x@down@pricePost * exp(h)
      log(sum(calcShares(x, pre)))
    }
    expect_equal(elast(x, pre, market = TRUE),
      (volume(1e-5) - volume(-1e-5)) / 2e-5, tolerance = 1e-6)
  }
})

test_that("A: a stationary cross-owned contract can violate bilateral participation", {
  fit <- vertical_calibrate("nested_bertrand")
  r <- simulate(as_vertical_trade_fit(fit), counterfactual(
    ownership = list(up = fit@model@up@ownerPre, down = c("U2","D1","D2","D2")),
    tariff = list(up = c(.08,.03,.06,.01), down = c(.03,.02,.04,0))))
  d <- checkEquilibrium(r)
  expect_true(any(d$stage == "post" & d$check == "participation" & d$status == "fail"))
})

test_that("A: auction reports use wholesale-adjusted win odds and comparable margin units", {
  a <- vertical_case_args("second_score")
  x <- vertical_make_case("second_score")
  expect_equal(calcDiagnostics(x)$downMargins,
    unname(100 * (1 - a$marginsDown / calcMargins(x)$down)))
  for (pre in c(TRUE, FALSE)) {
    q <- policy_quantities(x, retail = stored_prices(x, pre)$down,
      wholesale = stored_prices(x, pre)$up, preMerger = pre)
    expect_equal(unname(calcQuantities(x, pre)), unname(q))
    expect_equal(unname(calcRevenues(x, pre)), unname(q * stored_prices(x, pre)$down))
    for (tier in c("upstream", "downstream"))
      expect_equal(hhi(x, pre, tier = tier), as.vector(HHI(q / sum(q), owner = if (tier == "downstream") a$ownerPreDown else if (pre) a$ownerPreUp else a$ownerPostUp)))
  }
})

test_that("fitted auction summaries distinguish downstream currency from upstream percent", {
  fit <- vertical_calibrate("second_score")
  shock <- rep(-.01, 4)
  x <- simulate(fit, counterfactual(costs = list(up = shock, down = shock)))
  report <- capture.output(tab <- summary(x))
  expect_equal(tab$mcDeltaDown, unname(calcMC(x, FALSE)$down - calcMC(fit)$down))
  expect_equal(tab$mcDeltaUp, rep(-1, 4))
  expect_true(any(grepl("mcDeltaDown is in currency per unit", report)))
})
