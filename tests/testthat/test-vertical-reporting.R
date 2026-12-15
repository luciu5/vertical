# A: distinguish price changes from changes in total sales.
reporting_fit <- function() {
  s <- c(.15, .20, .12, .18)
  m <- 1 / (1 - s)
  w <- c(1, 1.2, .9, 1.1) + m
  p <- w + c(.5, .6, .4, .55) + m
  calibrate("logit", prices = p, shares = s, margins = m/p,
    ownerPre = paste0("D", 1:4), pricesUp = w, marginsUp = m/w,
    ownerPreUp = paste0("U", 1:4), insideSize = 65)
}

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
    sum(qty[1:2] * calcPrices(hybrid, FALSE)$down[1:2]) /
    sum(qty[1:2] * calcPrices(fit)$down[1:2]) - 1)
  expect_lt(calcPriceDelta(hybrid, market = TRUE)$down, 0)
  expect_gt(calcPriceDelta(tariff, market = TRUE)$down, 0)
  expect_gt(calcPriceDelta(quota, market = TRUE)$down, 0)
  for (r in list(hybrid, tariff, quota)) {
    for (idx in c("paasche", "laspeyres")) {
      q <- calcQuantities(r, preMerger = idx == "laspeyres")
      invisible(capture.output(report <- summary(r, market = TRUE, index = idx)))
      for (tier in c("up", "down")) {
        old <- calcPrices(fit)[[tier]]
        new <- calcPrices(r, FALSE)[[tier]]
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
    sum(q * calcPrices(exit, FALSE)$down[keep]) /
      sum(q * calcPrices(fit)$down[keep]) - 1)
})

test_that("A: checks detect stale transfers, retail prices and violated caps without solving", {
  fit <- reporting_fit()
  expect_true(all(checkEquilibrium(fit)$status == "pass"))
  for (case in c("flat_vertical", "nested_bertrand", "second_score")) {
    r <- suppressWarnings(vertical_make_case(case))
    expect_true(all(antitrust::checkEquilibrium(r)$status == "pass"))
    r@up@pricePost[1] <- r@up@pricePost[1] + .2
    checks <- checkEquilibrium(r)
    expect_true(any(checks$status[checks$stage == "post"] == "fail"))
    expect_true(all(checks$status[checks$stage == "pre"] == "pass"))
  }
  q <- simulate(as_vertical_trade_fit(fit),
    counterfactual(quota = list(down = c(.8, Inf, Inf, Inf))))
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
  x <- suppressWarnings(vertical_make_case("nested_bertrand"))
  expect_equal(unname(calcShares(x)), unname(vertical_inputs()$shares_down), tolerance = 1e-7)
  fit <- suppressWarnings(nested_policy_fit())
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
  fit <- suppressWarnings(vertical_calibrate("nested_bertrand"))
  r <- simulate(as_vertical_trade_fit(fit), counterfactual(
    ownership = list(up = fit@model@up@ownerPre, down = c("U2","D1","D2","D2")),
    tariff = list(up = c(.08,.03,.06,.01), down = c(.03,.02,.04,0))))
  d <- checkEquilibrium(r)
  expect_true(any(d$stage == "post" & d$check == "participation" & d$status == "fail"))
})

test_that("A: auction reports use wholesale-adjusted win odds and comparable margin units", {
  a <- vertical_case_args("second_score")
  x <- suppressWarnings(vertical_make_case("second_score"))
  expect_equal(calcDiagnostics(x)$downMargins,
    unname(100 * (1 - a$marginsDown / calcMargins(x)$down)))
  for (pre in c(TRUE, FALSE)) {
    q <- policy_quantities(x, retail = calcPrices(x, pre)$down,
      wholesale = calcPrices(x, pre)$up, preMerger = pre)
    expect_equal(unname(calcQuantities(x, pre)), unname(q))
    expect_equal(unname(calcRevenues(x, pre)), unname(q * calcPrices(x, pre)$down))
    for (tier in c("upstream", "downstream"))
      expect_equal(hhi(x, pre, tier = tier), as.vector(HHI(q / sum(q), owner = if (tier == "downstream") a$ownerPreDown else if (pre) a$ownerPreUp else a$ownerPostUp)))
  }
})
