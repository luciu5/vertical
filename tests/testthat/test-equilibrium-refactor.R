test_that("fixed policy prices are excluded from stationarity checks", {
  for (chain in c("retailer", "wholesaler")) {
    fit <- suppressWarnings(update(vertical_calibrate(), chain_level = chain))
    policy <- as_vertical_trade_fit(fit)
    r <- simulate(policy, counterfactual(tariff = list(up = .03, down = .02)))
    checks <- checkEquilibrium(r)
    tier <- if (chain == "retailer") "down" else "up"
    fixed <- if (chain == "retailer") "up" else "down"
    expect_identical(unique(checks$message), tier)
    expect_true(all(checks$status == "pass"))
    expect_gt(max(abs(vertical_policy_diagnostics(r)[[fixed]]$foc_residual)), .001)
    expect_equal(slot(r, fixed)@pricePre, slot(r, fixed)@pricePost)
    if (chain == "wholesaler") {
      # Ordinary bargaining uses implied downstream markups. Policy pricing
      # bargains over realized profit at the fixed retail prices instead.
      change <- counterfactual(ownership = list(up = rep("U1", 4)))
      ordinary <- suppressWarnings(simulate(fit, change))
      policy_result <- simulate(policy, change)
      expect_equal(ordinary@up@pricePost, c(224.7988, 228.5240, 224.7988, 228.5240),
        tolerance = 1e-6)
      expect_equal(policy_result@up@pricePost, c(71.41134, 70.87512, 75.74139, 75.20517),
        tolerance = 1e-6)
    }
  }
})

test_that("ordinary promoted costs reflect all previous physical shocks", {
  fit <- suppressWarnings(vertical_calibrate())
  shock <- counterfactual(costs = list(up = rep(-.03, 4), down = rep(-.02, 4)))
  path <- suppressWarnings(simulate(fit, add_step(add_step(shock, shock), shock)))
  for (i in 2:3) {
    expect_equal(calcMC(result_at(path, i), TRUE), calcMC(result_at(path, i - 1), FALSE))
  }
  expect_equal(calcMC(result_at(path, 3), FALSE)$up, fit@model@up@mcPre * .97^3)
})

test_that("direct equations and implied margins agree at full-chain roots", {
  for (case in c("flat_upstream_horizontal", "flat_downstream_horizontal",
                 "flat_vertical", "hybrid_upstream", "nested_bertrand")) {
    model <- suppressWarnings(vertical_make_case(case))
    for (pre in c(TRUE, FALSE)) {
      market <- vertical:::.vertical_market(model, pre)
      w <- if (pre) model@up@pricePre else model@up@pricePost
      p <- if (pre) model@down@pricePre else model@down@pricePost
      eq <- vertical:::.vertical_foc(market, c(w, p))
      expect_equal(eq$shares, unname(calcShares(model, pre)), tolerance = 1e-10)
      expect_lt(max(abs(c(eq$up, eq$down))), 1e-7)
      m <- calcMargins(model, pre, TRUE)
      expect_lt(max(abs(c(w - market$cu - m$up, p - w - market$cd - m$down))), 1e-7)
    }
  }
})

test_that("Bertrand calibration inverts observed shares with pooled and missing margins", {
  for (s in list(c(.15, .20, .12, .18), c(.2, .3, .28, .22))) {
    markup <- 1 / (1 - s)
    w <- 1 + markup
    p <- .5 + w + markup
    for (pool in c("global", "retailer", "wholesaler", "pair")) {
      margins <- markup / p
      margins[3] <- NA_real_
      fit <- calibrate("logit", prices = p, shares = s, margins = margins,
        ownerPre = paste0("D", 1:4), pricesUp = w, marginsUp = markup / w,
        ownerPreUp = paste0("U", 1:4), insideSize = 65, priceOutside = .3,
        constrain = pool)
      expect_equal(unname(calcShares(fit)), s, tolerance = 1e-8)
      expect_equal(fit@model@down@slopes$alpha, -1, tolerance = 1e-6)
      expect_equal(unname(fit@model@up@bargpowerPre), rep(.5, 4), tolerance = 1e-6)
    }
  }
})

test_that("small shares and singular linear systems retain finite solutions", {
  a <- matrix(c(1, 2, 2, 4), 2)
  expect_equal(drop(vertical:::.vertical_solve_linear(a, c(3, 6))), c(.6, 1.2))
  m <- suppressWarnings(vertical_calibrate("nested_bertrand"))@model
  market <- vertical:::.vertical_market(m, TRUE)
  prices <- m@down@pricePre + c(20, 0, 0, 0)
  m@down@pricePre <- prices
  expect_equal(vertical:::.vertical_shares(market, prices),
    unname(calcShares(m)), tolerance = 1e-10)
})

test_that("direct ordinary resume retains compounded physical costs", {
  fit <- suppressWarnings(vertical_calibrate())
  shock <- counterfactual(costs = list(up = rep(-.03, 4), down = rep(-.02, 4)))
  first <- simulate(fit, shock)
  resumed <- simulate_steps(fit, first, shock@steps)
  combined <- simulate(fit, add_step(shock, shock))
  expect_equal(resumed$cumulative_costs, combined@diagnostics$cumulative_costs)
  expect_equal(resumed$results[[1]]@up@pricePost, final_result(combined)@up@pricePost)
  expect_equal(resumed$results[[1]]@down@pricePost, final_result(combined)@down@pricePost)
})

test_that("solver success codes cannot override failed residuals", {
  testthat::local_mocked_bindings(nleqslv = function(x, ...) list(x = x, termcd = 1L),
    .package = "nleqslv")
  testthat::local_mocked_bindings(BBsolve = function(par, ...) list(par = par, convergence = 0L),
    .package = "BB")
  solve_prices <- vertical:::.vertical_bertrand_solve
  zero <- function(x) 0 * x
  gap <- function(x) 1 + x
  expect_error(solve_prices(c(1, 1), zero, gap, FALSE, list()),
    "Bertrand nonlinear solver failed.*status=1.*BBsolve status=0.*threshold")
  expect_equal(solve_prices(c(1, 1), gap, zero, FALSE, list()), c(1, 1))
  for (bad in list(NULL, 1, c(NA_real_, 2), c(1, Inf))) {
    expect_equal(vertical:::.vertical_candidate_residual(zero, bad, 2), Inf)
    expect_equal(vertical:::.vertical_candidate_residual(function(x) bad, c(1, 2), 2), Inf)
  }
})

test_that("only equivalent baselines reuse a verified solution", {
  original <- vertical:::.vertical_bertrand_solve
  calls <- 0L
  testthat::local_mocked_bindings(.vertical_bertrand_solve = function(...) {
    calls <<- calls + 1L
    original(...)
  }, .package = "vertical")
  for (case in c("flat_vertical", "nested_bertrand")) {
    original_fit <- suppressWarnings(vertical_calibrate(case))
    for (chain in c("full", "wholesaler", "retailer")) {
      calls <- 0L
      fit <- suppressWarnings(update(original_fit, chain_level = chain))
      expect_identical(calls, 1L)
      expect_identical(fit@model@up@pricePre, fit@model@up@pricePost)
      expect_identical(fit@model@down@pricePre, fit@model@down@pricePost)
      expect_equal(calcPrices(fit@model, FALSE),
        list(up = fit@model@up@pricePost, down = fit@model@down@pricePost),
        tolerance = 1e-7)
    }
  }
  args <- vertical_case_args("second_score")
  args$ownerPostUp <- args$ownerPreUp
  auction <- suppressWarnings(do.call(vertical.barg, args))
  expect_gt(max(abs(auction@up@pricePre - auction@up@pricePost)), .1)
})

test_that("promoted auctions retain survivor win probabilities and payments", {
  x <- vertical_inputs()
  fit <- suppressWarnings(calibrate("logit", variant = "auction2nd",
    prices = x$prices_down, shares = x$shares_down, margins = x$margins_down,
    ownerPre = x$owner_pre_down, pricesUp = x$prices_up, marginsUp = x$margins_up,
    ownerPreUp = x$owner_pre_up, insideSize = x$inside_size, priceOutside = 10))
  for (exit in list(NULL, 3L)) {
    first <- counterfactual(exit = exit, costs = list(up = rep(0, 4), down = -.01 * 1:4))
    path <- simulate(as_vertical_trade_fit(fit), add_step(first, tariff = list(up = .01)))
    earlier <- result_at(path, 1)
    later <- result_at(path, 2)
    expect_equal(calcShares(later, TRUE), calcShares(earlier, FALSE))
    expect_equal(calcMargins(later, TRUE), calcMargins(earlier, FALSE))
    expect_equal(hhi(later, TRUE), hhi(earlier, FALSE))
    expect_true(all(checkEquilibrium(later)$status == "pass"))
  }
})

test_that("wholesaler bargaining drops previously exited retailer products", {
  fit <- suppressWarnings(update(vertical_calibrate(), chain_level = "wholesaler"))
  path <- simulate(fit, add_step(counterfactual(exit = 3L), exit = 4L))
  m <- final_result(path)
  expect_true(all(is.finite(m@up@pricePost[1:2])))
  expect_true(all(is.na(m@up@pricePost[3:4])))
  checks <- checkEquilibrium(m)
  expect_true(all(checks$status[checks$stage == "post"] == "pass"))
})

test_that("calibration separates internal transfers from a seller's external contract", {
  # A supplies its own retailer (2) and a separate retailer (3). With alpha
  # -1 and equal bargaining weights, the portfolio markup on the internal
  # retail sale and on the external wholesale sale is 1/(1 - s2 - s3).
  s <- c(.15, .20, .12)
  portfolio <- 1 / (1 - s[2] - s[3])
  mu <- c(1 / (1 - s[1]), 0, portfolio)
  md <- c(mu[1], portfolio, 1 / (1 - s[3]))
  w <- 2 + mu
  p <- w + .5 + md
  fit <- calibrate("logit", prices = p, shares = s, margins = md / p,
    ownerPre = c("D1", "A", "D3"), pricesUp = w, marginsUp = replace(mu / w, 2, NA),
    ownerPreUp = c("U1", "A", "A"), insideSize = 47)
  expect_equal(fit@model@down@slopes$alpha, -1, tolerance = 1e-6)
  expect_equal(unname(fit@model@up@bargpowerPre), c(.5, 1, .5), tolerance = 1e-6)
  expect_equal(calcMargins(fit, level = TRUE), list(up = mu, down = md), tolerance = 1e-6)
  expect_true(all(checkEquilibrium(fit)$status == "pass"))
})
