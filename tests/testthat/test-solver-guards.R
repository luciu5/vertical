test_that("full-chain Bertrand solves use direct equations and precomputed markups", {
  linear <- vertical:::.vertical_solve_linear
  foc <- vertical:::.vertical_foc
  attempt <- vertical:::.vertical_solver_attempt
  optim <- BB::BBoptim
  # Count linear solves only inside the repeated numerical work. Calibration
  # setup and the independent residual check may still solve linear systems.
  testthat::local_mocked_bindings(
    .vertical_solve_linear = function(...) {
      solves <<- solves + 1L
      linear(...)
    },
    .vertical_foc = function(...) {
      evaluations <<- evaluations + 1L
      foc(...)
    },
    .vertical_solver_attempt = function(...) {
      before <- solves
      result <- attempt(...)
      pricing <<- pricing + solves - before
      result
    }, .package = "vertical")
  testthat::local_mocked_bindings(BBoptim = function(...) {
    before <- solves
    result <- optim(...)
    calibration <<- solves - before
    result
  }, .package = "BB")

  for (case in c("flat_vertical", "nested_bertrand")) {
    solves <- evaluations <- pricing <- 0L
    calibration <- NA_integer_
    fit <- vertical_calibrate(case, fresh = TRUE)
    expect_identical(calibration, 0L)
    expect_gt(solves, 0L)
    expect_gt(evaluations, 0L)
    expect_identical(pricing, 0L)
    evaluations <- 0L
    result <- simulate(fit, counterfactual(costs = list(up = rep(-.02, 4), down = rep(0, 4))))
    expect_gt(evaluations, 1L)
    expect_identical(pricing, 0L)
    expect_lt(max(abs(vertical_price_residual(result))), 1e-7)
  }
})

test_that("hybrid auctions rank verified roots by relative distance from original prices", {
  # The first valid root is nearest in dollars. The last candidate would
  # win in relative distance if its residual were ignored.
  roots <- list(NULL, NULL, c(1.5, 100), c(1, 120), c(1, 60), c(1, 101))
  residual <- c(Inf, Inf, 0, 0, 0, .1)
  i <- 0L
  testthat::local_mocked_bindings(.vertical_solver_attempt = function(...) {
    i <<- i + 1L
    list(x = roots[[i]], residual = residual[i])
  }, .package = "vertical")
  result <- vertical:::.vertical_auction_solve(c(1, 100), identity, TRUE, list())
  expect_identical(result, c(1, 120))
})

test_that("unidentified wholesale links use minimum-norm implied margins", {
  model <- reporting_fit()@model
  # Remove the first transfer from all supplier payoffs. The unmatched
  # retailer gain precludes a direct root at any positive share.
  model@ownerUpLambdaPost[1, ] <- model@ownerUpLambdaPost[, 1] <- 0
  prices <- calcPrices(model, FALSE)
  model@up@pricePost <- prices$up
  model@down@pricePost <- prices$down
  expect_equal(prices$up[1], unname(model@up@mcPost[1]), tolerance = 1e-7)
  expect_lt(max(abs(vertical_price_residual(model))), 1e-7)
})

test_that("policy controls and binding quota iteration limits are enforced", {
  fit <- as_vertical_trade_fit(reporting_fit())
  change <- counterfactual(quota = list(up = c(.8, Inf, Inf, Inf)))
  for (control in list(list(tol = 0), list(maxit = NA_real_), list(max_active_sets = 0))) {
    expect_error(simulate(fit, change, policy_control = control), "invalid policy_control")
  }
  expect_error(simulate(fit, change, policy_control = list(max_active_sets = 1)),
               "iteration limit")
})

test_that("quota cycling and invalid stationary candidates cannot be accepted", {
  fit <- as_vertical_trade_fit(reporting_fit())
  change <- counterfactual(quota = list(up = c(.8, Inf, Inf, Inf)))
  testthat::local_mocked_bindings(.vertical_solver_attempt = function(start, ...) {
    # Initial quantities violate the first cap. A negative shadow price
    # releases it again, returning to the initial set.
    if (length(start) == 9L) start[9] <- shadow
    list(x = start, residual = 0, status = 1L)
  }, .package = "vertical")
  shadow <- -1
  expect_error(simulate(fit, change), "cycled")
  shadow <- 1
  expect_error(simulate(fit, change), "failed FOC or quota complementarity")
})

test_that("tier starts reach both solvers without changing the baseline or fixed prices", {
  fit <- reporting_fit()
  policy <- as_vertical_trade_fit(fit)
  original <- stored_prices(fit)
  starts <- lapply(original, function(x) 1.01 * x)
  attempt <- vertical:::.vertical_solver_attempt
  testthat::local_mocked_bindings(.vertical_solver_attempt = function(start, ...) {
    if (is.null(first)) first <<- start
    attempt(start, ...)
  }, .package = "vertical")
  owner <- list(down = c("D1", "D1", "D3", "D4"))
  cf <- counterfactual(ownership = owner)
  for (obj in list(fit, policy)) {
    first <- NULL
    result <- simulate(obj, cf, priceStart = starts)
    expect_equal(unname(first), unname(c(starts$up, starts$down)))
    expect_equal(stored_prices(result), original)
    expect_equal(stored_prices(result, FALSE), stored_prices(simulate(fit, owner), FALSE),
                 tolerance = 1e-6)
    expect_error(simulate(obj, cf, priceStart = list(up = 1)), "priceStart")
    expect_error(simulate(obj, cf, solver = "zeta"), "solver")
    expect_error(simulate(obj, cf, isMax = TRUE), "isMax")
  }
  partial <- update(fit, chain_level = "retailer")
  first <- NULL
  result <- simulate(partial, owner, priceStart = starts)
  expect_equal(unname(first), unname(starts$down))
  expect_equal(unname(result@up@pricePost), unname(partial@model@up@prices))
  expect_error(simulate(fit, owner, isMax = TRUE), "isMax")
  expect_error(simulate(fit, owner, solver = "zeta"), "solver")
})
