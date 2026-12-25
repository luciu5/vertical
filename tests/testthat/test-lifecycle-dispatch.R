test_that("vertical lifecycle dispatch is explicit", {
  fit <- vertical_calibrate(fresh = TRUE)
  x <- vertical_inputs()
  owner_post <- list(up = rep("U1", 4L), down = x$owner_pre_down)

  testthat::expect_s4_class(fit, "VerticalFit")
  testthat::expect_s4_class(fit@model, "VertBargBertLogit")
  testthat::expect_identical(
    validate_counterfactual(fit, counterfactual(ownership = owner_post)),
    counterfactual(ownership = owner_post)
  )
  testthat::expect_error(
    validate_counterfactual(
      fit,
      counterfactual(quality = stats::setNames(rep(1, 4L), x$labels))
    ),
    "does not support"
  )
  testthat::expect_error(
    validate_counterfactual(fit, counterfactual(capacity = rep(1, 4L))),
    "does not support"
  )
  testthat::expect_error(
    validate_counterfactual(fit, counterfactual(bargaining = rep(.5, 4L))),
    "does not support"
  )


  result <- simulate(fit, ownerPost = owner_post)
  testthat::expect_s4_class(result, "VertBargBertLogit")
  testthat::expect_true(all(is.finite(result@down@pricePost)))

  updated <- fixture_costs(stats::update(fit, prices = x$prices_down))
  testthat::expect_s4_class(updated, "VerticalFit")
  testthat::expect_error(stats::update(fit, demand = "logit_nests"),
                         "same demand, conduct, and variant")
  testthat::expect_error(stats::update(fit, x$prices_down), "must be named")
  testthat::expect_error(
    specify("logit", "vertical_bargaining", prices = x$prices_down,
            parameters = list(), ownerPre = x$owner_pre_down),
    "not supported"
  )
  testthat::expect_error(respecify(fit), "no respecify\\(\\) method")
  testthat::expect_error(
    simulate(fit, ownerPost = owner_post, capacitiesPost = rep(1, 4L)),
    "not supported"
  )
  testthat::expect_error(
    simulate(fit, ownerPost = owner_post, bargpowerPost = rep(.5, 4L)),
    "not supported"
  )
})

test_that("both vertical routes reject malformed costs before solving any step", {
  fit <- vertical_calibrate()
  proposal <- add_step(counterfactual(ownership = list(up = rep("U1", 4))),
                       costs = list(up = rep(-.01, 4), down = rep(-.02, 3)))
  for (route in list(fit, as_vertical_trade_fit(fit))) {
    expect_error(validate_counterfactual(route, proposal), "matching the fitted markets")
  }
})

test_that("vertical sequential simulation and resume preserve baseline fixtures", {
  fit <- vertical_calibrate()
  x <- vertical_inputs()
  cf <- counterfactual(ownership = list(
    up = rep("U1", 4L), down = x$owner_pre_down
  ))
  cf <- add_step(cf, costs = list(up = rep(-.01, 4L),
                                  down = rep(-.01, 4L)))
  path <- simulate(fit, cf)
  # The cost shock starts at the merged equilibrium.
  expect_equal(calcShares(result_at(path, 2), pre = TRUE),
               calcShares(result_at(path, 1), pre = FALSE))
  expected <- vertical_fixture$sequential

  testthat::expect_s4_class(path, "CounterfactualPath")
  testthat::expect_length(path@results, 2L)
  testthat::expect_equal(
    vapply(path@results, function(x) class(x)[[1L]], character(1)),
    expected$classes
  )
  for (i in seq_len(2L)) {
    actual <- path@results[[i]]
    baseline <- expected[[paste0("step", i)]]
    vertical_expect_equal(stored_prices(actual, TRUE), baseline$prices$pre,
                          info = paste("sequential step", i, "pre prices"))
    vertical_expect_equal(stored_prices(actual, FALSE), baseline$prices$post,
                          info = paste("sequential step", i, "post prices"))
    vertical_expect_equal(calcMC(actual, FALSE), baseline$costs$post,
                          info = paste("sequential step", i, "post costs"))
  }
  vertical_expect_equal(path@diagnostics$cumulative_costs,
                        expected$cumulative_costs,
                        info = "sequential cumulative costs")

  resumed <- simulate(path, counterfactual(costs = list(
    up = rep(0, 4L), down = rep(0, 4L)
  )))
  testthat::expect_s4_class(resumed, "CounterfactualPath")
  testthat::expect_length(resumed@results, 3L)
})

test_that("baseline readers preserve vertical tiers and reserve changes for scenarios", {
  fit <- reporting_fit()
  expect_equal(antitrust::calcPrices(fit), stored_prices(fit))
  expect_equal(antitrust::calcMC(fit), calcMC(fit@model, TRUE))
  expect_equal(antitrust::calcMargins(fit, level = TRUE),
               calcMargins(fit@model, TRUE, level = TRUE))
  expect_equal(antitrust::calcQuantities(fit, market = TRUE),
               calcQuantities(fit@model, TRUE, market = TRUE))
  expect_error(antitrust::calcPrices(fit, FALSE), "simulate")
  expect_error(antitrust::CV(fit), "simulate")
})
