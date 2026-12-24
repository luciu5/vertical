## Focused acceptance tests for inactive-product masks.  These tests exercise
## the public vertical lifecycle and the antitrust output conventions without
## reproducing either package's equilibrium engine.

subset_mask <- c(TRUE, TRUE, FALSE, TRUE)
subset_nest_mask <- c(TRUE, TRUE, FALSE, FALSE)

subset_owner <- function() {
  x <- vertical_inputs()
  list(up = x$owner_pre_up,
       down = c("U1", "U1", "D2", "D2"))
}

subset_direct_args <- function(demand = "logit", variant = "standard",
                               chain_level = "full", subset = subset_mask) {
  args <- vertical_case_args("flat_vertical")
  args$chain_level <- chain_level
  args$subset <- subset
  if (identical(demand, "logit_nests")) {
    args$nests <- c("n1", "n1", "n2", "n2")
    args$sigma <- .1
  }
  if (identical(variant, "auction2nd")) args$supplyDown <- "2nd"
  args
}

assert_subset_outputs <- function(object, second_score = FALSE) {
  active <- object@down@subset
  n <- length(active)
  # Physical costs remain defined even for products that exit.
  baseline <- c(list(wholesale = object@up@pricePre, retail = object@down@pricePre,
                     shares = calcShares(object)),
                margins = calcMargins(object, level = TRUE), costs = calcMC(object, FALSE))
  post <- c(list(wholesale = object@up@pricePost, retail = object@down@pricePost,
                 shares = calcShares(object, FALSE), quantities = calcQuantities(object, FALSE),
                 revenues = calcRevenues(object, FALSE)),
            margins = calcMargins(object, FALSE, level = TRUE))
  outputs <- c(baseline, post)
  expect_identical(lengths(outputs), setNames(rep(n, length(outputs)), names(outputs)))
  expect_equal(lapply(baseline, function(x) unname(is.finite(x))),
               lapply(baseline, function(x) rep(TRUE, n)))
  expect_equal(lapply(post, function(x) unname(is.finite(x[active]))),
               lapply(post, function(x) rep(TRUE, sum(active))))
  absent <- lapply(post, function(x) unname(x[!active]))
  expected <- lapply(post, function(x) rep(NA_real_, sum(!active)))
  if (!second_score) expected$shares <- expected$quantities <- numeric(sum(!active))
  expect_equal(absent, expected)
  expect_equal(c(dim(object@ownerUpLambdaPost), dim(object@ownerDownLambdaPost)), rep(n, 4))
}

test_that("flat and nested Bertrand masks agree in direct and fitted simulations", {
  for (case in c("flat_vertical", "nested_bertrand")) {
    nested <- case == "nested_bertrand"
    class_name <- if (nested) "VertBargBertLogitNests" else "VertBargBertLogit"
    for (chain in c("full", "wholesaler", "retailer")) {
      args <- subset_direct_args(if (nested) "logit_nests" else "logit", chain_level = chain)
      warning_pattern <- if (chain == "retailer") "Divisional pricing.*product1" else NA
      expect_warning(direct <- fixture_costs(do.call(vertical.barg, args)), warning_pattern)
      fit <- vertical_calibrate(case, chain)
      expect_warning(simulated <- simulate(fit, ownerPost = subset_owner(), subset = subset_mask),
                     warning_pattern)
      for (model in list(direct, simulated)) {
        expect_s4_class(model, class_name)
        expect_identical(model@down@subset, subset_mask)
        assert_subset_outputs(model)
      }
      vertical_expect_equal(stored_prices(direct, FALSE), stored_prices(simulated, FALSE),
                            info = paste(case, chain))
      expect_lt(max(abs(vertical_price_residual(simulated))), 1e-7)
    }
  }
})

test_that("nested Bertrand masks handle a completely inactive nest", {
  fit <- vertical_calibrate("nested_bertrand")
  simulated <- simulate(
    fit, ownerPost = subset_owner(), subset = subset_nest_mask
  )

  expect_true(all(is.finite(calcShares(simulated, TRUE))))
  expect_equal(unname(calcShares(simulated, FALSE)[!subset_nest_mask]),
               rep(0, sum(!subset_nest_mask)))
  assert_subset_outputs(simulated)
  expect_lt(max(abs(vertical_price_residual(simulated))), 1e-7)
})

test_that("second-score masks preserve active FOCs and NA inactive outputs", {
  for (chain_level in c("wholesaler", "retailer")) {
    args <- subset_direct_args(variant = "auction2nd", chain_level = chain_level)
    expect_error(do.call(vertical::vertical.barg, args), "chain_level = 'full'")
    expect_error(vertical_calibrate("second_score", chain_level),
                 "chain_level = 'full'")
  }
  args <- subset_direct_args(variant = "auction2nd")
  direct <- fixture_auction(fixture_costs(do.call(vertical.barg, args)))
  fit <- vertical_calibrate("second_score")
  simulated <- fixture_auction(simulate(fit, ownerPost = subset_owner(), subset = subset_mask))

  expect_s4_class(direct, "VertBarg2ndLogit")
  expect_s4_class(simulated, "VertBarg2ndLogit")
  expect_equal(direct@up@pricePost[subset_mask],
               simulated@up@pricePost[subset_mask], tolerance = 1e-7)
  expect_equal(direct@down@pricePost[subset_mask],
               simulated@down@pricePost[subset_mask], tolerance = 1e-7)
  assert_subset_outputs(direct, second_score = TRUE)
  assert_subset_outputs(simulated, second_score = TRUE)
  fit@model@chain_level <- "retailer"
  expect_error(as_vertical_trade_fit(fit), "chain_level = 'full'")
  expect_error(simulate(fit, counterfactual(exit = 2)), "chain_level = 'full'")
})

test_that("subset masks are strict and survive serialization", {
  fit <- vertical_calibrate()
  owner <- subset_owner()
  expect_error(
    simulate(fit, ownerPost = owner, subset = as.numeric(subset_mask)),
    "subset.*logical"
  )
  expect_error(
    simulate(fit, ownerPost = owner, subset = rep(FALSE, 4L)),
    "at least one TRUE"
  )
  expect_error(
    simulate(fit, ownerPost = owner,
             subset = c(TRUE, NA, FALSE, TRUE)),
    "at least one TRUE"
  )
  expect_error(
    simulate(fit, ownerPost = owner, subset = c(TRUE, FALSE)),
    "same length"
  )

  result <- simulate(
    fit, ownerPost = owner, subset = subset_mask
  )
  restored <- unserialize(serialize(result, NULL))
  expect_s4_class(restored, "VertBargBertLogit")
  expect_identical(restored@down@subset, subset_mask)
  expect_equal(restored@up@pricePost, result@up@pricePost)
  expect_equal(restored@down@pricePost, result@down@pricePost)
})
