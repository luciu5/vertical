.warm_example <- function() {
  m <- data.frame(id = c("u", "d"), size = c(NA, 100), alpha = c(NA, 1))
  p <- data.frame(id = LETTERS[1:4], owner = LETTERS[1:4], cost = 1,
                  market = c("u", "u", "u", "d"), price = c(NA, NA, NA, 4),
                  delta = c(NA, NA, NA, 4.6))
  g <- data.frame(product = "D", category = "c", model = "ces", elasticity = 4)
  e <- data.frame(id = letters[1:3], input = LETTERS[1:3], output = "D",
                  category = "c", weight = 1 / 3, price = c(1.3, 1.4, 1.5))
  supply_chain(m, p, g, e)
}

test_that("warm solves use the immediate predecessor and preserve cold prices by ID", {
  x <- .warm_example()
  shock <- counterfactual(tariff = c(a = .1))
  second <- counterfactual(costs = c(C = .02))
  fit <- specify_model(x)
  cold <- specify_model(x, warm_start = FALSE)
  initial <- .sc_game(x)$start
  root <- .sc_root
  seen <- list()
  testthat::local_mocked_bindings(.sc_root = function(x, ...) {
    seen[[length(seen) + 1L]] <<- exp(x)
    root(x, ...)
  })
  first <- simulate(fit, shock)
  last <- chain_state(simulate(first, second))
  expect_equal(seen[[1]], chain_state(fit)$prices)
  expect_equal(seen[[2]], chain_state(first)$prices)
  expect_equal(last$starts$initial, initial)
  expect_equal(last$diagnostics$warm_controls, 4)
  expect_identical(last$diagnostics$start, "previous")
  other <- chain_state(simulate(cold, add_step(shock, second)))
  expect_equal(seen[[3]], initial)
  expect_equal(seen[[4]], initial)
  expect_equal(other$prices, last$prices, tolerance = 1e-7)
  expect_identical(other$diagnostics$start, "specified")
  expect_error(specify_model(x, warm_start = NA), "warm_start")
})

test_that("a rejected warm candidate is retried cold and checked again", {
  fit <- specify_model(.warm_example())
  check <- .sc_checks
  n <- 0L
  testthat::local_mocked_bindings(.sc_checks = function(...) {
    n <<- n + 1L
    result <- check(...)
    if (n == 1L) result[[1]]$curvature <- 1
    result
  })
  state <- chain_state(simulate(fit, counterfactual(costs = c(A = -.02))))
  expect_equal(n, 2L)
  expect_identical(state$diagnostics$start, "cold_retry")
  expect_match(state$diagnostics$retries, "positive own-profit curvature")
  expect_true(all(state$diagnostics$curvature < 0))
})

test_that("disconnected and internalized controls keep their original anchors", {
  fit <- specify_model(.warm_example())
  ref <- chain_state(fit)
  vi <- combine_counterfactuals(counterfactual(ownership = c(A = "D")),
                              chain_change(valuation = c(a = 1)))
  paths <- list(add_step(vi, ownership = c(A = "A")),
                add_step(chain_change(disconnect = "b"), chain_change(restore = "b")))
  for (steps in paths) {
    state <- chain_state(simulate(fit, steps))
    expect_equal(state$starts$initial, ref$starts$initial)
    expect_equal(state$diagnostics$warm_controls, 4L)
    expect_equal(state$prices, ref$prices, tolerance = 1e-7)
  }
})

test_that("permanent input removal also retires dormant pricing controls", {
  x <- .warm_example()
  fit <- specify_model(x)
  vi <- combine_counterfactuals(counterfactual(ownership = c(A = "D")),
                              chain_change(valuation = c(a = 1)))
  drop <- chain_change(drop_categories = x$categories[c("product", "category")])
  state <- chain_state(simulate(fit, add_step(vi, drop)))
  expect_identical(names(state$starts$initial), "retail:D")
})
