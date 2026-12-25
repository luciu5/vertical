.owner_markets <- data.frame(id = c("east", "west"), size = 100, alpha = 1)
.owner_products <- data.frame(id = c("B", "A", "C"), market = c("east", "east", "west"),
                              price = 3, cost = 1, delta = 2)

test_that("ownerPre matches product IDs globally or follows product row order", {
  expected <- transform(.owner_products, owner = c("1", "2", "1"))
  baseline <- supply_chain(.owner_markets, expected)
  named <- c(C = 1, B = 1, A = 2)
  expect_identical(supply_chain(.owner_markets, .owner_products, ownerPre = named), baseline)
  expect_identical(supply_chain(.owner_markets, .owner_products, ownerPre = c(1, 2, 1)), baseline)
  expect_identical(supply_chain(.owner_markets, expected, ownerPre = named), baseline)
  expect_error(supply_chain(.owner_markets, expected, ownerPre = 1:3), "conflicts")
})

test_that("owner vectors reject malformed labels and ambiguous product mappings", {
  build <- function(x) supply_chain(.owner_markets, .owner_products, ownerPre = x)
  expect_error(build(c(A = 1, B = 2)), "one owner per product")
  expect_error(build(c(A = 1, B = 2, D = 3)), "unique known IDs")
  expect_error(build(c(A = 1, A = 2, C = 3)), "unique known IDs")
  expect_error(build(c(A = 1, 2, C = 3)), "unique known IDs")
  for (x in list(diag(3), matrix(1:3), c(1, NA, 3), c(1, Inf, 3), c("a", " ", "b")))
    expect_error(build(x), "ownerPre")
})

test_that("ownership changes use the current state and reject inactive targets", {
  x <- supply_chain(.owner_markets, .owner_products, ownerPre = 1:3)
  first <- .sc_apply(x, list(ownership = c(C = 1)))
  second <- .sc_apply(first, list(ownership = c(A = "1")))
  full <- .sc_apply(x, list(ownership = rep(1, 3)))
  expect_identical(second$products, full$products)
  expect_identical(first$products$owner, c("1", "2", "1"))
  expect_identical(x$products$owner, as.character(1:3))
  expect_error(.sc_apply(x, list(ownership = "a")), "one owner per product")
  expect_error(.sc_apply(x, list(ownership = c(D = "a"))), "unique known IDs")
  expect_error(.sc_apply(x, list(ownership = matrix(1:3))), "vector")
  exited <- .sc_apply(x, list(exit = "B"))
  expect_error(.sc_apply(exited, list(ownership = c(B = 2))), "Inactive product")
})

test_that("a global owner internalizes substitution within the affected market", {
  fit <- specify_model(supply_chain(.owner_markets, .owner_products, ownerPre = 1:3))
  full <- simulate(fit, counterfactual(ownership = rep(1, 3)))
  first <- simulate(fit, counterfactual(ownership = c(C = 1)))
  resumed <- simulate(first, counterfactual(ownership = c(A = 1)))
  before <- chain_state(fit)$prices
  after <- chain_state(full)$prices
  expect_equal(chain_state(first)$prices, before, tolerance = 1e-6)
  expect_equal(chain_state(resumed)$prices, after, tolerance = 1e-6)
  expect_gt(after[["retail:A"]], before[["retail:A"]])
  expect_equal(after[["retail:C"]], before[["retail:C"]], tolerance = 1e-6)
})
