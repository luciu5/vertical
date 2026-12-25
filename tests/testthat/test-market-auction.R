test_that("a portfolio earns its score gain over withdrawing all its bids", {
  s <- c(.15, .20, .25, .20)
  owner <- c("A", "A", "B", "C")
  cost <- c(2, 2.1, 2.2, 2.5)
  delta <- log(s / .2) + 2.5 * cost
  z <- .market_auction(cost, delta, 2.5, 100, owner, TRUE)
  mass <- c(.35, .35, .25, .20)
  expect_equal(z$q, 100 * s)
  expect_equal(z$price, cost - log1p(-mass) / (2.5 * mass))
  expect_equal(z$surplus, 40 * log(.65 * .75 * .8 / .2))

  merged <- .market_auction(cost, delta, 2.5, 100, c(1, 1, 1, 2), TRUE)
  expect_equal(merged$q, z$q)
  expect_equal(merged$surplus - z$surplus, -sum(z$q * (merged$price - z$price)))
  expect_equal(merged$price[4], z$price[4])
})

test_that("auction derivatives propagate cost shocks through wins and payments", {
  cost <- c(.5, 2, 1.5)
  for (outside in c(TRUE, FALSE)) {
    evaluate <- function(x) .market_auction(x, c(2, 3, 1), 1.3, 9,
                                           c("a", "b", "a"), outside)
    z <- evaluate(cost)
    for (j in seq_along(cost)) {
      step <- diag(3)[, j] * 1e-5
      hi <- evaluate(cost + step)
      lo <- evaluate(cost - step)
      expect_equal(z$dq[, j], (hi$q - lo$q) / 2e-5, tolerance = 1e-7)
      expect_equal(z$dp[, j], (hi$price - lo$price) / 2e-5, tolerance = 1e-7)
    }
    if (!outside) {
      expect_equal(sum(z$q), 9)
      expect_equal(rowSums(z$dp), rep(1, 3))
      expect_equal(rowSums(z$dq), numeric(3))
    }
  }
})

test_that("second scores retain a vanishing rival and require competition", {
  z <- .market_auction(c(0, 0), c(50, 2), 2, 1, 1:2, FALSE)
  expect_equal(z$price, c(24, .5))
  expect_equal(z$dp[1, ], c(0, 1))
  expect_equal(z$surplus, 1)
  expect_error(.market_auction(1, 0, 1, 1, "a", FALSE), "outside option")
  single <- .market_auction(1, 2, 2, 1, "a", TRUE)
  expect_equal(single$surplus, 0)
  expect_equal(single$price, 1 + log(2))
})
