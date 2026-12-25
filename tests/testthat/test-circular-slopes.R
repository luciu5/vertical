test_that("compressed shipment derivatives support selected edges and controls", {
  h <- c(tin = .4, iron = .2, alloy = .6, coal = 0)
  output <- c(2L, 2L, 1L, 1L)
  dq <- matrix(1:6, 2, dimnames = list(c("x", "y"), c("a", "b", "c")))
  edge <- c(1L, 1L, 3L)
  col <- c(2L, 3L, 1L)
  direct <- c(-.3, .1, .05)
  dense <- .sc_flow_slopes(h, output, dq, edge, col, direct)
  lazy <- .sc_flow_slopes(h, output, dq, edge, col, direct, limit = 0)
  expect_equal(dim(lazy), dim(dense))
  expect_equal(dimnames(lazy), dimnames(dense))
  expect_equal(as.matrix(lazy), dense)
  expect_equal(lazy[, "b"], dense[, "b"])
  expect_equal(lazy["tin", ], dense["tin", ])
  expect_equal(lazy[1:2, 3, drop = FALSE], dense[1:2, 3, drop = FALSE])
  expect_equal(lazy[c("coal", "iron", "iron"), c("b", "a")],
               dense[c("coal", "iron", "iron"), c("b", "a")])
  expect_equal(lazy[-1, ], dense[-1, ])
})

test_that("circular profit gradients preserve shared quotes and tax wedges", {
  A <- matrix(c(.15, .20, .25, .10), 2L, dimnames = list(c("a","b"), c("a","b")))
  x <- fake_economy(A, n_firms = 2L, seed = 11)
  x$edges$tariff <- rep_len(c(.05, .08, 0), nrow(x$edges))
  x$edges$duty <- rep_len(c(.02, .06), nrow(x$edges))
  game <- .sc_game(.sc_rebuild(x))
  expect_null(game$layout$edge_map)
  expect_null(game$layout$xcols)
  z <- game$start
  fit <- game$evaluate(z)
  expect_identical(game$evaluate(z, full = FALSE), fit[setdiff(names(fit), c("dq", "dx"))])
  for (i in seq_along(z)) {
    d <- numeric(length(z))
    d[i] <- 1e-5
    up <- game$evaluate(z + d, full = FALSE)
    down <- game$evaluate(z - d, full = FALSE)
    slope <- (up$profits - down$profits) / 2e-5
    expect_equal(fit$gradient[[i]], slope[[game$owner[i]]], tolerance = 1e-6)
    expect_equal(fit$dx[, i], (up$flows - down$flows) / 2e-5, tolerance = 1e-6)
  }
})
