test_that("one factorization recovers each owner's direct excluded-block solution", {
  A <- matrix(c(.1,.06,.15,.04, .2,.05,.03,.17,
                .06,.15,.07,.22, .25,.13,.14,.03), 4)
  y <- c(5, 8, 9, 4)
  q <- solve(diag(4) - A, y)
  project <- .sc_trial_projection(Matrix::Matrix(A, sparse = TRUE), y, q)
  for (R in list(3L, c(4L,1L), c(2L,4L,1L))) {
    E <- rev(setdiff(1:4, R))
    base <- solve(diag(length(E)) - A[E,E,drop = FALSE], cbind(y[E], A[E,R,drop = FALSE]))
    expect_equal(unname(project(R, E)), unname(base), tolerance = 1e-12)
  }
  # A tiny final order would vanish if recovered only by subtraction.
  y <- c(1e9, 1e-10, 0, 0)
  project <- .sc_trial_projection(Matrix::Matrix(A, sparse = TRUE), y, solve(diag(4) - A, y))
  b <- solve(diag(3) - A[-1,-1], y[-1])
  expect_equal(project(1L, 2:4)[,1] / b, rep(1, 3), tolerance = 1e-12)
})

test_that("pooled quote deviations retain every customer and its own requirement", {
  ids <- letters[1:4]
  A <- matrix((1:16) / 100, 4, dimnames = list(ids, ids))
  x <- fake_economy(A, n_firms = 2, seed = 15)
  # One customer has a different duty. Other buyers still share a choice set.
  k <- which(x$edges$input == x$products$id[1] & x$edges$conduct == "posted")[1L]
  x$edges$duty[k] <- .2
  game <- .sc_game(.sc_rebuild(x), screen = TRUE)
  z <- game$start
  z <- z * rep_len(c(.98,1.03), length(z))
  probe <- game$reduced_trials(game$evaluate(z))
  ids <- which(game$owner == game$owner[1L])
  z[ids] <- z[ids] * c(1.1, .93)
  full <- game$account(z, full = FALSE)
  point <- probe(ids)(z[ids])
  expect_equal(point[[1]], full$profits[[game$owner[1L]]], tolerance = 1e-10)
  expect_equal(unname(point[[2]]), unname(full$gradient[ids]), tolerance = 1e-10)
})
