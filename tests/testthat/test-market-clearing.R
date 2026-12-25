test_that("market aggregation preserves product responses with internal sourcing", {
  H <- matrix(c(.1,.2,.1,.2, .2,.1,.1,.2, .3,.1,.1,.2, .3,.1,.2,.1), 4)
  market <- c("a", "a", "b", "b")
  aggregate <- .sc_market_system(Matrix::Matrix(H, sparse = TRUE), market)
  expect_equal(dim(aggregate$market), c(2L, 2L))
  M <- diag(4) - H
  rhs <- cbind(c(1, 3, 7, 2), diag(4), c(-2, 3, .1, .2))
  expect_equal(.sc_solve_block(list(M = M, aggregate = aggregate), rhs),
               solve(M, rhs), tolerance = 1e-12, ignore_attr = TRUE)
  H[3, 1] <- H[3, 1] + 1e-14
  expect_null(.sc_market_system(Matrix::Matrix(H, sparse = TRUE), market))
})

test_that("sourcing plans pool only identical ordered quote problems", {
  x <- fake_economy(toy_inputs(), n_firms = 2, seed = 11)
  game <- .sc_game(x)
  g <- game$groups
  plan <- .sc_source_plan(g, game$index)
  expect_true(anyDuplicated(plan) > 0L)
  i <- which(duplicated(plan))[1]
  g[[i]]$cat$requirement <- .113
  prices <- x$edges$price
  d <- prices / (1 - x$edges$tariff) + x$edges$duty
  actual <- .sc_source_batch(g, plan, d)
  for (j in seq_along(g)) {
    a <- g[[j]]
    expect_equal(actual[[j]], .sc_source(a$cat, a$edges, d[a$k]), tolerance = 1e-13)
  }
  for (name in c("tariff", "duty", "meanval", "price")) {
    altered <- g
    altered[[i]]$edges[[name]][1] <- altered[[i]]$edges[[name]][1] + 1e-14
    new <- .sc_source_plan(altered, game$index)
    expect_equal(sum(new == new[i]), 1)
  }
})
