test_that("local derivatives propagate through overlapping sourcing paths", {
  g <- igraph::graph_from_literal(mill -+ bread -+ shops, mill -+ shops,
                                  farm -+ bread, farm -+ feed)
  chain <- fake_network(g, n_firms = 2L, seed = 1729)
  p <- chain$products
  # The same owner receives final and intermediate profits across branches.
  chain$products$owner[p$id %in% c("shops_P1", "feed_P1")] <-
    p$owner[match("mill_P1", p$id)]
  chain$edges$tariff <- rep_len(c(0, .06), nrow(chain$edges))
  game <- .sc_game(chain)
  z <- game$start
  fit <- game$evaluate(z)
  lite <- game$evaluate(z, full = FALSE)
  expect_identical(lite, fit[setdiff(names(fit), c("dq", "dx"))])
  expect_identical(game$account(z, profits_only = TRUE), fit$profits)
  for (i in seq_along(z)) {
    step <- numeric(length(z))
    step[i] <- 1e-5
    high <- game$evaluate(z + step, full = FALSE)
    low <- game$evaluate(z - step, full = FALSE)
    expect_equal((high$flows - low$flows) / 2e-5, fit$dx[, i], tolerance = 1e-6)
    expect_equal((high$quantities - low$quantities) / 2e-5, fit$dq[, i], tolerance = 1e-6)
    slope <- (high$profits - low$profits) / 2e-5
    expect_equal(slope[[game$owner[i]]], fit$gradient[[i]], tolerance = 1e-6)
  }
})

test_that("independent markets have no cross-market derivative entries", {
  g <- igraph::make_empty_graph(n = 40L, directed = TRUE)
  g <- igraph::set_vertex_attr(g, "name", value = paste0("m", 1:40))
  game <- .sc_game(fake_network(g, n_firms = 2L, seed = 63))
  state <- game$evaluate()
  expect_equal(sum(state$dq != 0), 40 * 2 * 2)
  expect_equal(dim(state$dx), c(0L, 80L))
  expect_identical(game$evaluate(full = FALSE)$gradient, state$gradient)
})
