test_that("price starts and cached indices survive only numerical shocks", {
  fit <- specify_model(fake_network(seed = 211))
  state <- chain_state(fit)
  x <- state$chain
  deltas <- list(costs = setNames(-.02, x$products$id[1]),
                 tariff = setNames(.05, x$edges$id[1]))
  warm <- .sc_apply(x, deltas, layout = state$layout)
  cold <- .sc_apply(x, deltas)
  expect_identical(attr(warm, "pricing_layout"), state$layout)
  expect_identical(.sc_game(warm)$start, state$prices)
  expect_equal(.sc_solve(warm), .sc_solve(cold))
  expect_null(attr(.sc_solve(warm)$chain, "pricing_layout"))
  for (change in list(list(disconnect = x$edges$id[1]),
                      list(ownership = setNames("new", x$products$id[1])))) {
    edited <- .sc_apply(x, change, layout = state$layout)
    expect_null(attr(edited, "pricing_layout"))
    expect_false(identical(.sc_game(edited)$layout, state$layout))
  }
  deltas$tariff[] <- 1
  expect_error(.sc_apply(x, deltas, layout = state$layout), "Invalid edge")
})

test_that("local deviations match full accounting off equilibrium", {
  g <- igraph::graph_from_literal(a -+ b, b -+ c, b -+ d)
  x <- fake_network(g, seed = 89)
  x$edges$tariff <- rep_len(c(.02, .07), nrow(x$edges))
  game <- .sc_game(x)
  fit <- game$evaluate()
  probes <- game$local_trials(fit)
  for (i in seq_along(game$start)) {
    probe <- probes(i)
    expect_true(is.function(probe))
    for (factor in c(.6, 1.4)) {
      z <- game$start
      z[i] <- z[i] * factor
      a <- game$account(z)
      expect_equal(unname(probe(z[i])), unname(c(a$profits[[game$owner[i]]],
                                                 a$gradient[i])), tolerance = 1e-10)
    }
  }
})
