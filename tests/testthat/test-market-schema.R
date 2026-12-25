test_that("final selectors default independently and igraph preserves them", {
  m <- data.frame(id = c("input", "shop", "bid"), size = c(NA, 10, 15),
                  alpha = c(NA, 1, 2), supply = c(NA, NA, "auction2nd"))
  p <- data.frame(id = letters[1:3], owner = LETTERS[1:3], market = m$id,
                  cost = c(1, 1, -1), price = c(NA, 3, NA), delta = c(NA, 1, 2))
  g <- data.frame(product = "c", category = "parts", model = "ces", elasticity = 3)
  e <- data.frame(id = "ac", input = "a", output = "c", category = "parts",
                  price = 2, weight = 1)
  x <- supply_chain(m, p, g, e)
  expect_identical(x$markets$demand, c(NA, "logit", "logit"))
  expect_identical(x$markets$supply, c(NA, "bertrand", "auction2nd"))
  graph <- igraph::graph_from_data_frame(data.frame(from = "input", to = "bid", e),
                                         vertices = m)
  expect_identical(supply_chain(graph, p, g), x)
  off <- .sc_edit(x, disconnect = "ac")
  expect_identical(off$live, "b")
  expect_identical(.sc_edit(off, restore = "ac"), x)
  x$products$price[3] <- -1
  x$products$cost[1] <- -1
  expect_error(.sc_edit(x), "cost")
  x$signed_cost_ids <- "a"
  x$surplus_offset <- c(bid = 10)
  edited <- .sc_edit(x)
  expect_identical(edited$surplus_offset, x$surplus_offset)
  expect_identical(edited$signed_cost_ids, x$signed_cost_ids)
})

test_that("nested scales are specific to each market and nest through entry", {
  m <- data.frame(id = "west", size = 10, alpha = 1, demand = "logit_nests")
  p <- data.frame(id = c("a", "b"), market = "west", owner = c("A", "B"),
                  cost = 1, price = 2, delta = 1, nest = "same", sigma = .6)
  x <- supply_chain(m, p)
  y <- .sc_edit(x, add_markets = transform(m, id = "east"),
                add_products = transform(p, id = c("c", "d"), market = "east", sigma = 1))
  expect_identical(y$products$sigma, c(.6, .6, 1, 1))
  expect_error(.sc_edit(x, add_products = transform(p[1, ], id = "c", sigma = .7)),
               "Inconsistent sigma")
  for (s in list(NA, 0, 1.1, Inf, "small"))
    expect_error(supply_chain(m, transform(p, sigma = s)), "sigma")
  for (n in list(NA, " ", c("one", NA), 1))
    expect_error(supply_chain(m, transform(p, nest = n)), "nest")
  expect_error(supply_chain(transform(m, demand = "logit"), p), "nested")
  expect_error(supply_chain(transform(m, supply = "auction2nd"), p), "auction2nd")
})

test_that("only final markets and products accept final model fields", {
  m <- data.frame(id = c("input", "shop"), size = c(NA, 10), alpha = c(NA, 1))
  p <- data.frame(id = letters[1:2], owner = "A", market = m$id, cost = 1,
                  price = c(NA, 2), delta = c(NA, 1))
  expect_error(supply_chain(transform(m, demand = "logit"), p), "final markets")
  expect_error(supply_chain(transform(m, supply = c("posted", NA)), p), "final markets")
  expect_error(supply_chain(transform(m, demand = c(NA, "other")), p), "demand")
  expect_error(supply_chain(transform(m, supply = c(NA, "other")), p), "supply")
  expect_error(supply_chain(m, transform(p, nest = c("a", NA))), "final products")
  expect_error(supply_chain(m, transform(p, price = NA)), "positive price")
  expect_error(supply_chain(m, transform(p, id = c(NA, "b"))), "nonempty")
})

test_that("estimated graphs preserve omitted selectors until calibration", {
  m <- data.frame(id = "d", size = 100)
  p <- data.frame(id = "a", market = "d", owner = "A", price = 3)
  legacy <- supply_chain(m, p, estimate = TRUE, variant = "auction2nd")
  expect_true(is.na(legacy$markets$demand))
  expect_true(is.na(legacy$markets$supply))
  explicit <- supply_chain(transform(m, supply = "bertrand", demand = "logit_nests"),
                           p, estimate = TRUE)
  expect_identical(explicit$markets$demand, "logit_nests")
  expect_identical(explicit$markets$supply, "bertrand")
})

test_that("rebuilding after exit omits inactive bids and empty nests", {
  m <- data.frame(id = c("shop", "bid"), size = 10, alpha = 1,
                  demand = c("logit_nests", "logit"), supply = c("bertrand", "auction2nd"))
  p <- data.frame(id = letters[1:5], owner = LETTERS[1:5], cost = 1, delta = 1,
                  market = rep(m$id, c(3, 2)), price = c(2, 2, 2, NA, NA),
                  nest = c("first", "first", "other", NA, NA),
                  sigma = c(.5, .5, 1, NA, NA))
  fit <- specify_model(supply_chain(m, p))
  post <- chain_state(simulate(fit, counterfactual(exit = c("a", "c", "d"))))
  expect_setequal(post$chain$live, c("b", "e"))
  expect_identical(.sc_rebuild(post$chain)$live, post$chain$live)
  # The surviving singleton is flat Logit, and the sole bidder wins half
  # of the auctions against the outside alternative at equal utility.
  expect_equal(unname(post$final["b"]), 10 * plogis(1 - post$prices[["retail:b"]]))
  expect_equal(unname(post$final["e"]), 5)
  expect_equal(unname(post$final[c("a", "c", "d")]), numeric(3))
  empty <- chain_state(simulate(fit, counterfactual(exit = p$id)))
  expect_length(.sc_rebuild(empty$chain)$live, 0L)
  expect_equal(unname(empty$surplus), c(0, 0))
})
