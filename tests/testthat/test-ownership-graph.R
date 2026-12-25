test_that("linked previews retain named changes across markets and steps", {
  s <- c(.15, .20)
  m <- 1 / (1 - s)
  w <- c(1, 1.2) + m
  p <- w + c(.5, .6) + m
  net <- observed_network(s, p, m/p, c("d1", "d2"), w, m/w, c("u1", "u2"))
  spec <- net$spec
  graph <- igraph::graph_from_literal(u -+ d)
  graph <- igraph::set_vertex_attr(graph, "size", value = c(NA, 1))
  products <- spec$products[c(3, 2, 1, 4), c("id", "price", "market")]
  fit <- calibrate(supply_chain(graph, products, spec$categories, spec$edges,
    estimate = TRUE, ownerPre = c(u2 = "u2", d1 = "d1", d2 = "d2", u1 = "u1")),
    net$observations)
  deal <- add_step(counterfactual(ownership = c(d1 = "u1")), ownership = c(d2 = "u1"))
  tab <- ownership_table(fit, deal)
  expect_identical(tab$downstream_post, c("u1", "d2", "u1", "u1"))
  path <- simulate(fit, deal)
  expect_identical(tab, ownership_table(path))
  first <- antitrust::result_at(path, 1)
  next_deal <- counterfactual(ownership = c(d2 = "u1"))
  expect_identical(ownership_table(first, next_deal),
                   ownership_table(antitrust::result_at(path, 2)))
  further <- counterfactual(ownership = c(d1 = "d1"))
  expect_identical(ownership_table(path, further),
                   ownership_table(antitrust::final_result(simulate(path, further))))
  before <- ownership_graph(fit)
  after <- ownership_graph(fit, deal)
  expect_true(igraph::is_bipartite(after))
  expect_equal(igraph::vcount(before), 8)
  expect_equal(igraph::vcount(after), 6)
  expect_identical(igraph::as_edgelist(after), igraph::as_edgelist(ownership_graph(path)))
  expect_equal(unname(igraph::degree(after, "firm:u1", mode = "out")), 3)
  expect_equal(unname(igraph::degree(after, "product:u1", mode = "in")), 1)
})

test_that("an isolated product is visible in an ownership graph", {
  p <- data.frame(id = c("mill", "soda"), market = c("metal", "drinks"),
                  cost = 1, price = c(NA, 4), delta = c(NA, 4))
  g <- igraph::set_vertex_attr(igraph::make_empty_graph(2), "name", value = c("metal", "drinks"))
  g <- igraph::set_vertex_attr(g, "size", value = c(NA, 100))
  g <- igraph::set_vertex_attr(g, "alpha", value = c(NA, 1))
  spec <- supply_chain(g, p, ownerPre = c(soda = "soda", mill = "mill"))
  expect_equal(igraph::ecount(ownership_graph(spec)), 2)
  skip <- counterfactual(ownership = c(mill = "soda"))
  expect_equal(igraph::vcount(ownership_graph(spec, skip)), 3)
})

test_that("a linked preview follows explicit valuation into the general graph", {
  s <- c(.15, .2)
  m <- 1 / (1 - s)
  w <- 1 + m
  p <- w + 1 + m
  spec <- observed_network(s, p, m/p, c("A", "B"), w, m/w, c("C", "D"))
  fit <- do.call(calibrate_model, spec)
  buy <- counterfactual(ownership = c(u1 = "A"))
  expect_false(any(ownership_table(fit, buy)$missing_valuation))
  edit <- combine_counterfactuals(buy, chain_change(valuation = c(e1 = 1)))
  expect_identical(ownership_table(fit, edit), ownership_table(simulate(fit, edit)))
  nested <- calibrate(spec$spec, transform(spec$observations, nests = "a"), sigma = .8)
  expect_identical(ownership_table(nested, edit), ownership_table(simulate(nested, edit)))
})
