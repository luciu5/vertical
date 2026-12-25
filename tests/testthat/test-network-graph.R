.market_graph_fixture <- function() {
  m <- data.frame(id = c("mill", "shop", "isolated"), size = c(NA, 100, NA),
                  alpha = c(NA, 1, NA), outside = c(TRUE, FALSE, TRUE))
  p <- data.frame(id = c("x", "y", "z"), market = c("mill", "mill", "shop"),
                  owner = letters[1:3], cost = 1, price = c(NA, NA, 5),
                  delta = c(NA, NA, 3))
  g <- data.frame(product = "z", category = "grain", model = "ces", elasticity = 3)
  e <- data.frame(id = c("xz", "yz"), input = c("x", "y"), output = "z",
                  category = "grain", price = c(1, 2), weight = 1)
  list(markets = m, products = p, categories = g, edges = e)
}

test_that("a market arc covers several contracts and preserves isolates", {
  x <- .market_graph_fixture()
  graph <- igraph::graph_from_literal(mill -+ shop, isolated)
  for (field in c("size", "alpha", "outside"))
    graph <- igraph::set_vertex_attr(graph, field, value = x$markets[[field]])
  graph <- igraph::set_vertex_attr(graph, "color", value = "blue")
  graph <- igraph::set_edge_attr(graph, "color", value = "red")
  expected <- do.call(supply_chain, x)
  x$markets <- graph
  expect_identical(do.call(supply_chain, x), expected)
})

test_that("attributed parallel arcs are checked individually by ID", {
  x <- .market_graph_fixture()
  graph <- igraph::graph_from_data_frame(
    data.frame(from = "mill", to = "shop", x$edges), vertices = x$markets)
  expected <- do.call(supply_chain, x)
  expect_identical(supply_chain(graph, x$products, x$categories), expected)
  rev_edges <- x$edges[2:1, ]
  expect_identical(supply_chain(graph, x$products, x$categories, rev_edges)$used,
                   rev_edges$id)
  bad <- igraph::set_edge_attr(graph, "price", value = c(1, 9))
  expect_error(supply_chain(bad, x$products, x$categories, x$edges), "price")
  bad <- igraph::set_edge_attr(graph, "id", value = c("xz", "missing"))
  expect_error(supply_chain(bad, x$products, x$categories, x$edges), "edge IDs")
  bad <- igraph::set_edge_attr(graph, "input", value = c("x", "z"))
  expect_error(supply_chain(bad, x$products, x$categories), "direction")
})

test_that("unnamed trees and stars use character vertex indices", {
  p <- data.frame(id = letters[1:3], market = as.character(1:3),
                  owner = LETTERS[1:3], cost = 1, price = c(5, NA, NA),
                  delta = c(3, NA, NA))
  g <- data.frame(product = "a", category = "grain", model = "ces", elasticity = 3)
  e <- data.frame(id = c("ba", "ca"), input = c("b", "c"), output = "a",
                  category = "grain", price = 2, weight = 1)
  for (graph in list(igraph::make_tree(3, mode = "in"), igraph::make_star(3, mode = "in"))) {
    graph <- igraph::set_vertex_attr(graph, "size", value = c(100, NA, NA))
    graph <- igraph::set_vertex_attr(graph, "alpha", value = c(1, NA, NA))
    chain <- supply_chain(graph, p, g, e)
    expect_identical(chain$markets$id, as.character(1:3))
    expect_identical(chain$used, e$id)
  }
  single <- supply_chain(igraph::make_empty_graph(3), p[2:3, ])
  expect_identical(single$markets$id, as.character(1:3))
})

test_that("market graphs reject cycles, ambiguous contracts and missing arcs", {
  x <- .market_graph_fixture()
  build <- function(graph) supply_chain(graph, x$products, x$categories, x$edges)
  expect_error(build(igraph::graph_from_literal(mill -- shop)), "directed")
  expect_error(build(igraph::graph_from_literal(mill -+ shop -+ mill)), "cycle")
  expect_error(build(igraph::graph_from_literal(mill -+ mill, simplify = FALSE)), "self-loop")
  expect_error(build(igraph::graph_from_literal(shop -+ mill)), "directed igraph arcs")
  expect_error(build(igraph::graph_from_literal(mill -+ shop -+ port)), "directed igraph arcs")
  graph <- igraph::graph_from_literal(mill -+ shop)
  expect_error(supply_chain(graph, x$products, x$categories), "product edges")
  expect_error(build(graph), "Final markets")
  graph <- igraph::graph_from_data_frame(data.frame(from = rep("mill", 3), to = "shop"))
  expect_error(build(graph), "Parallel")
})
