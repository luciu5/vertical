.circular_graph_fixture <- function() {
  m <- data.frame(id = c("a", "b", "s"), size = c(NA, 100, NA), alpha = c(NA, 1, NA))
  p <- data.frame(id = c("A", "B", "C", "D", "S"), market = c("a", "b", "a", "b", "s"),
                  owner = letters[1:5], cost = 1, price = c(NA, 4, NA, NA, NA),
                  delta = c(NA, 4, NA, NA, NA))
  g <- data.frame(product = c("A", "B", "C", "D", "A"),
                  category = c(rep("feed", 4), "fuel"), requirement = .2,
                  model = "ces", elasticity = 4)
  e <- data.frame(id = c("BA", "AB", "DC", "CD", "SA"),
                  input = c("B", "A", "D", "C", "S"), output = g$product,
                  category = g$category, weight = 1, price = 2, conduct = "outside")
  list(markets = m, products = p, categories = g, edges = e)
}

test_that("cycle opt-in covers data frames, igraph, parallel links and self-loops", {
  d <- .circular_graph_fixture()
  expect_error(do.call(supply_chain, d), "cycle")
  expect_error(do.call(supply_chain, c(d, list(circular = NA))), "logical circular")
  d$circular <- TRUE
  expect_error(do.call(supply_chain, c(d, list(estimate = TRUE))), "estimate")
  x <- do.call(supply_chain, d)
  expect_identical(.sc_rebuild(x), x)
  expect_identical(x$order, d$markets$id)
  expect_output(print(x), "circular production enabled")
  expect_setequal(x$live, c("A", "B", "S"))
  expect_setequal(x$used, c("BA", "AB", "SA"))
  arcs <- data.frame(from = c("b", "a", "b", "a", "s"),
                     to = c("a", "b", "a", "b", "a"), d$edges)
  graph <- igraph::graph_from_data_frame(arcs, vertices = d$markets)
  expect_error(supply_chain(graph, d$products, d$categories), "cycle")
  expect_equal(supply_chain(graph, d$products, d$categories, circular = TRUE), x)
  arcs$from[1] <- "s"
  wrong <- igraph::graph_from_data_frame(arcs, vertices = d$markets)
  expect_error(supply_chain(wrong, d$products, d$categories, circular = TRUE), "endpoints")
  loop <- list(markets = d$markets[2, ], products = d$products[2, ],
               categories = d$categories[2, ], edges = d$edges[2, ], circular = TRUE)
  loop$edges$input <- "B"
  expect_error(do.call(supply_chain, loop), "integrated")
  loop$edges$conduct <- "internal"
  expect_identical(do.call(supply_chain, loop)$live, "B")
})

test_that("shutdown, substitution and restoration propagate around a cycle", {
  d <- .circular_graph_fixture()
  d$circular <- TRUE
  x <- do.call(supply_chain, d)
  lost <- .sc_edit(x, disconnect = "SA")
  expect_length(lost$live, 0)
  expect_length(lost$used, 0)
  expect_identical(.sc_edit(lost, restore = "SA"), x)
  # A second supplier within a category can keep the buyer active.
  extra <- transform(d$edges[2, ], input = "S", id = "SB")
  edited <- .sc_edit(x, connect = extra, disconnect = "SA")
  expect_setequal(edited$live, c("B", "S"))
  expect_identical(edited$used, "SB")
  fresh <- d
  fresh$edges <- rbind(d$edges[-5, ], extra)
  fresh$edges <- fresh$edges[5:1, ]
  fresh$products <- fresh$products[5:1, ]
  fresh$categories <- fresh$categories[5:1, ]
  y <- do.call(supply_chain, fresh)
  expect_setequal(y$live, edited$live)
  expect_setequal(y$used, edited$used)
  d$markets$outside <- FALSE
  expect_error(.sc_edit(do.call(supply_chain, d), disconnect = "SA"),
               "No available final product")
})
