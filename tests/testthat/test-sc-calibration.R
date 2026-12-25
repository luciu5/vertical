test_that("labelled linked observations recover markups and physical costs", {
  # Distinct single-product firms, unit sensitivity and equal bargaining
  # weights imply equal dollar markups at both stages.
  s <- c(a = .1, b = .15, c = .25)
  markup <- 1 / (1 - s)
  w <- 2 + markup
  p <- 1 + w + markup
  labels <- c("b", "c", "a")
  for (constraint in c("global", "wholesaler", "retailer", "pair")) {
    net <- observed_network(s[labels], p[labels], (markup / p)[labels], paste0("D", labels),
      w[labels], (markup / w)[labels], paste0("U", labels), constrain = constraint,
      insideSize = 50, labels = labels)
    net$observations <- net$observations[3:1, ]
    fit <- do.call(calibrate_model, net)
    state <- chain_state(fit)
    graph <- state$chain
    expect_equal(graph$products$cost, rep(c(2, 1), each = 3))
    expect_equal(graph$markets$alpha[2], 1)
    expect_equal(graph$edges$id, paste0("e", labels))
    expect_equal(graph$edges$power, rep(.5, 3))
    expect_equal(unname(state$final[paste0("d", labels)]), unname(100 * s[labels]))
  }
})

test_that("linked calibration distinguishes internal transfers from agreements", {
  net <- with(republicSantek, observed_network(volume / sum(volume), collectionPrice,
    collectionMargin / collectionPrice, collection, disposalPrice,
    ifelse(disposal == collection, NA, disposalMargin / disposalPrice),
    disposal, constrain = "wholesaler"))
  fit <- calibrate(net$spec, observations = net$observations, constrain = net$constrain)
  graph <- chain_state(fit)$chain
  info <- fit@diagnostics$calibration
  expect_equal(graph$edges$power[c(2, 3, 4, 5)], rep(.99, 4))
  expect_equal(info$binding[2], "upper")
  expect_true(is.na(graph$edges$power[1]))
  expect_false(info$supported[1])
  expect_equal(which(graph$edges$conduct == "internal"), c(1, 3, 7))
  expect_equal(graph$products$cost[c(1, 3, 7)], c(42, 16, 11))
})

test_that("linked calibration validates observation alignment and market size", {
  s <- rep(.5 - 1e-13, 2)
  net <- observed_network(s, c(7, 7), rep(2 / 7, 2), c("A", "B"),
    c(3, 3), rep(2 / 3, 2), c("C", "D"))
  spec <- net$spec
  obs <- net$observations
  fit <- calibrate(spec, obs)
  expect_true(chain_state(fit)$chain$markets$outside[2])
  expect_error(specify_model(spec), "observations")
  expect_error(calibrate(spec, obs[1, ]), "once per edge")
  expect_error(calibrate(spec, transform(obs, edge = "e1")), "once per edge")
  expect_error(calibrate(spec, transform(obs, marginsUp = NA)), "finite margins")
  expect_error(calibrate(spec, transform(obs, shares = .5)), "outside option")
  expect_error(calibrate(spec, obs, prices = c(1, 2)), "network prices")
  spec$edges$conduct[1] <- "posted"
  expect_error(calibrate(spec, obs), "two tiers")
})

test_that("calibration respects identifiers, topology, size and technology", {
  s <- c(.1, .15, .25)
  markup <- 1 / (1 - s)
  w <- 2 + markup
  p <- 1 + w + markup
  net <- observed_network(s, p, markup / p, LETTERS[1:3], w, markup / w, letters[1:3])
  g <- net$spec
  g$markets$id <- c("supply", "stores")
  g$products$market <- rep(g$markets$id, each = 3)
  g$markets$size[2] <- 80
  g$categories$elasticity <- 5
  g$products$id <- c(g$edges$input <- letters[1:3], g$edges$output <- LETTERS[1:3])
  g$categories$product <- LETTERS[1:3]
  g$edges$id <- net$observations$edge <- c("first", "middle", "last")
  g$products <- g$products[c(3, 6, 2, 1, 4, 5), ]
  g$edges <- g$edges[c(3, 1, 2), ]
  fit <- calibrate(g, net$observations)
  state <- chain_state(fit)
  expect_equal(state$chain$edges$id, g$edges$id)
  expect_equal(state$chain$categories, g$categories)
  expect_equal(unname(state$final[LETTERS[1:3]]), 80 * s)
  expect_equal(state$chain$products$cost, c(2, 1, 2, 2, 1, 1))
  expect_false("calibrate_chain" %in% getNamespaceExports("vertical"))
})
