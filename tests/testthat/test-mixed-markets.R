test_that("input-market rules apply to new and embedded contracts", {
  m <- data.frame(id = c("parts", "buyers"), size = c(NA, 50), alpha = c(NA, 1),
                  supply = c("bargain", "auction2nd"))
  p <- data.frame(id = c("a", "b", "x"), market = c("parts", "parts", "buyers"),
                  cost = 1, owner = letters[1:3], delta = c(NA, NA, 4))
  g <- data.frame(product = "x", category = "input", model = "ces", elasticity = 4)
  e <- data.frame(id = "ax", input = "a", output = "x", category = "input",
                  weight = 1, power = .5, price = 1.5)
  graph <- igraph::graph_from_data_frame(data.frame(from = "parts", to = "buyers", e),
                                         vertices = m)
  spec <- supply_chain(graph, p, g)
  expect_identical(spec, supply_chain(m, p, g, e))
  expect_identical(spec$edges$conduct, "bargain")
  entry <- transform(e, id = "bx", input = "b")
  expect_identical(.sc_edit(spec, connect = entry)$edges$conduct, rep("bargain", 2))
  expect_error(supply_chain(m, p, g, transform(e, conduct = "posted")), "conflicts")
  fit <- specify_model(spec)
  state <- chain_state(fit)
  # Equal gains per unit at a dedicated bilateral agreement.
  expect_equal(state$delivered[["ax"]] - 1, state$prices[["retail:x"]] -
                 state$delivered[["ax"]] - 1, tolerance = 1e-6)
  m$supply[1] <- "bertrand"
  posted <- specify_model(supply_chain(m, p, g, transform(e, power = NA_real_)))
  s <- chain_state(posted)
  expect_equal(s$delivered[["ax"]] - 1, 1 / (1 - s$final[["x"]] / 50),
               tolerance = 1e-6)
})

test_that("nested Bertrand and procurement share a strategic input across three tiers", {
  m <- data.frame(id = c("raw", "parts", "store", "bid"), size = c(NA, NA, 100, 50),
                  alpha = c(NA, NA, 1, 1.3), demand = c(NA, NA, "logit_nests", "logit"),
                  supply = c(NA, "bertrand", "bertrand", "auction2nd"))
  p <- data.frame(id = letters[1:8], market = rep(m$id, c(1, 2, 3, 2)), cost = .5,
                  price = c(NA, NA, NA, 3, 3, 3, NA, NA), delta = c(NA, NA, NA, rep(3, 5)),
                  nest = c(NA, NA, NA, "L", "L", "R", NA, NA),
                  sigma = c(NA, NA, NA, .6, .6, 1, NA, NA))
  g <- data.frame(product = p$id[-1], category = "input", model = "ces", elasticity = 4)
  e <- data.frame(input = c("a", "a", rep(c("b","c"), each = 5)),
                  output = c("b", "c", rep(letters[4:8], 2)), category = "input",
                  price = 1, weight = c(1, 1, rep(.5, 10)),
                  conduct = c("outside", "outside", rep("posted", 10)))
  e$id <- paste0(e$input, e$output)
  e$control <- ifelse(e$input == "a", e$id, e$input)
  spec <- supply_chain(m, p, g, e, ownerPre = p$id)
  game <- .sc_game(spec)
  z <- game$start
  base <- game$account(z)
  for (i in seq_along(z)) {
    h <- numeric(length(z))
    h[i] <- 1e-5
    up <- game$account(z + h)
    down <- game$account(z - h)
    expect_equal(base$dq[, i], (up$quantities - down$quantities) / 2e-5, tolerance = 1e-6)
    change <- (up$profits - down$profits) / 2e-5
    expect_equal(base$gradient[[i]], change[[game$owner[i]]], tolerance = 1e-6)
  }
  fit <- specify_model(spec)
  loss <- chain_change(disconnect = "bg")
  restoration <- chain_change(restore = "bg")
  path <- simulate(fit, add_step(loss, restoration))
  interim <- chain_state(antitrust::result_at(path, 1))
  expect_false("bg" %in% interim$chain$used)
  expect_gt(abs(interim$prices[["retail:d"]] - chain_state(fit)$prices[["retail:d"]]), 1e-5)
  expect_equal(chain_state(path)$prices, chain_state(fit)$prices, tolerance = 1e-6)
  change <- chain_state(simulate(path, counterfactual(costs = c(g = -.1, d = -.1))))
  expect_equal(change$chain$products$cost[c(7, 4)], c(.4, .45))
  expect_equal(unname(change$quantities["a"]), sum(change$quantities[c("b", "c")]))
})

test_that("the general equilibrium reproduces all full-chain market specifications", {
  for (case in c("flat_upstream_horizontal", "nested_bertrand", "second_score")) {
    a <- vertical_case_args(case)
    net <- with(a, observed_network(sharesDown, pricesDown, marginsDown, ownerPreDown,
                                    pricesUp, marginsUp, ownerPreUp, insideSize = insideSize))
    m <- net$spec$markets
    m$demand[2] <- if (is.null(a$nests)) "logit" else "logit_nests"
    m$supply[2] <- if (case == "second_score") "auction2nd" else "bertrand"
    net$spec$markets <- m
    net$observations$nests <- a$nests
    opts <- a[intersect(names(a), c("priceOutside", "sigma"))]
    fit <- suppressWarnings(do.call(calibrate, c(list(net$spec, net$observations), opts)))
    merger <- counterfactual(ownership = list(up = rep("U1", 4), down = a$ownerPostDown))
    post <- suppressWarnings(simulate(fit, merger))
    for (state in list(chain_state(fit), chain_state(post))) {
      # Resolve using only economic primitives. Perturb all starting
      # quotes so an untested pass-through of stored prices cannot pass.
      chain <- state$chain
      chain$edges$price <- chain$edges$price * 1.01
      chain$products$price <- chain$products$price * .99
      solved <- .sc_solve(chain)
      expect_lt(solved$diagnostics$max_residual, 1e-7)
      expect_equal(solved$prices[names(state$prices)], state$prices, tolerance = 1e-6)
      expect_equal(solved$flows, state$flows, tolerance = 1e-6)
      expect_equal(solved$profits, state$profits, tolerance = 1e-6)
    }
  }
})
