test_that("retail Logit prices reflect ownership and remove inactive equations", {
  m <- data.frame(id = "m", size = 100, alpha = 1)
  p <- data.frame(id = c("x", "y"), market = "m", owner = c("X", "Y"),
                  cost = 1, price = 2, delta = 3 - log(2))
  fit <- .sc_solve(supply_chain(m, p))
  expect_equal(unname(fit$prices), unname(1 + 1 / (1 - fit$final / 100)))
  p$owner <- "XY"
  merged <- .sc_solve(supply_chain(m, p))
  expect_equal(unname(merged$prices), c(3, 3))
  expect_equal(merged$profits[["XY"]], 100)
  expect_equal(merged$surplus[["m"]], 100 * log(2))
  expect_true(merged$diagnostics$curvature[["XY"]] < 0)
  p$active <- FALSE
  empty <- .sc_solve(supply_chain(m, p))
  expect_length(empty$prices, 0L)
  expect_equal(sum(empty$quantities), 0)
})

test_that("a sharp CES screen distinguishes removal from a failed iteration", {
  m <- data.frame(id = c("u", "d"), size = c(NA, 100), alpha = c(NA, 1))
  p <- data.frame(id = LETTERS[1:4], owner = LETTERS[1:4], cost = 1,
                  market = c("u", "u", "u", "d"), price = c(NA, NA, NA, 8),
                  delta = c(NA, NA, NA, 9))
  g <- data.frame(product = "D", category = "c", model = "ces", elasticity = 1.8)
  e <- data.frame(id = letters[1:3], input = LETTERS[1:3], output = "D",
                  category = "c", weight = 1 / 3, price = 3)
  fit <- .sc_solve(supply_chain(m, p, g, e))
  expect_equal(fit$chain$edges$price, rep(6, 3))
  expect_equal(unname(fit$flows), rep(50 / 3, 3))
  expect_error(.sc_solve(supply_chain(m, p, g, e[1:2, ])), "No finite CES")
  expect_error(.sc_solve(supply_chain(m, p, g, e[1, ])), "captive")
})

test_that("skip-tier recapture and flow derivatives hold at fixed rival prices", {
  m <- data.frame(id = c("u", "b", "d"), size = c(NA, NA, 100), alpha = c(NA, NA, 1))
  p <- data.frame(id = c("U", "A", "B", "D"), owner = c("UD", "A", "B", "UD"),
                  market = c("u", "u", "b", "d"), cost = 1,
                  price = c(NA, NA, NA, 4), delta = c(NA, NA, NA, 4))
  g <- data.frame(product = c("B", "D"), category = "c", model = "ces",
                  elasticity = 4, requirement = c(1, .5))
  e <- data.frame(id = c("ub", "ab", "bd"), input = c("U", "A", "B"),
                  output = c("B", "B", "D"), category = "c", weight = c(.5, .5, 1),
                  price = c(2, 2, 4), conduct = c("posted", "posted", "outside"))
  game <- .sc_game(supply_chain(m, p, g, e))
  fit <- game$evaluate()
  expect_equal(fit$gradient[["retail:D"]], 18.75)
  expect_equal(fit$gradient[["posted:ub"]], 0)
  for (eps in c(1e-4, 1e-5)) {
    direction <- eps * (names(game$start) == "posted:ub")
    high <- game$evaluate(game$start + direction)
    low <- game$evaluate(game$start - direction)
    expect_equal((high$quantities - low$quantities) / (2 * eps), fit$dq[, "posted:ub"])
    expect_equal((high$flows - low$flows) / (2 * eps), fit$dx[, "posted:ub"])
  }
  # A mandatory internal purchase cancels, while a specific duty remains.
  p$owner[3] <- "UD"
  e$conduct[c(1, 3)] <- "internal"
  e$duty <- c(0, 0, .2)
  first <- .sc_evaluate(supply_chain(m, p, g, e))
  e$price[3] <- 10
  second <- .sc_evaluate(supply_chain(m, p, g, e))
  expect_equal(second$profits, first$profits)
  expect_equal(second$gradient, first$gradient)
  expect_equal(second$duties[["bd"]], 5)
})

test_that("large unilateral cuts and increases reject stationary common quotes", {
  for (size in c(1, 8, 26.7)) {
    cut <- size == 1
    q <- c(size, 1)
    r <- if (cut) c(.99, .01) else c(.25, .999999)
    wa <- if (cut) 1 + 1 / .0198 else 3
    wb <- if (cut) wa else 5
    ca <- wa - sum(q * r) / sum(q * r * (1 - r))
    suppliers <- if (cut) c("A", "B") else c("A", "B", "C")
    cb <- if (cut) 1 else wb - 1 / r
    price <- 1 + 12 + wb + log(1 - r) + 2
    m <- data.frame(id = c("u", "x", "y"), size = c(NA, 2 * q), alpha = c(NA, 1, 1))
    n <- length(suppliers)
    ids <- c(suppliers, "X", "Y")
    p <- data.frame(id = ids, owner = ids, market = c(rep("u", n), "x", "y"),
                    cost = c(ca, cb, 1, 1), price = c(rep(NA, n), price))
    p$delta <- p$price
    g <- data.frame(product = c("X", "Y"), category = "c", model = "logit",
                    elasticity = 1, K = 12)
    e <- data.frame(id = letters[1:4], input = c("A", "A", "B", if (cut) "B" else "C"),
                    output = c("X", "Y"), category = "c", price = c(wa, wa, wb, wb),
                    meanval = c(wa - wb + stats::qlogis(r), 0, 0))
    e$control <- e$input
    chain <- supply_chain(m, p, g, e)
    game <- .sc_game(chain)
    fit <- game$evaluate()
    expect_lt(max(abs(fit$residual)), 1e-7)
    trial <- game$start
    trial["posted:A"] <- if (cut) wa - 6 else if (size == 8) 12 else 14.34
    expect_gt(game$evaluate(trial)$profits[["A"]], fit$profits[["A"]])
    expect_error(.sc_solve(chain), "profitable deviation for A")
  }
})

test_that("positive tiny fringe shares survive and idle common quotes stay in sync", {
  m <- data.frame(id = c("u", "d"), size = c(NA, 100), alpha = c(NA, 1))
  p <- data.frame(id = LETTERS[1:4], owner = LETTERS[1:4],
                  market = c("u", "u", "d", "d"), cost = c(.5, 1 - 1 / 1998, 1, 1),
                  price = c(NA, NA, 4, 4), delta = c(NA, NA, 4, 4))
  g <- data.frame(product = c("C", "D"), category = "c", model = "ces",
                  elasticity = 2000)
  e <- data.frame(id = letters[1:4], input = c("A", "B"), output = c("C", "C", "D", "D"),
                  category = "c", weight = c(.999, .001), price = 1,
                  control = c("A", "B"), active = c(TRUE, TRUE, FALSE, FALSE))
  fit <- .sc_solve(supply_chain(m, p, g, e))
  expect_equal(unname(fit$flows), c(49.95, .05, 0, 0))
  expect_equal(fit$chain$edges$price, rep(1, 4))
  g$elasticity <- 4
  e$weight <- .5
  fit <- .sc_solve(supply_chain(m, p, g, e))
  expect_gt(max(abs(fit$chain$edges$price - 1)), .1)
  expect_identical(fit$chain$edges$price[1:2], fit$chain$edges$price[3:4])
  restored <- .sc_solve(.sc_edit(fit$chain, restore = c("c", "d")))
  expect_equal(restored$chain$edges$price, fit$chain$edges$price)
  expect_equal(restored$flows[["a"]], restored$flows[["c"]])
})

test_that("gross ad valorem and specific duties balance the network accounts", {
  m <- data.frame(id = c("u", "d"), size = c(NA, 100), alpha = c(NA, 1))
  p <- data.frame(id = LETTERS[1:3], owner = LETTERS[1:3], market = c("u", "u", "d"),
                  cost = 1, price = c(NA, NA, 5), delta = c(NA, NA, 5))
  g <- data.frame(product = "C", category = "c", model = "ces", elasticity = 4)
  e <- data.frame(id = c("a", "b"), input = c("A", "B"), output = "C", category = "c",
                  weight = .5, price = 2, tariff = c(.2, 0), duty = c(.1, 0))
  game <- .sc_game(supply_chain(m, p, g, e))
  fit <- game$evaluate()
  expect_equal(fit$delivered[["a"]], 2 * 1.25 + .1)
  expect_equal(fit$profits[["A"]], fit$flows[["a"]])
  expect_equal(fit$duties[["a"]], .6 * fit$flows[["a"]])
  expect_equal(sum(fit$profits) + sum(fit$duties) + sum(fit$quantities),
               5 * fit$final[["C"]])
  step <- 1e-5 * (names(game$start) == "posted:a")
  high <- game$evaluate(game$start + step)
  low <- game$evaluate(game$start - step)
  expect_equal((high$profits[["A"]] - low$profits[["A"]]) / 2e-5,
               fit$gradient[["posted:a"]])
  e$conduct <- c("cournot", "outside")
  expect_error(.sc_solve(supply_chain(m, p, g, e)), "Joint Cournot")
})

.sc_pair_fixture <- function() {
  shares <- c(.15, .20)
  wholesale <- c(1, 1.2) + 1 / (1 - shares)
  retail <- wholesale + c(.5, .6) + 1 / (1 - shares)
  m <- data.frame(id = c("u", "d"), size = c(NA, 100), alpha = c(NA, 1))
  p <- data.frame(id = LETTERS[1:4], owner = LETTERS[1:4], market = c("u", "u", "d", "d"),
                  cost = c(1, 1.2, .5, .6), price = c(NA, NA, retail),
                  delta = c(NA, NA, retail + log(shares / .65)))
  g <- data.frame(product = c("C", "D"), category = "c", model = "ces", elasticity = 4)
  e <- data.frame(id = c("a", "b"), input = c("A", "B"), output = c("C", "D"),
                  category = "c", price = wholesale, weight = 1, conduct = "bargain",
                  power = .5)
  supply_chain(m, p, g, e)
}

test_that("two-tier bargaining matches the independent Logit fixture after a cost shock", {
  chain <- .sc_pair_fixture()
  fit <- .sc_solve(chain)
  expect_equal(unname(fit$prices), c(chain$products$price[3:4], chain$edges$price))
  expect_equal(fit$bargaining$buyer_gain, fit$bargaining$supplier_gain)
  expect_equal(fit$bargaining$buyer_fallback, c(0, 0))
  expect_equal(fit$bargaining$supplier_fallback, c(0, 0))

  chain$products$cost[1] <- 1.1
  post <- .sc_solve(chain)
  # Independent best-response iteration in test-independent-bargaining.R.
  expect_equal(unname(post$prices), c(3.9278268018, 4.3045539219, 2.2639134009, 2.4522769609),
               tolerance = 1e-8)
  expect_equal(unname(post$final[3:4]) / 100, c(.14082955035, .20145460533), tolerance = 1e-8)
  expect_true(post$diagnostics$bargaining$a$curvature < 0)
  expect_false("A" %in% names(post$diagnostics$deviations))

  chain$edges$tariff[1] <- .2
  chain$edges$power[1] <- .4
  taxed <- .sc_solve(chain)
  b <- taxed$bargaining
  expect_equal(.4 * b$supplier_gain[1], .6 * b$buyer_gain[1] * .8)
  expect_equal(b$buyer_derivative[1], -taxed$flows[["a"]] / .8)
})

test_that("disagreement reallocates demand to other products of the same owner", {
  chain <- .sc_pair_fixture()
  chain$products$owner[4] <- "C"
  fit <- .sc_evaluate(chain)
  # Losing C removes its final good, but D retains its price and agreement.
  expect_equal(fit$bargaining$buyer_fallback[1], 100 * .20 / (1 - .15) * 1.25)
  expect_equal(fit$bargaining$buyer_gain[1],
               fit$profits[["C"]] - fit$bargaining$buyer_fallback[1])
  expect_equal(chain$used, c("a", "b"))
})

test_that("a mixed CES disagreement uses replacement supply at a fixed posted quote", {
  chain <- .sc_pair_fixture()
  e <- chain$edges
  e$conduct[2] <- "posted"
  e$power[2] <- NA_real_
  e$output <- "C"
  e$weight <- .5
  mixed <- supply_chain(chain$markets, chain$products[1:3, ], chain$categories[1, ], e)
  fit <- .sc_solve(mixed)
  b <- fit$bargaining
  price <- fit$prices[["retail:C"]]
  w <- fit$prices[["posted:b"]]
  q <- fit$final[["C"]]
  expect_equal(b$buyer_fallback, q * (price - .5 - w * .5^(-1 / 3)))
  expect_equal(b$supplier_fallback, 0)
  expect_equal(b$buyer_derivative, -fit$flows[["a"]])
  expect_true(all(c(b$supplier_gain, b$buyer_gain) > 0))
  expect_equal((w - 1.2) / w, 1 / (4 * (1 - w * fit$flows[["b"]] /
    sum(fit$flows * fit$chain$edges$price))))
  game <- .sc_game(fit$chain)
  step <- 1e-5 * (names(game$start) == "bargain:a")
  high <- game$evaluate(game$start + step)$bargaining
  low <- game$evaluate(game$start - step)$bargaining
  expect_equal((high$supplier_gain - low$supplier_gain) / 2e-5, b$supplier_derivative)
  expect_equal((high$buyer_gain - low$buyer_gain) / 2e-5, b$buyer_derivative)
  expect_equal((high$log_nash - low$log_nash) / 2e-5, 0, tolerance = 1e-7)
})

test_that("negotiated controls require bilateral rights and positive participation", {
  chain <- .sc_pair_fixture()
  chain$edges$price[1] <- .9
  game <- .sc_game(chain)
  expect_error(.sc_check_agreements(game, game$evaluate(), 1e-7, 1e-7), "positive gains")
  e <- chain$edges
  e$control <- "pooled"
  expect_error(supply_chain(chain$markets, chain$products, chain$categories, e), "Shared")
})

test_that("curvature probes remain inside a narrow participation interval", {
  chain <- .sc_pair_fixture()
  chain$edges$power[1] <- .999999
  fit <- .sc_solve(chain)
  expect_gt(fit$bargaining$supplier_gain[1], 0)
  expect_true(is.finite(fit$diagnostics$bargaining$a$curvature))
})

test_that("positive delivered costs under tariffs preserve the sharp CES bound", {
  m <- data.frame(id = c("u","d"), size = c(NA,2), alpha = c(NA,1))
  p <- data.frame(id = LETTERS[1:3], owner = LETTERS[1:3], market = c("u","u","d"),
                  cost = c(1e-10,1e-10,1), price = c(NA,NA,4), delta = c(NA,NA,4))
  g <- data.frame(product = "C", category = "can", model = "ces", elasticity = 2)
  e <- data.frame(id = c("a","b"), input = c("A","B"), output = "C", category = "can",
                  price = .5, tariff = .5, weight = .5)
  chain <- supply_chain(m,p,g,e)
  expect_lt(max(abs(.sc_evaluate(chain)$residual)), 1e-7)
  expect_error(specify_model(chain), "No finite CES")
})
