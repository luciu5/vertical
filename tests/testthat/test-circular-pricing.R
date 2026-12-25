# A posts one quote to B. B sells to consumers and supplies A at a fixed
# price. C is an independent alternative for B.
.loop_spec <- function(a = 1, b = .5, w = 3) {
  m <- data.frame(id = c("source", "final"), size = c(NA, 2), alpha = c(NA, 1))
  p <- data.frame(id = LETTERS[1:3], owner = LETTERS[1:3],
                  market = c("source", "final", "source"),
                  cost = c(1.25 - b, .5, 1), delta = c(NA, 4, NA), price = c(NA, 4, NA))
  g <- data.frame(product = c("B", "A"), category = "raw", model = c("logit", "ces"),
                  requirement = c(a, b), K = c(log(2), 0), elasticity = c(1, 3))
  e <- data.frame(id = c("AB", "CB", "BA"), input = c("A","C","B"),
                  output = c("B","B","A"), category = "raw", meanval = c(0,0,NA),
                  price = c(w, 3, 1), weight = c(NA, NA, 1),
                  conduct = c("posted", "outside", "outside"))
  supply_chain(m, p, g, e, circular = TRUE)
}

test_that("a return flow reverses the local incentive at fixed retail prices", {
  game <- .sc_game(.loop_spec(), screen = TRUE)
  s <- game$evaluate()
  expect_null(game$local_trials(s)(2))
  reduced <- game$reduced_trials(s)(2)
  expect_equal(unname(reduced(game$start[2])[[2]]), -1/9)
  expect_equal(unname(reduced(2.4)[[1]]), game$account(c(4, 2.4))$profits[["A"]])
  expect_equal(unname(s$gradient[2]), -1/9)
  expect_equal(unname(s$quantities["B"] * (.5 - 1.75 * .25)), 1/12)
  for (i in seq_along(game$start)) {
    h <- numeric(length(game$start))
    h[i] <- 1e-5
    hi <- game$evaluate(game$start+h)
    lo <- game$evaluate(game$start-h)
    expect_equal((hi$flows-lo$flows)/2e-5, s$dx[,i], tolerance = 1e-8)
    expect_equal((hi$quantities-lo$quantities)/2e-5, s$dq[,i], tolerance = 1e-8)
    expect_equal(unname((hi$profits-lo$profits)[game$owner[i]]/2e-5),
                 unname(s$gradient[i]), tolerance = 1e-8)
  }
})

test_that("conditional accounting never certifies an unsafe deviation domain", {
  x <- .loop_spec(1.2, 1)
  expect_equal(chain_flows(x)$productivity$certificate, "pointwise")
  expect_error(specify_model(x), "certificate inconclusive")
  expect_gt(chain_flows(.loop_spec(1.2, 1, 1.391))$profits[["A"]], 1900)
  expect_error(chain_flows(.loop_spec(1.2, 1, 1.39)), "Nonproductive")
})

test_that("a certified loop solves and can be broken and restored across shocks", {
  x <- .loop_spec()
  fit <- specify_model(x)
  expect_true(all(checkEquilibrium(fit)$status == "pass"))
  expect_equal(fit@diagnostics$productivity$certificate, "uniform")
  path <- simulate(fit, add_step(add_step(counterfactual(tariff = c(AB = .08)),
    chain_change(disconnect = "AB")), chain_change(restore = "AB")))
  expect_equal(nrow(path@results[[2]]@post$productivity), 0L)
  x$edges$tariff[1] <- .08
  target <- chain_state(specify_model(x))
  actual <- chain_state(path)
  for (k in c("flows", "prices", "quantities", "profits", "surplus"))
    expect_equal(actual[[k]], target[[k]], tolerance = 1e-6)
  expect_true(all(checkEquilibrium(path@results[[3]])$status == "pass"))
  expect_equal(chain_flows(actual$chain)$quantities, actual$quantities)
  expect_true(is.finite(elast(fit, market = "final")[1,1]))
})

test_that("a shared quote can depress a captive intermediate buyer's volume", {
  m <- data.frame(id = c("u","b","c"), size = c(NA,NA,1), alpha = c(NA,NA,1),
                  supply = c(NA,NA,"auction2nd"))
  p <- data.frame(id = LETTERS[1:3], owner = LETTERS[1:3], market = m$id,
                  cost = 1, delta = c(NA,NA,4))
  g <- data.frame(product = c("B","C","C","B"), category = c("a","a","b","c"),
                  requirement = c(1,1,.5,.25), model = "ces", elasticity = 3)
  e <- data.frame(id = letters[1:4], input = c("A","A","B","C"), output = g$product,
                  category = g$category, weight = 1, price = 2,
                  conduct = c("posted","posted","outside","outside"),
                  control = c("w","w","b","c"))
  for (feedback in c(FALSE, TRUE)) {
    k <- if (feedback) 1:4 else 1:3
    x <- supply_chain(m, p, g[k,], e[k,], circular = feedback)
    game <- .sc_game(x, screen = TRUE)
    expect_null(game$reduced_trials)
    expect_lt(game$evaluate(30)$profits["A"], game$evaluate(2)$profits["A"])
    expect_lt(specify_model(x)@diagnostics$max_residual, 1e-7)
  }
})

test_that("forcing block accounting reproduces the DAG across market orderings", {
  dag <- fake_network(igraph::graph_from_literal(a -+ b, b -+ c, a -+ c), seed = 92)
  block <- supply_chain(dag$markets[3:1, ], dag$products, dag$categories,
                        dag$edges, circular = TRUE)
  orig <- chain_state(specify_model(dag))
  alt <- chain_state(specify_model(block))
  for (k in c("prices","flows","profits","quantities","gradient","dq","dx"))
    expect_equal(alt[[k]], orig[[k]], tolerance = 1e-8)
})
