report_network <- function() {
  m <- data.frame(id = c("parts", "goods"), size = c(50, 100), alpha = 1)
  p <- data.frame(id = c("A", "B", "X", "Y"), market = rep(m$id, each = 2),
                  owner = c("I", "B", "I", "Y"), cost = 1,
                  price = c(3, NA, 4, 4), delta = c(3, NA, 4, 4))
  g <- data.frame(product = c("X", "Y"), category = "input", model = "logit",
                  elasticity = 2, K = .7)
  e <- data.frame(id = c("ax", "bx", "ay"), input = c("A", "B", "A"),
                  output = c("X", "X", "Y"), category = "input", meanval = 0,
                  conduct = c("internal", "posted", "outside"),
                  price = c(.8, 1.5, 1.8), tariff = c(0, .1, .2), duty = c(0, 0, .1))
  supply_chain(m, p, g, e)
}

test_that("network accounts distinguish final sales and each use of a shared input", {
  fit <- specify_model(report_network())
  s <- chain_state(fit)
  prices <- calcPrices(fit)
  expect_named(prices, c("parts", "goods"))
  expect_named(prices$parts, c("A", "ax", "bx", "ay"))
  expect_equal(prices$parts["ay"], c(ay = 2.35))
  expect_equal(calcPrices(fit, net = TRUE, edge = c("ay", "ax")), c(ay = 1.8, ax = .8))
  expect_equal(calcMargins(fit, level = TRUE, edge = "ax"), c(ax = -.2))
  expect_equal(calcMargins(fit, edge = "ay"), c(ay = .8 / 2.35))
  expect_equal(calcMC(fit, market = "goods")["Y"], c(Y = 1 + 2.35 + .7))
  q <- calcQuantities(fit, market = "parts")
  expect_equal(sum(q[c("A", "ax", "ay")]), s$quantities[["A"]])
  expect_equal(calcQuantities(fit, market = TRUE), c(parts = sum(q), goods = sum(s$final[c("X", "Y")])))
  expect_equal(calcShares(fit, edge = "ax"), q["ax"] / sum(q))
  expect_equal(calcShares(fit, market = "goods"), s$final[c("X", "Y")] / 100)
  r <- calcRevenues(fit, market = "parts")
  expect_equal(r, q * prices$parts)
  expect_equal(calcShares(fit, market = "parts", revenue = TRUE), r / sum(r))
  expect_equal(r["ay"] - calcRevenues(fit, net = TRUE, edge = "ay"), s$duties["ay"])
  ps <- calcProducerSurplus(fit)
  expect_equal(sum(ps$parts[c("A", "ax", "ay")]), s$product_profits[["A"]])
  expect_equal(sum(unlist(ps)), sum(s$profits))
  expect_error(calcPrices(fit, market = "goods", edge = "ay"), "edge")
  expect_error(calcMC(fit, market = "missing"), "market")
  expect_error(calcQuantities(fit, edge = c("ax", "ax")), "edge")
})

test_that("disconnected contracts retain identifiers without stale prices or sales", {
  fit <- specify_model(report_network())
  result <- simulate(fit, chain_change(disconnect = "bx"))
  expect_equal(calcPrices(result, TRUE), calcPrices(fit))
  expect_equal(calcPrices(result, FALSE, edge = "bx"), c(bx = NA_real_))
  expect_equal(calcMargins(result, FALSE, edge = "bx"), c(bx = NA_real_))
  for (reader in list(calcQuantities, calcRevenues, calcProducerSurplus, calcShares))
    expect_equal(reader(result, FALSE, edge = "bx"), c(bx = 0))
  expect_equal(sum(unlist(calcProducerSurplus(result, FALSE))), sum(chain_state(result)$profits))
})

test_that("raw edge selectors remain unambiguous when a product has the same ID", {
  spec <- report_network()
  spec$edges$id[1] <- "A"
  fit <- specify_model(spec)
  expect_named(calcPrices(fit, market = "parts"), c("product:A", "edge:A", "edge:bx", "edge:ay"))
  expect_equal(calcPrices(fit, edge = "A"), c(A = .8))
})
