# Observations from the trade-policy vignette. Build the graph directly so
# neither calibration consumes the other fit's estimated parameters.
policy_graph <- function() {
  s <- c(.15, .20, .12, .18)
  m <- 1 / (1 - s)
  w <- c(1, 1.2, .9, 1.1) + m
  p <- w + c(.5, .6, .4, .55) + m
  observed_network(s, p, m / p, paste0("D", 1:4), w, m / w,
                   paste0("U", 1:4), insideSize = 65)
}

test_that("both tariff tiers reproduce the vignette's prices and chain income", {
  graph <- policy_graph()
  fit <- calibrate(graph$spec, graph$observations)
  before <- chain_state(fit)
  dag <- as_vertical_trade_fit(fit)
  expect_identical(chain_state(fit), before)
  expect_false(dag@diagnostics$policy_promotion$recalibrated)
  expect_error(as_vertical_trade_fit(dag), "already")
  expect_error(as_vertical_trade_fit(fit, tariffPre = list(down = .1)), "neutral")
  expect_error(as_vertical_trade_fit(fit, quotaPre = list(up = 1)), "neutral")
  source <- as_vertical_trade_fit(reporting_fit())
  for (t in list(list(up = .02, down = 0), list(up = 0, down = .02),
                 list(up = .1, down = .05))) {
    change <- counterfactual(tariff = t)
    reference <- simulate(source, change)
    result <- simulate(dag, change)
    post <- chain_state(result)
    model <- post$kernel
    expect_equal(unname(post$delivered), unname(reference@up@pricePost), tolerance = 1e-7)
    expect_equal(unname(post$final[paste0("d", 1:4)]),
                 unname(calcQuantities(reference, FALSE)), tolerance = 1e-7)
    expect_equal(unname(model@down@pricePost), unname(reference@down@pricePost),
                 tolerance = 1e-7)
    q <- policy_expect_stationarity(model, t)
    duties <- (t$up * model@up@pricePost + t$down * model@down@pricePost) * q
    expect_equal(unname(post$duties + post$retail_duties), unname(duties))
    expect_equal(sum(post$product_profits) + sum(duties),
      sum((model@down@pricePost - model@up@mcPost - model@down@mcPost) * q),
      tolerance = 1e-7)
  }
})

test_that("DAG quotas assign scarcity rents at the correct tier and retain physical anchors", {
  graph <- policy_graph()
  fit <- calibrate(graph$spec, graph$observations, trade = TRUE)
  source <- as_vertical_trade_fit(reporting_fit())
  for (tier in c("up", "down")) {
    quota <- list(up = rep(Inf, 4), down = rep(Inf, 4))
    quota[[tier]] <- c(.8, 2, Inf, Inf)
    change <- counterfactual(quota = quota)
    result <- simulate(fit, change)
    reference <- simulate(source, change)
    model <- chain_state(result)$kernel
    policy_expect_kkt(model, quota, c(15, 20, 12, 18))
    d <- vertical_policy_diagnostics(result)[[tier]]
    expect_equal(unname(d$quantity[1]), 12, tolerance = 1e-7)
    expect_gt(d$shadow_value[1], 0)
    expect_equal(d$shadow_value[2], 0)
    expect_equal(d$shadow_value, vertical_policy_diagnostics(reference)[[tier]]$shadow_value,
                 tolerance = 1e-7)
    expect_equal(unname(model@up@pricePost), unname(reference@up@pricePost),
                 tolerance = 1e-7)
  }
  named <- simulate(fit, counterfactual(tariff = c(e2 = .02), quota = c(d1 = .8)))
  expect_equal(vertical_policy_diagnostics(named)$up$tariff, c(0, .02, 0, 0))
  expect_equal(unname(vertical_policy_diagnostics(named)$down$quantity[1]), 12,
               tolerance = 1e-7)
  path <- simulate(fit, add_step(counterfactual(tariff = list(up = .10)),
    tariff = list(down = .05), costs = list(up = rep(-.01, 4), down = rep(0, 4))))
  resumed <- simulate(path, counterfactual(tariff = list(down = 0),
    quota = list(down = c(.8, Inf, Inf, Inf))))
  expect_equal(unname(vertical_policy_diagnostics(resumed)$down$capacity[1]), 12)
  expect_equal(vertical_policy_diagnostics(resumed, TRUE)$down$tariff, rep(.05, 4))
  expect_equal(vertical_policy_diagnostics(resumed)$up$tariff, rep(.10, 4))
  expect_error(simulate(fit, counterfactual(
    tariff = list(down = .1), quota = list(down = .8))), "same tier")
  expect_error(simulate(fit, counterfactual(
    quota = list(up = .8, down = .8))), "one finite quota tier")
})

test_that("policy uses physical winner shares and nested disagreement quantities", {
  graph <- policy_graph()
  auction <- calibrate(graph$spec, graph$observations, trade = TRUE,
                       variant = "auction2nd", priceOutside = 1)
  expect_equal(unname(vertical_policy_diagnostics(auction)$up$quantity),
               c(15, 20, 12, 18), tolerance = 1e-7)
  tariff <- list(up = .02, down = 0)
  won <- simulate(auction, counterfactual(tariff = tariff))
  q <- policy_expect_stationarity(chain_state(won)$kernel, tariff)
  expect_equal(unname(vertical_policy_diagnostics(won)$up$quantity), unname(q))
  expect_error(simulate(auction, counterfactual(tariff = list(down = .02))),
               "downstream tariffs.*second-score")
  expect_error(simulate(auction, counterfactual(quota = list(up = .8))),
               "finite quotas.*second-score")

  graph$observations$nests <- rep(c("a", "b"), each = 2)
  initial <- calibrate(graph$spec, graph$observations, sigma = .7)
  nested <- as_vertical_trade_fit(initial)
  expect_false(nested@diagnostics$policy_promotion$recalibrated)
  expect_identical(nested@parameters, initial@parameters)
  quota <- list(up = rep(Inf, 4), down = c(.8, Inf, Inf, Inf))
  capped <- simulate(nested, counterfactual(tariff = tariff, quota = quota))
  policy_expect_kkt(chain_state(capped)$kernel, quota, c(15, 20, 12, 18), tariff)
})
