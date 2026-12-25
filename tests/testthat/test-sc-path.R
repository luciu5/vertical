sc_example <- function() {
  markets <- data.frame(id = c("cans", "drinks"), size = c(NA, 100), alpha = c(NA, 1))
  products <- data.frame(id = c("A","B","C","D","X"), owner = c("A","B","C","D","X"),
    market = c(rep("cans",4), "drinks"), price = c(rep(NA,4), 4),
    cost = 1, delta = c(rep(NA,4),4))
  categories <- data.frame(product = "X", category = "can", model = "ces", elasticity = 4)
  edges <- data.frame(id = letters[1:3], input = LETTERS[1:3], output = "X",
                      category = "can", price = 1.6, weight = 1/3)
  supply_chain(markets, products, categories, edges)
}

test_that("supply-chain paths solve jointly, resume and branch without recalibration", {
  fit <- specify_model(sc_example())
  shock <- counterfactual(tariff = c(a = .1), label = "Tariff")
  merger <- counterfactual(ownership = c(B = "A"), label = "Merger")
  saving <- counterfactual(costs = c(A = -.1))
  joint <- simulate(fit, combine_counterfactuals(shock, merger))
  steps <- add_step(shock, merger)
  path <- simulate(fit, steps)
  expect_equal(chain_state(joint)$prices, chain_state(path)$prices, tolerance = 1e-6)
  expect_equal(chain_state(path, TRUE), chain_state(fit))
  expect_equal(antitrust::result_at(path, "Merger")@pre, path@results[[1]]@post)
  expect_true(nrow(antitrust::compare(path)) > 0)
  saved <- unserialize(serialize(path, NULL))
  ext <- simulate(saved, add_step(saving, saving))
  all <- simulate(fit, add_step(add_step(steps, saving), saving))
  expect_equal(ext@results, all@results)
  expect_equal(chain_state(ext)$chain$products$cost[1], .81)
  expect_equal(chain_state(saved)$chain$products$cost[1], 1)
  expect_equal(chain_state(ext)$chain$edges$tariff[1], .1)
  expect_error(simulate(saved, chain_change(disconnect = "c")), "captive")
  expect_error(simulate(fit, counterfactual(quota = 1)), "Unsupported")
  expect_error(simulate(fit, counterfactual(costs = 1)), "known IDs")
})

test_that("supplier entry, exit and vertical separation preserve economic identities", {
  fit <- specify_model(sc_example())
  entrant <- data.frame(id = "d", input = "D", output = "X", category = "can",
                        price = 1.6, share = .25)
  entry <- chain_change(connect = entrant)
  result <- simulate(fit, add_step(entry, chain_change(disconnect = "a")))
  expect_equal(chain_state(result)$flows[["a"]], 0)
  expect_equal(chain_state(result)$chain$edges$weight[4], 1/3, tolerance = 1e-6)
  undo <- simulate(result, chain_change(restore = "a", disconnect = "d"))
  expect_equal(chain_state(undo)$prices, chain_state(fit)$prices, tolerance = 1e-6)
  vi <- combine_counterfactuals(counterfactual(ownership = c(A = "X")),
                                chain_change(valuation = c(a = 1)))
  expect_error(simulate(fit, counterfactual(ownership = c(A = "X"))), "internal")
  separated <- simulate(fit, add_step(vi, ownership = c(A = "A")))
  expect_equal(chain_state(separated)$prices, chain_state(fit)$prices, tolerance = 1e-6)
  expect_equal(separated@results[[1]]@post$chain$edges$conduct[1], "internal")
})

test_that("calibration recovers costs at observed prices and rejects unidentified costs", {
  observed <- chain_state(specify_model(sc_example()))$chain
  observed$products$cost <- rep(.5,5)
  fit <- calibrate_model(observed, recover = c("X","A","B","C"))
  expect_equal(chain_state(fit)$chain$products$cost, c(1,1,1,.5,1), tolerance = 1e-6)
  expect_equal(chain_state(calibrate(observed, recover = c("X","A","B","C"))),
               chain_state(fit))
  expect_error(calibrate_model(observed, recover = "D"), "Unidentified")
})

test_that("reference shares use pre-step quotes even if an input becomes internal", {
  spec <- sc_example()
  entry <- data.frame(id = "d", input = "D", output = "X", category = "can",
                      price = 1.6, share = .25)
  changed <- .sc_apply(spec, list(connect = entry, valuation = c(a = 1),
                                  ownership = c(A = "X")))
  expect_equal(changed$edges$weight[4], 1/3)
  fit <- specify_model(spec)
  first <- simulate(fit, counterfactual(costs = c(A = -.1)))
  path <- simulate(first, counterfactual(costs = c(A = -.1)))
  expect_equal(chain_state(path)$chain$products$cost[1], .81)
})

test_that("a bargaining link survives integration and divestiture", {
  m <- data.frame(id = c("u","d"), size = c(NA,100), alpha = c(NA,1))
  p <- data.frame(id = c("A","X"), market = c("u","d"), owner = c("A","X"),
                  price = c(NA,4), cost = 1, delta = c(NA,4))
  g <- data.frame(product = "X", category = "can", model = "ces", elasticity = 3)
  e <- data.frame(id = "a", input = "A", output = "X", category = "can",
                  conduct = "bargain", price = 2, power = .5, weight = 1)
  fit <- specify_model(supply_chain(m,p,g,e))
  vi <- combine_counterfactuals(counterfactual(ownership = c(A = "X")),
                                chain_change(valuation = c(a = 1)))
  path <- simulate(fit, add_step(vi, ownership = c(A = "A")))
  expect_equal(chain_state(path)$prices, chain_state(fit)$prices, tolerance = 1e-6)
  expect_equal(chain_state(path)$bargaining$power, .5)
  comparison <- antitrust::compare(path, reference = "initial")
  expect_equal(comparison$delta[comparison$outcome == "consumer_welfare" & comparison$step == 2], 0, tolerance = 1e-6)
})
