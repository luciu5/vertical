test_that("nested market selectors compile by product and survive sourcing changes", {
  s <- c(.15, .20, .12, .18)
  nests <- c("red", "blue", "red", "blue")
  sigma <- c(red = .4, blue = .7)
  z <- unname(sigma[nests])
  within <- s / ave(s, nests, FUN = sum)
  margin <- z / (1.3 * (1 - (1 - z) * within - z * s))
  w <- 2 + margin
  p <- w + 1 + margin
  net <- observed_network(s, p, margin / p, LETTERS[1:4], w, margin / w, letters[1:4])
  obs <- transform(net$observations, nests = nests)
  legacy <- calibrate(net$spec, obs, sigma = sigma, priceOutside = .3)
  g <- net$spec
  g$markets$demand[2] <- "logit_nests"
  g$markets$supply[2] <- "bertrand"
  g$products$nest[5:8] <- nests
  g$products$sigma[5:8] <- z
  g$products <- g$products[8:1, ]
  fit <- calibrate(g, net$observations[4:1, ], priceOutside = .3)
  expect_equal(chain_state(fit)$kernel, chain_state(legacy)$kernel)
  expect_equal(chain_state(legacy)$chain$products$sigma[5:8], z)
  expect_error(calibrate(g, transform(obs, nests = rev(nests))), "disagree")
  expect_error(calibrate(g, obs, sigma = sigma), "only once")
  edit <- chain_change(connect = data.frame(id = "extra", input = "u2",
    output = "d1", category = "unit", price = 3, share = .1))
  entry <- simulate(fit, edit)
  expect_gt(chain_state(entry)$flows[["extra"]], 0)
  post <- chain_state(entry)
  # Nested inversion with zero outside utility identifies the fitted quality.
  share <- unname(post$final[paste0("d", 1:4)])
  price <- post$chain$products$price[4:1]
  utility <- function(x) log(x / (1 - sum(x))) -
    (1 - z) * log(x / ave(x, nests, FUN = sum))
  expect_equal(utility(share) - utility(s), -1.3 * (price - p), tolerance = 1e-5)
  expect_error(simulate(as_vertical_trade_fit(fit), edit), "fixed sourcing")
  # A linked exit leaves missing reported prices and a singleton nest.
  exited <- simulate(fit, counterfactual(exit = "d3"))
  expect_true(is.na(chain_state(exited)$chain$products$price[2]))
  revised <- chain_state(simulate(exited, edit))
  expect_equal(revised$flows[["e3"]], 0)
  expect_false(any(c("d3", "u3") %in% revised$chain$live))
  expect_equal(revised$chain$products$sigma[4:1], z)
  expect_error(simulate(exited, chain_change(restore = "e3")), "inactive endpoint")
})

test_that("auction selectors preserve bids, additive shocks and buyer welfare on edits", {
  s <- c(.15, .20, .12, .18)
  margin <- -log1p(-s) / s
  w <- 2 + margin
  p <- w + 1 + margin
  net <- observed_network(s, p, margin / p, LETTERS[1:4], w, margin / w, letters[1:4])
  g <- net$spec
  legacy <- calibrate(g, net$observations, variant = "auction2nd", priceOutside = .4)
  g$markets$supply[2] <- "auction2nd"
  fit <- calibrate(g, net$observations, priceOutside = .4)
  expect_equal(chain_state(fit)$kernel, chain_state(legacy)$kernel)
  expect_error(calibrate(g, net$observations, variant = "standard"), "disagree")
  expect_error(calibrate(g, net$observations, normIndex = 2), "outside option")
  merged <- chain_state(simulate(fit, counterfactual(ownership = c(u2 = "a"))))
  expect_equal(merged$chain$edges$power, unname(merged$kernel@up@bargpowerPost))
  expect_lt(max(abs(.sc_evaluate(merged$chain)$residual)), 1e-6)
  shock <- counterfactual(costs = c(d1 = -.1))
  linked <- simulate(fit, shock)
  expect_equal(chain_state(linked)$flows, chain_state(simulate(legacy, shock))$flows)
  edit <- chain_change(connect = data.frame(id = "extra", input = "u2",
    output = "d1", category = "unit", price = 3, share = .1))
  path <- simulate(linked, edit)
  before <- chain_state(linked)
  after <- chain_state(path)
  expect_gt(after$flows[["extra"]], 0)
  alpha <- before$chain$markets$alpha[2]
  # With separate bidders, buyer surplus is the inclusive value less one
  # expected rent per owner. Both are recoverable from winner probabilities.
  surplus <- function(state) {
    q <- state$final[intersect(paste0("d", 1:4), state$chain$live)]
    (-log1p(-sum(q)) + sum(log1p(-q))) / alpha
  }
  expect_equal(CV(final_result(path)), surplus(before) - surplus(after))
  exited <- simulate(fit, counterfactual(exit = "d3"))
  revised <- simulate(exited, edit)
  expect_equal(CV(final_result(revised)), surplus(chain_state(exited)) - surplus(chain_state(revised)))
  expect_equal(chain_state(revised)$flows[["e3"]], 0)
  next_state <- chain_state(simulate(path, shock))
  expect_equal(next_state$chain$products$cost[5], after$chain$products$cost[5] - .1)
  expect_equal(next_state$surplus - after$surplus,
               c(d = surplus(next_state) - surplus(after)))
})
