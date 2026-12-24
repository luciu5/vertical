mattress_fit <- function(chain = "retailer", objective = "divisional", nested = FALSE) {
  s <- .8 * c(.163, .088, .749 * c(.4, .6))
  retailer <- rep(c("MF", "Other"), each = 2)
  markup <- 500 / (1 - ave(s, retailer, FUN = sum))
  extra <- if (nested) list(nests = retailer, sigma = .65) else list()
  do.call(calibrate, c(list(demand = if (nested) "logit_nests" else "logit",
    prices = rep(3000, 4), shares = s, margins = markup / 3000,
    ownerPre = retailer, pricesUp = rep(1500, 4), marginsUp = rep(.3, 4),
    ownerPreUp = rep(c("TS", "Rival"), 2), constrain = "wholesaler",
    labels = c("TS.MF", "Rival.MF", "TS.Other", "Rival.Other"),
    chain_level = chain, retailer_objective = objective), extra))
}

integrate_mf <- function() counterfactual(ownership = list(down = c("TS", "TS", "Other", "Other")))

test_that("integrated retail incentives can reverse pass-through while negotiation stays unchanged", {
  f <- mattress_fit()
  expect_warning(div <- simulate(f, integrate_mf()), "Divisional pricing.*TS.MF")
  joint <- update(f, retailer_objective = "consolidated")
  expect_identical(summary(joint)$diagnostics$retailer_objective, "consolidated")
  expect_no_warning(con <- simulate(joint, integrate_mf()))
  negotiated <- simulate(mattress_fit("full"), integrate_mf())
  at_other <- function(x) round(100 * unname(calcPriceDelta(x)$down[3]), 2)
  expect_equal(at_other(div), 1.07)
  expect_equal(at_other(con), -1.71)
  expect_equal(at_other(negotiated), 2.30)
  expect_equal(round(100 * unname(calcPriceDelta(negotiated)$up[3]), 2), 9.72)
  expect_equal(con@up@pricePost, con@up@pricePre)
  expect_true(all(checkEquilibrium(con)$status == "pass"))
  expect_error(as_vertical_trade_fit(joint), "trade-policy")
  for (chain in c("full", "wholesaler"))
    expect_error(update(joint, chain_level = chain), "ordinary Bertrand")
  expect_error(update(joint, chain_level = "full", supplyDown = "2nd"), "conflicts")
})

test_that("joint retail FOCs count same-firm external wholesale sales exactly once", {
  for (nested in c(FALSE, TRUE)) {
    f <- mattress_fit(objective = "consolidated", nested = nested)
    m <- simulate(f, integrate_mf())
    p <- m@down@pricePost
    w <- m@up@pricePost
    # Finite differences of total profit with demand evaluated directly.
    # Product 1 is internal. Product 2 is bought externally. TS supplies
    # product 3 to Other. Product 4 is unrelated to TS.
    profit <- function(price, transfer) {
      u <- m@down@slopes$meanval + m@down@slopes$alpha * price
      scale <- if (nested) .65 else 1
      mass <- exp(u / scale)
      group <- rep(1:2, each = 2)
      totals <- as.numeric(tapply(mass, group, sum))
      q <- mass / totals[group] * totals[group]^scale / (1 + sum(totals^scale))
      sum(q[1:2] * (price - transfer - m@down@mcPost)[1:2]) +
        sum(q[c(1, 3)] * (transfer - m@up@mcPost)[c(1, 3)])
    }
    for (j in 1:2) {
      delta <- diag(4)[, j] * .01
      expect_lt(abs((profit(p + delta, w) - profit(p - delta, w)) / .02), 1e-7)
    }
    # A transfer-only change must leave prices invariant at fixed physical costs.
    m@up@prices[1] <- m@up@prices[1] + 100
    expect_equal(calcPrices(m, FALSE)$down, p, tolerance = 1e-7)
    m@down@pricePost[1] <- p[1] + 20
    expect_true(any(checkEquilibrium(m)$status == "fail"))
  }
})

test_that("retail objective survives promoted prices, exits, cost shocks and path resumption", {
  f <- mattress_fit(objective = "consolidated")
  exit <- counterfactual(exit = "Rival.Other")
  shock <- counterfactual(costs = list(up = c(-.05, 0, 0, 0), down = rep(0, 4)))
  common <- counterfactual(ownership = list(down = rep("Store", 4)))
  expect_equal(simulate(f, common)@down@pricePost,
               simulate(mattress_fit(), common)@down@pricePost)
  for (first in list(integrate_mf(), add_step(integrate_mf(), exit))) {
    path <- simulate(f, add_step(first, shock))
    last <- final_result(path)
    previous <- path@results[[length(path@results) - 1L]]
    expect_equal(calcMargins(last, TRUE), calcMargins(previous, FALSE), tolerance = 1e-6)
    expect_true(all(checkEquilibrium(last)$status == "pass"))
    resumed <- simulate_steps(f, previous, shock@steps)$results[[1]]
    expect_equal(resumed@down@pricePost, last@down@pricePost)
    expect_error(simulate_steps(mattress_fit(), previous, shock@steps), "different retailer")
  }
})

test_that("a common retailer without an outside good cannot price at a finite optimum", {
  s <- c(.3, .3, .4)
  fit <- calibrate("logit", prices = rep(5, 3), shares = s, normIndex = 1,
    margins = 1 / (1 - s) / 5, ownerPre = c("D", "E", "F"),
    pricesUp = rep(2, 3), marginsUp = rep(.25, 3), ownerPreUp = c("U", "V", "W"),
    chain_level = "retailer", retailer_objective = "consolidated")
  expect_error(simulate(fit, ownerPost = list(down = rep("U", 3))), "no finite price")
})

test_that("cost recovery cannot silently remove a positive baseline internal markup", {
  s <- c(.15, .2)
  a <- list(demand = "logit", prices = c(5, 5), shares = s,
    margins = c(1 / .85 - .5, 1 / .8) / 5, ownerPre = c("D", "E"),
    pricesUp = c(2, 2), marginsUp = c(.25, .25), ownerPreUp = c("D", "U"),
    chain_level = "retailer", retailer_objective = "consolidated")
  expect_error(do.call(calibrate, a), "baseline internal transfers")
  a$marginsUp[1] <- NA_real_
  a$margins <- 1 / (1 - s) / 5
  f <- do.call(calibrate, a)
  expect_equal(f@parameters$down$alpha, -1, tolerance = 1e-5)
  expect_equal(unname(calcMC(f)$up[1]), 2)
  div <- update(f, retailer_objective = "divisional")
  expect_warning(simulate(div, counterfactual(costs = list(up = c(-.1, 0),
                down = c(0, 0)))), "Divisional pricing.*Prod1")
})
