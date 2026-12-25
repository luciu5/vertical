# Compare graph observables with independently constructed two-tier models.
tier_fits <- function(level, objective = "divisional", nested = FALSE) {
  retailer <- rep(c("MF", "Other"), each = 2)
  shares <- .8 * c(.163, .088, .749 * c(.4, .6))
  markup <- 500 / (1 - stats::ave(shares, retailer, FUN = sum))
  data <- list(shares = shares, prices = rep(3000, 4), margins = markup / 3000,
    pricesUp = rep(1500, 4), marginsUp = rep(.3, 4), ownerPre = retailer,
    ownerPreUp = rep(c("TS", "Rival"), 2), insideSize = 80)
  graph <- do.call(observed_network, data)
  options <- list(chain_level = level, retailer_objective = objective,
                  constrain = "wholesaler")
  if (nested) {
    graph$observations$nests <- data$nests <- retailer
    options$sigma <- .65
  }
  demand <- if (nested) "logit_nests" else "logit"
  linked <- do.call(calibrate, c(list(demand = demand), data, options))
  dag <- do.call(calibrate, c(list(graph$spec, graph$observations), options))
  list(linked = linked, dag = dag)
}

expect_tier_parity <- function(result, reference) {
  state <- chain_state(result)
  p <- state$chain$products
  up <- match(paste0("u", 1:4), p$id)
  down <- match(paste0("d", 1:4), p$id)
  prices <- stored_prices(reference, FALSE)
  costs <- calcMC(reference, FALSE)
  expect_equal(unname(state$delivered[paste0("e", 1:4)]), unname(prices$up))
  expect_equal(unname(p$price[down]), unname(prices$down))
  expect_equal(unname(p$cost[up]), unname(costs$up))
  expect_equal(unname(p$cost[down]), unname(costs$down))
  expect_equal(unname(state$final[paste0("d", 1:4)]),
               unname(calcQuantities(reference, FALSE)))
}

test_that("fixed wholesale transfers preserve both divisional and joint retail incentives", {
  merger <- counterfactual(ownership = list(down = c("TS", "TS", "Other", "Other")))
  for (objective in c("divisional", "consolidated")) {
    fits <- tier_fits("retailer", objective)
    if (objective == "divisional") {
      expect_warning(result <- simulate(fits$dag, merger), "Divisional pricing")
      expect_warning(reference <- simulate(fits$linked, merger), "Divisional pricing")
    } else {
      expect_no_warning(result <- simulate(fits$dag, merger))
      reference <- simulate(fits$linked, merger)
    }
    expect_tier_parity(result, reference)
    post <- chain_state(result)
    expect_equal(post$delivered, chain_state(fits$dag)$delivered)
    p <- post$chain$products
    change <- round(100 * (p$price[p$id == "d3"] / 3000 - 1), 2)
    expect_equal(unname(change), if (objective == "divisional") 1.07 else -1.71)
  }
})

test_that("a wholesaler-only merger renegotiates contracts at fixed retail prices", {
  for (nested in c(FALSE, TRUE)) {
    fits <- tier_fits("wholesaler", nested = nested)
    owners <- rep("TS", 4)
    costs <- list(up = c(-.04, 0, 0, 0), down = c(0, -.02, 0, 0))
    reference <- simulate(fits$linked, counterfactual(
      ownership = list(up = owners), costs = costs))
    result <- simulate(fits$dag, counterfactual(
      ownership = c(u2 = "TS", u4 = "TS"), costs = c(u1 = -.04, d2 = -.02)))
    expect_tier_parity(result, reference)
    post <- chain_state(result)
    p <- post$chain$products
    expect_equal(unname(p$price[p$market == "d"]), rep(3000, 4))
    expect_false(isTRUE(all.equal(post$delivered, chain_state(fits$dag)$delivered)))
  }
})

test_that("consolidated retail pricing survives cumulative cost shocks and resumption", {
  fits <- tier_fits("retailer", "consolidated", nested = TRUE)
  merger <- counterfactual(ownership = list(down = c("TS", "TS", "Other", "Other")))
  shock <- counterfactual(costs = list(up = c(-.05, 0, 0, 0), down = rep(0, 4)))
  first <- add_step(merger, counterfactual(exit = 4L))
  proposal <- add_step(add_step(first, shock), shock)
  path <- simulate(fits$dag, proposal)
  reference <- final_result(simulate(fits$linked, proposal))
  expect_tier_parity(final_result(path), reference)
  resumed <- simulate_steps(fits$dag, path@results[[3]], shock@steps)
  expect_tier_parity(resumed$results[[1]], reference)
})

test_that("partial equilibria match the archived pre-extraction market", {
  graph <- with(vertical_inputs(), observed_network(
    shares_down, prices_down, margins_down, owner_pre_down, prices_up,
    margins_up, owner_pre_up, insideSize = inside_size))
  for (tier in c("retailer", "wholesaler")) {
    expect_warning(
      expect_warning(fit <- calibrate(graph$spec, graph$observations,
        chain_level = tier, priceOutside = vertical_inputs()$price_outside),
        "Negative downstream marginal costs.*e1,e2"),
      "Negative marginal costs.*e1,e2")
    result <- simulate(fit, counterfactual(ownership = list(up = rep("U1", 4))))
    for (pre in c(TRUE, FALSE)) {
      state <- chain_state(result, pre)
      archived <- vertical_fixture[[tier]]
      stage <- if (pre) "pre" else "post"
      p <- state$chain$products
      vertical_expect_equal(state$delivered, archived$prices[[stage]]$up)
      vertical_expect_equal(p$price[p$market == "d"], archived$prices[[stage]]$down)
      vertical_expect_equal(state$flows, archived$quantities[[stage]])
    }
  }
})
