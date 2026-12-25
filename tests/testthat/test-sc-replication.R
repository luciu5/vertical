# Two independent calibrations from the examples' observations. Keep the
# economic shocks in observation order, then encode them for each public API.
expect_close_by_link <- function(actual, expected, label) {
  expect_length(actual, length(expected))
  gap <- abs(actual - expected)
  expect_true(all(gap < 1e-6), info = paste(label, "absolute gaps:",
    paste(signif(gap, 4), collapse = ", ")))
}

chain_observables <- function(state, ids) {
  p <- state$chain$products
  m <- state$chain$markets
  list(up = state$delivered[ids$edge],
       down = p$price[match(ids$down, p$id)],
       shares = state$final[ids$down] / m$size[m$id == "d"])
}

compare_linked_fit <- function(data) {
  linked <- do.call(vertical::calibrate, c(list(demand = "logit"), data))
  network <- do.call(observed_network, data)
  dag <- vertical::calibrate(network$spec, network$observations, constrain = network$constrain)
  labels <- if (is.null(data$labels)) seq_along(data$shares) else data$labels
  ids <- list(edge = paste0("e", labels), up = paste0("u", labels),
              down = paste0("d", labels))
  state <- vertical::chain_state(dag)
  before <- chain_observables(state, ids)
  p <- state$chain$products
  costs <- vertical::calcMC(linked)
  prices <- vertical::calcPrices(linked)
  for (tier in c("up", "down")) {
    expect_close_by_link(p$cost[match(ids[[tier]], p$id)], costs[[tier]],
                         paste("baseline cost", tier))
    expect_close_by_link(before[[tier]], prices[[tier]], paste("baseline price", tier))
  }
  expect_close_by_link(before$shares, vertical::calcShares(linked), "baseline shares")
  list(linked = linked, dag = dag, data = data, ids = ids, before = before)
}

compare_linked_change <- function(fit, label, up = fit$data$ownerPreUp,
                                  down = fit$data$ownerPre, tariff = NULL) {
  ids <- fit$ids
  state <- vertical::chain_state(fit$dag)
  if (is.null(tariff)) {
    linked <- vertical::simulate(fit$linked, vertical::counterfactual(
      ownership = list(up = up, down = down)))
    proposal <- vertical::counterfactual(ownership = stats::setNames(
      c(up, down), c(ids$up, ids$down)))
    # For newly integrated pairs use the DAG's own production cost as
    # transfer price. Existing internal transfers stay at their initial value.
    merged <- up == down & fit$data$ownerPreUp != fit$data$ownerPre
    if (any(merged)) {
      p <- state$chain$products
      valuation <- stats::setNames(p$cost[match(ids$up[merged], p$id)], ids$edge[merged])
      proposal <- vertical::combine_counterfactuals(
        proposal, vertical::chain_change(valuation = valuation))
    }
  } else {
    linked <- vertical::simulate(vertical::as_vertical_trade_fit(fit$linked),
                                 vertical::counterfactual(tariff = list(up = tariff)))
    proposal <- vertical::counterfactual(tariff = stats::setNames(
      rep(tariff, length(ids$edge)), ids$edge))
  }
  post <- vertical::chain_state(vertical::simulate(fit$dag, proposal))
  after <- chain_observables(post, ids)
  prices <- vertical::calcPrices(linked, FALSE)
  expect_close_by_link(after$up, prices$up, paste(label, "wholesale"))
  expect_close_by_link(after$down, prices$down, paste(label, "retail"))
  expect_close_by_link(after$shares, vertical::calcShares(linked, FALSE),
                       paste(label, "shares"))
  if (!is.null(fit$data$insideSize)) {
    index <- vertical::calcPriceDelta(linked, market = TRUE)
    for (tier in c("up", "down")) {
      basket <- function(x) sum(x[[tier]] * after$shares)
      expect_close_by_link(basket(after) / basket(fit$before) - 1, index[[tier]],
                           paste(label, tier, "Paasche change"))
    }
    expect_close_by_link(state$surplus - post$surplus, vertical::CV(linked),
                         paste(label, "consumer harm"))
  }
  list(linked = linked, after = after)
}

test_that("Republic and Santek prices and volume-weighted changes agree", {
  data <- with(republicSantek, list(
    shares = volume / sum(volume), prices = collectionPrice,
    margins = collectionMargin / collectionPrice, ownerPre = collection,
    pricesUp = disposalPrice, ownerPreUp = disposal, constrain = "wholesaler",
    marginsUp = ifelse(disposal == collection, NA, disposalMargin / disposalPrice)))
  fit <- compare_linked_fit(data)
  markets <- vertical::chain_state(fit$dag)$chain$markets
  expect_false(markets$outside[markets$id == "d"])
  combine <- function(x) ifelse(x == "Santek", "Republic", x)
  result <- compare_linked_change(fit, "Republic", combine(data$ownerPreUp),
                                  combine(data$ownerPre))
  average <- function(pre) {
    vapply(vertical::calcPrices(result$linked, pre), stats::weighted.mean,
           numeric(1), w = vertical::calcShares(result$linked, pre))
  }
  dag_average <- function(x) {
    vapply(x[c("up", "down")], stats::weighted.mean, numeric(1), w = x$shares)
  }
  expect_close_by_link(100 * (dag_average(result$after) / dag_average(fit$before) - 1),
                       100 * (average(FALSE) / average(TRUE) - 1), "Republic percent")
})

test_that("Tempur Sealy raises rivals' costs at each of three retailer mixes", {
  x <- tempurSealy$shares
  retailer <- rep(c("MF", "Other"), each = 2)
  for (mix in c(.25, .40, .55)) {
    s <- .8 * c(x[1:2], x[3] * c(mix, 1 - mix))
    markup <- 500 / (1 - stats::ave(s, retailer, FUN = sum))
    fit <- compare_linked_fit(list(
      shares = s, prices = rep(3000, 4), margins = markup / 3000,
      pricesUp = rep(1500, 4), marginsUp = rep(.30, 4),
      ownerPreUp = rep(c("TS", "Rival"), 2), ownerPre = retailer,
      constrain = "wholesaler"))
    result <- compare_linked_change(fit, paste("Tempur Sealy", mix),
                                    down = ifelse(retailer == "MF", "TS", retailer))
    change <- vertical::calcPriceDelta(result$linked)
    # Link three is Tempur Sealy at Other, the independent retailer.
    for (tier in c("up", "down")) {
      pct <- 100 * (result$after[[tier]][3] / fit$before[[tier]][3] - 1)
      expect_close_by_link(pct, 100 * change[[tier]][3], paste(mix, tier, "percent"))
    }
  }
})

linked_observations <- function(weight = .5) {
  shares <- c(.15, .20, .12, .18)
  markup <- 1 / (1 - shares)
  wholesale <- c(1, 1.2, .9, 1.1) + markup
  retail <- wholesale + c(.5, .6, .4, .55) + markup
  list(shares = shares, prices = retail, margins = markup / retail,
       pricesUp = wholesale, marginsUp = ((1 - weight) / weight) * markup / wholesale,
       ownerPreUp = paste0("U", 1:4), ownerPre = paste0("D", 1:4),
       insideSize = 65, labels = c("one", "two", "three", "four"))
}

test_that("four linked mergers agree at both tiers", {
  fit <- compare_linked_fit(linked_observations())
  up <- c("U1", "U1", "U3", "U4")
  compare_linked_change(fit, "retailer", down = c("D1", "D1", "D3", "D4"))
  compare_linked_change(fit, "supplier", up = up)
  compare_linked_change(fit, "integration", down = c("U1", "U2", "D3", "D4"))
  compare_linked_change(fit, "hybrid", up, c("U1", "U1", "D3", "D4"))
})

test_that("all five divestiture proposals agree at both tiers", {
  fit <- compare_linked_fit(linked_observations())
  remedy <- function(label, supplier, retailer) {
    compare_linked_change(fit, label, c("U1", supplier, "U3", "U4"),
                          c("U1", retailer, "D3", "D4"))
  }
  remedy("no remedy", "U1", "U1")
  remedy("supplier only", "X", "U1")
  remedy("retailer only", "U1", "X")
  remedy("one buyer", "X", "X")
  remedy("separate buyers", "X", "Y")
})

test_that("hybrid effects agree across the 17 retailer weights", {
  for (weight in seq(.50, .90, .025)) {
    fit <- compare_linked_fit(linked_observations(weight))
    compare_linked_change(fit, paste("hybrid", weight),
                          c("U1", "U1", "U3", "U4"), c("U1", "U1", "D3", "D4"))
  }
})

test_that("a 2% gross wholesale deduction agrees on purchaser prices", {
  fit <- compare_linked_fit(linked_observations())
  compare_linked_change(fit, "wholesale tariff", tariff = .02)
})
