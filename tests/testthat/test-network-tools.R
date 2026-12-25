test_that("readers slice one joint solution and track a lost contract across steps", {
  net <- fake_network(igraph::graph_from_literal(metal -+ cans -+ drinks), n_firms = 3, seed = 42)
  fit <- specify_model(net)
  path <- simulate(fit, add_step(chain_change(disconnect = "E1"), chain_change(restore = "E1")))
  x <- result_at(path, 1)
  for (read in list(calcPrices, calcMargins, calcMC, calcShares, calcRevenues,
                    calcProducerSurplus, calcQuantities)) {
    all <- read(x, pre = FALSE)
    expect_equal(read(final_result(path), pre = TRUE), all)
    expect_identical(read(x, FALSE, market = "drinks"), all$drinks)
    expect_equal(read(x, FALSE, edge = "E2"), all$metal["E2"])
  }
  prices <- calcPrices(path, market = "drinks")
  expect_equal(prices[, 3], prices[, 1], tolerance = 1e-6)
  expect_gt(max(abs(prices[, 2] - prices[, 1])), .001)
  expect_equal(calcPriceDelta(x, market = "drinks"), prices[, 2] / prices[, 1] - 1)
  expect_equal(calcPriceDelta(x, market = TRUE, levels = TRUE)$drinks,
               weighted.mean(prices[, 2] - prices[, 1], calcQuantities(x, FALSE)$drinks))
  expect_true(is.na(vertical_path_prices(path, edge = "E1")[1, 2]))
  expect_true(is.na(calcPriceDelta(x, edge = "E1")))
  expect_equal(summary(path)$n_active, c(3L, 3L))
  expect_equal(summary(x, edge = "E1")$edges$active, c(TRUE, FALSE))
  expect_equal(unique(calcDiagnostics(x, market = "drinks")$products$market), "drinks")
  expect_true(all(checkEquilibrium(x, "full")$status == "pass"))
  x@post$flows["E2"] <- x@post$flows["E2"] + 1
  expect_true(any(checkEquilibrium(x)$status == "fail"))
  expect_equal(unname(merger_type(path)), c("none", "none"))
  continued <- simulate(path, counterfactual(ownership = c(metal_P1 = "drinks_F1")))
  expect_equal(unname(merger_type(continued)), c("none", "none", "vertical"))
  expect_equal(ncol(calcPrices(continued)), 4L)
})

test_that("local substitution uses the rewired equations at jointly solved prices", {
  fit <- specify_model(fake_network(igraph::graph_from_literal(metal -+ cans -+ drinks),
                                    n_firms = 3, seed = 42))
  x <- simulate(fit, chain_change(disconnect = "E1"))
  s <- calcShares(x, FALSE)$drinks
  p <- calcPrices(x, FALSE)$drinks
  expect_equal(hhi(x, FALSE)$drinks, 1e4 * sum((s / sum(s))^2))
  shares <- matrix(s, 3, 3, byrow = TRUE)
  expect_equal(unname(elast(x, FALSE)$drinks), (shares - diag(3)) * rep(p, each = 3))
  expect_equal(unname(diversion(x, FALSE, revenue = FALSE)$drinks),
               (shares - diag(3)) / (1 - s))
  game <- .sc_game(chain_state(x)$chain)
  shipments <- function(h) {
    z <- game$start
    z["posted:metal_P1"] <- z["posted:metal_P1"] * (1 + h)
    tapply(game$account(z)$flows, fit@model$chain$edges$input, sum)
  }
  numerical <- (shipments(1e-5) - shipments(-1e-5)) / 2e-5 / shipments(0)
  expect_equal(elast(x, FALSE)$metal[, 1], c(numerical)[paste0("metal_P", 1:3)], tolerance = 1e-6)
  expect_true(HypoMonTest(x, market = "drinks"))
  expect_error(HypoMonTest(x, market = "metal"), "captive")
  expect_error(HypoMonTest(x, market = "drinks", hmg = "2010"), "merging-party")
})

test_that("restoring dedicated sourcing recovers linked prices for all full-chain models", {
  s <- c(.15, .20, .12, .18)
  nests <- c("red", "blue", "red", "blue")
  z <- .7
  within <- s / ave(s, nests, FUN = sum)
  for (kind in c("flat", "nested", "auction")) {
    margin <- switch(kind, flat = 1 / (1 - s), auction = -log1p(-s) / s,
                     nested = z / (1 - (1 - z) * within - z * s))
    w <- 2 + margin
    p <- w + 1 + margin
    net <- observed_network(s, p, margin / p, LETTERS[1:4], w, margin / w, letters[1:4])
    fit <- switch(kind,
      flat = calibrate(net$spec, net$observations),
      nested = calibrate(net$spec, transform(net$observations, nests = nests),
                         sigma = c(red = z, blue = z)),
      auction = calibrate(net$spec, net$observations, variant = "auction2nd"))
    edit <- chain_change(connect = data.frame(id = "extra", input = "u2",
      output = "d1", category = "unit", price = 3, share = .1))
    path <- simulate(fit, add_step(edit, chain_change(disconnect = "extra")))
    expect_gt(chain_state(result_at(path, 1))$flows[["extra"]], 0)
    expect_equal(unname(calcPrices(path)[, 3]), p, tolerance = 1e-6)
    expect_equal(unname(calcPrices(path, tier = "up")[1:4, 3]), w, tolerance = 1e-6)
    restored <- final_result(path)
    expect_equal(unname(calcShares(restored, FALSE, market = "d")), s, tolerance = 1e-6)
    expect_equal(unname(calcMargins(restored, FALSE, market = "d")), unname(calcMargins(fit)$down), tolerance = 1e-6)
    expect_true(all(checkEquilibrium(restored)$status == "pass"))
  }
})
