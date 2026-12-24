# Independent single-product links with known alpha = -1 and markups.
pool_market <- function(pool = "pair", internal = FALSE, chain = "full",
                        s = c(.15, .2, .1), b = c(.72, .64, .57)) {
  md <- 1 / (1 - s)
  mu <- (1 - b) / b * md
  if (internal) mu[1] <- NA_real_
  list(shares = s, prices = rep(5, 3), margins = md / 5,
       ownerPre = c("a", "b", "c"), ownerPreUp = c(if (internal) "a" else "d", "e", "f"),
       pricesUp = rep(2, 3), marginsUp = mu / 2, constrain = pool, chain_level = chain)
}

pool_fit <- function(x) do.call(calibrate, c(list(demand = "logit"), x))

pool_direct <- function(x, owners) {
  renamed <- c("prices", "shares", "margins", "ownerPre")
  names(x)[match(renamed, names(x))] <- paste0(renamed, "Down")
  do.call(vertical.barg, c(x, list(ownerPostDown = owners, ownerPostUp = x$ownerPreUp)))
}

test_that("reversing integration restores the original contract and both price vectors", {
  for (pool in c("global", "pair", "retailer", "wholesaler")) {
    x <- pool_market(pool)
    fit <- pool_fit(x)
    a <- counterfactual(ownership = list(down = c(Prod1 = "d")))
    b <- counterfactual(ownership = list(down = c(Prod1 = "a")))
    path <- simulate(fit, add_step(a, b))
    expect_equal(unname(path@results[[1]]@up@bargpowerPost[1]), 1)
    for (model in list(final_result(path),
         simulate_steps(fit, path@results[[1]], b@steps)$results[[1]])) {
      expect_equal(model@up@bargpowerPost, fit@parameters$bargpowerPre)
      expect_equal(calcPrices(model, FALSE), calcPrices(fit), tolerance = 1e-6)
      if (pool == "pair") {
        expect_equal(unname(model@up@bargpowerPost), c(.72, .64, .57), tolerance = 1e-4)
        expect_equal(unname(diag(model@ownerDownLambdaPost)), 1 / c(.72, .64, .57) - 1,
                     tolerance = 1e-4)
      }
    }
  }
})

test_that("a new external link uses estimated odds even after the donor exits", {
  x <- pool_market("global", internal = TRUE, b = rep(.65, 3))
  fit <- pool_fit(x)
  owners <- c("r", "b", "c")
  direct <- pool_direct(x, owners)
  from_fit <- simulate(fit, ownerPost = list(down = owners))
  expect_equal(calcPrices(from_fit, FALSE), calcPrices(direct, FALSE), tolerance = 1e-6)
  expect_equal(as.numeric(diag(from_fit@ownerDownLambdaPost)), rep(.35 / .65, 3),
               tolerance = 1e-4)
  path <- add_step(counterfactual(exit = 2:3),
                   counterfactual(ownership = list(down = c(Prod1 = "r"))))
  expect_equal(unname(final_result(simulate(fit, path))@up@bargpowerPost[1]),
               .65, tolerance = 1e-4)
  info <- summary(fit)$diagnostics$bargaining
  expect_equal(info$negotiated, c(FALSE, TRUE, TRUE))
  expect_equal(info$weight, rep(.65, 3), tolerance = 1e-4)
  expect_lt(max(abs(info$residual[-1])), 1e-4)
})

test_that("internal-only pools cannot supply optimizer starts to a new negotiation", {
  owners <- c("r", "b", "c")
  for (pool in c("wholesaler", "retailer", "pair")) {
    x <- pool_market(pool, internal = TRUE)
    fit <- pool_fit(x)
    expect_error(simulate(fit, ownerPost = list(down = owners)), "Prod1")
    expect_error(pool_direct(x, owners), "Prod1")
    expect_true(is.na(summary(fit)$diagnostics$bargaining$weight[1]))
    expect_no_error(simulate(fit, ownerPost = list(down = owners),
                             subset = c(FALSE, TRUE, TRUE)))
    fixed <- pool_fit(pool_market(pool, internal = TRUE, chain = "retailer"))
    expect_no_error(simulate(fixed, ownerPost = list(down = owners)))
  }
})

test_that("positive outside shares survive flat and nested price inversion", {
  for (outside in c(.0015, .0005, 0)) {
    x <- pool_market(s = c(.2, .3, .5 - outside))
    for (fit in list(pool_fit(x), do.call(calibrate,
         c(list(demand = "logit_nests", nests = c(1, 1, 2), sigma = 1), x)))) {
      expect_equal(as.numeric(calcShares(fit)), x$shares, tolerance = 1e-5)
    }
  }
})

test_that("a small sole external contract cannot export the optimizer's starting weight", {
  x <- pool_market("global", internal = TRUE, s = c(.2, .001, .1), b = rep(.72, 3))
  x$ownerPreUp[3] <- "c"
  x$marginsUp[3] <- NA_real_
  f <- pool_fit(x)
  z <- simulate(f, ownerPost = list(down = c(Prod1 = "z")))
  expect_equal(unname(z@up@bargpowerPost[1:2]), rep(.72, 2), tolerance = 1e-5)
  expect_lt(abs(summary(f)$diagnostics$bargaining$residual[2]), 1e-5)
})

test_that("a binding bargaining limit qualifies a fit without blocking a supported separation", {
  x <- pool_market("global", internal = TRUE, b = rep(.999, 3))
  f <- pool_fit(x)
  info <- summary(f)$diagnostics$bargaining
  expect_equal(info$binding, rep("upper", 3))
  expect_equal(info$weight, rep(.99, 3))
  expect_true(all(info$fitted_up[-1] > info$observed_up[-1]))
  expect_equal(unname(simulate(f, ownerPost = list(down = c(Prod1 = "r")))@up@bargpowerPost),
               rep(.99, 3))
})

test_that("a vanishing bid probability cannot hide a large upstream transfer error", {
  # A high transfer drives the win share toward zero. At an internal
  # agreement its per-win pricing residual is still the entire markup.
  x <- vertical_case_args("hybrid_upstream")
  x$supplyDown <- "2nd"
  model <- fixture_costs(do.call(vertical.barg, x))
  active <- model@up@ownerPost == model@down@ownerPost
  model@up@pricePost[active] <- model@up@mcPost[active] + 30 / abs(model@down@slopes$alpha)
  d <- checkEquilibrium(model)
  bad <- d$stage == "post" & d$message == "up" & d$product %in% model@down@labels[active]
  expect_true(any(bad))
  expect_true(all(d$status[bad] == "fail"))
})
