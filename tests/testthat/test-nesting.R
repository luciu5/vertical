# Single-product retail FOCs and equal operating gains on independent links.
# Generate observations without using vertical's demand or bargaining code.
nest_data <- function(scale = c(.6, .6), single = FALSE) {
  s <- c(.15, .20, .12, .18)
  g <- c("red", "red", "blue", "blue")
  if (single) {
    s <- c(s, .08)
    g <- c(g, "green")
    scale <- c(scale, 1)
  }
  z <- scale[match(g, unique(g))]
  within <- s / ave(s, g, FUN = sum)
  markup <- z / (1.3 * (1 - (1 - z) * within - z * s))
  w <- 2 + markup
  p <- w + 1 + markup
  list(demand = "logit_nests", prices = p, shares = s, margins = markup / p,
       ownerPre = paste0("D", seq_along(s)), pricesUp = w, marginsUp = markup / w,
       ownerPreUp = paste0("U", seq_along(s)), nests = g, insideSize = 100 * sum(s))
}

test_that("retail margins recover common and distinct scales and equal bargaining gains", {
  a <- nest_data()
  fit <- do.call(calibrate, a)
  expect_identical(fit@diagnostics$nesting, "common")
  expect_equal(fit@parameters$down$sigma, c(red = .6, blue = .6), tolerance = 1e-5)
  expect_equal(fit@parameters$down$alpha, -1.3, tolerance = 1e-5)
  a <- nest_data(c(.4, .7), TRUE)
  fit <- do.call(calibrate, c(a, list(nest_constraint = FALSE)))
  expect_identical(fit@diagnostics$nesting, "nest-specific")
  expect_equal(fit@parameters$down$sigma, c(red = .4, blue = .7, green = 1), tolerance = 1e-5)
  expect_equal(fit@parameters$down$alpha, -1.3, tolerance = 1e-5)
  expect_equal(unname(fit@parameters$bargpowerPre), rep(.5, 5), tolerance = 1e-5)
  expect_equal(as.numeric(calcShares(fit)), a$shares, tolerance = 1e-6)
  # Even when a common scale cannot match the data exactly it should fit.
  pooled <- do.call(calibrate, a)
  expect_equal(length(unique(pooled@parameters$down$sigma[1:2])), 1L)
})

test_that("fixed scales follow labels and persist through exit and neutral policy promotion", {
  a <- nest_data(c(.4, .7))
  fit <- do.call(calibrate, c(a, list(sigma = c(blue = .7, red = .4))))
  expect_identical(fit@diagnostics$nesting, "supplied")
  expect_equal(fit@parameters$down$sigma, c(red = .4, blue = .7))
  expect_equal(fit@parameters$down$alpha, -1.3, tolerance = 1e-5)
  expect_equal(update(fit, sigma = NULL)@diagnostics$nesting, "common")
  expect_equal(update(fit, sigma = .5)@parameters$down$sigma, c(red = .5, blue = .5))
  policy <- as_vertical_trade_fit(fit)
  for (cf in list(counterfactual(tariff = list(up = .01)),
                  counterfactual(quota = list(down = c(.95, Inf, Inf, Inf))))) {
    solved <- simulate(policy, cf)
    expect_identical(solved@down@slopes$sigma, fit@parameters$down$sigma)
    expect_true(all(is.finite(solved@down@pricePost)))
  }
  exited <- simulate(fit, counterfactual(exit = 2L))
  expect_equal(calcShares(exited, FALSE)[[2L]], 0)
  expect_identical(exited@down@slopes$sigma, fit@parameters$down$sigma)
})

test_that("unit nesting scales reproduce flat Logit after a change of ownership", {
  a <- nest_data(c(1, 1))
  nested <- do.call(calibrate, c(a, list(sigma = 1)))
  a$nests <- NULL
  a$demand <- "logit"
  flat <- do.call(calibrate, a)
  merger <- counterfactual(ownership = list(down = c("D1", "D1", "D3", "D4")))
  expect_equal(stored_prices(simulate(nested, merger), FALSE),
               stored_prices(simulate(flat, merger), FALSE), tolerance = 1e-5)
  expect_error(do.call(calibrate, c(a, list(sigma = .7))), "require nested")
})

test_that("unidentified substitution cannot silently select a nesting scale", {
  a <- nest_data()
  for (bad in list(0, -.1, 1.1, NA_real_, Inf, c(.5, .2), c(red = .5, red = .4),
                   c(red = .5, unknown = .6))) {
    expect_error(do.call(calibrate, c(a, list(sigma = bad))), "sigma")
  }
  a$margins[2:4] <- NA_real_
  expect_error(do.call(calibrate, a), "do not identify")
  a <- nest_data()
  a$ownerPre <- a$nests  # each retailer controls its entire nest
  expect_error(do.call(calibrate, a), "do not identify")
  a$nests <- letters[1:4]
  expect_error(do.call(calibrate, a), "singletons")
})

test_that("internal transfers do not identify a bargaining weight or distort nesting", {
  a <- nest_data()
  a$ownerPreUp[1] <- a$ownerPre[1]
  a$marginsUp[1] <- NA_real_
  a$constrain <- "pair"
  fit <- do.call(calibrate, a)
  expect_equal(fit@parameters$down$sigma, c(red = .6, blue = .6), tolerance = 1e-5)
  expect_equal(unname(fit@parameters$bargpowerPre), c(1, .5, .5, .5), tolerance = 1e-5)
})

test_that("calibration cannot silently discard an attempted nesting or diversion restriction", {
  a <- nest_data()
  expect_error(do.call(calibrate, c(a, list(sigam = .4))), "sigam")
  expect_error(do.call(calibrate, c(a, list(extra = 1, extra = 2))), "unique")
  expect_error(do.call(calibrate, c(a, list(quantities = a$shares))), "quantities")
  expect_error(do.call(calibrate, c(a, list(diversions = diag(4)))), "diversions")
  expect_error(vertical.barg(diversions = diag(4)), "diversions")
  expect_error(vertical.barg(sigam = .4), "sigam")
  fit <- do.call(calibrate, a)
  expect_error(update(fit, nest_contraint = FALSE), "nest_contraint")
  expect_error(update(fit, isMax = TRUE), "isMax")
})

test_that("a singular pooled start does not preclude identified separate scales", {
  start <- .vertical_nesting_start(2, 2L, function(x) x[2] != x[3])
  expect_equal(exp(start[1]), 2)
  expect_true(start[2] != start[3])
  a <- nest_data(c(.4, .7))
  fit <- do.call(calibrate, c(a, list(nest_constraint = FALSE)))
  d <- fit@diagnostics$nesting_identification
  # Independently differentiate the single-product markup formula.
  s <- a$shares
  w <- s / ave(s, a$nests, FUN = sum)
  z <- c(.4, .4, .7, .7)
  m <- a$margins * a$prices
  dz <- m * (1 - w) / (1 - w + z * (w - s))
  jac <- cbind(m, dz * (a$nests == "red"), dz * (a$nests == "blue"))
  expect_equal(d$singular_values, svd(jac)$d, tolerance = 2e-5)
  expect_equal(d$condition_number, kappa(jac, exact = TRUE), tolerance = 2e-5)
  expect_null(update(fit, sigma = .6)@diagnostics$nesting_identification)
})

test_that("typed calibration preserves the linked specification and imposed scales on replay", {
  spec <- model_spec("logit_nests")
  args <- nest_data()
  args$demand <- NULL
  x <- do.call(calibrate_model, c(list(spec), args, list(sigma = .6)))
  cl <- update(x, evaluate = FALSE)
  expect_identical(cl[[1]], quote(vertical::calibrate))
  expect_equal(eval(cl)@parameters, x@parameters)
  expect_equal(calcMC(x), calcMC(do.call(calibrate, c(list(spec),args,list(sigma=.6)))))
  expect_error(calibrate_model(spec, variant = "auction2nd"), "variant")
  expect_error(specify_model(spec), "unsupported")
})

test_that("a missing supplier markup cannot substitute for retail nesting information", {
  a <- nest_data(c(.4, .7))
  a$marginsUp[2] <- NA_real_
  a$supplier_missing <- "identify"
  fit <- do.call(calibrate, c(a, list(nest_constraint = FALSE)))
  expect_equal(fit@parameters$down$sigma, c(red = .4, blue = .7), tolerance = 1e-5)
  expect_equal(unname(calcMC(fit)$up), rep(2, 4), tolerance = 1e-5)
  known <- update(fit, sigma = c(red = .4, blue = .7))
  expect_equal(unname(calcMC(known)$up), rep(2, 4), tolerance = 1e-5)
  expect_error(update(fit, margins = c(a$margins[1:2], NA, NA)), "do not identify")
})
