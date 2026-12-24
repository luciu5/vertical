pilot_links <- function(...) {
  s <- c(.15, .2)
  m <- 1 / (1 - s)
  calibrate("logit", prices = c(5, 5), shares = s, margins = m / 5,
            pricesUp = c(2, 2), ownerPre = c("D", "E"),
            ownerPreUp = c("U", "U"), ...)
}

test_that("unobserved negotiated margins cannot erase the retained 25 percent target", {
  expect_error(pilot_links(marginsUp = c(.25, NA), constrain = "wholesaler"),
               "negotiated links.*Prod2.*U")
  fit <- pilot_links(marginsUp = c(.25, .25), constrain = "wholesaler")
  expect_equal(unname(calcMargins(fit)$up), rep(.25, 2), tolerance = 1e-4)
  a <- vertical_case_args("second_score")
  a$marginsUp[1] <- NA_real_
  expect_error(do.call(vertical.barg, a), "negotiated links")
  expect_error(update(fit, ownerPreUp = c("D", "U"), marginsUp = c(NaN, .25)), "finite")
  partial <- update(fit, margins = c(1 / .85 / 5, NA))
  expect_equal(partial@parameters$down$alpha, -1, tolerance = 1e-4)
})

test_that("only active internal transfers with real markups trigger a pricing qualification", {
  f <- pilot_links(marginsUp = c(.25, .25), chain_level = "retailer")
  cf <- counterfactual(ownership = list(down = c("U", "E")))
  expect_warning(m <- simulate(f, cf), "Divisional pricing.*Prod1")
  expect_true(all(checkEquilibrium(m)$status == "pass"))
  expect_no_warning(simulate(f, counterfactual(ownership = list(down = c("U", "E")),
                                               exit = "Prod1")))
})

test_that("pooling identifies the missing markup but separate pair weights admit a continuum", {
  f <- pilot_links(marginsUp = c(.25, NA), constrain = "wholesaler",
                   supplier_missing = "identify")
  # With common odds both markups are equal. Odds equal the markup times
  # the outside share, hence b = 1/(1 + .50 * .65).
  expect_equal(unname(f@parameters$bargpowerPre), rep(40 / 53, 2), tolerance = 1e-6)
  expect_equal(unname(calcMC(f)$up), rep(1.5, 2), tolerance = 1e-6)
  expect_equal(unname(calcMargins(f)$up), rep(.25, 2), tolerance = 1e-6)
  info <- f@diagnostics$sparse
  expect_equal(info$rank, 3)
  expect_true(is.finite(info$condition_number))
  expect_true(is.na(info$moments$observed_up[2]))
  expect_lt(max(abs(info$scaled_residuals)), 1e-6)
  expect_error(update(f, constrain = "pair"), "do not identify")
  expect_error(update(f, constrain = "pair", ownerPre = c("B.C", "C"),
                      ownerPreUp = c("A", "A.B")), "do not identify")
  expect_error(update(f, supplier_missing = "error"), "negotiated links")
  expect_error(update(f, margins = c(.2, .8)), "Sparse calibration (does not reproduce|failed to converge)")
  expect_error(update(f, marginsUp = c(.25, NaN)), "finite")
  doubled <- update(f, prices = c(10, 10), pricesUp = c(4, 4))
  expect_equal(unname(calcMC(doubled)$up), rep(3, 2), tolerance = 1e-6)
})

test_that("a tiny supplier link can still confound the only observed retail markup", {
  # The third retailer owns the first two suppliers. Its only observed
  # equation is .9 * md3 = -1/alpha + .15 * .5 + 1e-7 * mu2.
  s <- c(.15, 1e-7, .1)
  expect_error(calibrate("logit", prices = rep(5, 3), shares = s,
    margins = c(NA, NA, (1 + sum(s[1:2]) * .5) / .9 / 5),
    pricesUp = rep(2, 3), marginsUp = c(.25, NA, .375),
    ownerPre = c("D", "E", "U"), ownerPreUp = c("U", "U", "V"),
    constrain = "wholesaler", supplier_missing = "identify"), "do not identify")
})
