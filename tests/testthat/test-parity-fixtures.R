# Historical comparisons cover both tiers, including partial-chain pricing.
# Only derived, rounded market summaries use the looser tolerance.
for (case in c("flat_upstream_horizontal", "flat_vertical", "flat_downstream_horizontal",
               "second_score", "wholesaler", "retailer")) {
  test_that(paste("reviewed economic fixture matches", case), {
    vertical_expect_fixture(case)
  })
}

test_that("reviewed vertical corner-case errors remain deliberate", {
  args <- vertical_case_args("flat_vertical")
  args$supplyDown <- "2nd"
  args$nests <- c("n1", "n1", "n2", "n2")
  testthat::expect_error(do.call(vertical::vertical.barg, args),
                         "Nested Logit")

  fit <- vertical_make_case("flat_vertical")
  upp_error <- tryCatch(antitrust::upp(fit), error = identity)
  cmcr_error <- tryCatch(antitrust::cmcr(fit), error = identity)
  testthat::expect_s3_class(upp_error, "error")
  testthat::expect_s3_class(cmcr_error, "error")
  normalize_quotes <- function(x) gsub("[\u2018\u2019]", "'", x)
  testthat::expect_identical(
    normalize_quotes(conditionMessage(upp_error)),
    normalize_quotes(vertical_fixture$errors$upp)
  )
  testthat::expect_identical(
    normalize_quotes(conditionMessage(cmcr_error)),
    normalize_quotes(vertical_fixture$errors$cmcr)
  )
})

test_that("calibration records the archived market's negative downstream costs", {
  fit <- vertical_calibrate(fresh = TRUE)
  expect_identical(unname(which(fit@model@down@mcPre < 0)), 1:2)
  expect_match(fit@diagnostics$warnings,
    "^Negative downstream marginal costs were calibrated for the following firms: product1,product2$")
})
