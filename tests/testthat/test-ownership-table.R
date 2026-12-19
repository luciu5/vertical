test_that("previews show integration and match the stored merger", {
  fit <- reporting_fit()
  baseline <- ownership_table(fit)
  expect_identical(baseline$upstream_pre, paste0("U", 1:4))
  expect_identical(baseline$downstream_pre, paste0("D", 1:4))
  expect_false(any(baseline$integrated_pre))
  deal <- counterfactual(ownership = list(up = c(Prod2 = "U1"),
                                          down = c(Prod1 = "U1", Prod2 = "U1")))
  preview <- ownership_table(fit, deal)
  expect_identical(preview$integrated_post, c(TRUE, TRUE, FALSE, FALSE))
  expect_identical(preview, ownership_table(simulate(fit, deal)))
  expect_identical(ownership_table(fit), baseline)
  expect_error(ownership_table(fit, counterfactual(ownership = list(up = c(nope = "X")))),
               "Unknown product")
})

test_that("steps inherit retained assets and respect exits", {
  fit <- reporting_fit()
  first <- counterfactual(ownership = list(down = c(Prod1 = "U1")), exit = "Prod4")
  path <- add_step(first, ownership = list(up = c(Prod2 = "X"), down = c(Prod2 = "X")))
  tab <- ownership_table(fit, path)
  expect_identical(tab, ownership_table(simulate(fit, path)))
  expect_identical(tab$step, rep(1:2, each = 4))
  expect_identical(tab$downstream_pre[5:8], c("U1", "D2", "D3", NA_character_))
  expect_identical(tab$integrated_post[5:8], c(TRUE, TRUE, FALSE, NA))
  expect_error(ownership_table(fit, add_step(first, ownership = list(up = c(Prod4 = "Y")))),
               "active linked")
})

test_that("policy fits preserve the ownership preview", {
  fit <- as_vertical_trade_fit(reporting_fit())
  proposal <- counterfactual(tariff = list(up = .02),
    ownership = list(down = c("U1", "D2", "D3", "D4")))
  result <- simulate(fit, proposal)
  expect_identical(ownership_table(fit, proposal), ownership_table(result))
  expect_error(ownership_table(result, proposal), "only with a vertical fit")
})

test_that("compare keeps transfers and retail prices in distinct tiers", {
  deal <- counterfactual(ownership = list(down = c(Prod1 = "U1")))
  result <- simulate(reporting_fit(), deal)
  tbl <- compare(result, market = FALSE, outcomes = "price")
  expect_equal(tbl$post[tbl$tier == "up"], unname(result@up@pricePost))
  expect_equal(tbl$post[tbl$tier == "down"], unname(result@down@pricePost))
  expect_equal(compare(result, tier = "down", outcomes = "consumer_welfare")$delta, -CV(result))
})
