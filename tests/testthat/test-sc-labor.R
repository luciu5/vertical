test_that("common ownership changes trial disagreement terms only within each market", {
  jobs <- data.frame(id = c("A", "B", "C"), owner = c("X", "X", "Y"),
                     labor_market = "L1", product_market = "P1",
                     labor_share = c(.25, .15, .3), product_share = c(.2, .3, .4),
                     wage = c(15, 20, 10), margin = c(3, 4, 5))
  for (labor in c(TRUE, FALSE)) {
    for (product in c(TRUE, FALSE)) {
      jobs$labor_market[2] <- if (labor) "L1" else "L2"
      jobs$product_market[2] <- if (product) "P1" else "P2"
      merged <- sc_labor(jobs, "A", .12)
      expect_equal(merged$product_recapture, 1.5 * product)
      expect_equal(merged$worker_loss, 3.52 * labor)
      expect_equal(merged$worker_alternatives, .88 * .3 * 10 / .75)
      separate <- jobs
      separate$owner[2] <- "Z"
      before <- sc_labor(separate, "A", .12)
      expect_equal(before$worker_loss, 0)
      expect_equal(before$product_recapture, 0)
      expect_equal(before$worker_alternatives - merged$worker_alternatives,
                   merged$worker_loss)
      expect_identical(sc_labor(jobs[3:1, ], "A", .12), merged)
    }
  }
  expect_error(sc_labor(jobs, "A", 1.1), "probability")
  jobs$labor_share[1] <- .8
  expect_error(sc_labor(jobs, "A"), "shares")
})
