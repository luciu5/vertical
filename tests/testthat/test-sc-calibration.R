test_that("labelled linked observations recover markups and physical costs", {
  # Distinct single-product firms, unit sensitivity and equal bargaining
  # weights imply equal dollar markups at both stages.
  s <- c(a = .1, b = .15, c = .25)
  markup <- 1 / (1 - s)
  w <- 2 + markup
  p <- 1 + w + markup
  labels <- c("b", "c", "a")
  for (constraint in c("global", "wholesaler", "retailer", "pair")) {
    fit <- calibrate_chain(rev(s), p, rev(markup / p), paste0("D", labels),
      w, markup / w, paste0("U", labels), constrain = constraint,
      insideSize = 50, labels = labels)
    state <- chain_state(fit)
    graph <- state$chain
    expect_equal(graph$products$cost, rep(c(2, 1), each = 3))
    expect_equal(graph$markets$alpha[2], 1)
    expect_equal(graph$edges$id, paste0("e", labels))
    expect_equal(graph$edges$power, rep(.5, 3))
    expect_equal(unname(state$final[paste0("d", labels)]), unname(100 * s[labels]))
  }
})

test_that("linked calibration distinguishes internal transfers from agreements", {
  fit <- with(republicSantek, calibrate_chain(volume / sum(volume), collectionPrice,
    collectionMargin / collectionPrice, collection, disposalPrice,
    ifelse(disposal == collection, NA, disposalMargin / disposalPrice),
    disposal, constrain = "wholesaler"))
  graph <- chain_state(fit)$chain
  info <- fit@diagnostics$calibration
  expect_equal(graph$edges$power[c(2, 3, 4, 5)], rep(.99, 4))
  expect_equal(info$binding[2], "upper")
  expect_true(is.na(graph$edges$power[1]))
  expect_false(info$supported[1])
  expect_equal(which(graph$edges$conduct == "internal"), c(1, 3, 7))
  expect_equal(graph$products$cost[c(1, 3, 7)], c(42, 16, 11))
})

test_that("linked calibration validates observation alignment and market size", {
  example <- function(...) calibrate_chain(c(.2, .2), c(4, 4), c(.3, .3),
    c("A", "B"), c(2, 2), ownerPreUp = c("C", "D"), ...)
  expect_error(example(marginsUp = .5), "one value")
  expect_error(example(marginsUp = c(NA, .5)), "finite margins")
  expect_error(example(marginsUp = c(.5, .5), insideSize = 0), "insideSize")
  expect_error(example(marginsUp = c(.5, .5), labels = c("a", "a")), "unique")
  expect_error(example(marginsUp = c(a = .5, b = .5), labels = c("a", "c")),
               "names must match")
  s <- rep(.5 - 1e-13, 2)
  fit <- calibrate_chain(s, c(7, 7), rep(2 / 7, 2), c("A", "B"),
    c(3, 3), rep(2 / 3, 2), c("C", "D"))
  expect_true(chain_state(fit)$chain$markets$outside[2])
})
