test_that("second-score edge calibration matches archived payments and costs", {
  x <- vertical_inputs()
  net <- with(x, observed_network(shares_down, prices_down, margins_down,
    owner_pre_down, prices_up, margins_up, owner_pre_up,
    insideSize = inside_size, labels = labels))
  # The archived market has two negative physical costs. Keep the warning
  # visible for any other set of links.
  fit <- withCallingHandlers(
    calibrate(net$spec, net$observations[4:1, ], variant = "auction2nd",
              priceOutside = x$price_outside),
    warning = function(w) {
      if (grepl("^Negative downstream marginal costs .*: eproduct1,eproduct2$",
                conditionMessage(w))) invokeRestart("muffleWarning")
    })
  k <- chain_state(fit)$kernel
  ref <- vertical_fixture$second_score
  expect_s4_class(k, ref$class)
  expect_identical(k@down@labels, net$spec$edges$id)
  expect_equal(k@down@slopes, ref$parameters$down)
  expect_equal(unname(k@up@bargpowerPre), ref$parameters$bargpowerPre)
  expect_equal(unname(k@down@pricePre), ref$prices$pre$down)
  expect_equal(unname(k@up@pricePre), ref$prices$pre$up)
  expect_equal(unname(k@down@mcPre), ref$costs$pre$down)
  # Use the absolute bound from the linked replay for every supplier.
  expect_lt(max(abs(unname(k@up@mcPre) - ref$costs$pre$up)), 1e-6)
  expect_equal(as.numeric(calcShares(k)), ref$shares$pre)
  expect_equal(k@down@insideSize, x$inside_size)

  merger <- counterfactual(ownership = c(uproduct2 = "U1", uproduct4 = "U1"))
  fixture_auction({
    post <- chain_state(simulate(fit, merger))
    post$kernel
  })
  expect_equal(unname(post$delivered), ref$prices$post$up)
  retail <- post$chain$products$price[match(net$spec$edges$output, post$chain$products$id)]
  expect_equal(retail, ref$prices$post$down)
  # As in the vector fixture, quantity is winning probability times market size.
  expect_equal(unname(post$flows), ref$shares$post * x$inside_size / sum(x$shares_down))
})

test_that("nested retail margins identify separate scales in edge order", {
  s <- c(.15, .20, .12, .18, .08)
  nests <- c("red", "red", "blue", "blue", "green")
  sigma <- c(red = .4, blue = .7, green = 1)
  z <- unname(sigma[nests])
  within <- s / ave(s, nests, FUN = sum)
  # Independent single-product retailers with sensitivity 1.3 and equal
  # gains on each link give this closed-form solution for both markups.
  markup <- z / (1.3 * (1 - (1 - z) * within - z * s))
  w <- 2 + markup
  p <- w + 1 + markup
  net <- observed_network(s, p, markup / p, LETTERS[1:5], w, markup / w,
                          letters[1:5], insideSize = 100 * sum(s))
  net$spec$products <- net$spec$products[10:1, ]
  obs <- transform(net$observations, nests = nests)[5:1, ]
  estimated <- calibrate(net$spec, obs, nest_constraint = FALSE)
  supplied <- calibrate(net$spec, obs, sigma = c(blue = .7, red = .4))
  for (fit in list(estimated, supplied)) {
    k <- chain_state(fit)$kernel
    expect_identical(as.character(k@down@nests), nests)
    expect_equal(k@down@slopes$sigma, sigma, tolerance = 1e-5)
    expect_equal(k@down@slopes$alpha, -1.3, tolerance = 1e-5)
    expect_equal(unname(k@up@bargpowerPre), rep(.5, 5), tolerance = 1e-5)
    expect_equal(as.numeric(calcShares(k)), s, tolerance = 1e-6)
  }
  expect_error(calibrate(net$spec, obs, variant = "auction2nd"), "not supported")
  obs$nests[1] <- NA_character_
  expect_error(calibrate(net$spec, obs), "nest label")
})

test_that("pooled network observations identify a missing supplier margin", {
  s <- c(.15, .2)
  net <- observed_network(s, c(5, 5), 1 / (1 - s) / 5, c("D", "E"),
                          c(2, 2), c(.25, NA), c("U", "U"))
  fit <- calibrate(net$spec, net$observations, constrain = "wholesaler",
                   supplier_missing = "identify")
  k <- chain_state(fit)$kernel
  expect_equal(unname(k@up@mcPre), rep(1.5, 2), tolerance = 1e-6)
  expect_equal(unname(k@up@bargpowerPre), rep(40 / 53, 2), tolerance = 1e-6)
  expect_error(calibrate(net$spec, net$observations, constrain = "pair",
                         supplier_missing = "identify"), "do not identify")
})

test_that("an explicit outside share survives two-tier normalization", {
  s <- rep(.5 - 1e-13, 2)
  net <- observed_network(s, c(7, 7), rep(2 / 7, 2), c("A", "B"),
                          c(3, 3), rep(2 / 3, 2), c("C", "D"))
  fit <- calibrate(net$spec, net$observations, chain_level = "full")
  k <- chain_state(fit)$kernel
  expect_true(is.na(k@down@normIndex))
  expect_identical(k@down@shareInside, sum(s))
})
