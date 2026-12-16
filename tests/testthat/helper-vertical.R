vertical_fixture <- local({
  path <- testthat::test_path("fixtures", "pre-extraction-vertical.rds")
  readRDS(path)
})

vertical_inputs <- function() vertical_fixture$metadata$input

vertical_case_args <- function(case) {
  x <- vertical_inputs()
  args <- list(
    sharesDown = x$shares_down,
    pricesDown = x$prices_down,
    marginsDown = x$margins_down,
    ownerPreDown = x$owner_pre_down,
    ownerPostDown = x$owner_pre_down,
    pricesUp = x$prices_up,
    marginsUp = x$margins_up,
    ownerPreUp = x$owner_pre_up,
    ownerPostUp = x$owner_pre_up,
    insideSize = x$inside_size,
    priceOutside = x$price_outside,
    labels = x$labels
  )
  if (identical(case, "flat_upstream_horizontal")) {
    args$ownerPostUp <- rep("U1", 4L)
    args$mcDeltaUp <- rep(-.01, 4L)
    args$mcDeltaDown <- rep(-.01, 4L)
  } else if (identical(case, "flat_vertical")) {
    args$ownerPostDown <- c("U1", "U1", "D2", "D2")
  } else if (identical(case, "hybrid_upstream")) {
    args$ownerPostUp <- rep("U1", 4L)
    args$ownerPostDown <- c("U1", "U1", "D2", "D2")
  } else if (identical(case, "flat_downstream_horizontal")) {
    args$ownerPostDown <- rep("D1", 4L)
  } else if (identical(case, "second_score")) {
    args$supplyDown <- "2nd"
    args$ownerPostUp <- rep("U1", 4L)
  } else if (identical(case, "nested_bertrand")) {
    args$ownerPostUp <- rep("U1", 4L)
    args$nests <- c("n1", "n1", "n2", "n2")
    args$sigma <- .1
  } else if (identical(case, "wholesaler")) {
    args$ownerPostUp <- rep("U1", 4L)
    args$chain_level <- "wholesaler"
  } else if (identical(case, "retailer")) {
    args$ownerPostUp <- rep("U1", 4L)
    args$chain_level <- "retailer"
  } else {
    stop("unknown vertical fixture case: ", case)
  }
  args
}

# The archived market has two negative downstream costs. Surface any other
# warning, including any change in which products have negative costs.
fixture_costs <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("^Negative (downstream )?marginal costs were calibrated for the following firms: product1,product2$",
              conditionMessage(w))) invokeRestart("muffleWarning")
  })
}

# Some nleqslv builds report a small step on this auction. Independently
# check the returned equations before accepting that termination.
fixture_auction <- function(expr) {
  result <- withCallingHandlers(expr, warning = function(w) {
    if (identical(conditionMessage(w),
        "'calcPrices' may not have fully converged. 'nleqslv' termcd: 2"))
      invokeRestart("muffleWarning")
  })
  expect_lt(max(abs(vertical_second_score_residual(result))), 1e-7)
  result
}

vertical_make_case <- function(case) {
  build <- function() fixture_costs(do.call(vertical.barg, vertical_case_args(case)))
  if (case == "second_score") fixture_auction(build()) else build()
}

# Only cache unmodified baseline fits. Lifecycle and instrumentation tests
# request fresh construction and never populate the shared cache.
vertical_calibrate <- local({
  cache <- new.env(parent = emptyenv())
  function(case = "flat_vertical", chain_level = "full", fresh = FALSE) {
    case <- match.arg(case, c("flat_vertical", "nested_bertrand", "second_score"))
    key <- paste(case, chain_level)
    if (!fresh && !is.null(cache[[key]])) return(cache[[key]])
    x <- vertical_inputs()
    args <- list(
      demand = if (identical(case, "nested_bertrand")) "logit_nests" else "logit",
      conduct = "vertical_bargaining",
      prices = x$prices_down,
      shares = x$shares_down,
      margins = x$margins_down,
      ownerPre = x$owner_pre_down,
      pricesUp = x$prices_up,
      marginsUp = x$margins_up,
      ownerPreUp = x$owner_pre_up,
      insideSize = x$inside_size,
      priceOutside = x$price_outside,
      labels = x$labels
    )
    if (identical(case, "nested_bertrand")) {
      args$nests <- c("n1", "n1", "n2", "n2")
      args$sigma <- .1
    }
    if (case == "second_score") args$variant <- "auction2nd"
    args$chain_level <- chain_level
    fit <- fixture_costs(do.call(vertical::calibrate, args))
    if (!fresh) cache[[key]] <- fit
    fit
  }
})

stored_prices <- function(x, pre = TRUE) {
  if (is(x, "VerticalFit")) x <- x@model
  if (pre) list(up = x@up@pricePre, down = x@down@pricePre) else
    list(up = x@up@pricePost, down = x@down@pricePost)
}

# Demand and cost inputs for the positive-cost reporting and solver tests
# are fixed. Each caller gets an ordinary copy-on-modify S4 value.
reporting_fit <- local({
  fit <- NULL
  function() {
    if (is.null(fit)) fit <<- make_reporting_fit()
    fit
  }
})

make_reporting_fit <- function() {
  s <- c(.15, .20, .12, .18)
  m <- 1 / (1 - s)
  w <- c(1, 1.2, .9, 1.1) + m
  p <- w + c(.5, .6, .4, .55) + m
  calibrate("logit", prices = p, shares = s, margins = m/p,
    ownerPre = paste0("D", 1:4), pricesUp = w, marginsUp = m/w,
    ownerPreUp = paste0("U", 1:4), insideSize = 65)
}

vertical_price_residual <- function(object) {
  active <- object@down@subset
  prices <- stored_prices(object, FALSE)
  costs <- calcMC(object, preMerger = FALSE)
  margins <- calcMargins(object, preMerger = FALSE, level = TRUE)
  up <- prices$up - costs$up - margins$up
  down <- prices$down - prices$up - costs$down - margins$down
  switch(object@chain_level, wholesaler = up[active], retailer = down[active],
         full = c(up[active], down[active]))
}

vertical_second_score_residual <- function(object) {
  up <- object@up
  down <- object@down
  active <- down@subset
  price_up <- up@pricePost[active]
  price_down <- down@pricePost[active]
  costs <- calcMC(object, preMerger = FALSE)
  down@ownerPost <- ownerToMatrix(down, preMerger = FALSE)
  meanval <- down@slopes$meanval
  meanval[active] <- meanval[active] +
    down@slopes$alpha * (price_up - down@priceOutside)
  down@slopes$meanval <- meanval
  shares <- calcShares(down, preMerger = FALSE, revenue = FALSE)
  shares <- shares[active]
  margins_down <- calcMargins(down, preMerger = FALSE, level = TRUE)
  margins_down <- margins_down[active]
  diversion <- tcrossprod(1 / (1 - shares), shares) * shares
  diag(diversion) <- -shares
  upstream <- (object@ownerUpLambdaPost[active, active, drop = FALSE] * diversion) %*%
    (price_up - costs$up[active]) -
    (object@ownerDownLambdaPost[active, active, drop = FALSE] * diversion) %*%
    margins_down
  downstream <- price_down - price_up - costs$down[active] - margins_down
  c(downstream, as.vector(upstream))
}

vertical_expect_equal <- function(actual, expected, tolerance = 1e-7,
                                  info = NULL) {
  strip_names <- function(x) {
    if (is.list(x)) return(lapply(x, strip_names))
    if (is.numeric(x)) return(unname(x))
    x
  }
  testthat::expect_equal(strip_names(actual), strip_names(expected),
                         tolerance = tolerance, info = info)
}

vertical_expect_fixture <- function(case, compare_flags = TRUE,
                                    compare_hhi = TRUE,
                                    compare_summary = TRUE,
                                    summary_tolerance = 1e-4) {
  expected <- vertical_fixture[[case]]
  fit <- vertical_make_case(case)

  testthat::expect_equal(class(fit)[[1L]], expected$class)
  testthat::expect_equal(fit@supplyDown, expected$flags$supplyDown)
  if (compare_flags) {
    testthat::expect_equal(fit@isHorizontal, expected$flags$isHorizontal)
    testthat::expect_equal(fit@isUpstream, expected$flags$isUpstream)
  }
  testthat::expect_equal(fit@constrain, expected$flags$constrain)
  testthat::expect_equal(fit@chain_level, expected$flags$chain_level)

  vertical_expect_equal(fit@down@slopes, expected$parameters$down,
                        info = paste(case, "demand parameters"))
  vertical_expect_equal(fit@up@bargpowerPre,
                        expected$parameters$bargpowerPre,
                        info = paste(case, "pre bargaining power"))
  vertical_expect_equal(fit@up@bargpowerPost,
                        expected$parameters$bargpowerPost,
                        info = paste(case, "post bargaining power"))
  for (pre in c(TRUE, FALSE)) {
    suffix <- if (pre) "pre" else "post"
    vertical_expect_equal(fixture_costs(calcMC(fit, pre)), expected$costs[[suffix]],
                          info = paste(case, suffix, "costs"))
    vertical_expect_equal(stored_prices(fit, pre), expected$prices[[suffix]],
                          info = paste(case, suffix, "prices"))
    vertical_expect_equal(calcMargins(fit, pre, level = TRUE),
                          expected$margins[[suffix]],
                          info = paste(case, suffix, "margins"))
    vertical_expect_equal(calcShares(fit, pre), expected$shares[[suffix]],
                          info = paste(case, suffix, "shares"))
    # Historical auction output omitted wholesale transfers in win probabilities.
    if (case == "second_score") {
      units <- expected$shares[[suffix]] * fit@down@mktSize
      vertical_expect_equal(calcQuantities(fit, pre), units)
      vertical_expect_equal(calcRevenues(fit, pre), units * expected$prices[[suffix]]$down)
      vertical_expect_equal(hhi(fit, pre, tier = "downstream"),
        HHI(units / sum(units), owner = fit@down@ownerPre))
      next
    }
    vertical_expect_equal(calcQuantities(fit, pre),
                          expected$quantities[[suffix]],
                          info = paste(case, suffix, "quantities"))
    vertical_expect_equal(calcRevenues(fit, pre),
                          expected$revenues[[suffix]],
                          info = paste(case, suffix, "revenues"))
  }
  if (compare_hhi && case != "second_score") {
    vertical_expect_equal(hhi(fit, TRUE), expected$hhi$pre,
                          info = paste(case, "pre HHI"))
    vertical_expect_equal(hhi(fit, FALSE), expected$hhi$post,
                          info = paste(case, "post HHI"))
  }
  vertical_expect_equal(CV(fit), expected$cv, info = paste(case, "CV"))
  vertical_expect_equal(calcPriceDelta(fit, levels = TRUE),
                        expected$price_delta,
                        info = paste(case, "price delta"))
  if (compare_summary) {
    invisible(capture.output(actual_summary <- summary(fit, market = TRUE)))
    # Compare unaffected fields. Independent basket tests cover the new indices.
    legacy <- expected$market_summary
    keep <- !grepl("Price Change", names(legacy))
    vertical_expect_equal(actual_summary[keep], legacy[keep],
                          tolerance = summary_tolerance,
                          info = paste(case, "market summary"))
  }
  vertical_expect_equal(calcProducerSurplus(fit, TRUE),
                        expected$producer_surplus$pre,
                        info = paste(case, "pre producer surplus"))
  vertical_expect_equal(calcProducerSurplus(fit, FALSE),
                        expected$producer_surplus$post,
                        info = paste(case, "post producer surplus"))
  invisible(fit)
}
