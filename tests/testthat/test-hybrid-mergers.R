vertical_manual_hhi <- function(object, preMerger, tier,
                                revenue = FALSE) {
  shares <- calcShares(object, preMerger = preMerger, revenue = revenue)
  shares <- shares / sum(shares, na.rm = TRUE)
  owners <- switch(
    tier,
    upstream = if (preMerger) object@up@ownerPre else object@up@ownerPost,
    downstream = if (preMerger) object@down@ownerPre else object@down@ownerPost
  )
  as.vector(HHI(shares, owner = owners))
}

test_that("hybrid classification uses ownership relationships", {
  upstream <- vertical_make_case("hybrid_upstream")
  expect_identical(merger_type(upstream), "hybrid")
  expect_true(upstream@isHorizontal)
  expect_true(upstream@isUpstream)

  downstream_args <- vertical_case_args("flat_vertical")
  downstream_args$ownerPostDown <- rep("U1", 4L)
  downstream <- fixture_costs(do.call(vertical.barg, downstream_args))
  expect_identical(merger_type(downstream), "hybrid")
  expect_true(downstream@isHorizontal)
  expect_false(downstream@isUpstream)

  both_args <- vertical_case_args("hybrid_upstream")
  both_args$ownerPostDown <- rep("U1", 4L)
  both <- fixture_costs(do.call(vertical.barg, both_args))
  expect_identical(merger_type(both), "hybrid")
  expect_true(both@isHorizontal)
  expect_true(both@isUpstream)

  both_horizontal_args <- vertical_case_args("hybrid_upstream")
  both_horizontal_args$ownerPostDown <- rep("D1", 4L)
  both_horizontal <- fixture_costs(do.call(vertical.barg, both_horizontal_args))
  expect_identical(merger_type(both_horizontal), "horizontal")
  expect_length(hhi(both_horizontal, preMerger = FALSE), 2L)

  expect_identical(merger_type(vertical_make_case("flat_upstream_horizontal")),
                   "horizontal")
  expect_identical(merger_type(vertical_make_case("flat_downstream_horizontal")),
                   "horizontal")
  expect_identical(merger_type(vertical_make_case("flat_vertical")), "vertical")
  expect_identical(merger_type(vertical_calibrate()), "none")
})

test_that("classification handles restructurings and non-aligned integration", {
  model <- vertical_calibrate()@model
  model@up@ownerPre <- model@up@ownerPost <- c("U1", "U2", "U3", "U4")
  model@down@ownerPre <- c("D1", "D2", "D3", "D4")
  model@down@ownerPost <- c("D1", "U1", "D3", "D4")
  expect_identical(merger_type(model), "vertical")

  model@down@ownerPost <- c("U1", "D2", "D3", "D4")
  expect_identical(merger_type(model), "vertical")

  model@down@ownerPost <- c("X1", "X2", "X3", "X4")
  expect_identical(merger_type(model), "none")

  model@down@ownerPre <- c("U1", "D2", "D3", "D4")
  model@down@ownerPost <- c("D1", "D2", "D3", "D4")
  expect_identical(merger_type(model), "restructuring")

  model@up@ownerPre <- model@up@ownerPost <- c("U1", "U2", "U3", "U3")
  model@down@ownerPre <- c("U1", "D1", "D2", "D2")
  model@down@ownerPost <- c("U1", "D1", "D1", "D1")
  expect_identical(merger_type(model), "horizontal")
})

test_that("hybrid Bertrand economics match the pre-extraction implementation", {
  fit <- vertical_expect_fixture("hybrid_upstream", compare_flags = FALSE,
    compare_hhi = FALSE, compare_summary = FALSE)
  expect_lt(max(abs(vertical_price_residual(fit))), 1e-7)
})

test_that("hybrid concentration is reported separately by tier", {
  fit <- vertical_make_case("hybrid_upstream")
  for (pre in c(TRUE, FALSE)) {
    expected <- c(
      upstream = vertical_manual_hhi(fit, pre, "upstream"),
      downstream = vertical_manual_hhi(fit, pre, "downstream")
    )
    expect_equal(hhi(fit, preMerger = pre), expected, tolerance = 1e-8)
    expect_equal(hhi(fit, preMerger = pre, tier = "upstream"),
                 unname(expected[["upstream"]]), tolerance = 1e-8)
    expect_equal(hhi(fit, preMerger = pre, tier = "downstream"),
                 unname(expected[["downstream"]]), tolerance = 1e-8)
  }

  printed <- capture.output(market <- summary(fit, market = TRUE))
  expect_true(length(printed) > 0L)
  expect_true(all(c("Upstream HHI Change", "Downstream HHI Change") %in%
                    names(market)))
  expect_false("HHI Change" %in% names(market))
})

test_that("hybrid simulation and sequential promotion retain transition types", {
  fit <- vertical_calibrate()
  owner_post <- list(
    up = rep("U1", 4L),
    down = c("U1", "U1", "D2", "D2")
  )
  direct <- vertical_make_case("hybrid_upstream")
  simulated <- simulate(fit, ownerPost = owner_post)
  expect_identical(merger_type(simulated), "hybrid")
  vertical_expect_equal(stored_prices(simulated, FALSE), stored_prices(direct, FALSE))

  change <- counterfactual(ownership = owner_post)
  cf <- add_step(change, costs = list(up = rep(-.01, 4), down = rep(-.01, 4)))
  keys <- c("merger_type", "merger_components", "merger_parties")
  metadata <- function(x) attr(x, "counterfactual", exact = TRUE)
  expected <- metadata(simulated)[keys]
  expect_identical(expected$merger_type, "hybrid")
  expect_true(expected$merger_components$vertical)
  expect_identical(expected$merger_parties, list(upstream = rep(TRUE, 4),
    downstream = c(TRUE, TRUE, FALSE, FALSE)))
  for (baseline in list(fit, as_vertical_trade_fit(fit))) {
    single <- metadata(simulate(baseline, change))
    expect_identical(single[keys], expected)
    expect_identical(single$fields, change)
    expect_identical(single$model_spec, baseline@spec)
    path <- simulate(baseline, cf)
    expect_identical(unname(merger_type(path)), c("hybrid", "none"))
    expect_identical(metadata(result_at(path, 1))[keys], expected)
    expect_identical(metadata(final_result(path))$merger_type, "none")
  }

  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  saveRDS(simulated, file)
  expect_identical(merger_type(readRDS(file)), "hybrid")
})

test_that("all registered vertical variants solve hybrid ownership", {
  nested_args <- vertical_case_args("hybrid_upstream")
  nested_args$nests <- c("n1", "n1", "n2", "n2")
  nested_args$sigma <- .1
  nested <- fixture_costs(do.call(vertical.barg, nested_args))
  expect_identical(merger_type(nested), "hybrid")
  expect_true(all(is.finite(c(nested@up@pricePost,
                              nested@down@pricePost))))
  expect_lt(max(abs(vertical_price_residual(nested))), 1e-7)

  second_args <- vertical_case_args("hybrid_upstream")
  second_args$supplyDown <- "2nd"
  expect_no_warning(second <- fixture_costs(do.call(vertical.barg, second_args)))
  expect_identical(merger_type(second), "hybrid")
  expect_equal(
    unname(second@up@pricePost),
    c(30.51241463, 33.88537865, 99.34251962, 102.71548363),
    tolerance = 1e-6
  )
  expect_equal(
    unname(second@down@pricePost),
    c(66.67912191, 62.47280592, 127.23382012, 123.02750413),
    tolerance = 1e-6
  )
  expect_lt(max(abs(vertical_second_score_residual(second))), 1e-7)

  for (chain_level in c("wholesaler", "retailer")) {
    args <- vertical_case_args("hybrid_upstream")
    args$chain_level <- chain_level
    expect_warning(result <- fixture_costs(do.call(vertical.barg, args)),
                   if (chain_level == "retailer") "Divisional pricing" else NA)
    expect_identical(merger_type(result), "hybrid")
    expect_true(all(is.finite(c(result@up@pricePost,
                                result@down@pricePost))))
  }
})
