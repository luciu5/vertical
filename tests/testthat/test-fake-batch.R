test_that("generated DAGs work directly as ioverse batch designs", {
  markets <- igraph::graph_from_literal(inputs -+ shops)
  draws <- function(solve) antitrust::simulate_markets(
    n = 2, generator = fake_network, seed = 712, markets = markets,
    n_firms = c(shops = 3, inputs = 2), realizer = solve)
  specs <- draws(NULL)
  fits <- draws(specify_model)
  expect_equal(specs$diagnostics$n_success, 2)
  expect_equal(fits$diagnostics$n_success, 2)
  expect_identical(specs$seeds, fits$seeds)
  for (i in 1:2) {
    design <- specs$markets[[i]]
    expect_identical(design$seed, specs$seeds[[i]])
    expect_s3_class(design, "SupplyChainDAG")
    expect_s4_class(fits$markets[[i]], "SupplyChainFit")
    expect_identical(chain_state(fits$markets[[i]])$chain$seed, design$seed)
    expect_identical(chain_state(fits$markets[[i]])$prices,
                     chain_state(specify_model(design))$prices)
  }
  expect_false(identical(specs$markets[[1]]$products, specs$markets[[2]]$products))
  printed <- capture.output(out <- print(specs$markets[[1]]))
  expect_identical(out, specs$markets[[1]])
  expect_match(printed[1], "2 markets, 5 firms, 5 products")
  expect_true(any(grepl("inputs", printed)))
})
