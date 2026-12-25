test_that("all simultaneous solvers recover the CES and retail equilibrium", {
  markets <- data.frame(id = c("u", "d"), size = c(NA, 100), alpha = c(NA, 1))
  products <- data.frame(id = LETTERS[1:4], owner = LETTERS[1:4], cost = 1,
    market = c("u", "u", "u", "d"), price = c(NA, NA, NA, 4),
    delta = c(NA, NA, NA, 4.6))
  categories <- data.frame(product = "D", category = "c", model = "ces", elasticity = 4)
  edges <- data.frame(id = letters[1:3], input = LETTERS[1:3], output = "D",
                      category = "c", weight = 1 / 3, price = 1.4)
  chain <- supply_chain(markets, products, categories, edges)
  shock <- counterfactual(tariff = c(a = .1))
  reference <- specify_model(chain)
  expect_identical(reference@diagnostics$solver, "newton")
  target <- chain_state(simulate(reference, shock))

  # Each supplier's elasticity is 4 * (1 - 1/3). At a one-half final
  # share the retail markup is 2 over unit cost 1 + 1.6.
  for (method in c("newton", "broyden", "BB", "fixed_point")) {
    fit <- specify_model(chain, solver = method)
    expect_equal(unname(fit@model$prices), c(4.6, rep(1.6, 3)), tolerance = 1e-7)
    expect_equal(unname(fit@model$flows), rep(50 / 3, 3), tolerance = 1e-7)
    post <- chain_state(simulate(fit, shock))
    expect_identical(post$diagnostics$solver, method)
    expect_gt(post$diagnostics$evaluations, 0L)
    expect_lte(post$diagnostics$max_residual, 1e-7)
    expect_equal(post$prices, target$prices, tolerance = 1e-7)
    expect_equal(post$profits, target$profits, tolerance = 1e-7)
  }
  expect_error(specify_model(chain, solver = "unknown"), "Choose solver")
  expect_error(specify_model(chain, solver = "fixed_point", maxit = 1), "solver failed")
})
