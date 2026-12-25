test_that("fixed-size Logit demand preserves volume and welfare differences", {
  m <- data.frame(id = "d", size = 100, alpha = 2, outside = FALSE)
  p <- data.frame(id = c("X", "Y"), market = "d", owner = c("X", "Y"),
                  cost = 1, price = 2, delta = -1000)
  # Symmetric duopoly markup is 1 / (alpha * (1 - 1/2)).
  fit <- specify_model(supply_chain(m, p))
  state <- chain_state(fit)
  expect_equal(unname(state$prices), c(2, 2))
  expect_equal(unname(state$final), c(50, 50))
  expect_equal(unname(state$dq), matrix(c(-50, 50, 50, -50), 2))
  expect_equal(state$surplus[["d"]], 50 * (log(2) - 1004))
  shock <- counterfactual(costs = c(X = .1, Y = .1))
  post <- simulate(fit, shock)
  expect_equal(chain_state(post)$final, state$final, tolerance = 1e-7)
  comparison <- antitrust::compare(post)
  expect_equal(comparison$delta[comparison$outcome == "consumer_welfare"], -10,
               tolerance = 1e-7)
  p$delta <- 4
  p$cost <- .5
  recovered <- calibrate_model(supply_chain(m, p), recover = p$id)
  expect_equal(chain_state(recovered)$chain$products$cost, c(1, 1))
  expect_error(simulate(fit, counterfactual(ownership = c(X = "Y"))), "No finite retail")
  expect_error(simulate(fit, counterfactual(exit = "X")), "single owner")
  expect_error(simulate(fit, counterfactual(exit = p$id)), "No available final")
})

test_that("outside choice is logical, market specific and enabled by default", {
  m <- data.frame(id = c("d", "e"), size = 60, alpha = 1)
  p <- data.frame(id = LETTERS[1:4], market = rep(m$id, each = 2), owner = LETTERS[1:4],
                  cost = 1, price = 3, delta = 3)
  expect_identical(supply_chain(m, p), supply_chain(transform(m, outside = TRUE), p))
  expect_error(supply_chain(transform(m, outside = 0), p), "logical")
  expect_error(supply_chain(transform(m, outside = NA), p), "logical")
  m$outside <- c(FALSE, TRUE)
  expect_equal(unname(.sc_evaluate(supply_chain(m, p))$final), c(30, 30, 20, 20))
})

test_that("disagreement can leave a fixed-price monopolist but cannot remove all options", {
  m <- data.frame(id = c("u", "d"), size = c(NA, 100), alpha = c(NA, 1), outside = FALSE)
  p <- data.frame(id = c("U", "X", "Y"), market = c("u", "d", "d"),
                  owner = c("U", "X", "U"), cost = 1,
                  price = c(NA, 4, 3), delta = c(NA, 4, 3))
  g <- data.frame(product = "X", category = "c", model = "ces", elasticity = 3)
  e <- data.frame(id = "ux", input = "U", output = "X", category = "c",
                  price = 2, weight = 1, conduct = "bargain", power = .5)
  state <- .sc_evaluate(supply_chain(m, p, g, e))
  expect_equal(state$bargaining$supplier_fallback, 100 * (3 - 1))
  expect_equal(state$bargaining$buyer_fallback, 0)
  # Both retailers rely on a common intermediary whose contract can fail.
  p$owner[3] <- "Y"
  m <- rbind(m, transform(m[1, ], id = "v"))
  p <- rbind(p, transform(p[1, ], id = "V", market = "v", owner = "V"))
  g <- transform(g[rep(1, 3), ], product = c("X", "Y", "U"))
  e$conduct <- "outside"
  e$power <- NA_real_
  e <- rbind(e, transform(e, id = "uy", output = "Y"),
             transform(e, id = "vu", input = "V", output = "U", conduct = "bargain", power = .5))
  expect_error(specify_model(supply_chain(m, p, g, e)), "Disagreement on vu.*No available final")
  e$conduct[1] <- "cournot"
  expect_error(supply_chain(m, p, g, e), "outside source")
})
