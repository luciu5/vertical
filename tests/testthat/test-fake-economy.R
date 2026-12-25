test_that("synthetic industries preserve dollar requirements at reference quotes", {
  ids <- c("food", "grain")
  owners <- list("grain" = c("farm", "joint"), "food" = c("joint", "food", "other"))
  draw <- function() fake_economy(toy_inputs(), industries = ids, n_firms = c("grain" = 2, "food" = 3),
    n_products = list("food" = c(1, 2, 1), "grain" = c(2, 1)),
    max_inputs = Inf, ownerPre = owners, seed = 42)
  x <- draw()
  expect_identical(x, draw())
  expect_identical(x$markets$id, ids)
  expect_true(x$circular)
  p <- x$products
  expect_equal(tabulate(match(p$market, ids)), c(4L, 3L))
  e <- x$edges
  i <- match(e$input, p$id)
  j <- match(e$output, p$id)
  expect_identical(e$conduct == "internal", p$owner[i] == p$owner[j])
  expect_true(any(e$conduct == "internal" & p$market[i] != p$market[j]))
  data <- toy_inputs()
  z <- chain_flows(x)
  expect_equal(sum(z$final) + sum(z$flows), sum(z$quantities))
  for (b in seq_len(nrow(p))) {
    for (a in ids) {
      target <- data[a, p$market[b]]
      expect_length(target, 1L)
      at <- which(j == b & p$market[i] == a)
      spent <- z$flows[at] * e$price[at] / z$quantities[b]
      expect_equal(sum(spent), target)
      # Multiproduct firms split the same total reference share.
      expect_equal(as.numeric(tapply(spent, p$owner[i[at]], sum)),
                   rep(target / length(owners[[a]]), length(owners[[a]])))
    }
  }
})

test_that("a generated economy solves, responds to costs and retains input identities", {
  x <- fake_economy(toy_inputs(), industries = c("grain", "food"), n_firms = 2, seed = 11)
  fit <- specify_model(x)
  post <- chain_state(simulate(fit, counterfactual(costs = c("grain_P1" = .1))))
  expect_lte(fit@diagnostics$max_residual, 1e-7)
  expect_lte(post$diagnostics$max_residual, 1e-7)
  expect_gt(post$prices["retail:grain_P1"], chain_state(fit)$prices["retail:grain_P1"])
  expect_identical(post$chain$edges$id, x$edges$id)
})

test_that("filtering inputs leaves retained coefficients unchanged", {
  x <- fake_economy(toy_inputs(), n_firms = 1L, max_inputs = 1, own_industry = FALSE, seed = 2)
  expect_equal(nrow(x$markets), 2L)
  links <- x$economy$links
  expect_false(any(links$input == links$output))
  expect_false(anyDuplicated(links$output) > 0)
  expect_true(all(x$edges$conduct == "outside"))
  A <- toy_inputs()
  expect_equal(links$coefficient, A[cbind(links$input, links$output)])
  y <- fake_economy(A * 0, industries = "food", seed = 2)
  expect_equal(nrow(y$edges), 0L)
  expect_identical(chain_flows(y)$quantities, chain_flows(y)$final)
})

test_that("industry selections and generator controls are checked", {
  expect_error(fake_economy(toy_inputs(), industries = c("grain", "grain")), "industries")
  expect_error(fake_economy(toy_inputs(), industries = "missing"), "industries")
  expect_error(fake_economy(toy_inputs(), max_inputs = 1.5), "max_inputs")
  expect_error(fake_economy(toy_inputs(), own_industry = NA), "own_industry")
  expect_error(fake_economy(toy_inputs(), seed = c(1, 2)), "seed")
})

test_that("input matrices use named supplier rows and buyer columns", {
  A <- toy_inputs()
  x <- fake_economy(A, seed = 8)
  expect_identical(fake_economy(A[, 2:1], seed = 8), x)
  expect_identical(fake_economy(Matrix::Matrix(A, sparse = TRUE), seed = 8), x)
  S <- A + t(A)
  expect_identical(fake_economy(Matrix::Matrix(S, sparse = TRUE), seed = 8),
                   fake_economy(S, seed = 8))
  expect_identical(.sc_rebuild(x)$economy, x$economy)
  y <- fake_economy(A, max_inputs = 1, seed = 11)
  expect_equal(y$economy$markets$full_bill, unname(colSums(A)))
  expect_equal(y$economy$markets$bill, unname(apply(A, 2, max)))
  expect_error(fake_economy(unname(A)), "requirements")
  expect_error(fake_economy(A[, 1, drop = FALSE]), "square")
  expect_error(fake_economy(A[, c(1, 1)]), "requirements")
  expect_error(fake_economy(-A), "nonnegative")
  A[1, 2] <- NA_real_
  expect_error(fake_economy(A), "finite")
  expect_error(fake_economy(Matrix::Matrix(A, sparse = TRUE)), "finite")
})

test_that("conditional accounting matches all shared full-game fields", {
  x <- fake_economy(toy_inputs(), industries = c("grain", "food"), seed = 19)
  dag <- fake_network(seed = 19)
  for (net in list(x, dag)) {
    net$edges$tariff <- rep_len(c(0, .1), nrow(net$edges))
    game <- .sc_game(net, agreements = FALSE)
    observed <- chain_flows(net)
    expect_identical(observed, game$account()[names(observed)])
    expect_null(.sc_layout(net, conditional = TRUE)$edge_map)
  }
})
