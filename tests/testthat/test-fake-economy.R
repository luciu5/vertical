test_that("synthetic industries preserve dollar requirements at reference quotes", {
  ids <- c("311FT", "111CA")
  owners <- list("111CA" = c("farm", "joint"), "311FT" = c("joint", "food", "other"))
  draw <- function() fake_economy(industries = ids, n_firms = c("111CA" = 2, "311FT" = 3),
    n_products = list("311FT" = c(1, 2, 1), "111CA" = c(2, 1)),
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
  data <- .bea_inputs("summary")$links
  z <- chain_flows(x)
  expect_equal(sum(z$final) + sum(z$flows), sum(z$quantities))
  for (b in seq_len(nrow(p))) {
    for (a in ids) {
      target <- data$coefficient[data$input == a & data$output == p$market[b]]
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
  x <- fake_economy(industries = c("111CA", "311FT"), n_firms = 2, seed = 11)
  fit <- specify_model(x)
  post <- chain_state(simulate(fit, counterfactual(costs = c("111CA_P1" = .1))))
  expect_lte(fit@diagnostics$max_residual, 1e-7)
  expect_lte(post$diagnostics$max_residual, 1e-7)
  expect_gt(post$prices["retail:111CA_P1"], chain_state(fit)$prices["retail:111CA_P1"])
  expect_identical(post$chain$edges$id, x$edges$id)
})

test_that("filtering inputs leaves retained coefficients unchanged", {
  x <- fake_economy(n_firms = 1L, max_inputs = 1, own_industry = FALSE, seed = 2)
  expect_equal(nrow(x$markets), 71L)
  links <- x$economy$links
  expect_false(any(links$input == links$output))
  expect_false(anyDuplicated(links$output) > 0)
  expect_true(all(x$edges$conduct == "outside"))
  all <- .bea_inputs("summary")$links
  cross <- all[all$input != all$output, ]
  top <- tapply(cross$coefficient, cross$output, max)
  expect_equal(links$coefficient, as.numeric(top[links$output]))
  y <- fake_economy("detail", industries = "814000", seed = 2)
  expect_equal(nrow(y$edges), 0L)
  expect_identical(chain_flows(y)$quantities, chain_flows(y)$final)
})

test_that("industry selections and generator controls are checked", {
  expect_error(fake_economy(industries = c("111CA", "111CA")), "industries")
  expect_error(fake_economy(industries = "missing"), "industries")
  expect_error(fake_economy(max_inputs = 1.5), "max_inputs")
  expect_error(fake_economy(own_industry = NA), "own_industry")
  expect_error(fake_economy(seed = c(1, 2)), "seed")
})

test_that("BEA keys, purchase orientation and coverage match the 2017 fixtures", {
  for (level in c("summary", "detail")) {
    m <- bea_industries(level)
    expect_equal(nrow(m), if (level == "summary") 71L else 402L)
    expect_identical(anyDuplicated(m$id), 0L)
    z <- .bea_inputs(level)$links
    expect_true(all(z$input %in% m$id & z$output %in% m$id))
    expect_true(all(is.finite(z$coefficient) & z$coefficient > 0))
    expect_identical(anyDuplicated(z[c("input", "output")]), 0L)
  }
  x <- fake_economy(industries = c("111CA", "311FT"), seed = 8)
  d <- x$economy$links
  expect_equal(d$coefficient[d$input == "111CA" & d$output == "311FT"], .2270626,
               tolerance = 1e-6)
  expect_equal(d$coefficient[d$input == "311FT" & d$output == "111CA"], .06639333,
               tolerance = 1e-6)
  expect_true(all(x$economy$markets$full_bill > x$economy$markets$bill))
  expect_identical(.sc_rebuild(x)$economy, x$economy)
})

test_that("conditional accounting matches all shared full-game fields", {
  x <- fake_economy(industries = c("111CA", "311FT"), seed = 19)
  dag <- fake_network(seed = 19)
  for (net in list(x, dag)) {
    net$edges$tariff <- rep_len(c(0, .1), nrow(net$edges))
    game <- .sc_game(net, agreements = FALSE)
    observed <- chain_flows(net)
    expect_identical(observed, game$account()[names(observed)])
    expect_null(.sc_layout(net, conditional = TRUE)$edge_map)
  }
})
