test_that("compact recipes retain buyer-specific contracts and local slopes", {
  ids <- letters[1:8]
  A <- matrix(seq(.001, .014, length.out = 64L), 8L, dimnames = list(ids, ids))
  firms <- rep(1:4, 2)
  x <- fake_economy(A, n_firms = firms, seed = 3)
  e <- x$edges
  # Mix CES, Logit, fixed quotes, own transfers, and partially available
  # choice sets. Reverse the order to uncouple edge IDs from table positions.
  ces <- ids[c(2L, 4L)]
  x$categories$model[x$categories$category %in% ces] <- "ces"
  k <- e$category %in% ces
  e$weight[k] <- 1 / firms[match(e$category[k], ids)]
  e$meanval[k] <- NA_real_
  e$active[which(e$category == ids[4] & e$conduct == "posted")[1L]] <- FALSE
  e$duty[seq(1, nrow(e), 17)] <- .05
  e$tariff[seq(1, nrow(e), 11)] <- .12
  x$edges <- e[rev(seq_len(nrow(e))), ]
  x <- .sc_rebuild(x)
  game <- .sc_game(x, screen = TRUE)
  expect_true(length(game$groups) >= 128L && anyDuplicated(game$source_plan) > 0L)
  expect_equal(chain_flows(x)$flows, game$evaluate()$flows, tolerance = 1e-12)
  z <- game$start * seq(.92, 1.1, length.out = length(game$start))
  fit <- game$evaluate(z)
  # Recover each physical requirement from the shipment and check it
  # against a separate sourcing calculation with the original table rows.
  h <- numeric(nrow(e))
  for (i in seq_along(game$groups)) {
    g <- game$groups[[i]]
    rows <- x$edges[g$k, ]
    h[g$k] <- .sc_source(x$categories[i, ], rows, fit$delivered[rows$id])$h
  }
  expect_equal(unname(fit$flows), unname(h * fit$quantities[game$layout$output]),
               tolerance = 1e-12)
  direction <- sin(seq_along(z))
  delta <- 1e-6 * direction
  slope <- (game$account(z + delta, full = FALSE)$flows -
            game$account(z - delta, full = FALSE)$flows) / 2e-6
  expect_equal(as.vector(fit$dx %*% direction), unname(slope), tolerance = 1e-7)
})
