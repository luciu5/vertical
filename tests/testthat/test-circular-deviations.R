# The reference re-clears every block and differentiates every control.
# Check gains and slopes at actual deviations, including joint price changes.
expect_reduced_trials <- function(x) {
  game <- .sc_game(x, screen = TRUE)
  z <- game$start * rep_len(c(.94, 1.06, 1.01), length(game$start))
  state <- game$evaluate(z)
  probes <- game$reduced_trials(state)
  ids <- setdiff(seq_along(z), game$bilateral)
  for (idx in split(ids, game$owner[ids])) {
    firm <- game$owner[idx[1]]
    probe <- probes(idx)
    for (scale in list(.2, 1, 3, c(.5, 2))) {
      trial <- z
      trial[idx] <- z[idx] * rep_len(scale, length(idx))
      full <- game$account(trial, full = FALSE)
      part <- probe(trial[idx])
      expect_equal(part[[1]], full$profits[[firm]], tolerance = 1e-9)
      expect_equal(unname(part[[2]]), unname(full$gradient[idx]), tolerance = 1e-9)
    }
  }
}

test_that("return paths through unchanged markets survive the reduction", {
  # One CES category per buyer, and a second parallel one on the first pair.
  n <- 4L
  m <- data.frame(id = letters[1:n], size = 10, alpha = 1)
  p <- data.frame(id = LETTERS[1:(2*n)], market = rep(m$id, each = 2),
                  owner = LETTERS[1:(2*n)], cost = 1, delta = 2, price = 2)
  g <- data.frame(product = p$id, category = "x", requirement = .2,
                  model = "ces", elasticity = 4)
  e <- data.frame(input = rep(p$id, each = 2),
                  output = p$id[c(3,4,3,4,5,6,5,6,7,8,7,8,1,2,1,2)],
                  category = "x", price = 1.7, weight = .5, tariff = c(0, .08))
  g <- rbind(g, transform(g[3:4, ], category = "y"))
  e <- rbind(e, transform(e[1:4, ], category = "y"))
  e$id <- paste0("edge", seq_len(nrow(e)))
  e$control <- e$input
  x <- supply_chain(m, p, g, e, circular = TRUE)
  expect_reduced_trials(x)
  # Compare the complete deviation check away from equilibrium. The game
  # must find profitable deviations and the same portfolio curvature.
  small <- fake_economy(toy_inputs(), industries = "grain", n_firms = 2, seed = 11)
  game <- .sc_game(small, screen = TRUE)
  state <- game$evaluate(game$start * 1.4)
  fast <- .sc_checks(game, state, 1e-7)
  game$reduced_trials <- NULL
  slow <- .sc_checks(game, state, 1e-7)
  expect_gt(max(vapply(slow, function(x) x$gain, numeric(1))), 0)
  expect_equal(fast, slow, tolerance = 1e-7)
})

test_that("common owners retain internal sales and fixed-price alternatives", {
  x <- fake_economy(toy_inputs(), industries = c("grain", "food"), n_firms = 2,
    n_products = list(c(2,1), c(1,1)), ownerPre = list(c("A","B"), c("A","C")), seed = 19)
  e <- x$edges
  idx <- e$input == "grain_P1" & e$conduct == "posted"
  e$conduct[idx] <- "outside"
  e$control[idx] <- e$id[idx]
  e$tariff <- rep_len(c(0, .04, .1), nrow(e))
  x$edges <- e
  expect_reduced_trials(.sc_rebuild(x))
  # A sole producer may have only a retail control and no input sales.
  expect_reduced_trials(fake_economy(toy_inputs(), industries = "grain", own_industry = FALSE,
                                     n_firms = 1, seed = 3))
  expect_null(.sc_game(x)$reduced_trials)
})

test_that("nested demand and frozen bilateral transfers retain whole-portfolio incentives", {
  x <- fake_economy(toy_inputs(), industries = c("grain", "food"), n_firms = 2L, seed = 55)
  x$markets$demand <- "logit_nests"
  x$products$nest <- "inside"
  x$products$sigma <- .7
  k <- which(x$edges$conduct == "posted")[1]
  x$edges$conduct[k] <- "bargain"
  x$edges$control[k] <- x$edges$id[k]
  x$edges$power[k] <- .5
  expect_reduced_trials(.sc_rebuild(x))
})
