test_that("batched validation handles mixed and unordered groups", {
  ids <- sprintf("g%03d", 1:144)
  g <- data.frame(model = rep(c("ces", "logit"), 72),
                  requirement = .1, elasticity = 2, K = 0, signed = FALSE)
  id <- rep(seq_along(ids), rep(1:3, 48))
  id <- id[order(seq_along(id) %% 7)]
  e <- data.frame(price = 1, tariff = .02, duty = .1, conduct = "posted",
                  weight = rep(.25, length(id)), meanval = -log(3))
  eligible <- id > 4
  expect_silent(.sc_validate_sources(g, e, id, eligible))
  g$K[144] <- -1
  expect_error(.sc_validate_sources(g, e, id, eligible), "Logit K")
  g$signed[144] <- TRUE
  expect_silent(.sc_validate_sources(g, e, id, eligible))
  g$elasticity[143] <- 1 + 1e-10
  expect_error(.sc_validate_sources(g, e, id, eligible), "Non-finite sourcing")
})

test_that("deviation grids use live contracts and keep distinct duties", {
  x <- fake_economy(toy_inputs(), n_firms = 3, seed = 4)
  x$edges$active[1] <- FALSE
  x$edges$duty[4] <- .17
  x <- .sc_rebuild(x)
  game <- .sc_game(x)
  state <- game$evaluate()
  for (i in unique(stats::na.omit(game$index))) {
    groups <- game$layout$affected[[as.character(i)]]
    for (g in groups) {
      group <- game$groups[[g]]
      expect_equal(state$delivered[game$delivered_row[group$k]],
                   state$delivered[group$edges$id])
    }
    unpacked <- game
    unpacked$source_plan <- seq_along(game$groups)
    expect_setequal(.sc_trials(game, state, i), .sc_trials(unpacked, state, i))
  }
})
