source_case <- function(model) {
  category <- data.frame(product = "car", category = "paint", model = model,
                         requirement = 2, elasticity = 3, K = 4)
  e <- data.frame(id = c("red", "import", "blue"), input = c("A", "B", "C"),
                  output = "car", category = "paint", price = c(2, 2.5, 3),
                  tariff = c(.2, .1, 0), duty = c(.1, 0, .3),
                  conduct = c("cournot", "outside", "cournot"))
  if (model == "ces") e$weight <- c(.5, 1, 2) else e$meanval <- c(.5, 0, -1)
  list(cat = category, e = e)
}

test_that("sourcing respects expenditure, envelope and substitution identities", {
  for (model in c("ces", "logit")) {
    z <- source_case(model)
    d <- .sc_graph_price(z$e)
    src <- function(p) .sc_source(z$cat, z$e, p)
    s <- src(d)
    expect_equal(sum(s$h * d) + s$B, 2 * s$P)
    expect_equal(sum(s$share), 1)
    expect_equal(s$jacobian, t(s$jacobian))
    for (step in c(1e-4, 1e-5)) {
      for (j in seq_along(d)) {
        change <- diag(3)[, j] * step
        l <- src(d - change)
        r <- src(d + change)
        expect_equal((r$P - l$P) / step, s$h[j], tolerance = 1e-6)
        expect_equal((r$h - l$h) / (2 * step), s$jacobian[, j], tolerance = 1e-6)
        expect_equal((r$B - l$B) / (2 * step), -sum(d * s$jacobian[, j]),
                     tolerance = 1e-6)
      }
    }
    # A purely administrative split must leave costs and total flows unchanged.
    split <- z$e[c(1, 2, 3, 1), ]
    if (model == "ces") split$weight[c(1, 4)] <- .25
    else split$meanval[c(1, 4)] <- .5 - log(2)
    alt <- .sc_source(z$cat, split, d[c(1, 2, 3, 1)])
    expect_equal(alt$P, s$P)
    expect_equal(alt$B, s$B)
    expect_equal(alt$h[1] + alt$h[4], s$h[1])
  }
})

test_that("simultaneous entrants use one reference denominator and optional cost anchor", {
  for (model in c("ces", "logit")) {
    z <- source_case(model)
    e <- z$e
    d <- .sc_graph_price(e)
    base <- .sc_source(z$cat, e[2, ], d[2])
    field <- if (model == "ces") "weight" else "meanval"
    e[[field]][c(1, 3)] <- NA_real_
    target <- c(.2, NA, .1)
    for (ord in list(1:3, 3:1)) {
      for (preserve in c(FALSE, TRUE)) {
        anchor <- if (preserve) base$P else NULL
        a <- .sc_enter(z$cat, e[ord, ], d[ord], target[ord], anchor)
        s <- .sc_source(a$cat, a$edges, d[ord])
        expect_equal(s$share, c(.2, .7, .1)[ord])
        expected <- if (preserve) base$P else if (model == "ces")
          base$P * sqrt(.7) else base$P + log(.7) / 3
        expect_equal(s$P, expected)
      }
    }
    expect_error(.sc_enter(z$cat, e, d, c(.9, NA, .1)), "sum")
    expect_error(.sc_enter(z$cat, e, d, rep(.1, 3)), "known")
    expect_error(.sc_enter(z$cat, z$e, d, target), "exactly")
  }
})

test_that("Logit normalization is checked on the revised set", {
  z <- source_case("logit")
  z$cat$K <- 0
  z$e$meanval <- c(NA, 0, NA)
  enter <- function() .sc_enter(z$cat, z$e, rep(1000, 3), c(.2, NA, .3))
  expect_error(enter(), "negative resource")
  z$cat$signed <- TRUE
  a <- enter()
  expect_equal(.sc_source(a$cat, a$edges, rep(1000, 3))$share, c(.2, .5, .3))
})

test_that("conditional inverse recovers delivered prices and its Jacobian", {
  for (model in c("ces", "logit")) {
    z <- source_case(model)
    d <- .sc_graph_price(z$e)
    h <- .sc_source(z$cat, z$e, d)$h
    invert <- function(x) .sc_inverse(z$cat, z$e, 6, x, d[2])
    x <- 3 * h[-2]
    s <- invert(x)
    expect_equal(s$d, d)
    expect_equal(s$outside, 3 * h[2])
    for (j in 1:2) {
      delta <- diag(2)[, j] * 1e-6
      fd <- (invert(x + delta)$d - invert(x - delta)$d) / 2e-6
      expect_equal(fd[-2], s$jacobian[, j], tolerance = 1e-6)
    }
    expect_error(invert(c(10, 10)), "positive outside")
    expect_error(.sc_inverse(z$cat, z$e[-2, ], 6, x, d[2]), "outside")
  }
  tiny <- .sc_inverse(z$cat, z$e, 1, c(.5, .5 - 1e-10), 12)
  expect_equal(tiny$outside, 1e-10, tolerance = 1e-6)
  expect_true(all(is.finite(tiny$jacobian)))
})

test_that("conditional Cournot checks net prices and unilateral quantities", {
  for (model in c("ces", "logit")) {
    z <- source_case(model)
    fit <- sc_cournot(z$cat, z$e, 6, c(blue = 1.5, red = 1))
    expect_equal(unname(fit$price), (unname(fit$d) - z$e$duty) * (1 - z$e$tariff))
    expect_equal(unname(fit$price[2]), 2.5)
    expect_lt(max(abs(fit$diagnostics$foc)), 1e-9)
    for (j in 1:2) {
      i <- c(1, 3)[j]
      cost <- c(1, 1.5)[j]
      for (factor in c(.1, .9, 1.01)) {
        x <- fit$x
        x[j] <- x[j] * factor
        d <- .sc_inverse(z$cat, z$e, 6, x, fit$d[2])$d
        price <- (d[i] - z$e$duty[i]) * (1 - z$e$tariff[i])
        expect_lt((price - cost) * x[j], (fit$price[i] - cost) * fit$x[j])
      }
    }
  }
})

test_that("conditional Cournot requires one active anchor and independent sources", {
  z <- source_case("ces")
  e <- z$e
  e$active <- c(TRUE, FALSE, TRUE)
  expect_error(sc_cournot(z$cat, e, 6, c(1, 1)), "active")
  e$active <- TRUE
  expect_equal(sc_cournot(z$cat, e, 6, c(1, 1)), sc_cournot(z$cat, z$e, 6, c(1, 1)))
  e$meanval <- 0
  expect_error(sc_cournot(z$cat, e, 6, c(1, 1)), "primitive")
  e$meanval <- NULL
  e$control <- "same"
  expect_error(sc_cournot(z$cat, e, 6, c(1, 1)), "independent")
})

test_that("homogeneous Cournot clears a positive, responsive outside segment", {
  cost <- c(A = 2, B = 3)
  fit <- sc_cournot_homogeneous(16, cost, 2, .5)
  expect_equal(fit$d, 5)
  expect_equal(fit$x, c(A = 6, B = 4))
  expect_equal(fit$outside, 6)
  expect_equal(fit$profits, c(A = 18, B = 8))
  for (i in names(cost)) {
    # Direct outside schedule S(d) = 2 * (d - 2).
    price <- function(q) 2 + (16 - sum(fit$x) + fit$x[i] - q) / 2
    trial <- seq(0, fit$x[i] + fit$outside - .01, by = .01)
    expect_equal(max((price(trial) - cost[i]) * trial), unname(fit$profits[i]))
    fd <- (price(fit$x[i] + 1e-5) - price(fit$x[i] - 1e-5)) / 2e-5
    expect_equal(unname(fd), fit$derivative)
  }
  expect_error(sc_cournot_homogeneous(16, cost, 2, 0), "positive inverse")
  expect_error(sc_cournot_homogeneous(16, cost, 2, -1), "positive inverse")
  expect_error(sc_cournot_homogeneous(1, 1, 2, 1), "boundary")
  expect_error(sc_cournot_homogeneous(1, 1, 3, 1), "boundary")
  expect_error(sc_cournot_homogeneous(1, c(1, 20), 1, 1), "boundary")
})

test_that("shared price gradients survive Logit sourcing edits and gross duties", {
  m <- data.frame(id = c("retail", "supply"), size = c(20, NA), alpha = c(1, NA))
  p <- data.frame(id = c("X", "Y", "A", "B", "C"),
                  market = c("retail", "retail", rep("supply", 3)),
                  owner = c("X", "Y", "A", "B", "Y"), cost = c(1, 1, 2, 2, 1),
                  price = c(5, 4, NA, NA, NA), delta = c(4, 5, NA, NA, NA))
  g <- data.frame(product = c("X", "Y"), category = "can", model = "logit",
                  K = 3, elasticity = c(2, 1), requirement = c(1.5, 1))
  e <- data.frame(id = c("ax", "ay", "bx", "by"), input = rep(c("A", "B"), each = 2),
                  output = c("X", "Y"), category = "can", price = c(2, 2, 3, 3),
                  tariff = c(.1, 0, .2, .2), duty = c(0, .1, .2, .2),
                  meanval = c(.5, .1, .7, .9), control = c("A", "A", "B", "B"))
  chain <- supply_chain(m, p, g, e)
  entry <- data.frame(id = "cx", input = "C", output = "X", category = "can",
                      share = .3, price = 2, preserve_cost = TRUE)
  game <- .sc_game(.sc_edit(chain, connect = entry, disconnect = "bx"))
  fit <- game$evaluate()
  expect_equal(fit$flows[["cx"]] / (1.5 * fit$final[["X"]]), .3)
  expect_equal(fit$profits[["X"]], .sc_evaluate(chain)$profits[["X"]])
  for (i in seq_along(game$start)) {
    step <- diag(length(game$start))[, i] * 1e-5
    high <- game$evaluate(game$start + step)
    low <- game$evaluate(game$start - step)
    firm <- game$owner[i]
    fd <- (high$profits[[firm]] - low$profits[[firm]]) / 2e-5
    expect_equal(fd, unname(fit$gradient[i]), tolerance = 1e-6)
    expect_equal((high$flows - low$flows) / 2e-5, fit$dx[, i], tolerance = 1e-6)
  }
})
