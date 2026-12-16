# Run from the package root in separate R sessions for each installed version.
# R_LIBS=/path/to/library Rscript --vanilla ci/benchmark.R results.rds
# Set VERTICAL_SIZES and VERTICAL_REPS to adjust the default workload.
library(vertical)
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L)
sizes <- as.integer(strsplit(Sys.getenv("VERTICAL_SIZES", "10,25,50,100"), ",")[[1]])
reps <- as.integer(Sys.getenv("VERTICAL_REPS", "3"))
stopifnot(all(sizes >= 4L), reps > 0)
set.seed(42)
x <- readRDS("tests/testthat/fixtures/pre-extraction-vertical.rds")$metadata$input

market <- function(n, nested) {
  if (n == 4L) return(list(demand = "logit", prices = x$prices_down,
    shares = x$shares_down, margins = x$margins_down, ownerPre = x$owner_pre_down,
    pricesUp = x$prices_up, marginsUp = x$margins_up, ownerPreUp = x$owner_pre_up,
    insideSize = x$inside_size, priceOutside = x$price_outside))
  i <- seq_len(n)
  s <- .65 * (n + i) / sum(n + i)
  nests <- if (nested) ceiling(i / 3)
  markup <- if (nested) .1 / (1 - .9 * s / ave(s, nests, FUN = sum) - .1 * s) else
    1 / (1 - s)
  w <- 2 + i / n + markup
  p <- w + .5 + markup
  list(demand = if (nested) "logit_nests" else "logit", prices = p, shares = s,
    margins = markup / p, pricesUp = w, marginsUp = markup / w,
    ownerPre = paste0("D", i), ownerPreUp = paste0("U", i), nests = nests, sigma = if (nested) .1,
    insideSize = 650)
}

# Instrument only the profiling run. Capture the actual closure supplied to
# nleqslv so both versions time their own ordinary price objective.
profile_call <- function(f) {
  counts <- new.env(parent = emptyenv())
  counts$solves <- counts$evaluations <- 0L
  options(vertical.profile = counts)
  file <- tempfile()
  on.exit({
    Rprofmem(NULL)
    unlink(file)
    untrace("solve.default", where = baseenv())
    untrace("nleqslv", where = asNamespace("nleqslv"))
    untrace("BBoptim", where = asNamespace("BB"))
    untrace("BBsolve", where = asNamespace("BB"))
    options(vertical.profile = NULL)
  })
  trace("solve.default", where = baseenv(), print = FALSE, tracer = quote({
    z <- getOption("vertical.profile")
    z$solves <- z$solves + 1L
  }))
  counter <- quote({
    z <- getOption("vertical.profile")
    original <- fn
    fn <- function(...) {
      z$evaluations <- z$evaluations + 1L
      original(...)
    }
  })
  trace("nleqslv", where = asNamespace("nleqslv"), print = FALSE,
    tracer = substitute({ COUNT
      z$fn <- original
      z$x <- x
    }, list(COUNT = counter)))
  for (name in c("BBoptim", "BBsolve"))
    trace(name, where = asNamespace("BB"), print = FALSE, tracer = counter)
  Rprofmem(file)
  f()
  Rprofmem(NULL)
  bytes <- suppressWarnings(as.numeric(sub(" .*", "", readLines(file))))
  list(solves = counts$solves, evaluations = counts$evaluations,
    bytes = sum(bytes, na.rm = TRUE), fn = counts$fn, x = counts$x)
}

run <- function(n, nested) {
  inputs <- market(n, nested)
  if (nzchar(Sys.getenv("VERTICAL_TOL"))) {
    control <- methods::getClass("Logit")@prototype@control.equ
    control$tol <- as.numeric(Sys.getenv("VERTICAL_TOL"))
    inputs$control.equ <- control
  }
  fit_model <- function() do.call(calibrate, inputs)
  fit <- fit_model()
  policy <- as_vertical_trade_fit(fit)
  up <- inputs$ownerPreUp
  up[2] <- up[1]
  down <- inputs$ownerPre
  down[1:2] <- up[1]
  merger <- counterfactual(ownership = list(up = up))
  hybrid <- counterfactual(ownership = list(up = up, down = down))
  tariff <- counterfactual(tariff = list(up = .02))
  solved <- simulate(fit, merger)
  tasks <- list(calibration = fit_model, equilibrium = function() calcPrices(solved, FALSE),
    horizontal = function() simulate(fit, merger), hybrid = function() simulate(fit, hybrid),
    tariff = function() simulate(policy, tariff))
  result <- list()
  for (name in c(names(tasks), "objective")) {
    f <- tasks[[name]]
    if (name == "objective") f <- function() objective(point)
    result[[name]] <- tryCatch({
      value <- f()
      k <- if (name == "objective") 50L else 1L
      elapsed <- replicate(reps, {
        gc()
        system.time(for (j in seq_len(k)) f(), gcFirst = FALSE)[["elapsed"]] / k
      })
      profile <- suppressMessages(profile_call(f))
      if (name == "equilibrium") {
        objective <- profile$fn
        point <- profile$x
      }
      model <- switch(name, calibration = value@model, equilibrium = {
        retained <- solved
        retained@up@pricePost <- value$up
        retained@down@pricePost <- value$down
        retained
      },
        objective = NULL, value)
      if (!is.null(model)) {
        pre <- name == "calibration"
        checks <- checkEquilibrium(model)
        state <- list(slopes = model@down@slopes, bargaining = model@up@bargpowerPre,
          costs = calcMC(model, pre), margins = calcMargins(model, pre, TRUE),
          prices = if (pre) list(model@up@pricePre, model@down@pricePre) else
            list(model@up@pricePost, model@down@pricePost),
          shares = calcShares(model, pre), profit = calcProducerSurplus(model, pre),
          cv = if (!pre) CV(model), checks = checks)
      } else state <- NULL
      list(seconds = median(elapsed), profile = profile[c("solves", "evaluations", "bytes")],
        state = state)
    }, error = function(e) list(error = conditionMessage(e)))
    message(n, " ", nested, " ", name, " ", result[[name]]$seconds, result[[name]]$error)
  }
  result
}
out <- list(session = sessionInfo(), cases = list())
for (n in c(4L, sizes)) for (nested in if (n == 4L) FALSE else c(FALSE, TRUE)) {
  out$cases[[paste(if (nested) "nested" else "flat", n)]] <-
    tryCatch(run(n, nested), error = function(e) list(error = conditionMessage(e)))
  saveRDS(out, args[1])
}
