# Rscript --vanilla ci/compare-benchmarks.R before.rds after.rds > comparison.csv
# Use identical R libraries (except vertical), VERTICAL_SIZES, VERTICAL_REPS,
# and VERTICAL_TOL for the two benchmark runs.
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
before <- readRDS(args[1])$cases
after <- readRDS(args[2])$cases
stopifnot(identical(names(before), names(after)))

compare <- function(case, task) {
  a <- before[[case]][[task]]
  b <- after[[case]][[task]]
  if (!is.null(a$error) || !is.null(b$error))
    stop(case, " ", task, " solver failure ", a$error, b$error)
  fields <- setdiff(names(a$state), "checks")
  parity <- all.equal(a$state[fields], b$state[fields],
    check.attributes = FALSE, tolerance = 1e-7)
  checks <- b$state$checks
  residual <- if (!is.null(checks)) max(checks$value[checks$check == "stationarity"])
  data.frame(market = case, task, before_ms = a$seconds * 1000,
    after_ms = b$seconds * 1000, speedup = a$seconds / b$seconds,
    before_evals = a$profile$evaluations, after_evals = b$profile$evaluations,
    before_solves = a$profile$solves, after_solves = b$profile$solves,
    before_bytes = a$profile$bytes, after_bytes = b$profile$bytes,
    max_stationarity = if (is.null(residual)) NA_real_ else residual,
    failed_checks = sum(checks$status %in% c("fail", "error")),
    parity = if (!length(fields)) NA_character_ else if (isTRUE(parity)) "pass" else
      paste(parity, collapse = ", "))
}

rows <- lapply(names(before), function(case) {
  if (!is.null(before[[case]]$error) || !is.null(after[[case]]$error))
    stop(case, " initialization failure ", before[[case]]$error, after[[case]]$error)
  stopifnot(identical(names(before[[case]]), names(after[[case]])))
  do.call(rbind, lapply(names(before[[case]]), function(task) compare(case, task)))
})
write.csv(do.call(rbind, rows), row.names = FALSE)
