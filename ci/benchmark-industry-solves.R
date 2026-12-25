# Run each case in a fresh R process. See docs/circular-performance.md.
suppressPackageStartupMessages(library(vertical))
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L, args %in% c("summary", "detail"))
firms <- if (args == "summary") 3L else 2L
x <- fake_economy(args, n_firms = firms, max_inputs = 3L, seed = 11)
print(c(markets = nrow(x$markets), products = nrow(x$products), edges = nrow(x$edges)))
report <- function(times, state) {
  d <- state$diagnostics
  stopifnot(d$max_residual <= 1e-7, all(state$productivity$certificate == "uniform"))
  print(c(seconds = times[["elapsed"]], evaluations = d$evaluations,
          residual = d$max_residual, peak_vector_mb = gc()["Vcells", 6L]))
}
invisible(gc(reset = TRUE))
t <- system.time(fit <- specify_model(x, solver = "BB"))
report(t, chain_state(fit))
shock <- counterfactual(costs = setNames(.1, x$products$id[1]))
invisible(gc(reset = TRUE))
t <- system.time(post <- chain_state(simulate(fit, shock)))
stopifnot(isTRUE(all.equal(post$chain$products$cost[1], 1.1 * x$products$cost[1])))
report(t, post)
