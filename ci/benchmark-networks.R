# Run with Rscript against an installed vertical. Compare revisions in
# separate R processes using the same dependencies and seed. No CI trigger.
suppressPackageStartupMessages(library(vertical))
args <- commandArgs(TRUE)
out <- if (length(args)) args[1] else tempfile(fileext = ".csv")
sizes <- if (length(args) > 1L) as.integer(args[-1L]) else c(2L, 4L, 15L, 71L)
stopifnot(all(is.finite(sizes) & sizes > 1L))
version <- as.character(packageVersion("vertical"))
modern <- "solver" %in% names(formals(vertical:::.sc_solve))
methods <- if (modern) c("newton", "broyden", "BB", "fixed_point") else "newton"
elapsed <- function() proc.time()[["elapsed"]]
record <- function(...) {
  row <- data.frame(version, markets = n, products = nrow(x$products),
                    edges = nrow(x$edges), controls = length(game$start), ...)
  write.table(row, out, sep = ",", row.names = FALSE, append = file.exists(out),
              col.names = !file.exists(out))
}
stopifnot(!file.exists(out))
for (n in sizes) {
  graph <- igraph::make_tree(n, children = 3, mode = "in")
  graph <- igraph::set_vertex_attr(graph, "name", value = paste0("m", seq_len(n)))
  start <- elapsed()
  x <- fake_network(graph, n_firms = 3L, seed = 201L)
  built <- elapsed()
  game <- vertical:::.sc_game(x, screen = TRUE)
  prepared <- elapsed()
  eval_f <- if (modern) function() game$evaluate(full = FALSE) else game$evaluate
  initial <- eval_f()
  reps <- if (n > 100) 3L else 10L
  heap <- gc(reset = TRUE)
  t <- elapsed()
  for (i in seq_len(reps)) eval_f()
  seconds <- (elapsed() - t) / reps
  # Peak R vector heap including resident data, not process RSS.
  peak <- gc()["Vcells", 6]
  record(build_s = built-start, setup_s = prepared-built, method = "residual",
         seconds, peak_vector_mb = peak, calls = reps,
         residual = max(abs(initial$residual)), gap = NA_real_, status = "ok")
  # Full large-network solves are opt-in. Avoid dense Newton steps.
  large <- identical(Sys.getenv("VERTICAL_LARGE_SOLVE"), "true")
  if (n > 15L && (!large || !modern)) next
  shock <- counterfactual(costs = setNames(.05, x$products$id[nrow(x$products)]))
  reference <- NULL
  for (method in if (n > 15L) c("BB", "fixed_point") else methods) {
    gc(reset = TRUE)
    t <- elapsed()
    answer <- tryCatch({
      fit <- if (modern) specify_model(x, solver = method) else specify_model(x)
      post <- chain_state(simulate(fit, shock))
      list(pre = chain_state(fit), post = post)
    }, error = identity)
    seconds <- elapsed() - t
    peak <- gc()["Vcells", 6]
    calls <- gap <- residual <- NA_real_
    status <- "ok"
    if (inherits(answer, "error")) {
      status <- conditionMessage(answer)
    } else {
      v <- unlist(lapply(answer, function(a) a[c("prices", "flows", "quantities", "profits", "surplus")]))
      if (method == "newton" || (n > 15L && method == "BB")) reference <- v
      if (!is.null(reference)) gap <- max(abs(v - reference))
      residual <- max(vapply(answer, function(a) a$diagnostics$max_residual, numeric(1)))
      if (modern) calls <- sum(vapply(answer, function(a) a$diagnostics$evaluations, numeric(1)))
      if (!is.finite(residual) || residual > 1e-7 || is.null(reference) ||
          !isTRUE(all.equal(v, reference, tolerance = 1e-6))) status <- "check results"
    }
    record(build_s = NA_real_, setup_s = NA_real_, method, seconds,
           peak_vector_mb = peak, calls, residual, gap, status)
  }
}
message(out)
