# Run against an installed vertical. See docs/circular-performance.md.
# All markets sell to consumers and to the next market in one directed ring.
flow_only <- identical(Sys.getenv("VERTICAL_FLOWS_ONLY"), "true")
suppressPackageStartupMessages(library(vertical))
args <- commandArgs(TRUE)
out <- if (length(args)) args[1] else tempfile(fileext = ".csv")
sizes <- if (length(args) > 1L) as.integer(args[-1L]) else c(4L, 15L, 71L, 402L)
stopifnot(!file.exists(out), all(is.finite(sizes) & sizes >= 2L & sizes <= 402L))
ring <- function(n) {
  markets <- data.frame(id = paste0("m", seq_len(n)), size = 3, alpha = 1)
  p <- paste0("p", seq_len(2*n))
  products <- data.frame(id = p, market = rep(markets$id, each = 2), owner = p,
                         price = 2.5, delta = 2.5, cost = .7)
  cats <- data.frame(product = p, category = "input", model = "ces",
                     requirement = .15, elasticity = 4)
  next_pair <- c(p[-(1:2)], p[1:2])
  buyers <- rep(seq(0, 2*n - 2, 2), each = 4) + c(1, 2, 1, 2)
  edges <- data.frame(id = paste0("e", seq_len(4*n)), input = rep(p, each = 2),
                      output = next_pair[buyers], category = "input", price = 2, weight = .5)
  edges$control <- edges$input
  supply_chain(markets, products, cats, edges, circular = TRUE)
}

# Avoid charging one-off Matrix loading to the first timing.
invisible(chain_flows(ring(3)))
version <- as.character(packageVersion("vertical"))
elapsed <- function() proc.time()[["elapsed"]]
measure <- function(n) {
  record <- function(phase, start, reps = 1L, calls = NA_integer_, residual = NA_real_) {
    sec <- (elapsed() - start) / reps
    peak <- gc()["Vcells", 6]
    d <- data.frame(version, markets = n, products = 2*n, edges = 4*n, controls = 4*n,
                    phase, elapsed_s = round(sec, 6), peak_vector_mb = peak, reps,
                    solver_calls = calls, max_residual = residual)
    write.table(d, out, sep = ",", row.names = FALSE, append = file.exists(out),
                col.names = !file.exists(out))
  }
  start <- function() {
    gc(reset = TRUE)
    elapsed()
  }
  t <- start()
  x <- ring(n)
  if (!flow_only) record("build", t)
  t <- start()
  state <- chain_flows(x)
  record("conditional", t)
  stopifnot(nrow(state$productivity) == 1L, state$productivity$certificate == "uniform",
            max(abs(state$quantities - 1/.85)) < 1e-10,
            max(abs(state$flows - .075/.85)) < 1e-10)
  if (flow_only) return(invisible(NULL))
  t <- start()
  game <- vertical:::.sc_game(x, screen = TRUE)
  record("prepare", t)
  stopifnot(length(game$start) == 4*n)
  reps <- if (n < 100L) 5L else 2L
  t <- start()
  for (i in seq_len(reps)) trial <- game$evaluate(full = FALSE)
  record("residual", t, reps, residual = max(abs(trial$residual)))
  stopifnot(all(is.finite(trial$residual)))
  rm(trial, game, state)
  if (n > 15L && !identical(Sys.getenv("VERTICAL_LARGE_SOLVE"), "true"))
    return(invisible(NULL))
  shock <- counterfactual(costs = c(p1 = .05))
  t <- start()
  fit <- specify_model(x, solver = "BB")
  d <- fit@diagnostics
  record("baseline_BB", t, calls = d$evaluations, residual = d$max_residual)
  stopifnot(d$max_residual <= 1e-7)
  t <- start()
  post <- chain_state(simulate(fit, shock))
  d <- post$diagnostics
  record("shock_BB", t, calls = d$evaluations, residual = d$max_residual)
  stopifnot(d$max_residual <= 1e-7, abs(post$chain$products$cost[1] - .735) < 1e-12)
}
for (n in sizes) measure(n)
message(out)
