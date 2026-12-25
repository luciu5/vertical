# Rscript ci/benchmark-economy.R results.csv
# Time the complete industry lists at several input densities. The smaller
# example also solves the simultaneous game and a cost shock.
suppressPackageStartupMessages(library(vertical))
out <- commandArgs(TRUE)[1L]
stopifnot(length(out) == 1L, !is.na(out), !file.exists(out))
now <- function() proc.time()[["elapsed"]]
measure <- function(aggregation, industries = NULL, firms = 3L, max_inputs = 3L) {
  gc(reset = TRUE)
  t <- now()
  x <- fake_economy(aggregation, industries, n_firms = firms, max_inputs = max_inputs, seed = 11)
  built <- now()
  s <- chain_flows(x)
  cleared <- now()
  peak <- gc()["Vcells", 6L]
  # At the initial quotes the intermediate purchase of each buyer product
  # must reproduce the retained industry bill per unit of gross output.
  e <- x$edges
  p <- x$products
  m <- x$economy$markets
  paid <- tapply(s$flows * s$delivered[e$id], e$output, sum)
  observed <- numeric(nrow(p))
  observed[match(names(paid), p$id)] <- paid
  gap <- max(abs(observed / s$quantities[p$id] - m$bill[match(p$market, m$id)]))
  stopifnot(all(is.finite(s$quantities)), all(s$quantities > 0), gap < 1e-9)
  solved <- residual <- NA_real_
  if (!is.null(industries)) {
    start <- now()
    fit <- specify_model(x, solver = "BB")
    post <- simulate(fit, counterfactual(costs = c("111CA_P1" = .1)))
    solved <- now() - start
    residual <- max(fit@diagnostics$max_residual, chain_state(post)$diagnostics$max_residual)
    stopifnot(residual <= 1e-7)
  }
  row <- data.frame(version = as.character(packageVersion("vertical")),
    aggregation, max_inputs, median_coverage = median(m$bill[m$full_bill > 0] / m$full_bill[m$full_bill > 0]),
    markets = nrow(m), products = nrow(p), inputs = nrow(x$economy$links),
    edges = nrow(e), cyclic_blocks = nrow(s$productivity), build_s = built-t,
    conditional_s = cleared-built, peak_vector_mb = peak, max_bill_error = gap,
    solve_and_shock_s = solved, max_residual = residual)
  write.table(row, out, sep = ",", row.names = FALSE, append = file.exists(out),
              col.names = !file.exists(out))
}
invisible(chain_flows(fake_economy(industries = "111CA", seed = 11)))
measure("summary", c("111CA","311FT"), 2L)
measure("summary")
measure("detail")
if (identical(Sys.getenv("VERTICAL_WIDE_ECONOMY"), "true")) {
  measure("detail", firms = 10L)
  measure("summary", max_inputs = Inf)
  measure("detail", max_inputs = 10L)
}
