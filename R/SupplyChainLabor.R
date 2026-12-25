# Partial disagreement terms at supplied trial values. Keep both market
# assignments fixed when changing the establishment ownership map.
sc_labor <- function(jobs, focal, displacement = 0) {
  jobs <- .sc_graph_table(jobs, list(id = "", owner = "", labor_market = "",
                                     product_market = "", labor_share = NA_real_,
                                     product_share = NA_real_, wage = NA_real_,
                                     margin = NA_real_), "establishment")
  if (!is.character(focal) || length(focal) != 1L || !focal %in% jobs$id)
    stop("Supply one known focal establishment ID.")
  if (!is.numeric(displacement) || length(displacement) != 1L ||
      !is.finite(displacement) || displacement < 0 || displacement > 1)
    stop("Displacement must be a probability.")
  if (anyNA(jobs) || any(jobs$wage < 0))
    stop("Supply finite margins, nonnegative wages and complete shares.")
  i <- match(focal, jobs$id)
  diversion <- function(share, market) {
    if (any(share < 0) || share[i] >= 1 ||
        any(vapply(split(share, market), sum, numeric(1)) > 1 + 1e-12))
      stop("Invalid market shares or undefined focal diversion.")
    # Remove only the focal share from the denominator, even when
    # additional jobs are unavailable because of common ownership.
    ifelse(market == market[i] & seq_along(share) != i, share / (1 - share[i]), 0)
  }
  product <- diversion(jobs$product_share, jobs$product_market) * jobs$margin
  worker <- (1 - displacement) * diversion(jobs$labor_share, jobs$labor_market) * jobs$wage
  same <- jobs$owner == jobs$owner[i]
  list(product_recapture = sum(product[same]), worker_loss = sum(worker[same]),
       worker_alternatives = sum(worker[!same]))
}
