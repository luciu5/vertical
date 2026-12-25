# For flat logit, at the observed shares retail markups are affine in
# -1/alpha. The bargaining moments use the *observed* supplier markups.
# Internal transfers have no bargaining moment and no supplier markup.
.sc_flat_estimate <- function(shares, md, mu, od, ou, buyer, seller, internal,
                              id, control = list(trace = FALSE, ftol = 1e-10)) {
  terms <- .vertical_demand_terms(shares, 1)
  div <- terms$diversion
  supplier_up <- drop((ou * div) %*% mu)
  buyer_up <- drop((buyer * div) %*% mu)
  buyer_down <- od * div
  supplier_down <- seller * div
  response <- .vertical_solve_linear(od * terms$jacobian,
    cbind(shares, (t(seller) * terms$jacobian) %*% mu))
  retail <- function(alpha) (-1 / alpha) * response[, 1L] - response[, 2L]
  observed <- !is.na(md)
  objective <- function(theta) {
    b <- theta[-1L][id]
    b[internal] <- 1
    odds <- (1 - b) / b
    down <- retail(theta[1L])
    bargaining <- supplier_up - odds * buyer_up -
      odds * drop(buyer_down %*% down) + drop(supplier_down %*% down)
    residual <- c(bargaining, (md - down)[observed])
    if (any(!is.finite(residual))) stop("Nonfinite calibration residual")
    sum(residual^2)
  }
  first <- which(observed & md > 0)[1L]
  if (is.na(first)) stop("Expected at least one positive retail margin")
  start <- -1 / (md[first] * (1 - shares[first]))
  k <- max(id)
  opt <- BB::BBoptim(c(start, rep(.5, k)), objective,
    lower = c(-1e9, rep(.01, k)), upper = c(-1e-9, rep(.99, k)),
    control = control, quiet = TRUE)
  if (opt$convergence != 0)
    warning("Calibration routine may not have converged. Optimizer Reports:\n\t",
      opt$message)
  alpha <- opt$par[1L]
  b <- opt$par[-1L]
  down <- retail(alpha)

  # Conditional on demand, regress the supplier gain on the buyer gain
  # in each pool. Retain the joint solution within optimizer precision.
  y <- supplier_up + drop(supplier_down %*% down)
  z <- buyer_up + drop(buyer_down %*% down)
  z[internal] <- 0
  cross <- rowsum(cbind(y * z, z * z), id)
  use <- cross[, 2L] > 0
  odds <- pmin(99, pmax(1 / 99, cross[use, 1L] / cross[use, 2L]))
  candidate <- 1 / (1 + odds)
  factr <- if (is.null(control$factr)) 1e7 else control$factr
  refine <- abs(candidate - b[use]) > sqrt(factr * .Machine$double.eps)
  b[which(use)[refine]] <- candidate[refine]
  list(alpha = alpha, b = b, down = down)
}

calibrate_chain <- function(shares, prices, margins, ownerPre, pricesUp,
                            marginsUp, ownerPreUp, constrain = "global",
                            insideSize = NULL, labels = NULL, ...) {
  n <- length(shares)
  keyed <- !is.null(labels)
  if (!keyed) labels <- as.character(seq_len(n))
  if (!n || !is.character(labels) || length(labels) != n || anyNA(labels) ||
      any(!nzchar(trimws(labels))) || anyDuplicated(labels))
    stop("Supply one unique nonempty label per product")
  align <- function(x) {
    if (!is.atomic(x) || !is.null(dim(x)) || length(x) != n)
      stop("Supply one value per product in each input vector")
    if (keyed && !is.null(names(x))) {
      if (!setequal(names(x), labels)) stop("Input names must match labels")
      x <- x[labels]
    }
    unname(x)
  }
  shares <- align(shares)
  prices <- align(prices)
  pricesUp <- align(pricesUp)
  margins <- align(margins)
  marginsUp <- align(marginsUp)
  ownerPre <- as.character(align(ownerPre))
  ownerPreUp <- as.character(align(ownerPreUp))
  if (anyNA(c(ownerPre, ownerPreUp)) || any(!nzchar(trimws(c(ownerPre, ownerPreUp)))))
    stop("Supply nonempty owner IDs")
  positive <- function(x) is.numeric(x) && all(is.finite(x) & x > 0)
  if (!positive(shares) || sum(shares) > 1 || any(shares >= 1))
    stop("Expected positive shares below one with total at most one")
  if (!positive(prices) || !positive(pricesUp)) stop("Expected positive prices")
  if (!is.null(insideSize) && (length(insideSize) != 1L || !positive(insideSize)))
    stop("Expected positive insideSize")
  internal <- ownerPreUp == ownerPre
  if (all(is.na(marginsUp)) && is.logical(marginsUp)) marginsUp <- as.numeric(marginsUp)
  if (!is.numeric(margins) || !any(is.finite(margins)) ||
      !is.numeric(marginsUp) || any(!is.finite(marginsUp[!internal])) ||
      any(is.nan(c(marginsUp, margins)) | is.infinite(c(marginsUp, margins))))
    stop("Supply finite margins for negotiated inputs and at least one retail product")
  if (any(!is.na(marginsUp[internal]) & marginsUp[internal] != 0))
    stop("Internal supplier margins must be zero or missing")
  if (!is.character(constrain) || length(constrain) != 1L ||
      !constrain %in% c("global", "wholesaler", "retailer", "pair"))
    stop("Unknown bargaining constraint")
  pool <- switch(constrain, global = rep(1L, n), wholesaler = ownerPreUp,
    retailer = ownerPre, pair = interaction(as.integer(factor(ownerPreUp)),
      as.integer(factor(ownerPre)), drop = TRUE))
  id <- as.integer(factor(pool))
  od <- outer(ownerPre, ownerPre, "==")
  ou <- outer(ownerPreUp, ownerPreUp, "==")
  ou[internal, ] <- ou[, internal] <- FALSE
  diag(ou)[internal] <- TRUE
  seller <- outer(ownerPreUp, ownerPre, "==") & !internal
  buyer <- t(seller) & !internal
  md <- margins * prices
  mu <- marginsUp * pricesUp
  mu[internal] <- 0
  est <- .sc_flat_estimate(shares, md, mu, od, ou, buyer, seller, internal, id)
  terms <- .vertical_demand_terms(shares, 1)
  div <- terms$diversion
  info <- .vertical_pool_info(labels, id, est$b[id], internal, div, shares,
    od, ou, buyer, seller, mu, est$down, marginsUp * pricesUp, md)
  if (any(!internal & !info$supported))
    stop("Unidentified bargaining power on negotiated links")

  # Recover both markups jointly. A pooled bargaining fit need not
  # reproduce each observed margin, but prices must satisfy every FOC.
  odds <- (1 - info$weight) / info$weight
  odds[internal] <- 0
  j <- terms$jacobian
  system <- rbind(cbind((ou - odds * buyer) * div, (seller - odds * od) * div),
                  cbind(t(seller) * j, od * j))
  implied <- solve(system, c(numeric(n), -shares / est$alpha))
  up <- implied[seq_len(n)]
  down <- implied[n + seq_len(n)]
  costs <- c(pricesUp - up, prices - pricesUp - down)
  if (any(costs < -1e-9)) stop("Negative implied physical cost")
  outside <- sum(shares) < 1
  reference <- if (outside) 1 - sum(shares) else shares[1L]
  delta <- log(shares) - log(reference) - est$alpha * prices
  size <- if (is.null(insideSize)) 1 else insideSize / sum(shares)
  u <- paste0("u", labels)
  d <- paste0("d", labels)
  markets <- data.frame(id = c("u", "d"), size = c(NA, size),
    alpha = c(NA, -est$alpha), outside = c(TRUE, outside))
  products <- data.frame(id = c(u, d), market = rep(c("u", "d"), each = n),
    owner = c(ownerPreUp, ownerPre), cost = pmax(0, costs),
    price = c(rep(NA_real_, n), prices), delta = c(rep(NA_real_, n), delta))
  # With one unit-weight input CES requires exactly one unit for any
  # elasticity. Three is assumed (not estimated) if new sources are added.
  categories <- data.frame(product = d, category = "unit", model = "ces", elasticity = 3)
  edges <- data.frame(id = paste0("e", labels), input = u, output = d,
    category = "unit", weight = 1, price = pricesUp, power = info$weight,
    conduct = ifelse(internal, "internal", "bargain"))
  fit <- specify_model(supply_chain(markets, products, categories, edges), ...)
  solved <- fit@model$chain$products
  if (max(abs(c(fit@model$delivered[edges$id] - pricesUp,
                solved$price[match(d, solved$id)] - prices))) > 1e-6)
    stop("Solver did not recover observed prices")
  fit@observed <- list(shares = shares, prices = prices, margins = margins,
    pricesUp = pricesUp, marginsUp = marginsUp, labels = labels)
  fit@diagnostics$calibration <- info
  fit
}
