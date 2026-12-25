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

.sc_calibrate_bargaining <- function(chain, observations, constrain, ...) {
  m <- chain$markets
  p <- chain$products
  e <- chain$edges
  g <- chain$categories
  n <- nrow(e)
  u <- match(e$input, p$id)
  d <- match(e$output, p$id)
  final <- which(!is.na(m$size))
  if (!n || length(final) != 1L || nrow(m) != 2L ||
      nrow(p) != 2L * n || anyDuplicated(c(u, d)) || length(chain$used) != n ||
      any(!is.na(p$price[u])) || anyNA(p$price[d]) ||
      nrow(g) != n || any(g$model != "ces" | g$requirement != 1) ||
      any(!e$conduct %in% c("bargain", "internal")) ||
      any(e$tariff != 0 | e$duty != 0 | e$weight != 1))
    stop("Bargaining estimation requires two tiers and one untaxed unit CES input per retail product")
  required <- c("edge", "shares", "margins", "marginsUp")
  if (!is.data.frame(observations) || nrow(observations) != n ||
      !identical(sort(names(observations)), sort(required)) ||
      anyDuplicated(observations$edge) || !setequal(observations$edge, e$id))
    stop("Supply edge, shares, margins and marginsUp once per edge ID")
  obs <- observations[match(e$id, observations$edge), ]
  shares <- obs$shares
  margins <- obs$margins
  marginsUp <- obs$marginsUp
  labels <- e$id
  prices <- p$price[d]
  pricesUp <- e$price
  ownerPre <- p$owner[d]
  ownerPreUp <- p$owner[u]
  if (!is.numeric(shares) || any(!is.finite(shares) | shares <= 0 | shares >= 1) ||
      sum(shares) > 1 || (sum(shares) < 1) != m$outside[final])
    stop("Positive shares must agree with the market outside option")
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
  m$alpha[final] <- -est$alpha
  p$cost[c(u, d)] <- pmax(0, costs)
  p$delta[d] <- delta
  e$power <- info$weight
  fit <- specify_model(supply_chain(m, p, g, e), ...)
  solved <- fit@model$chain$products
  if (max(abs(c(fit@model$delivered[e$id] - pricesUp,
                solved$price[match(e$output, solved$id)] - prices))) > 1e-6)
    stop("Solver did not recover observed prices")
  fit@observed <- list(observations = obs, constrain = constrain)
  fit@diagnostics$calibration <- info
  fit
}
