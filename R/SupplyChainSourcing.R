# One buyer-category. All vectors follow edge order. Prices are delivered
# prices, so the caller applies the tax wedge when differentiating net quotes.
.sc_logsum <- function(z) {
  m <- max(z)
  m + log(sum(exp(z - m)))
}

.sc_terms <- function(cat, edges, d, check_K = TRUE) {
  if (!nrow(edges) || !is.numeric(d) || length(d) != nrow(edges) ||
      any(!is.finite(d) | d <= 0))
    stop("Supply a positive finite delivered price for each eligible source.")
  if (!is.numeric(cat$requirement) || length(cat$requirement) != 1L ||
      !is.finite(cat$requirement) || cat$requirement <= 0)
    stop("Expected one positive category requirement.")
  ces <- identical(cat$model, "ces")
  if (!ces && !identical(cat$model, "logit"))
    stop("Expected a single ces or logit category.")
  k <- cat$elasticity
  if (!is.numeric(k) || length(k) != 1L || !is.finite(k) || k <= as.integer(ces))
    stop("CES elasticity must exceed one and Logit slope must be positive.")
  if (ces) {
    if (!is.numeric(edges$weight) || any(!is.finite(edges$weight) | edges$weight <= 0))
      stop("CES requires positive finite weights.")
    z <- log(edges$weight) + (1 - k) * log(d)
  } else {
    if (!is.numeric(edges$meanval) || any(!is.finite(edges$meanval)))
      stop("Logit requires finite meanval.")
    if (!is.numeric(cat$K) || length(cat$K) != 1L || !is.finite(cat$K))
      stop("Logit requires a finite normalization K.")
    if (check_K && !isTRUE(cat$signed)) {
      bound <- .sc_logsum(edges$meanval) / k
      if (cat$K < bound - 1e-12 * max(1, abs(bound)))
        stop("Logit K permits negative resource costs. Increase K or specify signed = TRUE.")
    }
    z <- edges$meanval - k * d
  }
  if (any(!is.finite(z))) stop("Non-finite sourcing log weights.")
  unname(z)
}

.sc_source <- function(cat, edges, d) {
  z <- .sc_terms(cat, edges, d)
  d <- unname(d)
  k <- cat$elasticity
  a <- cat$requirement
  w <- exp(z - max(z))
  share <- w / sum(w)
  total <- max(z) + log(sum(w))
  if (cat$model == "ces") {
    P <- exp(total / (1 - k))
    h <- a * share * P / d
    B <- 0
    scale <- d
  } else {
    P <- cat$K - total / k
    h <- a * share
    B <- a * (P - sum(share * d))
    scale <- rep(1, length(d))
  }
  J <- k * (outer(h, share) - diag(h, nrow = length(h)))
  if (!is.finite(P) || !is.finite(B) || any(!is.finite(h)))
    stop("Non-finite sourcing cost or quantity.")
  list(P = P, h = h, share = share, B = B, jacobian = sweep(J, 2, scale, "/"))
}

# Infer all requested shares against the same known alternatives, then
# optionally change the common cost scale. Validate K on the final set.
.sc_enter <- function(cat, edges, d, target, original_cost = NULL) {
  if (length(target) != nrow(edges) || any(is.nan(target)) ||
      (!is.numeric(target) && !all(is.na(target))))
    stop("Expected a numeric share or NA for every edge.")
  new <- !is.na(target)
  if (all(new)) stop("Reference shares need at least one known primitive.")
  if (any(target[new] <= 0) || sum(target[new]) >= 1)
    stop("Reference shares must be positive and sum to less than one.")
  ces <- identical(cat$model, "ces")
  field <- if (ces) "weight" else "meanval"
  if (any(new != is.na(edges[[field]])))
    stop("Specify exactly one of share and the applicable sourcing primitive.")
  if (!is.numeric(d) || length(d) != nrow(edges) || any(!is.finite(d) | d <= 0))
    stop("Expected positive finite delivered reference prices.")
  k <- cat$elasticity
  if (any(new)) {
    known <- .sc_terms(cat, edges[!new, , drop = FALSE], d[!new], FALSE)
    mass <- .sc_logsum(known) + log(target[new]) - log1p(-sum(target[new]))
    edges[[field]][new] <- if (ces) exp(mass + (k - 1) * log(d[new])) else mass + k * d[new]
  }
  if (!is.null(original_cost)) {
    if (!is.numeric(original_cost) || length(original_cost) != 1L ||
        !is.finite(original_cost) || (ces && original_cost <= 0))
      stop("Invalid original reference cost.")
    total <- .sc_logsum(.sc_terms(cat, edges, d, FALSE))
    if (ces) {
      edges$weight <- exp(log(edges$weight) + (1 - k) * log(original_cost) - total)
    } else {
      cat$K <- original_cost + total / k
    }
  }
  .sc_terms(cat, edges, d)
  list(cat = cat, edges = edges)
}

.sc_outside <- function(edges, Y) {
  if (!is.numeric(Y) || length(Y) != 1L || !is.finite(Y) || Y <= 0)
    stop("Cournot requires positive finite total category demand Y.")
  if (!is.null(edges$active) && !isTRUE(all(edges$active)))
    stop("Supply only active edges to conditional Cournot.")
  out <- which(edges$conduct == "outside")
  if (length(out) != 1L || nrow(edges) < 2L ||
      !isTRUE(all(edges$conduct[-out] == "cournot")))
    stop("Cournot requires one explicit outside source and strategic quantities.")
  out
}

.sc_inverse <- function(cat, edges, Y, x, d0) {
  out <- .sc_outside(edges, Y)
  if (!is.numeric(x) || length(x) != nrow(edges) - 1L || any(!is.finite(x) | x <= 0))
    stop("Expected a positive finite quantity for every strategic supplier.")
  if (length(d0) != 1L) stop("Supply one outside price.")
  d <- rep(d0, nrow(edges))
  .sc_terms(cat, edges, d)
  k <- cat$elasticity
  x <- unname(x)
  if (cat$model == "ces") {
    b <- edges$weight
    s <- exp(log(b[-out]) / k + (1 - 1 / k) * (log(x) - log(Y)))
    residual <- 1 - sum(s)
    if (residual <= 0) stop("CES requires a positive outside expenditure share.")
    logP <- log(d0) + (log(residual) - log(b[out])) / (k - 1)
    d[-out] <- exp(logP + (log(Y) + log(b[-out]) - log(x)) / k)
    outside <- exp(log(Y) + log(b[out]) + k * (logP - log(d0)))
    J <- -d[-out] / k * (diag(1 / x, nrow = length(x)) +
      outer(rep(1, length(x)), s / (residual * x)))
  } else {
    outside <- Y - sum(x)
    if (outside <= 0) stop("Logit requires a positive outside quantity.")
    v <- edges$meanval
    d[-out] <- d0 + (v[-out] - v[out] - log(x) + log(outside)) / k
    J <- -(diag(1 / x, nrow = length(x)) + 1 / outside) / k
  }
  if (any(!is.finite(d) | d <= 0) || !is.finite(outside) || outside <= 0 ||
      any(!is.finite(J)))
    stop("Infeasible clearing prices or numerically singular Cournot inversion.")
  list(d = d, jacobian = J, outside = outside)
}

# Conditional quantity game, independent single-product sellers. Let t be
# the supplier's share divided by the outside share. At fixed rivals' x,
# t increases with own x while d decreases. Marginal revenue in delivered
# units is d*(k-1-t)/k for CES and d-(1+t)/k for Logit. It crosses positive
# effective cost once and stays below it, so this is a global best response.
# Expressing d in terms of log(t) and d0 separates the simultaneous FOCs.
sc_cournot <- function(cat, edges, Y, cost) {
  cat <- .sc_graph_table(cat, list(product = "", category = "", model = "",
                                   requirement = 1, elasticity = NA_real_,
                                   K = 0, signed = FALSE), "category")
  if (nrow(cat) != 1L) stop("Supply one category.")
  edges <- .sc_graph_edges(edges)
  out <- .sc_outside(edges, Y)
  if (!all(.sc_graph_group(cat, edges, 1L)) || anyDuplicated(edges$input) ||
      anyDuplicated(edges$control))
    stop("Supply distinct independent sources for the same buyer and category.")
  if (anyNA(edges[c("tariff", "duty")]) || any(edges$tariff < 0 |
      edges$tariff >= 1 | edges$duty < 0) || is.na(edges$price[out]) ||
      edges$price[out] <= 0)
    stop("Invalid outside net price, tariff or duty.")
  strategic <- which(edges$conduct == "cournot")
  ids <- edges$id[strategic]
  if (!is.numeric(cost) || length(cost) != length(ids) ||
      any(!is.finite(cost) | cost <= 0))
    stop("Supply positive finite costs for each strategic supplier.")
  if (!is.null(names(cost))) {
    if (!setequal(names(cost), ids)) stop("Cost names must match strategic edge IDs.")
    cost <- unname(cost[ids])
  }
  if ((cat$model == "ces" && any(!is.na(edges$meanval))) ||
      (cat$model == "logit" && any(!is.na(edges$weight))))
    stop("Use only the sourcing primitive for the selected model.")
  d0 <- .sc_graph_price(edges)[out]
  d <- rep(d0, nrow(edges))
  .sc_terms(cat, edges, d)
  k <- cat$elasticity
  keep <- 1 - edges$tariff
  effective <- cost / keep[strategic] + edges$duty[strategic]
  for (j in seq_along(strategic)) {
    i <- strategic[j]
    cstar <- effective[j]
    if (cat$model == "ces") {
      relative <- log(edges$weight[i]) - log(edges$weight[out])
      log_price <- function(u) log(d0) + (relative - u) / (k - 1)
      # Divide the FOC by d. Cap cstar/d above one only to keep the
      # bracket finite, where marginal revenue is already below cost.
      f <- function(u) (k - 1 - exp(u)) / k - exp(min(0, log(cstar) - log_price(u)))
      u <- stats::uniroot(f, c(-740, log(k - 1)), tol = 1e-13)$root
      d[i] <- exp(log_price(u))
    } else {
      relative <- edges$meanval[i] - edges$meanval[out]
      f <- function(u) k * (d0 - cstar) + relative - u - 1 - exp(u)
      u <- stats::uniroot(f, c(-740, 709), tol = 1e-13)$root
      d[i] <- cstar + (1 + exp(u)) / k
    }
  }
  src <- .sc_source(cat, edges, d)
  x <- src$h[strategic] * Y / cat$requirement
  inv <- .sc_inverse(cat, edges, Y, x, d0)
  price <- (d - edges$duty) * keep
  foc <- price[strategic] - cost + x * keep[strategic] * diag(inv$jacobian)
  err <- max(abs(inv$d / d - 1), abs(foc / price[strategic]))
  rc <- rcond(inv$jacobian)
  if (!is.finite(err) || err > 1e-7 || !is.finite(rc) || rc <= .Machine$double.eps)
    stop("Conditional Cournot inversion failed numerical checks.")
  list(d = stats::setNames(d, edges$id), price = stats::setNames(price, edges$id),
       x = stats::setNames(x, ids), outside = inv$outside,
       diagnostics = list(foc = stats::setNames(foc, ids), rcond = rc,
                          max_relative_error = err))
}

# Fixed one-for-one requirement, inverse outside supply d = a + b*x0.
# Holding rivals' quantities fixed gives marginal profit d - c_i - b*x_i.
# Add the interior conditions and use x0 = Y - sum(x) to clear the market.
sc_cournot_homogeneous <- function(Y, cost, intercept, slope) {
  scalar <- function(z) is.numeric(z) && length(z) == 1L && is.finite(z)
  if (!scalar(Y) || Y <= 0 || !scalar(intercept) || intercept < 0 ||
      !scalar(slope) || slope <= 0)
    stop("Supply positive Y, nonnegative intercept and positive inverse supply slope.")
  if (!is.numeric(cost) || !is.null(dim(cost)) || !length(cost) ||
      any(!is.finite(cost) | cost < 0))
    stop("Supply a vector of finite nonnegative strategic costs.")
  if (!is.null(names(cost)) && (anyNA(names(cost)) ||
      any(trimws(names(cost)) == "") || anyDuplicated(names(cost))))
    stop("Supply distinct nonempty supplier names.")
  d <- unname((intercept + slope * Y + sum(cost)) / (length(cost) + 1))
  x <- (d - cost) / slope
  outside <- unname(Y - sum(x))
  if (!is.finite(d) || any(!is.finite(x)) || !is.finite(outside))
    stop("Non-finite conditional Cournot result.")
  if (outside <= 0 || d <= intercept || any(x <= 0))
    stop("Unsupported boundary: require positive outside supply and strategic quantities.")
  list(d = d, x = x, outside = outside, derivative = -unname(slope),
       profits = (d - cost) * x)
}
