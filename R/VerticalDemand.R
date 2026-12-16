# Index nests in order of first appearance so rowsum needs no sorting.
.vertical_nests <- function(nests, scales) {
  if (is.null(nests)) return(NULL)
  labels <- as.character(nests)
  groups <- unique(labels)
  id <- match(labels, groups)
  list(id = id, same = outer(id, id, "=="), indices = split(seq_along(id), id),
    sigma = unname(scales[labels]), scale = unname(scales[groups]))
}

# Use the antitrust normalization, dropping the outside term when a product
# is the numeraire. Center utilities to avoid overflow at trial prices.
.vertical_shares <- function(market, price) {
  u <- market$meanval + market$alpha * (price - market$outside_price)
  nest <- market$nest
  if (is.null(nest)) {
    offset <- max(u, if (market$outside) 0 else -Inf)
    weight <- exp(u - offset)
    return(weight / (sum(weight) + if (market$outside) exp(-offset) else 0))
  }
  # Center separately within nests before evaluating inclusive values.
  peak <- vapply(nest$indices, function(i) max(u[i]), numeric(1), USE.NAMES = FALSE)
  weight <- exp((u - peak[nest$id]) / nest$sigma)
  mass <- rowsum(weight, nest$id, reorder = FALSE)[, 1L]
  inclusive <- peak + nest$scale * log(mass)
  offset <- max(inclusive, if (market$outside) 0 else -Inf)
  between <- exp(inclusive - offset)
  between <- between / (sum(between) + if (market$outside) exp(-offset) else 0)
  unname(weight / mass[nest$id] * between[nest$id])
}

# Use the same share derivatives and lost-link diversion in calibration
# and policy simulations. Each row corresponds to the removed product.
.vertical_demand_terms <- function(s, alpha, nest = NULL) {
  if (is.null(nest)) {
    jacobian <- -alpha * tcrossprod(s)
    diag(jacobian) <- alpha * s + diag(jacobian)
    diversion <- tcrossprod(1 / (1 - s), s) * s
    diag(diversion) <- -s
  } else {
    sigma <- nest$sigma
    between <- rowsum(s, nest$id, reorder = FALSE)[nest$id, 1L]
    within <- s / between
    same <- nest$same
    jacobian <- (-alpha * tcrossprod(s *
      (1 + (1 - sigma) / sigma / between), s)) * same +
      (-alpha * tcrossprod(s)) * (1 - same)
    diag(jacobian) <- alpha / sigma * s *
      (1 - (1 - sigma) * within - sigma * s)
    # Exact product-removal shares: sigma is the inclusive-value scale,
    # so removing within share z multiplies the nest mass by (1-z)^sigma.
    log_left <- log1p(-pmin(within, 1))
    lost <- -between * expm1(sigma * log_left)
    same_gain <- expm1(-(1 - sigma) * log_left - log1p(-lost))
    # A singleton nest has no same-nest destination after removal.
    same_gain[within >= 1] <- 0
    diversion <- tcrossprod(same_gain, s) * same +
      tcrossprod(lost / (1 - lost), s) * (1 - same)
    diag(diversion) <- -s
    diversion[is.na(diversion)] <- 0
  }
  list(shares = s, jacobian = jacobian, diversion = diversion)
}
