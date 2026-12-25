# Center separately within nests so even a nest with negligible aggregate
# share has well-defined conditional shares and derivatives.
.market_bertrand <- function(price, delta, alpha, size, outside, nest = NULL, sigma = NULL) {
  u <- delta - alpha * price
  n <- length(u)
  if (is.null(nest)) {
    inclusive <- u
  } else {
    group <- match(nest, unique(nest))
    first <- !duplicated(group)
    peak <- vapply(split(u, group), max, numeric(1), USE.NAMES = FALSE)
    weight <- exp((u - peak[group]) / sigma)
    mass <- rowsum(weight, group, reorder = FALSE)[, 1L]
    within <- weight / mass[group]
    inclusive <- peak + sigma[first] * log(mass)
  }
  if (outside) inclusive <- c(inclusive, 0)
  w <- exp(inclusive - max(inclusive))
  value <- max(inclusive) + log1p(sum(w[-which.max(inclusive)]))
  s <- w / sum(w)
  if (is.null(nest)) {
    s <- s[seq_len(n)]
    dq <- alpha * (size * s) * (matrix(s, n, n, byrow = TRUE) - diag(n))
  } else {
    s <- within * s[group]
    # d log(s_i) / d price_j has a within-nest component and a
    # market-wide component. Singleton nests collapse to flat Logit.
    correction <- outer(group, group, "==") *
      matrix(within * (1 / sigma - 1), n, n, byrow = TRUE)
    dq <- alpha * (size * s) * (matrix(s, n, n, byrow = TRUE) +
      correction - diag(1 / sigma, nrow = n))
  }
  list(q = size * s, dq = dq, surplus = size * value / alpha)
}
