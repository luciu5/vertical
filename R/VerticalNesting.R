# Only non-singleton nests have a within-nest substitution parameter.
.vertical_nesting <- function(nests, sigma, nest_constraint) {
  if (!is.logical(nest_constraint) || length(nest_constraint) != 1L || is.na(nest_constraint))
    stop("'nest_constraint' must be TRUE or FALSE.")
  groups <- levels(nests)
  multiple <- tabulate(nests, nbins = length(groups)) > 1L
  if (!any(multiple)) stop("All nests are singletons. Use flat Logit.")
  scales <- stats::setNames(rep(1, length(groups)), groups)
  if (is.null(sigma)) {
    mode <- if (nest_constraint) "common" else "nest-specific"
  } else {
    if (!is.numeric(sigma) || !is.null(dim(sigma)) || !length(sigma) ||
        any(!is.finite(sigma)) || any(sigma <= 0 | sigma > 1))
      stop("'sigma' must contain finite scales in (0, 1].")
    if (length(sigma) == 1L && is.null(names(sigma))) {
      scales[multiple] <- sigma
    } else {
      keys <- names(sigma)
      if (is.null(keys) || anyDuplicated(keys) ||
          !(setequal(keys, groups) || setequal(keys, groups[multiple])))
        stop("Name each non-singleton nest exactly once in 'sigma', with no unknown nests.")
      scales[multiple] <- sigma[groups[multiple]]
    }
    mode <- "supplied"
  }
  list(mode = mode, scales = scales, multiple = multiple)
}

# At each candidate recompute the portfolio Jacobian and exact removal gains.
# Profile the constrained least-squares coefficient (1-b)/b by contract group.
.vertical_fit_nesting <- function(spec, nests, shares, md_obs, mu, od, ou,
                                  buyer, seller, integrated, id, control) {
  observed <- is.finite(md_obs)
  nscale <- if (spec$mode == "common") 1L else sum(spec$multiple)
  unidentified <- function() stop(
    "Downstream margins do not identify alpha and the requested nesting scales. ",
    "Supply 'sigma' or use a simpler demand model.", call. = FALSE)
  if (sum(observed) < nscale + 1L) unidentified()
  if (any(!is.finite(mu))) stop("Calibrating sigma requires observed external supplier margins.")
  evaluate <- function(x) {
    sigma <- spec$scales
    sigma[spec$multiple] <- exp(x[-1L])
    terms <- .vertical_demand_terms(shares, 1, .vertical_nests(nests, sigma))
    j <- terms$jacobian
    rhs <- exp(x[1L]) * shares - drop((t(seller) * j) %*% mu)
    md <- drop(.vertical_solve_linear(od * j, rhs))
    div <- terms$diversion
    y <- drop((ou * div) %*% mu + (seller * div) %*% md)
    z <- drop((buyer * div) %*% mu + (od * div) %*% md)
    z[integrated] <- 0
    cross <- rowsum(cbind(y * z, z * z), id)
    weight <- rep(1, nrow(cross))
    use <- cross[, 2] > 0
    weight[use] <- pmin(99, pmax(1 / 99, cross[use, 1] / cross[use, 2]))
    error <- c((md_obs - md)[observed], y - weight[id] * z)
    list(loss = sum(error^2), md = md[observed], all_md = md, sigma = sigma,
         alpha = -exp(-x[1L]), b = 1 / (1 + weight))
  }

  # Test local identification from retail margins alone. Pooled bargaining
  # restrictions must not be the sole source of information about nesting.
  spectrum <- function(x) {
    h <- 1e-5
    base <- evaluate(x)$md
    jac <- vapply(seq_along(x), function(i) {
      shifted <- x
      shifted[i] <- x[i] - h
      (base - evaluate(shifted)$md) / h
    }, numeric(length(base)))
    svd(jac, nu = 0, nv = 0)$d
  }
  initial <- stats::median(abs(md_obs[observed]))
  if (initial <= 0) stop("Calibrating sigma requires nonzero downstream margins.")
  full_rank <- function(d) min(d) > max(d) * 1e-7
  # Equal scales can conceal variation available at distinct scales.
  start <- .vertical_nesting_start(initial, nscale, function(x) full_rank(spectrum(x)))
  if (is.null(start)) unidentified()
  opt <- stats::nlminb(start, function(x) evaluate(x)$loss / initial^2,
    lower = c(-Inf, rep(log(1e-6), nscale)), upper = c(Inf, rep(0, nscale)),
    control = list(rel.tol = 1e-9, abs.tol = 1e-18,
                   iter.max = if (is.null(control$maxit)) 300L else control$maxit))
  if (opt$convergence != 0L)
    stop("Nested calibration failed: ", opt$message, ". Supply 'sigma' or review margins.")
  if (any(opt$par[-1L] <= log(1e-6) + 1e-7))
    stop("Nesting scale reached the numerical lower bound. Supply 'sigma'.")
  d <- spectrum(opt$par)
  if (!full_rank(d)) unidentified()
  result <- evaluate(opt$par)
  result$identification <- list(initial_scales = exp(start[-1L]),
    singular_values = d, condition_number = max(d) / min(d))
  result
}

.vertical_nesting_start <- function(initial, nscale, acceptable) {
  candidates <- list(rep(.5, nscale), rep(.25, nscale), rep(.8, nscale))
  if (nscale > 1L) {
    distinct <- seq(.2, .9, length.out = nscale)
    candidates <- c(candidates, list(distinct, rev(distinct)))
  }
  for (scales in candidates) {
    x <- log(c(initial, scales))
    if (acceptable(x)) return(x)
  }
  NULL
}
