# Work in units of a typical observed retail markup. The free coordinates
# are log inverse sensitivity, log nest scales, missing unit markups and
# log bargaining odds. Internal-only groups have no bargaining equation.
.vertical_sparse <- function(spec, nests, s, md_obs, mu_obs, od, ou, buyer,
                             seller, internal, id, labels, control) {
  retail <- is.finite(md_obs)
  external <- !internal
  unknown <- external & is.na(mu_obs)
  groups <- sort(unique(id[external]))
  nscale <- if (is.null(spec) || spec$mode == "supplied") 0L else
    if (spec$mode == "common") 1L else sum(spec$multiple)
  demand <- seq_len(1L + nscale)
  missing_mu <- length(demand) + seq_len(sum(unknown))
  odds <- max(missing_mu) + seq_along(groups)
  unidentified <- function() stop("Observed margins do not identify the sparse ",
    "calibration. Supply supplier margins or pool bargaining weights.", call. = FALSE)
  if (sum(retail) < length(demand) || sum(retail) + sum(external) < max(odds))
    unidentified()
  unit <- stats::median(abs(md_obs[retail]))
  if (!is.finite(unit) || unit <= 0) stop("Sparse calibration needs nonzero retail margins.")
  md_obs_scaled <- md_obs / unit
  lower <- c(-30, rep(log(1e-6), nscale), rep(-Inf, sum(unknown)), rep(-log(99), length(groups)))
  upper <- c(30, rep(0, nscale), rep(Inf, sum(unknown)), rep(log(99), length(groups)))
  evaluate <- function(x) {
    sigma <- spec$scales
    if (nscale) sigma[spec$multiple] <- exp(x[demand[-1L]])
    terms <- .vertical_demand_terms(s, 1, .vertical_nests(nests, sigma))
    j <- terms$jacobian
    mu <- mu_obs / unit
    mu[unknown] <- x[missing_mu]
    md <- drop(solve(od * j, exp(x[1L]) * s - drop((t(seller) * j) %*% mu)))
    div <- terms$diversion
    weight <- numeric(max(id))
    weight[groups] <- exp(x[odds])
    y <- drop((ou * div) %*% mu + (seller * div) %*% md)
    z <- drop((buyer * div) %*% mu + (od * div) %*% md)
    # Divide by link share so tiny links cannot disappear from the objective.
    errors <- c((md - md_obs_scaled)[retail], ((y - weight[id] * z) / s)[external])
    if (any(!is.finite(c(errors, md)))) stop("Nonfinite sparse calibration residual.")
    list(errors = errors, sigma = sigma, alpha = -exp(-x[1L]) / unit,
         b = 1 / (1 + weight), up = mu * unit, down = md * unit)
  }
  jacobian <- function(x) {
    h <- 1e-5
    vapply(seq_along(x), function(i) {
      delta <- numeric(length(x))
      delta[i] <- h
      (evaluate(x + delta)$errors - evaluate(x - delta)$errors) / (2 * h)
    }, numeric(sum(retail) + sum(external)))
  }
  objective <- function(x) sum(evaluate(x)$errors^2)
  gradient <- function(x) 2 * drop(crossprod(jacobian(x), evaluate(x)$errors))
  start_mu <- stats::median(mu_obs[external], na.rm = TRUE) / unit
  if (!is.finite(start_mu)) start_mu <- 1
  starts <- if (!nscale) list(numeric()) else
    list(rep(.5, nscale), seq(.25, .85, length.out = nscale), rep(.85, nscale))
  best <- NULL
  for (scales in starts) {
    start <- c(0, log(scales), rep(start_mu, sum(unknown)), rep(0, length(groups)))
    opt <- stats::nlminb(start, objective, gradient, lower = lower, upper = upper,
      control = list(rel.tol = 1e-12, abs.tol = 1e-20, eval.max = 2000L,
                     iter.max = if (is.null(control$maxit)) 500L else control$maxit))
    if (!opt$convergence && (is.null(best) || opt$objective < best$objective)) {
      best <- opt
      initial_scales <- scales
    }
  }
  if (is.null(best)) stop("Sparse calibration failed to converge.")
  x <- best$par
  fit <- evaluate(x)
  jac <- jacobian(x)
  d <- svd(jac, nu = 0, nv = 0)$d
  rank <- sum(d > max(d) * 1e-7)
  if (rank != length(x)) unidentified()

  # Free supplier markups can mimic demand shifts in the retail equations.
  # Project their span out before checking retail-only identification.
  r <- jac[seq_len(sum(retail)), , drop = FALSE]
  # An arbitrarily small link can span an entire observed retail moment.
  # Use exact markup derivatives and scale each nonzero nuisance column
  # independently so its share does not determine its numerical rank.
  j <- .vertical_demand_terms(s, 1, .vertical_nests(nests, fit$sigma))$jacobian
  nuisance <- -solve(od * j, (t(seller) * j)[, unknown, drop = FALSE])
  nuisance <- nuisance[retail, , drop = FALSE]
  norms <- sqrt(colSums(nuisance^2))
  projected <- r[, demand, drop = FALSE]
  if (any(norms > 0)) {
    normalized <- sweep(nuisance[, norms > 0, drop = FALSE], 2L, norms[norms > 0], "/")
    span <- svd(normalized, nv = 0)
    basis <- span$u[, span$d > max(span$d) * 1e-7, drop = FALSE]
    projected <- projected - basis %*% crossprod(basis, projected)
  }
  rd <- svd(projected, nu = 0, nv = 0)$d
  if (min(rd) <= max(d) * 1e-7) unidentified()
  if (max(abs(fit$errors)) > 1e-6)
    stop("Sparse calibration does not reproduce observed margins and bargaining equations.")
  coordinates <- c("inverse sensitivity", if (nscale) paste("scale", seq_len(nscale)),
                   paste("markup", labels[unknown]), paste("odds", groups))
  binding <- coordinates[x <= lower + 1e-7 | x >= upper - 1e-7]
  if (x[1] <= lower[1] + 1e-7 || x[1] >= upper[1] - 1e-7 ||
      any(x[demand[-1]] <= lower[demand[-1]] + 1e-7))
    stop("Sparse demand calibration reached a numerical bound.")
  fit$identification <- list(initial_scales = initial_scales,
    singular_values = rd, condition_number = max(rd) / min(rd))
  names(fit$errors) <- c(paste("retail", labels[retail]), paste("bargaining", labels[external]))
  fit$diagnostics <- list(rank = rank, parameters = length(x), singular_values = d,
    condition_number = max(d) / min(d), binding_bounds = binding, unit = unit,
    scaled_residuals = fit$errors, moments = data.frame(product = labels,
      observed_up = mu_obs, fitted_up = fit$up, observed_down = md_obs,
      fitted_down = fit$down, row.names = NULL))
  fit
}

# Re-inversion uses the model's own equilibrium and physical cost machinery.
.vertical_verify_sparse <- function(model, pre, costs) {
  info <- attr(model, "vertical_sparse", exact = TRUE)
  if (is.null(info)) return(invisible(NULL))
  gap <- c(pre$up - model@up@prices, pre$down - model@down@prices,
    pre$up - costs$up - info$moments$fitted_up,
    pre$down - pre$up - costs$down - info$moments$fitted_down)
  if (any(!is.finite(gap)) || max(abs(gap)) > 1e-6 * info$unit)
    stop("Sparse calibration failed the physical cost and price recovery check.")
}
