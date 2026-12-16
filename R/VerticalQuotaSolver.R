.vertical_policy_solve <- function(object, preMerger = TRUE,
                                   policy_control = list(), priceStart, ...) {
  if (length(list(...))) stop("unsupported vertical policy solver argument")
  controls <- utils::modifyList(list(tol = 1e-8, maxit = 500L,
    max_active_sets = 100L), policy_control)
  if (!is.numeric(controls$tol) || length(controls$tol) != 1L ||
      !is.finite(controls$tol) || controls$tol <= 0 ||
      !is.numeric(controls$maxit) || length(controls$maxit) != 1L ||
      !is.finite(controls$maxit) || controls$maxit < 1 ||
      !is.numeric(controls$max_active_sets) ||
      length(controls$max_active_sets) != 1L ||
      !is.finite(controls$max_active_sets) || controls$max_active_sets < 1) {
    stop("invalid policy_control: tol, maxit and max_active_sets must be positive finite scalars")
  }
  market <- .vertical_market(object, preMerger)
  active <- market$active
  n <- sum(active)
  values <- market$policy
  size <- object@down@mktSize
  if (is.na(size)) size <- 1
  pu <- object@up@pricePre
  pd <- object@down@pricePre
  start <- c(pu[active], pd[active])
  fixed <- start
  solve_indices <- switch(object@chain_level, full = seq_len(2L * n),
    retailer = n + seq_len(n), wholesaler = seq_len(n))
  if (!missing(priceStart)) {
    supplied <- .vertical_price_start(object, priceStart)
    trial <- c(supplied$up[active], supplied$down[active])
    start[solve_indices] <- trial[solve_indices]
  }
  capacity <- pmin(values$capacity$up[active], values$capacity$down[active])
  finite <- is.finite(capacity)
  binding <- rep(FALSE, n)
  seen <- character()
  attempts <- list()
  shadow <- list(up = rep(0, length(active)), down = rep(0, length(active)))
  for (iteration in seq_len(as.integer(controls$max_active_sets))) {
    key <- paste(as.integer(binding), collapse = "")
    if (key %in% seen) stop("vertical quota active-set solver cycled; no verified constrained equilibrium")
    seen <- c(seen, key)
    binding_indices <- which(binding)
    equation <- function(x) {
      prices <- fixed
      prices[solve_indices] <- x[seq_along(solve_indices)]
      shadows <- shadow
      if (length(binding_indices)) {
        full_indices <- which(active)[binding_indices]
        lambda <- x[length(solve_indices) + seq_along(binding_indices)]
        upstream_cap <- is.finite(values$capacity$up[full_indices])
        shadows$up[full_indices[upstream_cap]] <- lambda[upstream_cap]
        shadows$down[full_indices[!upstream_cap]] <- lambda[!upstream_cap]
      }
      foc <- .vertical_foc(market, prices, shadows)
      quantity <- foc$shares * size
      c(c(foc$up, foc$down)[solve_indices],
        (quantity[binding] - capacity[binding]) /
          pmax(size, abs(capacity[binding]), 1))
    }
    solver_start <- c(start[solve_indices], rep(0, sum(binding)))
    solved <- NULL
    for (method in c("Broyden", "Newton")) {
      candidate <- .vertical_solver_attempt(solver_start, equation, method,
        list(ftol = min(controls$tol * .01, 1e-10), xtol = 1e-13,
          maxit = as.integer(controls$maxit), allowSingular = TRUE))
      attempts[[length(attempts) + 1L]] <- list(method = method,
        active_set = binding_indices, status = candidate$status,
        error = candidate$error, residual = candidate$residual)
      if (candidate$residual <= controls$tol) {
        solved <- candidate
        break
      }
    }
    if (is.null(solved)) {
      stop("vertical policy solver failed: no finite candidate with FOC residual <= ",
        controls$tol, "; best residual = ",
        min(vapply(attempts, function(x) x$residual, numeric(1))))
    }
    start[solve_indices] <- solved$x[seq_along(solve_indices)]
    lambda <- solved$x[length(solve_indices) + seq_along(binding_indices)]
    foc <- .vertical_foc(market, start)
    quantity <- foc$shares * size
    violating <- finite & !binding & quantity > capacity +
      controls$tol * pmax(size, capacity, 1)
    negative <- binding_indices[lambda < -controls$tol]
    if (any(violating) || length(negative)) {
      binding[violating] <- TRUE
      binding[negative] <- FALSE
      next
    }
    if (length(binding_indices)) {
      full_indices <- which(active)[binding_indices]
      upstream_cap <- is.finite(values$capacity$up[full_indices])
      lambda <- pmax(lambda, 0)
      shadow$up[full_indices[upstream_cap]] <- lambda[upstream_cap]
      shadow$down[full_indices[!upstream_cap]] <- lambda[!upstream_cap]
    }
    verified <- .vertical_foc(market, start, shadow)
    residual <- max(abs(c(verified$up, verified$down)[solve_indices]))
    slack <- capacity[finite] - verified$shares[finite] * size
    lambda_full <- (shadow$up + shadow$down)[active][finite]
    complementarity <- abs(lambda_full * slack) / pmax(size, 1)
    if (residual > controls$tol || any(slack < -controls$tol * pmax(size, 1)) ||
        any(complementarity > controls$tol * pmax(abs(lambda_full), 1))) {
      stop("vertical policy candidate failed FOC or quota complementarity verification")
    }
    result_up <- result_down <- rep(NA_real_, length(active))
    result_up[active] <- start[seq_len(n)]
    result_down[active] <- start[n + seq_len(n)]
    return(list(up = result_up, down = result_down, shadow = shadow,
      solver = list(status = "converged", strategy = "primal-dual active set",
        iterations = iteration, active_set = which(active)[binding],
        max_foc_residual = residual, max_complementarity_residual =
          if (length(complementarity)) max(complementarity) else 0,
        attempts = attempts, tolerance = controls$tol)))
  }
  stop("vertical quota active-set iteration limit exceeded")
}
