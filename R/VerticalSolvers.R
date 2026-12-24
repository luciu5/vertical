# Solver return codes describe termination. Acceptance depends on evaluating
# the equations again at the returned prices.
.vertical_solver_controls <- function(control) {
  maxit <- suppressWarnings(as.integer(control$maxit)[1L])
  tol <- suppressWarnings(as.numeric(control$tol)[1L])
  if (is.na(maxit) || maxit < 1L) maxit <- 150L
  if (!is.finite(tol) || tol <= 0) tol <- 1e-10
  list(tolerance = min(1e-7, max(tol, sqrt(.Machine$double.eps))),
       nleq = list(ftol = min(tol, 1e-10), maxit = maxit))
}

.vertical_candidate_residual <- function(fn, x, n) {
  valid <- function(z) is.numeric(z) && length(z) == n && all(is.finite(z))
  if (!valid(x)) return(Inf)
  gap <- tryCatch(fn(x), error = function(e) NULL)
  if (valid(gap)) max(abs(gap)) else Inf
}

.vertical_solver_attempt <- function(start, fn, method, control, global = "dbldog", ...) {
  bb <- method == "BBsolve"
  result <- tryCatch(
    if (bb) BB::BBsolve(start, fn, quiet = TRUE, control = control, ...) else
      nleqslv::nleqslv(start, fn, method = method, global = global, control = control),
    error = function(e) list(error = conditionMessage(e)))
  x <- if (bb) result$par else result$x
  list(method = method, x = x, status = if (bb) result$convergence else result$termcd,
    error = result$error, message = result$message,
    residual = .vertical_candidate_residual(fn, x, length(start)))
}

.vertical_solver_failure <- function(game, attempts, tolerance) {
  descriptions <- vapply(attempts, function(a) {
    status <- if (is.null(a$error)) a$status else paste("error", a$error)
    paste0(a$method, " status=", status, ", max |FOC|=",
      format(a$residual, digits = 6, scientific = TRUE))
  }, character(1))
  stop("'calcPrices' ", game, " nonlinear solver failed: ",
    paste(descriptions, collapse = "; "), "; accepted max |FOC| threshold=",
    format(tolerance, digits = 6, scientific = TRUE))
}

.vertical_verified_prices <- function(attempt) {
  if (attempt$method == "BBsolve" && isTRUE(attempt$status != 0)) {
    warning("'calcPrices' nonlinear solver may not have successfully converged. ",
      "'BBsolve' reports: '", attempt$message, "'")
  } else if (isTRUE(attempt$status > 1)) {
    warning("'calcPrices' may not have fully converged. 'nleqslv' termcd: ",
      attempt$status)
  }
  attempt$x
}

.vertical_bertrand_solve <- function(start, direct, implied, nested, control, ...) {
  settings <- .vertical_solver_controls(control)
  method <- if (nested) "Newton" else "Broyden"
  options <- c(settings$nleq, list(xtol = 1e-13,
    stepmax = if (nested) max(1, max(abs(start))) else -1))
  attempts <- list()
  if (!is.null(direct)) {
    a <- .vertical_solver_attempt(start, direct, method, options)
    # Independent implied markups guard against spurious low-share roots
    # and underidentified transfers in singular systems.
    if (a$residual <= settings$tolerance) {
      a$residual <- max(a$residual, .vertical_candidate_residual(implied, a$x, length(start)))
      if (a$residual <= settings$tolerance) return(.vertical_verified_prices(a))
    }
    a$method <- paste(method, "direct")
    attempts <- list(a)
  }
  # Partial chains and singular systems use the historical generalized-
  # inverse margin convention as their defining equilibrium equations.
  a <- .vertical_solver_attempt(start, implied, method, options)
  if (a$residual <= settings$tolerance) return(.vertical_verified_prices(a))
  b <- .vertical_solver_attempt(start, implied, "BBsolve", control, ...)
  if (b$residual <= settings$tolerance) return(.vertical_verified_prices(b))
  .vertical_solver_failure("Bertrand", c(attempts, list(a, b)), settings$tolerance)
}

.vertical_auction_solve <- function(start, fn, hybrid, control, ..., verify = NULL) {
  settings <- .vertical_solver_controls(control)
  attempt <- function(...) {
    trial <- .vertical_solver_attempt(...)
    if (!is.null(verify) && trial$residual <= settings$tolerance)
      trial$residual <- .vertical_candidate_residual(verify, trial$x, length(start))
    trial
  }
  a <- attempt(start, fn, "Broyden", settings$nleq)
  if (a$residual <= settings$tolerance) return(.vertical_verified_prices(a))
  b <- attempt(start, fn, "BBsolve", control, ...)
  if (b$residual <= settings$tolerance) return(.vertical_verified_prices(b))
  fallback <- list(attempt(start, fn, "Newton", settings$nleq, "gline"))
  if (hybrid) {
    for (scale in c(.75, .5, .33)) {
      trial <- attempt(start * scale, fn, "Broyden",
        c(settings$nleq, list(allowSingular = TRUE)))
      trial$method <- paste0("Broyden(scale=", scale, ")")
      fallback <- c(fallback, list(trial))
    }
  }
  # Among verified fallback roots choose the closest to the original
  # (unscaled) starting prices in relative distance.
  distances <- vapply(fallback, function(trial) {
    if (trial$residual > settings$tolerance) return(Inf)
    sum(((trial$x - start) / pmax(abs(start), 1))^2)
  }, numeric(1))
  if (!any(is.finite(distances)))
    .vertical_solver_failure("second-score", c(list(a, b), fallback), settings$tolerance)
  fallback[[which.min(distances)]]$x
}
