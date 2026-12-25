# All methods solve the same normalized first-order conditions in log prices.
# No market's controls see a newer iterate than another market's controls.
.sc_root <- function(x, residual, solver, tol, maxit) {
  if (solver %in% c("newton", "broyden")) {
    method <- if (solver == "newton") "Newton" else "Broyden"
    return(nleqslv::nleqslv(x, residual, method = method,
      control = list(ftol = tol / 10, maxit = maxit, stepmax = 2)))
  }
  if (solver == "BB") {
    # BBsolve stops on the RMS norm. Bound the maximum component too.
    # Use one spectral method per start and skip the simplex initializer.
    ans <- BB::BBsolve(x, residual, method = 2, quiet = TRUE,
      control = list(M = 50, NM = FALSE, tol = tol / max(10, sqrt(length(x))),
                     maxit = maxit))
    return(list(x = ans$par, fvec = residual(ans$par), message = ans$message))
  }

  # Bounded simultaneous update. Its only fixed points are roots of F.
  f <- residual(x)
  for (iteration in seq_len(maxit)) {
    if (any(!is.finite(f)) || max(abs(f)) <= tol / 10) break
    x <- x + 0.25 * tanh(f)
    f <- residual(x)
  }
  list(x = x, fvec = f, message = "Fixed-point residual exceeded tolerance")
}
