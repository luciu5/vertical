# For identical cross-market input columns within each buying market,
# H = D + B S. D retains *all* within-market sourcing, including captive
# transfers. S sums output by market. Test the actual columns on every
# evaluation, since a duty or a change of source can break the identity.
.sc_market_system <- function(H, market) {
  n <- nrow(H)
  if (!length(market) || !anyDuplicated(market)) return(NULL)
  group <- match(market, unique(market))
  m <- max(group)
  if (m == 1L) return(NULL)
  entries <- Matrix::summary(H)
  local <- group[entries$i] == group[entries$j]
  D <- Matrix::sparseMatrix(i = entries$i[local], j = entries$j[local],
                            x = entries$x[local], dims = c(n, n))
  cross <- H - D
  B <- cross[, !duplicated(group), drop = FALSE]
  if (Matrix::nnzero(cross - B[, group, drop = FALSE]) != 0L) return(NULL)
  S <- Matrix::sparseMatrix(i = group, j = seq_len(n), x = 1, dims = c(m, n))
  W <- if (any(local)) Matrix::Diagonal(n) - D
  U <- if (is.null(W)) B else Matrix::solve(W, B)
  list(W = W, S = S, U = U, market = Matrix::Diagonal(m) - S %*% U)
}

# For any right hand side r (including dy + dH q), recover product
# quantities from u=(I-D)^-1 r and Q=(I-S U)^-1 S u, U=(I-D)^-1 B.
.sc_solve_block <- function(system, rhs) {
  a <- system$aggregate
  if (!is.null(a)) {
    z <- tryCatch({
      u <- if (is.null(a$W)) rhs else Matrix::solve(a$W, rhs)
      as.matrix(u + a$U %*% Matrix::solve(a$market, a$S %*% u))
    }, error = function(e) NULL)
    if (!is.null(z) && all(is.finite(z))) {
      err <- as.matrix(system$M %*% z) - rhs
      if (all(apply(abs(err), 2L, max) <= 1e-11 * pmax(1, apply(abs(rhs), 2L, max))))
        return(z)
    }
  }
  as.matrix(Matrix::solve(system$M, rhs))
}
