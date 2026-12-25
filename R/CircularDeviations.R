# Freeze rival controls, not their output. For a given portfolio only
# some rows R of q = y + Hq can change. Eliminate the other rows E once:
# q_E = (I-H_EE)^-1 (y_E + H_ER q_R). Keep only the rows T needed to
# evaluate q_R and its sales. No inverse is formed.
.sc_reduced_trials <- function(chain, layout, groups, fit) {
  p <- chain$products
  e <- chain$edges
  m <- chain$markets
  input <- layout$input
  output <- layout$output
  used <- layout$used
  live <- which(layout$live)
  retail <- layout$retail
  index <- layout$index
  z <- fit$prices
  prices <- numeric(nrow(p))
  prices[retail] <- z[seq_along(retail)]
  w <- e$price
  w[layout$variable] <- z[index[layout$variable]]
  gross <- 1 / (1 - e$tariff)
  d <- w * gross + e$duty
  h <- numeric(nrow(e))
  unit <- p$cost
  for (group in groups) {
    s <- .sc_source(group$cat, group$edges, d[group$k])
    h[group$k] <- s$h
    j <- group$j
    unit[j] <- unit[j] + group$cat$requirement * s$P
  }
  H <- Matrix::sparseMatrix(i = input[used], j = output[used], x = h[used],
                            dims = rep(nrow(p), 2L))

  function(idx) {
    firm <- layout$owner[idx[1L]]
    owned <- live[p$owner[live] == firm]
    # A posted quote can change every substitute's requirements, not just
    # the seller's. Retail deviations can affect the whole choice set.
    affected <- unique(unlist(layout$affected[as.character(idx)], use.names = FALSE))
    affected <- affected[!is.na(affected)]
    changed <- unlist(lapply(groups[affected], function(g) g$k), use.names = FALSE)
    markets <- unique(p$market[retail[idx[idx <= length(retail)]]])
    final <- unlist(layout$by_market[markets], use.names = FALSE)
    R <- unique(c(owned, final, input[changed]))
    E <- setdiff(live, R)
    sales <- used[input[used] %in% owned]
    # Internal transfers cannot be unilateral controls. Defer to the full
    # game if a future pricing rule permits changes to the owner's costs.
    if (any(output[changed] %in% owned)) return(NULL)
    T <- unique(c(R, output[used[input[used] %in% R]]))
    nr <- length(R)
    nt <- length(T)
    nc <- length(idx)
    F <- matrix(0, nt, nr)
    diag(F) <- 1
    base <- numeric(nt)
    outside <- which(!T %in% R)
    if (length(outside)) {
      M <- Matrix::Diagonal(length(E)) - H[E, E, drop = FALSE]
      rhs <- cbind(fit$final[E], as.matrix(H[E, R, drop = FALSE]))
      sol <- tryCatch(as.matrix(Matrix::solve(M, rhs)), error = function(err) NULL)
      if (is.null(sol) || any(!is.finite(sol)) || any(sol < 0)) return(NULL)
      at <- match(T[outside], E)
      base[outside] <- sol[at, 1L]
      F[outside, ] <- sol[at, -1L, drop = FALSE]
    }

    # Materialize only the small part of H used by the retained equations.
    # Sum parallel inputs instead of overwriting one category with another.
    fixed <- used[input[used] %in% R & !used %in% changed]
    H0 <- matrix(0, nr, nt)
    for (k in fixed) {
      i <- match(input[k], R)
      j <- match(output[k], T)
      H0[i, j] <- H0[i, j] + h[k]
    }
    choices <- lapply(markets, function(market) {
      i <- layout$by_market[[market]]
      b <- match(market, m$id)
      nested <- m$demand[b] == "logit_nests"
      col <- match(match(i, retail), idx)
      list(row = match(i, R), moving = which(!is.na(col)), col = col[!is.na(col)],
           price = prices[i], delta = p$delta[i], alpha = m$alpha[b], size = m$size[b],
           outside = m$outside[b], nest = if (nested) p$nest[i], sigma = if (nested) p$sigma[i])
    })
    sources <- lapply(groups[affected], function(group) {
      k <- group$k
      col <- match(index[k], idx)
      moving <- which(!is.na(col))
      sold <- which(input[k] %in% owned)
      list(row = match(input[k], R), buyer = match(group$j, T),
           moving = moving, col = col[moving], gross = gross[k[moving]],
           duty = e$duty[k[moving]], price = d[k], edges = group$edges, cat = group$cat,
           sold = sold, sale = match(k[sold], sales))
    })
    buyers <- match(output[sales], T)
    sale_col <- match(index[sales], idx)
    move <- which(!is.na(sale_col))
    retail_col <- match(match(owned, retail), idx)
    own <- seq_along(owned)
    y0 <- fit$final[R]
    p0 <- prices[owned]
    cost <- unit[owned]
    w0 <- w[sales]
    h0 <- h[sales]
    I <- diag(nr)

    function(values) {
      y <- y0
      dy <- matrix(0, nr, nc)
      for (a in choices) {
        price <- a$price
        price[a$moving] <- values[a$col]
        result <- .market_bertrand(price, a$delta, a$alpha, a$size, a$outside, a$nest, a$sigma)
        y[a$row] <- result$q
        dy[a$row, a$col] <- result$dq[, a$moving, drop = FALSE]
      }
      B <- H0
      terms <- vector("list", length(sources))
      requirements <- h0
      for (g in seq_along(sources)) {
        a <- sources[[g]]
        price <- a$price
        price[a$moving] <- values[a$col] * a$gross + a$duty
        s <- .sc_source(a$cat, a$edges, price)
        B[a$row, a$buyer] <- B[a$row, a$buyer] + s$h
        terms[[g]] <- s$jacobian[, a$moving, drop = FALSE] * rep(a$gross, each = length(a$row))
        requirements[a$sale] <- s$h[a$sold]
      }
      # Fall back to full block clearing for ill-conditioned reductions.
      A <- I - B %*% F
      if (!isTRUE(rcond(A) > 1e-9)) return(NULL)
      qr <- solve(A, y + B %*% base)
      q <- as.vector(base + F %*% qr)
      if (any(!is.finite(q) | q < 0)) return(NULL)
      rhs <- dy
      dh <- matrix(0, length(sales), nc)
      for (g in seq_along(sources)) {
        a <- sources[[g]]
        rhs[a$row, a$col] <- rhs[a$row, a$col, drop = FALSE] + terms[[g]] * q[a$buyer]
        dh[a$sale, a$col] <- terms[[g]][a$sold, , drop = FALSE]
      }
      dq <- F %*% solve(A, rhs)
      x <- requirements * q[buyers]
      dx <- requirements * dq[buyers, , drop = FALSE] + dh * q[buyers]
      price <- p0
      price[!is.na(retail_col)] <- values[retail_col[!is.na(retail_col)]]
      quote <- w0
      quote[move] <- values[sale_col[move]]
      profit <- sum(price * y[own] - cost * q[own]) + sum(quote * x)
      gradient <- colSums(price * dy[own, , drop = FALSE] - cost * dq[own, , drop = FALSE]) +
        colSums(quote * dx)
      for (k in move) gradient[sale_col[k]] <- gradient[sale_col[k]] + x[k]
      for (i in which(!is.na(retail_col))) gradient[retail_col[i]] <- gradient[retail_col[i]] + y[i]
      list(profit, gradient)
    }
  }
}
