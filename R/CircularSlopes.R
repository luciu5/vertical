# Every edge e=(i,j) has d x_e = q_j d h_e + h_e d q_j. Accumulate
# the first term directly into product rows. For the second term only
# d q needs all controls. Neither step requires dense edge derivatives.
.sc_circular_slopes <- function(blocks, cleared, layout, h, dh, dy, dp,
                                price, unit, w, gross, y, full) {
  used <- layout$used
  input <- layout$input
  output <- layout$output
  index <- layout$index
  variable <- layout$variable
  q <- cleared$q
  x <- cleared$x
  n <- nrow(dy)
  nc <- ncol(dy)
  volume <- numeric(nc)
  volume[seq_along(layout$retail)] <- y[layout$retail]
  edge <- rep.int(seq_along(h), lengths(layout$hcols))
  col <- as.integer(unlist(layout$hcols, use.names = FALSE))
  direct <- as.numeric(unlist(dh, use.names = FALSE)) * q[output[edge]]
  dq <- dy
  if (length(edge)) {
    # Sparse construction sums duplicates (e.g. a posted quote shared by
    # several customers or by several categories of the same customer).
    dq <- dq + as.matrix(Matrix::sparseMatrix(i = input[edge], j = col,
      x = direct, dims = dim(dy)))
  }
  if (nc) {
    # External contracts already contributed q_j d h_e above. Only
    # propagate their h_e d q_j to blocks earlier in production order.
    position <- 0L
    for (b in blocks$parts) {
      if (length(b$inside)) {
        position <- position + 1L
        id <- b$products
        dq[id, ] <- .sc_solve_block(cleared$systems[[position]], dq[id, , drop = FALSE])
      }
      k <- b$outside
      if (length(k)) {
        i <- unique(input[k])
        j <- unique(output[k])
        A <- Matrix::sparseMatrix(i = match(input[k], i), j = match(output[k], j),
                                  x = h[k], dims = c(length(i), length(j)))
        dq[i, ] <- dq[i, , drop = FALSE] + as.matrix(A %*% dq[j, , drop = FALSE])
      }
    }
  }
  derivative <- price * dy + y * dp - unit * dq
  if (nc && length(used)) {
    # Value every shipment at its own invoice price before combining
    # parallel edges. The buyer pays the gross price on marginal units.
    W <- Matrix::sparseMatrix(i = input[used], j = output[used], x = w[used] * h[used],
                              dims = c(n, n))
    derivative <- derivative + as.matrix(W %*% dq)
    if (length(variable)) {
      receipts <- rowsum(x[variable], index[variable])
      volume[as.integer(rownames(receipts))] <- receipts[, 1L]
      derivative <- derivative + as.matrix(Matrix::sparseMatrix(
        i = c(input[edge], output[variable]), j = c(col, index[variable]),
        x = c(w[edge] * direct, -gross[variable] * x[variable]), dims = dim(dy)))
    }
  }
  seller <- buyer <- numeric(nc)
  for (i in which(layout$live)) {
    map <- layout$product_map[[i]]
    s <- map$seller
    seller[s] <- seller[s] + derivative[i, s]
    b <- map$buyer
    buyer[b] <- buyer[b] + derivative[i, b]
  }
  dx <- if (full) .sc_flow_slopes(h, output, dq, edge, col, direct)
  list(dq = dq, dx = dx, seller = seller, buyer = buyer, volume = volume)
}

# Keep small results as ordinary matrices. For large results, represent
# the first term sparsely and defer expanding d q over contract rows.
.sc_flow_slopes <- function(h, output, dq, edge, col, direct, limit = 1e6) {
  dims <- c(length(h), ncol(dq))
  dn <- list(names(h), colnames(dq))
  if (prod(dims) <= limit) {
    out <- h * dq[output, , drop = FALSE]
    dimnames(out) <- dn
    if (length(edge)) {
      k <- cbind(edge, col)
      out[k] <- out[k] + direct
    }
    return(out)
  }
  local <- Matrix::sparseMatrix(i = edge, j = col, x = direct, dims = dims, dimnames = dn)
  structure(list(h = h, output = output, dq = dq, local = local), class = "FlowSlopes")
}

dim.FlowSlopes <- function(x) dim(x$local)
dimnames.FlowSlopes <- function(x) dimnames(x$local)
as.matrix.FlowSlopes <- function(x, ...) x[, , drop = FALSE]

`[.FlowSlopes` <- function(x, i, j, ..., drop = TRUE) {
  if (nargs() - (!missing(drop)) == 2L) return(as.matrix(x)[i])
  if (missing(i)) i <- seq_len(nrow(x$local))
  if (missing(j)) j <- seq_len(ncol(x$local))
  local <- as.matrix(x$local[i, j, drop = FALSE])
  if (is.character(i)) i <- match(i, rownames(x$local))
  ans <- local + x$h[i] * x$dq[x$output[i], j, drop = FALSE]
  dimnames(ans) <- dimnames(local)
  if (drop) drop(ans) else ans
}
