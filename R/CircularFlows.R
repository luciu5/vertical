# For each buyer and category, bound its weighted input bill by the
# largest weighted requirement among substitutes. This uses s^k <= s
# for CES k > 1 and sum(s) = 1 for both CES and Logit. Seek positive
# product weights l with max_H H' l < l. Updating the maximizing choice
# is just a search for weights; only a verified strict inequality passes.
.sc_uniform_margin <- function(n, i, j, group, bound) {
  if (any(!is.finite(bound))) return(NA_real_)
  alternatives <- split(seq_along(i), group)
  l <- rep(1, n)
  for (iteration in seq_len(100L)) {
    score <- bound * l[i]
    if (any(!is.finite(score))) break
    k <- vapply(alternatives, function(rows) rows[which.max(score[rows])], integer(1))
    A <- Matrix::sparseMatrix(i = j[k], j = i[k], x = bound[k], dims = c(n, n))
    margin <- 1 - max(as.numeric(A %*% l) / l)
    if (margin > 64 * .Machine$double.eps) return(margin)
    # Solve the current maximizing policy, then check every alternative.
    l <- tryCatch(as.numeric(Matrix::solve(Matrix::Diagonal(n) - A, rep(1, n))),
                  error = function(e) NA_real_)
    if (any(!is.finite(l) | l <= 0)) break
  }
  NA_real_
}

# The inverse of a productive block is nonnegative. Solve for its row
# sums alongside the physical quantities to certify the realized state
# and measure amplification, even for perfectly conditioned scalars.
.sc_block_system <- function(b, h, rhs) {
  n <- length(b$products)
  H <- Matrix::sparseMatrix(i = b$i, j = b$j, x = h[b$inside], dims = c(n, n))
  M <- Matrix::Diagonal(n) - H
  aggregate <- tryCatch(.sc_market_system(H, b$market), error = function(e) NULL)
  system <- list(M = M, aggregate = aggregate)
  sol <- tryCatch(.sc_solve_block(system, cbind(rhs, rep(1, n))),
                  error = function(e) NULL)
  if (is.null(sol) || any(!is.finite(sol)) || any(sol[, 2] <= 0))
    stop("Nonproductive or singular production block [", b$label, "] at current prices")
  r <- sol[, 2]
  margin <- 1 - max(as.numeric(H %*% r) / r)
  if (margin <= 64 * .Machine$double.eps)
    stop("Cannot verify productivity near the boundary of block [", b$label, "]")
  q <- sol[, 1]
  err <- max(abs(as.numeric(M %*% q) - rhs)) / max(1, abs(q), abs(rhs))
  if (any(q < 0) || err > 1e-9)
    stop("Unreliable production clearing for block [", b$label, "]")
  amplification <- max(r)
  diagnosis <- data.frame(products = b$label,
    certificate = if (is.na(b$uniform)) "pointwise" else "uniform",
    margin = if (is.na(b$uniform)) margin else b$uniform,
    amplification = amplification,
    rcond = 1 / (Matrix::norm(M, "I") * amplification), clearing_error = err)
  list(M = M, aggregate = aggregate, q = q, diagnostics = diagnosis)
}

# Contract only for ordering. Retain separate edge identities for flows,
# categories and derivatives even when several links have the same ends.
.sc_blocks <- function(chain, certify = TRUE) {
  p <- chain$products$id
  e <- chain$edges
  g <- chain$categories
  active <- which(p %in% chain$live)
  used <- which(e$id %in% chain$used)
  input <- match(e$input, p)
  output <- match(e$output, p)
  graph <- igraph::make_empty_graph(length(active), directed = TRUE)
  if (length(used)) {
    ends <- rbind(match(input[used], active), match(output[used], active))
    graph <- igraph::add_edges(graph, as.vector(ends))
  }
  cc <- igraph::components(graph, mode = "strong")$membership
  order <- if (length(cc)) {
    dag <- igraph::simplify(igraph::contract(graph, cc))
    as.integer(igraph::topo_sort(dag, mode = "in"))
  } else integer()
  block <- rep(NA_integer_, length(p))
  block[active] <- cc
  members <- split(active, cc)
  purchases <- split(used, block[output[used]])
  group <- .sc_group_index(g, e, p)
  parts <- lapply(order, function(id) {
    ids <- members[[as.character(id)]]
    k <- purchases[[as.character(id)]]
    internal <- block[input[k]] == id
    b <- list(products = ids, outside = k[!internal], inside = k[internal])
    if (!length(b$inside)) return(b)
    k <- b$inside
    b$market <- chain$products$market[ids]
    b$label <- paste(p[ids], collapse = ", ")
    b$i <- match(input[k], ids)
    b$j <- match(output[k], ids)
    a <- g[group[k], , drop = FALSE]
    bound <- a$requirement
    ces <- which(a$model == "ces")
    bound[ces] <- bound[ces] * e$weight[k[ces]]^(-1 / (a$elasticity[ces] - 1))
    b$uniform <- .sc_uniform_margin(length(ids), b$i, b$j, group[k], bound)
    if (certify && is.na(b$uniform)) {
      # Distinguish an infeasible starting allocation from an inconclusive
      # global bound. Choices outside the block still affect actual shares.
      h <- numeric(nrow(e))
      for (r in unique(group[k])) {
        rows <- used[group[used] == r]
        choices <- e[rows, , drop = FALSE]
        h[rows] <- .sc_source(g[r, ], choices, .sc_graph_price(choices))$h
      }
      .sc_block_system(b, h, rep(0, length(ids)))
      stop("Uniform productivity certificate inconclusive for block [", b$label,
           "], productivity verified only at current prices")
    }
    b
  })
  list(parts = parts, input = input, output = output, products = p, edges = e$id,
       cyclic = any(vapply(parts, function(b) length(b$inside) > 0L, logical(1))))
}

.sc_clear <- function(blocks, h, y, dh = NULL, dy = NULL, keep_systems = FALSE) {
  systems <- list()
  q <- stats::setNames(as.numeric(y), blocks$products)
  x <- stats::setNames(numeric(length(h)), blocks$edges)
  dq <- dx <- NULL
  derivatives <- !is.null(dy) && ncol(dy) > 0L
  if (!is.null(dy)) {
    dq <- dy
    rownames(dq) <- blocks$products
    dx <- matrix(0, length(x), ncol(dy), dimnames = list(blocks$edges, colnames(dy)))
  }
  input <- blocks$input
  output <- blocks$output
  diagnostics <- list()
  for (b in blocks$parts) {
    ids <- b$products
    if (length(b$inside)) {
      system <- .sc_block_system(b, h, q[ids])
      if (keep_systems) systems[[length(systems) + 1L]] <- system
      q[ids] <- system$q
      diagnostics[[length(diagnostics) + 1L]] <- system$diagnostics
      if (derivatives) {
        # (I-H) dq = dy + dH q, with external orders already included.
        for (k in b$inside)
          dq[input[k], ] <- dq[input[k], ] + dh[k, ] * q[output[k]]
        dq[ids, ] <- .sc_solve_block(system, dq[ids, , drop = FALSE])
      }
    }
    k <- c(b$inside, b$outside)
    if (!length(k)) next
    x[k] <- h[k] * q[output[k]]
    if (derivatives)
      dx[k, ] <- dh[k, , drop = FALSE] * q[output[k]] +
        h[k] * dq[output[k], , drop = FALSE]
    # Only external orders pass to earlier supplier blocks.
    for (r in b$outside) {
      j <- input[r]
      q[j] <- q[j] + x[r]
      if (derivatives) dq[j, ] <- dq[j, ] + dx[r, ]
    }
  }
  result <- list(q = q, x = x, dq = dq, dx = dx,
       diagnostics = if (length(diagnostics)) do.call(rbind, diagnostics) else data.frame())
  if (keep_systems) result$systems <- systems
  result
}
