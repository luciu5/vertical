# Selection spans both states, including entrants and retired contracts.
# An input sale belongs to the market of its seller.
.network_selection <- function(object, market = NULL, edge = NULL) {
  states <- if (is(object, "SupplyChainResult")) list(object@pre, object@post) else
    if (is(object, "SupplyChainFit")) list(object@model) else list(object)
  markets <- unique(unlist(lapply(states, function(s) s$chain$markets$id), use.names = FALSE))
  p <- do.call(rbind, lapply(states, function(s) s$chain$products[c("id", "market")]))
  e <- do.call(rbind, lapply(states, function(s) s$chain$edges[c("id", "input")]))
  if (!is.null(market)) {
    .sc_ids(market, markets, "market")
    markets <- market
  }
  products <- unique(p$id[p$market %in% markets])
  edges <- unique(e$id[e$input %in% products])
  if (!is.null(edge)) {
    .sc_ids(edge, edges, "edge")
    edges <- edge
    products <- unique(e$input[e$id %in% edge])
    markets <- intersect(markets, p$market[p$id %in% products])
  }
  list(products = products, edges = edges, markets = markets)
}

# Control changes concern continuing products. Relabelling a firm, changing
# sourcing, or entering a new product cannot by itself be a merger.
.network_merger <- function(object) {
  before <- object@pre$chain
  after <- object@post$chain
  a <- before$products
  b <- after$products
  ids <- intersect(a$id[a$active], b$id[b$active])
  i <- match(ids, a$id)
  j <- match(ids, b$id)
  delta <- .vertical_relation_delta(.vertical_control_relation(a$owner[i]),
                                    .vertical_control_relation(b$owner[j]), TRUE)
  pairs <- which(delta$new & upper.tri(delta$new), arr.ind = TRUE)
  parties <- unique(ids[as.vector(pairs)])
  type <- if (delta$changed) "restructuring" else "none"
  if (nrow(pairs)) {
    markets <- a$market[i]
    from <- markets[pairs[, 1L]]
    to <- markets[pairs[, 2L]]
    horizontal <- any(from == to)
    # A directed market path includes skip-tier acquisitions. Two buyers
    # sharing an input do not become vertically related for that reason.
    linked <- function(chain) {
      e <- chain$edges
      p <- chain$products
      ids <- chain$markets$id
      reach <- matrix(FALSE, length(ids), length(ids), dimnames = list(ids, ids))
      active <- which(e$active)
      supply <- p$market[match(e$input, p$id)]
      use <- p$market[match(e$output, p$id)]
      if (isTRUE(chain$circular)) {
        # A return path does not by itself make every horizontal pair
        # vertical. For within-market pairs trace actual product paths.
        paths <- function(vertices, source, target, a, b) {
          graph <- igraph::graph_from_data_frame(data.frame(source[active], target[active]),
                                                 directed = TRUE, vertices = vertices)
          d <- igraph::distances(graph, v = unique(a), to = unique(b), mode = "out")
          is.finite(d[cbind(a, b)])
        }
        cross <- from != to
        if (any(cross) && (any(paths(ids, supply, use, from[cross], to[cross])) ||
                           any(paths(ids, supply, use, to[cross], from[cross])))) return(TRUE)
        if (!any(!cross)) return(FALSE)
        left <- a$id[i[pairs[!cross, 1L]]]
        right <- a$id[i[pairs[!cross, 2L]]]
        return(any(paths(p$id, e$input, e$output, left, right)) ||
               any(paths(p$id, e$input, e$output, right, left)))
      }
      for (m in rev(chain$order)) {
        next_markets <- unique(use[active[supply[active] == m]])
        if (!length(next_markets)) next
        reach[m, next_markets] <- TRUE
        reach[m, ] <- reach[m, ] | colSums(reach[next_markets, , drop = FALSE]) > 0
      }
      any(reach[cbind(from, to)] | reach[cbind(to, from)])
    }
    vertical <- linked(before) || linked(after)
    if (horizontal && vertical) type <- "hybrid"
    else if (horizontal) type <- "horizontal"
    else if (vertical) type <- "vertical"
  }
  list(type = type, parties = parties)
}
