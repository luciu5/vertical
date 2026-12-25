# Vertices are markets. An unlabelled market arc can represent any number of
# product contracts. Contract attributes, by contrast, belong to specific
# arcs and must agree with their product endpoints even on parallel arcs.
.network_graph_markets <- function(markets, circular = FALSE) {
  if (!igraph::is_directed(markets))
    stop("Expected a directed igraph from supplier to buyer")
  if (!circular && !igraph::is_dag(markets)) stop("Market cycle or self-loop in igraph")

  vertices <- igraph::vertex_attr(markets)
  ids <- vertices[["name"]]
  if (is.null(ids)) ids <- vertices[["id"]]
  if (is.null(ids)) ids <- seq_len(igraph::vcount(markets))
  m <- data.frame(id = as.character(ids))
  for (field in setdiff(names(.sc_market_fields), "id"))
    m[[field]] <- vertices[[field]]
  .sc_graph_table(m, .sc_market_fields, "market")
}

.network_graph_inputs <- function(markets, products, edges, circular = FALSE) {
  m <- .network_graph_markets(markets, circular)
  arcs <- igraph::as_edgelist(markets, names = FALSE)
  attrs <- igraph::edge_attr(markets)
  attrs <- attrs[intersect(names(attrs), names(.sc_edge_fields))]
  embedded <- is.data.frame(edges) && !nrow(edges) && nrow(arcs) > 0L
  if (embedded) {
    if (!all(c("id", "input", "output", "category") %in% names(attrs)))
      stop("Supply product edges or igraph edge attributes id, input, output and category")
    edges <- as.data.frame(attrs, check.names = FALSE)
  }
  e <- .sc_graph_edges(edges)
  if (!is.data.frame(products) || !all(c("id", "market") %in% names(products)))
    stop("Products require id and market columns")
  vertex <- match(products$market, m$id)
  from <- vertex[match(e$input, products$id)]
  to <- vertex[match(e$output, products$id)]
  if (anyNA(c(from, to))) stop("Unknown product endpoint or market in igraph")

  # Compare integer vertex pairs so punctuation in user IDs is immaterial.
  arc <- paste(arcs[, 1L], arcs[, 2L])
  contract <- paste(from, to)
  if (embedded) {
    if (!identical(arc, contract))
      stop("Product endpoints disagree with igraph arc direction")
  } else if ("id" %in% names(attrs)) {
    at <- match(e$id, attrs$id)
    if (length(at) != nrow(arcs) || anyNA(at) || !identical(arc[at], contract))
      stop("igraph edge IDs and product endpoints must match the edge table")
  } else {
    at <- match(contract, arc)
    if (!setequal(arc, contract))
      stop("Product edges must cover exactly the directed igraph arcs")
    pairs <- unique(arc)
    counts <- tabulate(match(arc, pairs), length(pairs))
    if (any(counts > 1L & counts != tabulate(match(contract, pairs), length(pairs))))
      stop("Parallel igraph arcs must match the number of product edges")
    if (length(attrs) && any(counts > 1L))
      stop("Parallel igraph arcs with contract attributes require edge IDs")
  }

  if (!embedded && length(attrs)) {
    # Without IDs an arc attribute applies to all contracts on the arc.
    for (field in names(attrs)) {
      value <- attrs[[field]][at]
      if (is.factor(value)) value <- as.character(value)
      if (!isTRUE(all.equal(value, e[[field]], check.attributes = FALSE, tolerance = 0)))
        stop("Conflicting igraph and edge table values for ", field)
    }
  }
  if (!"conduct" %in% names(edges)) e$conduct <- NULL
  list(markets = m, edges = e)
}

# A concise check on the proposed design before fitting it. Counts describe
# the tables, including any dormant contracts retained for later use.
print.SupplyChainDAG <- function(x, ...) {
  m <- x$markets
  p <- x$products
  firms <- unique(p[c("market", "owner")])
  label <- if (isTRUE(x$circular)) "Supply network (circular production enabled)" else "SupplyChainDAG"
  cat(label, "with", nrow(m), "markets,", length(unique(p$owner)),
      "firms,", nrow(p), "products and", nrow(x$edges), "contracts\n")
  if (!is.null(x$seed)) cat("Seed ", x$seed, "\n", sep = "")
  counts <- function(ids) tabulate(match(ids, m$id), nbins = nrow(m))
  demand <- m$demand
  supply <- m$supply
  demand[is.na(m$size)] <- "derived"
  source <- p$market[match(x$edges$input, p$id)]
  for (i in which(is.na(m$size))) {
    conduct <- unique(x$edges$conduct[source == m$id[i]])
    supply[i] <- if (length(conduct)) paste(conduct, collapse = " + ") else "none"
  }
  if (isTRUE(x$estimate)) {
    demand[is.na(demand)] <- "from data"
    supply[is.na(supply)] <- if (identical(x$variant, "auction2nd")) "auction2nd" else "from fit"
  }
  print(data.frame(market = m$id, firms = counts(firms$market),
                   products = counts(p$market), demand, supply), row.names = FALSE, ...)
  invisible(x)
}
