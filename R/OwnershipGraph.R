# Keep firm IDs and product IDs in different namespaces. A firm often has
# the same label as the first product it acquired.
ownership_graph <- function(object, scenario = NULL) {
  spec <- inherits(object, "SupplyChainDAG")
  chain <- if (spec) object else chain_state(object)$chain
  p <- chain$products
  if (!is.null(scenario)) {
    stages <- .network_preview_chains(object, scenario)
    p <- stages[[length(stages)]]$products
  }
  p <- p[p$active, ]
  owners <- unique(p$owner)
  namespaced <- function(prefix, ids) if (length(ids)) paste0(prefix, ids) else character()
  vertices <- data.frame(
    name = c(namespaced("firm:", owners), namespaced("product:", p$id)),
    label = c(owners, p$id),
    type = c(rep(FALSE, length(owners)), rep(TRUE, nrow(p))),
    market = c(rep(NA_character_, length(owners)), p$market))
  edges <- data.frame(from = namespaced("firm:", p$owner),
                      to = namespaced("product:", p$id))
  igraph::graph_from_data_frame(edges, directed = TRUE, vertices = vertices)
}
