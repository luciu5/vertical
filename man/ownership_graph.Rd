\name{ownership_graph}
\alias{ownership_graph}
\title{Inspect common ownership across markets}
\usage{
ownership_graph(object, scenario = NULL)
}
\arguments{
\item{object}{A supply-chain specification, fit, solved result or path.}
\item{scenario}{An optional \code{counterfactual} for a fit, a specification
with supplied primitives, a solved result or a path. For a result or
path, start from the last solved state. Return holdings after the last proposed step
without solving prices.}
}
\value{
A directed bipartite \code{igraph} from firms to active products, including
products with no current supply contract. The vertex attribute \code{type}
is FALSE for firms and TRUE for products. Vertex names start with
\code{firm:} or \code{product:} to distinguish identical labels.
The \code{label} attribute preserves the ID and \code{market} gives
the market of each product.}
\description{
Inspect holdings implied by the product owners. Use
\code{\link{ownership_table}} for contract changes and missing terms.
}
\examples{
markets <- igraph::graph_from_literal(metal -+ cans)
markets <- igraph::set_vertex_attr(markets, "size", value = c(NA, 100))
markets <- igraph::set_vertex_attr(markets, "alpha", value = c(NA, 1))
products <- data.frame(id = c("mill", "import", "can"),
  market = c("metal", "metal", "cans"), cost = 1,
  price = c(NA, NA, 4), delta = c(NA, NA, 4))
groups <- data.frame(product = "can", category = "metal",
                     model = "ces", elasticity = 4)
edges <- data.frame(id = c("local", "foreign"), input = c("mill", "import"),
  output = "can", category = "metal", price = 1.6, weight = .5)
owners <- c(can = "Pack", mill = "Metals", import = "Rival")
spec <- supply_chain(markets, products, groups, edges, ownerPre = owners)
deal <- counterfactual(ownership = c(mill = "Pack"))
ownership_table(spec, deal)
igraph::as_data_frame(ownership_graph(spec, deal))
}
