\name{fake_network}
\alias{fake_network}
\alias{print.SupplyChainDAG}
\title{Generate a reproducible supply network from a market graph}
\usage{
fake_network(markets = NULL, n_firms = 3L, n_products = 1L,
             ownerPre = NULL, seed = NULL)

\method{print}{SupplyChainDAG}(x, ...)
}
\arguments{
\item{markets}{A simple directed acyclic \code{igraph}. Arrows run from
supplier to buyer. The default links \code{inputs} to \code{retail}.
Vertex names identify markets. Unnamed vertices use their \code{id}
attribute or their numbers as strings.}
\item{n_firms}{Positive integer number of firms per market. Use a scalar
for all markets or a vector in vertex order or named by market.}
\item{n_products}{Positive integer products \emph{per firm}. Use a scalar
for all firms, a vector with one count per market, or a list with one
element per market. Each list element can be a scalar or a vector of
counts in firm order. With one market an unnamed vector gives counts
by firm directly. Names on a market vector or list must cover every
market.}
\item{ownerPre}{Optional list with one vector of distinct firm IDs per
market in firm order. Repeat a firm ID across markets for common control.
Alternatively supply one ID per product, named by product ID or in product
order, consistent with the requested counts.}
\item{seed}{Optional integer from 1 to 2147483646. A missing seed is
drawn from the current random stream. The returned object records the seed.}
\item{x}{A supply-chain specification.}
\item{...}{Additional printing arguments for the market table.}
}
\description{
Draw market primitives using \code{\link[antitrust]{fake_market}} and
connect the products along the supplied market arcs. Inspect the result
before fitting it with \code{specify_model()}.}
\details{
Explicit arguments take precedence over vertex attributes \code{n_firms}
and \code{n_products}. By default, IDs have the form \code{inputs_F1}
for firms and \code{inputs_P1} for products. Physical costs are uniform between 0.5 and 0.65. The share draw uses
Dirichlet shapes of 5 and a Beta(4, 8) outside share. The reference alternative
in each draw does not add a firm to the network.

Markets with no outgoing arcs sell to final buyers. They default to
Logit Bertrand with size 1000, price sensitivity 1 and an outside good.
Set vertex attributes \code{size}, \code{alpha}, \code{outside},
\code{demand} and \code{supply} to customize the markets as in
\code{\link{supply_chain}}. Nested Logit groups products by initial firm
with dissimilarity 0.7. A single-firm final market needs an outside good.

Each incoming market contributes a required CES category. Every buyer
product has access to every supplier product on that arc. Elasticity
is 5 and requirements sum to 0.3 across input categories. Suppliers
post one quote per product across customers. A sole upstream firm's
external quotes are fixed to avoid captive posted demand. Select
\code{supply = "bargain"} on an input vertex for bilateral negotiations
with buyer weight 0.5. Common ownership generates an internal valuation
at the starting unit cost. Use \code{supply_chain()} for custom contracts,
dual-use products or other economic assumptions.

The draw specifies a candidate economy. Solving can fail for particular
contracts or parameters. In repeated experiments inspect rejection reasons
in \code{\link[antitrust]{simulate_markets}}.
}
\value{
\code{fake_network()} returns a \code{SupplyChainDAG} with market,
product, category and edge tables and the draw seed. Printing reports
the design counts, including dormant contracts, and returns the object
invisibly. Firms active in several markets count once in the total.
}
\examples{
library(vertical)
g <- igraph::graph_from_literal(metal -+ cans -+ drinks)
net <- fake_network(g, n_firms = c(metal = 2, cans = 3, drinks = 2),
                    n_products = list(metal = 1, cans = 1, drinks = c(2, 1)),
                    seed = 42)
net
fit <- specify_model(net)
merger <- counterfactual(ownership = c(cans_P2 = "cans_F1"))
ownership_table(fit, merger)
chain_state(simulate(fit, merger))$prices

# A preset tree with a common owner in two markets.
tree <- igraph::make_tree(3, mode = "in")
portfolio <- fake_network(tree, n_firms = 2, seed = 12,
    ownerPre = list(c("A", "B"), c("A", "C"), c("D", "E")))
portfolio
igraph::as_data_frame(ownership_graph(portfolio))

batch <- antitrust::simulate_markets(2, generator = fake_network,
  markets = g, n_firms = 2, seed = 42, realizer = specify_model)
batch$diagnostics
}
