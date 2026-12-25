\name{network_reports}
\alias{network_reports}
\alias{SupplyChainPath-class}
\alias{calcPrices,SupplyChainPath-method}
\alias{summary,SupplyChainPath-method}
\alias{simulate,SupplyChainPath-method}
\alias{HypoMonTest,SupplyChainFit-method}
\title{Read a solved supply network and examine market substitution}
\description{
The model solves all endogenous prices simultaneously at each step.
Read the complete result, then use double brackets to select a seller market.
The optional \code{market} and \code{edge} arguments to price and margin
reports filter those same outcomes. Neither triggers a new price solve.
}
\details{
For a general network, \code{calcPrices}, \code{calcMargins}, \code{calcMC},
\code{calcShares}, \code{calcQuantities}, \code{calcRevenues} and
\code{calcProducerSurplus} return lists by seller market. Final sales use
product IDs and input sales use contract IDs. A single market ID or a vector
of edge IDs returns a named vector. Inactive sales have zero quantity and
missing prices. The default \code{preMerger = TRUE} selects the state just
before a step. Use \code{FALSE} for its outcome. Unedited dedicated pairs
retain their original tier reports unless a network view is requested.

Prices include duties. Set \code{net = TRUE} for seller receipts in prices,
revenues or revenue shares. Network marginal costs include purchased inputs.
Margins divide net price less marginal cost by gross price. Use
\code{level = TRUE} for unit margins. Quantity shares include the outside
option in final-only markets. Other shares use actual market sales.
\code{calcPriceDelta} reports proportional changes for continuing sales.
Use \code{levels = TRUE} for differences or \code{market = TRUE} for
indices using post-step quantities (Paasche) or \code{index = "laspeyres"}
for pre-step quantities. \code{party = TRUE} restricts indices to products
gaining common control. \code{calcPrices} on a network path follows
\code{\link{vertical_path_prices}}. Path summaries count active final products.

Use \code{summary} to inspect markets, products and contracts.
\code{checkEquilibrium} checks the entire solution, including flows and
pricing residuals. Level \code{"full"} also checks local deviations.
\code{calcDiagnostics} can select checks and ownership records by market or edge.

\code{hhi} uses firm shares on the 0 to 10,000 scale. For \code{elast},
rows are responding products and columns are price changes. For \code{diversion},
rows are origin products and columns are destinations. Diversion uses revenue
by default. Set \code{revenue = FALSE} for quantities. These local derivatives
vary a product's quotes proportionally, including hypothetical changes to fixed
terms, or vary bids for auctions. Other controls stay at the solved values.
Selecting edges for these analyses defines the sales included in the calculation.

\code{HypoMonTest} evaluates a candidate coalition in one pre-step market
with other prices held fixed. Use \code{prodIndex} for active product IDs
or positions. The 2010 test requires a merging-party product. The test
supports final markets or posted input quotes, rejects partial shared quotes
and flags captive upstream demand without a finite optimum.
}
\examples{
net <- fake_network(igraph::graph_from_literal(cans -+ drinks), seed = 42)
fit <- specify_model(net)
result <- simulate(fit, chain_change(disconnect = net$edges$id[1]))
margins <- calcMargins(result, preMerger = FALSE)
margins[["cans"]]
calcPrices(result, preMerger = FALSE)[["drinks"]]
}
