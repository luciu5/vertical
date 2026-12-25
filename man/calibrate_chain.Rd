\name{calibrate_chain}
\alias{calibrate_chain}
\title{Calibrate a two-tier bargaining network from prices, shares and margins}
\description{
Estimate flat Logit demand and pooled buyer bargaining weights, recover
physical unit costs at both tiers and solve the simultaneous baseline.
Each retail product uses one unit of its own supplier product.
}
\usage{
calibrate_chain(shares, prices, margins, ownerPre, pricesUp,
                marginsUp, ownerPreUp, constrain = "global",
                insideSize = NULL, labels = NULL, ...)
}
\arguments{
\item{shares}{Positive retail shares. A total of one fixes total demand
across the available products. Otherwise the remainder buys outside.}
\item{prices,pricesUp}{Retail and supplier prices per unit.}
\item{margins,marginsUp}{Retail and supplier margins as fractions of
the corresponding prices. Observe at least one positive retail margin and every
negotiated supplier margin. Use zero or NA for internal supplier margins.}
\item{ownerPre,ownerPreUp}{Retailer and supplier identifiers in a common
namespace. Equal identifiers on a row indicate internal supply.}
\item{constrain}{Pool buyer weights across all agreements (\code{"global"}),
by supplier (\code{"wholesaler"}), by buyer (\code{"retailer"}) or by
firm pair (\code{"pair"}).}
\item{insideSize}{Total units purchased inside. If omitted, total market
size including outside demand is one.}
\item{labels}{Unique character labels for rows. With labels, named inputs
are matched to them. Otherwise supply vectors in row order.}
\item{...}{Solver controls passed to \code{\link{supply_chain}}'s
\code{specify_model} method.}
}
\details{
The least-squares fit uses observed retail margins and bargaining equations.
Pooling can leave margin residuals. The joint pricing equations determine
costs consistent with observed prices. Internal prices equal upstream
costs. Each input category is a singleton CES with weight one. Its elasticity
of three has no effect until a second supplier enters. Reassess this
assumption before adding alternative suppliers.
}
\value{
A \code{SupplyChainFit} with pool diagnostics in
\code{@diagnostics$calibration}. In \code{\link{chain_state}}, supplier,
retail and edge IDs prepend u, d and e to each label (default row number).
}
\examples{
# Republic and Santek. Use all nine pairs and the one observed retail margin.
base <- with(republicSantek, calibrate_chain(
  shares = volume / sum(volume), prices = collectionPrice,
  margins = collectionMargin / collectionPrice, ownerPre = collection,
  pricesUp = disposalPrice, ownerPreUp = disposal, constrain = "wholesaler",
  marginsUp = ifelse(disposal == collection, NA, disposalMargin / disposalPrice)))

# Value newly internal inputs at the supplier costs recovered above.
merge_firms <- function(base, from, to) {
  net <- chain_state(base)$chain
  p <- net$products
  e <- net$edges
  owners <- stats::setNames(ifelse(p$owner == from, to, p$owner), p$id)
  internal <- owners[e$input] == owners[e$output] & e$conduct != "internal"
  costs <- p$cost[match(e$input[internal], p$id)]
  shock <- combine_counterfactuals(counterfactual(ownership = owners),
    chain_change(valuation = stats::setNames(costs, e$id[internal])))
  chain_state(simulate(base, shock))
}
pair_prices <- function(state) {
  e <- state$chain$edges
  p <- state$chain$products
  cbind(up = state$delivered[e$id], down = p$price[match(e$output, p$id)])
}
average <- function(state) {
  apply(pair_prices(state), 2, stats::weighted.mean,
        w = state$flows[state$chain$edges$id])
}
post <- merge_firms(base, "Santek", "Republic")
100 * (average(post) / average(chain_state(base)) - 1)

# Tempur Sealy. Use the case's assumed prices, margins and outside share.
rrc <- function(mix) {
  x <- tempurSealy$shares
  s <- .8 * c(x[1:2], x[3] * c(mix, 1 - mix))
  retailer <- rep(c("MF", "Other"), each = 2)
  markup <- 500 / (1 - stats::ave(s, retailer, FUN = sum))
  base <- calibrate_chain(s, rep(3000, 4), markup / 3000, retailer,
    rep(1500, 4), rep(.30, 4), rep(c("TS", "Rival"), 2), "wholesaler")
  post <- merge_firms(base, "MF", "TS")
  # Tempur Sealy mattresses at the independent retailer
  100 * (pair_prices(post)[3, ] / pair_prices(chain_state(base))[3, ] - 1)
}
sapply(c(.25, .40, .55), rrc)
}
\seealso{\code{\link{republicSantek}}, \code{\link{tempurSealy}}}
