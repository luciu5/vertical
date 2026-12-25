\name{network_bargaining}
\alias{network_bargaining}
\alias{update.SupplyChainFit}
\alias{calcMC,SupplyChainFit-method}
\alias{calcMargins,SupplyChainFit-method}
\alias{calcPrices,SupplyChainFit-method}
\alias{calcQuantities,SupplyChainFit-method}
\alias{calcRevenues,SupplyChainFit-method}
\alias{calcShares,SupplyChainFit-method}
\alias{calcProducerSurplus,SupplyChainFit-method}
\alias{diversion,SupplyChainFit-method}
\alias{elast,SupplyChainFit-method}
\alias{hhi,SupplyChainFit-method}
\alias{summary,SupplyChainFit-method}
\alias{checkEquilibrium,SupplyChainFit-method}
\alias{getParms,SupplyChainFit-method}
\alias{getNestsParms,SupplyChainFit-method}
\alias{calcDiagnostics,SupplyChainFit-method}
\alias{calcMC,SupplyChainResult-method}
\alias{calcMargins,SupplyChainResult-method}
\alias{calcPrices,SupplyChainResult-method}
\alias{calcQuantities,SupplyChainResult-method}
\alias{calcRevenues,SupplyChainResult-method}
\alias{calcShares,SupplyChainResult-method}
\alias{calcProducerSurplus,SupplyChainResult-method}
\alias{diversion,SupplyChainResult-method}
\alias{elast,SupplyChainResult-method}
\alias{hhi,SupplyChainResult-method}
\alias{summary,SupplyChainResult-method}
\alias{checkEquilibrium,SupplyChainResult-method}
\alias{getParms,SupplyChainResult-method}
\alias{getNestsParms,SupplyChainResult-method}
\alias{calcDiagnostics,SupplyChainResult-method}
\alias{calcPriceDelta,SupplyChainResult-method}
\alias{CV,SupplyChainResult-method}
\alias{HypoMonTest,SupplyChainResult-method}
\title{Calibrating bargaining networks from observed contracts}
\description{
Build a \code{\link{supply_chain}} with \code{estimate = TRUE}, then
call \code{\link{calibrate}} with the graph and a table keyed by edge ID.
Prices and ownership come from the graph. The table supplies retail
shares and proportional margins at both tiers. At least one retail margin
must be positive. Observe negotiated supplier margins or set
\code{supplier_missing = "identify"} for identified Bertrand systems. Use NA or zero
for internal supplier margins.
}
\details{
This estimator supports two markets and one
dedicated, untaxed unit CES input per retail product. Set the market
size to total potential purchases, or one for normalized quantities.
Set \code{outside = FALSE} when retail shares sum to one.
The least-squares fit uses observed retail margins and bargaining equations.
Pooling can leave margin residuals. The joint pricing equations determine
costs consistent with observed prices. Inspect the returned
\code{SupplyChainFit} with \code{\link{chain_state}} and see
\code{@diagnostics$calibration} for pool diagnostics.

For nested Logit include a \code{nests} column in the observation table.
Supply \code{sigma} or estimate common or separate scales using
\code{nest_constraint}. The same choices can be specified on the market
table using \code{demand = "logit_nests"} with product \code{nest}
and optional \code{sigma}, or \code{supply = "auction2nd"} with flat Logit.
Supply scales once. For flat Logit auctions the legacy alternative is
\code{variant = "auction2nd"} in \code{supply_chain} or \code{calibrate}.
Use winning probabilities for shares. Downstream auction cost changes
are additive per unit. Other cost changes are proportional.

For Bertrand, \code{chain_level} selects \code{"full"}, \code{"retailer"}
or \code{"wholesaler"}. For fixed wholesale prices select
\code{retailer_objective = "divisional"} or \code{"consolidated"}.
Use \code{trade = TRUE} or \code{\link{as_vertical_trade_fit}} to enable
tier-specific tariffs and quotas. Auctions require the full chain and
allow only upstream tariffs. Finite quotas require full Bertrand pricing.
Consolidated retail pricing excludes policy promotion.

Use tier lists in contract order or named product IDs for ownership
and cost shocks. Named policy vectors use edge IDs upstream and final
product IDs downstream. For a policy-enabled network, inspect both
\code{duties} and \code{retail_duties} in \code{chain_state}.
Use \code{update} to replace the observations table or an entire margin
column in edge order. The two-tier reporting methods use the original
edge IDs as labels. Full-chain fits without tier policy can change sourcing links for
all three final market models. After an edit, use \code{chain_state}
for network output. Negative inferred costs carry over from estimation.
Partial pricing and tier policy require fixed links apart from linked exits.
}
\examples{
# Both cases have one supplier product per retail product.
fit_pairs <- function(shares, prices, margins, ownerPre, pricesUp,
                      marginsUp, ownerPreUp, constrain = "wholesaler") {
  n <- length(shares)
  u <- paste0("u", seq_len(n))
  d <- paste0("d", seq_len(n))
  markets <- data.frame(id = c("supply", "retail"), size = c(NA, 1),
                        outside = c(TRUE, sum(shares) < 1))
  products <- data.frame(id = c(u, d), market = rep(markets$id, each = n),
                         owner = c(ownerPreUp, ownerPre),
                         price = c(rep(NA_real_, n), prices))
  # Elasticity is irrelevant until a second source enters the category.
  groups <- data.frame(product = d, category = "unit", model = "ces", elasticity = 3)
  mode <- ifelse(ownerPreUp == ownerPre, "internal", "bargain")
  edges <- data.frame(id = paste0("e", seq_len(n)), input = u, output = d,
                      category = "unit", weight = 1, price = pricesUp, conduct = mode)
  spec <- supply_chain(markets, products, groups, edges, estimate = TRUE)
  observations <- data.frame(edge = edges$id, shares, margins, marginsUp)
  calibrate(spec, observations, constrain = constrain)
}
# Republic and Santek. Use all nine pairs and the one observed retail margin.
base <- with(republicSantek, fit_pairs(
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
  base <- fit_pairs(s, rep(3000, 4), markup / 3000, retailer,
    rep(1500, 4), rep(.30, 4), rep(c("TS", "Rival"), 2), "wholesaler")
  post <- merge_firms(base, "MF", "TS")
  # Tempur Sealy mattresses at the independent retailer
  100 * (pair_prices(post)[3, ] / pair_prices(chain_state(base))[3, ] - 1)
}
sapply(c(.25, .40, .55), rrc)
}
\seealso{\code{\link{republicSantek}}, \code{\link{tempurSealy}}}
