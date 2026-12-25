# vertical

A retailer buys a rival and the suppliers of both products. Common control
of competing products can raise retail prices. Integrating suppliers can lower
them by eliminating double marginalization. Which force dominates?

`vertical` extends [antitrust](https://github.com/oligopod/antitrust) with
posted and negotiated input prices across markets. Compare the proposed merger with counterfactuals
in which the firms divest a supplier, a retail product, or both. You can also
trace the effects of tariffs and quotas through the supply chain.

[Release notes](NEWS.md) · [Report a bug](https://github.com/oligopod/vertical/issues/new?template=bug_report.yml)

## Production networks

Start with [Your first supply network](vignettes/getting-started.Rmd).
For a hypothetical network, supply an igraph and set the number
of firms in each market. As in `antitrust::fake_market()`, `n_products`
counts products per firm. Here the two drinks firms sell two products
and one product respectively.

```r
library(vertical)
g <- igraph::graph_from_literal(metal -+ cans -+ drinks)
net <- fake_network(g, n_firms = c(metal = 2, cans = 3, drinks = 2),
                    n_products = list(metal = 1, cans = 1, drinks = c(2, 1)),
                    seed = 42)
net
fit <- specify_model(net)
```

Use `?fake_network` for common ownership, alternative final games and
repeated draws with `antitrust::simulate_markets()`.

The [beverage example](vignettes/production-network.Rmd) builds five markets,
changes access to suppliers and compares merger effects with and without
a tariff. See `?supply_chain` for the market and contract tables.

For recycling or reciprocal input purchases, set `circular = TRUE` in
`supply_chain()`. Use `chain_flows(spec)` for conditional production at the
supplied prices and `specify_model(spec)` for simultaneous equilibrium.
[The mathematical specification](docs/production-networks.md) explains
how the solver checks productivity under deviations and failed agreements.
The example uses hypothetical data. Supply a directed `igraph` of markets
or a market table, and identify each contract by its input and output
products. Use `ownerPre` for firm IDs across markets. Preview a proposal
with `ownership_table(fit, proposal)` and inspect the final holdings with
`ownership_graph(fit, proposal)`. Set `demand` and `supply` by market. The
[bicycle network](vignettes/mixed-markets.Rmd) has common suppliers
serving nested Logit retailers and a second-score procurement auction.
Both markets retain their models when an input contract disappears.

## Synthetic production networks

Supply a matrix with suppliers in rows and buyers in columns. Here each
unit of food requires 0.20 units of grain and 0.08 units of food. Raise
one grain producer's cost by 10% and inspect sales across both markets.

```r
ids <- c("grain", "food")
A <- matrix(c(.10, .06, .20, .08), 2, dimnames = list(ids, ids))
net <- fake_economy(A, n_firms = 2, seed = 11)
net$economy$links
fit <- specify_model(net)
post <- simulate(fit, counterfactual(costs = c("grain_P1" = .10)))
chain_state(post)$flows
```

Sparse matrices work too. By default the generator keeps every positive
coefficient. Use `max_inputs` to limit the number of supplier industries
per buyer. For large networks, start with `chain_flows(net)` to check
production at the initial prices. See [circular benchmarks](docs/circular-performance.md).

## Installation

In a fresh R session, install from [R-universe](https://oligopod.r-universe.dev/packages).

```r
install.packages("vertical", repos = c(
  oligopod = "https://oligopod.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
```

For GitHub development builds, use the [shared installer](https://github.com/oligopod/ioverse).
It builds guides with Pandoc by default. Set `build_vignettes = FALSE` to skip them.

```r
source("https://raw.githubusercontent.com/oligopod/ioverse/main/tools/install_ioverse.R")
install_ioverse("vertical")
```

The tariff and quota examples run without `trade` or `coordination`.

## Task guides

| Starting point | Guide |
|---|---|
| A market graph and firm counts | [Generate a network and isolate a merger effect](vignettes/getting-started.Rmd) |
| Product costs and supplier contracts | [Build and rewire the beverage network](vignettes/production-network.Rmd) |
| Different sales mechanisms | [Connect retail and procurement markets](vignettes/mixed-markets.Rmd) |
| Observed prices, shares and margins | [Calibrate a linked merger](vignettes/linked-supply-chain-merger.Rmd) |
| A proposed remedy | [Compare divestitures](vignettes/divestitures.Rmd) |
| Trade policy | [Apply tariffs and quotas](vignettes/vertical-tariffs-quotas.Rmd) |

Use `browseVignettes("vertical")` after installing a build that includes the guides.

## A four-product market

Start with four independent supplier/retailer pairs and an outside share of 35%.
For this teaching example, Logit demand with coefficient -1 implies the markup
`1 / (1 - shares)` for each independent retailer. Equal upstream/downstream
dollar markups imply bargaining power 0.5. The resulting observations have
positive upstream production costs `(1, 1.2, .9, 1.1)` and downstream costs
`(.5, .6, .4, .55)`.

Downstream margins are retailer operating margins after wholesale purchases;
upstream margins are supplier operating margins. Each margin is divided by its
own tier's price.

```r
shares <- c(.15, .20, .12, .18)
markup <- 1 / (1 - shares)
prices_up <- c(1, 1.2, .9, 1.1) + markup
prices_down <- prices_up + c(.5, .6, .4, .55) + markup
owners_up <- c("U1", "U2", "U3", "U4")
owners_down <- c("D1", "D2", "D3", "D4")

fit <- vertical::calibrate(
  "logit", conduct = "vertical_bargaining",
  prices = prices_down, shares = shares, margins = markup / prices_down,
  ownerPre = owners_down, pricesUp = prices_up,
  marginsUp = markup / prices_up, ownerPreUp = owners_up,
  insideSize = 65, labels = c("one", "two", "three", "four")
)
vertical::calcMC(fit)
```

`calcMC(fit)` reports the recovered
upstream and downstream costs. Calibration rejects unknown options and
empirical diversion matrices. Diversion follows the fitted demand model.
When estimating nested Logit scales, inspect
`vertical::summary(fit)$diagnostics$nesting_identification` for local conditioning.

Check the starting owners with `vertical::ownership_table(fit)`. For a
divestiture, preview the entire deal with `vertical::ownership_table(fit, proposal)`.
An unremedied merger still transfers all the acquired assets. Each alternative
must include the acquisitions that the remedy leaves in place.

## Separate consolidation from integration

First let retailer D1 buy D2. Then compare a deal where the same owner
also controls both suppliers. Each simulation starts from the same fit.

```r
horizontal <- vertical::simulate(fit, vertical::counterfactual(
  ownership = list(down = c(two = "D1"))))
result <- vertical::simulate(fit, vertical::counterfactual(
  ownership = list(up = c(two = "U1"), down = c(one = "U1", two = "U1"))))
vertical::merger_type(result)
vertical::compare(retailer = horizontal, hybrid = result, tier = "down",
                  outcomes = "price", reference = "initial")
round(100 * cbind(retailer = vertical::calcPriceDelta(horizontal)$down,
                  hybrid = vertical::calcPriceDelta(result)$down), 2)
vertical::checkEquilibrium(result)
```

Product one's retail price rises 6.2% in the retailer merger and falls
11.8% in the hybrid merger. Integration more than offsets the loss of
competition here. The wholesale prices on integrated links become internal
transfers. The merger guide shows how smaller supplier margins can reverse
the retail price effect.

Use a product's label to change only its owner. A tier omitted from the
ownership list keeps its current owners. Each step starts from the preceding
equilibrium.

```r
supplier_merger <- vertical::counterfactual(
  ownership = list(up = c(two = "U1")), label = "Supplier merger"
)
retailer_acquisition <- vertical::counterfactual(
  ownership = list(down = c(one = "U1", two = "U1")), label = "Retailer acquisition"
)
path <- vertical::simulate(fit, vertical::add_step(supplier_merger, retailer_acquisition))
vertical::vertical_path_prices(path, tier = "down")
vertical::vertical_path_prices(path, tier = "up")
```

Rows are linked products, and column `"0"` is the fitted baseline. A product
exit leaves an `NA` in both tiers for that step and subsequent steps.
`update(fit, ...)` recalibrates revised observations under the same model.

## Case studies and calibration choices

Use `?vertical::republicSantek` to reproduce a waste collection and disposal
merger. The `?vertical::tempurSealy` example varies a rival's share of sales
to measure how integration affects wholesale prices at an independent retailer.

For Bertrand models, `supplier_missing = "identify"` allows missing supplier
margins on negotiated links when the remaining observations and bargaining
equations identify a consistent local solution. With ordinary Bertrand and
`chain_level = "retailer"`, use `retailer_objective = "consolidated"` to
price against physical costs across both tiers. Set initial internal transfers
at cost and their supplier margins to `NA`. This option excludes trade policy.

## Implemented models

```r
vertical::supportedModels()
```

| Demand | Variant | Downstream game |
| --- | --- | --- |
| `"logit"` | `"standard"` | Bertrand pricing and upstream bargaining |
| `"logit_nests"` | `"standard"` | Nested Logit pricing and upstream bargaining; supply a nest for each product and calibrate or specify its scale |
| `"logit"` | `"auction2nd"` | Second-score auction and upstream bargaining |

Select these with `calibrate(demand = ..., variant = ...)`. The registry marks
calibration and simulation support explicitly. Structural `specify()` and model
`respecify()` routes are not implemented for these vertical models.

For nested Bertrand, both `calibrate()` and `vertical.barg()` estimate one
common scale by default. Use `nest_constraint = FALSE` for separate scales.
Retail margins must distinguish substitution within nests from overall
price sensitivity. Alternatively, supply `sigma = .6` or a vector such as
`sigma = c(regular = .6, premium = .8)` keyed to the nest labels.
One recovers flat Logit. Set `sigma = .1` to reproduce the former assumption.
Use `update(fit, sigma = .7)` to recalibrate a sensitivity case.

## Tariffs and quotas

See the [vertical trade policy guide](https://github.com/oligopod/vertical/blob/main/docs/vertical-trade-policy.md)
for the policy equations and supported scenarios.

Promote a calibrated fit to its policy-aware form, then apply a scenario using
vertical's policy solver. Promotion preserves the fitted state.
Tariffs are shares of the buyer price. Convert statutory rates once with
`vertical::tariff_rate(.25)` for a 25% duty. The example below uses a 2%
share of the buyer price.

```r
policy_fit <- vertical::as_vertical_trade_fit(fit)
tariff_result <- vertical::simulate(
  policy_fit, vertical::counterfactual(tariff = list(up = .02))
)
vertical::calcPrices(tariff_result, pre = FALSE)
```

Finite quotas use the full-chain Bertrand model. Flat second-score auctions
support upstream tariffs; their downstream tariffs and finite quotas require
an allocation model that is not implemented. See `?as_vertical_trade_fit` for
the policy units, supported combinations, and equilibrium diagnostics.
