\name{supply_chain}
\alias{supply_chain}
\alias{chain_change}
\alias{chain_state}
\alias{chain_flows}
\alias{SupplyChainFit-class}
\alias{SupplyChainResult-class}
\alias{specify_model.SupplyChainDAG}
\alias{calibrate_model.SupplyChainDAG}
\alias{simulate,SupplyChainFit-method}
\alias{simulate,SupplyChainResult-method}
\alias{simulate_steps,SupplyChainFit-method}
\alias{validate_counterfactual,SupplyChainFit-method}
\alias{comparison_data,SupplyChainResult-method}
\alias{show,SupplyChainFit-method}
\alias{show,SupplyChainResult-method}
\title{Simultaneous pricing and sourcing across a network of markets}
\description{
Build a directed network of markets, solve a baseline from
supplied primitives and simulate changes to ownership, input access,
costs and tariffs. An edge is an economic sourcing alternative for one
buyer product. Firms choose their prices simultaneously.
}
\usage{
supply_chain(markets, products, categories = data.frame(), edges = data.frame(),
             estimate = FALSE, variant = NULL, ownerPre = NULL, circular = FALSE)

\method{specify_model}{SupplyChainDAG}(spec, ...)

\method{calibrate_model}{SupplyChainDAG}(spec, observations = NULL, ...,
                                      recover = NULL, constrain = "global")

chain_change(connect = NULL, disconnect = NULL, restore = NULL,
             add_markets = NULL, add_products = NULL, add_categories = NULL,
             drop_categories = NULL, valuation = NULL, label = NULL)

chain_flows(spec)

chain_state(object, pre = FALSE)
}
\arguments{
\item{markets}{A data frame with unique character \code{id} or a
directed \code{igraph} with one vertex per market. Final markets
also need positive \code{size} and positive Logit price sensitivity
\code{alpha}. Use NA for both in input-only markets. Logical
\code{outside} defaults to TRUE. With FALSE, final customers choose among
available products only. At least one must survive disagreement and the
pricing equilibrium requires at least two owners in that market.
Set \code{demand} to \code{"logit"} (default) or \code{"logit_nests"}.
Set \code{supply} to \code{"bertrand"} (default) or \code{"auction2nd"}
(flat Logit only). Input-only markets have derived demand. Leave their
selectors missing for mixed contracts or set \code{supply} to
\code{"bertrand"} for posted offers or \code{"bargain"} for negotiation.
Internal valuations and outside quotes can coexist with either rule.}
\item{ownerPre}{Optional vector of firm IDs, one per product across all
markets. Name it by unique product ID or supply it in product row order.
Use the same firm ID for common control. If the product table also has
an owner column both sources must agree.}
\item{products}{Data frame with character \code{id}, \code{market} and
\code{owner} (optional with \code{ownerPre}), and physical unit \code{cost}.
Use nonnegative costs except for signed auction costs or retained fitted costs.
Give products with final sales a mean utility \code{delta}. Bertrand products
also require a positive starting \code{price}. Auction payments are computed
and may be omitted when supplying primitives. Use NA for both fields on
input-only products. Nested products need a character \code{nest} and a
common dissimilarity \code{sigma} in (0,1] within each market and nest. \code{active} defaults to TRUE.}
\item{categories}{Data frame with \code{product} (buyer product ID),
\code{category}, \code{model} (ces or logit), positive \code{requirement}
per unit of output (default 1) and \code{elasticity} (CES substitution
elasticity above one or positive Logit price sensitivity). Logit uses a
cost shift \code{K} (default zero) at least log-sum-exp of mean utilities
divided by the slope, unless \code{signed = TRUE} permits a signed
sourcing adjustment. Categories are required in fixed proportions.}
\item{edges}{Data frame with character \code{id}, \code{input} and
\code{output} (product IDs), \code{category}, positive net starting
\code{price} and either a positive CES \code{weight} or Logit
\code{meanval}. Give the other parameter NA. \code{conduct} defaults to
\code{"posted"} unless the input market selects bargaining. Use the same \code{control} ID for one common quote
across buyers of the same product (defaults to the edge ID). Use
\code{"outside"} for fixed quotes, \code{"internal"} for fixed resource
valuations under common ownership, or \code{"bargain"} with buyer
\code{power} strictly between zero and one for a bilateral agreement.
For \code{"cournot"} use \code{\link{sc_cournot}} separately.
Delivered price equals net price divided by one minus \code{tariff},
plus \code{duty}. Both default to zero. \code{active} defaults to TRUE.}
\item{circular}{Set TRUE to allow cycles between markets or products, including
within-market supply and internal self-use. The default requires a market
DAG. Circular production requires supplied primitives. It cannot be used
with \code{estimate = TRUE}.}
\item{estimate}{Use TRUE to build a bargaining specification for estimation.
Supply observed retail and edge prices, ownership, categories and market
sizes. Omit product costs, final utilities, demand slopes and bargaining
weights. See \code{\link{network_bargaining}} for examples.}
\item{variant}{For two-tier estimation, use \code{"standard"} for Bertrand
or \code{"auction2nd"} for second-score auctions. Defaults to Bertrand.}
\item{observations}{Data frame with one row per edge. Supply \code{edge}
(edge ID), retail \code{shares}, retail \code{margins} and supplier
\code{marginsUp}. Both margins are fractions of the corresponding price.
Add a \code{nests} column for nested Logit.}
\item{constrain}{Pool bargaining weights by \code{"global"},
\code{"wholesaler"}, \code{"retailer"} or \code{"pair"}.}
\item{spec}{The network returned by \code{supply_chain}.}
\item{recover}{Character IDs of products whose physical costs are to
be inferred from observed retail and posted prices. Provide starting
costs for these products, holding all other primitives fixed.}
\item{...}{Named solver controls \code{tol} and \code{gain_tol}
(default \code{1e-7}) and \code{maxit} (default 100). For networks specified from primitives, choose
\code{solver = "newton"} (default), \code{"broyden"}, \code{"BB"}
or \code{"fixed_point"}. The first two use \pkg{nleqslv}. The third uses
\code{BB::BBsolve} with spectral method 2 and no simplex initialization.
The last adds one quarter of the hyperbolic tangent of each normalized residual to
the corresponding log price simultaneously. Convergence of this iteration
is not guaranteed. The chosen solver applies to the baseline and subsequent
steps, with the same tolerance and economic checks. Diagnostics record the
solver and the number of residual evaluations across starting points,
excluding the final equilibrium and deviation checks.

For general networks, \code{warm_start = TRUE} (default) carries solved
prices forward between counterfactual steps. An existing control retains
its specified starting price as a fallback, matched by control type, ID
and supplier product. New controls start at the supplied prices. After a
failed warm solve or rejected candidate the solver retries from the
specified prices and repeats the economic checks. Set
\code{warm_start = FALSE} in \code{specify_model} for a cold start at
each step. This affects only numerical initialization. All firms still
choose prices simultaneously. Inspect \code{chain_state(result)$diagnostics}
for \code{start} (\code{"specified"}, \code{"previous"} or
\code{"cold_retry"}), \code{warm_controls} (the number reused on the
first attempt) and \code{retries} (messages from unsuccessful attempts).}
\item{connect}{New edge rows. A \code{share} can replace a weight or
mean utility. It is a CES spending share or Logit unit share at reference
prices, before simultaneous shocks. Use \code{reference_price} to
supply the new link's delivered reference price or omit it to use the
starting quote with its duties. Set \code{preserve_cost = TRUE} for
all additions to a category to preserve its previous reference cost.}
\item{disconnect,restore}{Character edge IDs to disable or reactivate.}
\item{add_markets,add_products,add_categories}{New rows with the same
schema as the corresponding constructor arguments.}
\item{drop_categories}{Data frame with \code{product} and \code{category}.
Removes the physical requirement and all associated edges.}
\item{valuation}{Positive net resource valuations named by internal edge
ID. Supply these when ownership makes a posted or negotiated link internal.
Separation restores its saved external terms.}
\item{label}{Optional step label.}
\item{object}{A supply-chain fit, result or counterfactual path.}
\item{pre}{Return the preceding state for a result, or the original
baseline for a path, instead of the last solved state.}
}
\details{
Market selectors apply independently to final sales at any depth, including
products also used as inputs. The default is simultaneous Logit Bertrand. For product \eqn{j} in market \eqn{m}, mean utility is
\eqn{\delta_j - \alpha_m p_j}. Multiply its Logit share by market
\code{size} to obtain final sales. The optional outside good has zero
mean utility. Firm IDs determine which products' profits enter each
firm's pricing objective across markets.

The category field \code{model} selects substitution among input suppliers.
The edge field \code{conduct} governs input pricing. Upstream demand
combines purchases by downstream products with any final sales.
A dual-use market's supply selector applies to final sales. Use edge
conduct for the intermediate sales. For observed bargaining data see
\code{\link{network_bargaining}}.

For second-score auctions, bids use physical cost plus the cost of the
input bundle. Logit shares evaluated at bids are winning probabilities.
With owner win probability \eqn{S}, the expected markup conditional on
winning is \eqn{-\log(1-S)/(\alpha S)}. Buyer surplus is the inclusive
value less expected bidder rents. Posted offers affect bids and payments
through input costs. As in the calibrated bargaining model, bilateral
negotiations hold auction wins and payments fixed during a transfer
deviation. Disagreement recomputes wins with surviving payments fixed.
No downstream bidder solves a new pricing problem during this calculation.

An \code{igraph} arc goes from supplier market to buyer market. Use
vertex names as market IDs, or vertex attribute \code{id} if unnamed.
Otherwise the IDs are vertex numbers converted to strings. Set \code{size},
\code{alpha} and \code{outside} as vertex attributes using the same units
as in a market table. Use \code{NA} for size and slope at input-only vertices.
A simple arc can carry several product-specific contracts. Product edges
must cover exactly the supplied market arcs. To embed all contracts, use
one arc per contract with the fields of \code{edges} as edge attributes
and omit the edge table. Parallel attributed arcs require distinct IDs.
If both representations carry economic fields their values must agree.
A graph never supplies missing prices, production parameters or firm IDs.
See \code{\link{ownership_graph}} for an example.

Check each required category for each Bertrand buyer. If one firm controls all
live posted quotes and no other sourcing alternative is available, it
can raise every quote together. With final prices held fixed during that
deviation, the buyer still requires the input if its volume stays
positive and bounded away from zero. The solver checks for a path of
fixed requirements to final sales that survive the increase. A common
quote may affect downstream auction awards and eliminate that demand. Two brands owned by one supplier do not provide
independent competition. Consider an independent substitute, a fixed
outside quote (\code{conduct = "outside"}) or a negotiated contract
when the economic setting supports it. An outside good for consumers
alone does not resolve captive input demand. Recheck after mergers and
link removals. Passing this screen does not guarantee an equilibrium.

Each source can supply many products. Repeating the same input, output and
category is rejected to prevent a duplicated contract creating artificial
variety. Losing an essential input shuts down that product and propagates
lost supply. Stored prices on inactive links are starting values for
restoration. Only live controls enter the solved price vector.

Use \code{specify_model} to solve from supplied primitives. With posted
prices, \code{calibrate_model} instead solves the linear system in the
specified unknown costs at observed prices and rejects unidentified or
inconsistent inversions. Supply auction product costs directly. Supply demand slopes, mean utilities, category
requirements and sourcing primitives in both cases.
For two-tier bargaining, use \code{estimate = TRUE} and
\code{calibrate(spec, observations)} or equivalently
\code{calibrate_model(spec, observations = observations)}. With no outside good,
compare surplus changes using a common utility normalization.

Use \code{simulate(fit, proposal)} with \code{chain_change} for network edits
and \code{counterfactual} for ownership, cost changes,
product exit or tariff levels named by edge. Cost changes are additive
for final auction products and proportional for other products. Use a named vector for
incremental ownership changes or an unnamed vector for the full product
table in current row order. Use named updates after exits. Preview changes
with \code{\link{ownership_table}} before solving. Combine distinct fields with
\code{combine_counterfactuals} or append steps with \code{add_step}.
Apply another proposal to a solved result or path to resume. Each step
retains the previous primitives unless explicitly changed. Solver
diagnostics for general networks include finite deviation probes.
For calibrated two-tier models use \code{\link{checkEquilibrium}} to
inspect stationarity and applicable participation conditions. Passing them does not prove
global optimality or uniqueness.

For calibrated linked pairs, \code{compare} accepts a tier selection.
For general networks, \code{compare} reports the final product basket and those products'
operating profits. Scalar consumer welfare is available for a single final
market. Use \code{chain_state} for market-specific surplus, network profits
by owner and duties by input edge.
}
\section{Circular production}{
With \code{circular = TRUE}, physical clearing takes place in strongly
connected components of the live product graph. For fixed strategic
prices the gross output vector solves \eqn{(I-H)q=y}, where
\eqn{H_{ij}} is the requirement for input i per unit of output j and
\eqn{y} is final demand. The equilibrium solver holds rival prices fixed
and differentiates these equations through all return paths. The order
of clearing has no effect on the timing of pricing decisions.

Use \code{chain_flows(spec)} to evaluate the supplied terms alone. It checks
productivity at these prices without requiring equilibrium, participation
or feasible disagreements. To fit a strategic model, \code{specify_model}
requires a sufficient productivity certificate over all price deviations
for every live cycle and required disagreement. Failure to obtain a bound
can occur even when the supplied prices allow finite production. The
solver stops in that case. A lost essential input can instead shut down
a product. Rewiring and each failed negotiation trigger fresh checks.

Inspect \code{chain_state(fit)$diagnostics$productivity} for each cyclic
block. The certificate margin measures slack in a weighted contraction.
Amplification is the maximum row sum of the inverse clearing matrix,
\code{rcond} the reciprocal infinity-norm condition number, and
\code{clearing_error} the scaled residual. Near the productivity boundary
a well-conditioned block can still require enormous gross output.
When checking a firm's deviations, the solver can eliminate production
equations whose coefficients and final demand are fixed. Their outputs
still respond through the circular system. The same price probes, joint
deviations and curvature checks apply. Networks with second-score auctions
and numerically sensitive reductions use full accounting instead.

Circular mode uses sparse block systems but can store dense price
derivatives. Use the default for large acyclic networks.
}
\value{
\code{chain_flows} returns a list of conditional quantities, final sales,
flows, profits, duties, delivered prices and surplus, plus auction payments
when applicable and productivity diagnostics in circular mode.

A \code{SupplyChainDAG} specification, a \code{SupplyChainFit} for
the construction methods, a \code{Counterfactual} for \code{chain_change},
or a list of solved quantities, flows, prices, profits, duties, surplus,
diagnostics and the current chain for \code{chain_state}. Simulation returns
a \code{SupplyChainResult} or a \code{CounterfactualPath}.
}
\section{Reading a solved network}{
Use \code{chain_state(path)} for the last state, \code{chain_state(path, pre = TRUE)}
for the original fit and \code{chain_state(antitrust::result_at(path, i))}
for step \code{i}. The returned list includes these fields.
\describe{
  \item{\code{prices}}{Final prices or expected auction payments
named by \code{retail:} plus product ID, strategic input quotes named by
  \code{posted:} plus control ID or \code{bargain:} plus edge ID.
  A common posted quote can cover several contracts.}
  \item{\code{delivered}, \code{flows}, \code{duties}}{Delivered unit price,
  input quantity and total duty revenue by edge ID. Use \code{delivered}
  for fixed quotes and internal valuations too.}
  \item{\code{quantities}, \code{final}, \code{product_profits}}{Total production,
  final sales and profit by product ID.}
  \item{\code{dq}, \code{dx}}{For general pricing games, quantity and
  shipment derivatives by product or edge (rows) and strategic price
  (columns). Circular games store \code{dx} with more than one million
  entries as a compact \code{FlowSlopes} object. Select rows and columns
  with \code{dx[edges, controls, drop = FALSE]} to expand only the required
  block. Linear indexing and \code{as.matrix(dx)} expand all entries and may require
  substantial memory.}
  \item{\code{profits}, \code{surplus}}{Profit by owner and consumer surplus by market.}
  \item{\code{chain}}{Network tables and the IDs of live contracts in \code{chain$used}.}
  \item{\code{diagnostics}}{For general networks inspect \code{max_residual},
  \code{deviations} and \code{bargaining}. For calibrated two-tier models
  use \code{\link{checkEquilibrium}}.}
}
}
\seealso{\code{\link{fake_network}} for simulated inputs and product contracts.}
\examples{
m <- data.frame(id = c("cans", "drinks"), size = c(NA, 100), alpha = c(NA, 1))
p <- data.frame(id = c("A", "B", "C", "X"), owner = c("A", "B", "C", "X"),
  market = c("cans", "cans", "cans", "drinks"), cost = 1,
  price = c(NA, NA, NA, 4), delta = c(NA, NA, NA, 4))
g <- data.frame(product = "X", category = "can", model = "ces", elasticity = 4)
e <- data.frame(id = letters[1:3], input = LETTERS[1:3], output = "X",
  category = "can", price = 1.6, weight = 1/3)
fit <- specify_model(supply_chain(m, p, g, e))
tariff <- counterfactual(tariff = c(a = .10), label = "Tariff")
loss <- chain_change(disconnect = "c", label = "Supplier lost")
path <- simulate(fit, add_step(tariff, loss))
chain_state(path)$flows
restore <- chain_change(restore = "c")
ownership_table(path, restore)
plan <- tariff |> add_step(loss) |> add_step(restore)
full <- simulate(fit, plan)
chain_state(antitrust::result_at(full, 2))$flows
chain_state(full)$prices
chain_state(full)$delivered["a"]
chain_state(full)$diagnostics$max_residual

# Internal recycling. One quarter of each unit is used in production.
market <- data.frame(id = "mill", size = 6, alpha = 1)
product <- data.frame(id = "paper", market = "mill", owner = "A",
                      cost = 1, price = 3, delta = 3)
category <- data.frame(product = "paper", category = "pulp",
                       requirement = .25, model = "ces", elasticity = 3)
recycle <- data.frame(id = "reuse", input = "paper", output = "paper",
                      category = "pulp", price = 1, weight = 1, conduct = "internal")
loop <- supply_chain(market, product, category, recycle, circular = TRUE)
chain_flows(loop)$quantities  # 3 final units require 4 gross units
chain_state(specify_model(loop))$diagnostics$productivity
}
