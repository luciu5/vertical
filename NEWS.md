# vertical 0.3.1.9025

- Large circular networks share equivalent CES and Logit sourcing
  calculations. Contract lookups use row indices and deviation checks
  reuse identical price grids.
- Compiled routines accumulate invoice revenues and derivatives. Installing
  from source now requires a C compiler.
- General networks track prior and specified prices across shocks. After a
  failed warm start the solver retries from the specified prices and checks
  the solution again. Set `warm_start = FALSE` in `specify_model()` for
  cold starts. Inspect `chain_state(result)$diagnostics$start` for the
  starting point that produced the reported equilibrium.

# vertical 0.3.1.9024

- Circular pricing now accumulates product derivatives directly, reuses
  identical sourcing choices and shares a factorization across deviations.
  Compatible markets clear in aggregate while retaining product-level flows.

- `fake_economy()` now takes a named input-output matrix, including sparse
  matrices, and keeps all positive inputs by default. Industry datasets
  and their readers have moved out of the package.

# vertical 0.3.1.9023

- Speed up strategic deviation checks in certified circular networks.
  The solver eliminates unchanged production equations for each owner
  while allowing all quantities to respond. Prices are still chosen
  simultaneously. Auction networks retain full deviation checks.

# vertical 0.3.1.9022

- Introduce synthetic industry networks based on input-output accounts.
- `chain_flows()` now skips strategic price derivatives for fixed-price
  production accounting.

# vertical 0.3.1.9021

- Opt into circular production with `supply_chain(..., circular = TRUE)`.
  Check flows at the supplied prices with `chain_flows()`. Strategic solves
  require productivity throughout price deviations and disagreements.
- Allow shared quotes to affect downstream auction demand when screening
  captive buyers. Account for return flows when testing deviations.

# vertical 0.3.1.9020

- General network solves propagate derivatives over affected controls and
  reuse graph indices after cost and tariff shocks. Single-product firms
  with one posted price can often check deviations locally.
- Use `solver` in `specify_model()` to compare Newton (default), Broyden,
  BBsolve and damped fixed-point iteration for simultaneous pricing.

# vertical 0.3.1.9019

- Build multi-market supply networks with `supply_chain()` or `fake_network()`.
  Change suppliers, ownership or costs across successive shocks. Existing
  two-tier calls continue to work. See the getting-started vignette.

# vertical 0.3.1.9018

- Use `pre` to select the state before a counterfactual (`TRUE`) or its
  outcome (`FALSE`). The argument name has changed. Defaults are unchanged.

# vertical 0.3.1.9017

- Read joint equilibrium outcomes by market or contract after sourcing changes.
  Track prices across steps, check equilibrium conditions and examine market
  concentration, substitution and ownership changes.

# vertical 0.3.1.9016

- Generate supply networks from igraph DAGs with `fake_network()`.
  Set firm counts by market, product counts by firm and common ownership
  across markets. Print the design to inspect counts before solving it.

# vertical 0.3.1.9015

- Choose Logit or nested Logit Bertrand pricing and flat Logit second-score
  auctions by market. Mix these markets in a single DAG and set a common
  pricing rule for input suppliers when appropriate.
- Rewire full-chain calibrated networks for all three models, including
  after exits. Partial pricing and tier policy retain fixed sourcing.

# vertical 0.3.1.9014

- Preview ownership changes from the last solved state of a supply-chain
  result or path with `ownership_table()` and `ownership_graph()`.
- Show how to choose viable sourcing alternatives, sequence shocks and
  inspect prices, flows and diagnostics at each step.

# vertical 0.3.1.9013

- Accept directed acyclic igraph market networks and global owner vectors
  in `supply_chain()`. Keep contracts keyed by product and edge ID.
- Preview integration and separation with `ownership_table()` and inspect
  firm holdings across markets with `ownership_graph()`.

# vertical 0.3.1.9012

- Calibrate two-tier DAGs with nested Logit or second-score auctions.
  Add partial pricing, consolidated retail incentives, supplier margin
  identification, tariffs, quotas and linked exits.
- Share the two-tier equations between graph and vector inputs. Apply
  shocks in edge order, report both tiers, update observations and resume
  a path without refitting. Compare against frozen results from 0.3.1.9011.

# vertical 0.3.1.9011

- Build a bargaining network with `supply_chain(..., estimate = TRUE)`
  and pass edge observations to `calibrate()` or `calibrate_model()`.
  Preserve market IDs, product IDs, ownership, size and sourcing technology.

# vertical 0.3.1.9010

- Calibrate two-tier Logit bargaining networks from observed shares and margins.
  Allow final markets with no outside good via `outside = FALSE`.
- Reproduce Republic–Santek and the three Tempur Sealy scenarios directly
  from the example inputs. Check 31 counterfactuals against the linked model.

# vertical 0.3.1.9009

- Add an experimental production network with market nodes, product-level
  sourcing and simultaneous posted prices and bilateral agreements.
- Support edits to suppliers, technology and ownership along resumable
  counterfactual paths. Add conditional Cournot and labor benchmarks.

# vertical 0.3.1.9008

- Retain estimated contract pools across changes in integration. Identify
  unsupported new negotiations before solving. Report calibration gains,
  bounds and recovered margins in the fit summary.
- Check second-score bargaining per win so that tiny probabilities cannot
  conceal large transfer errors. Refine poorly resolved pool weights at
  the fitted demand parameters using the same least-squares objective.
- Preserve small outside shares in flat and nested demand inversion.

# vertical 0.3.1.9007

- Add `retailer_objective = "consolidated"` for retailer-only Bertrand
  pricing at fixed wholesale terms. The default remains divisional pricing.
  Trade-policy and auction models do not support this option.

# vertical 0.3.1.9006

- Opt into local identification of missing supplier margins in Bertrand
  calibration with `supplier_missing = "identify"`. The default remains
  rejection. Inspect the scaled residuals and rank in `fit@diagnostics$sparse`.

# vertical 0.3.1.9005

- Require finite margins for negotiated suppliers and check every computed
  calibration residual. Missing internal transfers still have zero markup.
- Explain fixed internal transfers in retailer-only pricing and warn when
  they create a nonzero upstream markup on an active integrated link.

# vertical 0.3.1.9004

- Add Tempur Sealy and Mattress Firm case data and an example measuring the wholesale price paid by a rival retailer.

# vertical 0.3.1.9003

- Add a Republic/Santek waste collection and disposal example.

# vertical 0.3.1.9002

- Validate costs consistently across ordinary and policy paths and share the trade interoperability check.

# vertical 0.3.1.9001

- Add `compare()` for final predictions and within-model counterfactual changes.

# vertical 0.3.1

- Preview and verify ownership at each tier with `ownership_table()`.
- Compare supplier, retailer and joint divestitures in the new divestitures guide.

# vertical 0.3.0

- Report tier and policy capabilities and check stored supply-chain paths stage by stage.
- Re-export `calibrate_model()` and `specify_model()` for specification-based dispatch. Saved update calls use `vertical::calibrate()`.

- Re-export `tariff_rate()` and `combine_counterfactuals()` from antitrust. Policy rates remain fractions of buyer prices.
- Report fitted second-score downstream cost shocks in currency per unit in product summaries.
- Reject unused calibration arguments, empirical diversion matrices and unsupported solver or maximum checks.
- Use `priceStart = list(up = ..., down = ...)` for merger and policy simulations.
- Try alternative nesting scales when the initial Jacobian lacks rank and report local identification diagnostics.

- Second-score auctions now require `chain_level = "full"`. Earlier ordinary
  simulations silently solved both tiers for partial-chain requests.
- Bertrand pricing now stops with solver diagnostics when no candidate
  satisfies the residual checks.
- Speed up full-chain Bertrand pricing and calibration with direct equations,
  precomputed demand terms and one solve for unchanged full-chain baselines.
- Treat a missing upstream margin on an internal transfer as zero in calibration.
- Preserve merger type, components and parties on single-step counterfactuals.
- Correct promoted cost reporting and partial-chain policy stationarity checks.
  Ordinary and policy simulations share the same path and resume workflow.

- Correct tier price indices with common physical baskets and distinguish fixed-share HHI changes from equilibrium comparisons.
- Align auction quantities, revenues, HHI and margin diagnostics with vertical winning probabilities and proportional inputs.
- Nested Bertrand now calibrates one common scale by default. Use
  `nest_constraint = FALSE` for separate scales or supply `sigma` as a scalar
  or named vector. Reproduce the previous assumption with `sigma = 0.1`.
  Insufficient retail markup variation now triggers an identification error.
- Reject incomplete nest labels and correct nested share inversion, bargaining calibration and market elasticity.
- Check stored bargaining, pricing and quota conditions with checkEquilibrium() from antitrust 1.0.1.
- Compare alternative supplier margins and tariff incidence in the guides. Remove the unused trade suggestion.
- Add neutral policy-fit conversion, upstream/downstream tariffs and constrained quotas with independent Nash and KKT validation.
- Preserve policy state, originating quota capacities and cumulative costs across sequential and resumed simulations.
- Correct policy-auction concentration reporting using physical winner shares.
- Downstream second-score tariffs and finite second-score quotas remain explicitly unsupported pending an allocation derivation.

# vertical 0.2.0

- Added neutral `VerticalTradeFit` promotion and tier-specific trade
  counterfactuals with physical net seller receipts, portfolio bargaining and
  capacity KKT diagnostics. Policies and cumulative costs persist through
  sequential simulation and resume.
- Added independent net-profit, bargaining and quota economic tests. Full-chain
  Bertrand supports finite quotas; second-score auctions support upstream
  tariffs and reject unimplemented downstream-tax or quota allocation.

- Added inactive-product subset solving for Bertrand, nested Logit, and
  second-score vertical models, with strict logical-mask validation and
  full-length equilibrium outputs.
- Added first-class hybrid merger classification for simultaneous horizontal
  and vertical ownership changes.
- Added `merger_type()` and tier-specific HHI reporting for hybrid mergers.
- Added a residual-checked second-score solver fallback for hybrid ownership
  structures.

* Counterfactual linked-product exits now remove both tiers, persist through
  ordinary and policy sequences/resumes, preserve originating quota anchors,
  and clear exited capacity rents. Promoted pre-state outputs retain the
  preceding active market without recalibration.
