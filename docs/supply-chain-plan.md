# Simultaneous pricing in supply chains

## Research branch implementation

Start with the [five-market beverage example](../vignettes/production-network.Rmd) or [function reference](../man/supply_chain.Rd). This branch implements the following parts of the research design.

| Component | Current scope |
|---|---|
| Network | Supply a market table or a directed acyclic igraph. A single market arc can carry many contracts. Specify one contract per distinct buyer-product, supplier-product and category combination. Consolidate duplicate contract records before construction. |
| Ownership | Assign one firm ID per product across markets using `ownerPre` or the product table. Preview named changes with [ownership_table()](../man/ownership_table.Rd) for contracts and [ownership_graph()](../man/ownership_graph.Rd) for all active products, including holdings with no direct supply link. |
| Pricing | Market-specific flat or nested Logit Bertrand and flat Logit second-score auctions, CES or Logit sourcing, common or buyer-specific posted prices, one bilateral negotiation per negotiated edge, exogenous outside quotes and explicit internal valuations. The solver screens candidates numerically. |
| Construction | Supply primitives via `specify_model()`. Use `calibrate_model()` to invert identified physical costs at observed posted prices. Use [calibrate(spec, observations)](../man/network_bargaining.Rd) with `estimate = TRUE` on the graph for two-tier flat or nested Logit Bertrand bargaining and flat Logit second-score auctions with one dedicated input per product. Partial pricing, tariffs and quotas inherit the linked model’s restrictions. Estimation for general networks remains open. |
| Paths | Apply structural edits with `chain_change()` and standard shocks with `counterfactual()`. Compose, solve and resume with the shared antitrust functions. Inspect all tiers with `chain_state()` and compare final baskets with `compare()`. |
| Quantity competition | Conditional benchmarks in `sc_cournot()` and `sc_cournot_homogeneous()`. Joint quantity deviations that change downstream requirements still require an explicit clearing and boundary rule. |
| Labor and other conduct | `sc_labor()` tests recapture and lost alternatives at supplied shares. Endogenous wages, empirical replication, coordinated conduct, nested sourcing and nested auctions remain research extensions. |

The [replication tests](../tests/testthat/test-sc-replication.R) compare 31 counterfactuals from independently calibrated baselines. Republic–Santek allocates all demand to nine pairs and uses one observed collection margin. Tempur Sealy uses the published group shares with the package example’s assumptions about retail mix, outside share, prices and margins. The comparisons target package predictions. They do not reproduce the court’s foreclosure scenarios or the paper’s remedy simulations.

The sections below record the design and acceptance criteria. The examples use hypothetical inputs. The experimental network and vector interfaces share a single two-tier calibration and equilibrium implementation. The [frozen replay](../tests/testthat/test-network-examples.R) checks 40 baselines and 54 solved steps from the previous release candidate. The [mixed-market example](../vignettes/mixed-markets.Rmd) illustrates how final markets share inputs. All three models support sourcing edits at full equilibrium without tier policy. Multi-tier estimation and rewiring under tier policy or partial pricing remain open.

## Phase 0 research assignment

Can the same model support posted input prices and bilateral bargaining in different parts of a production network while retaining the two-tier Sheu–Taragin model as a special case? Establish the economics before designing the R classes. Deliver equations, reproducible examples, calibration requirements and explicit limits on what the model can describe.

**Working location.** Use a short-lived `research/supply-chain` branch from [vertical at 08e181f](https://github.com/oligopod/vertical/tree/08e181f0338186fc4a3b632a9b2d6bfd7af9f413) for a design review. Keep notes in `docs/`, outside the package build. Keep the existing solver and historical fixtures intact. Decide on a separate repository after the first working benchmark. A separate release makes sense if the network has its own calibration, equilibrium and simulation lifecycle and uses vertical only as a benchmark. Keep the extension in vertical if it generalizes the existing solver directly.

## Economic requirements before implementation

**All strategic decisions are simultaneous.** Within each step a firm chooses its controls holding other players' decisions fixed. Procurement and market clearing can adjust mechanically. No tier anticipates another tier reoptimizing. Ordering shocks or traversing the graph confers no commitment advantage. Keep successive oligopoly and equilibrium passthrough out of this specification.

| Upstream mechanism | Decision and required economic closure |
|---|---|
| Uniform posted price | One supplier-product quote across designated buyers. Test deviations over all those sales together. |
| Buyer-specific posted price | Supplier sets a separate unilateral quote per buyer. Check joint deviations for all controls of one owner. |
| Nash bargaining | A bilateral agreement sets the transfer. Specify the disagreement bundle, fallback production and both parties' participation. A fallback payoff of zero is possible. |
| Differentiated Cournot | Supplier chooses quantities. Require an explicit nonstrategic outside source for conditional Logit and CES inversion. Record its delivered price, utility or weight, availability and tariff treatment. |
| Homogeneous Cournot | Specify responsive outside supply or a separately justified residual inverse demand. Reject fixed requirements alone or a flat import price without a boundary rule. |

See [simultaneous upstream Cournot](network-economics.md#simultaneous-upstream-cournot). The initial quantity benchmark has one buyer-category and an interior residual. Defer shared supply across buyers and simultaneous downstream deviations until their allocation and feasibility rules are specified. A downstream Cournot node does not waive the input clearing requirement.

### Rewiring and solver acceptance

1. Identify economic alternatives, contracts, price or quantity controls and failed agreement bundles separately. A contract split that leaves rights unchanged must preserve total sourcing weight, control and disagreement behavior. Supply explicit allocation rules if a choice spans contracts. Reject ambiguous mappings.
2. Rebuild the choice sets after applying the entire step. Check captive buyers, outside sources, eligibility, cost normalizations and ownership of every control. Determine which products can be produced, then trace demand back from surviving final sales. Remove inactive equations while keeping records for restoration. Keep a common price if any covered sale remains active.
3. Use the same checks after a temporary bargaining breakdown. A missing essential input disables the affected output and propagates downstream under the benchmark shutdown rule. Preserve all unrelated contracts and the original solved path. Recompute mechanical clearing without repricing by other players.
4. Evaluate residuals and curvature, then search for profitable unilateral deviations, including large increases and cuts, buyer switching ranges, boundaries and joint changes to an owner's controls. Record the best gain, trial controls and tolerance. Recheck bargaining gains and the Nash objective. Distinguish an unsupported game, a proven nonexistence result, solver failure, a rejected root, a candidate passing numerical searches and a proven equilibrium.

## Network representation

**Each node is a market. Each edge connects a specific input product to a specific output product.** A market may contain several firms, each with several products. A firm can own products in multiple markets. See the [mathematical specification](network-economics.md) for the equations.

| Record | Required information | Role |
|---|---|---|
| Market | Market ID, products, applicable demand or sourcing model and conduct | Defines the competitive setting and the order of graph traversal |
| Product | Stable product ID, market ID, owner, establishment where applicable | Carries quantities, costs and decisions |
| Edge | Edge ID, supplying product, using product, input category, contract and applicable duties | Identifies an eligible sourcing relationship and its terms |

For example, a can market contains cans A and B. A beverage market contains drinks X and Y. If the only edges are A → X, B → X and B → Y, X can source either can and Y can source only B. Both drinks compete in the same final market. Losing B → Y does not delete B → X. A required category with no surviving source triggers the specified infeasibility or shutdown rule.

Project the edges onto their endpoint markets and deduplicate market pairs **only for topological sorting**. Reject missing endpoints, duplicate edge IDs, self-loops and cycles in this projection. Preserve every product edge for quantities, substitution, bargaining and tariffs. Test the sparse example above, including a shock to B → Y alone. Check that A → Y never appears, even after a merger or path resumption. Shared prices can still transmit indirect effects.

## Construction and rewiring with igraph

Use `igraph` in Imports when the prototype is implemented. Keep the market, product, category and relationship tables as the authoritative state. Give each buyer product and category a fixed requirement, sourcing model and parameters. Store CES weights or Logit mean utilities by sourcing alternative. Edges reference the alternative, control and contract, with applicable tariff terms and active status. Use stable IDs across edits and saved paths.

Build a directed multigraph with [graph_from_data_frame()](https://r.igraph.org/reference/graph_from_data_frame.html). Supply all markets as vertices, including isolated ones. Derive the two market endpoints from the product IDs and retain both product IDs and the edge ID as attributes. Validate IDs before conversion. Use `igraph::is_dag()` before `igraph::topo_sort()`. Order costs upstream first and quantities in reverse. Build the graph once per topology change, outside the equilibrium iterations. Use the same construction and validation for an initial table import and incremental edits. Specified contract changes require deterministic edits. The randomized methods in `igraph::rewire()` serve a different purpose.

| Proposed operation | Economic change |
|---|---|
| Add a market or product | Supply its model, ownership and primitives. Include any required links in the same step. |
| Connect | Add an eligible supplier to an existing buyer product and category. Supply the new sourcing primitive or a reference share. |
| Disconnect or restore | Disable a named relationship or reactivate it with its stored terms. Preserve parallel contracts and other buyers. |
| Switch suppliers | Disconnect and connect in one step. Check feasibility after both edits. |
| Add or remove a category | Change the outer production technology explicitly. A new category needs a physical requirement, a sourcing rule and eligible inputs. |
| Exit | Deactivate the named product or market and its incident edges. Check downstream feasibility recursively. |

For example, introducing aluminum as an alternative to glass expands the material choice set. Requiring an aluminum cap in addition to glass adds a category. A vertical merger alone changes ownership. Simulating foreclosure requires a separate restriction on access.

### Network changes in R

For a fit with the corresponding products, input category and contract IDs, express entry as one row of the edge table. Here `tariff` is a proposal affecting an existing import.

```r
link <- data.frame(id = "alcoa_bottle", input = "Alcoa", output = "BottleCo",
                   category = "material", price = 2, share = .15)
access <- chain_change(connect = link, label = "Alcoa supplies BottleCo")
switch_source <- chain_change(
  disconnect = "glass_bottle", connect = link, label = "Switch suppliers"
)
with_tariff <- simulate(fit, combine_counterfactuals(access, tariff))
after_tariff <- simulate(fit, add_step(tariff, access))
```

The switch assumes at least one alternative with known primitives survives. A sole-source switch requires direct primitives and an economically valid pricing mechanism.

### Sourcing rules and validation

- Accept exactly one of `weight` or `share` for CES and `meanval` or `share` for Logit. CES shares measure spending. Logit shares measure units. Require the applicable slope or elasticity and a Logit cost normalization. Recheck nonnegative resource costs after edits unless the analyst explicitly chose a signed adjustment. See the [entry formulas](network-economics.md#changes-in-eligible-suppliers).
- By default preserve incumbent primitives. Offer an explicit reference-cost-preserving variant. Report the resulting cost change at fixed prices separately from equilibrium effects.
- Resolve reference shares once using the preceding solved state's delivered prices, before same-step shocks. Require explicit reference prices for missing quotes. An earlier tariff can therefore change the inferred entrant primitive. To compare timing with identical technology, pass the same primitive or explicit reference schedule to both paths.
- Apply the complete proposal to a copy. Rebuild active choice sets, graph ordering, input coefficients, derivatives and disagreement sets. Reject cycles, undefined primitives, unsupported conduct or a missing essential input unless an explicit shutdown rule applies. Commit the solved state only on success. Save resolved primitives and reference values with the path.
- Test two new suppliers in both orders, restoration after disconnection, a sole-source swap, a new cycle, a market left isolated, and save/reload followed by a second edit. Check unchanged links by ID. For a bargaining breakdown temporarily disable the failed contract bundle at fixed remaining quotes and discard the temporary state.

## Required from the first prototype — multiple shocks

Follow [antitrust's counterfactual API](https://github.com/oligopod/antitrust/blob/HEAD/man/counterfactual.Rd) and [resumption contract](https://github.com/oligopod/antitrust/blob/HEAD/vignettes/Architecture.Rmd). Every equilibrium uses simultaneous play. The analyst separately chooses whether policies take effect together or in stages. Each stage solves the entire affected network. A sequence of shocks does not introduce Stackelberg timing.

```r
# aluminum_import identifies an edge. can_B identifies a product.
tariff <- counterfactual(tariff = c(aluminum_import = .20), label = "Aluminum tariff")
merger <- counterfactual(ownership = c(can_B = "Cans A"), label = "Can merger")
saving <- counterfactual(costs = c(can_B = -.05), label = "Plant savings")

joint <- simulate(fit, combine_counterfactuals(tariff, merger))
staged <- simulate(fit, add_step(tariff, merger))
resumed <- simulate(staged, saving)
one_run <- simulate(fit, add_step(add_step(tariff, merger), saving))
bundle <- simulate(fit, add_step(tariff, combine_counterfactuals(merger, saving)))
```

- **One step.** Accept several fields in one counterfactual or join compatible proposals. Resolve stable IDs for markets, products, establishments, edges and contracts, validate the complete resulting graph and solve once. Reject conflicting assignments. A tariff and merger in the same step have no intermediate equilibrium. Use the gross-price tariff convention of vertical in the example.
- **Ordered steps.** Each step starts from the prior solved network. Preserve the original fit and all prior results. Retain omitted policy levels, active edges, ownership and bargaining terms. Zero removes a tariff. Proportional cost changes compound on current physical cost. An ownership change updates all relevant markets and disagreement sets. Recompute derived quantities, internal links and eligibility. No implicit recalibration.
- **Resume and branch.** Dispatch through simulate_steps with the originating fit, last result and continuation state. Extend the same prefix with alternative remedies without mutating it. Include current membership and stable identifiers in serialized state. A failed step must identify the offending step and market, leave the prefix usable and stop downstream solves.
- **Compare.** Expose both the preceding equilibrium and the fitted baseline. For each outcome Y report the merger effect after the tariff as Y(TM) − Y(T), the standalone merger effect as Y(M) − Y(0), and their difference as the interaction. Show step labels and distinguish cumulative changes. Track prices, wages, quantities, profits, consumer surplus and duties without counting intermediate transfers twice.
- **Release tests.** Require identical histories for resumed and uninterrupted runs, including after save and reload. Test zero shocks, cost compounding (two 10% cuts give 81% of starting cost), tariff removal, reordered input rows and independent remedy branches. Compare joint and staged terminal results for commuting shocks under a unique equilibrium. A merger that would create a captive input monopoly can be invalid by itself even if simultaneous entry makes the combined step feasible. Validate entry, exit, divestiture and restoration of negotiated contracts as their modules arrive. Reject unsupported fields explicitly.
- **Labor path.** Run an input-cost shock, a hospital merger and a divestiture in sequence. Check that worker options change with ownership, both geographies remain fixed and the input-cost change survives the remedy. Under unique equilibrium with all other primitives restored, the endpoint should match the cost-only case.

## 1. Define the game

- Make all pricing and negotiations simultaneous. For each deviation, list what stays fixed, what buyers can substitute and what disappears after a breakdown. Treat equilibrium responses to a policy change separately from the changes a firm anticipates when choosing a price.
- Distinguish markets, products, firms and contracts. Specify which buyers share a quote and which contracts bargain separately. Begin with one buyer per supplier product, then test common and buyer-specific quotes separately. Track common ownership globally, including nonadjacent holdings.
- Use constant physical marginal costs, fixed category requirements, CES or Logit sourcing within categories and final Logit demand with an outside good. Allow multiple final markets, shared inputs and products used for both consumption and production. Specify units and market sizes. A node has a sourcing or demand system and a conduct rule. List which combinations have valid objectives.
- Allow arbitrarily small independent suppliers. Check actual alternatives for each buyer before and after ownership changes. Flag a captive posted-price monopolist with fixed requirements and no other demand response. Do not mechanically reject exclusive negotiated links, impose a share floor or treat two firms as an existence proof.

## 2. Derive the equations

1. Compute delivered costs and conditional input requirements, then final and intermediate quantities in reverse graph order. Derive the full price Jacobian, including input substitution and demand from every outgoing branch. Verify units and physical flow balance.
2. Write profits by ultimate owner. Derive each price condition by differentiating that owner's total profit. Specify whether an integrated buyer can direct sourcing at opportunity cost. Demonstrate that purely accounting transfers cancel. Distinguish real duties from payments within a firm. Identify terms responsible for eliminating double margins, recapture and raising rivals' costs. Show cases where each vanishes.
3. For a negotiated link, remove the agreement and recompute feasible sourcing, production and consumer choice at fixed remaining prices. State whether removal deletes a final product or allows replacement. Derive both parties' portfolio gains and their derivatives. Check participation and boundary solutions. A change in the negotiated price can change sourcing, so the simple fixed-quantity bargaining formula needs separate justification.
4. Specify a single joint residual system. Show why the graph traversal evaluates this system at given prices. Use local curvature, unilateral deviations, bargaining optimality and multiple starting values to evaluate candidate roots. Report nonexistence only with an argument. Leave sequential games and passthrough methods for later.

**Tariff convention.** The equations use net receipt $w$ and gross payment $g=(1+t)w+u$, where $u$ is a specific duty. [vertical](https://github.com/oligopod/vertical/blob/08e181f0338186fc4a3b632a9b2d6bfd7af9f413/docs/vertical-trade-policy.md) uses gross payment $g$ and receipt $(1-r)g$. For $u=0$, use $r=t/(1+t)$. A 25% charge on net receipts equals 20% of gross payments. Test prices, revenue and owner profits under both conventions. Keep specific duties separate.

## 3. Establish what the data identify

For each component, list observables, normalizations, parameters supplied by the analyst, parameters recovered and tests of consistency. Report underidentification explicitly.

| Component | Evidence to require |
|---|---|
| Final Logit | Prices, shares including outside share and scale of demand. Identify price sensitivity from independent variation or valid margin restrictions, or supply it. |
| Technology | Physical bills of materials or category expenditures, delivered prices and output. Explain the normalization of each composite and residual value-added cost. |
| CES | Conditional expenditure shares identify relative weights given prices and elasticity. Establish when margins identify elasticity under the actual ownership and tariff assumptions. |
| Logit sourcing | Conditional unit shares recover relative utility at a supplied slope. Anchor the inclusive cost separately. |
| Upstream Cournot | Verify outside-source availability, delivered price, residual share, tariff exposure and invertibility. For homogeneous inputs identify the residual schedule and boundary rules. |
| Bargaining | Identify disagreement allocations and portfolio margins. Derive which bargaining weights or costs remain free and what pooling assumes. |
| Network | Demonstrate rank or constructive recovery on a small fixture. Show observationally equivalent parameter sets when recovery fails. Separate recursive accounting from joint inversion. |

## 4. Build falsifiable benchmarks

| Market | Required comparison |
|---|---|
| One final market | Match an independent Logit merger calculation. Later compare supported models with antitrust, trade and coordination. |
| Two posted-price suppliers | Hold composite output at one. Match analytical CES markups, including dominant-firm cases below. |
| CES supplier removal | With elasticity 1.8 and three independent symmetric suppliers of cost one, recover price 6. Remove one and prove nonexistence using the [one-buyer CES test](network-economics.md#a-sharp-ces-test-for-rewiring). |
| Uniform quotes | Reject both [Logit counterexamples](network-economics.md#a-simultaneous-common-price-game-without-a-finite-pure-equilibrium) using a price cut of 6 and a rise from 3 to 12 respectively. Reject an unrestricted common quote with any fixed positive captive demand in the independent benchmark. |
| Cournot | Recover delivered and net prices from Logit and CES quantities. Check derivatives, duties, tiny residuals, and removal and restoration of the outside source. Reject a singular specification without changing timing. Test a homogeneous residual schedule separately. |
| Contract split | Preserve quantities, prices, costs, profits and disagreement payoffs when only administrative records change. Contrast with genuine variety entry. |
| Inactive market | Remove an intermediate product's last outlet. Verify zero input flows and no orphan equations. Restore the outlet and compare a resumed path with an uninterrupted run. |
| Rewiring | Recover requested shares, compare cost normalizations and check sourcing derivatives for CES and Logit. Verify that an inactive edge has zero flow. |
| Two-tier linked bargaining | Reproduce [vertical's independent fixture](https://github.com/oligopod/vertical/blob/08e181f0338186fc4a3b632a9b2d6bfd7af9f413/tests/testthat/test-independent-bargaining.R), including its 10% cost shock. Then add integration and a tariff separately. Match disagreement, timing, transfer and ownership conventions. |
| Three tiers | Compare independent ownership, adjacent integration and skip-tier integration. Include the case where substitution at the middle tier is impossible. |
| Branching and convergence | Shock one branch. Derive a zero spillover under proportional scaling and a nonzero effect with heterogeneous buyers or ownership. Check shared inputs are counted once. |
| Mixed conduct | Combine posted and negotiated links. Check that quantities and disagreement profits are recomputed consistently. |

**Tiny-fringe check.** Set both prices to one and CES weights to expenditure shares. For independent single-product suppliers set $c_i=1-1/[\sigma(1-s_i)]$. With shares 99/1 and elasticity 200, costs are 0.5 and 0.9949495. With 99.9/0.1 and elasticity 2,000, costs are 0.5 and 0.9994995. For each firm, a grid of 20,001 deviations from 0.9 to 1.1 with the other price fixed yielded no profit improvement. This is a local numerical check. At 99% and elasticity 5, the implied dominant cost is −19, which rejects that calibration under positive costs. It says nothing about existence at other shares.

Compare analytic derivatives with centered differences at several step sizes, scale residuals by economic units and report tolerances. Permute products and graph order. Check null shocks and the cancellation of intermediate purchases against sales. Document unresolved cases before broadening coverage.

## 5. Implementation decision

Begin with single-buyer posted CES and Logit inputs, Logit retail demand and a separate linked bargaining benchmark. Verify the outside-source Cournot inversions independently. Gate shared quotes, mixed bargaining and quantity games on explicit controls, feasible deviations and the rejection tests above. Require independent review of the equations and counterexamples before merging any solver. Add a mixed example before generalizing to arbitrary graphs. Evaluate a StructuralFit subclass with composed nodes and explicit checks for supported conduct. Reuse the existing counterfactual path interface. Defer new infrastructure, dependency changes and changes to vertical's public API.

The eventual beverage application should compare intermediate conduct, cross-branch spillovers, adjacent versus skip-tier integration, and the interaction between an aluminum tariff and a domestic can merger. Measure the interaction as the merger effect with the tariff minus the merger effect without it. Resolve whether the three final labels denote competing products in one market or distinct markets before calibration. Clearly label illustrative parameters. Add coordinated conduct, auctions and nested sourcing only after specifying their objectives and data requirements.

## 6. Labor and product markets as an early acceptance test

Use Figure 1 in [monopsony_chain](https://github.com/luciu5/monopsony_chain/blob/7e3d76d0038787b6a85cc93dec4601cbc57add45/replication/output/figures/Configurations6-30-25.png) and the [simulation equations](https://github.com/luciu5/monopsony_chain/blob/7e3d76d0038787b6a85cc93dec4601cbc57add45/replication/code/simulations/runmerger.R#L897-L1002) as an early test of the graph design. These are three configurations of the same game. The fourth row is an added control.

| Merging establishments | Labor market IDs | Output market IDs | Direct effect of common ownership at fixed prices, wages and shares |
|---|---|---|---|
| Overlap in both, hospitals | L1, L1 | P1, P1 | Worker loses a job alternative and employer recaptures product sales |
| Labor only, hospitals | L1, L1 | P1, P2 | Worker loses a job alternative across product markets |
| Product only, Colombian manufacturing | L1, L2 | P1, P1 | Employer recaptures product sales across labor markets |
| Neither | L1, L2 | P1, P2 | Neither channel. Expect zero change with independent markets, unchanged costs and no other links. |

**Representation.** Give each establishment a distinct labor service and output product. For establishments A and B, record labor service A → output A and labor service B → output B. Assign the two services and the two outputs to the market nodes in the table. The four rows yield, respectively, one market pair with two edges, a branch, a convergence and two disconnected pairs. Worker mobility and consumer substitution occur within their respective markets. Neither creates a supply edge. A merger changes the output owner map while preserving both market assignments and the two contracts. A common labor market can contain distinct worker groups and wages.

**Behavior.** Add a wage bargaining rule alongside the supplier bargaining rule. Recover employment from output in physical units, then divide by the appropriate labor market size. Hold product and labor market sizes fixed in the benchmark. Calculate customer diversion only within the product market. For workers, mask out jobs outside the labor market and jobs under common control. Preserve the replication's original denominator when masking, displacement adjustment and separate outside wage. Do not silently renormalize surviving jobs. In the baseline a failed agreement stops production at that establishment. Treat replacement workers as a separate scenario. Solve wage and product pricing conditions jointly, updating employment shares. Keep workers' earnings, employment, firm profits and consumer surplus separate.

**Small test before replication.** Suppose the focal firm's product share is 0.20, its partner's is 0.30 where they overlap, and the partner's unit margin is 4. Product recapture per lost unit is 0.30 × 4 / 0.80 = 1.50. At labor shares 0.25 and 0.15, partner wage 20 and a retained probability of 0.88, the removed contribution to the worker's fallback is 0.88 × 0.15 × 20 / 0.75 = 3.52 per worker. Toggle the two market IDs independently. The two terms should be (1.50, 3.52), (0, 3.52), (1.50, 0) and (0, 0) in table order. These are terms in disagreement payoffs. Changes in equilibrium wages and prices require a solve and can propagate across both sides.

Run these synthetic cases before the beverage application. Compare diversion matrices, gains from trade, price and wage residuals at common trial values before comparing solved prices, wages, employment and quantities against the replication. Use the Colombian replication and synthetic hospital markets for portable tests. Keep restricted hospital inputs out of the package.
