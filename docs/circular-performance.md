# Circular production benchmark

[Script](../ci/benchmark-circular.R) · [Recorded results](../artifacts/circular-benchmarks.csv)

## Checked strategic solves in 0.3.1.9023

[Ring results](../artifacts/circular-solves.csv) · [Derivation](production-networks.md#reducing-the-unilateral-deviation-problem)

BBsolve still solves all prices simultaneously. After each solve the
package tests individual and joint price changes by each owner. It now
eliminates unchanged equations once per owner while retaining the effects
of every return path. Auction games and numerically sensitive cases retain
the full calculation. All timings below include the economic checks and
exclude network generation. They are single runs on a shared Linux host.

| Ring markets | Products | Controls | Baseline (s) | 5% cost shock (s) | Combined (s) |
|---:|---:|---:|---:|---:|---:|
| 4 | 8 | 16 | 0.21 | 0.39 | 0.60 |
| 15 | 30 | 60 | 0.54 | 0.65 | 1.18 |
| 71 | 142 | 284 | 2.20 | 2.84 | 5.05 |
| 402 | 804 | 1,608 | 16.65 | 36.21 | 52.85 |

The 15-market baseline and shock took 23.11 seconds with the original
checks in 0.3.1.9021, about 19.5 times as long. The 402-market starting
prices are nearly stationary, with only two residual calls for the baseline
and 27 after the shock. The earlier study omitted checked solves above 15
markets, so there is no measured 402-market speedup.

In fresh sessions, comparing 0.3.1.9022 with 0.3.1.9023 on both the 4-
and 15-market rings gave identical prices, quantities, flows, profits,
consumer surplus and equilibrium residuals in both states. Including
curvatures and gains, the largest absolute gap across 798 numbers was
below 2.1e-12.

Run with the installed package and a fresh output file.

```sh
export OPENBLAS_NUM_THREADS=1
VERTICAL_LARGE_SOLVE=true Rscript --vanilla ci/benchmark-circular.R solves.csv 4 15 71 402
```

## Original timings in 0.3.1.9021 and 0.3.1.9022

| Markets | Products | Build | Conditional 9021 | Conditional 9022 | Residual 9021 | Baseline BB 9021 | Cost shock BB 9021 |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 4 | 8 | 0.010 | 0.019 | 0.024 | 0.0064 | 2.04 | 2.29 |
| 15 | 30 | 0.015 | 0.038 | 0.056 | 0.0110 | 11.19 | 11.92 |
| 71 | 142 | 0.057 | 0.146 | 0.109 | 0.0438 | — | — |
| 402 | 804 | 0.312 | 3.163 | 0.603 | 1.0145 | — | — |

The 402-market conditional calculation ran about 5.2 times faster and
peak R vector heap fell from 224.5 to 34.5 MB after removing derivative
work from `chain_flows()`. The smaller timings vary by hundredths of a
second. These are single runs on a shared Linux host. Dashes indicate
unmeasured solves. The results do not establish a speedup for strategic
equilibrium. The largest absolute normalized residual after a checked
solve was below 2.4e-8.

## Design

Each market has two independent, single-product firms and one unit of
final demand per product at the starting prices. Both products supply both
firms in the next market. The last market supplies the first, so all
products belong to one strongly connected component. Each seller chooses
a retail price and one common wholesale quote. A ring with n markets has
2n products, 4n contracts and 4n strategic controls.

Demand is Logit with an outside option, market size 3, unit price slope
and product utility intercepts of 2.5. The CES input category has elasticity
4, equal weights, and a requirement of 0.15. At the initial quote of 2,
retail price of 2.5 and physical cost of 0.7, each product needs 0.075 units
of each supplier. The script verifies gross output of 1/0.85 per product
and flow of 0.075/0.85 per link. It also requires a uniform productivity
certificate. The shock raises one firm's physical marginal cost by 5%.
The topology is synthetic and isolates the effect of a single large cycle.
It does not reproduce observed US industry relationships.

## Reading the measurements

Build measures construction of the input tables and network. Conditional
measures the public `chain_flows()` call at supplied prices. Prepare measures
the separate creation of an equilibrium game. Residual measures one
simultaneous evaluation after preparation, averaged over the recorded
repetitions. The BB baseline includes preparation and economic checks.
The shock starts from the solved baseline and repeats the checks. Each
timing stands alone. Adding conditional, preparation and residual times
to the baseline would double count work.

The starting points are very close to equilibrium. On the 15-market
example BB made just two residual calls in the baseline. The deviation
checks still had to evaluate at least 900 full-network trial profiles.
With two controls per firm the current checks make four curvature probes,
at least 18 grid probes and eight joint probes per firm. This grows to at
least 24,120 trial profiles for the 402-market example before refining
local maxima. `solver_calls` excludes those checks. The original benchmark omitted large strategic solves. The updated checks
above evaluate the same profiles using smaller systems.

## Reproduction

Use the script in this branch with the two installed versions of vertical.
The original run used R 4.5.0, Matrix 1.7.3, igraph 2.1.4 and BB 2026.1.0.
The first version is 0.3.1.9021 at ed44fc4 and the second is 0.3.1.9022.
Use separate fresh output paths. The recorded CSV appends the second
run's data rows to the first file.

```sh
export OPENBLAS_NUM_THREADS=1
R_LIBS=/path/to/9021 Rscript --vanilla ci/benchmark-circular.R original.csv
VERTICAL_FLOWS_ONLY=true R_LIBS=/path/to/9022 Rscript --vanilla ci/benchmark-circular.R flows.csv
```

The script warms up Matrix before timing. Peak vector heap is the maximum
Vcells usage reported by R's garbage collector in each phase, including
resident objects. Measure process memory separately for deployment.
