# Simultaneous pricing benchmarks

Run [the benchmark](../ci/benchmark-networks.R) against each installed
revision in its own R session. The output path must be new.

```sh
Rscript ci/benchmark-networks.R main.csv 2 4 15 71 402
VERTICAL_LARGE_SOLVE=true Rscript ci/benchmark-networks.R candidate.csv 2 4 15 71 402
```

Use the first command with vertical 0.3.1.9019 (dd58e95) and the second
with 0.3.1.9020. The [recorded runs](../artifacts/production-networks.csv)
used R 4.5.0 on Linux, antitrust 1.0.1.9020 and seed 201. Each market has
three independent single-product firms. The directed tree converges to a
single retail market. Suppliers post common prices, buyers use CES inputs
and consumers have Logit demand. The generator supplies nearly stationary
starting prices. The shock raises the cost of one upstream product by 5%.

## Elapsed seconds per baseline and shock

| Markets | Products | Main Newton | New Newton | Broyden | BB | Fixed point |
|---:|---:|---:|---:|---:|---:|---:|
| 15 | 45 | 10.70 | 2.01 | 1.18 | 0.77 | 0.71 |
| 71 | 213 | — | — | — | 3.93 | 4.13 |
| 402 | 1,206 | — | — | — | 26.53 | 29.17 |

Dashes indicate unmeasured combinations. Timings include preparation of
the game, solving both states, deviation checks and storing full results.
They exclude initial synthetic data generation (3.10 seconds at 402 markets).
These are individual runs on a shared machine. Use repeated runs on the
intended deployment hardware before choosing a default. Newton remains
the default. To try spectral iteration use `specify_model(network, solver = "BB")`.

The largest system had 3,609 edges and 1,206 strategic variables. BB used
18 residual calls across both states and reached a maximum normalized
residual of 2.57e-8 or less. The largest absolute difference from fixed
point across prices, quantities, flows, profits and surplus was 5.95e-6
or less. The CSV compares small runs with Newton and large runs with BB.
A zero gap for a reference solver is by construction. The solver checks
do not establish uniqueness.

## Interpreting memory and scaling

Residual rows time a single evaluation averaged over 10 repetitions (3 for
402 markets). At 402 markets the elapsed time fell from 1.364 to 0.231
seconds. Peak R vector heap during that loop fell from 414.4 to 26.2 MB.
This metric includes resident R vectors and excludes native allocations.
The full BB exercise peaked at 167.5 MB of R vector heap. Each solver runs
in the same session and retained objects can affect later peaks.

The iteration carries only locally relevant derivatives. Full fits still
materialize quantity and flow Jacobians. Dense overlap can increase support
sizes. A change in costs or live-link tariffs reuses indices and previously
solved quotes. Structural changes rebuild the layout. Single-product owners
with one price can often evaluate a deviation from their own choice sets.
Common ownership, dual use, bargaining and sales to auctions may require
whole-network evaluations. Bargaining also needs disagreement graphs.

This exercise measures an acyclic, sparsely linked partial equilibrium.
It does not use national accounts data. Ten products per market, dense
cross-sourcing and joint ownership warrant separate benchmarks. See the
[proposal for circular networks](production-networks.md) for the economic
conditions needed to extend the graph.
