# Vertical refactor benchmarks · 15 December 2026

Across nine full-chain Bertrand markets, the median speedup was **3.87× for an equilibrium solve** and **6.67× for one evaluation of the price equations**. At 100 products, Logit equilibrium time fell from 1,083 to 157 ms and nested Logit from 3,166 to 816 ms. All 45 comparisons of economic outcomes passed with a common solver tolerance of `1e-10`.

## Results by market

Each cell shows **before → after** in median milliseconds. The four-product case uses the historical fixture. The synthetic markets have a 65% inside share and distinct suppliers and retailers. Nested Logit groups consecutive products in sets of up to three.

| Market | Calibration | Equilibrium | Upstream merger | Hybrid merger | 2% upstream tariff | One evaluation |
|:---|---:|---:|---:|---:|---:|---:|
| Logit 4 | 26 → 17 | 10 → 3 | 10 → 6 | 11 → 5 | 8 → 6 | 0.46 → 0.08 |
| Logit 10 | 11 → 16 | 13 → 4 | 14 → 7 | 15 → 6 | 10 → 8 | 0.48 → 0.06 |
| Nested 10 | 122 → 101 | 42 → 19 | 41 → 12 | 41 → 12 | 19 → 6 | 0.6 → 0.12 |
| Logit 25 | 13 → 11 | 35 → 5 | 36 → 7 | 37 → 7 | 25 → 7 | 0.6 → 0.06 |
| Nested 25 | 15 → 16 | 116 → 30 | 116 → 39 | 133 → 45 | 41 → 22 | 0.76 → 0.28 |
| Logit 50 | 17 → 17 | 133 → 18 | 155 → 18 | 144 → 21 | 67 → 28 | 1.2 → 0.18 |
| Nested 50 | 20 → 24 | 439 → 148 | 499 → 154 | 433 → 167 | 108 → 54 | 1.36 → 0.26 |
| Logit 100 | 180 → 40 | 1083 → 157 | 1170 → 84 | 1015 → 189 | 242 → 99 | 6.38 → 0.24 |
| Nested 100 | 45 → 38 | 3166 → 816 | 3298 → 747 | 3208 → 753 | 591 → 166 | 7.6 → 0.82 |

Equilibrium calls `calcPrices()` on the upstream merger result. The three scenario columns each measure a separate `simulate()` call on a calibrated fit. The final column times the actual price equations supplied to the solver at its starting point.

## Speed and allocation

Each market has equal weight. Speedup divides the earlier time by the later time. The allocation column gives the median percentage reduction in bytes recorded by `Rprofmem()` in a separate profiling call. These are cumulative R allocations, which can differ from peak memory use.

| Workload | Median speedup | Range | Median reduction in allocated bytes |
|:---|---:|---:|---:|
| Calibration | 1.18× | 0.69–4.50× | 49.9% |
| Equilibrium | 3.87× | 2.21–7.39× | 72.6% |
| Upstream merger | 3.42× | 1.67–13.93× | 65.1% |
| Hybrid merger | 3.42× | 2.20–6.86× | 66.0% |
| Tariff | 2.39× | 1.25–3.57× | 48.4% |
| One evaluation | 6.67× | 2.71–26.58× | 77.0% |

Calibration took 1–5 ms longer for Logit with 10 products and nested Logit with 25 and 50. Logit with 50 products tied at 17 ms. The four-product tariff simulation was the only workload with higher recorded allocations, up 384 bytes.

**What changed in the solver.** One objective evaluation went from four calls to `solve.default()` for Logit and three for nested Logit to zero in every market. Each complete equilibrium solve still made three calls to verify implied margins. At 100 products, the nested solver made more objective evaluations (605 → 806), yet its linear solves fell from 1,815 to three.

The [complete comparison CSV](2026-12-15-refactor-benchmarks.csv) includes all 54 workloads. Evaluation counts track optimizer and nonlinear solver callbacks. A standalone objective call bypasses those callbacks and has no economic state to compare, so its evaluation count is zero and its parity field is `NA`.

## Numerical agreement

The [comparison script](../ci/compare-benchmarks.R) uses R's `all.equal()` with tolerance `1e-7` and ignores attributes. It compares demand parameters, bargaining weights, costs, margins, prices, shares, producer surplus and, for scenarios, compensating variation (CV). The largest absolute price difference was 1.57e-9. The largest absolute CV difference was 1.30e-7 and passed because `all.equal()` compared it relative to the baseline CV.

Both revisions passed all 7,480 stationarity and 748 participation checks. The maximum scaled stationarity residual fell from 1.05e-10 to 2.22e-11. The CSV reports the later revision's diagnostics.

**Default solver settings.** With `control.equ$tol` left at its default (about 1.49e-8), both revisions again passed every equilibrium check. The same comparison passed 40 of 45 workloads. Only CV exceeded the comparison tolerance, in the following cases.

| Market | Workload | Absolute CV difference | Relative CV difference |
|:---|:---|---:|---:|
| Logit 25 | Equilibrium and upstream merger | 7.24e-8 | 1.07e-7 |
| Nested 25 | Hybrid merger | 5.07e-7 | 4.86e-7 |
| Nested 50 | Hybrid merger | 1.22e-7 | 2.51e-7 |
| Nested 100 | Hybrid merger | 4.33e-8 | 1.87e-7 |

Replaying the timed workloads without timing or profiling reproduced every saved economic state exactly. Both revisions warned about negative downstream costs for the first two products in the historical fixture. Only the earlier revision also reported small solver steps (`nleqslv` code 2) in the four- and ten-product Logit markets.

## Reproduction

- Vertical 0.3.0 before `148f39aa4aefc993e8726ba90f3fd4bdc0321177` and after `2726913600ab2bb5582444c32ed0af6029aef4c6`.
- Shared antitrust 1.0.1 at `cd1055b0661ab8a38aa661d27d15e7d5de433506`, BB 2026.1.0, nleqslv 3.3.7, MASS 7.3-66 and SQUAREM 2026.1.
- R 4.6.2, Ubuntu 22.04.5 on WSL2, Intel Core i7-10750H, 12 logical CPUs, 7.7 GiB guest RAM and system BLAS 3.10.0.

The [benchmark](../ci/benchmark.R) warms up each task once, then records nine elapsed times. Each standalone evaluation time averages 50 calls. The two versions ran sequentially in fresh sessions on a shared host. Small differences can reflect timing noise. These markets cover ordinary Bertrand pricing and a tariff scenario. Auctions, binding quotas and partial chains remain unmeasured.

Run in Bash from the Vertical repository with the antitrust checkout at `../antitrust` and the R dependencies installed. The second pass uses one repetition for numerical comparison only.

```bash
set -eo pipefail
work=$(mktemp -d)
export TZ=UTC OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1
export R_LIBS="$work/common"
install_revision() {
  mkdir -p "$work/src/$3" "$work/$3"
  git -C "$1" archive "$2" | tar -x -C "$work/src/$3"
  R CMD INSTALL -l "$work/$3" "$work/src/$3"
}
install_revision ../antitrust cd1055b common
install_revision . 148f39a before
install_revision . 2726913 after
cd "$work/src/after"
export VERTICAL_SIZES=10,25,50,100 VERTICAL_REPS=9 VERTICAL_TOL=1e-10
for run in timed default; do
  if [ "$run" = default ]; then
    unset VERTICAL_TOL
    export VERTICAL_REPS=1
  fi
  for rev in before after; do
    R_LIBS="$work/$rev:$work/common" Rscript --vanilla ci/benchmark.R "$work/$run-$rev.rds"
  done
  Rscript --vanilla ci/compare-benchmarks.R "$work/$run-before.rds" \
    "$work/$run-after.rds" > "$work/$run.csv"
done
echo "$work"
```
