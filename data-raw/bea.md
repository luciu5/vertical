# BEA production network inputs

Run `Rscript data-raw/bea.R` from the package root to regenerate the three
files in `inst/extdata`. The script checks the six input files against the
pinned revision. Set `BEA_CACHE` to a directory containing those inputs
to repeat the build offline. Package users need no download or API key.

## Provenance

These fixtures derive from the U.S. Bureau of Economic Analysis
[2017 input-output accounts](https://www.bea.gov/industry/input-output-accounts-data).
They use the [make](https://www.bea.gov/help/glossary/make-table) and
[use](https://www.bea.gov/help/glossary/use-table) tables **after redefinitions**
in producers' prices and the 2017 industry code lists. The U.S. Environmental
Protection Agency distributes machine-readable copies in
[USEPA/useeior](https://github.com/USEPA/useeior/tree/083e41eb53073574b3fde2fe98a3f729dc8fafc8/data).
Its [metadata](https://github.com/USEPA/useeior/tree/083e41eb53073574b3fde2fe98a3f729dc8fafc8/inst/extdata/metadata)
identify BEA as author, the AllTablesIO archive as source, and the
respective retrieval dates of May 26, 2024 for detail tables and industry
lists and November 5, 2024 for summary tables. Each aggregation is built
independently. Rounding, vintage and classification differences can prevent
exact reconciliation.

## Construction

For each retained commodity, allocate positive intermediate use to its
producing industries in proportion to their share of recorded production.

$$
 A_{ij}=\frac{1}{X_j}\sum_c
 \frac{M_{ic}}{\sum_k M_{kc}}\max(U_{cj},0).
$$

The make matrix M gives dollar production by industry i and commodity c.
The use matrix U gives purchases of commodity c by industry j. X is total
industry output from the use table. The common monetary units cancel. Each
CSV row gives the supplier i, buyer j and estimated dollars of inputs per
dollar of buyer output, rounded to ten significant digits. The column sums
match the retained positive intermediate spending divided by output before
rounding. These are derived industry weights. BEA's own
[direct requirements table](https://www.bea.gov/help/glossary/direct-requirements-table)
uses commodities as rows.

- Exclude value added, final uses and totals from the intermediate matrix.
  Exclude scrap, used goods, noncomparable imports and rest-of-world
  adjustments (summary Used and Other, detail S00401, S00402, S00300
  and S00900). Negative use entries cannot supply positive physical flows.
- Comparable imports remain in use. The allocation assumes the same producer
  mix for every buyer. It does not identify domestic sourcing, contracts,
  physical requirements, ownership, prices or strategic conduct.
- Retain all 71 summary and 402 detailed industry codes and names in
  `bea-industries.csv`. The positive-link files contain 4,385 and 115,353
  rows respectively, including own-industry use. Detail 4200ID (customs
  duties) and 814000 (private households) have no retained purchases.
  S00201 and S00102 have column sums above one. The fixture preserves
  these values. The generator's scaling and choice of suppliers are
  separate modeling decisions.
