# Working in vertical

Routine implementation may be performed directly on `main`, the maintained default branch. The `refactor` migration is integrated; do not recreate that branch. Start any necessary isolated task branch from `main`.

Preserve uncommitted local changes and unrelated branches or worktrees.

Vertical bargaining owns its linked upstream/downstream workflow; reuse antitrust and trade APIs where required.

Test economic behavior and cross-package integration where relevant. Run proportionate checks and report what actually ran; distinguish ordinary checks from extended statistical validation.

## Contributor and release checks

Run `R CMD build` with the vignettes, then run `R CMD check` on the resulting
source tarball. The current package requires `antitrust >= 1.0.1` and CI checks
optional interoperability with `trade >= 0.9.0`. For ordinary development use
the shared installer from the README. A compatible antitrust release must be available on CRAN
before submitting vertical. The trade package is optional for CI comparisons.

Automatic release-branch checks read the exact antitrust, coordination, and
trade pins from `ci/release-dependencies.json`. Manual certification requires
explicit full SHAs. Its antitrust and trade SHAs must match the manifest.
Update the pins to the approved dependency stack before certifying a new
release. Development CI uses the selected development refs.

The pre-extraction fixtures under `baseline/` and `tests/testthat/fixtures/`
record historical parity. See `baseline/README.md` for fixture regeneration.
Keep these fixtures separate from the self-contained user examples.
