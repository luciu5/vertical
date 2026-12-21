# Working in vertical

Routine implementation may be performed directly on `main`, the maintained default branch. The `refactor` migration is integrated; do not recreate that branch. Start any necessary isolated task branch from `main`.

Preserve uncommitted local changes and unrelated branches or worktrees.

Vertical bargaining owns its linked upstream/downstream workflow; reuse antitrust and trade APIs where required.

Test economic behavior and cross-package integration where relevant. Run proportionate checks and report what actually ran; distinguish ordinary checks from extended statistical validation.

## Contributor and release checks

Run `R CMD build` with the vignettes, then run `R CMD check` on the resulting
source tarball. Read the minimum antitrust version from `DESCRIPTION`. CI checks
optional interoperability with trade. For ordinary development use
the shared installer from the README. A compatible antitrust release must be available on CRAN
before submitting vertical. The optional trade comparison runs the pinned ioverse `ci/check-trade.R` against the checked package.

Automatic release-branch checks read the exact antitrust, coordination, and
trade pins from `ci/release-dependencies.json`. Manual certification requires
explicit full SHAs. Its antitrust and trade SHAs must match the manifest.
Update the pins to the approved dependency stack before certifying a new
release. Development CI uses the selected development refs.

The pre-extraction fixtures under `baseline/` and `tests/testthat/fixtures/`
record historical parity. See `baseline/README.md` for fixture regeneration.
Keep these fixtures separate from the self-contained user examples.

## oligopod dependency versioning

- When a change to `antitrust` affects its public interface or behavior that
  downstream packages rely on, increment its development version in
  `DESCRIPTION` in the same commit. Reusing a version can cause R-universe
  to install a stale binary that still satisfies the version requirement.
- For each affected package, set the minimum `antitrust` version in
  `DESCRIPTION` to the first version that provides the required behavior.
  Keep applicable `Remotes`, installer requirements, and QA pins aligned
  with the tested dependency revisions.
- Before interpreting integration failures, verify the installed version,
  library path, and source revision or build provenance. Rebuild stale
  dependencies and rerun the affected checks before changing model code
  or test tolerances.
