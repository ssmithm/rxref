## Test environments

- Local macOS: 4.6.2
- win-builder (R-devel): (2026-11-17 r90926)

## R CMD check results

Local macOS: 0 errors | 0 warnings | 0 notes

Win-builder (R-devel): 0 errors | 0 warnings | 0 notes

## Changes since last CRAN release

This update (0.6.0) adds source-version and provenance helpers, version-aware
API-response caching, and more efficient National Drug Code (NDC) mapping.

Notable changes include:

- Added RxNorm and RxClass version retrieval, provenance capture, and checks
  for observed source-version changes.
- Added optional bulk, automatic, and status-free NDC retrieval methods.
- Optimized active NDC mapping to avoid redundant status requests while
  preserving explicit status verification options.
- Corrected cache metadata reporting and deprecated tidyselect syntax.
- Added regression tests and a developer-side benchmarking script.
- Updated documentation and bundled vignette data, including provenance.

No new package dependencies are required.

## Internet resources

`rxref` queries the U.S. National Library of Medicine's 'RxNorm'/'RxNav' and
'RxClass' APIs.

Live API tests are skipped by default during package checks and are only run
when explicitly enabled. Package vignettes use precomputed example datasets
and can be built without live API access. Regeneration of these example
datasets is handled separately during package development.

API failures are handled through informative package-specific errors or
warnings, as appropriate.
