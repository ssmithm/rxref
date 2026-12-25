## Pre-release checks

Linux (Debian 13, R 4.5.0), development version 0.6.0.9000:
`R CMD check --no-manual` on the source tarball completed with
0 errors, 0 warnings and 0 notes.

## Changes since CRAN 0.5.1

This submission includes the changes from the GitHub 0.6.0 release and the
0.7.0 update.

- Added version-aware response caching, provenance capture and checks for
  changes in the reported RxNorm and RxClass versions.
- Added NDC status retrieval options. Historical mapping now selects
  individual or bulk retrieval automatically. Users can specify
  `status_method = "individual"` to retain individual lookups.
- Reduced repeated requests during NDC mapping and product expansion.
- Added request statistics, configurable timeouts, retries for transient
  failures and optional progress messages for scripts.
- Added a vignette on running and auditing historical NDC mappings.

## Dependencies

The minimum R version remains 4.1. The package now imports 'curl'
(previously suggested) to parse HTTP dates and 'openssl' to generate
retry jitter. The tests use the stable mocking interface in 'testthat'
3.2.0 or later.

## Internet resources

Live API tests are opt-in and disabled during standard
package checks. The vignettes use bundled data or offline examples.
Examples requiring live requests are excluded from automatic execution.
