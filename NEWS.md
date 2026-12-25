# rxref (development version)

## Product and ingredient queries

* `products_for_ingredients()` now sends multiple term types in one
  space-separated RxNorm query parameter. Product verification and
  clinical attribute retrieval can reuse the same cached IN/PIN responses.

## Historical product expansion

* `products_for_ingredients()` now constructs columns directly from each
  historical concept list, avoiding a separate tibble for every concept.
  The API requests and ingredient verification rules are unchanged.

## Progress reporting

* Set `show_progress = TRUE` in scripts for stage start and completion
  messages, with counts, percentage and elapsed seconds (reports once per
  minute between updates). Interactive sessions retain progress bars.
* NDC mapping distinguishes association retrieval, bulk downloads, cached
  lists and individual lookups. Individual progress counts distinct NDCs.

## Historical NDC mapping

* For both `history = "direct"` and `"all"`, the default now uses
  `status_method = "auto"`. It uses cached bulk lists or retrieves them
  for at least 100 distinct nonempty, nonmissing NDCs. Active mapping
  is unchanged in how it infers ACTIVE status.
* Bulk failures stop mapping. Set `status_method = "individual"` to
  avoid bulk downloads, which can require more substantial memory.
* Individual status lookups, including bulk fallback, now run once per
  distinct NDC per mapping call. Repeated associations share the same
  status, including NA after a failed lookup. Status filters therefore
  treat those associations consistently.

## Request reliability

* Added a 60-second timeout per attempt and up to three attempts for
  transient failures. Configure `timeout`, `max_tries` and `retry_messages`
  with `rxref_conf()`. Retries respect Retry-After if available and the
  usual rate delay.
* `rxref_stats()` separates logical calls from attempts, failed attempts,
  retries and retry waits. Benchmark schema 3 counts attempts by endpoint.

## API error handling

* Corrected issues related to legitimate HTTP errors being misclassified as
  connection failures in RxNorm and RxClass requests. Timeouts now inherit
  from both `rxref_timeout_error` and `rxref_connection_error`. API errors
  from the transport include the endpoint, selected inputs and HTTP status
  when available.

## Performance monitoring

* Added `rxref_stats()` and `rxref_stats_reset()` to inspect
  and reset cumulative session-level API request and cache
  statistics.

* Statistics are aggregated by service and API endpoint and
  include cache hits, misses, cache-read errors, HTTP retrieval
  calls, successful and failed responses, and elapsed times
  associated with HTTP retrieval, rate limiting, and cache
  reads.

* Version metadata requests and compact bulk NDC status cache
  lookups are tracked separately from ordinary memoised API
  responses.

* Instrumentation preserves the existing version-aware cache
  key construction and does not change medication retrieval
  or mapping behavior.
  
## Development infrastructure

* Extended the reproducible NDC mapping benchmark framework to
  capture endpoint-level API and cache statistics, decompose
  elapsed runtime, and compare memory and disk cache performance.

* Added support for external reference datasets with provenance
  verification, allowing validation against previously generated
  medication mappings without repeating expensive individual
  NDC status requests.

* Added order-independent record-level equivalence checks and
  incremental saving of completed benchmark measurements.
  
## Other minor fixes

* Clarified `ingredients_for_rxcui()` return columns, long-format output,
  IN/PIN/MIN interpretation, and historical retrieval limitations.
* Fixed `ingredients_for_rxcui()` to return a correctly typed zero-row
  tibble for empty or all-missing inputs instead of raising a column-renaming
  error; added offline regression tests.

# rxref 0.6.0

## Data provenance and version-aware caching

* Added `rxnorm_version()` and `rxclass_version()` to retrieve the reported
  RxNorm data release and API version and RxClass source release identifiers.
* Added `rxref_provenance()` to capture source versions, configured server
  URLs, package and R versions, and the UTC time of capture. Added
  `rxref_check_version()` to detect observed version or server changes.
* RxNorm response cache keys now incorporate the configured server, data
  release, and API version. Supported source-specific RxClass queries use
  the corresponding source and RxNorm release identifiers. Queries without
  verifiable cache version identifiers bypass the relevant RxClass cache.
* Added `rxclass_base_url` and `version_check_interval` configuration options.
  Version metadata is refreshed periodically (15 minutes by default) and
  explicitly when capturing or checking provenance. Version verification
  failures are not silently downgraded during optional enrichment.
* Version checks detect observed changes; they do not pin remote services
  to a release. Retain the actual medication-definition tables alongside
  provenance for reproducibility.

## NDC mapping and performance

* Separated NDC association retrieval from current status enrichment.
* Added `status_method` to `map_to()`, `map_rxcui_to_ndc()`, and
  `search_drug()`. Explicit methods are `"individual"`, `"bulk"`, `"auto"`,
  and `"none"`. Bulk retrieval uses release-specific ACTIVE and OBSOLETE
  lists, with individual lookup for unmatched codes. `"none"` skips status
  lookup, retains the `ndc_status` column with missing values, and cannot be
  combined with a status filter.
* The default `status_method = NULL` now derives ACTIVE status directly
  from the active NDC endpoint for valid 11-digit NDCs. Explicit individual
  and bulk retrieval remain available for independent status verification.
  Historical mapping retains individual lookup as its default.
* For historical associations, `"auto"` selects bulk retrieval when the
  current bulk lists are cached or at least 100 distinct nonmissing,
  nonempty NDCs are mapped; otherwise it uses individual retrieval.
* Bulk lists share the configured response cache and are validated before
  being cached. Reported version changes during bulk retrieval abort the
  operation rather than silently mixing releases.
* Added separate progress reporting for association retrieval and individual
  status enrichment.

## Bug fixes and compatibility

* Corrected `rxref_cache_info()`: it reports the number of cache entries
  (`n_keys`), not bytes. Removed the incorrectly named `size_bytes` column.
* Replaced deprecated uses of `.data` in tidyselect expressions.

## Documentation and validation

* Added a developer-side NDC mapping benchmark and opt-in live API regression
  tests; ordinary package checks do not run these live tests.
* Updated the introductory vignette, case studies, and README with status
  retrieval and provenance guidance. Bundled case-study data now include
  the provenance captured during regeneration.
* In single-run cold-response-cache benchmarks, active NDC mapping was
  approximately 3.1 times as fast as individual lookup (5.97 vs 1.95 s), and
  historical bulk mapping was approximately 8.6 times as fast (62.7 vs
  7.31 s), using the same 10 product RxCUIs. An oral lisinopril search was
  approximately 13.3 times as fast as the earlier implementation (336.36 vs
  25.33 s), with identical product and NDC tables. These are workload-specific,
  not general runtime guarantees.

# rxref 0.5.1

## Improvements

* Enhanced `get_class_members()` to accept multiple RxClass relationships
  through a character vector supplied to `rela`. Each relationship is
  queried separately, and results are combined, preserving the
  originating relationship in output.
* Added informative warning when `get_class_members()` returns no
  results for non-ATC sources without an explicitly specified relationship.
* Expanded documentation for `get_class_members()` to explain
  source-specific relationship requirements, including examples for
  MED-RT and VA classes.

## Bug fixes

* Fixed `rxclass_relas()` incorrectly returning empty results because
  of an incorrect JSON response field. The function now correctly
  retrieves available RxClass relationships for a specified source.

# rxref 0.5.0

## Improvements

* Added cache management helpers: `rxref_cache()`, `rxref_cache_info()`,
  `rxref_cache_clear()`, `rxref_cache_use_memory()`,
  `rxref_cache_use_disk()`, and `rxref_cache_disable()`. These helpers make it
  easier to inspect, clear, persist, or disable rxref's memoised RxNorm/RxClass
  API-response cache.
* Revised vignettes to better distinguish use cases for `rxref`, cleaned up 
  vignette data bundling and removed potentially confusing avoidance of API 
  calls during vignette building from the vignettes themselves. 
  
## API and error-handling improvements

* Improved API error-handling consistency across `rxref`. Centralized `rxref` 
  API condition classes are now used more consistently for connection errors, 
  rate limits, server errors, empty responses, malformed JSON, and other 
  unsuccessful HTTP responses from the NLM.
* Added internal optional-API handling helpers to return fallback values with 
  informative warnings as opposed to silent API failures.
* Updated NDC status retrieval, clinical attribute enrichment, historical 
  clinical fallback, and product-search fallback logic to distinguish required 
  API calls from optional enrichment calls.


# rxref 0.4.0

## New features

* Added support for retrieving active and historical RxNorm product concepts in 
  product discovery workflows, including `products_for_ingredients()` and 
  related search helpers.
* Added `concept_status` support to allow users to request active concepts only 
  or active plus historical RxNorm concepts, where supported.
* Added `exclude_products_with_ingredients()`, a product-level filtering helper 
  for removing RxNorm products that contain user-specified ingredients.
* `exclude_products_with_ingredients()` supports fixed-dose combination products 
  represented with semicolon-delimited ingredient names or RxCUIs, such as 
  `"atenolol; chlorthalidone"`.
* Added safer internal handling for historical concept verification and lookups, 
  reducing failures when RxNorm returns incomplete, empty, or unexpected API 
  responses.

## Improvements

* Improved retrieval of clinical product attributes for historical RxCUIs by 
  attempting to recover dose form, dose form group, route, ingredient count, and 
  ingredient metadata when available.
* Improved route filtering workflows for products that include historical RxNorm 
  concepts.
* Improved fixed-dose combination formatting in `get_clinical_attributes()`. 
  Ingredient fields such as `ingredient_rxcui`, `ingredient_name`, and 
  `ingredient_tty` now use semicolon-delimited strings instead of pseudo-vector 
  strings.
* Improved consistency of product-level ingredient metadata to support cleaner 
  downstream joins and filtering.
* Improved reuse of cached API responses in product discovery, historical concept 
  lookup, and clinical attribute workflows to reduce repeated calls to the RxNorm 
    and RxClass APIs.
* Added or improved progress reporting for longer-running product discovery 
  workflows, including API retrieval steps where appropriate.
* Updated route-specific vignette example datasets so package vignettes do not 
  rely on live API calls during package checks.
* Updated vignette example datasets to avoid duplicated `.x` / `.y` join columns 
  and to use current, singular column naming conventions.
* Updated README examples and package vignettes to reflect current function 
  behavior, argument names, output columns, and recommended workflows.
* Improved internal helper functions for normalizing product ingredient fields 
  and handling fixed-dose combination products.

## Bug fixes

* Fixed issues where historical or obsolete RxCUIs could return incomplete 
  clinical attributes and be unintentionally dropped from route-filtered workflows.
* Fixed cases where historical product concepts could produce incorrect or 
  inflated ingredient counts.
* Fixed validation and test coverage for `concept_status` arguments.
* Fixed issues arising from incomplete or malformed historical concept lookups.
* Fixed vignette data-generation issues that could create unexpected `NA` rows 
  in pre-built example datasets.
* Fixed CRAN submission issues related to API name formatting, web references, 
  and package citation handling.

## Documentation

* Updated package documentation to describe active and historical RxNorm concept 
  support.
* Updated documentation for product discovery, clinical attribute retrieval, 
  route filtering, and fixed-dose combination handling.
* Updated NEWS, README, vignettes, and CRAN-facing metadata for the 0.4.0 release.
* Updated package citation handling to avoid errors when the package is not 
  installed.

# rxref 0.3.0

* Removed the experimental `set_backend()` helper. `rxref` currently uses the 
  RxNorm/RxClass APIs directly.
