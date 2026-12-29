# Changelog

## rxref 0.7.1

- [`get_clinical_attributes()`](https://www.stevenmsmith.org/rxref/reference/get_clinical_attributes.md)
  now fills missing routes when all components of a semicolon-separated
  dose-form group are recognized and agree. Conflicting or unrecognized
  components cannot supply a missing route.
- Additional rules recognize ‘Chewable Product.’ Selected exact
  dose-form labels can supply a route when group information is absent.
  This can affect which products and associated NDCs appear in
  route-filtered lists. Recheck saved lists if your study relies on
  route filtering.
- See
  [`?rxref_routes`](https://www.stevenmsmith.org/rxref/reference/rxref_routes.md)
  for the category definitions, matching order and limitations of the
  derived route field.
- Route classification now assigns `Irrigation Product` to
  `"IRRIGATION"` instead of `"INJECTION"`. The exact dose form
  `Irrigation Solution` also maps to `"IRRIGATION"` when the group is
  absent. Ophthalmic irrigation solutions with an ophthalmic group
  remain `"OPHTHALMIC"`. To match a query from v0.7.0 or before for
  injectable products (which would have included both injections and
  irrigation products), select both categories by using
  `route = c("INJECTION", "IRRIGATION")` in
  [`filter_products_by_route()`](https://www.stevenmsmith.org/rxref/reference/filter_products_by_route.md).

## rxref 0.7.0

### Changes to historical NDC mapping

- For `history = "direct"` and `history = "all"`, the default status
  method changes from `"individual"` to `"auto"`. Active mapping is
  unchanged. To keep the v0.6.0 (and prior) historical lookup strategy,
  set `status_method = "individual"`.
- Automatic selection reuses cached bulk status lists for the current
  release. Without cached lists, it downloads ACTIVE and OBSOLETE lists
  when the mapping contains at least 100 distinct nonmissing, nonempty
  NDCs. Smaller mappings use individual lookups.
- Bulk retrieval checks unmatched NDCs individually. Bulk downloads can
  use more memory, and a failed bulk download stops mapping.
- Each distinct NDC now gets one individual lookup per mapping call,
  including during bulk fallback. All associations for that NDC share
  the result, including `NA` if the lookup fails. This also affects
  filtering by status.

### Request reliability and monitoring

- HTTP attempts now time out after 60 seconds by default. Transient
  failures get up to three attempts in total with exponential backoff. A
  valid Retry-After header is honored. However, if the requested wait
  exceeds 300 seconds, the request fails without further attempts.
  Configure `timeout`, `max_tries` and `retry_messages` with
  [`rxref_conf()`](https://www.stevenmsmith.org/rxref/reference/rxref_conf.md).
- RxNorm and RxClass HTTP errors retain their HTTP classification.
  Timeouts inherit from both `rxref_timeout_error` and
  `rxref_connection_error`. Transport errors identify the endpoint,
  selected inputs and HTTP status when available.
- Use
  [`rxref_stats()`](https://www.stevenmsmith.org/rxref/reference/rxref_stats.md)
  to inspect session totals by service, endpoint and request type.
  Statistics distinguish logical calls from HTTP attempts and report
  retries, failures, cache activity and elapsed times. Version checks
  and bulk status cache lookups appear separately.
  [`rxref_stats_reset()`](https://www.stevenmsmith.org/rxref/reference/rxref_stats.md)
  clears the counters and preserves cached responses.

### Progress reporting

- Scripts can opt in with `show_progress = TRUE` to report stage start
  and completion, counts, percentage and elapsed time. Intermediate
  updates occur at most once per minute as inputs finish. Interactive
  sessions retain progress bars as in prior versions.
- NDC mapping reports association retrieval and status retrieval
  separately. Individual lookup progress counts distinct NDCs.

### Product and ingredient queries

- [`products_for_ingredients()`](https://www.stevenmsmith.org/rxref/reference/products_for_ingredients.md)
  builds columns directly from historical concept lists to reduce local
  processing time.
- Product expansion now consistently sends multiple term types in one
  space-separated parameter, per current NLM documentation. Product
  verification and clinical attribute retrieval can reuse cached IN/PIN
  responses.
- [`ingredients_for_rxcui()`](https://www.stevenmsmith.org/rxref/reference/ingredients_for_rxcui.md)
  returns a typed zero-row tibble for empty or all-missing inputs. Its
  documentation clarifies the returned columns, long format, IN/PIN/MIN
  interpretation and historical limitations.

### Developer tools

- Added product pipeline benchmarks and expanded NDC mapping benchmarks
  with endpoint statistics, memory and disk cache comparisons,
  incremental results and provenance checks for external reference
  datasets.

## rxref 0.6.0

### Data provenance and version-aware caching

- Added
  [`rxnorm_version()`](https://www.stevenmsmith.org/rxref/reference/rxnorm_version.md)
  and
  [`rxclass_version()`](https://www.stevenmsmith.org/rxref/reference/rxclass_version.md)
  to retrieve the reported RxNorm data release and API version and
  RxClass source release identifiers.
- Added
  [`rxref_provenance()`](https://www.stevenmsmith.org/rxref/reference/rxref_provenance.md)
  to capture source versions, configured server URLs, package and R
  versions, and the UTC time of capture. Added
  [`rxref_check_version()`](https://www.stevenmsmith.org/rxref/reference/rxref_check_version.md)
  to detect observed version or server changes.
- RxNorm response cache keys now incorporate the configured server, data
  release, and API version. Supported source-specific RxClass queries
  use the corresponding source and RxNorm release identifiers. Queries
  without verifiable cache version identifiers bypass the relevant
  RxClass cache.
- Added `rxclass_base_url` and `version_check_interval` configuration
  options. Version metadata is refreshed periodically (15 minutes by
  default) and explicitly when capturing or checking provenance. Version
  verification failures are not silently downgraded during optional
  enrichment.
- Version checks detect observed changes; they do not pin remote
  services to a release. Retain the actual medication-definition tables
  alongside provenance for reproducibility.

### NDC mapping and performance

- Separated NDC association retrieval from current status enrichment.
- Added `status_method` to
  [`map_to()`](https://www.stevenmsmith.org/rxref/reference/map_to.md),
  [`map_rxcui_to_ndc()`](https://www.stevenmsmith.org/rxref/reference/map_rxcui_to_ndc.md),
  and
  [`search_drug()`](https://www.stevenmsmith.org/rxref/reference/search_drug.md).
  Explicit methods are `"individual"`, `"bulk"`, `"auto"`, and `"none"`.
  Bulk retrieval uses release-specific ACTIVE and OBSOLETE lists, with
  individual lookup for unmatched codes. `"none"` skips status lookup,
  retains the `ndc_status` column with missing values, and cannot be
  combined with a status filter.
- The default `status_method = NULL` now derives ACTIVE status directly
  from the active NDC endpoint for valid 11-digit NDCs. Explicit
  individual and bulk retrieval remain available for independent status
  verification. Historical mapping retains individual lookup as its
  default.
- For historical associations, `"auto"` selects bulk retrieval when the
  current bulk lists are cached or at least 100 distinct nonmissing,
  nonempty NDCs are mapped; otherwise it uses individual retrieval.
- Bulk lists share the configured response cache and are validated
  before being cached. Reported version changes during bulk retrieval
  abort the operation rather than silently mixing releases.
- Added separate progress reporting for association retrieval and
  individual status enrichment.

### Bug fixes and compatibility

- Corrected
  [`rxref_cache_info()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md):
  it reports the number of cache entries (`n_keys`), not bytes. Removed
  the incorrectly named `size_bytes` column.
- Replaced deprecated uses of `.data` in tidyselect expressions.

### Documentation and validation

- Added a developer-side NDC mapping benchmark and opt-in live API
  regression tests; ordinary package checks do not run these live tests.
- Updated the introductory vignette, case studies, and README with
  status retrieval and provenance guidance. Bundled case-study data now
  include the provenance captured during regeneration.
- In single-run cold-response-cache benchmarks, active NDC mapping was
  approximately 3.1 times as fast as individual lookup (5.97 vs 1.95 s),
  and historical bulk mapping was approximately 8.6 times as fast (62.7
  vs 7.31 s), using the same 10 product RxCUIs. An oral lisinopril
  search was approximately 13.3 times as fast as the earlier
  implementation (336.36 vs 25.33 s), with identical product and NDC
  tables. These are workload-specific, not general runtime guarantees.

## rxref 0.5.1

CRAN release: 2026-11-21

### Improvements

- Enhanced
  [`get_class_members()`](https://www.stevenmsmith.org/rxref/reference/get_class_members.md)
  to accept multiple RxClass relationships through a character vector
  supplied to `rela`. Each relationship is queried separately, and
  results are combined, preserving the originating relationship in
  output.
- Added informative warning when
  [`get_class_members()`](https://www.stevenmsmith.org/rxref/reference/get_class_members.md)
  returns no results for non-ATC sources without an explicitly specified
  relationship.
- Expanded documentation for
  [`get_class_members()`](https://www.stevenmsmith.org/rxref/reference/get_class_members.md)
  to explain source-specific relationship requirements, including
  examples for MED-RT and VA classes.

### Bug fixes

- Fixed
  [`rxclass_relas()`](https://www.stevenmsmith.org/rxref/reference/rxclass_relas.md)
  incorrectly returning empty results because of an incorrect JSON
  response field. The function now correctly retrieves available RxClass
  relationships for a specified source.

## rxref 0.5.0

### Improvements

- Added cache management helpers:
  [`rxref_cache()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md),
  [`rxref_cache_info()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md),
  [`rxref_cache_clear()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md),
  [`rxref_cache_use_memory()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md),
  [`rxref_cache_use_disk()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md),
  and
  [`rxref_cache_disable()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md).
  These helpers make it easier to inspect, clear, persist, or disable
  rxref’s memoised RxNorm/RxClass API-response cache.
- Revised vignettes to better distinguish use cases for `rxref`, cleaned
  up vignette data bundling and removed potentially confusing avoidance
  of API calls during vignette building from the vignettes themselves.

### API and error-handling improvements

- Improved API error-handling consistency across `rxref`. Centralized
  `rxref` API condition classes are now used more consistently for
  connection errors, rate limits, server errors, empty responses,
  malformed JSON, and other unsuccessful HTTP responses from the NLM.
- Added internal optional-API handling helpers to return fallback values
  with informative warnings as opposed to silent API failures.
- Updated NDC status retrieval, clinical attribute enrichment,
  historical clinical fallback, and product-search fallback logic to
  distinguish required API calls from optional enrichment calls.

## rxref 0.4.0

CRAN release: 2026-05-27

### New features

- Added support for retrieving active and historical RxNorm product
  concepts in product discovery workflows, including
  [`products_for_ingredients()`](https://www.stevenmsmith.org/rxref/reference/products_for_ingredients.md)
  and related search helpers.
- Added `concept_status` support to allow users to request active
  concepts only or active plus historical RxNorm concepts, where
  supported.
- Added
  [`exclude_products_with_ingredients()`](https://www.stevenmsmith.org/rxref/reference/exclude_products_with_ingredients.md),
  a product-level filtering helper for removing RxNorm products that
  contain user-specified ingredients.
- [`exclude_products_with_ingredients()`](https://www.stevenmsmith.org/rxref/reference/exclude_products_with_ingredients.md)
  supports fixed-dose combination products represented with
  semicolon-delimited ingredient names or RxCUIs, such as
  `"atenolol; chlorthalidone"`.
- Added safer internal handling for historical concept verification and
  lookups, reducing failures when RxNorm returns incomplete, empty, or
  unexpected API responses.

### Improvements

- Improved retrieval of clinical product attributes for historical
  RxCUIs by attempting to recover dose form, dose form group, route,
  ingredient count, and ingredient metadata when available.
- Improved route filtering workflows for products that include
  historical RxNorm concepts.
- Improved fixed-dose combination formatting in
  [`get_clinical_attributes()`](https://www.stevenmsmith.org/rxref/reference/get_clinical_attributes.md).
  Ingredient fields such as `ingredient_rxcui`, `ingredient_name`, and
  `ingredient_tty` now use semicolon-delimited strings instead of
  pseudo-vector strings.
- Improved consistency of product-level ingredient metadata to support
  cleaner downstream joins and filtering.
- Improved reuse of cached API responses in product discovery,
  historical concept lookup, and clinical attribute workflows to reduce
  repeated calls to the RxNorm and RxClass APIs.
- Added or improved progress reporting for longer-running product
  discovery workflows, including API retrieval steps where appropriate.
- Updated route-specific vignette example datasets so package vignettes
  do not rely on live API calls during package checks.
- Updated vignette example datasets to avoid duplicated `.x` / `.y` join
  columns and to use current, singular column naming conventions.
- Updated README examples and package vignettes to reflect current
  function behavior, argument names, output columns, and recommended
  workflows.
- Improved internal helper functions for normalizing product ingredient
  fields and handling fixed-dose combination products.

### Bug fixes

- Fixed issues where historical or obsolete RxCUIs could return
  incomplete clinical attributes and be unintentionally dropped from
  route-filtered workflows.
- Fixed cases where historical product concepts could produce incorrect
  or inflated ingredient counts.
- Fixed validation and test coverage for `concept_status` arguments.
- Fixed issues arising from incomplete or malformed historical concept
  lookups.
- Fixed vignette data-generation issues that could create unexpected
  `NA` rows in pre-built example datasets.
- Fixed CRAN submission issues related to API name formatting, web
  references, and package citation handling.

### Documentation

- Updated package documentation to describe active and historical RxNorm
  concept support.
- Updated documentation for product discovery, clinical attribute
  retrieval, route filtering, and fixed-dose combination handling.
- Updated NEWS, README, vignettes, and CRAN-facing metadata for the
  0.4.0 release.
- Updated package citation handling to avoid errors when the package is
  not installed.

## rxref 0.3.0

- Removed the experimental `set_backend()` helper. `rxref` currently
  uses the RxNorm/RxClass APIs directly.
