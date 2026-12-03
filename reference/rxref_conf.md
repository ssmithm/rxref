# Configure rxref

Configure package-level settings used by rxref, including API base URLs,
API rate delay, version-check interval, and memoised API-response cache.

## Usage

``` r
rxref_conf(
  base_url = getOption("rxref.base_url"),
  rate_delay = getOption("rxref.rate_delay"),
  cache = getOption("rxref.cache"),
  rxclass_base_url = getOption("rxref.rxclass_base_url"),
  version_check_interval = getOption("rxref.version_check_interval")
)
```

## Arguments

- base_url:

  Override the RxNorm base URL (e.g., a local mirror).

- rate_delay:

  Seconds to wait between HTTP calls.

- cache:

  A `cachem` cache object used by memoised API calls. See
  [`rxref_cache()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md)
  for cache management helpers.

- rxclass_base_url:

  Override the RxClass base URL.

- version_check_interval:

  Maximum age of in-session version metadata, in seconds, before
  checking the server again. Defaults to 900 (15 minutes). Set to zero
  to check before every eligible response-cache lookup. Explicit version
  and provenance helpers always refresh metadata.

## Value

A named list of current settings.

## See also

[`rxref_provenance()`](https://www.stevenmsmith.org/rxref/reference/rxref_provenance.md),
[`rxnorm_version()`](https://www.stevenmsmith.org/rxref/reference/rxnorm_version.md)
