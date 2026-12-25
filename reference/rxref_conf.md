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
  version_check_interval = getOption("rxref.version_check_interval"),
  timeout = getOption("rxref.timeout", 60),
  max_tries = getOption("rxref.max_tries", 3L),
  retry_messages = getOption("rxref.retry_messages", TRUE)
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

- timeout:

  Time limit, in seconds, per HTTP attempt (default 60, minimum 0.001).
  Waiting between attempts is separate.

- max_tries:

  Total attempts per uncached request (default 3). Set to 1 to disable
  retries.

- retry_messages:

  Show retry messages even in noninteractive sessions (default TRUE).
  Setting FALSE leaves warnings and errors enabled.

## Value

A named list of current settings.

## Details

Transient connection failures, timeouts and HTTP 408, 429, 500, 502, 503
and 504 may be retried. Both data and version requests use these
settings. Each attempt observes the rate delay. Retry waits start at 2
seconds (10 for HTTP 429), double with each retry and include up to 1
second of jitter, capped at 30 seconds in total per wait. A valid
Retry-After header takes precedence. If it exceeds 300 seconds, the
request fails without retrying. Parsing errors are not retried.

## See also

[`rxref_provenance()`](https://www.stevenmsmith.org/rxref/reference/rxref_provenance.md),
[`rxnorm_version()`](https://www.stevenmsmith.org/rxref/reference/rxnorm_version.md),
[`rxref_stats()`](https://www.stevenmsmith.org/rxref/reference/rxref_stats.md)

## Examples

``` r
settings <- rxref_conf()
settings[c("timeout", "max_tries", "retry_messages")]
#> $timeout
#> [1] 60
#> 
#> $max_tries
#> [1] 3
#> 
#> $retry_messages
#> [1] TRUE
#> 
```
