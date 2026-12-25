# Inspect or reset rxref session statistics

`rxref_stats()` returns cumulative endpoint-level request and cache
statistics for the current R session. `rxref_stats_reset()` clears only
these statistics, not cached responses, configuration or version
metadata.

## Usage

``` r
rxref_stats()

rxref_stats_reset()
```

## Value

`rxref_stats()` returns a tibble with one row per service, endpoint and
request type, with cache counts, logical HTTP calls, attempts, retries,
failures and elapsed seconds for cache reads, HTTP retrieval, rate
delays and retry waits. `rxref_stats_reset()` returns `NULL` invisibly.

## Details

Statistics aggregate RxCUI paths and RxClass source-version paths. They
contain no query parameters, input identifiers, credentials or URLs.
Rows distinguish data requests, version metadata and compact bulk NDC
cache lookups. One bulk-cache lookup represents a pair of status lists,
not a single HTTP response. In-session version metadata reuse is not
counted as a response-cache hit. Direct uncached calls have no cache
miss.

`http_calls` counts logical uncached requests. Each contributes one
success or failure after all attempts. `http_attempts` includes the
first attempt and all `http_retries`, excluding lower-level redirects.
`http_attempt_failures` includes failures followed by a successful
retry. `http_elapsed_sec` includes retrieval and JSON parsing across
attempts. `rate_delay_sec` and `retry_delay_sec` measure separate waits.
Cache read time excludes cache writes and key construction. All timing
values are elapsed seconds, not CPU time. Statistics are local to the
current R process and not persisted to disk.

## See also

[`rxref_conf()`](https://www.stevenmsmith.org/rxref/reference/rxref_conf.md),
[`rxref_cache_info()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md)

## Examples

``` r
stats <- rxref_stats()
sum(stats$http_attempts)
#> [1] 0
sum(stats$http_retries)
#> [1] 0

# To start a new measurement while preserving cached responses:
# rxref_stats_reset()
```
