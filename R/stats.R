# Session-local instrumentation. Keep only aggregate endpoint statistics.
.rxref_stats_env <- new.env(parent = emptyenv())
.rxref_stats_context <- new.env(parent = emptyenv())

.rxref_stats_metrics <- c(
  cache_hits = 0, cache_misses = 0, cache_errors = 0,
  http_calls = 0, http_successes = 0, http_failures = 0,
  http_attempts = 0, http_retries = 0, http_attempt_failures = 0,
  retry_delay_sec = 0, http_elapsed_sec = 0, rate_delay_sec = 0, cache_read_sec = 0
)

.rxref_stats_endpoint <- function(path) {
  path <- sub("\\.json$", "", path)
  path <- sub("^/rxcui/[0-9]+(?=/|$)", "/rxcui/{rxcui}", path,
              perl = TRUE)
  sub("^/version/[^/]+$", "/version/{source}", path)
}

.rxref_stats_bucket <- function(service, path, request_type = "data") {
  endpoint <- .rxref_stats_endpoint(path)
  key <- paste(service, endpoint, request_type, sep = "|")
  bucket <- .rxref_stats_env[[key]]
  if (is.null(bucket)) {
    bucket <- list2env(c(list(service = service, endpoint = endpoint,
                             request_type = request_type),
                        as.list(.rxref_stats_metrics)),
                      parent = emptyenv())
    .rxref_stats_env[[key]] <- bucket
  }
  bucket
}

.rxref_stats_now <- function() unname(proc.time()[["elapsed"]])

#' Inspect or reset rxref session statistics
#'
#' `rxref_stats()` returns cumulative endpoint-level request and cache
#' statistics for the current R session. `rxref_stats_reset()` clears only
#' these statistics, not cached responses, configuration or version metadata.
#'
#' @details
#' Statistics aggregate RxCUI paths and RxClass source-version paths. They
#' contain no query parameters, input identifiers, credentials or URLs.
#' Rows distinguish data requests, version metadata and compact bulk NDC
#' cache lookups. One bulk-cache lookup represents a pair of status lists,
#' not a single HTTP response. In-session version metadata reuse is not
#' counted as a response-cache hit. Direct uncached calls have no cache miss.
#'
#' `http_calls` counts logical uncached requests. Each contributes one
#' success or failure after all attempts. `http_attempts` includes the first
#' attempt and all `http_retries`, excluding lower-level redirects.
#' `http_attempt_failures` includes failures followed by a successful retry.
#' `http_elapsed_sec` includes retrieval and JSON parsing across attempts.
#' `rate_delay_sec` and `retry_delay_sec` measure separate waits.
#' Cache read time excludes cache writes and key
#' construction. All timing values are elapsed seconds, not CPU time.
#' Statistics are local to the current R process and not persisted to disk.
#'
#' @return `rxref_stats()` returns a tibble with one row per service, endpoint
#'   and request type, with cache counts, logical HTTP calls, attempts,
#'   retries, failures and elapsed seconds for cache reads, HTTP retrieval,
#'   rate delays and retry waits. `rxref_stats_reset()` returns `NULL` invisibly.
#' @seealso [rxref_conf()], [rxref_cache_info()]
#' @examples
#' stats <- rxref_stats()
#' sum(stats$http_attempts)
#' sum(stats$http_retries)
#'
#' # To start a new measurement while preserving cached responses:
#' # rxref_stats_reset()
#' @export
rxref_stats <- function() {
  columns <- c("service", "endpoint", "request_type",
               names(.rxref_stats_metrics))
  keys <- ls(.rxref_stats_env, all.names = TRUE)
  if (!length(keys)) {
    return(tibble::as_tibble(c(
      list(service = character(), endpoint = character(),
           request_type = character()),
      lapply(as.list(.rxref_stats_metrics), function(x) numeric())
    )))
  }
  rows <- lapply(keys, function(key) {
    tibble::as_tibble(mget(columns, envir = .rxref_stats_env[[key]],
                          inherits = FALSE))
  })
  dplyr::bind_rows(rows)
}

#' @rdname rxref_stats
#' @export
rxref_stats_reset <- function() {
  rm(list = ls(.rxref_stats_env, all.names = TRUE), envir = .rxref_stats_env)
  invisible(NULL)
}

# Observe one real cache read, without an additional exists() or get().
.rxref_stats_cache_get <- function(cache, key, bucket,
                                   null_is_missing = FALSE) {
  if (is.null(bucket)) return(cache$get(key))
  start <- .rxref_stats_now()
  ok <- FALSE
  on.exit({
    bucket$cache_read_sec <- bucket$cache_read_sec + .rxref_stats_now() - start
    if (!ok) bucket$cache_errors <- bucket$cache_errors + 1
  }, add = TRUE)
  value <- if (null_is_missing) cache$get(key, missing = NULL) else cache$get(key)
  miss <- inherits(value, "key_missing") || (null_is_missing && is.null(value))
  if (miss) {
    bucket$cache_misses <- bucket$cache_misses + 1
  } else {
    bucket$cache_hits <- bucket$cache_hits + 1
  }
  ok <- TRUE
  value
}

# Proxy only the cache interface used by memoise. The original configured
# cache and the memoised function body/arguments remain unchanged.
.rxref_stats_cache_proxy <- function(cache) {
  force(cache)
  structure(list(
    get = function(key) {
      .rxref_stats_cache_get(cache, key, .rxref_stats_context$bucket)
    },
    set = cache$set,
    exists = cache$exists,
    remove = cache$remove,
    reset = cache$reset
  ), class = "cachem")
}

# Set context around a memoised call; restore it even if the call errors.
# Scope is deliberately synchronous and process-local.
.rxref_stats_memo_call <- function(service, path, expr) {
  previous <- .rxref_stats_context$bucket
  on.exit({ .rxref_stats_context$bucket <- previous }, add = TRUE)
  .rxref_stats_context$bucket <- .rxref_stats_bucket(service, path)
  force(expr)
}
