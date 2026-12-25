#' Configure rxref
#'
#' Configure package-level settings used by rxref, including API base URLs,
#' API rate delay, version-check interval, and memoised API-response cache.
#'
#' @param base_url Override the RxNorm base URL (e.g., a local mirror).
#' @param rate_delay Seconds to wait between HTTP calls.
#' @param cache A `cachem` cache object used by memoised API calls. See
#'   [rxref_cache()] for cache management helpers.
#' @param rxclass_base_url Override the RxClass base URL.
#' @param version_check_interval Maximum age of in-session version metadata,
#'   in seconds, before checking the server again. Defaults to 900 (15 minutes).
#'   Set to zero to check before every eligible response-cache lookup.
#'   Explicit version and provenance helpers always refresh metadata.
#' @param timeout Time limit, in seconds, per HTTP attempt (default 60,
#'   minimum 0.001). Waiting between attempts is separate.
#' @param max_tries Total attempts per uncached request (default 3).
#'   Set to 1 to disable retries.
#' @param retry_messages Show retry messages even in noninteractive sessions
#'   (default TRUE). Setting FALSE leaves warnings and errors enabled.
#' @details Transient connection failures, timeouts and HTTP 408, 429, 500,
#'   502, 503 and 504 may be retried. Both data and version requests use
#'   these settings. Each attempt observes the rate delay. Retry waits
#'   start at 2 seconds (10 for HTTP 429), double with each retry and
#'   include up to 1 second of jitter, capped at 30 seconds in total per wait.
#'   A valid Retry-After header takes precedence. If it exceeds 300 seconds,
#'   the request fails without retrying. Parsing errors are not retried.
#' @return A named list of current settings.
#' @seealso [rxref_provenance()], [rxnorm_version()], [rxref_stats()]
#' @examples
#' settings <- rxref_conf()
#' settings[c("timeout", "max_tries", "retry_messages")]
#' @export
rxref_conf <- function(base_url = getOption("rxref.base_url"),
                       rate_delay = getOption("rxref.rate_delay"),
                       cache = getOption("rxref.cache"),
                       rxclass_base_url = getOption("rxref.rxclass_base_url"),
                       version_check_interval = getOption("rxref.version_check_interval"),
                       timeout = getOption("rxref.timeout", 60),
                       max_tries = getOption("rxref.max_tries", 3L),
                       retry_messages = getOption("rxref.retry_messages", TRUE)) {
  if (!is.numeric(timeout) || length(timeout) != 1L ||
      !is.finite(timeout) || timeout < 0.001) {
    stop("`timeout` must be a finite number of at least 0.001 seconds.", call. = FALSE)
  }
  if (!is.numeric(max_tries) || length(max_tries) != 1L ||
      !is.finite(max_tries) || max_tries < 1 || max_tries > .Machine$integer.max ||
      max_tries != floor(max_tries)) {
    stop("`max_tries` must be a positive whole number in integer range.", call. = FALSE)
  }
  if (!is.logical(retry_messages) || length(retry_messages) != 1L || is.na(retry_messages)) {
    stop("`retry_messages` must be TRUE or FALSE.", call. = FALSE)
  }

  if (!missing(version_check_interval)) {
    if (!is.numeric(version_check_interval) ||
        length(version_check_interval) != 1L || is.na(version_check_interval) ||
        !is.finite(version_check_interval) || version_check_interval < 0) {
      stop("`version_check_interval` must be a finite non-negative number.",
           call. = FALSE)
    }
  }

  if (!missing(cache) && !inherits(cache, "cachem")) {
    stop("`cache` must be a cachem cache object, such as `cachem::cache_mem()`.",
         call. = FALSE)
  }

  if (!missing(timeout)) options(rxref.timeout = timeout)
  if (!missing(max_tries)) options(rxref.max_tries = as.integer(max_tries))
  if (!missing(retry_messages)) options(rxref.retry_messages = retry_messages)
  if (!missing(base_url)) options(rxref.base_url = base_url)
  if (!missing(rate_delay)) options(rxref.rate_delay = rate_delay)
  if (!missing(cache)) options(rxref.cache = cache)
  if (!missing(rxclass_base_url)) options(rxref.rxclass_base_url = rxclass_base_url)
  if (!missing(version_check_interval)) {
    options(rxref.version_check_interval = version_check_interval)
  }

  list(
    base_url = .rxref_rxnorm_url(),
    rate_delay = getOption("rxref.rate_delay"),
    cache = getOption("rxref.cache"),
    rxclass_base_url = .rxref_rxclass_url(),
    version_check_interval = .rxref_version_interval(),
    timeout = timeout,
    max_tries = as.integer(max_tries),
    retry_messages = retry_messages
  )
}

#' Manage the rxref cache
#'
#' `rxref_cache()` returns the currently configured cache object.
#' `rxref_cache_info()` returns a small summary of the current cache.
#' `rxref_cache_clear()` clears cached RxNorm/RxClass API responses.
#' `rxref_cache_use_memory()` switches rxref to an in-memory cache.
#' `rxref_cache_use_disk()` switches rxref to an on-disk cache.
#' `rxref_cache_disable()` uses an immediately expiring cache, effectively
#' disabling cache reuse for the current R session.
#'
#' rxref caches memoised API responses through a `cachem` cache object stored in
#' `getOption("rxref.cache")`. By default, rxref uses an in-memory cache for the
#' current R session.
#'
#' @return
#' `rxref_cache()` returns a `cachem` cache object.
#'
#' `rxref_cache_info()` returns a one-row tibble with the cache class
#' (`cache_class`) and number of cached entries (`n_keys`).
#' If the number of entries cannot be determined, `n_keys` is `NA`.
#'
#' `rxref_cache_clear()`, `rxref_cache_use_memory()`, `rxref_cache_use_disk()`,
#' and `rxref_cache_disable()` invisibly return the configured cache object.
#'
#' @examples
#' rxref_cache_info()
#'
#' # Optional changes to the current session:
#' # rxref_cache_use_disk()
#' # rxref_cache_use_memory()
#' # rxref_cache_clear()
#' @export
rxref_cache <- function() {
  .rxref_get_cache()
}


#' @rdname rxref_cache
#' @export
rxref_cache_info <- function() {
  cache <- rxref_cache()

  keys <- tryCatch(
    cache$keys(),
    error = function(e) NULL
  )

  tibble::tibble(
    cache_class = paste(class(cache), collapse = "/"),
    n_keys = if (is.null(keys)) NA_integer_ else length(keys)
  )
}


#' @rdname rxref_cache
#' @export
rxref_cache_clear <- function() {
  cache <- rxref_cache()

  tryCatch(
    cache$reset(),
    error = function(e) {
      cli::cli_abort(
        "Could not clear the current rxref cache.",
        parent = e
      )
    }
  )

  invisible(cache)
}


#' @rdname rxref_cache
#' @param max_size Maximum cache size in bytes.
#' @param max_age Maximum age of cached objects, in seconds.
#' @param evict Cache eviction policy passed to `cachem::cache_mem()`.
#' @export
rxref_cache_use_memory <- function(
    max_size = 200 * 1024^2,
    max_age = Inf,
    evict = c("lru", "fifo")
) {
  evict <- match.arg(evict)

  cache <- cachem::cache_mem(
    max_size = max_size,
    max_age = max_age,
    evict = evict
  )

  rxref_conf(cache = cache)

  invisible(cache)
}


#' @rdname rxref_cache
#' @param dir Directory to use for an on-disk cache.
#' @export
rxref_cache_use_disk <- function(
    dir = rxref_cache_dir(),
    max_size = 1024^3,
    max_age = Inf,
    evict = c("lru", "fifo")
) {
  evict <- match.arg(evict)

  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  }

  cache <- cachem::cache_disk(
    dir = dir,
    max_size = max_size,
    max_age = max_age,
    evict = evict
  )

  rxref_conf(cache = cache)

  invisible(cache)
}


#' @rdname rxref_cache
#' @export
rxref_cache_disable <- function() {
  cache <- cachem::cache_mem(max_age = 0)

  rxref_conf(cache = cache)

  invisible(cache)
}


#' Default rxref cache directory
#'
#' @return Path to the default user cache directory for rxref.
#'
#' @keywords internal
#' @noRd
rxref_cache_dir <- function() {
  tools::R_user_dir("rxref", which = "cache")
}
