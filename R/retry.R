# Retry only known transient failures. A generic connection error can also
# indicate a bad URL or certificate, which waiting will not fix.
.rxref_can_retry <- function(error) {
  if (inherits(error, "rxref_timeout_error")) return(TRUE)

  if (!inherits(error, "rxref_connection_error")) {
    return(isTRUE(error$status_code %in% c(408L, 429L, 500L, 502L, 503L, 504L)))
  }

  transient <- c(
    "curl_error_couldnt_resolve_host",
    "curl_error_couldnt_connect",
    "curl_error_recv_error",
    "curl_error_send_error",
    "curl_error_partial_file",
    "curl_error_got_nothing"
  )

  # httr2 may wrap the original curl error.
  cause <- error$parent
  while (inherits(cause, "condition")) {
    if (inherits(cause, transient)) return(TRUE)
    cause <- cause$parent
  }
  FALSE
}

# Retry-After can specify seconds or an absolute HTTP date. Prefer the
# server's clock when available to avoid differences between system clocks.
.rxref_retry_after <- function(error) {
  response <- error$parent$resp
  if (!inherits(response, "httr2_response")) return(NA_real_)

  header <- httr2::resp_header(response, "Retry-After")
  if (is.null(header)) return(NA_real_)

  header <- trimws(header)
  if (grepl("^[0-9]+$", header)) return(as.numeric(header))

  retry_at <- curl::parse_date(header)
  if (is.na(retry_at)) return(NA_real_)

  now <- Sys.time()
  date <- httr2::resp_header(response, "Date")
  if (!is.null(date)) {
    server_time <- curl::parse_date(date)
    if (!is.na(server_time)) now <- server_time
  }

  max(0, as.numeric(difftime(retry_at, now, units = "secs")))
}

.rxref_retry_delay <- function(error, attempt) {
  requested <- .rxref_retry_after(error)
  if (!is.na(requested)) return(requested)

  # The first retry follows attempt 1. Give rate limits longer to clear.
  initial <- if (isTRUE(error$status_code == 429L)) 10 else 2
  delay <- initial * 2^(attempt - 1L)

  # Draw jitter independently of R's RNG so retries cannot change a study sample.
  jitter <- as.integer(openssl::rand_bytes(1)) / 255
  min(30, delay + jitter)
}

# Keep the wait separate so offline tests can replace it without sleeping.
.rxref_wait <- function(seconds) Sys.sleep(seconds)

.rxref_wait_for_retry <- function(error, attempt, max_tries, stats) {
  delay <- .rxref_retry_delay(error, attempt)
  if (delay > 300) {
    # Keep the original class and parent for callers handling optional lookups.
    error$message <- paste(error$message,
                           "Retry-After exceeds 300 seconds. No retry was sent.")
    stop(error)
  }

  if (getOption("rxref.retry_messages", TRUE)) {
    reason <- if (isTRUE(error$status_code >= 400)) {
      paste("HTTP", error$status_code)
    } else if (inherits(error, "rxref_timeout_error")) {
      "timeout"
    } else {
      "connection failure"
    }

    message(sprintf(
      "%s %s (%s). Retrying in %.2f s (attempt %d of %d).",
      stats$service, error$endpoint, reason, delay, attempt + 1L, max_tries
    ))
  }

  start <- .rxref_stats_now()
  .rxref_wait(delay)
  stats$retry_delay_sec <- stats$retry_delay_sec + (.rxref_stats_now() - start)
}

# Count a single attempt, including JSON parsing. Keep both types of
# deliberate waiting out of HTTP elapsed time.
.rxref_attempt <- function(req, service, stats) {
  start <- .rxref_stats_now()
  rx_sleep()
  stats$rate_delay_sec <- stats$rate_delay_sec + (.rxref_stats_now() - start)

  stats$http_attempts <- stats$http_attempts + 1
  start <- .rxref_stats_now()
  success <- FALSE
  on.exit({
    stats$http_elapsed_sec <- stats$http_elapsed_sec + (.rxref_stats_now() - start)
    if (!success) stats$http_attempt_failures <- stats$http_attempt_failures + 1
  })

  result <- rx_perform_json(req, service = service)
  success <- TRUE
  result
}

# One logical call can include several attempts. Only a successful return
# reaches memoise. Optional fallback and version checks remain upstream.
.rxref_request_with_retries <- function(req, service, stats) {
  max_tries <- getOption("rxref.max_tries", 3L)
  stats$http_calls <- stats$http_calls + 1
  success <- FALSE
  on.exit({
    if (success) {
      stats$http_successes <- stats$http_successes + 1
    } else {
      stats$http_failures <- stats$http_failures + 1
    }
  })

  for (attempt in seq_len(max_tries)) {
    if (attempt > 1L) stats$http_retries <- stats$http_retries + 1

    result <- tryCatch(
      .rxref_attempt(req, service, stats),
      rxref_api_error = identity
    )

    if (!inherits(result, "rxref_api_error")) {
      success <- TRUE
      return(result)
    }

    if (attempt == max_tries || !.rxref_can_retry(result)) stop(result)
    .rxref_wait_for_retry(result, attempt, max_tries, stats)
  }
}
