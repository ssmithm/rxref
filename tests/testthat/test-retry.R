local_retry_settings <- function(env = parent.frame()) {
  withr::local_options(list(
    rxref.timeout = 60, rxref.max_tries = 3L, rxref.retry_messages = TRUE,
    rxref.rate_delay = 0, rxref.cache = cachem::cache_mem()
  ), .local_envir = env)
  rxref_stats_reset()
  withr::defer(rxref_stats_reset(), envir = env)
}

test_that("retry settings are validated before changing options", {
  local_retry_settings()
  expect_error(rxref_conf(timeout = Inf), "timeout")
  expect_error(rxref_conf(timeout = 0), "timeout")
  expect_error(rxref_conf(timeout = 2, max_tries = 1.5), "max_tries")
  expect_equal(rxref_conf()$timeout, 60)
  expect_error(rxref_conf(max_tries = 0), "max_tries")
  expect_error(rxref_conf(retry_messages = NA), "retry_messages")
  config <- rxref_conf(timeout = 4, max_tries = 1, retry_messages = FALSE)
  expect_identical(config$max_tries, 1L)
  expect_false(config$retry_messages)
  expect_equal(config$timeout, 4)
})

test_that("a recovered request is cached once and measured by attempt", {
  local_retry_settings()
  calls <- 0L
  waits <- numeric()
  rates <- 0L
  local_mocked_bindings(
    .rxref_rxnorm_version = function(...) list(rxnorm_version = "v", api_version = "1"),
    rx_sleep = function() rates <<- rates + 1L,
    .rxref_wait = function(seconds) waits <<- c(waits, seconds)
  )
  local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      expect_equal(req$options$timeout_ms, 60000)
      if (calls == 1L) httr2::resp_check_status(httr2::response(503L))
      httr2::response(body = charToRaw('{"ok":true}'))
    },
    .package = "httr2"
  )
  expect_message(first <- rx_get_json("/drugs"), "HTTP 503.*attempt 2 of 3")
  expect_true(first$ok)
  expect_identical(rx_get_json("/drugs"), first)
  expect_equal(calls, 2)
  expect_equal(rates, 2)
  expect_true(length(waits) == 1L && waits >= 2 && waits <= 3)
  s <- rxref_stats()
  expect_equal(s$cache_hits, 1)
  expect_equal(s$http_calls, 1)
  expect_equal(s$http_attempts, 2)
  expect_equal(s$http_retries, 1)
  expect_equal(s$http_attempt_failures, 1)
  expect_equal(s$http_failures, 0)
  expect_equal(s$http_successes, 1)
})

test_that("metadata timeouts exhaust attempts before the final error", {
  local_retry_settings()
  rxref_conf(retry_messages = FALSE)
  local_mocked_bindings(.rxref_wait = function(seconds) NULL)
  local_mocked_bindings(
    req_perform = function(...) stop(errorCondition("timeout", class = "httr2_timeout")),
    .package = "httr2"
  )
  expect_no_message(expect_error(
    rxclass_get_json_uncached("/version/ATC", metadata = TRUE),
    class = "rxref_timeout_error"
  ))
  s <- rxref_stats()
  expect_equal(s$request_type, "metadata")
  expect_equal(s$http_attempts, 3)
  expect_equal(s$http_attempt_failures, 3)
  expect_equal(s$http_retries, 2)
  expect_equal(s$http_failures, 1)
  rxref_conf(max_tries = 1)
  expect_error(rx_get_json_uncached("/drugs"), class = "rxref_timeout_error")
  expect_equal(sum(rxref_stats()$http_attempts), 4)
})

test_that("retry eligibility excludes permanent and parsing failures", {
  for (code in c(408, 429, 500, 502, 503, 504)) {
    expect_true(.rxref_can_retry(list(status_code = code)))
  }
  for (code in c(200, 400, 401, 403, 404, 422, 501)) {
    expect_false(.rxref_can_retry(list(status_code = code)))
  }
  transport <- function(kind) {
    errorCondition("connection", class = "rxref_connection_error",
                   parent = errorCondition("cause", class = kind))
  }
  expect_true(.rxref_can_retry(transport("curl_error_recv_error")))
  expect_false(.rxref_can_retry(transport("curl_error_peer_failed_verification")))
})

test_that("server delays take precedence and jitter preserves the R RNG", {
  error <- list(status_code = 429L)
  withr::local_seed(42)
  before <- .Random.seed
  expect_gte(.rxref_retry_delay(error, 1), 10)
  expect_gte(.rxref_retry_delay(error, 2), 20)
  expect_equal(.rxref_retry_delay(error, 3), 30)
  expect_identical(.Random.seed, before)

  error$parent <- list(resp = httr2::response(429, headers = list(
    Date = "Wed, 21 Oct 2015 07:28:00 GMT",
    `Retry-After` = "Wed, 21 Oct 2015 07:29:00 GMT"
  )))
  expect_equal(.rxref_retry_delay(error, 1), 60)
  error$parent$resp <- httr2::response(429, headers = list(`Retry-After` = "42"))
  expect_equal(.rxref_retry_delay(error, 1), 42)
})

test_that("excessive Retry-After preserves the error and prevents a retry", {
  local_retry_settings()
  local_mocked_bindings(
    req_perform = function(...) {
      httr2::resp_check_status(httr2::response(429, headers = list(`Retry-After` = "301")))
    },
    .package = "httr2"
  )
  local_mocked_bindings(.rxref_wait = function(...) stop("unexpected wait"))
  expect_error(rx_get_json_uncached("/drugs"), "300 seconds", class = "rxref_rate_limit_error")
  expect_equal(rxref_stats()$http_attempts, 1)
})

test_that("optional enrichment warns only after exhausting retries", {
  local_retry_settings()
  rxref_conf(retry_messages = FALSE)
  waits <- numeric()
  local_mocked_bindings(.rxref_wait = function(seconds) waits <<- c(waits, seconds))
  local_mocked_bindings(
    req_perform = function(...) httr2::response(503, headers = list(`Retry-After` = "45")),
    .package = "httr2"
  )
  expect_warning(
    value <- rx_try_optional_api(rx_get_json_uncached("/ndcstatus"), fallback = NA_character_),
    "Optional RxNorm"
  )
  expect_identical(value, NA_character_)
  expect_equal(waits, c(45, 45))
  expect_equal(rxref_stats()$http_failures, 1)
})
