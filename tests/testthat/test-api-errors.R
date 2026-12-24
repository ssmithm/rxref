test_that("rx_abort_api creates rxref API errors", {
  expect_error(
    rx_abort_api("Test error.", class = "rxref_test_error"),
    class = "rxref_test_error"
  )

  expect_error(
    rx_abort_api("Test error.", class = "rxref_test_error"),
    class = "rxref_api_error"
  )
})

test_that("rx_perform_json() gives a friendly error for 429 responses", {
  req <- httr2::request("https://example.com")

  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(status_code = 429)
    },
    .package = "httr2"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    class = "rxref_rate_limit_error"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    regexp = "rate-limited"
  )
})

test_that("rx_perform_json() gives a friendly error for 404 responses", {
  req <- httr2::request("https://example.com")

  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(status_code = 404)
    },
    .package = "httr2"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    class = "rxref_not_found_error"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    regexp = "status 404"
  )
})

test_that("rx_perform_json() gives a friendly error for 500 responses", {
  req <- httr2::request("https://example.com")

  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(status_code = 500)
    },
    .package = "httr2"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    class = "rxref_server_error"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    regexp = "temporary server-side issue"
  )
})

test_that("rx_perform_json() gives a friendly error for other 400 responses", {
  req <- httr2::request("https://example.com")

  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(status_code = 400)
    },
    .package = "httr2"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    class = "rxref_http_error"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    regexp = "unsuccessful response"
  )
})

test_that("rx_perform_json() gives a friendly error for connection failures", {
  req <- httr2::request("https://example.com")

  local_mocked_bindings(
    req_perform = function(req, ...) {
      stop("Could not resolve host")
    },
    .package = "httr2"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    class = "rxref_connection_error"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    regexp = "could not connect"
  )
})

test_that("rx_perform_json() gives a friendly error for malformed JSON", {
  req <- httr2::request("https://example.com")

  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(
        status_code = 200,
        body = charToRaw("{not valid json")
      )
    },
    .package = "httr2"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    class = "rxref_json_error"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    regexp = "could not be parsed"
  )
})

test_that("rx_perform_json() gives a friendly error for empty response bodies", {
  req <- httr2::request("https://example.com")

  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(
        status_code = 200,
        body = charToRaw("")
      )
    },
    .package = "httr2"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    class = "rxref_empty_response_error"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    regexp = "response was empty"
  )
})

test_that("rx_perform_json() parses successful JSON responses", {
  req <- httr2::request("https://example.com")

  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(
        status_code = 200,
        body = charToRaw('{"idGroup":{"rxnormId":["123"]}}')
      )
    },
    .package = "httr2"
  )

  out <- rx_perform_json(req, service = "RxNorm")

  expect_type(out, "list")
  expect_equal(out$idGroup$rxnormId[[1]], "123")
})

test_that("specific API errors inherit from rxref_api_error", {
  req <- httr2::request("https://example.com")

  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(status_code = 429)
    },
    .package = "httr2"
  )

  expect_error(
    rx_perform_json(req, service = "RxNorm"),
    class = "rxref_api_error"
  )
})

test_that("rx_try_optional_api returns fallback for optional API failures", {
  expect_warning(
    out <- rx_try_optional_api(
      rx_abort_api("boom", class = "rxref_server_error"),
      fallback = "fallback",
      context = "Testing optional request"
    ),
    "Testing optional request"
  )

  expect_equal(out, "fallback")
})

test_that("rx_try_optional_api handles not-found errors without warning", {
  expect_no_warning(
    out <- rx_try_optional_api(
      rx_abort_api("not found", class = "rxref_not_found_error"),
      fallback = NULL,
      context = "Testing optional request"
    )
  )

  expect_null(out)
})

test_that("rx_abort_api creates rxref_api_error subclass", {
  expect_error(
    rx_abort_api("bad", class = "rxref_rate_limit_error"),
    class = "rxref_rate_limit_error"
  )

  expect_error(
    rx_abort_api("bad", class = "rxref_rate_limit_error"),
    class = "rxref_api_error"
  )
})

test_that("httr2 status errors retain the response, context and failure counts", {
  withr::local_options(list(rxref.rate_delay = 0, rxref.max_tries = 1L))
  rxref_stats_reset()
  withr::defer(rxref_stats_reset())
  code <- 400L
  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::resp_check_status(httr2::response(status_code = code))
    },
    .package = "httr2"
  )

  classes <- c("rxref_http_error", "rxref_not_found_error",
               "rxref_rate_limit_error", "rxref_server_error")
  for (i in seq_along(classes)) {
    code <- c(400L, 404L, 429L, 503L)[i]
    e <- tryCatch(
      rx_get_json_uncached("/ndcstatus", list(ndc = "51138-0468-30", token = "secret")),
      error = identity
    )
    expect_s3_class(e, classes[i])
    expect_s3_class(e$parent, "httr2_http")
    expect_identical(e$status_code, code)
    expect_identical(e$service, "RxNorm")
    expect_identical(e$endpoint, "/ndcstatus")
    expect_match(e$message, "ndc=51138-0468-30")
    expect_false(grepl("secret", e$message))
  }
  stats <- rxref_stats()
  expect_equal(stats$http_calls, 4)
  expect_equal(stats$http_failures, 4)
  expect_equal(stats$http_successes, 0)
})

test_that("nested timeouts retain connection compatibility and metadata context", {
  withr::local_options(list(rxref.rate_delay = 0, rxref.max_tries = 1L))
  rxref_stats_reset()
  withr::defer(rxref_stats_reset())
  cause <- errorCondition("Slow transfer", class = "curl_error_operation_timedout")
  failure <- errorCondition("Request failed", class = "httr2_failure", parent = cause)
  local_mocked_bindings(req_perform = function(...) stop(failure), .package = "httr2")
  e <- tryCatch(rxclass_get_json_uncached("/version/ATC", metadata = TRUE),
                error = identity)
  expect_s3_class(e, "rxref_timeout_error")
  expect_s3_class(e, "rxref_connection_error")
  expect_identical(e$parent, failure)
  expect_true(is.na(e$status_code))
  expect_match(e$message, "/version/ATC")
  expect_identical(e$service, "RxClass")
  expect_equal(rxref_stats()$http_failures, 1)
  expect_equal(rxref_stats()$request_type, "metadata")
})

test_that("body errors retain HTTP success status and RxCUI context", {
  withr::local_options(list(rxref.rate_delay = 0, rxref.max_tries = 1L))
  rxref_stats_reset()
  withr::defer(rxref_stats_reset())
  body <- "{"
  local_mocked_bindings(
    req_perform = function(...) httr2::response(status_code = 200L, body = charToRaw(body)),
    .package = "httr2"
  )
  fetch <- function() rx_get_json_uncached("/rxcui/200032/allhistoricalndcs")
  e <- tryCatch(fetch(), error = identity)
  expect_s3_class(e, "rxref_json_error")
  expect_identical(e$status_code, 200L)
  expect_match(e$message, "/rxcui/200032/")
  expect_true(inherits(e$parent, "error"))
  body <- "  "
  expect_error(fetch(), class = "rxref_empty_response_error")
  expect_equal(rxref_stats()$http_failures, 2)
})

test_that("unreadable responses preserve their cause", {
  cause <- simpleError("decoding failed")
  local_mocked_bindings(
    req_perform = function(...) httr2::response(status_code = 200L),
    resp_body_string = function(...) stop(cause),
    .package = "httr2"
  )
  e <- tryCatch(rx_perform_json(httr2::request("https://example.org")), error = identity)
  expect_s3_class(e, "rxref_response_error")
  expect_identical(e$parent, cause)
  expect_identical(e$status_code, 200L)
})

test_that("unrelated request errors are not downgraded by optional lookups", {
  local_mocked_bindings(req_perform = function(...) stop("unexpected bug"),
                        .package = "httr2")
  expect_error(
    rx_try_optional_api(rx_perform_json(httr2::request("https://example.org"))),
    "unexpected bug"
  )
})
