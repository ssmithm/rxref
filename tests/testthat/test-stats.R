# All tests are offline. Exercise the real cache and instrumented transport.
local_stats_fixture <- function(.local_envir = parent.frame()) {
  withr::local_options(list(
    rxref.base_url = "https://example.org/stats-tests/REST",
    rxref.rxclass_base_url = "https://example.org/stats-tests/REST/rxclass",
    rxref.cache = cachem::cache_mem(), rxref.rate_delay = 0
  ), .local_envir = .local_envir)
  rxref_stats_reset()
  withr::defer(rxref_stats_reset(), envir = .local_envir)
}

stats_version_fixture <- function(...) {
  list(rxnorm_version = "07-Dec-2026", api_version = "3.1.358")
}

test_that("stats starts and resets with a typed empty schema", {
  local_stats_fixture()
  x <- rxref_stats()
  expect_s3_class(x, "tbl_df")
  expect_equal(nrow(x), 0L)
  expect_type(x$endpoint, "character")
  expect_type(x$http_calls, "double")
})

test_that("cache hits, misses and HTTP calls are counted by endpoint", {
  local_stats_fixture()
  local_mocked_bindings(
    .rxref_rxnorm_version = stats_version_fixture,
    rx_perform_json = function(req, service) list(value = req$url),
    .package = "rxref"
  )
  first <- rx_get_json("/rxcui/123/properties")
  expect_identical(rx_get_json("/rxcui/123/properties"), first)
  rx_get_json("/rxcui/456/properties")
  x <- rxref_stats()
  expect_equal(nrow(x), 1L)
  expect_identical(x$endpoint, "/rxcui/{rxcui}/properties")
  expect_equal(x$cache_hits, 1)
  expect_equal(x$cache_misses, 2)
  expect_equal(x$http_calls, 2)
  expect_equal(x$http_successes, 2)
  expect_equal(x$http_failures, 0)
  expect_true(all(x$cache_read_sec >= 0 & x$http_elapsed_sec >= 0))
  keys <- rxref_cache()$keys()
  rxref_stats_reset()
  expect_identical(rxref_cache()$keys(), keys)
  expect_identical(rx_get_json("/rxcui/123/properties"), first)
  expect_equal(rxref_stats()$cache_hits, 1)
  expect_equal(rxref_stats()$http_calls, 0)
})

test_that("instrumentation retains existing memoise cache keys", {
  local_stats_fixture()
  local_mocked_bindings(
    .rxref_rxnorm_version = stats_version_fixture,
    rx_get_json_uncached = function(...) list(value = 123),
    .package = "rxref"
  )
  # Exact original v0.6.0 memoised body and arguments.
  legacy <- memoise::memoise(
    function(path, query, base_url, version_key) {
      rx_get_json_uncached(path, query, base_url)
    }, cache = rxref_cache()
  )
  expected <- legacy(path = "/drugs", query = list(name = "test"),
                     base_url = .rxref_rxnorm_url(),
                     version_key = list(service = "RxNorm", version = "07-Dec-2026",
                                        api_version = "3.1.358"))
  expect_identical(rx_get_json("/drugs", list(name = "test")), expected)
  expect_equal(rxref_stats()$cache_hits, 1)
  expect_equal(rxref_stats()$cache_misses, 0)
  expect_length(rxref_cache()$keys(), 1)
})

test_that("failed transport is counted, not cached, and context is restored", {
  local_stats_fixture()
  fail <- TRUE
  local_mocked_bindings(
    .rxref_rxnorm_version = stats_version_fixture,
    rx_perform_json = function(req, service) {
      if (fail) stop("simulated failure")
      list(value = 1)
    }, .package = "rxref"
  )
  expect_error(rx_get_json("/drugs"), "simulated failure")
  expect_null(.rxref_stats_context$bucket)
  expect_length(rxref_cache()$keys(), 0)
  fail <- FALSE
  expect_equal(rx_get_json("/drugs")$value, 1)
  x <- rxref_stats()
  expect_equal(x$cache_misses, 2)
  expect_equal(x$http_calls, 2)
  expect_equal(x$http_failures, 1)
  expect_equal(x$http_successes, 1)
})

test_that("metadata and uncached RxClass calls are separate from cache reads", {
  local_stats_fixture()
  local_mocked_bindings(
    rx_perform_json = function(req, service) list(value = 1),
    .rxref_rxclass_cache_key = function(path, query, base_url) {
      if (is.null(query$relaSource)) return(NULL)
      list(service = "RxClass", rxnorm_version = "07-Dec-2026",
           rela_source = "ATC", source_version = "2026_01_01")
    }, .package = "rxref"
  )
  rx_get_json_uncached("/version", metadata = TRUE)
  rxclass_get_json_uncached("/version/ATC", metadata = TRUE)
  rxclass_get_json("/class/byRxcui")
  rxclass_get_json("/class/byRxcui", list(relaSource = "ATC"))
  rxclass_get_json("/class/byRxcui", list(relaSource = "ATC"))
  x <- rxref_stats()
  m <- x[x$request_type == "metadata", ]
  expect_equal(sum(m$http_calls), 2)
  expect_equal(sum(m$cache_hits + m$cache_misses), 0)
  d <- x[x$service == "RxClass" & x$request_type == "data", ]
  expect_equal(d$http_calls, 2)
  expect_equal(d$cache_hits, 1)
  expect_equal(d$cache_misses, 1)
})

test_that("compact bulk cache lookup is counted separately", {
  local_stats_fixture()
  local_mocked_bindings(
    .rxref_rxnorm_version = stats_version_fixture,
    rx_perform_json = function(req, service) {
      if (grepl("status=ACTIVE", req$url, fixed = TRUE)) {
        return(list(ndcList = list(ndc = list("00000000001"))))
      }
      if (grepl("status=OBSOLETE", req$url, fixed = TRUE)) {
        return(list(ndcList = list(ndc = list("00000000002"))))
      }
      stop("Unexpected request")
    }, .package = "rxref"
  )
  ids <- c("00000000001", "00000000002")
  expected <- c("ACTIVE", "OBSOLETE")
  expect_identical(.rxref_ndc_status_values(ids, "bulk", FALSE), expected)
  expect_identical(.rxref_ndc_status_values(ids, "bulk", FALSE), expected)
  x <- rxref_stats()
  b <- x[x$request_type == "bulk_cache", ]
  d <- x[x$request_type == "data", ]
  expect_equal(b$cache_hits, 1)
  expect_equal(b$cache_misses, 1)
  expect_equal(b$http_calls, 0)
  expect_equal(d$http_calls, 2)
  expect_equal(d$cache_hits + d$cache_misses, 0)
})

test_that("cache read errors are not counted as misses", {
  local_stats_fixture()
  cache <- list(get = function(key) stop("cache failure"))
  bucket <- .rxref_stats_bucket("RxNorm", "/drugs")
  expect_error(.rxref_stats_cache_get(cache, "abc", bucket), "cache failure")
  x <- rxref_stats()
  expect_equal(x$cache_errors, 1)
  expect_equal(x$cache_hits + x$cache_misses + x$http_calls, 0)
})
