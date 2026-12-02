# Mock the uncached transport, not rx_get_json(), so the real version-aware
# cache logic is exercised without accessing the network.

local_version_test_options <- function(url, interval = 900,
                                       .local_envir = parent.frame()) {
  withr::local_options(
    list(rxref.base_url = paste0("https://example.org/", url, "/REST"),
         rxref.rxclass_base_url = paste0("https://example.org/", url, "/REST/rxclass"),
         rxref.cache = cachem::cache_mem(),
         rxref.version_check_interval = interval),
    .local_envir = .local_envir
  )
  # Keep tests isolated even when rerun within the same R session.
  old_version_keys <- as.list(.rxref_version_env, all.names = TRUE)
  rm(list = ls(.rxref_version_env, all.names = TRUE), envir = .rxref_version_env)
  withr::defer({
    rm(list = ls(.rxref_version_env, all.names = TRUE), envir = .rxref_version_env)
    if (length(old_version_keys)) {
      list2env(old_version_keys, envir = .rxref_version_env)
    }
  }, envir = .local_envir)
}

test_that("RxNorm version checks are fresh and use the configured URL", {
  local_version_test_options("metadata")
  calls <- 0L
  local_mocked_bindings(
    rx_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      calls <<- calls + 1L
      expect_identical(path, "/version")
      expect_identical(base_url, getOption("rxref.base_url"))
      expect_true(metadata)
      list(version = "02-Nov-2026", apiVersion = "3.1.357")
    },
    .package = "rxref"
  )

  expect_named(rxnorm_version(), c("rxnorm_version", "api_version"))
  expect_identical(rxnorm_version()$rxnorm_version, "02-Nov-2026")
  expect_equal(calls, 2L)
  expect_equal(length(rxref_cache()$keys()), 0L)
})

test_that("RxNorm cache separates release, API version, URL and query", {
  local_version_test_options("cache")
  release <- "02-Nov-2026"
  api <- "3.1.357"
  metadata_calls <- 0L
  data_calls <- 0L
  local_mocked_bindings(
    rx_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      if (path == "/version") {
        metadata_calls <<- metadata_calls + 1L
        return(list(version = release, apiVersion = api))
      }
      data_calls <<- data_calls + 1L
      list(release = release, api = api, url = base_url, query = query)
    },
    .package = "rxref"
  )
  a <- rx_get_json("/drugs", list(name = "lisinopril"))
  expect_identical(rx_get_json("/drugs", list(name = "lisinopril")), a)
  expect_equal(metadata_calls, 1L)
  expect_equal(data_calls, 1L)
  rx_get_json("/drugs", list(name = "amlodipine"))
  expect_equal(data_calls, 2L)

  release <- "07-Dec-2026"
  expect_warning(rxnorm_version(), class = "rxref_version_changed")
  b <- rx_get_json("/drugs", list(name = "lisinopril"))
  expect_identical(b$release, release)
  expect_equal(data_calls, 3L)

  api <- "3.1.358"
  expect_warning(rxnorm_version(), class = "rxref_version_changed")
  expect_identical(rx_get_json("/drugs", list(name = "lisinopril"))$api, api)
  expect_equal(data_calls, 4L)

  rxref_conf(base_url = "https://example.net/REST")
  expect_identical(rx_get_json("/drugs", list(name = "lisinopril"))$url,
                   "https://example.net/REST")
  expect_equal(data_calls, 5L)
})

test_that("expired metadata refreshes before using cached data", {
  local_version_test_options("expired", interval = 0)
  release <- "02-Nov-2026"
  local_mocked_bindings(
    rx_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      if (path == "/version") return(list(version = release, apiVersion = "3.1.357"))
      list(release = release)
    },
    .package = "rxref"
  )
  expect_identical(rx_get_json("/drugs")$release, release)
  release <- "07-Dec-2026"
  expect_warning(out <- rx_get_json("/drugs"), class = "rxref_version_changed")
  expect_identical(out$release, release)
})

test_that("missing or failed RxNorm metadata cannot be used for cached data", {
  local_version_test_options("failed")
  fail <- FALSE
  local_mocked_bindings(
    rx_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      if (path == "/version") {
        if (fail) return(list(version = "02-Nov-2026"))
        return(list(version = "02-Nov-2026", apiVersion = "3.1.357"))
      }
      list(value = 1)
    },
    .package = "rxref"
  )
  expect_equal(rx_get_json("/drugs")$value, 1)
  fail <- TRUE
  expect_error(rxnorm_version(), class = "rxref_version_error")
  expect_error(rx_get_json("/drugs"), class = "rxref_version_error")
  expect_error(rx_try_optional_api(rx_get_json("/drugs"), fallback = NULL),
               class = "rxref_version_error")
})

test_that("RxClass source versions preserve rolling and unavailable metadata", {
  local_version_test_options("class-versions")
  calls <- character()
  local_mocked_bindings(
    rxclass_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      calls <<- c(calls, path)
      expect_true(metadata)
      expect_identical(base_url, getOption("rxref.rxclass_base_url"))
      if (path == "/version/ATC") return(list(relaSourceVersion = "2026_01_01"))
      list()
    },
    .package = "rxref"
  )
  out <- rxclass_version(c("atc", "DAILYMED", "MEDRT", "ATC"))
  expect_identical(out$rela_source, c("ATC", "DAILYMED", "MEDRT"))
  expect_identical(out$version, c("2026_01_01", NA_character_, NA_character_))
  expect_identical(out$version_status, c("versioned", "rolling", "unavailable"))
  expect_identical(calls, c("/version/ATC", "/version/MEDRT"))
})

test_that("RxClass cache separates source releases and bypasses unversioned queries", {
  local_version_test_options("class-cache")
  norm <- "02-Nov-2026"
  atc <- "2026_01_01"
  calls <- 0L
  local_mocked_bindings(
    rxclass_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      if (path == "/version/RXNORM") return(list(relaSourceVersion = norm))
      if (path == "/version/ATC") return(list(relaSourceVersion = atc))
      if (path == "/version/MEDRT") return(list())
      calls <<- calls + 1L
      list(call = calls, norm = norm, atc = atc, url = base_url)
    },
    .package = "rxref"
  )
  q <- list(rxcui = "29046", relaSource = "ATC")
  a <- rxclass_get_json("/class/byRxcui", q)
  expect_identical(rxclass_get_json("/class/byRxcui", q), a)
  expect_equal(calls, 1L)

  atc <- "2027_01_01"
  expect_warning(rxclass_version("ATC"), class = "rxref_version_changed")
  expect_identical(rxclass_get_json("/class/byRxcui", q)$atc, atc)
  norm <- "07-Dec-2026"
  expect_warning(rxclass_version("RXNORM"), class = "rxref_version_changed")
  expect_identical(rxclass_get_json("/class/byRxcui", q)$norm, norm)
  expect_equal(calls, 3L)

  rxref_conf(rxclass_base_url = "https://example.net/REST/rxclass")
  expect_identical(rxclass_get_json("/class/byRxcui", q)$url,
                   "https://example.net/REST/rxclass")
  expect_equal(calls, 4L)

  for (source in c("DAILYMED", "MEDRT", "UNRECOGNIZED")) {
    q$relaSource <- source
    first <- rxclass_get_json("/class/byRxcui", q)
    expect_false(identical(rxclass_get_json("/class/byRxcui", q), first))
  }
  q$relaSource <- NULL
  first <- rxclass_get_json("/class/byRxcui", q)
  expect_false(identical(rxclass_get_json("/class/byRxcui", q), first))
  expect_equal(calls, 12L)
})

test_that("provenance records versions and detects changes", {
  local_version_test_options("provenance")
  release <- "02-Nov-2026"
  atc <- "2026_01_01"
  local_mocked_bindings(
    rx_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      list(version = release, apiVersion = "3.1.357")
    },
    rxclass_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      list(relaSourceVersion = if (path == "/version/RXNORM") release else atc)
    },
    .package = "rxref"
  )
  p <- rxref_provenance(rela_sources = "ATC")
  expect_identical(p$rxnorm_version, release)
  expect_identical(p$rxclass_versions$rela_source, c("RXNORM", "ATC"))
  expect_identical(p$rxclass_versions$version, c(release, atc))
  expect_true(rxref_check_version(p))

  atc <- "2027_01_01"
  expect_error(suppressWarnings(rxref_check_version(p)), class = "rxref_version_mismatch")
  p <- rxref_provenance()
  expect_null(p$rxclass_versions)
  release <- "07-Dec-2026"
  expect_error(suppressWarnings(rxref_check_version(p)), class = "rxref_version_mismatch")
})

test_that("rolling sources cannot be verified", {
  local_version_test_options("rolling")
  local_mocked_bindings(
    rx_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      list(version = "02-Nov-2026", apiVersion = "3.1.357")
    },
    rxclass_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      list(relaSourceVersion = "02-Nov-2026")
    },
    .package = "rxref"
  )
  p <- rxref_provenance("DAILYMED")
  expect_warning(out <- rxref_check_version(p), class = "rxref_version_unverifiable")
  expect_identical(out, NA)
})

test_that("version check interval is validated and can be configured", {
  local_version_test_options("config")
  expect_equal(rxref_conf(version_check_interval = 60)$version_check_interval, 60)
  expect_error(rxref_conf(version_check_interval = -1), "non-negative")
  expect_error(rxref_conf(version_check_interval = Inf), "finite")
  expect_equal(rxref_conf()$version_check_interval, 60)
})
