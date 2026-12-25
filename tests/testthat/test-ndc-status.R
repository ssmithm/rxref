# Exercise the actual version and response caches with a mocked transport.
local_ndc_bulk_fixture <- function(.local_envir = parent.frame()) {
  withr::local_options(list(
    rxref.base_url = "https://example.org/bulk-tests/REST",
    rxref.cache = cachem::cache_mem(),
    rxref.version_check_interval = 900
  ), .local_envir = .local_envir)
  old_versions <- as.list(.rxref_version_env, all.names = TRUE)
  rm(list = ls(.rxref_version_env, all.names = TRUE), envir = .rxref_version_env)
  withr::defer({
    rm(list = ls(.rxref_version_env, all.names = TRUE), envir = .rxref_version_env)
    if (length(old_versions)) list2env(old_versions, envir = .rxref_version_env)
  }, envir = .local_envir)

  state <- new.env(parent = emptyenv())
  state$release <- "02-Nov-2026"
  state$api <- "3.1.358"
  state$calls <- character()
  state$active <- sprintf("%011d", 1:100)
  state$obsolete <- sprintf("%011d", 101:200)
  state$change_during_fetch <- FALSE
  state$fail <- FALSE
  state$malformed <- FALSE
  state$metadata_fail <- FALSE
  state$transport <- function(path, query = list(), base_url, metadata = FALSE) {
    if (path == "/version") {
      state$calls <- c(state$calls, "version")
      if (state$metadata_fail) return(list())
      return(list(version = state$release, apiVersion = state$api))
    }
    if (path == "/allNDCstatus") {
      state$calls <- c(state$calls, query$status)
      if (query$status == "OBSOLETE") {
        if (state$fail) rx_abort_api("Unavailable", class = "rxref_server_error")
        if (state$malformed) return(list(ndcList = list(ndc = "bad")))
        if (state$change_during_fetch) state$release <- "07-Dec-2026"
      }
      values <- switch(query$status, ACTIVE = state$active, OBSOLETE = state$obsolete,
                       stop("Unexpected bulk status"))
      return(list(ndcList = list(ndc = as.list(values))))
    }
    if (path == "/ndcstatus") {
      state$calls <- c(state$calls, query$ndc)
      value <- switch(query$ndc,
        "00000-0000-01" = "ACTIVE",
        "00000-0001-01" = "OBSOLETE",
        "00000-0002-01" = "ALIEN",
        "00000-0002-02" = "UNKNOWN",
        stop("Unexpected individual NDC: ", query$ndc)
      )
      return(list(ndcStatus = list(status = value)))
    }
    stop("Unexpected path: ", path)
  }
  state
}

ndc_bulk_calls <- function(state) {
  state$calls[state$calls %in% c("ACTIVE", "OBSOLETE")]
}

test_that("bulk status matches individual status and caches only extracted lists", {
  state <- local_ndc_bulk_fixture()
  local_mocked_bindings(rx_get_json_uncached = state$transport, .package = "rxref")
  ids <- c(state$active[1], state$obsolete[1], "00000000201", NA_character_,
           "", state$active[1], "00000000202")
  expected <- .rxref_ndc_status_values(ids, "individual", FALSE)
  expect_identical(expected, c("ACTIVE", "OBSOLETE", "ALIEN", NA_character_,
                               NA_character_, "ACTIVE", "UNKNOWN"))
  rxref_cache_clear()
  state$calls <- character()
  expect_identical(.rxref_ndc_status_values(ids, "bulk", FALSE), expected)
  expect_identical(ndc_bulk_calls(state), c("ACTIVE", "OBSOLETE"))
  expect_equal(sum(state$calls == "00000-0002-01"), 1L)
  expect_equal(sum(state$calls == "00000-0002-02"), 1L)
  expect_false(any(state$calls %in% c("00000-0000-01", "00000-0001-01")))
  # One entry for the pair, two for unmatched individual queries.
  expect_equal(length(rxref_cache()$keys()), 3L)
  version <- .rxref_rxnorm_version()
  key <- .rxref_ndc_bulk_key(.rxref_rxnorm_url(), version)
  expect_identical(rxref_cache()$get(key), list(ACTIVE = state$active, OBSOLETE = state$obsolete))
  expect_identical(.rxref_ndc_status_values(ids, "bulk", FALSE), expected)
  expect_identical(ndc_bulk_calls(state), c("ACTIVE", "OBSOLETE"))
})

test_that("none and all-missing inputs make no status or metadata requests", {
  local_mocked_bindings(
    rx_get_json_uncached = function(...) stop("Unexpected request"),
    .package = "rxref"
  )
  expect_identical(.rxref_ndc_status_values(c("00000000001", NA), "none", FALSE),
                   rep(NA_character_, 2))
  for (method in c("individual", "bulk", "none", "auto")) {
    expect_identical(.rxref_ndc_status_values(c(NA_character_, ""), method, FALSE),
                     rep(NA_character_, 2))
    expect_identical(.rxref_ndc_status_values(character(), method, FALSE), character())
  }
})

test_that("auto uses the unique NDC count and prefers a warm bulk cache", {
  state <- local_ndc_bulk_fixture()
  local_mocked_bindings(rx_get_json_uncached = state$transport, .package = "rxref")
  expect_identical(.rxref_ndc_status_values(rep(state$active[1], 100), "auto", FALSE),
                   rep("ACTIVE", 100))
  expect_length(ndc_bulk_calls(state), 0)
  expect_identical(.rxref_ndc_status_values(state$active, "auto", FALSE), rep("ACTIVE", 100))
  expect_identical(ndc_bulk_calls(state), c("ACTIVE", "OBSOLETE"))
  state$calls <- character()
  expect_identical(.rxref_ndc_status_values(state$obsolete[2], "auto", FALSE), "OBSOLETE")
  expect_length(state$calls, 0)
  rxref_cache_clear()
  expect_identical(.rxref_ndc_status_values(state$active[1], "auto", FALSE), "ACTIVE")
  expect_length(ndc_bulk_calls(state), 0)
})

test_that("bulk cache separates release, API version and server", {
  state <- local_ndc_bulk_fixture()
  local_mocked_bindings(rx_get_json_uncached = state$transport, .package = "rxref")
  id <- state$active[1]
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "ACTIVE")
  state$active <- setdiff(state$active, id)
  state$obsolete <- c(state$obsolete, id)
  state$release <- "07-Dec-2026"
  expect_warning(rxnorm_version(), class = "rxref_version_changed")
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "OBSOLETE")
  state$api <- "3.1.359"
  expect_warning(rxnorm_version(), class = "rxref_version_changed")
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "OBSOLETE")
  rxref_conf(base_url = "https://example.net/REST")
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "OBSOLETE")
  expect_identical(ndc_bulk_calls(state), rep(c("ACTIVE", "OBSOLETE"), 4))
})

test_that("bulk retrieval rejects release changes before caching the pair", {
  state <- local_ndc_bulk_fixture()
  local_mocked_bindings(rx_get_json_uncached = state$transport, .package = "rxref")
  state$change_during_fetch <- TRUE
  expect_error(suppressWarnings(.rxref_ndc_status_values(state$active[1], "bulk", FALSE)),
               class = "rxref_version_mismatch")
  expect_length(rxref_cache()$keys(), 0)
  state$change_during_fetch <- FALSE
  expect_identical(.rxref_ndc_status_values(state$active[1], "bulk", FALSE), "ACTIVE")
  expect_equal(length(rxref_cache()$keys()), 1)
})

test_that("failed, invalid, or overlapping bulk lists are not cached", {
  state <- local_ndc_bulk_fixture()
  local_mocked_bindings(rx_get_json_uncached = state$transport, .package = "rxref")
  state$fail <- TRUE
  expect_error(.rxref_ndc_status_values(state$active[1], "bulk", FALSE),
               class = "rxref_server_error")
  expect_length(rxref_cache()$keys(), 0)
  state$fail <- FALSE
  state$malformed <- TRUE
  expect_error(.rxref_ndc_status_values(state$active[1], "bulk", FALSE),
               class = "rxref_response_error")
  expect_length(rxref_cache()$keys(), 0)
  state$malformed <- FALSE
  state$obsolete <- c(state$obsolete, state$active[1])
  expect_error(.rxref_ndc_status_values(state$active[1], "bulk", FALSE),
               class = "rxref_response_error")
  expect_length(rxref_cache()$keys(), 0)
})

test_that("bulk cache honors disk, clear and disabled cache configurations", {
  state <- local_ndc_bulk_fixture()
  local_mocked_bindings(rx_get_json_uncached = state$transport, .package = "rxref")
  dir <- withr::local_tempdir()
  rxref_cache_use_disk(dir = dir)
  id <- state$active[1]
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "ACTIVE")
  rxref_cache_use_disk(dir = dir)
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "ACTIVE")
  expect_length(ndc_bulk_calls(state), 2)
  rxref_cache_clear()
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "ACTIVE")
  expect_length(ndc_bulk_calls(state), 4)
  rxref_cache_disable()
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "ACTIVE")
  # cachem expiry is time based; wait briefly before a second lookup.
  Sys.sleep(0.02)
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "ACTIVE")
  expect_length(ndc_bulk_calls(state), 8)
})

test_that("missing version metadata stops bulk retrieval", {
  state <- local_ndc_bulk_fixture()
  local_mocked_bindings(rx_get_json_uncached = state$transport, .package = "rxref")
  state$metadata_fail <- TRUE
  expect_error(.rxref_ndc_status_values(state$active[1], "bulk", FALSE),
               class = "rxref_version_error")
  expect_length(ndc_bulk_calls(state), 0)
})

test_that("mapping methods preserve rows, ordering and status filtering", {
  state <- local_ndc_bulk_fixture()
  transport <- state$transport
  local_mocked_bindings(
    rx_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      if (path == "/rxcui/100/allhistoricalndcs") {
        expect_equal(query$history, 2)
        return(list(historicalNdcConcept = list(historicalNdcTime = list(
          list(rxcui = "100", ndcTime = list(
            list(ndc = state$active[1], startDate = "202001", endDate = "202101"),
            list(ndc = state$active[1], startDate = "202201", endDate = "202301"),
            list(ndc = state$obsolete[1], startDate = "201001", endDate = "201101")
          )), list(rxcui = "99", ndcTime = list(
            list(ndc = "00000000201", startDate = "201201", endDate = "201301")
          ))
        ))))
      }
      transport(path, query, base_url, metadata)
    }, .package = "rxref"
  )
  args <- list(x = "100", history = "all", show_progress = FALSE)
  individual <- do.call(map_rxcui_to_ndc, c(args, list(status_method = "individual")))
  expect_identical(do.call(map_rxcui_to_ndc, args), individual)
  expect_identical(do.call(map_rxcui_to_ndc, c(args, list(status_method = "bulk"))), individual)
  expect_identical(do.call(map_rxcui_to_ndc, c(args, list(status_method = "auto"))), individual)
  state$calls <- character()
  none <- do.call(map_rxcui_to_ndc, c(args, list(status_method = "none")))
  expect_identical(none, dplyr::mutate(individual, ndc_status = NA_character_))
  expect_length(state$calls, 0)
  expect_identical(do.call(map_rxcui_to_ndc, c(args, list(status = "obsolete", status_method = "bulk"))),
                   individual[individual$ndc_status == "OBSOLETE", ])
})

test_that("none rejects non-NULL filters before mapping begins", {
  local_mocked_bindings(rx_get_json = function(...) stop("Unexpected request"), .package = "rxref")
  expect_error(map_rxcui_to_ndc("100", status = "ACTIVE", status_method = "none"), "non-NULL status filter")
  expect_error(map_to(character(), to = "ndc", status = "ACTIVE", status_method = "none"), "non-NULL status filter")
  expect_error(search_drug("test", return = "both", ndc_status = "ACTIVE", status_method = "none"), "non-NULL status filter")
})

test_that("search_drug forwards status_method by name without changing dots", {
  local_mocked_bindings(
    find_ingredients = function(term, show_progress) tibble::tibble(rxcui = "10"),
    products_for_ingredients = function(ingredient_rxcui, ttys, route, show_progress, ...) {
      expect_identical(list(...)$include_combos, FALSE)
      tibble::tibble(ingredient_rxcui = "10", product_rxcui = "100", tty = "SCD")
    },
    map_rxcui_to_ndc = function(x, status, show_progress, status_method) {
      expect_identical(status_method, "none")
      tibble::tibble(rxcui = x, ndc11 = "00000000001", ndc_status = NA_character_)
    }, .package = "rxref"
  )
  out <- search_drug("test", return = "ndc", status_method = "none",
                     include_combos = FALSE, show_progress = FALSE)
  expect_identical(out$ndc_status, NA_character_)
  expect_identical(out$ndc11, "00000000001")
})

test_that("bulk fallback preserves optional errors and detects version changes", {
  state <- local_ndc_bulk_fixture()
  transport <- state$transport
  change <- FALSE
  local_mocked_bindings(
    rx_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      if (path == "/ndcstatus") {
        if (!change) rx_abort_api("Temporary failure", class = "rxref_server_error")
        state$release <- "07-Dec-2026"
      }
      transport(path, query, base_url, metadata)
    }, .package = "rxref"
  )
  ids <- c(state$active[1], "00000000201")
  expect_warning(out <- .rxref_ndc_status_values(ids, "bulk", FALSE),
                 "Could not retrieve NDC status")
  expect_identical(out, c("ACTIVE", NA_character_))
  change <- TRUE
  expect_error(suppressWarnings(.rxref_ndc_status_values(ids, "bulk", FALSE)),
               class = "rxref_version_mismatch")
})

test_that("auto and bulk refresh expired release metadata", {
  state <- local_ndc_bulk_fixture()
  local_mocked_bindings(rx_get_json_uncached = state$transport, .package = "rxref")
  rxref_conf(version_check_interval = 0)
  id <- state$active[1]
  expect_identical(.rxref_ndc_status_values(id, "bulk", FALSE), "ACTIVE")
  state$active <- setdiff(state$active, id)
  state$obsolete <- c(state$obsolete, id)
  state$release <- "07-Dec-2026"
  expect_warning(out <- .rxref_ndc_status_values(id, "bulk", FALSE),
                 class = "rxref_version_changed")
  expect_identical(out, "OBSOLETE")
  expect_identical(ndc_bulk_calls(state), rep(c("ACTIVE", "OBSOLETE"), 2))
})

test_that("historical defaults select bulk at 100 distinct NDCs", {
  state <- local_ndc_bulk_fixture()
  lookups <- 0L
  local_mocked_bindings(
    rx_get_json_uncached = state$transport,
    rx_get_json = function(path, query) {
      if (path != "/ndcstatus") stop("Unexpected endpoint")
      lookups <<- lookups + 1L
      list(ndcStatus = list(status = "ACTIVE"))
    }
  )
  ids <- c(state$active, state$obsolete[1])
  for (history in c("direct", "all")) {
    method <- .rxref_resolve_status_method(NULL, history)
    for (n in c(99L, 100L, 101L)) {
      rxref_cache_clear()
      state$calls <- character()
      lookups <- 0L
      values <- .rxref_ndc_status_values(ids[seq_len(n)], method, FALSE, history)
      expect_length(values, n)
      expect_equal(lookups, if (n < 100L) n else 0L)
      expect_length(ndc_bulk_calls(state), if (n < 100L) 0L else 2L)
    }
  }

  rxref_cache_clear()
  lookups <- 0L
  repeated <- rep(ids[1:10], 100)
  expect_identical(.rxref_ndc_status_values(repeated, "auto", FALSE, "all"),
                   rep("ACTIVE", 1000))
  expect_equal(lookups, 10L)
  lookups <- 0L
  expect_length(.rxref_ndc_status_values(ids, "individual", FALSE, "all"), 101L)
  expect_equal(lookups, 101L)
})

test_that("bulk fallback looks up each unmatched NDC once", {
  state <- local_ndc_bulk_fixture()
  lookups <- 0L
  local_mocked_bindings(
    rx_get_json_uncached = state$transport,
    rx_get_json = function(path, query) {
      lookups <<- lookups + 1L
      state$transport(path, query)
    }
  )
  ids <- c("00000000201", state$active[1], "00000000201")
  expect_identical(.rxref_ndc_status_values(ids, "bulk", FALSE),
                   c("ALIEN", "ACTIVE", "ALIEN"))
  expect_equal(lookups, 1L)
})

test_that("automatic bulk failure explains the individual option and stops", {
  state <- local_ndc_bulk_fixture()
  state$fail <- TRUE
  local_mocked_bindings(
    rx_get_json_uncached = state$transport,
    rx_get_json = function(...) stop("Unexpected individual fallback")
  )
  expect_error(
    .rxref_ndc_status_values(state$active, "auto", FALSE, "direct"),
    'status_method = "individual"', class = "rxref_server_error"
  )
  expect_length(rxref_cache()$keys(), 0)
})

test_that("bulk progress distinguishes downloads, cached lists and fallback", {
  state <- local_ndc_bulk_fixture()
  local_mocked_bindings(rx_get_json_uncached = state$transport)
  ids <- c(state$active[1], rep("00000000201", 2))
  cold <- capture_progress_messages(
    result <- .rxref_ndc_status_values(ids, "bulk", TRUE)
  )
  warm <- capture_progress_messages(
    repeated <- .rxref_ndc_status_values(ids, "bulk", TRUE)
  )
  expect_identical(result, repeated)
  expect_match(cold[1], "Retrieving bulk")
  expect_match(warm[1], "Using cached bulk")
  expect_match(warm[3], "1 distinct")
  expect_match(warm[4], "Finished assigning")
  expect_silent(.rxref_ndc_status_values(ids, "bulk", FALSE))
  expect_silent(.rxref_ndc_status_values(ids, "none", TRUE))
})
