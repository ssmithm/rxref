test_that("active mapping defaults to endpoint-derived status without status calls", {
  calls <- character()
  local_mocked_bindings(
    rx_get_json = function(path, query = list()) {
      calls <<- c(calls, path)
      if (path == "/rxcui/100/ndcs") {
        return(list(ndcGroup = list(ndcList = list(
          ndc = c("00002080001", "00002080002")
        ))))
      }
      if (path == "/rxcui/200/ndcs") return(list())
      stop("Unexpected request: ", path)
    },
    rx_get_json_uncached = function(...) stop("Unexpected status or metadata request"),
    .package = "rxref"
  )

  ids <- c("100", "200", NA_character_, "")
  expected <- tibble::tibble(
    rxcui = c("100", "100", "200", NA_character_, ""),
    ndc11 = c("00002080001", "00002080002", NA, NA, NA),
    ndc_status = c("ACTIVE", "ACTIVE", NA, NA, NA)
  )
  expect_identical(map_rxcui_to_ndc(ids, show_progress = FALSE), expected)
  expect_identical(calls, c("/rxcui/100/ndcs", "/rxcui/200/ndcs"))
  expect_identical(map_to(ids, to = "ndc", status_method = "auto",
                          show_progress = FALSE), expected)
  expect_identical(map_rxcui_to_ndc(ids, status_method = "none",
                                    show_progress = FALSE),
                   dplyr::mutate(expected, ndc_status = NA_character_))
  expect_identical(map_rxcui_to_ndc(ids, status = "active", show_progress = FALSE),
                   expected[c(1, 2, 4, 5), ])
  # Keep legacy behavior for missing or empty input RxCUIs under filtering.
  expect_identical(map_rxcui_to_ndc(ids, status = "OBSOLETE", show_progress = FALSE),
                   expected[4:5, ])
  expect_identical(map_rxcui_to_ndc(character(), show_progress = FALSE), tibble::tibble())
})


test_that("active optimization verifies unexpected nonempty code formats individually", {
  calls <- character()
  local_mocked_bindings(
    rx_get_json = function(path, query = list()) {
      if (path == "/ndcstatus") {
        calls <<- c(calls, query$ndc)
        return(list(ndcStatus = list(status = "UNKNOWN")))
      }
      stop("Unexpected request: ", path)
    },
    .package = "rxref"
  )
  expect_identical(
    .rxref_ndc_status_values(c("00002080001", NA_character_, "", "bad"),
                            "auto", FALSE, history = "active"),
    c("ACTIVE", NA_character_, NA_character_, "UNKNOWN")
  )
  expect_identical(calls, "bad")
})


test_that("explicit bulk remains an independent status check for active mapping", {
  withr::local_options(list(rxref.cache = cachem::cache_mem()))
  calls <- character()
  local_mocked_bindings(
    rx_get_json = function(path, query = list()) {
      if (path == "/rxcui/100/ndcs") {
        return(list(ndcGroup = list(ndcList = list(ndc = "00002080001"))))
      }
      stop("Unexpected request: ", path)
    },
    .rxref_rxnorm_version = function(base_url = .rxref_rxnorm_url(), refresh = FALSE) {
      tibble::tibble(rxnorm_version = "02-Nov-2026", api_version = "3.1.358")
    },
    rx_get_json_uncached = function(path, query = list(), base_url, metadata = FALSE) {
      if (path != "/allNDCstatus") stop("Unexpected request: ", path)
      calls <<- c(calls, query$status)
      # Intentionally inconsistent fixture: prove that explicit bulk is not
      # silently replaced by the endpoint-derived classification.
      ndcs <- switch(query$status, ACTIVE = "00002080002", OBSOLETE = "00002080001")
      list(ndcList = list(ndc = ndcs))
    },
    .package = "rxref"
  )
  expect_identical(map_rxcui_to_ndc("100", status_method = "bulk",
                                    show_progress = FALSE)$ndc_status, "OBSOLETE")
  expect_identical(calls, c("ACTIVE", "OBSOLETE"))
  expect_identical(map_rxcui_to_ndc("100", status_method = "auto",
                                    show_progress = FALSE)$ndc_status, "ACTIVE")
  expect_identical(calls, c("ACTIVE", "OBSOLETE"))
})


test_that("all history modes default to auto and preserve explicit methods", {
  expect_identical(.rxref_resolve_status_method(NULL, "active"), "auto")
  expect_identical(.rxref_resolve_status_method(NULL, "direct"), "auto")
  expect_identical(.rxref_resolve_status_method(NULL, "all"), "auto")
  for (history in c("active", "direct", "all")) {
    for (method in c("individual", "bulk", "none", "auto")) {
      expect_identical(.rxref_resolve_status_method(method, history), method)
    }
  }
})


test_that("search_drug uses the optimized active mapping by default", {
  local_mocked_bindings(
    find_ingredients = function(term, show_progress) tibble::tibble(rxcui = "10"),
    products_for_ingredients = function(ingredient_rxcui, ttys, route, show_progress, ...) {
      tibble::tibble(ingredient_rxcui = "10", product_rxcui = "100", tty = "SCD")
    },
    rx_get_json = function(path, query = list()) {
      if (path == "/rxcui/100/ndcs") {
        return(list(ndcGroup = list(ndcList = list(ndc = "00002080001"))))
      }
      stop("Unexpected request: ", path)
    },
    rx_get_json_uncached = function(...) stop("Unexpected status or metadata request"),
    .package = "rxref"
  )
  expect_identical(search_drug("test", return = "ndc", show_progress = FALSE),
                   tibble::tibble(ingredient_rxcui = "10", product_rxcui = "100",
                                  ndc11 = "00002080001", ndc_status = "ACTIVE"))
})
