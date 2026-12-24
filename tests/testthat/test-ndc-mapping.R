test_that("NDC associations are collected before status enrichment", {
  calls <- character()

  local_mocked_bindings(
    rx_get_json = function(path, query = list()) {
      if (path == "/rxcui/100/ndcs") {
        calls <<- c(calls, "100")
        return(list(ndcGroup = list(ndcList = list(
          ndc = c("00002080001", "00002080002")
        ))))
      }
      if (path == "/rxcui/200/ndcs") {
        calls <<- c(calls, "200")
        return(list(ndcGroup = list(ndcList = list(
          ndc = c("00002080001", "00002080003")
        ))))
      }
      if (path == "/ndcstatus") {
        calls <<- c(calls, query$ndc)
        value <- switch(query$ndc,
          "00002-0800-01" = "ACTIVE",
          "00002-0800-02" = "OBSOLETE",
          "00002-0800-03" = "UNKNOWN",
          stop("Unexpected NDC")
        )
        return(list(ndcStatus = list(status = value)))
      }
      stop("Unexpected path: ", path)
    },
    .package = "rxref"
  )

  expected <- tibble::tibble(
    rxcui = c("100", "100", "200", "200"),
    ndc11 = c("00002080001", "00002080002", "00002080001", "00002080003"),
    ndc_status = c("ACTIVE", "OBSOLETE", "ACTIVE", "UNKNOWN")
  )

  out <- map_rxcui_to_ndc(c("100", "200"), show_progress = FALSE,
                         status_method = "individual")
  expect_identical(out, expected)
  expect_identical(calls, c(
    "100", "200", "00002-0800-01", "00002-0800-02",
    "00002-0800-03"
  ))

  expect_identical(
    map_rxcui_to_ndc(c("100", "200"), status = "active", show_progress = FALSE,
                         status_method = "individual"),
    expected[c(1, 3), ]
  )
  expect_identical(
    map_rxcui_to_ndc(c("100", "100", "200"), show_progress = FALSE,
                         status_method = "individual"),
    expected
  )
})


test_that("historical associations retain RxCUIs, dates and row order", {
  withr::local_options(list(rxref.cache = cachem::cache_mem()))
  local_mocked_bindings(
    .rxref_rxnorm_version = function(...) list(rxnorm_version = "v", api_version = "1")
  )
  history_values <- numeric()
  local_mocked_bindings(
    rx_get_json = function(path, query = list()) {
      if (path == "/rxcui/100/allhistoricalndcs") {
        history_values <<- c(history_values, query$history)
        return(list(historicalNdcConcept = list(historicalNdcTime = list(
          list(rxcui = "100", ndcTime = list(
            list(ndc = "00002080001", startDate = "201001", endDate = "201101"),
            list(ndc = "00002080001", startDate = "201201", endDate = "201301")
          )),
          list(rxcui = "99", ndcTime = list(
            list(ndc = "00002080002", startDate = "200501", endDate = "200901")
          )),
          list(rxcui = "98")
        ))))
      }
      if (path == "/rxcui/200/allhistoricalndcs") {
        return(list())
      }
      if (path == "/ndcstatus") {
        if (query$ndc == "00002-0800-01") {
          return(list(ndcStatus = list(status = "ACTIVE")))
        }
        if (query$ndc == "00002-0800-02") {
          return(list(ndcStatus = list(status = "OBSOLETE")))
        }
      }
      stop("Unexpected request: ", path)
    },
    .package = "rxref"
  )

  expected <- tibble::tibble(
    rxcui = c("100", "100", "100", "100", "200"),
    related_rxcui = c("100", "100", "99", "98", NA_character_),
    ndc11 = c("00002080001", "00002080001", "00002080002", NA, NA),
    ndc_start_date = c("201001", "201201", "200501", NA, NA),
    ndc_end_date = c("201101", "201301", "200901", NA, NA),
    ndc_status = c("ACTIVE", "ACTIVE", "OBSOLETE", NA, NA)
  )

  expect_identical(
    map_rxcui_to_ndc(c("100", "200"), history = "all", show_progress = FALSE),
    expected
  )
  expect_identical(
    map_rxcui_to_ndc("100", history = "direct", show_progress = FALSE),
    expected[1:4, ]
  )
  expect_equal(history_values, c(2, 1))
  expect_identical(
    map_rxcui_to_ndc(c("100", "200"), history = "all",
                     status = "obsolete", show_progress = FALSE),
    expected[3, ]
  )
})


test_that("missing input and empty association results retain legacy behavior", {
  calls <- character()
  local_mocked_bindings(
    rx_get_json = function(path, query = list()) {
      calls <<- c(calls, path)
      if (path == "/rxcui/100/ndcs") return(list())
      if (path == "/rxcui/100/allhistoricalndcs") return(list())
      stop("Unexpected request: ", path)
    },
    .package = "rxref"
  )

  expected <- tibble::tibble(
    rxcui = c(NA_character_, "", "100"),
    ndc11 = NA_character_,
    ndc_status = NA_character_
  )
  expect_identical(
    map_rxcui_to_ndc(c(NA_character_, "", "100"), show_progress = FALSE),
    expected
  )
  expect_identical(
    map_rxcui_to_ndc(c(NA_character_, "", "100"), status = "ACTIVE",
                     show_progress = FALSE),
    expected[1:2, ]
  )
  expected_hist <- dplyr::mutate(expected,
    related_rxcui = NA_character_,
    ndc_start_date = NA_character_,
    ndc_end_date = NA_character_
  )
  expect_identical(
    map_rxcui_to_ndc(c(NA_character_, "", "100"), history = "all",
                     show_progress = FALSE),
    expected_hist
  )
  expect_identical(
    map_rxcui_to_ndc(character(), history = "all", show_progress = FALSE),
    tibble::tibble()
  )
  expect_identical(calls, c("/rxcui/100/ndcs", "/rxcui/100/ndcs",
                            "/rxcui/100/allhistoricalndcs"))
})


test_that("an exhausted optional lookup applies to every occurrence of the NDC", {
  attempts <- 0L
  local_mocked_bindings(
    rx_get_json = function(path, query = list()) {
      if (path != "/ndcstatus") stop("Unexpected request: ", path)
      attempts <<- attempts + 1L
      if (attempts == 1L) {
        rx_abort_api("Temporary failure", class = "rxref_server_error")
      }
      return(list(ndcStatus = list(status = "ACTIVE")))
    },
    .package = "rxref"
  )

  expect_warning(
    out <- .rxref_ndc_status_individual(
      c("00002080001", "00002080001", NA_character_, ""),
      show_progress = FALSE
    ),
    "Could not retrieve NDC status"
  )
  expect_identical(out, rep(NA_character_, 4))
  expect_identical(attempts, 1L)
})


test_that("status enrichment does not swallow version verification errors", {
  local_mocked_bindings(
    rx_get_json = function(path, query = list()) {
      if (path != "/ndcstatus") stop("Unexpected request: ", path)
      rx_abort_api("Missing version", class = "rxref_version_error")
    },
    .package = "rxref"
  )

  # purrr can wrap errors in an indexed error; inspect the cause chain.
  err <- tryCatch(
    .rxref_ndc_status_individual("00002080001", show_progress = FALSE),
    error = identity
  )
  expect_s3_class(err, "error")
  while (inherits(err, "error") &&
         !inherits(err, "rxref_version_error") &&
         !is.null(err$parent)) {
    err <- err$parent
  }
  expect_s3_class(err, "rxref_version_error")
})
