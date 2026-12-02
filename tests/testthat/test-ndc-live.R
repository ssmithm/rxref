# These examples are documented by NLM. Counts and status distributions can
# change with RxNorm releases, so compare methods instead of fixed counts.

test_that("live active NDC optimization agrees with individual verification", {
  skip_if_not(identical(Sys.getenv("RXREF_ONLINE"), "1"))
  withr::local_options(list(rxref.cache = cachem::cache_mem()))
  provenance <- rxref_provenance()

  # NLM getNDCs example: Viagra 25 MG Oral Tablet.
  id <- "213269"
  individual <- map_rxcui_to_ndc(id, history = "active",
                                status_method = "individual", show_progress = FALSE)
  optimized <- map_rxcui_to_ndc(id, history = "active", show_progress = FALSE)
  valid <- !is.na(individual$ndc11) & nzchar(individual$ndc11)

  expect_true(any(valid))
  expect_true(all(individual$ndc_status[valid] %in% "ACTIVE"))
  expect_identical(optimized, individual)
  expect_identical(map_rxcui_to_ndc(id, status_method = "none", show_progress = FALSE),
                   dplyr::distinct(dplyr::mutate(individual, ndc_status = NA_character_)))
  expect_true(rxref_check_version(provenance))
})


test_that("live historical bulk mapping agrees with individual verification", {
  skip_if_not(identical(Sys.getenv("RXREF_ONLINE"), "1"))
  withr::local_options(list(rxref.cache = cachem::cache_mem()))
  provenance <- rxref_provenance()

  # NLM getAllHistoricalNDCs example: Zithromax 500 MG Injection.
  id <- "1668240"
  individual <- map_rxcui_to_ndc(id, history = "all",
                                status_method = "individual", show_progress = FALSE)
  bulk <- map_rxcui_to_ndc(id, history = "all",
                          status_method = "bulk", show_progress = FALSE)
  valid <- !is.na(individual$ndc11) & nzchar(individual$ndc11)

  expect_true(any(valid))
  expect_false(anyNA(individual$ndc_status[valid]))
  expect_identical(bulk, individual)
  expect_identical(map_rxcui_to_ndc(id, history = "all", status_method = "auto",
                                    show_progress = FALSE), individual)
  expect_identical(map_rxcui_to_ndc(id, history = "all", status_method = "none",
                                    show_progress = FALSE),
                   dplyr::distinct(dplyr::mutate(individual, ndc_status = NA_character_)))
  expect_true(rxref_check_version(provenance))
})
