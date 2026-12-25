# Developer-only offline tests. Run from the package root after load_all():
# testthat::test_file("data-raw/test-benchmark-ndc-mapping.R")
# These are intentionally outside the installed package's test suite.
script <- if (file.exists("data-raw/benchmark_ndc_mapping.R")) {
  "data-raw/benchmark_ndc_mapping.R"
} else "benchmark_ndc_mapping.R"
source(script, local = TRUE)

fixture_ids <- c("101", "102")
fixture_result <- tibble::tibble(
  rxcui = c("101", "101", "102"),
  related_rxcui = c("101", "101", "103"),
  ndc11 = c("00000000001", "00000000001", "00000000002"),
  ndc_start_date = c("200101", "200301", "200201"),
  ndc_end_date = c("200202", "200402", NA_character_),
  ndc_status = c("ACTIVE", "ACTIVE", "OBSOLETE")
)
fixture_provenance <- list(
  rxnorm_version = "07-Dec-2026", api_version = "3.1.358",
  rxnorm_base_url = "https://example.org/REST",
  rxclass_base_url = NULL, rxclass_versions = NULL
)

testthat::test_that("comparison ignores order but preserves intervals and multiplicity", {
  x <- fixture_result
  y <- x[c(3, 1, 2), rev(names(x))]
  testthat::expect_false(identical(x, y))
  testthat::expect_true(.benchmark_ndc_equal(x, y))
  y$ndc_end_date[1] <- "200301"
  testthat::expect_false(.benchmark_ndc_equal(x, y))
  testthat::expect_false(.benchmark_ndc_equal(x, dplyr::bind_rows(x, x[1, ])))
  y <- x
  y$ndc_status[1] <- "OBSOLETE"
  testthat::expect_false(.benchmark_ndc_equal(x, y))
  testthat::expect_true(.benchmark_ndc_equal(.benchmark_ndc_associations(x),
                                             .benchmark_ndc_associations(y)))
})

testthat::test_that("reference requires raw mapping schema and exact input coverage", {
  r <- benchmark_ndc_reference(fixture_ids, fixture_result, fixture_provenance)
  testthat::expect_true(.benchmark_ndc_reference_match(r, fixture_provenance))
  other <- fixture_provenance
  other$rxnorm_version <- "02-Nov-2026"
  testthat::expect_false(.benchmark_ndc_reference_match(r, other))
  r$provenance <- NULL
  testthat::expect_true(is.na(.benchmark_ndc_reference_match(r, other)))
  testthat::expect_error(benchmark_ndc_reference("101", fixture_result), "exactly")
  testthat::expect_error(benchmark_ndc_reference(fixture_ids, fixture_result[, -2]), "schema")
  testthat::expect_error(benchmark_ndc_reference(fixture_ids,
    dplyr::mutate(fixture_result, ndc11 = as.numeric(ndc11))), "schema")
})

testthat::test_that("isolated cold/warm runs checkpoint and compare against external data", {
  state <- new.env(parent = emptyenv())
  state$n <- 0L
  state$fail_at <- Inf
  state$stats <- NULL
  mock_map <- function(x, history, status_method, show_progress) {
    state$n <- state$n + 1L
    if (state$n == state$fail_at) stop("Simulated mapping interruption")
    cache <- rxref::rxref_cache()
    cached <- cache$get("fixture", missing = NULL)
    hit <- !is.null(cached)
    if (!hit) cache$set("fixture", fixture_result)
    state$stats <- tibble::tibble(
      service = "RxNorm", endpoint = "/rxcui/{rxcui}/allhistoricalndcs",
      request_type = "data", cache_hits = as.numeric(hit),
      cache_misses = as.numeric(!hit), cache_errors = 0,
      http_calls = as.numeric(!hit), http_successes = as.numeric(!hit),
      http_failures = 0, http_elapsed_sec = 0, rate_delay_sec = 0, cache_read_sec = 0
    )
    out <- fixture_result[3:1, ]
    if (identical(status_method, "none")) {
      out$ndc_status <- NA_character_
      out <- dplyr::distinct(out)
    }
    out
  }
  testthat::local_mocked_bindings(
    rxref_provenance = function(...) fixture_provenance,
    rxref_check_version = function(...) TRUE,
    rxref_stats_reset = function() { state$stats <- NULL; invisible(NULL) },
    rxref_stats = function() state$stats,
    map_rxcui_to_ndc = mock_map,
    .package = "rxref"
  )
  ref <- benchmark_ndc_reference(fixture_ids, fixture_result, fixture_provenance,
                                 warnings = character())
  refs <- list(fixture = list(all = ref))
  original_cache <- rxref::rxref_cache()
  root <- withr::local_tempdir()
  output <- file.path(root, "complete")
  disk <- file.path(root, "disk")
  run <- benchmark_ndc_mapping(cases = list(fixture = fixture_ids), histories = "all",
    methods = c("bulk", "none"), references = refs, cache_backend = c("memory", "disk"),
    cache_dir = disk, output_dir = output, show_progress = FALSE)
  s <- run$summary
  testthat::expect_equal(nrow(s), 8L)
  testthat::expect_true(all(s$checks_passed))
  testthat::expect_true(all(s$output_equal))
  testthat::expect_false(any(s$output_identical))
  testthat::expect_true(all(s$reference_source == "external"))
  testthat::expect_true(all(is.na(s$speedup_vs_individual)))
  testthat::expect_true(all(s$n_http_calls[s$phase == "cold"] == 1))
  testthat::expect_true(all(s$n_http_calls[s$phase == "warm"] == 0))
  testthat::expect_equal(nrow(run$request_stats), 8L)
  testthat::expect_equal(length(list.files(file.path(output, "runs"))), 8L)
  testthat::expect_equal(length(list.dirs(disk, recursive = FALSE)), 2L)
  testthat::expect_true(file.exists(file.path(output, "benchmark.rds")))
  testthat::expect_identical(rxref::rxref_cache(), original_cache)

  # A mismatch is rejected before mapping unless explicitly exploratory.
  refs$fixture$all$provenance$rxnorm_version <- "02-Nov-2026"
  calls <- state$n
  testthat::expect_error(benchmark_ndc_mapping(cases = list(fixture = fixture_ids),
    histories = "all", methods = "bulk", references = refs, warm = FALSE,
    show_progress = FALSE), "provenance differs")
  testthat::expect_equal(state$n, calls)
  exploratory <- suppressWarnings(benchmark_ndc_mapping(cases = list(fixture = fixture_ids),
    histories = "all", methods = "bulk", references = refs, warm = FALSE,
    allow_reference_mismatch = TRUE, show_progress = FALSE))
  testthat::expect_true(exploratory$summary$output_equal)
  testthat::expect_false(exploratory$summary$checks_passed)

  # If the warm phase fails, its already-completed cold checkpoint survives.
  state$fail_at <- state$n + 2L
  interrupted <- file.path(root, "interrupted")
  testthat::expect_error(benchmark_ndc_mapping(cases = list(fixture = fixture_ids),
    histories = "all", methods = "bulk", output_dir = interrupted,
    show_progress = FALSE), "Simulated mapping interruption")
  testthat::expect_true(file.exists(file.path(interrupted, "manifest.rds")))
  testthat::expect_true(file.exists(file.path(interrupted, "runs", "run-00001.rds")))
  testthat::expect_false(file.exists(file.path(interrupted, "benchmark.rds")))
  saved <- readRDS(file.path(interrupted, "runs", "run-00001.rds"))
  testthat::expect_identical(saved$phase, "cold")
  testthat::expect_true(.benchmark_ndc_equal(saved$run$result, fixture_result))
  testthat::expect_identical(rxref::rxref_cache(), original_cache)
})

testthat::test_that("benchmark counts attempts and excludes retry waits from local time", {
  stats <- tibble::tibble(
    endpoint = "/ndcstatus", request_type = "data",
    http_calls = 1, http_successes = 1, http_failures = 0,
    http_attempts = 2, http_attempt_failures = 1, http_retries = 1,
    http_elapsed_sec = 1, rate_delay_sec = 0.2, retry_delay_sec = 2,
    cache_hits = 0, cache_misses = 1, cache_errors = 0, cache_read_sec = 0
  )
  s <- .benchmark_ndc_stats_summary(stats, 4)
  testthat::expect_equal(s$n_http_calls, 1)
  testthat::expect_equal(s$n_individual_status_requests, 2)
  testthat::expect_equal(s$other_elapsed_sec, 0.8)
})
