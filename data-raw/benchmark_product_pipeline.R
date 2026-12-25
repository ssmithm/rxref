# Developer benchmark. Load rxref, then source this file from the package root.
# Each named stage receives the earlier tables from this pass and returns a
# data frame. Keep identical stages in the same order across comparisons.
# The shared NDC benchmark supplies version, timing and comparison helpers.
if (file.exists("data-raw/benchmark_ndc_mapping.R")) {
  source("data-raw/benchmark_ndc_mapping.R", local = TRUE)
} else {
  source("benchmark_ndc_mapping.R", local = TRUE)
}

benchmark_product_pipeline <- function(stages, output_dir, inputs = list(),
                                       cache_max_size = 1024^3) {
  stopifnot(is.list(stages), length(stages) > 0L, !is.null(names(stages)),
            all(grepl("^[A-Za-z][A-Za-z0-9_]*$", names(stages))),
            !anyDuplicated(names(stages)), all(vapply(stages, is.function, logical(1))))
  if (file.exists(output_dir) || !dir.create(output_dir, recursive = TRUE)) {
    stop("Choose a new output directory.")
  }

  # Cold means one fresh response cache for the entire pipeline. Later
  # stages can reuse earlier responses, just as they do in production.
  cache <- cachem::cache_mem(max_size = cache_max_size)
  withr::local_options(list(rxref.cache = cache))
  version <- .benchmark_ndc_capture(rxref::rxref_provenance())
  if (length(version$warnings)) stop("Warnings during provenance capture.")
  provenance <- version$value
  settings <- rxref::rxref_conf()
  settings$cache <- NULL
  manifest <- list(provenance = provenance, inputs = inputs, stages = names(stages),
                   cache_max_size = cache_max_size, settings = settings,
                   git = .benchmark_ndc_git(), session = utils::sessionInfo())
  .benchmark_ndc_save(manifest, file.path(output_dir, "manifest.rds"))

  summaries <- list()
  endpoints <- list()
  results <- list()
  for (phase in c("cold", "warm")) {
    tables <- list()
    for (stage in names(stages)) {
      key <- paste(phase, stage, sep = "-")
      message("Benchmarking ", key)
      # Exclude the benchmark's own metadata checks from the measurements.
      .benchmark_ndc_check_version(provenance)
      rxref::rxref_stats_reset()
      start <- proc.time()[["elapsed"]]
      captured <- .benchmark_ndc_capture(stages[[stage]](tables))
      elapsed <- proc.time()[["elapsed"]] - start
      stats <- rxref::rxref_stats()
      .benchmark_ndc_check_version(provenance)
      value <- captured$value
      if (!is.data.frame(value)) stop("Expected a table from ", key)
      tables[[stage]] <- value

      same <- NA
      if (phase == "warm") {
        same <- .benchmark_ndc_equal(value, results$cold[[stage]])
      }
      # The residual includes hashing, cache writes and other overhead.
      # It is not a direct measurement of CPU time.
      http <- sum(stats$http_elapsed_sec)
      rate <- sum(stats$rate_delay_sec)
      retry <- sum(stats$retry_delay_sec)
      reads <- sum(stats$cache_read_sec)
      summaries[[key]] <- tibble::tibble(
        phase = phase, stage = stage, elapsed_sec = elapsed,
        n_rows = nrow(value),
        n_products = if ("product_rxcui" %in% names(value)) {
          length(unique(stats::na.omit(value$product_rxcui)))
        } else NA_integer_,
        http_calls = sum(stats$http_calls), http_attempts = sum(stats$http_attempts),
        http_retries = sum(stats$http_retries), http_failures = sum(stats$http_failures),
        cache_hits = sum(stats$cache_hits), cache_misses = sum(stats$cache_misses),
        cache_errors = sum(stats$cache_errors), http_elapsed_sec = http,
        rate_delay_sec = rate, retry_delay_sec = retry, cache_read_sec = reads,
        other_elapsed_sec = elapsed - http - rate - retry - reads,
        n_warnings = length(captured$warnings), warm_equal = same,
        checks_passed = !identical(same, FALSE) && !length(captured$warnings) &&
          sum(stats$http_failures) == 0 && sum(stats$cache_errors) == 0
      )
      endpoints[[key]] <- dplyr::mutate(stats, phase = rep(phase, nrow(stats)),
                                        stage = rep(stage, nrow(stats)), .before = 1)
      .benchmark_ndc_save(
        list(result = value, warnings = captured$warnings,
             summary = summaries[[key]], request_stats = endpoints[[key]]),
        file.path(output_dir, paste0(key, ".rds"))
      )
    }
    results[[phase]] <- tables
  }

  summary <- dplyr::bind_rows(summaries)
  request_stats <- dplyr::bind_rows(endpoints)
  utils::write.csv(summary, file.path(output_dir, "summary.csv"), row.names = FALSE)
  utils::write.csv(request_stats, file.path(output_dir, "request_stats.csv"), row.names = FALSE)
  if (!all(summary$checks_passed)) warning("Review benchmark failures in ", output_dir)
  list(summary = summary, request_stats = request_stats, results = results,
       provenance = provenance)
}

# Compare two saved runs without issuing more API requests. Callers must
# select stages that represent the same output in both workflows.
compare_product_pipelines <- function(before, after, stages = NULL) {
  old <- readRDS(file.path(before, "manifest.rds"))
  new <- readRDS(file.path(after, "manifest.rds"))
  if (!isTRUE(.benchmark_ndc_reference_match(old, new$provenance))) {
    stop("Pipeline runs use different or unknown terminology provenance.")
  }
  if (is.null(stages)) stages <- old$stages
  stopifnot(length(stages) > 0L, all(stages %in% old$stages), all(stages %in% new$stages))
  rows <- list()
  for (phase in c("cold", "warm")) {
    for (stage in stages) {
      name <- paste0(phase, "-", stage, ".rds")
      a <- readRDS(file.path(before, name))
      b <- readRDS(file.path(after, name))
      equal <- .benchmark_ndc_equal(a$result, b$result)
      rows[[name]] <- tibble::tibble(
        phase = phase, stage = stage,
        before_sec = a$summary$elapsed_sec, after_sec = b$summary$elapsed_sec,
        before_attempts = a$summary$http_attempts, after_attempts = b$summary$http_attempts,
        records_equal = equal, identical_output = identical(a$result, b$result),
        checks_passed = equal && a$summary$checks_passed && b$summary$checks_passed
      )
    }
  }
  dplyr::bind_rows(rows)
}
