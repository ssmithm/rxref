# Developer-only live benchmarks. Source from the rxref package root after
# devtools::load_all(); sourcing this file does not perform any API requests.
# Requires the v0.7.0 development instrumentation (rxref_stats()).
#
# source("data-raw/benchmark_ndc_mapping.R")
# b <- benchmark_ndc_mapping(cases = list(antihtn = test_ids))
# print(b$summary, n = Inf, width = Inf)

benchmark_ndc_ingredients <- list(
  antihypertensives = c("lisinopril", "losartan", "amlodipine"),
  glp1 = c("semaglutide", "dulaglutide", "tirzepatide"),
  dementia = c("donepezil", "rivastigmine", "galantamine", "memantine"),
  insulins = c("insulin glargine", "insulin lispro", "insulin aspart"),
  statins = c("atorvastatin", "rosuvastatin", "simvastatin")
)

# Stop for observed version changes. Record other warnings for review.
.benchmark_ndc_capture <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(expr, warning = function(w) {
    if (inherits(w, "rxref_version_changed")) {
      stop("Observed a version change during benchmarking; rerun with fresh provenance.",
           call. = FALSE)
    }
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warnings)
}

.benchmark_ndc_check_version <- function(provenance) {
  checked <- .benchmark_ndc_capture(rxref::rxref_check_version(provenance))
  if (!isTRUE(checked$value) || length(checked$warnings)) {
    stop("Benchmark provenance could not be verified without warnings.", call. = FALSE)
  }
  invisible(TRUE)
}

# Resolve exact ingredient names and take a deterministic, spread-out sample
# of active product RxCUIs. This is a workload, not a therapeutic code list.
.benchmark_ndc_discover <- function(groups, max_products) {
  cases <- stats::setNames(vector("list", length(groups)), groups)
  discovery <- cases
  for (group in groups) {
    terms <- benchmark_ndc_ingredients[[group]]
    message("Preparing benchmark inputs: ", group)
    ingredients <- rxref::find_ingredients(terms, show_progress = interactive())
    exact <- dplyr::filter(ingredients, .data$tty == "IN",
      tolower(trimws(.data$name)) == tolower(trimws(.data$input)))
    if (!all(terms %in% exact$input)) {
      stop("Could not resolve exact IN concepts for ", group, ": ",
           paste(setdiff(terms, exact$input), collapse = ", "), call. = FALSE)
    }
    products <- rxref::products_for_ingredients(
      unique(exact$rxcui), ttys = c("SCD", "SBD", "GPCK", "BPCK"),
      include_combos = TRUE, concept_status = "active",
      show_progress = interactive()
    )
    ids <- sort(unique(products$product_rxcui[!is.na(products$product_rxcui) &
      nzchar(products$product_rxcui)]), method = "radix")
    if (!length(ids)) stop("No product RxCUIs for ", group, call. = FALSE)
    if (is.finite(max_products) && length(ids) > max_products) {
      idx <- unique(as.integer(round(seq(1, length(ids), length.out = max_products))))
      selected <- ids[idx]
    } else {
      selected <- ids
    }
    cases[[group]] <- selected
    discovery[[group]] <- list(terms = terms, ingredients = exact,
                               products = products, selected = selected)
  }
  list(cases = cases, discovery = discovery)
}

.benchmark_ndc_ids <- function(ids) {
  if (!is.character(ids) || !length(ids) || anyNA(ids) ||
      any(!grepl("^[0-9]+$", ids))) {
    stop("Each case must contain nonmissing character RxCUIs.", call. = FALSE)
  }
  unique(ids)
}

.benchmark_ndc_named_list <- function(x) {
  is.list(x) && length(x) > 0L && !is.null(names(x)) &&
    !anyNA(names(x)) && all(nzchar(names(x))) && !anyDuplicated(names(x))
}

.benchmark_ndc_schema <- function(history) {
  if (history == "active") c("rxcui", "ndc11", "ndc_status") else
    c("rxcui", "related_rxcui", "ndc11", "ndc_start_date", "ndc_end_date", "ndc_status")
}

.benchmark_ndc_validate_result <- function(result, ids, history) {
  if (!is.data.frame(result) || anyDuplicated(names(result)) ||
      !setequal(names(result), .benchmark_ndc_schema(history)) ||
      !all(vapply(result, is.character, logical(1)))) {
    stop("Unexpected mapping schema; use the unmodified character-column mapping output.",
         call. = FALSE)
  }
  if (!setequal(result$rxcui, ids)) {
    stop("Mapping output does not contain exactly the requested input RxCUIs.", call. = FALSE)
  }
  invisible(TRUE)
}

.benchmark_ndc_associations <- function(x) {
  dplyr::distinct(dplyr::select(x, -dplyr::all_of("ndc_status")))
}

# Compare all records, preserving multiplicity, types and missing values.
# Ignore row order, column order, and outer data-frame class/row names only.
.benchmark_ndc_canonical <- function(x) {
  x <- as.data.frame(x)[sort(names(x), method = "radix")]
  idx <- do.call(order, c(unname(as.list(x)), list(na.last = TRUE, method = "radix")))
  x <- x[idx, , drop = FALSE]
  rownames(x) <- NULL
  x
}

.benchmark_ndc_equal <- function(x, y) {
  identical(.benchmark_ndc_canonical(x), .benchmark_ndc_canonical(y))
}

.benchmark_ndc_provenance_fields <- c("rxnorm_version", "api_version", "rxnorm_base_url")

.benchmark_ndc_provenance_known <- function(p) {
  is.list(p) && all(vapply(.benchmark_ndc_provenance_fields, function(k) {
    v <- p[[k]]
    is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v)
  }, logical(1)))
}

.benchmark_ndc_reference_match <- function(reference, provenance) {
  if (!.benchmark_ndc_provenance_known(reference$provenance) ||
      !.benchmark_ndc_provenance_known(provenance)) return(NA)
  all(vapply(.benchmark_ndc_provenance_fields, function(k) {
    identical(reference$provenance[[k]], provenance[[k]])
  }, logical(1)))
}

# Wrap an earlier raw, unfiltered mapping result. `warnings = NULL` means
# warning history is unknown, character() means none were observed.
# `elapsed_sec` is optional descriptive historical timing, NOT a controlled
# speedup denominator. Provenance should come from the original run.
benchmark_ndc_reference <- function(input_rxcuis, result, provenance = NULL,
                                    history = "all", method = "individual",
                                    elapsed_sec = NA_real_, warnings = NULL) {
  history <- match.arg(history, c("active", "direct", "all"))
  method <- match.arg(method, c("individual", "bulk", "auto", "default"))
  ids <- .benchmark_ndc_ids(input_rxcuis)
  .benchmark_ndc_validate_result(result, ids, history)
  stopifnot(is.null(provenance) || is.list(provenance),
            is.numeric(elapsed_sec), length(elapsed_sec) == 1L,
            is.na(elapsed_sec) || (is.finite(elapsed_sec) && elapsed_sec >= 0),
            is.null(warnings) || (is.character(warnings) && !anyNA(warnings)))
  list(input_rxcuis = ids, result = result, provenance = provenance,
       history = history, method = method, elapsed_sec = elapsed_sec,
       warnings = warnings)
}

.benchmark_ndc_git <- function() {
  git <- Sys.which("git")
  if (!nzchar(git)) return(list(commit = NA_character_, dirty = NA))
  read_git <- function(args) {
    tryCatch(suppressWarnings(system2(git, args, stdout = TRUE, stderr = TRUE)),
             error = function(e) structure(character(), status = 1L))
  }
  sha <- read_git(c("rev-parse", "HEAD"))
  status <- read_git(c("status", "--porcelain"))
  list(commit = if (is.null(attr(sha, "status")) && length(sha) == 1L) sha else NA_character_,
       dirty = if (is.null(attr(status, "status"))) length(status) > 0L else NA)
}

# Atomic publication of a new RDS file (temporary file on same filesystem).
.benchmark_ndc_save <- function(x, path) {
  if (file.exists(path)) stop("Refusing to overwrite ", path, call. = FALSE)
  tmp <- tempfile(pattern = ".benchmark-", tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(x, tmp)
  if (!file.rename(tmp, path)) stop("Could not publish ", path, call. = FALSE)
  invisible(path)
}

.benchmark_ndc_new_cache <- function(backend, max_size, disk_dir = NULL) {
  if (backend == "memory") return(cachem::cache_mem(max_size = max_size))
  cachem::cache_disk(dir = disk_dir, max_size = max_size)
}

.benchmark_ndc_status_summary <- function(result) {
  valid <- !is.na(result$ndc11) & nzchar(result$ndc11)
  tibble::tibble(
    n_rows = nrow(result), n_ndc_rows = sum(valid),
    n_unique_ndcs = length(unique(result$ndc11[valid])),
    n_active_rows = sum(valid & result$ndc_status %in% "ACTIVE"),
    n_obsolete_rows = sum(valid & result$ndc_status %in% "OBSOLETE"),
    n_alien_rows = sum(valid & result$ndc_status %in% "ALIEN"),
    n_unknown_rows = sum(valid & result$ndc_status %in% "UNKNOWN"),
    n_other_status_rows = sum(valid & !is.na(result$ndc_status) &
      !result$ndc_status %in% c("ACTIVE", "OBSOLETE", "ALIEN", "UNKNOWN")),
    n_missing_status_rows = sum(valid & is.na(result$ndc_status))
  )
}

.benchmark_ndc_stats_summary <- function(request_stats, elapsed) {
  s <- request_stats
  # Earlier instrumentation made a single attempt per logical request.
  if (!"http_attempts" %in% names(s)) {
    s$http_attempts <- s$http_calls
    s$http_attempt_failures <- s$http_failures
    s$http_retries <- numeric(nrow(s))
    s$retry_delay_sec <- numeric(nrow(s))
  }
  retry_delay <- sum(s$retry_delay_sec)
  count <- function(endpoint) sum(s$http_attempts[s$endpoint %in% endpoint])
  http <- sum(s$http_elapsed_sec)
  delay <- sum(s$rate_delay_sec)
  reads <- sum(s$cache_read_sec)
  tibble::tibble(
    n_http_calls = sum(s$http_calls), n_http_successes = sum(s$http_successes),
    n_http_failures = sum(s$http_failures),
    n_http_attempts = sum(s$http_attempts),
    n_http_retries = sum(s$http_retries),
    n_http_attempt_failures = sum(s$http_attempt_failures),
    retry_delay_sec = retry_delay,
    n_cache_hits = sum(s$cache_hits), n_cache_misses = sum(s$cache_misses),
    n_cache_errors = sum(s$cache_errors),
    http_elapsed_sec = http, rate_delay_sec = delay, cache_read_sec = reads,
    # Residual includes local computation, key hashing, cache writes and other
    # overhead. It is an estimate, not CPU time; rounding can make it negative.
    other_elapsed_sec = elapsed - http - delay - retry_delay - reads,
    n_association_requests = count(c("/rxcui/{rxcui}/ndcs",
                                     "/rxcui/{rxcui}/allhistoricalndcs")),
    n_individual_status_requests = count("/ndcstatus"),
    n_bulk_status_requests = count("/allNDCstatus"),
    n_metadata_requests = sum(s$http_attempts[s$request_type == "metadata"])
  )
}

# Exclude explicit provenance checks and cache-size inspection from timing
# and stats. Internal metadata checks required by the method are included.
.benchmark_ndc_measure <- function(ids, history, method, phase, provenance,
                                   show_progress) {
  .benchmark_ndc_check_version(provenance)
  before <- rxref::rxref_cache_info()$n_keys[[1]]
  rxref::rxref_stats_reset()
  captured <- .benchmark_ndc_capture({
    elapsed <- system.time({
      result <- rxref::map_rxcui_to_ndc(
        ids, history = history,
        status_method = if (method == "default") NULL else method,
        show_progress = show_progress
      )
    })
    list(result = result, elapsed = unname(elapsed[["elapsed"]]))
  })
  request_stats <- rxref::rxref_stats()
  .benchmark_ndc_check_version(provenance)
  after <- rxref::rxref_cache_info()$n_keys[[1]]
  result <- captured$value$result
  .benchmark_ndc_validate_result(result, ids, history)
  row <- dplyr::bind_cols(
    tibble::tibble(phase = phase, elapsed_sec = captured$value$elapsed,
                   cache_keys_before = before, cache_keys_after = after,
                   cache_keys_delta = after - before),
    .benchmark_ndc_stats_summary(request_stats, captured$value$elapsed),
    .benchmark_ndc_status_summary(result),
    tibble::tibble(n_warnings = length(captured$warnings),
                   warnings = paste(captured$warnings, collapse = " | "))
  )
  list(row = row, result = result, request_stats = request_stats,
       warnings = captured$warnings)
}

.benchmark_ndc_status_ok <- function(row, history, method) {
  row$n_unique_ndcs > 0L && row$n_other_status_rows == 0L &&
    (method == "none" || row$n_missing_status_rows == 0L) &&
    (history != "active" || method == "none" || row$n_active_rows == row$n_ndc_rows)
}

# cases: named list of exact product RxCUI vectors; NULL discovers inputs.
# references: optional nested list, references[[case]][[history]], containing
#             benchmark_ndc_reference() objects. External references take
#             precedence over within-run reference methods.
# cache_backend: "memory", "disk", or both. Each method/repetition/backend
#                has an isolated response cache, reused only for its warm run.
# cache_dir: optional parent directory for retained, newly created disk caches;
#            NULL uses temporary directories, removed after each pair.
# output_dir: new/empty directory. Saves a manifest before measurements,
#             individual cold/warm checkpoints, then final summary/results.
# allow_reference_mismatch: permit exploratory comparisons with unknown or
#             different reference provenance; checks_passed remains FALSE.
benchmark_ndc_mapping <- function(
    cases = NULL,
    groups = c("antihypertensives", "glp1"),
    max_products = 5L,
    histories = c("active", "all"),
    methods = NULL,
    repetitions = 1L,
    warm = TRUE,
    cache_max_size = 200 * 1024^2,
    output_dir = NULL,
    show_progress = interactive(),
    references = NULL,
    cache_backend = "memory",
    cache_dir = NULL,
    allow_reference_mismatch = FALSE
) {
  check_choices <- function(x, choices, arg) {
    if (!is.character(x) || !length(x) || anyNA(x) ||
        !all(x %in% choices) || anyDuplicated(x)) {
      stop("Invalid or duplicate values in `", arg, "`.", call. = FALSE)
    }
  }
  check_flag <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)
  check_path <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  check_choices(histories, c("active", "direct", "all"), "histories")
  check_choices(cache_backend, c("memory", "disk"), "cache_backend")
  if (!is.null(methods)) {
    check_choices(methods, c("individual", "default", "bulk", "auto", "none"), "methods")
  }
  stopifnot(is.numeric(repetitions), length(repetitions) == 1L,
            is.finite(repetitions), repetitions >= 1, repetitions == floor(repetitions),
            check_flag(warm), check_flag(allow_reference_mismatch),
            is.numeric(cache_max_size), length(cache_max_size) == 1L,
            is.finite(cache_max_size), cache_max_size > 0,
            is.numeric(max_products), length(max_products) == 1L,
            !is.na(max_products), max_products >= 1,
            max_products == floor(max_products))
  if (!is.null(output_dir)) {
    stopifnot(check_path(output_dir))
    if (file.exists(output_dir) && (!dir.exists(output_dir) ||
        length(list.files(output_dir, all.files = TRUE, no.. = TRUE)))) {
      stop("Choose a new or empty output directory.", call. = FALSE)
    }
  }
  if (!is.null(cache_dir)) {
    stopifnot(check_path(cache_dir), "disk" %in% cache_backend)
  }
  # Discovery uses a separate memory cache. Restore user's settings on exit.
  # Version metadata is intentionally not reset; 'cold' means response cache.
  withr::local_options(list(rxref.cache = cachem::cache_mem(max_size = cache_max_size)))
  provenance <- .benchmark_ndc_capture(rxref::rxref_provenance())
  if (length(provenance$warnings)) stop("Provenance capture produced warnings.", call. = FALSE)
  provenance <- provenance$value
  config <- rxref::rxref_conf()
  git <- .benchmark_ndc_git()
  discovery <- NULL
  if (is.null(cases)) {
    check_choices(groups, names(benchmark_ndc_ingredients), "groups")
    prepared <- .benchmark_ndc_capture(.benchmark_ndc_discover(groups, max_products))
    if (length(prepared$warnings)) {
      stop("Input discovery produced warnings; inspect the workload before benchmarking:\n",
           paste(prepared$warnings, collapse = "\n"), call. = FALSE)
    }
    cases <- prepared$value$cases
    discovery <- prepared$value$discovery
  }
  if (!.benchmark_ndc_named_list(cases)) {
    stop("`cases` must be a uniquely named, nonempty list of RxCUI vectors.", call. = FALSE)
  }
  cases <- lapply(cases, .benchmark_ndc_ids)
  if (!is.null(references)) {
    if (!.benchmark_ndc_named_list(references) || !all(names(references) %in% names(cases))) {
      stop("`references` must be a named list keyed by case, then history.", call. = FALSE)
    }
    for (case in names(references)) {
      refs <- references[[case]]
      if (!.benchmark_ndc_named_list(refs) || !all(names(refs) %in% histories)) {
        stop("Invalid reference histories for case ", case, call. = FALSE)
      }
      for (history in names(refs)) {
        ref <- refs[[history]]
        if (!is.list(ref) || !identical(ref$history, history) ||
            !setequal(ref$input_rxcuis, cases[[case]])) {
          stop("Reference input/history mismatch for ", case, " / ", history, call. = FALSE)
        }
        # Revalidate objects loaded from disk as well as newly created ones.
        ref <- do.call(benchmark_ndc_reference, ref)
        references[[case]][[history]] <- ref
        match <- .benchmark_ndc_reference_match(ref, provenance)
        if (!isTRUE(match)) {
          msg <- paste0("Reference provenance differs or is unavailable for ", case, " / ", history,
                        "; equivalence cannot be release-validated.")
          if (!allow_reference_mismatch) stop(msg, call. = FALSE)
          warning(msg, call. = FALSE)
        }
      }
    }
  }
  .benchmark_ndc_check_version(provenance)
  inputs <- dplyr::bind_rows(lapply(names(cases), function(case) {
    tibble::tibble(case = case, rxcui = cases[[case]])
  }))
  settings <- list(histories = histories, methods = methods, repetitions = repetitions,
                   warm = warm, cache_max_size = cache_max_size,
                   cache_backend = cache_backend, cache_dir = cache_dir,
                   allow_reference_mismatch = allow_reference_mismatch,
                   rate_delay = config$rate_delay,
                   timeout = config$timeout,
                   max_tries = config$max_tries,
                   retry_messages = config$retry_messages,
                   version_check_interval = config$version_check_interval,
                   max_products = max_products, git = git,
                   session_info = utils::sessionInfo())
  manifest <- list(schema_version = 3L, inputs = inputs, provenance = provenance,
                   settings = settings, discovery = discovery, references = references)
  if (!is.null(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(output_dir)) stop("Could not create output directory.", call. = FALSE)
    dir.create(file.path(output_dir, "runs"), showWarnings = FALSE)
    .benchmark_ndc_save(manifest, file.path(output_dir, "manifest.rds"))
    utils::write.csv(inputs, file.path(output_dir, "inputs.csv"), row.names = FALSE)
    jsonlite::write_json(provenance, file.path(output_dir, "provenance.json"),
                         pretty = TRUE, auto_unbox = TRUE, na = "null", null = "null")
  }
  if (!is.null(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(cache_dir)) stop("Could not create disk cache parent.", call. = FALSE)
  }
  run_number <- 0L
  # Save each completed phase independently, before starting the next phase.
  run_pair <- function(ids, case, history, method, rep_id, backend) {
    disk_dir <- NULL
    if (backend == "disk") {
      disk_dir <- tempfile("rxref-benchmark-", tmpdir = if (is.null(cache_dir)) tempdir() else cache_dir)
      if (!dir.create(disk_dir)) stop("Could not create isolated disk cache.", call. = FALSE)
      if (is.null(cache_dir)) on.exit(unlink(disk_dir, recursive = TRUE), add = TRUE)
    }
    withr::local_options(list(rxref.cache = .benchmark_ndc_new_cache(backend, cache_max_size, disk_dir)))
    measure <- function(phase) {
      message("  Method: ", method, " / ", backend, " / ", phase)
      run <- .benchmark_ndc_measure(ids, history, method, phase, provenance, show_progress)
      run_number <<- run_number + 1L
      run$run_id <- run_number
      run$cache_path <- if (backend == "disk" && !is.null(cache_dir)) disk_dir else NULL
      if (!is.null(output_dir)) {
        .benchmark_ndc_save(list(run_id = run_number, case = case, history = history,
          repetition = rep_id, method = method, cache_backend = backend, phase = phase,
          input_rxcuis = ids, provenance = provenance, run = run),
          file.path(output_dir, "runs", sprintf("run-%05d.rds", run_number)))
      }
      run
    }
    out <- list(cold = measure("cold"))
    if (warm) out$warm <- measure("warm")
    out
  }

  rows <- list()
  results <- list()
  for (case in names(cases)) {
    ids <- cases[[case]]
    for (history in histories) {
      suite <- methods
      if (is.null(suite)) {
        suite <- if (history == "active") c("individual", "default", "none") else
          c("individual", "bulk", "auto", "none")
      }
      external <- references[[case]][[history]]
      for (backend in cache_backend) {
        for (rep_id in seq_len(repetitions)) {
          order <- suite[((seq_along(suite) + rep_id - 2L) %% length(suite)) + 1L]
          message("Benchmark: ", case, " / ", history, " / ", backend,
                  " / repetition ", rep_id, " (", length(ids), " RxCUIs)")
          runs <- stats::setNames(vector("list", length(suite)), suite)
          for (method in order) {
            runs[[method]] <- run_pair(ids, case, history, method, rep_id, backend)
          }
          ref <- if ("individual" %in% suite) "individual" else if ("bulk" %in% suite) "bulk" else
            if (any(suite != "none")) suite[suite != "none"][[1]] else "none"
          if (is.null(external)) {
            reference_source <- "within_run"
            ref_result <- runs[[ref]]$cold$result
            ref_row <- runs[[ref]]$cold$row
            ref_match <- TRUE
            ref_warning_count <- ref_row$n_warnings
            ref_valid <- .benchmark_ndc_status_ok(ref_row, history, ref) &&
              ref_warning_count == 0L && ref_row$n_http_failures == 0L && ref_row$n_cache_errors == 0L
            external_elapsed <- NA_real_
          } else {
            reference_source <- "external"
            ref <- external$method
            ref_result <- external$result
            ref_match <- .benchmark_ndc_reference_match(external, provenance)
            ref_warning_count <- if (is.null(external$warnings)) NA_integer_ else length(external$warnings)
            ref_valid <- .benchmark_ndc_status_ok(.benchmark_ndc_status_summary(ref_result), history, ref) &&
              (is.na(ref_warning_count) || ref_warning_count == 0L)
            external_elapsed <- external$elapsed_sec
          }
          for (method in suite) {
            for (phase in names(runs[[method]])) {
              run <- runs[[method]][[phase]]
              expected <- if (method == "none") {
                dplyr::distinct(dplyr::mutate(ref_result, ndc_status = NA_character_))
              } else ref_result
              row <- run$row
              individual_elapsed <- if ("individual" %in% suite) runs$individual[[phase]]$row$elapsed_sec else NA_real_
              rows[[length(rows) + 1L]] <- dplyr::bind_cols(tibble::tibble(
                run_id = run$run_id, case = case, history = history, repetition = rep_id,
                method = method, cache_backend = backend, n_rxcuis = length(ids),
                reference_method = ref, reference_source = reference_source,
                individual_reference = ref == "individual",
                reference_provenance_match = ref_match,
                reference_warning_count = ref_warning_count,
                reference_valid = ref_valid, external_reference_elapsed_sec = external_elapsed
              ), row, tibble::tibble(
                associations_identical = identical(.benchmark_ndc_associations(run$result),
                                                   .benchmark_ndc_associations(ref_result)),
                associations_equal = .benchmark_ndc_equal(.benchmark_ndc_associations(run$result),
                                                          .benchmark_ndc_associations(ref_result)),
                output_identical = identical(run$result, expected),
                output_equal = .benchmark_ndc_equal(run$result, expected),
                warm_identical = if (phase == "warm") identical(run$result, runs[[method]]$cold$result) else NA,
                warm_equal = if (phase == "warm") .benchmark_ndc_equal(run$result, runs[[method]]$cold$result) else NA,
                speedup_vs_individual = if (row$elapsed_sec > 0) individual_elapsed / row$elapsed_sec else NA_real_,
                status_complete = if (method == "none") all(is.na(run$result$ndc_status)) else row$n_missing_status_rows == 0L,
                status_expected = row$n_other_status_rows == 0L &&
                  (history != "active" || method == "none" || row$n_active_rows == row$n_ndc_rows)
              ))
            }
          }
          results[[length(results) + 1L]] <- list(case = case, history = history,
            repetition = rep_id, cache_backend = backend, runs = runs)
        }
      }
    }
  }
  .benchmark_ndc_check_version(provenance)
  summary <- dplyr::bind_rows(rows)
  # Order-independent complete records are the scientific check. Retain exact
  # identical() diagnostics separately. Unverified external releases never pass.
  summary$checks_passed <- with(summary, n_unique_ndcs > 0L & n_warnings == 0L &
    n_http_failures == 0L & n_cache_errors == 0L & reference_valid &
    !is.na(reference_provenance_match) & reference_provenance_match &
    associations_equal & output_equal & status_complete & status_expected &
    (is.na(warm_equal) | warm_equal))
  request_stats <- dplyr::bind_rows(lapply(results, function(group) {
    dplyr::bind_rows(lapply(group$runs, function(pair) {
      dplyr::bind_rows(lapply(pair, function(run) {
        # rep() retains a typed zero-row result if no endpoints were observed.
        dplyr::mutate(run$request_stats, run_id = rep(run$run_id, nrow(run$request_stats)), .before = 1L)
      }))
    }))
  }))
  request_stats <- dplyr::left_join(request_stats,
    dplyr::select(summary, run_id, case, history, repetition, method, cache_backend, phase),
    by = "run_id")
  out <- c(list(summary = summary, request_stats = request_stats, results = results), manifest)
  if (!is.null(output_dir)) {
    utils::write.csv(summary, file.path(output_dir, "summary.csv"), row.names = FALSE)
    utils::write.csv(request_stats, file.path(output_dir, "request_stats.csv"), row.names = FALSE)
    # Final RDS is published last; its presence marks a completed benchmark.
    .benchmark_ndc_save(out, file.path(output_dir, "benchmark.rds"))
  }
  if (!all(summary$checks_passed)) {
    warning("Some benchmark rows require review; inspect checks_passed and warnings.", call. = FALSE)
  }
  out
}
