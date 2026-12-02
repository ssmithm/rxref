# Developer-only live benchmarks. Source from the rxref package root after
# devtools::load_all(); sourcing this file does not perform any API requests.
#
#   source("data-raw/benchmark_ndc_mapping.R")
#   b <- benchmark_ndc_mapping(cases = list(antihtn = test_ids))
#   print(b$summary, n = Inf, width = Inf)
#
# See README in the accompanying implementation notes for larger workloads.

benchmark_ndc_ingredients <- list(
  antihypertensives = c("lisinopril", "losartan", "amlodipine"),
  glp1 = c("semaglutide", "dulaglutide", "tirzepatide"),
  dementia = c("donepezil", "rivastigmine", "galantamine", "memantine"),
  insulins = c("insulin glargine", "insulin lispro", "insulin aspart"),
  statins = c("atorvastatin", "rosuvastatin", "simvastatin")
)

# Stop for observed version changes, rather than accepting a mixed-release
# benchmark. Other API warnings are recorded for subsequent review.
.benchmark_ndc_capture <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      if (inherits(w, "rxref_version_changed")) {
        stop("Observed a version change during benchmarking; rerun with fresh provenance.",
             call. = FALSE)
      }
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = warnings)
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

.benchmark_ndc_associations <- function(x) {
  dplyr::distinct(dplyr::select(x, -dplyr::all_of("ndc_status")))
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

# Timing excludes the explicit provenance checks, which run around every
# measurement. Internal metadata checks required by the method are included.
.benchmark_ndc_measure <- function(ids, history, method, phase, provenance,
                                   show_progress) {
  stopifnot(isTRUE(rxref::rxref_check_version(provenance)))
  before <- rxref::rxref_cache_info()$n_keys[[1]]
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
  stopifnot(isTRUE(rxref::rxref_check_version(provenance)))
  after <- rxref::rxref_cache_info()$n_keys[[1]]
  result <- captured$value$result
  if (!all(c("rxcui", "ndc11", "ndc_status") %in% names(result))) {
    stop("Unexpected mapping output schema.", call. = FALSE)
  }
  valid <- !is.na(result$ndc11) & nzchar(result$ndc11)
  row <- tibble::tibble(
    phase = phase, elapsed_sec = captured$value$elapsed,
    cache_keys_before = before, cache_keys_after = after,
    cache_keys_delta = after - before,
    n_rows = nrow(result), n_ndc_rows = sum(valid),
    n_unique_ndcs = length(unique(result$ndc11[valid])),
    n_active_rows = sum(valid & result$ndc_status %in% "ACTIVE"),
    n_obsolete_rows = sum(valid & result$ndc_status %in% "OBSOLETE"),
    n_alien_rows = sum(valid & result$ndc_status %in% "ALIEN"),
    n_unknown_rows = sum(valid & result$ndc_status %in% "UNKNOWN"),
    n_other_status_rows = sum(valid & !is.na(result$ndc_status) &
      !result$ndc_status %in% c("ACTIVE", "OBSOLETE", "ALIEN", "UNKNOWN")),
    n_missing_status_rows = sum(valid & is.na(result$ndc_status)),
    n_warnings = length(captured$warnings),
    warnings = paste(captured$warnings, collapse = " | ")
  )
  list(row = row, result = result)
}

# cases: named list of exact product RxCUI vectors; NULL discovers inputs.
# methods: NULL chooses a history-specific suite. Otherwise supply any of
#          individual, default, bulk, auto, none.
# output_dir: optional new/empty directory for summary, inputs and results.
# max_products = Inf intentionally removes the discovery workload cap.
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
    show_progress = interactive()
) {
  check_choices <- function(x, choices, arg) {
    if (!is.character(x) || !length(x) || anyNA(x) ||
        !all(x %in% choices) || anyDuplicated(x)) {
      stop("Invalid or duplicate values in `", arg, "`.", call. = FALSE)
    }
  }
  check_choices(histories, c("active", "direct", "all"), "histories")
  if (!is.null(methods)) {
    check_choices(methods, c("individual", "default", "bulk", "auto", "none"), "methods")
  }
  stopifnot(is.numeric(repetitions), length(repetitions) == 1L,
            is.finite(repetitions), repetitions >= 1, repetitions == floor(repetitions),
            is.logical(warm), length(warm) == 1L, !is.na(warm),
            is.numeric(cache_max_size), length(cache_max_size) == 1L,
            is.finite(cache_max_size), cache_max_size > 0,
            is.numeric(max_products), length(max_products) == 1L,
            !is.na(max_products), max_products >= 1,
            max_products == floor(max_products))
  if (!is.null(output_dir)) {
    stopifnot(is.character(output_dir), length(output_dir) == 1L,
              !is.na(output_dir), nzchar(output_dir))
    if (file.exists(output_dir) && (!dir.exists(output_dir) ||
        length(list.files(output_dir, all.files = TRUE, no.. = TRUE)))) {
      stop("Choose a new or empty output directory.", call. = FALSE)
    }
  }

  # Temporarily replace the configured cache; restore it even after errors.
  # The version metadata environment is intentionally not reset.
  withr::local_options(list(rxref.cache = cachem::cache_mem(max_size = cache_max_size)))
  provenance <- rxref::rxref_provenance()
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
  if (!is.list(cases) || !length(cases) || is.null(names(cases)) ||
      anyNA(names(cases)) || any(!nzchar(names(cases))) || anyDuplicated(names(cases))) {
    stop("`cases` must be a uniquely named, nonempty list of RxCUI vectors.", call. = FALSE)
  }
  cases <- lapply(cases, function(ids) {
    if (!is.character(ids) || !length(ids) || anyNA(ids) ||
        any(!grepl("^[0-9]+$", ids))) {
      stop("Each case must contain nonmissing character RxCUIs.", call. = FALSE)
    }
    unique(ids)
  })
  stopifnot(isTRUE(rxref::rxref_check_version(provenance)))

  # Separate cache per method/repetition. Warm timing reuses only its own cache.
  run_pair <- function(ids, history, method) {
    withr::local_options(list(rxref.cache = cachem::cache_mem(max_size = cache_max_size)))
    cold <- .benchmark_ndc_measure(ids, history, method, "cold", provenance, show_progress)
    out <- list(cold = cold)
    if (warm) out$warm <- .benchmark_ndc_measure(ids, history, method, "warm", provenance, show_progress)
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
      for (rep_id in seq_len(repetitions)) {
        # Rotate order on successive repetitions to reduce fixed-order bias.
        order <- suite[((seq_along(suite) + rep_id - 2L) %% length(suite)) + 1L]
        message("Benchmark: ", case, " / ", history, " / repetition ", rep_id,
                " (", length(ids), " RxCUIs)")
        runs <- stats::setNames(vector("list", length(suite)), suite)
        for (method in order) {
          message("  Method: ", method)
          runs[[method]] <- run_pair(ids, history, method)
        }
        # Prefer an independent individual reference. Without it, compare to
        # another status-bearing method, explicitly label the reference.
        ref <- if ("individual" %in% suite) "individual" else if ("bulk" %in% suite) "bulk" else
          if (any(suite != "none")) suite[suite != "none"][[1]] else "none"
        ref_result <- runs[[ref]]$cold$result
        for (method in suite) {
          for (phase in names(runs[[method]])) {
            run <- runs[[method]][[phase]]
            expected <- if (method == "none") {
              dplyr::distinct(dplyr::mutate(ref_result, ndc_status = NA_character_))
            } else ref_result
            row <- run$row
            individual_elapsed <- if ("individual" %in% suite) runs$individual[[phase]]$row$elapsed_sec else NA_real_
            rows[[length(rows) + 1L]] <- dplyr::bind_cols(tibble::tibble(
              case = case, history = history, repetition = rep_id,
              method = method, n_rxcuis = length(ids), reference_method = ref,
              individual_reference = ref == "individual"
            ), row, tibble::tibble(
              associations_identical = identical(.benchmark_ndc_associations(run$result),
                                                 .benchmark_ndc_associations(ref_result)),
              output_identical = identical(run$result, expected),
              warm_identical = if (phase == "warm") identical(run$result, runs[[method]]$cold$result) else NA,
              speedup_vs_individual = if (row$elapsed_sec > 0) individual_elapsed / row$elapsed_sec else NA_real_,
              status_complete = if (method == "none") all(is.na(run$result$ndc_status)) else row$n_missing_status_rows == 0L,
              status_expected = row$n_other_status_rows == 0L &&
                (history != "active" || method == "none" || row$n_active_rows == row$n_ndc_rows)
            ))
          }
        }
        results[[length(results) + 1L]] <- list(case = case, history = history,
                                              repetition = rep_id, runs = runs)
      }
    }
  }
  stopifnot(isTRUE(rxref::rxref_check_version(provenance)))
  summary <- dplyr::bind_rows(rows)
  # No-NDC workloads and warnings are review flags, not evidence of equivalence.
  summary$checks_passed <- with(summary, n_unique_ndcs > 0L & n_warnings == 0L &
    associations_identical & output_identical & status_complete & status_expected &
    (is.na(warm_identical) | warm_identical))
  inputs <- dplyr::bind_rows(lapply(names(cases), function(case) {
    tibble::tibble(case = case, rxcui = cases[[case]])
  }))
  out <- list(summary = summary, inputs = inputs, provenance = provenance,
              settings = list(histories = histories, methods = methods, repetitions = repetitions,
                              warm = warm, cache_max_size = cache_max_size,
                              rate_delay = config$rate_delay, max_products = max_products,
                              git = git, session_info = utils::sessionInfo()),
              discovery = discovery, results = results)
  if (!is.null(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(output_dir)) stop("Could not create output directory.", call. = FALSE)
    utils::write.csv(summary, file.path(output_dir, "summary.csv"), row.names = FALSE)
    utils::write.csv(inputs, file.path(output_dir, "inputs.csv"), row.names = FALSE)
    jsonlite::write_json(provenance, file.path(output_dir, "provenance.json"),
                         pretty = TRUE, auto_unbox = TRUE, na = "null", null = "null")
    saveRDS(out, file.path(output_dir, "benchmark.rds"))
  }
  if (!all(summary$checks_passed)) {
    warning("Some benchmark rows require review; inspect checks_passed and warnings.", call. = FALSE)
  }
  out
}
