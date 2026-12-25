# Count distinct nonempty NDCs across the entire mapping.
.rxref_ndc_bulk_threshold <- 100L

# Status is current, even when an NDC has several historical intervals.
# Let the HTTP layer retry a failed lookup, then share its final result.
.rxref_ndc_status_individual <- function(ndcs, show_progress = interactive()) {
  out <- rep(NA_character_, length(ndcs))
  valid <- !is.na(ndcs) & nzchar(ndcs)

  if (!any(valid)) {
    return(out)
  }

  unique_ndcs <- unique(ndcs[valid])
  lookup <- function(n) {
    # hyphenate to 5-4-2 for the status endpoint
    ndc_h <- hyphenate_ndc_5_4_2(n)

    st <- rx_try_optional_api(
      rx_get_json("/ndcstatus", query = list(ndc = ndc_h)),
      fallback = NULL,
      context = paste0("Could not retrieve NDC status for ", ndc_h)
    )

    # common JSON shape: ndcStatus$status
    status_value <- rx_scalar_chr(rx_pluck_chr(st, "ndcStatus", "status"))

    if (is.na(status_value) || !nzchar(status_value)) {
      status_value <- NA_character_
    }

    status_value
  }

  statuses <- .rxref_progress_map(
    unique_ndcs, lookup,
    name = "Checking individual NDC statuses",
    show_progress = show_progress, min_n = 5L, mapper = purrr::map_chr
  )

  # Match back to the original rows without collapsing associations.
  out[valid] <- statuses[match(ndcs[valid], unique_ndcs)]
  out
}

# History affects how auto works, not which method is the default.
.rxref_resolve_status_method <- function(status_method, history) {
  if (is.null(status_method)) {
    return("auto")
  }
  match.arg(status_method, c("individual", "bulk", "none", "auto"))
}

# Reject contradictory requests before any mapping API calls.
.rxref_validate_status_method <- function(status_method, status) {
  if (identical(status_method, "none") && !is.null(status)) {
    cli::cli_abort("{.arg status_method} = \"none\" cannot be combined with a non-NULL status filter.")
  }
  invisible(NULL)
}

# Cache only the compact, extracted vectors. The distinct namespace prevents
# collisions with memoised JSON responses stored in the same cachem object.
.rxref_ndc_bulk_key <- function(base_url, version) {
  digest::digest(list(
    schema = "rxref-ndc-status-bulk-v1",
    service = "RxNorm",
    base_url = base_url,
    rxnorm_version = version$rxnorm_version,
    api_version = version$api_version,
    statuses = c("ACTIVE", "OBSOLETE")
  ))
}

# Check for an observed change without relying on the periodic refresh interval.
.rxref_ndc_bulk_check_version <- function(base_url, version) {
  current <- .rxref_rxnorm_version(base_url = base_url, refresh = TRUE)
  if (!identical(base_url, .rxref_rxnorm_url()) ||
      !identical(current, version)) {
    cli::cli_abort(
      c("RxNorm version or server changed during bulk NDC status retrieval.",
        "i" = "Restart the mapping with fresh provenance."),
      class = "rxref_version_mismatch"
    )
  }
  invisible(NULL)
}

# Request a bulk list without memoising the raw parsed JSON. A malformed or
# empty result must not masquerade as a valid bulk status list.
.rxref_ndc_bulk_fetch <- function(status, base_url) {
  # Never turn one failed bulk download into thousands of individual calls.
  res <- tryCatch(
    rx_get_json_uncached(
      "/allNDCstatus", query = list(status = status), base_url = base_url
    ),
    rxref_api_error = function(e) {
      e$message <- paste(
        paste("Could not retrieve the bulk", status, "NDC list."),
        e$message,
        'Retry later or use status_method = "individual" (potentially many requests).',
        sep = "\n"
      )
      stop(e)
    }
  )
  ndcs <- rx_pluck_chr(res, "ndcList", "ndc")
  if (!length(ndcs) || anyNA(ndcs) ||
      any(!grepl("^[0-9]{11}$", ndcs))) {
    rx_abort_api(
      paste0("Invalid or empty bulk NDC list for status ", status, "."),
      class = "rxref_response_error"
    )
  }
  unique(ndcs)
}

# Populate a single cache entry only after both lists have been validated
# and the reported release and API version have been checked again.
.rxref_ndc_bulk_load <- function(cache, key, base_url, version,
                                 show_progress = interactive()) {
  .rxref_ndc_bulk_check_version(base_url, version)
  if (isTRUE(show_progress)) {
    message("Retrieving bulk NDC status lists (ACTIVE and OBSOLETE).")
  }
  lists <- list(
    ACTIVE = .rxref_ndc_bulk_fetch("ACTIVE", base_url),
    OBSOLETE = .rxref_ndc_bulk_fetch("OBSOLETE", base_url)
  )
  .rxref_ndc_bulk_check_version(base_url, version)
  if (any(lists$ACTIVE %in% lists$OBSOLETE)) {
    rx_abort_api(
      "Bulk ACTIVE and OBSOLETE NDC lists overlap; status cannot be assigned reliably.",
      class = "rxref_response_error"
    )
  }
  cache$set(key, lists)
  lists
}

# Dispatch after all NDC associations have been collected.
.rxref_ndc_status_values <- function(ndcs, status_method,
                                     show_progress = interactive(),
                                     history = NULL) {
  out <- rep(NA_character_, length(ndcs))
  valid <- !is.na(ndcs) & nzchar(ndcs)
  if (identical(status_method, "none") || !any(valid)) return(out)

  if (identical(status_method, "auto") && identical(history, "active")) {
    # getNDCs returns active RxNorm-curated NDCs in CMS 11-digit format.
    # Do not infer a status for missing or unexpected code formats.
    active <- valid & grepl("^[0-9]{11}$", ndcs)
    out[active] <- "ACTIVE"
    unexpected <- valid & !active
    if (any(unexpected)) {
      out[unexpected] <- .rxref_ndc_status_individual(
        ndcs[unexpected], show_progress = show_progress
      )
    }
    return(out)
  }

  if (identical(status_method, "individual")) {
    return(.rxref_ndc_status_individual(ndcs, show_progress = show_progress))
  }

  base_url <- .rxref_rxnorm_url()
  version <- .rxref_rxnorm_version(base_url = base_url)
  cache <- .rxref_get_cache()
  key <- .rxref_ndc_bulk_key(base_url, version)

  lists <- .rxref_stats_cache_get(
    cache = cache,
    key = key,
    bucket = .rxref_stats_bucket(
      service = "RxNorm",
      path = "/allNDCstatus",
      request_type = "bulk_cache"
    ),
    null_is_missing = TRUE
  )
  # The threshold counts unique NDCs, not rows or individual cache misses.
  # A warm bulk cache can be used even for a small mapping.
  if (identical(status_method, "auto") && is.null(lists) &&
      length(unique(ndcs[valid])) < .rxref_ndc_bulk_threshold) {
    return(.rxref_ndc_status_individual(ndcs, show_progress = show_progress))
  }

  if (is.null(lists)) {
    lists <- .rxref_ndc_bulk_load(cache, key, base_url, version,
                                  show_progress = show_progress)
  } else if (isTRUE(show_progress)) {
    message("Using cached bulk NDC status lists.")
  }

  if (isTRUE(show_progress)) {
    message("Matching NDCs against the bulk status lists.")
  }

  out[valid & ndcs %in% lists$ACTIVE] <- "ACTIVE"
  out[valid & ndcs %in% lists$OBSOLETE] <- "OBSOLETE"

  # Preserve legacy treatment of unmatched NDCs, including optional failures.
  # Do not infer ALIEN or UNKNOWN from absence in the two bulk lists.
  unmatched <- valid & is.na(out)
  if (any(unmatched)) {
    if (isTRUE(show_progress)) {
      count <- length(unique(ndcs[unmatched]))
      message("Checking unmatched NDCs individually (", count, " distinct).")
    }
    out[unmatched] <- .rxref_ndc_status_individual(
      ndcs[unmatched], show_progress = show_progress
    )
    .rxref_ndc_bulk_check_version(base_url, version)
  }
  if (isTRUE(show_progress)) {
    message("Finished assigning NDC statuses.")
  }
  out
}
