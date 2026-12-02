# Version metadata is kept separately from the response cache. It is never
# persisted to disk, and is keyed by the configured service URL and source.
.rxref_version_env <- new.env(parent = emptyenv())

.rxref_version_interval <- function() {
  x <- getOption("rxref.version_check_interval", 900)
  if (!is.numeric(x) || length(x) != 1L || is.na(x) ||
      !is.finite(x) || x < 0) {
    stop("`version_check_interval` must be a finite non-negative number.",
         call. = FALSE)
  }
  x
}

.rxref_rxnorm_url <- function() {
  getOption("rxref.base_url", "https://rxnav.nlm.nih.gov/REST")
}

.rxref_rxclass_url <- function() {
  getOption("rxref.rxclass_base_url", "https://rxnav.nlm.nih.gov/REST/rxclass")
}

.rxref_version_value <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x) ||
      !nzchar(trimws(x))) {
    return(NA_character_)
  }
  trimws(x)
}

.rxref_observe_version <- function(service, base_url, source = NULL,
                                   fetch, refresh = FALSE) {
  key <- digest::digest(list(service, base_url, source))
  old <- .rxref_version_env[[key]]
  interval <- .rxref_version_interval()

  if (!isTRUE(refresh) && !is.null(old)) {
    age <- as.numeric(difftime(Sys.time(), old$checked_at, units = "secs"))
    if (age >= 0 && age < interval) {
      return(old$value)
    }
  }

  value <- tryCatch(
    fetch(),
    rxref_api_error = function(e) {
      # A failed refresh must not make stale metadata eligible for reuse.
      if (!is.null(old)) {
        old$checked_at <- as.POSIXct(0, origin = "1970-01-01", tz = "UTC")
        .rxref_version_env[[key]] <- old
      }
      if (inherits(e, "rxref_version_error")) stop(e)
      rx_abort_api(
        paste0("Could not verify ", service, " version metadata."),
        class = "rxref_version_error", parent = e
      )
    }
  )
  .rxref_version_env[[key]] <- list(value = value, checked_at = Sys.time())

  if (!is.null(old) && !identical(old$value, value)) {
    label <- if (is.null(source)) service else paste(service, source)
    cli::cli_warn(
      c(
        "{label} version metadata changed.",
        "i" = "Previously cached responses from the old version will not be reused for the new version.",
        "i" = "If you are generating a medication list, restart the pipeline and capture fresh provenance."
      ),
      class = "rxref_version_changed"
    )
  }

  value
}

.rxref_rxnorm_version <- function(base_url = .rxref_rxnorm_url(),
                                  refresh = FALSE) {
  .rxref_observe_version(
    service = "RxNorm",
    base_url = base_url,
    refresh = refresh,
    fetch = function() {
      res <- rx_get_json_uncached("/version", base_url = base_url,
                                  metadata = TRUE)
      version <- .rxref_version_value(rx_pluck(res, "version"))
      api_version <- .rxref_version_value(rx_pluck(res, "apiVersion"))

      if (anyNA(c(version, api_version))) {
        rx_abort_api(
          "RxNorm version metadata is missing or invalid; cannot identify the response-cache version.",
          class = "rxref_version_error"
        )
      }

      tibble::tibble(rxnorm_version = version, api_version = api_version)
    }
  )
}

#' Get the current RxNorm release and API versions
#'
#' Queries the configured RxNorm server directly, bypassing the response cache.
#' The returned data release identifier is preserved in the format supplied by
#' RxNorm. This function refreshes the version used for subsequent cache lookups.
#'
#' @return A one-row tibble with `rxnorm_version` and `api_version`.
#' @seealso [rxref_provenance()], [rxclass_version()]
#' @examples
#' \dontrun{
#' rxnorm_version()
#' }
#' @export
rxnorm_version <- function() {
  .rxref_rxnorm_version(refresh = TRUE)
}

.rxref_normalize_sources <- function(x) {
  if (!is.character(x) || anyNA(x)) {
    stop("`rela_source` must be a character vector without missing values.",
         call. = FALSE)
  }
  x <- unique(toupper(trimws(x)))
  if (any(!grepl("^[A-Z][A-Z0-9_]*$", x))) {
    stop("Invalid RxClass relationship source identifier.", call. = FALSE)
  }
  x
}

.rxref_rxclass_version <- function(source, base_url = .rxref_rxclass_url(),
                                   refresh = FALSE) {
  if (identical(source, "DAILYMED")) {
    return(NA_character_)
  }

  .rxref_observe_version(
    service = "RxClass",
    base_url = base_url,
    source = source,
    refresh = refresh,
    fetch = function() {
      res <- rxclass_get_json_uncached(
        paste0("/version/", source), base_url = base_url, metadata = TRUE
      )
      .rxref_version_value(rx_pluck(res, "relaSourceVersion"))
    }
  )
}

#' Get RxClass relationship-source versions
#'
#' Retrieves release identifiers from the configured RxClass server. DailyMed
#' is updated on a rolling basis and does not have a release identifier.
#' A missing identifier is represented by `NA_character_` rather than by a
#' guessed version. API request errors are propagated.
#'
#' @param rela_source Character vector of relationship sources, such as `"ATC"`,
#'   `"ATCPROD"`, `"MEDRT"`, `"FDASPL"`, `"SNOMEDCT"`, `"VA"`, or `"DAILYMED"`.
#'   `"RXNORM"` retrieves the RxNorm release used by the RxClass server.
#' @return A tibble with `rela_source`, `version`, and `version_status`
#'   (`"versioned"`, `"rolling"`, or `"unavailable"`).
#' @seealso [rxnorm_version()], [rxref_provenance()]
#' @examples
#' \dontrun{
#' rxclass_version(c("ATC", "MEDRT", "DAILYMED"))
#' }
#' @export
rxclass_version <- function(rela_source) {
  sources <- .rxref_normalize_sources(rela_source)
  base_url <- .rxref_rxclass_url()
  versions <- vapply(sources, .rxref_rxclass_version, character(1),
                     base_url = base_url, refresh = TRUE, USE.NAMES = FALSE)

  tibble::tibble(
    rela_source = sources,
    version = versions,
    version_status = as.character(ifelse(
      sources == "DAILYMED", "rolling",
      ifelse(is.na(versions), "unavailable", "versioned")
    ))
  )
}

#' Capture rxref data-source provenance
#'
#' Records the currently reported data and software versions and configured API
#' URLs. Call immediately before a pipeline, and use [rxref_check_version()]
#' before saving the results. This is a point-in-time observation, not a frozen
#' snapshot of the remote data or a guarantee of query-level consistency.
#'
#' @param rela_sources Optional character vector of RxClass relationship sources
#'   used in the pipeline. `NULL` (default) records RxNorm only. Supply all
#'   sources used in a class-based workflow, including DailyMed if applicable.
#' @return A named list suitable for saving as RDS or JSON.
#' @seealso [rxnorm_version()], [rxclass_version()], [rxref_check_version()]
#' @examples
#' \dontrun{
#' provenance <- rxref_provenance(rela_sources = c("ATC", "MEDRT"))
#' saveRDS(provenance, "provenance.rds")
#' }
#' @export
rxref_provenance <- function(rela_sources = NULL) {
  sources <- if (is.null(rela_sources)) character() else
    .rxref_normalize_sources(rela_sources)
  captured_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  norm <- rxnorm_version()
  cls <- if (length(sources)) rxclass_version(unique(c("RXNORM", sources))) else NULL

  list(
    captured_at_utc = captured_at,
    rxref_version = as.character(utils::packageVersion("rxref")),
    r_version = as.character(getRversion()),
    rxnorm_version = norm$rxnorm_version[[1]],
    api_version = norm$api_version[[1]],
    rxnorm_base_url = .rxref_rxnorm_url(),
    rxclass_base_url = if (length(sources)) .rxref_rxclass_url() else NULL,
    rxclass_versions = cls,
    cache_type = class(.rxref_get_cache())[[1]],
    version_check_interval = .rxref_version_interval()
  )
}

#' Check whether observed API versions match captured provenance
#'
#' Refreshes live metadata, then compares data release identifiers, the RxNorm
#' API version, and the relevant configured server URLs with those in an
#' earlier [rxref_provenance()] result. An observed mismatch raises an error.
#' Matching identifiers do not prove that all intervening responses were from
#' the same release. Sources without a release identifier cannot be verified.
#'
#' @param provenance A list returned by [rxref_provenance()].
#' @return Invisibly `TRUE` if all recorded identifiers match; `NA` with a
#'   warning if any recorded source lacks a comparable identifier. Errors on
#'   a detected mismatch or failure to retrieve metadata.
#' @examples
#' \dontrun{
#' provenance <- rxref_provenance()
#' drugs <- find_ingredients("lisinopril")
#' rxref_check_version(provenance)
#' }
#' @export
rxref_check_version <- function(provenance) {
  if (!is.list(provenance) ||
      !all(c("rxnorm_version", "api_version", "rxnorm_base_url",
             "rxclass_base_url", "rxclass_versions") %in% names(provenance))) {
    stop("`provenance` must be a list returned by rxref_provenance().",
         call. = FALSE)
  }

  cls <- provenance$rxclass_versions
  sources <- if (is.null(cls)) NULL else cls$rela_source
  now <- rxref_provenance(rela_sources = sources)
  fields <- c("rxnorm_version", "api_version", "rxnorm_base_url", "rxclass_base_url")
  changed <- fields[!vapply(fields, function(x) {
    identical(provenance[[x]], now[[x]])
  }, logical(1))]
  unknown <- character()

  if (!is.null(cls)) {
    new_versions <- now$rxclass_versions$version[
      match(cls$rela_source, now$rxclass_versions$rela_source)
    ]
    old_versions <- cls$version
    comparable <- !is.na(old_versions) & !is.na(new_versions)
    changed_sources <- cls$rela_source[comparable & old_versions != new_versions]
    if (length(changed_sources)) {
      changed <- c(changed, paste0("RxClass: ", changed_sources))
    }
    unknown <- cls$rela_source[!comparable]
  }

  if (length(changed)) {
    cli::cli_abort(
      c("API version or server changed: {paste(changed, collapse = ', ')}.",
        "i" = "Restart the pipeline with fresh provenance before saving results."),
      class = "rxref_version_mismatch"
    )
  }

  if (length(unknown)) {
    cli::cli_warn(
      "Version consistency cannot be verified for: {paste(unknown, collapse = ', ')}.",
      class = "rxref_version_unverifiable"
    )
    return(invisible(NA))
  }

  invisible(TRUE)
}
