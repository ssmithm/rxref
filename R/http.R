#' @importFrom digest digest
NULL

#' @keywords internal
#' @noRd
rx_http_client <- function(base_url = .rxref_rxnorm_url()) {
  httr2::request(base_url) |>
    httr2::req_user_agent(getOption("rxref.user_agent"))
}


#' @keywords internal
#' @noRd
rx_sleep <- function() {
  delay <- getOption("rxref.rate_delay", 0)
  if (isTRUE(delay > 0)) Sys.sleep(delay)
}

# httr2 may wrap the curl timeout in a more general request error.
# Walk the parent conditions to find the original cause.
.rxref_is_timeout <- function(e) {
  while (inherits(e, "condition")) {
    if (inherits(e, c("curl_error_operation_timedout", "httr2_timeout")) ||
        grepl("timed out|timeout was reached|operation too slow",
              conditionMessage(e), ignore.case = TRUE)) {
      return(TRUE)
    }
    e <- e$parent
  }
  FALSE
}

# Include only known API inputs, never the full URL or arbitrary parameters.
.rxref_request_context <- function(path, query) {
  keys <- intersect(names(query), c(
    "ndc", "rxcui", "classId", "relaSource", "status", "tty",
    "name", "drugName", "string"
  ))
  inputs <- vapply(keys, function(key) {
    value <- paste(query[[key]], collapse = ",")
    # Keep each input on one line and limit the length of error messages.
    value <- gsub("[[:cntrl:]]", " ", value)
    value <- substr(value, 1L, 100L)
    paste0(key, "=", value)
  }, character(1))
  list(endpoint = path, inputs = inputs)
}

# Attach the same diagnostic fields to every failure. A connection failure
# has no HTTP status, while a JSON parsing failure may have status 200.
.rxref_abort_request <- function(context, message, class, parent = NULL) {
  if (!is.null(context$endpoint)) {
    details <- paste(c(context$endpoint, context$inputs), collapse = " ")
    message <- paste(message, details, sep = "\n")
  }

  rx_abort_api(
    message = message,
    class = class,
    parent = parent,
    service = context$service,
    status_code = context$status,
    endpoint = context$endpoint,
    inputs = context$inputs
  )
}

# Use the same classification whether httr2 raised an error or returned
# a response with an unsuccessful status.
.rxref_abort_http <- function(context, parent = NULL) {
  status <- context$status

  if (is.na(status)) {
    .rxref_abort_request(
      context,
      paste(context$service, "API returned an HTTP error."),
      "rxref_http_error",
      parent
    )
  }

  if (status == 429L) {
    class <- "rxref_rate_limit_error"
    hint <- "The request may have been rate-limited. Try again later."
  } else if (status == 404L) {
    class <- "rxref_not_found_error"
    hint <- "The requested endpoint or resource was not found."
  } else if (status >= 500L) {
    class <- "rxref_server_error"
    hint <- "This appears to be a temporary server-side issue. Please retry later."
  } else {
    class <- "rxref_http_error"
    hint <- "The API returned an unsuccessful response."
  }

  message <- sprintf(
    "%s API request failed with status %d. %s",
    context$service, status, hint
  )
  .rxref_abort_request(context, message, class, parent)
}

# httr2 usually raises an error for 4xx and 5xx responses before
# req_perform() returns. Check for an HTTP response first.
.rxref_handle_request_error <- function(e, context) {
  if (inherits(e, "httr2_http")) {
    if (inherits(e$resp, "httr2_response")) {
      context$status <- httr2::resp_status(e$resp)
    } else if (is.numeric(e$status) && length(e$status) == 1L) {
      context$status <- e$status
    }

    .rxref_abort_http(context, parent = e)
  }

  # Keep timeouts compatible with existing connection error handlers.
  if (.rxref_is_timeout(e)) {
    .rxref_abort_request(
      context,
      paste(context$service, "API request timed out."),
      c("rxref_timeout_error", "rxref_connection_error"),
      parent = e
    )
  }

  connection_message <- grepl(
    "could not resolve host|failed to connect",
    conditionMessage(e),
    ignore.case = TRUE
  )

  if (inherits(e, c("httr2_failure", "curl_error")) || connection_message) {
    .rxref_abort_request(
      context,
      paste(context$service, "API request failed. rxref could not connect to the API."),
      "rxref_connection_error",
      parent = e
    )
  }

  # Optional lookups can turn API failures into missing values.
  # Let unrelated errors propagate so programming mistakes stay visible.
  stop(e)
}

# An empty body can trigger a read error or yield an empty string.
# Both cases should produce the same rxref error.
.rxref_read_response <- function(response, context) {
  empty_message <- paste(context$service, "API response was empty.")

  body <- tryCatch(
    httr2::resp_body_string(response),
    error = function(e) {
      if (grepl("empty body", conditionMessage(e), ignore.case = TRUE)) {
        .rxref_abort_request(context, empty_message, "rxref_empty_response_error", e)
      }

      .rxref_abort_request(
        context,
        paste(context$service, "API response could not be read."),
        "rxref_response_error",
        parent = e
      )
    }
  )

  if (!nzchar(trimws(body))) {
    .rxref_abort_request(context, empty_message, "rxref_empty_response_error")
  }

  body
}

#' Perform an RxNav/RxClass request and parse JSON
#'
#' @param req An httr2 request object.
#' @param service Character label for the service, e.g. "RxNorm" or "RxClass".
#'
#' @return Parsed JSON as a list.
#'
#' @keywords internal
#' @noRd
rx_perform_json <- function(req, service = "RxNav") {
  # Direct callers may supply a plain httr2 request without endpoint details.
  details <- attr(req, "rxref_context", exact = TRUE)
  context <- list(
    service = service,
    endpoint = details$endpoint,
    inputs = details$inputs,
    status = NA_integer_
  )

  response <- tryCatch(
    httr2::req_perform(req),
    error = function(e) .rxref_handle_request_error(e, context)
  )

  # Also handle clients configured to return 4xx or 5xx responses directly.
  context$status <- httr2::resp_status(response)
  if (context$status >= 400L) {
    .rxref_abort_http(context)
  }

  body <- .rxref_read_response(response, context)
  tryCatch(
    jsonlite::fromJSON(body, simplifyVector = FALSE),
    error = function(e) {
      .rxref_abort_request(
        context,
        paste(service, "API response could not be parsed.",
              "The API returned malformed or unexpected JSON. Please retry later."),
        "rxref_json_error",
        parent = e
      )
    }
  )
}

# helpers for rx_get_json() caching
.rxref_memo_env <- new.env(parent = emptyenv())

.rxref_get_cache <- function() {
  opt <- getOption("rxref.cache")

  if (inherits(opt, "cachem")) {
    return(opt)
  }

  cachem::cache_mem()
}

# Shared uncached transport. Version requests use the same rate limiting,
# parsing and API error handling as data requests, but never use memoise.
.rxref_request_json <- function(client, path, query, service,
                                metadata = FALSE) {
  stats <- .rxref_stats_bucket(
    service,
    path,
    request_type = if (isTRUE(metadata)) "metadata" else "data"
  )

  # Measure deliberate rate-limiting delay separately.
  delay_start <- .rxref_stats_now()

  rx_sleep()

  stats$rate_delay_sec <- stats$rate_delay_sec +
    (.rxref_stats_now() - delay_start)

  # Construct the request using the existing implementation.
  path_json <- if (grepl("\\.json$", path)) {
    path
  } else {
    paste0(path, ".json")
  }

  req <- client |>
    httr2::req_url_path_append(path_json) |>
    httr2::req_url_query(!!!query, .multi = "explode")

  if (isTRUE(metadata)) {
    req <- httr2::req_headers(
      req,
      `Cache-Control` = "no-cache"
    )
  }

  attr(req, "rxref_context") <- .rxref_request_context(path, query)

  # Measure HTTP retrieval and JSON parsing.
  stats$http_calls <- stats$http_calls + 1

  request_start <- .rxref_stats_now()
  success <- FALSE

  on.exit({
    stats$http_elapsed_sec <- stats$http_elapsed_sec +
      (.rxref_stats_now() - request_start)

    if (success) {
      stats$http_successes <- stats$http_successes + 1
    } else {
      stats$http_failures <- stats$http_failures + 1
    }
  }, add = TRUE)

  result <- rx_perform_json(req, service = service)

  success <- TRUE

  result
}

rx_get_json_uncached <- function(path, query = list(),
                                 base_url = .rxref_rxnorm_url(),
                                 metadata = FALSE) {
  .rxref_request_json(rx_http_client(base_url), path, query, "RxNorm", metadata)
}

.make_rx_get_json <- function(cache) {
  memoise::memoise(
    function(path, query, base_url, version_key) {
      # version_key is intentionally part of the memoise key, not the URL.
      rx_get_json_uncached(path, query, base_url)
    },
    cache = .rxref_stats_cache_proxy(cache)
  )
}

#' @keywords internal
#' @noRd
rx_get_json <- function(path, query = list()) {
  base_url <- .rxref_rxnorm_url()
  version <- .rxref_rxnorm_version(base_url = base_url)
  cache <- .rxref_get_cache()

  if (is.null(.rxref_memo_env$rx_get_json) ||
      !identical(cache, .rxref_memo_env$rx_get_json_cache)) {
    .rxref_memo_env$rx_get_json <- .make_rx_get_json(cache)
    .rxref_memo_env$rx_get_json_cache <- cache
  }

  .rxref_stats_memo_call(
    service = "RxNorm",
    path = path,
    expr = .rxref_memo_env$rx_get_json(
      path = path,
      query = query,
      base_url = base_url,
      version_key = list(
        service = "RxNorm",
        version = version$rxnorm_version,
        api_version = version$api_version
      )
    )
  )
}

#' @keywords internal
#' @noRd
rxclass_http_client <- function(base_url = .rxref_rxclass_url()) {
  httr2::request(base_url) |>
    httr2::req_user_agent(getOption("rxref.user_agent"))
}

#' @keywords internal
#' @noRd
.rxclass_collapse_query <- function(x) {
  if (is.null(x)) return(NULL)
  if (length(x) == 0) return(NULL)
  paste(x, collapse = " ")
}

rxclass_get_json_uncached <- function(path, query = list(),
                                      base_url = .rxref_rxclass_url(),
                                      metadata = FALSE) {
  .rxref_request_json(rxclass_http_client(base_url), path, query, "RxClass", metadata)
}

# Only cache explicitly source-restricted endpoints whose source version
# can be identified. Unrestricted queries may include rolling DailyMed data.
.rxref_rxclass_cache_key <- function(path, query, base_url) {
  source <- query$relaSource
  path <- sub("\\.json$", "", path)
  if (!path %in% c("/class/byRxcui", "/class/byDrugName", "/classMembers", "/relas") ||
      !is.character(source) || length(source) != 1L || is.na(source) ||
      !source %in% c("ATC", "ATCPROD", "MEDRT", "FDASPL", "FMTSME", "VA",
                     "SNOMEDCT", "RXNORM")) {
    return(NULL)
  }

  # RxClass may be hosted on a different server than RxNorm. Obtain the
  # underlying RxNorm release from the RxClass server itself.
  rxnorm_release <- .rxref_rxclass_version("RXNORM", base_url = base_url)
  source_release <- if (source == "RXNORM") rxnorm_release else
    .rxref_rxclass_version(source, base_url = base_url)
  if (anyNA(c(rxnorm_release, source_release))) return(NULL)

  list(service = "RxClass", rxnorm_version = rxnorm_release,
       rela_source = source, source_version = source_release)
}

.make_rxclass_get_json <- function(cache) {
  memoise::memoise(
    function(path, query, base_url, version_key) {
      rxclass_get_json_uncached(path, query, base_url)
    },
    cache = .rxref_stats_cache_proxy(cache)
  )
}

#' @keywords internal
#' @noRd
rxclass_get_json <- function(path, query = list()) {
  base_url <- .rxref_rxclass_url()
  version_key <- .rxref_rxclass_cache_key(
    path,
    query,
    base_url
  )

  if (is.null(version_key)) {
    return(
      rxclass_get_json_uncached(path, query, base_url)
    )
  }

  cache <- .rxref_get_cache()

  if (is.null(.rxref_memo_env$rxclass_get_json) ||
      !identical(
        cache,
        .rxref_memo_env$rxclass_get_json_cache
      )) {
    .rxref_memo_env$rxclass_get_json <-
      .make_rxclass_get_json(cache)

    .rxref_memo_env$rxclass_get_json_cache <- cache
  }

  .rxref_stats_memo_call(
    service = "RxClass",
    path = path,
    expr = .rxref_memo_env$rxclass_get_json(
      path = path,
      query = query,
      base_url = base_url,
      version_key = version_key
    )
  )
}

#' @keywords internal
#' @noRd
null2chr <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  as.character(x[[1]])
}


# tidy helpers --------------------------------------------------------------

#' @keywords internal
#' @noRd
.as_tibble <- function(x) tibble::as_tibble(x, .name_repair = "unique")

#' @keywords internal
#' @noRd
null2na <- function(x) if (is.null(x)) NA else x

#' @keywords internal
#' @noRd
vec_recycle_len <- function(x, n) vctrs::vec_recycle(x, n)

#' @keywords internal
#' @noRd
is_rxcui <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) return(FALSE)

  # Only digits
  if (!grepl("^[0-9]+$", x)) return(FALSE)

  # If it's 10 or 11 digits, treat as NDC-ish, not RxCUI
  !nchar(x) %in% c(10L, 11L)
}

#' @keywords internal
#' @noRd
is_ndcish <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) return(FALSE)

  digits <- gsub("[^0-9]", "", x)

  grepl("^[0-9]{10,11}$", digits)
}


#' @keywords internal
#' @noRd
.ndc_parts_from_string <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    return(list(
      labeler = NA_character_,
      product = NA_character_,
      package = NA_character_,
      raw = x
    ))
  }

  raw <- x
  x <- trimws(x)

  # Preserve hyphenated structure if present
  cleaned <- gsub("[^0-9-]", "", x)

  if (grepl("^\\d+-\\d+-\\d+$", cleaned)) {
    p <- strsplit(cleaned, "-", fixed = TRUE)[[1]]

    return(list(
      labeler = p[[1]],
      product = p[[2]],
      package = p[[3]],
      raw = raw
    ))
  }

  digits <- gsub("[^0-9]", "", x)

  if (!grepl("^[0-9]{10,11}$", digits)) {
    return(list(
      labeler = NA_character_,
      product = NA_character_,
      package = NA_character_,
      raw = raw
    ))
  }

  # If 11 digits, assume already normalized 5-4-2
  if (nchar(digits) == 11L) {
    return(list(
      labeler = substr(digits, 1L, 5L),
      product = substr(digits, 6L, 9L),
      package = substr(digits, 10L, 11L),
      raw = raw
    ))
  }

  # If 10 digits and not hyphenated, grouping cannot be known reliably
  list(
    labeler = NA_character_,
    product = NA_character_,
    package = NA_character_,
    raw = raw
  )
}

#' @keywords internal
#' @noRd
ndc_to_11 <- function(ndc) {
  stopifnot(is.character(ndc))

  purrr::map_chr(ndc, function(x) {
    if (is.na(x) || !nzchar(x)) {
      return(NA_character_)
    }

    x <- trimws(x)

    # If already an 11-digit NDC, return digits only
    digits_only <- gsub("[^0-9]", "", x)

    if (nchar(digits_only) == 11 && !grepl("-", x)) {
      return(digits_only)
    }

    # Handle hyphenated FDA 10-digit formats
    parts <- strsplit(x, "-", fixed = TRUE)[[1]]

    if (length(parts) == 3) {
      parts <- trimws(parts)

      labeler <- parts[[1]]
      product <- parts[[2]]
      package <- parts[[3]]

      widths <- nchar(parts)

      # 4-4-2 format: pad labeler to 5 digits
      if (identical(widths, c(4L, 4L, 2L))) {
        return(paste0(
          stringr::str_pad(labeler, width = 5, side = "left", pad = "0"),
          product,
          package
        ))
      }

      # 5-3-2 format: pad product to 4 digits
      if (identical(widths, c(5L, 3L, 2L))) {
        return(paste0(
          labeler,
          stringr::str_pad(product, width = 4, side = "left", pad = "0"),
          package
        ))
      }

      # 5-4-1 format: pad package to 2 digits
      if (identical(widths, c(5L, 4L, 1L))) {
        return(paste0(
          labeler,
          product,
          stringr::str_pad(package, width = 2, side = "left", pad = "0")
        ))
      }
    }

    # Do not infer 11-digit format from non-hyphenated 10-digit NDCs.
    # Without hyphens, the original FDA format is ambiguous, e.g.,
    # 4-4-2, 5-3-2, or 5-4-1?
    if (nchar(digits_only) == 10L && !grepl("-", x)) {
      return(NA_character_)
    }


    # Fallback: if removing punctuation gives 11 digits, use that
    if (nchar(digits_only) == 11) {
      return(digits_only)
    }

    NA_character_
  })
}

#' @keywords internal
#' @noRd
hyphenate_ndc_5_4_2 <- function(ndc) {
  if (!is.character(ndc)) {
    return(ndc)
  }

  purrr::map_chr(ndc, function(x) {
    if (is.na(x)) return(NA_character_)

    digits <- gsub("[^0-9]", "", x)

    if (!grepl("^[0-9]{11}$", digits)) {
      return(x)
    }

    paste0(
      substr(digits, 1L, 5L), "-",
      substr(digits, 6L, 9L), "-",
      substr(digits, 10L, 11L)
    )
  })
}


