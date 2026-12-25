# R/classes.R

#' Get RxClass assertions for RxNorm drugs
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' `get_classes()` returns RxClass assertions for RxNorm concepts or drug names.
#' These include drug-class relationships from sources such as ATC, FDASPL,
#' DAILYMED, MEDRT, SNOMEDCT, and VA. Depending on the source and relationship,
#' returned assertions may represent pharmacologic classes, chemical structures,
#' mechanisms of action, physiologic effects, indications, contraindications,
#' VA classes, ATC classes, or SNOMED CT dispositions/structures.
#'
#' Because different sources use different classification logic, this function
#' preserves class type, relationship, and relationship source rather than
#' collapsing results into a single class label.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param rela_source Optional RxClass relationship source filter, such as
#'   `"ATC"`, `"ATCPROD"`, `"DAILYMED"`, `"FDASPL"`, `"MEDRT"`, `"SNOMEDCT"`,
#'   or `"VA"`. May be a character vector; values are queried separately.
#' @param relas Optional relationship filter. Examples include `"has_EPC"`,
#'   `"has_MoA"`, `"has_PE"`, `"may_treat"`, `"ci_with"`,
#'   `"has_chemical_structure"`, and others supported by RxClass.
#' @param class_types Optional filter on returned class types, such as `"EPC"`,
#'   `"MOA"`, `"PE"`, `"DISEASE"`, `"CHEM"`, `"VA"`, or `"ATC1-4"`.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble with one row per RxClass assertion.
#' @export
get_classes <- function(
    x,
    by = c("rxcui", "name"),
    rela_source = NULL,
    relas = NULL,
    class_types = NULL,
    keep_input = TRUE,
    show_progress = interactive()
) {
  by <- match.arg(by)

  lifecycle::signal_stage("experimental", "get_classes()")

  stopifnot(is.character(x))

  if (is.null(rela_source)) {
    rela_source <- NA_character_
  }

  grid <- tidyr::expand_grid(
    x = unique(x),
    rela_source = rela_source
  )

  .rxref_progress_map_dfr(
    seq_len(nrow(grid)),
    function(i) {
      .x <- grid$x[[i]]
      .rela_source <- grid$rela_source[[i]]

      query <- list()

      if (by == "rxcui") {
        path <- "/class/byRxcui"
        query$rxcui <- .x
      } else {
        path <- "/class/byDrugName"
        query$drugName <- .x
      }

      if (!is.na(.rela_source)) {
        query$relaSource <- .rela_source
      }

      if (!is.null(relas)) {
        query$relas <- .rxclass_collapse_query(relas)
      }

      res <- rxclass_get_json(path, query = query)

      out <- parse_rxclass_drug_classes(res)

      if (!is.null(class_types)) {
        out <- dplyr::filter(out, .data$class_type %in% class_types)
      }

      if (keep_input) {
        out <- dplyr::mutate(out, input = .x, .before = 1)
      }

      out
    },
    name = "Getting classes",
    show_progress = show_progress
  ) |>
    dplyr::distinct()
}

#' Get class-like RxClass assertions for RxNorm drugs
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' `get_drug_classes()` is an experimental convenience function that returns
#' RxClass assertions that are likely to behave like drug-class labels.
#'
#' It combines selected assertions from ATC, ATCPROD, FDA/SPL EPC, VA, and
#' SNOMED CT disposition relationships. It intentionally excludes relationship
#' types that usually describe contraindications, indications, physiologic
#' effects, chemical structures, or other non-class assertions.
#'
#' For a more compact and ingredient-oriented output, rely on defaults for
#' include_sources. For extended list of product-level sources, consider adding
#' "ATCPROD" and "VA".
#'
#' This function is experimental because "drug class" is not a single native
#' RxClass concept. Different sources use different classification logic, and
#' this helper applies an opinionated filter to return class-like assertions.
#' For source-specific results, use [get_classes()], [get_atc()], [get_epc()],
#' [get_va()], or related functions directly.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param include_sources Character vector of class-like sources to include.
#'   Defaults to `c("ATC", "ATCPROD", "EPC", "VA", "SNOMEDCT")`.
#' @param collapse Logical; if `TRUE`, returns one row per unique class
#'   assertion per input and source, dropping drug-specific columns. If `FALSE`,
#'   returns the full source-specific rows, including matched RxCUI, drug name,
#'   and term type.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of class-like RxClass assertions.
#'
#' @export
get_drug_classes <- function(x,
                             by = c("rxcui", "name"),
                             include_sources = c("ATC", "EPC", "SNOMEDCT"),
                             collapse = TRUE,
                             keep_input = TRUE,
                             show_progress = interactive()) {
  by <- match.arg(by)

  lifecycle::signal_stage("experimental", "get_drug_classes()")

  include_sources <- match.arg(
    include_sources,
    choices = c("ATC", "ATCPROD", "EPC", "VA", "SNOMEDCT"),
    several.ok = TRUE
  )

  out <- list()

  if ("ATC" %in% include_sources) {
    out$atc <- get_atc(
      x = x,
      by = by,
      keep_input = keep_input,
      show_progress = show_progress
    )
  }

  if ("ATCPROD" %in% include_sources) {
    out$atcprod <- get_atcprod(
      x = x,
      by = by,
      keep_input = keep_input,
      show_progress = show_progress
    )
  }

  if ("EPC" %in% include_sources) {
    out$epc <- get_epc(
      x = x,
      by = by,
      keep_input = keep_input,
      show_progress = show_progress
    )
  }

  if ("VA" %in% include_sources) {
    out$va <- get_va(
      x = x,
      by = by,
      keep_input = keep_input,
      show_progress = show_progress
    )
  }

  if ("SNOMEDCT" %in% include_sources) {
    out$snomedct <- get_classes(
      x = x,
      by = by,
      rela_source = "SNOMEDCT",
      relas = "isa_disposition",
      keep_input = keep_input,
      show_progress = show_progress
    )
  }

  out <- dplyr::bind_rows(out) |>
    dplyr::distinct()

  if (isTRUE(collapse)) {
    if (isTRUE(keep_input)) {
      out <- out |>
        dplyr::select(
          "input",
          "class_id",
          "class_name",
          "class_type",
          "class_url",
          "rela",
          "rela_source"
        )
    } else {
      out <- out |>
        dplyr::select(
          "class_id",
          "class_name",
          "class_type",
          "class_url",
          "rela",
          "rela_source"
        )
    }

    out <- out |>
      dplyr::distinct()
  }

  out
}


#' Get ATC classes for RxNorm drugs
#'
#' `get_atc()` is a convenience wrapper for `get_classes()` that returns
#' Anatomical Therapeutic Chemical (ATC) class assertions for RxNorm drugs.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of ATC class assertions.
#' @export
get_atc <- function(x,
                    by = c("rxcui", "name"),
                    keep_input = TRUE,
                    show_progress = interactive()) {
  by <- match.arg(by)

  get_classes(
    x = x,
    by = by,
    rela_source = "ATC",
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Get ATC product-level classes for RxNorm drugs
#'
#' `get_atc()` is a convenience wrapper for `get_classes()` that returns
#' Anatomical Therapeutic Chemical (ATC) product-level class assertions for
#' RxNorm drugs.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of ATCPROD class assertions.
#' @export
get_atcprod <- function(x,
                        by = c("rxcui", "name"),
                        keep_input = TRUE,
                        show_progress = interactive()) {
  by <- match.arg(by)

  get_classes(
    x = x,
    by = by,
    rela_source = "ATCPROD",
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Get FDA/SPL established pharmacologic classes
#'
#' `get_epc()` is a convenience wrapper for `get_classes()` that returns
#' FDA labeling class assertions for RxNorm drugs.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of established pharmacologic class assertions.
#' @export
get_epc <- function(x,
                    by = c("rxcui", "name"),
                    keep_input = TRUE,
                    show_progress = interactive()) {
  by <- match.arg(by)

  get_classes(
    x = x,
    by = by,
    rela_source = c("DAILYMED", "FDASPL"),
    relas = "has_EPC",
    class_types = "EPC",
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Get MED-RT assertions for RxNorm drugs
#'
#' `get_medrt()` is a convenience wrapper for `get_classes()` that returns
#' MED-RT assertions for RxNorm drugs. These include, for example, asserted
#' mechanisms of action, contraindications, physiologic effects (including
#' adverse side effects), etc.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param relas Optional MED-RT relationship filter.
#' @param class_types Optional MED-RT class type filter.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of MED-RT assertions.
#' @export
get_medrt <- function(x,
                      by = c("rxcui", "name"),
                      relas = NULL,
                      class_types = NULL,
                      keep_input = TRUE,
                      show_progress = interactive()) {
  by <- match.arg(by)

  get_classes(
    x = x,
    by = by,
    rela_source = "MEDRT",
    relas = relas,
    class_types = class_types,
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Get MED-RT mechanism-of-action assertions
#'
#' `get_medrt_moa()` is a convenience wrapper for `get_medrt()` that returns
#' MED-RT mechanism-of-action assertions when available. Not all drugs have
#' MED-RT has_moa assertions; for some drugs, mechanism-like or class-like
#' information may instead be available from FDA/SPL EPC via `get_epc()` or as
#' physiologic effects via `get_medrt_pe()`.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of MED-RT mechanism-of-action assertions.
#' @export
get_medrt_moa <- function(x,
                          by = c("rxcui", "name"),
                          keep_input = TRUE,
                          show_progress = interactive()) {
  by <- match.arg(by)

  get_medrt(
    x = x,
    by = by,
    relas = "has_MoA",
    class_types = "MOA",
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Get MED-RT physiologic-effect assertions
#'
#' `get_medrt_pe()` is a convenience wrapper for `get_medrt()` that returns
#' only physiologic effect MED-RT assertions for RxNorm drugs.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of MED-RT physiologic-effect assertions.
#' @export
get_medrt_pe <- function(x,
                         by = c("rxcui", "name"),
                         keep_input = TRUE,
                         show_progress = interactive()) {
  by <- match.arg(by)

  get_medrt(
    x = x,
    by = by,
    relas = "has_PE",
    class_types = "PE",
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Get contraindication assertions from MED-RT
#'
#' `get_contraindications()` is a convenience wrapper for `get_medrt()` that
#' returns only contraindication MED-RT assertions for RxNorm drugs.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of MED-RT contraindication assertions.
#' @export
get_contraindications <- function(x,
                                  by = c("rxcui", "name"),
                                  keep_input = TRUE,
                                  show_progress = interactive()) {
  by <- match.arg(by)

  get_medrt(
    x = x,
    by = by,
    relas = "ci_with",
    class_types = "DISEASE",
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Get indication/treatment assertions from MED-RT
#'
#' `get_may_treat()` is a convenience wrapper for `get_medrt()` that returns
#' indications (disease assertions) from MED-RT for RxNorm drugs, when
#' available. Note that absence of a row (or an empty table altogether)
#' should not necessarily be interpreted as absence of an indication.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of MED-RT may-treat assertions.
#' @export
get_may_treat <- function(x,
                          by = c("rxcui", "name"),
                          keep_input = TRUE,
                          show_progress = interactive()) {
  by <- match.arg(by)

  get_medrt(
    x = x,
    by = by,
    relas = "may_treat",
    class_types = "DISEASE",
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Get chemical-structure assertions
#'
#' `get_chemical_structure()` is a convenience wrapper for `get_classes()` that
#' returns chemical-structure assertions for RxNorm drugs.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param rela_source Relationship source. Defaults to FDASPL, DAILYMED, and MEDRT.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of chemical-structure assertions.
#' @export
get_chemical_structure <- function(x,
                                   by = c("rxcui", "name"),
                                   rela_source = c("FDASPL", "DAILYMED", "MEDRT"),
                                   keep_input = TRUE,
                                   show_progress = interactive()) {
  by <- match.arg(by)

  get_classes(
    x = x,
    by = by,
    rela_source = rela_source,
    relas = "has_chemical_structure",
    class_types = "CHEM",
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Get VA drug classes for RxNorm drugs
#'
#' `get_va()` is a convenience wrapper for `get_classes()` that
#' returns VA drug class assertions for RxNorm drugs.
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param extended Logical; if `TRUE`, includes extended VA class assertions.
#' @param keep_input Logical; if `TRUE`, includes the original input value.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble of VA class assertions.
#' @export
get_va <- function(x,
                   by = c("rxcui", "name"),
                   extended = TRUE,
                   keep_input = TRUE,
                   show_progress = interactive()) {
  by <- match.arg(by)

  relas <- if (isTRUE(extended)) {
    c("has_VAClass", "has_VAClass_extended")
  } else {
    "has_VAClass"
  }

  get_classes(
    x = x,
    by = by,
    rela_source = "VA",
    relas = relas,
    class_types = "VA",
    keep_input = keep_input,
    show_progress = show_progress
  )
}


#' Find RxClass drug classes by class name
#'
#' @param query Character string to search for.
#' @param class_types Optional class type filter, such as `"EPC"`, `"ATC1"`,
#'   `"ATC2"`, `"ATC3"`, `"ATC4"`, `"CHEM"`, `"DISEASE"`, or `"VA"`.
#'
#' @return A tibble of matching class concepts.
#' @export
find_classes <- function(query, class_types = NULL) {
  stopifnot(is.character(query), length(query) == 1)

  q <- list(className = query)

  if (!is.null(class_types)) {
    q$classTypes <- .rxclass_collapse_query(class_types)
  }

  res <- rxclass_get_json(
    "/class/byName",
    query = q
  )

  parse_rxclass_find_classes(res)
}


#' Get RxNorm members of an RxClass class
#'
#' @description
#' `get_class_members()` queries the RxClass API to identify RxNorm drugs
#' associated with a specific drug class. Depending on the relationship source,
#' returned members may represent ingredients, clinical drugs, branded products,
#' or other RxNorm concepts.
#'
#' @details
#' RxClass organizes drug-class membership using source-specific relationships.
#' For ATC and ATCPROD, the `rela` argument can generally be omitted.
#' Other sources, such as MEDRT and VA, use named relationships that may
#' need to be specified explicitly.
#'
#' For example, MEDRT associates drugs with diseases through distinct
#' relationships, including `may_treat` and `CI_with`. These represent
#' different clinical assertions and should not be interpreted as equivalent.
#'
#' Use [rxclass_relas()] to identify relationship types supported by a source.
#'
#' Multiple relationships can be supplied as a character vector. Each
#' relationship is queried separately, and results are combined while
#' preserving the originating relationship in the `rela` column.
#'
#' If `rela = NULL` (default), no relationship filter is sent to the API.
#' For non-ATC sources, a warning is issued when this produces no members,
#' since an omitted relationship may explain the empty result.
#'
#' @param class_id Character string identifying an RxClass class.
#' @param rela_source RxClass relationship source, such as `"ATC"`,
#'   `"ATCPROD"`, `"DAILYMED"`, `"FDASPL"`, `"MEDRT"`, `"SNOMEDCT"`, or `"VA"`.
#' @param rela Optional character vector of RxClass relationship types. When
#'   multiple relationships are supplied, each is queried separately and the
#'   results are combined, preserving the relationship associated with each
#'   returned member. If `NULL`, no relationship filter is sent.
#' @param include_indirect Logical. If `TRUE` (default), include direct and
#'   indirect members. If `FALSE`, return direct members only.
#' @param ttys Optional character vector of RxNorm term types to retrieve,
#'   such as `"IN"`, `"PIN"`, `"SCD"`, or `"SBD"`.
#'
#' @return A tibble containing RxNorm class members, including their RxCUIs,
#'   names, term types, class identifiers, relationship sources, and
#'   relationships. Additional columns describe source-specific membership
#'   attributes when available.
#'
#' @seealso [find_classes()], [get_classes()], [rxclass_relas()]
#'
#' @examples
#' if (identical(Sys.getenv("RXREF_ONLINE"), "1")) {
#'   # ATC class membership
#'   get_class_members("C02", "ATCPROD")
#'
#'   # MED-RT: drugs associated with treating hypertension
#'   get_class_members("D006973", "MEDRT", rela = "may_treat")
#'
#'   # MED-RT: retrieve multiple relationships
#'   get_class_members(
#'     "D006973", "MEDRT",
#'     rela = c("may_treat", "CI_with")
#'   )
#'
#'   # VA drug class membership
#'   get_class_members("CV400", "VA", rela = "has_VAClass")
#' }
#'
#' @export
get_class_members <- function(class_id,
                              rela_source,
                              rela = NULL,
                              include_indirect = TRUE,
                              ttys = NULL) {
  stopifnot(is.character(class_id), length(class_id) == 1)
  stopifnot(is.character(rela_source), length(rela_source) == 1)

  # Validate relationship values
  if (!is.null(rela)) {
    if (!is.character(rela) ||
        length(rela) == 0L ||
        anyNA(rela) ||
        any(!nzchar(rela))) {
      cli::cli_abort(
        "{.arg rela} must be NULL or a non-empty character vector without missing values."
      )
    }
  }

  # Preserve existing behavior when rela is omitted
  rela_values <- if (is.null(rela)) {
    NA_character_
  } else {
    unique(rela)
  }

  # Base query parameters
  q_base <- list(
    classId = class_id,
    relaSource = rela_source,
    trans = if (isTRUE(include_indirect)) "0" else "1"
  )

  if (!is.null(ttys)) {
    q_base$ttys <- .rxclass_collapse_query(ttys)
  }

  # Query each relationship separately and combine results
  out <- purrr::map(rela_values, function(.rela) {
    q <- q_base

    if (!is.na(.rela)) {
      q$rela <- .rela
    }

    res <- rxclass_get_json(
      "/classMembers",
      query = q
    )

    parse_rxclass_members(
      res = res,
      class_id = class_id,
      rela_source = rela_source,
      rela = .rela
    )
  }) |>
    purrr::list_rbind()

  # Diagnostic warning when an omitted relationship may explain empty results
  if (is.null(rela) &&
      !toupper(rela_source) %in% c("ATC", "ATCPROD") &&
      nrow(out) == 0L) {
    cli::cli_warn(c(
      "No class members returned for class {.val {class_id}} from {.val {rela_source}}.",
      "i" = "This source may require an explicit {.arg rela} argument.",
      "i" = "Use {.fn rxclass_relas} to inspect available relationships."
    ))
  }

  out
}

#' Summarize RxClass relationship types for drugs
#'
#' `rxclass_relationships()` is a diagnostic helper that evaluates the type(s)
#' of relationship (rela) asserted in RxNorm MED-RT data and the number within
#' each relationship asserted. In some cases, `get_medrt()` or its various
#' convenience wrappers may return empty or shorter-than-expected tibbles
#' because some relationships expected by the user are not asserted in RxNorm
#' (for example, an MOA may not be asserted by MED-RT).
#'
#' @param x Character vector of RxCUIs or drug names.
#' @param by One of `"rxcui"` or `"name"`.
#' @param rela_source Optional RxClass relationship source filter.
#' @param show_progress Logical. Show interactive progress bars or, in scripts,
#'   progress messages when explicitly enabled. Defaults to `interactive()`.
#'   Progress is shown only when at least 5 inputs are supplied.
#'
#' @return A tibble summarizing available relationship/class-type combinations.
#' @export
rxclass_relationships <- function(x,
                                  by = c("rxcui", "name"),
                                  rela_source = NULL,
                                  show_progress = interactive()) {
  by <- match.arg(by)

  get_classes(
    x = x,
    by = by,
    rela_source = rela_source,
    keep_input = TRUE,
    show_progress = show_progress
  ) |>
    dplyr::count(
      .data$input,
      .data$rela_source,
      .data$rela,
      .data$class_type,
      name = "n"
    ) |>
    dplyr::arrange(
      .data$input,
      .data$rela_source,
      .data$rela,
      .data$class_type
    )
}

#' Get RxClass relationship types
#'
#' `rxclass_relas()` is a helper function that queries the RxClass API for
#' generally valid relationships within the data. Note that just because a
#' relationship is generally valid within a rela_source, not every drug or
#' RxCUI will have a corresponding relationship asserted.
#'
#' @param rela_source RxClass relationship source, such as `"ATC"`,
#'   `"DAILYMED"`, `"FDASPL"`, `"MEDRT"`, `"SNOMEDCT"`, or `"VA"`.
#'
#' @return A tibble of relationship names for the selected source.
#' @export
rxclass_relas <- function(rela_source) {
  stopifnot(is.character(rela_source), length(rela_source) == 1)

  res <- rxclass_get_json(
    "/relas",
    query = list(relaSource = rela_source)
  )

  relas <- rx_pluck_chr(res, "relaList", "rela")

  if (is.null(relas) || length(relas) == 0) {
    return(tibble::tibble(
      rela_source = character(),
      rela = character()
    ))
  }

  tibble::tibble(
    rela_source = rela_source,
    rela = as.character(relas)
  )
}


#' Get RxClass relationship sources
#'
#' @return A tibble of RxClass relationship sources.
#' @export
rxclass_rela_sources <- function() {
  res <- rxclass_get_json("/relaSources")

  sources <- rx_pluck_chr(res, "relaSourceList", "relaSourceName")

  if (is.null(sources) || length(sources) == 0) {
    return(tibble::tibble(rela_source = character()))
  }

  tibble::tibble(rela_source = as.character(sources))
}



#' @keywords internal
#' @noRd
empty_rxclass_drug_classes <- function() {
  tibble::tibble(
    rxcui = character(),
    drug_name = character(),
    drug_tty = character(),
    class_id = character(),
    class_name = character(),
    class_type = character(),
    class_url = character(),
    rela = character(),
    rela_source = character()
  )
}


#' @keywords internal
#' @noRd
parse_rxclass_drug_classes <- function(res) {
  classes <- rx_pluck_list(res, "rxclassDrugInfoList", "rxclassDrugInfo")

  if (!length(classes)) {
    return(empty_rxclass_drug_classes())
  }

  purrr::map_dfr(classes, function(z) {
    concept <- rx_pluck(z, "minConcept", .default = list())
    cls <- rx_pluck(z, "rxclassMinConceptItem", .default = list())

    tibble::tibble(
      rxcui = rx_scalar_chr(rx_pluck_chr(concept, "rxcui")),
      drug_name = rx_scalar_chr(rx_pluck_chr(concept, "name")),
      drug_tty = rx_scalar_chr(rx_pluck_chr(concept, "tty")),
      class_id = rx_scalar_chr(rx_pluck_chr(cls, "classId")),
      class_name = rx_scalar_chr(rx_pluck_chr(cls, "className")),
      class_type = rx_scalar_chr(rx_pluck_chr(cls, "classType")),
      class_url = rx_scalar_chr(rx_pluck_chr(cls, "classUrl")),
      rela = rx_scalar_chr(rx_pluck_chr(z, "rela")),
      rela_source = rx_scalar_chr(rx_pluck_chr(z, "relaSource"))
    )
  })
}


#' @keywords internal
#' @noRd
parse_rxclass_find_classes <- function(res) {
  classes <- rx_pluck_list(res, "rxclassMinConceptList", "rxclassMinConcept")

  if (!length(classes)) {
    return(tibble::tibble(
      class_id = character(),
      class_name = character(),
      class_type = character(),
      class_url = character()
    ))
  }

  purrr::map_dfr(classes, function(z) {
    tibble::tibble(
      class_id = rx_scalar_chr(rx_pluck_chr(z, "classId")),
      class_name = rx_scalar_chr(rx_pluck_chr(z, "className")),
      class_type = rx_scalar_chr(rx_pluck_chr(z, "classType")),
      class_url = rx_scalar_chr(rx_pluck_chr(z, "classUrl"))
    )
  })
}

#' @keywords internal
#' @noRd
empty_rxclass_members <- function() {
  tibble::tibble(
    rxcui = character(),
    name = character(),
    tty = character(),
    class_id = character(),
    rela_source = character(),
    rela = character(),
    source_id = character(),
    source_name = character(),
    source_url = character(),
    relation = character()
  )
}


#' @keywords internal
#' @noRd
parse_rxclass_members <- function(res,
                                  class_id = NA_character_,
                                  rela_source = NA_character_,
                                  rela = NA_character_) {
  members <- rx_pluck_list(res, "drugMemberGroup", "drugMember")

  if (!length(members)) {
    return(empty_rxclass_members())
  }

  purrr::map_dfr(members, function(z) {
    concept <- rx_pluck(z, "minConcept", .default = list())
    attrs <- parse_rxclass_node_attrs(rx_pluck_list(z, "nodeAttr"))

    tibble::tibble(
      rxcui = rx_scalar_chr(rx_pluck_chr(concept, "rxcui")),
      name = rx_scalar_chr(rx_pluck_chr(concept, "name")),
      tty = rx_scalar_chr(rx_pluck_chr(concept, "tty")),
      class_id = class_id,
      rela_source = rela_source,
      rela = if (is.null(rela)) NA_character_ else rela,
      source_id = rx_scalar_chr(attrs$SourceId),
      source_name = rx_scalar_chr(attrs$SourceName),
      source_url = rx_scalar_chr(attrs$SourceUrl),
      relation = rx_scalar_chr(attrs$Relation)
    )
  })
}


#' @keywords internal
#' @noRd
parse_rxclass_node_attrs <- function(node_attr) {
  out <- list(
    SourceId = NA_character_,
    SourceName = NA_character_,
    SourceUrl = NA_character_,
    Relation = NA_character_
  )

  if (!length(node_attr)) {
    return(out)
  }

  for (a in node_attr) {
    nm <- rx_scalar_chr(rx_pluck_chr(a, "attrName"))
    val <- rx_scalar_chr(rx_pluck_chr(a, "attrValue"))

    if (!is.na(nm) && nm %in% names(out)) {
      out[[nm]] <- val
    }
  }

  out
}
