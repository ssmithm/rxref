#' How rxref assigns route categories
#'
#' [get_clinical_attributes()] assigns one broad route category per clinical
#' record. The category describes the product. It cannot establish how a
#' patient took a medication. For example, `ORAL` includes sublingual tablets
#' and dental products. Use the underlying forms and groups to refine a
#' study definition.
#'
#' @details
#' ## Rule order
#'
#' The first successful rule determines the category. Exact matches are
#' case-sensitive. The same rules apply to active and historical records.
#'
#' 1. Match the entire dose-form group against the primary list below.
#' 2. Search the dose-form text using the ordered patterns below.
#' 3. If the group is exactly `Chewable Product`, assign `ORAL`.
#' 4. If the group is missing or empty, check the exact dose-form labels below.
#' 5. If the group contains semicolons, split it and trim whitespace around
#'    each component. Map each component using the primary list plus
#'    `Chewable Product`. Assign a route only if all components are nonempty,
#'    recognized and map to the same category.
#'
#' Otherwise the result is `NA`. A text match at step 2 takes precedence
#' over later steps, even when multiple groups disagree.
#'
#' ## Primary dose-form groups
#'
#' * `ORAL` includes Oral Product, Disintegrating Oral Product, Oral Liquid
#'   Product, Oral Cream Product, Oral Foam Product, Oral Gel Product,
#'   Oral Ointment Product, Oral Paste Product, Oral Powder Product, Oral
#'   Spray Product, Oral Strip Product, Flake Product, Granule Product,
#'   Pellet Product, Pill, Lozenge Product, Buccal Product, Sublingual
#'   Product, Wafer Product, Mouthwash Product, Toothpaste Product and
#'   Dental Product.
#' * `INJECTION` includes Injectable Product, Intraperitoneal Product
#'   and Intratracheal Product.
#' * `IRRIGATION` matches Irrigation Product.
#' * `INHALATION` includes Nasal Product and Inhalant Product.
#' * `TOPICAL` includes Topical Product, Transdermal Product, Mucosal
#'   Product, Medicated Pad or Tape, Shampoo Product and Soap Product.
#' * `OPHTHALMIC` matches Ophthalmic Product.
#' * `OTIC` matches Otic Product.
#' * `RECTAL` matches Rectal Product.
#' * `VAGINAL` matches Vaginal Product.
#' * `URETHRAL` matches Urethral Product.
#' * `IMPLANT` matches Drug Implant Product.
#'
#' ## Dose-form text
#'
#' These case-insensitive substring searches run in the order shown.
#' They can match part of a word.
#'
#' 1. `ophthalmic` gives `OPHTHALMIC`.
#' 2. `otic` gives `OTIC`.
#' 3. `nasal` or `inhal` gives `INHALATION`.
#' 4. `rectal` or `enema` gives `RECTAL`.
#' 5. `vaginal` or `douche` gives `VAGINAL`.
#' 6. `urethral` gives `URETHRAL`.
#' 7. `implant` gives `IMPLANT`.
#' 8. `transdermal`, `topical`, `gel`, `cream`, `ointment`, `lotion` or
#'    `patch` gives `TOPICAL`.
#' 9. `oral` gives `ORAL`.
#'
#' ## Exact dose forms when the group is absent
#'
#' * `ORAL` includes Chewable Tablet, Sublingual Tablet and Extended
#'   Release Suspension.
#' * `INJECTION` includes Injection, Injectable Solution and Prefilled Syringe.
#' * `IRRIGATION` matches Irrigation Solution. Ophthalmic Irrigation Solution
#'   instead matches the earlier ophthalmic text rule when the group is absent.
#'
#' For example, Extended Release Suspension qualifies when the group is
#' absent. Suspension alone leaves the route unresolved.
#'
#' ## Interpreting product lists
#'
#' Active retrieval uses the first returned group for a related clinical
#' concept. Historical records can contain several groups in one field.
#' [filter_products_by_route()] retains a product if any clinical record
#' matches a requested category. Its summaries can combine values from
#' multiple records. A product with only missing routes is excluded.
#'
#' The [NLM dose-form groups](https://www.nlm.nih.gov/research/umls/rxnorm/docs/appendix3.html)
#' describe RxNorm terminology. The grouping rules and precedence above
#' are specific to rxref. Record the package version when reporting them.
#'
#' @name rxref_routes
#' @md
NULL
