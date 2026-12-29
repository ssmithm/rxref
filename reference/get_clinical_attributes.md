# Clinical attributes from the concept (SCD/SBD) or related SCD/SBD

If `rxcui` is already a clinical drug (TTY = SCD or SBD), parse
attributes directly from its own name. Otherwise, query
`/rxcui/{id}/related?tty=SCD+SBD` and parse.

## Usage

``` r
get_clinical_attributes(
  rxcui,
  include_historical = FALSE,
  show_progress = interactive()
)
```

## Arguments

- rxcui:

  Character vector of RxCUIs

- include_historical:

  If `TRUE`, look up history when a row lacks a related RxCUI, dose
  form, dose-form group, route or ingredient count. A usable historical
  record replaces all active rows for that input RxCUI. Otherwise, the
  original rows are retained.

- show_progress:

  Logical. Show interactive progress bars or, in scripts, progress
  messages when explicitly enabled. Defaults to
  [`interactive()`](https://rdrr.io/r/base/interactive.html). Progress
  is shown only when at least 5 inputs are supplied.

## Value

A tibble with columns:

- rxcui:

  Input RxCUI

- related_rxcui:

  Clinical drug RxCUI used for active attributes, or the input RxCUI for
  a historical record.

- name:

  Clinical drug name

- tty:

  Term type (SCD/SBD, etc.)

- strength:

  Parsed strength string (e.g. "500 MG")

- dose_form:

  Parsed dose form (e.g. "Extended Release Oral Tablet")

- route:

  Derived route category, or `NA` if unresolved. See Details.

- dose_form_group:

  Dose form group (DFG), if available

- is_brand:

  Logical; TRUE for branded clinical concepts (SBD/BPCK)

- is_generic:

  Logical; TRUE for generic clinical concepts (SCD/GPCK)

- ingredient_count:

  Number of distinct ingredients

- ingredient_rxcui:

  Ingredient RxCUI. For combination products, multiple values are
  returned as semicolon-delimited strings.

- ingredient_name:

  Ingredient name. For combination products, multiple values are
  returned as semicolon-delimited strings.

- ingredient_tty:

  Ingredient term type (IN/PIN/MIN). For combination products, multiple
  values are returned as semicolon-delimited strings.

- is_multi_ingredient:

  Logical; TRUE if \>1 ingredient

- suppress:

  Raw RxNorm suppress flag from properties

- status:

  For active lookups, "ACTIVE" or "INACTIVE" from the suppress flag when
  available. Historical rows use the reported RxNorm concept status
  instead.

- history_status:

  Reported concept status when the historical fallback runs. This column
  may be absent if no fallback runs.

- history_is_current:

  Character value of the historical response's isCurrent field. This
  column may be absent if no fallback runs.

## Details

In addition to strength and dose form, this returns route, dose-form
group (DFG), brand/generic flags, ingredient summaries, and a simple
active/inactive status.

Note there is a fair amount of parsing of the RxNorm STR value to try to
extract relevant information (e.g., strength, dose_form), so check
closely before trusting. There may be edge cases that are not correctly
parsed.

For combination products, ingredient-related columns may contain
multiple semicolon-delimited values, such as `"amlodipine; valsartan"`.

rxref derives `route` from the RxNorm dose-form group and dose-form
text. The categories are broad. For example, `"ORAL"` includes
sublingual and buccal products. Review `dose_form` and `dose_form_group`
if your study requires a narrower definition.

When a route is still missing, rxref can use a semicolon-separated list
of groups if every group maps to the same category. Unresolved routes
remain `NA`. See
[rxref_routes](https://www.stevenmsmith.org/rxref/reference/rxref_routes.md)
for the full mapping and rule order.

## Examples

``` r
if (FALSE) { # \dontrun{
get_clinical_attributes(c("861007","860975")) |>
  dplyr::select(rxcui, related_rxcui, name, strength, dose_form, route, tty) |>
  head()
} # }
```
