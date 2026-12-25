# Search free-text drug name and return product CUIs and/or NDCs

High-level convenience: free text -\> ingredient(s) (IN/PIN) -\>
verified product CUIs, and optionally expand to NDCs with status
filtering.

## Usage

``` r
search_drug(
  term,
  return = c("rxcui", "ndc", "both"),
  ndc_status = NULL,
  ttys = .rxref_default_ttys,
  route = NULL,
  show_progress = interactive(),
  ...,
  status_method = NULL
)
```

## Arguments

- term:

  Character vector; free-text drug names.

- return:

  One of `c("rxcui","ndc","both")`. Note that `"both"` will return a
  list with both an RxCUI tibble and an NDC tibble.

- ndc_status:

  Optional filter on current NDC status. The search retrieves only
  active NDC associations. Filtering by status cannot recover historical
  associations.

- ttys:

  Character vector of product term types. See
  [`product_ttys()`](https://www.stevenmsmith.org/rxref/reference/product_ttys.md)
  for the default set and `product_ttys("extended_product")` for a
  broader set. Use
  [`tty_catalogue()`](https://www.stevenmsmith.org/rxref/reference/tty_catalogue.md)
  to inspect term types.

- route:

  Optional character vector of routes to retain before returning
  products or mapping to NDCs. If `NULL`, no route filtering is
  performed. Common values include `"ORAL"`, `"INJECTION"`,
  `"OPHTHALMIC"`, `"INHALATION"`, and `"TOPICAL"`.

- show_progress:

  Logical. Show interactive progress bars or, in scripts, progress
  messages when explicitly enabled. Defaults to
  [`interactive()`](https://rdrr.io/r/base/interactive.html). Progress
  is shown only when at least 5 inputs are supplied.

- ...:

  Passed to
  [`products_for_ingredients()`](https://www.stevenmsmith.org/rxref/reference/products_for_ingredients.md)
  (e.g., include_combos = FALSE)

- status_method:

  Method for retrieving NDC status, passed by name to
  [`map_rxcui_to_ndc()`](https://www.stevenmsmith.org/rxref/reference/map_rxcui_to_ndc.md).
  `NULL` (default) or `"auto"` assigns ACTIVE from the active NDC
  endpoint without redundant status requests. Use `"individual"` or
  `"bulk"` for independent status retrieval, or `"none"` to skip status
  assignment. `"none"` cannot be combined with a non-NULL `ndc_status`
  filter. Ignored when `return = "rxcui"`.

## Value

A product tibble for `return = "rxcui"`, or a tibble with
`ingredient_rxcui`, `product_rxcui`, `ndc11` and `ndc_status` for
`return = "ndc"`. With `return = "both"`, the result is a list
containing `products` and `ndcs`.

## Details

Only SCD, SBD, GPCK and BPCK products enter the NDC mapping step.
Products without an NDC are omitted from the NDC table. For historical
associations, pass product RxCUIs directly to
[`map_rxcui_to_ndc()`](https://www.stevenmsmith.org/rxref/reference/map_rxcui_to_ndc.md)
with `history = "direct"` or `"all"`.

## Examples

``` r
if (FALSE) { # \dontrun{
result <- search_drug("lisinopril", return = "both", route = "ORAL")
head(result$products)
head(result$ndcs)
} # }
```
