# Get ingredient concepts for RxCUIs

Maps one or more RxCUIs to related ingredient concepts, returning
ingredient RxCUIs, names, and term types. This is useful when the input
is already a specific RxNorm product concept rather than a free-text
drug name.

## Usage

``` r
ingredients_for_rxcui(
  rxcui,
  include_pin = TRUE,
  include_min = FALSE,
  show_progress = interactive()
)
```

## Arguments

- rxcui:

  Character vector of RxCUIs.

- include_pin:

  Logical. Include precise ingredient concepts (`PIN`).

- include_min:

  Logical. Include multiple ingredient concepts (`MIN`).

- show_progress:

  Logical. Show interactive progress bars or, in scripts, progress
  messages when explicitly enabled. Defaults to
  [`interactive()`](https://rdrr.io/r/base/interactive.html).

## Value

A tibble with one row per distinct input RxCUI/ingredient concept
combination, with columns:

- rxcui:

  Original input RxCUI.

- ingredient_rxcui:

  RxCUI of the related ingredient concept.

- ingredient_name:

  RxNorm name of the related ingredient concept.

- ingredient_tty:

  Term type of the related ingredient concept (IN, PIN, or MIN).

Input RxCUIs for which no related ingredient concepts are found do not
contribute rows. Multiple ingredient concepts for an input RxCUI are
returned on separate rows. Empty or all-missing inputs return a zero-row
tibble with the same columns.

## Details

By default, the function requests ingredient (IN) and precise ingredient
(PIN) concepts. Set `include_pin = FALSE` to omit PIN concepts, or set
`include_min = TRUE` to also request multiple ingredient (MIN) concepts.

IN and PIN concepts may represent different forms of the same underlying
active ingredient, and a MIN concept may represent multiple ingredients.
Thus, the number of returned rows is not necessarily the number of
distinct active ingredients in a product.

This function uses active-scope RxNorm relationship retrieval.
Historical ingredient relationships are not explicitly retrieved.
