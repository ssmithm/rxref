# Get contraindication assertions from MED-RT

`get_contraindications()` is a convenience wrapper for
[`get_medrt()`](https://www.stevenmsmith.org/rxref/reference/get_medrt.md)
that returns only contraindication MED-RT assertions for RxNorm drugs.

## Usage

``` r
get_contraindications(
  x,
  by = c("rxcui", "name"),
  keep_input = TRUE,
  show_progress = interactive()
)
```

## Arguments

- x:

  Character vector of RxCUIs or drug names.

- by:

  One of `"rxcui"` or `"name"`.

- keep_input:

  Logical; if `TRUE`, includes the original input value.

- show_progress:

  Logical. Show interactive progress bars or, in scripts, progress
  messages when explicitly enabled. Defaults to
  [`interactive()`](https://rdrr.io/r/base/interactive.html). Progress
  is shown only when at least 5 inputs are supplied.

## Value

A tibble of MED-RT contraindication assertions.
