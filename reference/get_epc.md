# Get FDA/SPL established pharmacologic classes

`get_epc()` is a convenience wrapper for
[`get_classes()`](https://www.stevenmsmith.org/rxref/reference/get_classes.md)
that returns FDA labeling class assertions for RxNorm drugs.

## Usage

``` r
get_epc(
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

A tibble of established pharmacologic class assertions.
