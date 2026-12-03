# Check whether observed API versions match captured provenance

Refreshes live metadata, then compares data release identifiers, the
RxNorm API version, and the relevant configured server URLs with those
in an earlier
[`rxref_provenance()`](https://www.stevenmsmith.org/rxref/reference/rxref_provenance.md)
result. An observed mismatch raises an error. Matching identifiers do
not prove that all intervening responses were from the same release.
Sources without a release identifier cannot be verified.

## Usage

``` r
rxref_check_version(provenance)
```

## Arguments

- provenance:

  A list returned by
  [`rxref_provenance()`](https://www.stevenmsmith.org/rxref/reference/rxref_provenance.md).

## Value

Invisibly `TRUE` if all recorded identifiers match; `NA` with a warning
if any recorded source lacks a comparable identifier. Errors on a
detected mismatch or failure to retrieve metadata.

## Examples

``` r
if (FALSE) { # \dontrun{
provenance <- rxref_provenance()
drugs <- find_ingredients("lisinopril")
rxref_check_version(provenance)
} # }
```
