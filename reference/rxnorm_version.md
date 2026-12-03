# Get the current RxNorm release and API versions

Queries the configured RxNorm server directly, bypassing the response
cache. The returned data release identifier is preserved in the format
supplied by RxNorm. This function refreshes the version used for
subsequent cache lookups.

## Usage

``` r
rxnorm_version()
```

## Value

A one-row tibble with `rxnorm_version` and `api_version`.

## See also

[`rxref_provenance()`](https://www.stevenmsmith.org/rxref/reference/rxref_provenance.md),
[`rxclass_version()`](https://www.stevenmsmith.org/rxref/reference/rxclass_version.md)

## Examples

``` r
if (FALSE) { # \dontrun{
rxnorm_version()
} # }
```
