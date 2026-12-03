# Capture rxref data-source provenance

Records the currently reported data and software versions and configured
API URLs. Call immediately before a pipeline, and use
[`rxref_check_version()`](https://www.stevenmsmith.org/rxref/reference/rxref_check_version.md)
before saving the results. This is a point-in-time observation, not a
frozen snapshot of the remote data or a guarantee of query-level
consistency.

## Usage

``` r
rxref_provenance(rela_sources = NULL)
```

## Arguments

- rela_sources:

  Optional character vector of RxClass relationship sources used in the
  pipeline. `NULL` (default) records RxNorm only. Supply all sources
  used in a class-based workflow, including DailyMed if applicable.

## Value

A named list suitable for saving as RDS or JSON.

## See also

[`rxnorm_version()`](https://www.stevenmsmith.org/rxref/reference/rxnorm_version.md),
[`rxclass_version()`](https://www.stevenmsmith.org/rxref/reference/rxclass_version.md),
[`rxref_check_version()`](https://www.stevenmsmith.org/rxref/reference/rxref_check_version.md)

## Examples

``` r
if (FALSE) { # \dontrun{
provenance <- rxref_provenance(rela_sources = c("ATC", "MEDRT"))
saveRDS(provenance, "provenance.rds")
} # }
```
