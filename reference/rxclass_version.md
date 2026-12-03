# Get RxClass relationship-source versions

Retrieves release identifiers from the configured RxClass server.
DailyMed is updated on a rolling basis and does not have a release
identifier. A missing identifier is represented by `NA_character_`
rather than by a guessed version. API request errors are propagated.

## Usage

``` r
rxclass_version(rela_source)
```

## Arguments

- rela_source:

  Character vector of relationship sources, such as `"ATC"`,
  `"ATCPROD"`, `"MEDRT"`, `"FDASPL"`, `"SNOMEDCT"`, `"VA"`, or
  `"DAILYMED"`. `"RXNORM"` retrieves the RxNorm release used by the
  RxClass server.

## Value

A tibble with `rela_source`, `version`, and `version_status`
(`"versioned"`, `"rolling"`, or `"unavailable"`).

## See also

[`rxnorm_version()`](https://www.stevenmsmith.org/rxref/reference/rxnorm_version.md),
[`rxref_provenance()`](https://www.stevenmsmith.org/rxref/reference/rxref_provenance.md)

## Examples

``` r
if (FALSE) { # \dontrun{
rxclass_version(c("ATC", "MEDRT", "DAILYMED"))
} # }
```
