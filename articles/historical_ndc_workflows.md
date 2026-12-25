# Running and auditing large historical NDC mappings

Suppose you have reviewed a list of product RxCUIs for a retrospective
study. You want to map them to historical NDCs, keep the association
intervals and explain any gaps before handing the list to an analyst.

This example starts **after products have already been selected**. For
help choosing products, see
[`vignette("route_specific_lists", package = "rxref")`](https://www.stevenmsmith.org/rxref/articles/route_specific_lists.md).
If you generated the products in an earlier run, check that run’s
provenance before combining the stages. If you generate them in the same
script, capture provenance before the first lookup.

The quality checks below run offline. The subsequent script uses rxref
0.7.0 features and makes live requests when you run it yourself.

## Decide what needs review

A product without an NDC and an NDC without a current status raise
different questions. In this fictional example, product A has two
associations, product B has no returned NDC, and product C has an NDC
whose status needs investigation.

``` r

example_map <- data.frame(
  rxcui = c("A", "A", "B", "C"),
  ndc11 = c("00000000001", "00000000002", NA, "00000000003"),
  ndc_status = c("ACTIVE", "OBSOLETE", NA, NA)
)
```

First, compare the requested products with the ones that have at least
one nonmissing NDC. The audit-mapping below also catches inputs absent
from the result entirely. Keep all association rows for review, even
when an NDC occurs more than once.

``` r

audit_mapping <- function(ids, mapping) {
  has_ndc <- !is.na(mapping$ndc11) & nzchar(mapping$ndc11)
  missing_status <- has_ndc & is.na(mapping$ndc_status)

  list(
    products_without_ndcs = setdiff(ids, mapping$rxcui[has_ndc]),
    rows_without_status = mapping[missing_status, , drop = FALSE]
  )
}

audit_mapping(c("A", "B", "C"), example_map)
```

    ## $products_without_ndcs
    ## [1] "B"
    ## 
    ## $rows_without_status
    ##   rxcui       ndc11 ndc_status
    ## 4     C 00000000003       <NA>

Investigate RxCUI B’s product history and the scope of the mapping. For
C, check warnings and verify the status separately if your analysis
needs it. Note that a missing value does not establish that an NDC is
obsolete. With `status_method = "none"`, missing statuses are expected,
so omit the second check. Also, current status alone cannot establish
whether an NDC was relevant during a past study period.

## Prepare a run

Copy the function above and the following live code blocks into one
script. Start with two products before substituting your study inputs.
Make sure to read identifiers as character strings, especially NDCs with
leading zeros. Keep the original product table so you can rejoin
ingredient and route information after mapping.

``` r

library(rxref)

ids <- c("314077", "998673")
stopifnot(length(ids) > 0, !anyNA(ids), all(nzchar(ids)))

# This gives each attempt its own directory and preserves earlier runs for comparison.
run_dir <- file.path("runs", format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"))
stopifnot(dir.create(run_dir, recursive = TRUE))

# Share eligible responses across attempts, outside the run directory.
rxref_cache_use_disk(dir = "rxref-cache")
start <- rxref_provenance()
plan <- list(ids = unique(ids), history = "all", status_method = "auto")
saveRDS(list(plan = plan, start = start), file.path(run_dir, "inputs.rds"))
```

Here `history = "all"` tells
[`map_to()`](https://www.stevenmsmith.org/rxref/reference/map_to.md) to
include indirect historical associations. Choose `"direct"` if your
protocol requires only NDCs directly asserted as associated with the
RxCUI links. Automatic status retrieval reuses available bulk lists or
downloads them for at least 100 distinct nonempty, nonmissing NDCs.
Smaller jobs without cached lists will use individual requests. Set
`status_method` to `"individual"` if you are concerned bulk downloads
could exceed available memory.

## Measure the mapping stage

Reset the counters after capturing provenance, as below. This preserves
the cache. Saving the counters even when mapping stops will allow you to
investigate a failure. Run the script in a separate R session to keep
unrelated API activity out of the totals.

``` r

rxref_stats_reset()

mapping <- tryCatch(
  map_rxcui_to_ndc(
    plan$ids,
    history = plan$history,
    status_method = plan$status_method,
    show_progress = TRUE
  ),
  finally = saveRDS(rxref_stats(), file.path(run_dir, "requests.rds"))
)
```

To retain progress, warnings and errors, run the script from a terminal
and give each log a unique name, for example
`Rscript map-products.R > run-001.log 2>&1`. If the script is taking a
long time to run, you could also watch the log update in real time
using, `tail -f run-001.log` (or whatever logfile name chosen in the
Rscript command).

Inspect `requests.rds` with
[`readRDS()`](https://rdrr.io/r/base/readRDS.html). A cached response
can advance progress without an HTTP call. A retry increases
`http_attempts` and `http_retries` even if the request ultimately
succeeds. A failed optional lookup can leave a missing status in an
otherwise completed mapping. Always inspect the returned data as well as
the counters for a more complete picture of the workflow.

## Verify and save a review copy

``` r

review <- audit_mapping(plan$ids, mapping)
stopifnot(isTRUE(rxref_check_version(start)))

saveRDS(
  list(plan = plan, provenance = start, mapping = mapping, review = review),
  file.path(run_dir, "for-review.rds")
)

length(review$products_without_ndcs)
nrow(review$rows_without_status)
```

It’s strongly recommended that you inspect the flagged records before
approving a study list. Preserve `rxcui`, `related_rxcui`, `ndc11`,
`ndc_start_date` and `ndc_end_date` together so that distinct
association intervals survive. Document any adjudication separately from
the original response. Archive the script, input table, run directory,
log and approved output together.

## Recover from an interruption

- **Connection failure.** The defaults allow up to three attempts with a
  60-second timeout per attempt for transient failures. If these are
  exhausted, inspect the log and request counts. After the service
  recovers, rerun the script with the same cache directory. The script
  starts from the first input and can reuse eligible responses. The
  cache does not track a last completed row.
- **Version change.** The final check stops the script before it writes
  the review copy. Rebuild the affected stages from the original inputs
  under fresh provenance. Do not combine results across releases without
  reviewing their differences. Comparing reported versions cannot freeze
  a live service.
- **Incomplete results.** A completed run still needs review. Check
  missing statuses against the same release and record the evidence for
  any corrections. Keep unresolved values explicit.
