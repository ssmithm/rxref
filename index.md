# rxref

**rxref** is an R package for working with medication identifiers from
the National Library of Medicine’s RxNorm and RxClass APIs. It provides
tidy, vectorized helpers for resolving medication names to RxCUIs,
expanding ingredients to product concepts, mapping between RxCUIs and
NDCs, retrieving clinical product attributes, and querying selected drug
class relationships.

The package was designed for pharmacoepidemiologic and health services
research workflows where medication exposure definitions often need to
move between ingredient names, RxNorm concepts, National Drug Codes
(NDCs), routes, dose forms, and therapeutic classes.

**rxref** was originally built to support the [UF
CVmedLab](https://cvmedlab.org/), where we often need reproducible,
transparent medication definitions for prescriptions, pharmacy
dispensings, and claims-based drug exposure measures.

## What rxref can do

Common workflows include:

- resolve free-text medication names to RxNorm ingredient concepts with
  [`find_ingredients()`](https://www.stevenmsmith.org/rxref/reference/find_ingredients.md)
  and
  [`resolve()`](https://www.stevenmsmith.org/rxref/reference/resolve.md);
- expand ingredient RxCUIs to product RxCUIs with
  [`products_for_ingredients()`](https://www.stevenmsmith.org/rxref/reference/products_for_ingredients.md);
- include active-only or active plus historical RxNorm concepts using
  `concept_status`;
- map between RxCUIs and NDCs with
  [`map_to()`](https://www.stevenmsmith.org/rxref/reference/map_to.md),
  [`map_rxcui_to_ndc()`](https://www.stevenmsmith.org/rxref/reference/map_rxcui_to_ndc.md),
  and
  [`map_ndc_to_rxcui()`](https://www.stevenmsmith.org/rxref/reference/map_ndc_to_rxcui.md);
- retrieve product metadata with
  [`get_properties()`](https://www.stevenmsmith.org/rxref/reference/get_properties.md)
  and
  [`get_clinical_attributes()`](https://www.stevenmsmith.org/rxref/reference/get_clinical_attributes.md);
- filter products by route with
  [`filter_products_by_route()`](https://www.stevenmsmith.org/rxref/reference/filter_products_by_route.md);
- query selected RxClass relationships with helpers such as
  [`get_atc()`](https://www.stevenmsmith.org/rxref/reference/get_atc.md),
  [`get_epc()`](https://www.stevenmsmith.org/rxref/reference/get_epc.md),
  and
  [`get_medrt()`](https://www.stevenmsmith.org/rxref/reference/get_medrt.md);
- use predefined RxNorm term type sets with
  [`product_ttys()`](https://www.stevenmsmith.org/rxref/reference/product_ttys.md)
  and
  [`tty_catalogue()`](https://www.stevenmsmith.org/rxref/reference/tty_catalogue.md).

## Installation

You can install the released version of `rxref` from CRAN:

``` r

install.packages("rxref")
```

You can install the development version of `rxref` from
[GitHub](https://github.com/) with:

``` r

# install.packages("pak")
pak::pak("ssmithm/rxref")
```

## Quick start

To look up current National Drug Codes (NDCs) for a known RxNorm concept
identifier (RxCUI), keep both identifiers as character strings so
leading zeros survive export and reimport.

``` r

library(rxref)

current <- map_rxcui_to_ndc("314077")
head(current)
```

For a retrospective study, make two decisions independently.

- [Which products to include](#active-and-historical-rxnorm-concepts).
  Use `concept_status` during ingredient expansion to include older
  products.
- [Which NDC associations to
  retrieve](#understanding-active-and-historical-ndcs). Use `history`
  during mapping. The separate `status_method` argument controls how
  rxref obtains each NDC’s **current** status.

For a large run, see [API use and caching](#api-use-and-caching) and
[reproducibility and data
provenance](#reproducibility-and-data-provenance).

## From ingredient names to products

Find lisinopril products, including combinations with other ingredients.
The term type (`tty`) describes the kind of RxNorm concept returned.

``` r

library(rxref)
library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union

lisinopril_ing <- find_ingredients("lisinopril")

lisinopril_products <- products_for_ingredients(
  lisinopril_ing$rxcui,
  ttys = product_ttys("default"),
  include_combos = TRUE
)

# Resulting table 
lisinopril_products |> 
  dplyr::mutate(name = paste0("`", name, "`")) |> 
  head(10) |>
  knitr::kable()
```

| ingredient_rxcui | product_rxcui | name | tty | n_ingredients |
|:---|:---|:---|:---|---:|
| 29046 | 104375 | `lisinopril 2.5 MG Oral Tablet [Zestril]` | SBD | 1 |
| 29046 | 104376 | `lisinopril 5 MG Oral Tablet [Zestril]` | SBD | 1 |
| 29046 | 104377 | `lisinopril 10 MG Oral Tablet [Zestril]` | SBD | 1 |
| 29046 | 104378 | `lisinopril 20 MG Oral Tablet [Zestril]` | SBD | 1 |
| 29046 | 1806890 | `lisinopril 1 MG/ML Oral Solution [Qbrelis]` | SBD | 1 |
| 29046 | 206765 | `lisinopril 10 MG Oral Tablet [Prinivil]` | SBD | 1 |
| 29046 | 206771 | `lisinopril 40 MG Oral Tablet [Zestril]` | SBD | 1 |
| 29046 | 213482 | `lisinopril 30 MG Oral Tablet [Zestril]` | SBD | 1 |
| 29046 | 823971 | `hydrochlorothiazide 25 MG / lisinopril 20 MG Oral Tablet [Zestoretic]` | SBD | 2 |
| 29046 | 823982 | `hydrochlorothiazide 12.5 MG / lisinopril 20 MG Oral Tablet [Zestoretic]` | SBD | 2 |

``` r



# Count of TTYs in resulting table
lisinopril_products |> 
  count(tty, n_ingredients, sort=TRUE)
#> # A tibble: 4 × 3
#>   tty   n_ingredients     n
#>   <chr>         <int> <int>
#> 1 SBD               1     8
#> 2 SCD               1     7
#> 3 SBD               2     3
#> 4 SCD               2     3
```

## Active and historical RxNorm concepts

By default,
[`products_for_ingredients()`](https://www.stevenmsmith.org/rxref/reference/products_for_ingredients.md)
searches active RxNorm concepts:

``` r

products_for_ingredients(
  "29046",
  ttys = product_ttys("extended_product"),
  concept_status = "active"
) |>
  head(10) |>
  knitr::kable()
```

| ingredient_rxcui | product_rxcui | name | tty | n_ingredients |
|:---|:---|:---|:---|---:|
| 29046 | 1806883 | lisinopril Oral Solution | SCDF | 1 |
| 29046 | 372613 | hydrochlorothiazide / lisinopril Oral Tablet | SCDF | 2 |
| 29046 | 372614 | lisinopril Oral Tablet | SCDF | 1 |
| 29046 | 1162124 | hydrochlorothiazide / lisinopril Oral Product | SCDG | 2 |
| 29046 | 1162125 | hydrochlorothiazide / lisinopril Pill | SCDG | 2 |
| 29046 | 1164689 | lisinopril Oral Product | SCDG | 1 |
| 29046 | 1164690 | lisinopril Pill | SCDG | 1 |
| 29046 | 1806882 | lisinopril Oral Liquid Product | SCDG | 1 |
| 29046 | 104375 | lisinopril 2.5 MG Oral Tablet \[Zestril\] | SBD | 1 |
| 29046 | 104376 | lisinopril 5 MG Oral Tablet \[Zestril\] | SBD | 1 |

For older prescribing (or dispensing) data, users may need products that
are no longer active in the current RxNorm release. Set
`concept_status = "active_and_historical"` to include active concepts
plus selected historical statuses:

``` r

products_for_ingredients(
  "1369",
  ttys = "SCD",
  include_combos = FALSE,
  concept_status = "active_and_historical"
) |> knitr::kable()
```

| ingredient_rxcui | product_rxcui | name | tty | n_ingredients | concept_status | active_start_date | active_end_date | release_start_date | release_end_date |
|:---|:---|:---|:---|---:|:---|:---|:---|:---|:---|
| 1369 | 197394 | bendroflumethiazide 5 MG Oral Tablet | SCD | 1 | Active | NA | NA | NA | NA |
| 1369 | 308614 | bendroflumethiazide 2.5 MG Oral Tablet | SCD | 1 | Active | NA | NA | NA | NA |
| 1369 | 197393 | bendroflumethiazide 10 MG Oral Tablet | SCD | 1 | Obsolete | 042005 | 062014 | 042005 |  |
| 1369 | 308617 | bendroflumethiazide 5 MG Extended Release Oral Tablet | SCD | 1 | Obsolete | 042005 | 092010 | 042005 |  |
| 1369 | 429502 | bendroflumethiazide 1.25 MG Oral Tablet | SCD | 1 | Obsolete | 042005 | 072005 | 042005 |  |

Historical searches return additional status and date fields, including
concept_status, active_start_date, active_end_date, release_start_date,
and release_end_date.

**Note**: Historical searches are slower than active-only searches
because they require broader RxNorm status lookups. `rxref` caches
repeated API calls where possible, but active-only queries should be
preferred when historical concepts are not needed.

## Clinical product attributes and route filtering

[`get_clinical_attributes()`](https://www.stevenmsmith.org/rxref/reference/get_clinical_attributes.md)
retrieves product-level attributes such as ingredients, dose form, dose
form group, route, strength, and ingredient count.

``` r

attrs <- get_clinical_attributes(lisinopril_products$product_rxcui)

attrs |>
  select(rxcui, related_rxcui, name, strength, dose_form, route, tty)
#> # A tibble: 21 × 7
#>    rxcui   related_rxcui name                     strength dose_form route tty  
#>    <chr>   <chr>         <chr>                    <chr>    <chr>     <chr> <chr>
#>  1 104375  104375        lisinopril 2.5 MG Oral … 2.5 MG   Oral Tab… ORAL  SBD  
#>  2 104376  104376        lisinopril 5 MG Oral Ta… 5 MG     Oral Tab… ORAL  SBD  
#>  3 104377  104377        lisinopril 10 MG Oral T… 10 MG    Oral Tab… ORAL  SBD  
#>  4 104378  104378        lisinopril 20 MG Oral T… 20 MG    Oral Tab… ORAL  SBD  
#>  5 1806890 1806890       lisinopril 1 MG/ML Oral… 1 MG/ML  Oral Sol… ORAL  SBD  
#>  6 206765  206765        lisinopril 10 MG Oral T… 10 MG    Oral Tab… ORAL  SBD  
#>  7 206771  206771        lisinopril 40 MG Oral T… 40 MG    Oral Tab… ORAL  SBD  
#>  8 213482  213482        lisinopril 30 MG Oral T… 30 MG    Oral Tab… ORAL  SBD  
#>  9 823971  823971        hydrochlorothiazide 25 … 25 MG /… Oral Tab… ORAL  SBD  
#> 10 823982  823982        hydrochlorothiazide 12.… 12.5 MG… Oral Tab… ORAL  SBD  
#> # ℹ 11 more rows
```

Products can also be filtered by route:

``` r

oral_lisinopril <- filter_products_by_route(
  lisinopril_products,
  route = "ORAL"
)

oral_lisinopril 
#> # A tibble: 21 × 8
#>    ingredient_rxcui product_rxcui name       tty   n_ingredients route dose_form
#>    <chr>            <chr>         <chr>      <chr>         <int> <chr> <chr>    
#>  1 29046            104375        lisinopri… SBD               1 ORAL  Oral Tab…
#>  2 29046            104376        lisinopri… SBD               1 ORAL  Oral Tab…
#>  3 29046            104377        lisinopri… SBD               1 ORAL  Oral Tab…
#>  4 29046            104378        lisinopri… SBD               1 ORAL  Oral Tab…
#>  5 29046            1806890       lisinopri… SBD               1 ORAL  Oral Sol…
#>  6 29046            206765        lisinopri… SBD               1 ORAL  Oral Tab…
#>  7 29046            206771        lisinopri… SBD               1 ORAL  Oral Tab…
#>  8 29046            213482        lisinopri… SBD               1 ORAL  Oral Tab…
#>  9 29046            823971        hydrochlo… SBD               2 ORAL  Oral Tab…
#> 10 29046            823982        hydrochlo… SBD               2 ORAL  Oral Tab…
#> # ℹ 11 more rows
#> # ℹ 1 more variable: dose_form_group <chr>
```

## Mapping between RxCUIs and NDCs

RxCUIs can be mapped to NDCs (and vice-versa):

``` r

ndcs <- map_rxcui_to_ndc("314077")

ndcs
#> # A tibble: 251 × 3
#>    rxcui  ndc11       ndc_status
#>    <chr>  <chr>       <chr>     
#>  1 314077 00143971301 ACTIVE    
#>  2 314077 00143971310 ACTIVE    
#>  3 314077 00185062001 ACTIVE    
#>  4 314077 00185062010 ACTIVE    
#>  5 314077 00378207501 ACTIVE    
#>  6 314077 00378207510 ACTIVE    
#>  7 314077 00591040801 ACTIVE    
#>  8 314077 00591040810 ACTIVE    
#>  9 314077 00615825505 ACTIVE    
#> 10 314077 00615825530 ACTIVE    
#> # ℹ 241 more rows
```

The direction-agnostic
[`map_to()`](https://www.stevenmsmith.org/rxref/reference/map_to.md)
function can be used when you want to map between identifier types with
one interface:

``` r

map_to("314077", to = "ndc") 
#> # A tibble: 251 × 3
#>    rxcui  ndc11       ndc_status
#>    <chr>  <chr>       <chr>     
#>  1 314077 00143971301 ACTIVE    
#>  2 314077 00143971310 ACTIVE    
#>  3 314077 00185062001 ACTIVE    
#>  4 314077 00185062010 ACTIVE    
#>  5 314077 00378207501 ACTIVE    
#>  6 314077 00378207510 ACTIVE    
#>  7 314077 00591040801 ACTIVE    
#>  8 314077 00591040810 ACTIVE    
#>  9 314077 00615825505 ACTIVE    
#> 10 314077 00615825530 ACTIVE    
#> # ℹ 241 more rows
```

### Understanding active and historical NDCs

The NDCs associated with a particular drug product can change over time.
For example, new manufacturers may begin marketing a generic drug,
existing manufacturers may discontinue a product, or packaging
configurations may change. Consequently, a single RxCUI may be
associated with many different NDCs over the course of its history.

RxNorm distinguishes between several NDC statuses, the most relevant of
which for many research applications are:

- **ACTIVE:** An NDC currently recognized as active by RxNorm and
  associated with an active RxNorm concept.
- **OBSOLETE:** An NDC previously recognized by RxNorm but no longer
  recognized as active in the current release.

RxNorm also defines ALIEN and UNKNOWN statuses. See the [NLM
documentation on NDC
status](https://lhncbc.nlm.nih.gov/RxNav/APIs/api-RxNorm.getNDCStatus.html)
for more information about these classifications.

When developing a medication definition for a retrospective study,
restricting the definition to currently active NDCs may exclude codes
that were relevant during the study period. For example, an NDC that was
used in 2018 may no longer be active in the current RxNorm release but
may still appear in historical pharmacy claims.

The `history` argument in
[`map_rxcui_to_ndc()`](https://www.stevenmsmith.org/rxref/reference/map_rxcui_to_ndc.md)
controls which NDC associations are retrieved:

| `history` | NDC associations retrieved |
|----|----|
| `"active"` (default) | Currently active NDCs associated with the input RxCUI. |
| `"direct"` | NDCs ever directly associated with the input RxCUI. |
| `"all"` | All direct historical associations, plus indirect associations through concepts that have been remapped to the input RxCUI. |

Historical mapping also returns information about when an NDC was
associated with a particular RxNorm concept.

For additional background, see the NLM documentation on [current NDC
associations](https://lhncbc.nlm.nih.gov/RxNav/APIs/api-RxNorm.getNDCs.html)
and [historical NDC
associations](https://lhncbc.nlm.nih.gov/RxNav/APIs/api-RxNorm.getAllHistoricalNDCs.html).

### Choosing an NDC status retrieval method

Identifying the NDCs associated with a drug product and determining the
current status of those NDCs are two related but distinct tasks.

For current medication lists (`history = "active"`), RxNorm already
identifies the returned NDCs as active. By default, `rxref` uses this
information directly rather than making an additional API request for
each NDC.

For historical medication lists, however, the returned NDCs may include
both active and obsolete codes. Determining the current status of each
NDC can require substantial additional API traffic, particularly when
constructing large medication lists.

Beginning with version 0.6.0, `rxref` provides several strategies for
obtaining this status information through the `status_method` argument:

| `status_method` | Description |
|----|----|
| `NULL` (default) | Uses `"auto"` for all history modes. |
| `"individual"` | Checks the current status of each NDC individually. |
| `"bulk"` | Retrieves large lists of active and obsolete NDCs from RxNorm and matches the requested NDCs against those lists, checking unmatched NDCs individually. Particularly useful for large medication lists. |
| `"auto"` | Automatically selects a retrieval strategy based on the requested history, the number of NDCs, and previously retrieved status information. |
| `"none"` | Skips current NDC status retrieval entirely. The `ndc_status` column contains missing values (`NA`). |

For users constructing current medication lists, the default behavior
will generally be sufficient.

For `history = "direct"` or `"all"`, the default uses bulk lists when
cached for the current release or when at least 100 distinct nonempty,
nonmissing NDCs are returned. Otherwise it uses individual lookups. In
version 0.6.0, historical mapping used individual lookups by default.
Starting with 0.7.0, set `status_method = "individual"` to keep that
strategy and avoid bulk downloads. Each distinct NDC shares one lookup
result across its associations, including a missing value if retries
fail.

For example:

``` r

ndcs_historical <- map_rxcui_to_ndc(
  unique(lisinopril_products$product_rxcui),
  history = "all",
  status_method = "auto"
)
```

Bulk retrieval works by downloading lists of NDCs with a particular
status, rather than requesting the status of each NDC separately. See
the [NLM documentation on bulk NDC status
retrieval](https://lhncbc.nlm.nih.gov/RxNav/APIs/api-RxNorm.getAllNDCsByStatus.html)
for more information.

These lists can be stored and reused by `rxref` during subsequent
queries, further reducing API requests. See the [API use and
caching](#api-use-and-caching) section below for more information about
how `rxref` stores and reuses API responses.

In some research applications, the current status of an NDC may not be
relevant at all. In these situations, users can skip status retrieval:

``` r

ndcs_historical <- map_rxcui_to_ndc(
  unique(lisinopril_products$product_rxcui),
  history = "all",
  status_method = "none"
)
```

Skipping status retrieval does not change which NDC associations or
historical association dates are retrieved. However, users cannot filter
by current NDC status when using this option.

**An important distinction for retrospective research:** The current
status of an NDC does not necessarily reflect its status during a
historical study period. Users should consider the historical
association dates and the intended exposure definition when constructing
medication lists for older datasets.

The
[`search_drug()`](https://www.stevenmsmith.org/rxref/reference/search_drug.md)
convenience function also supports the `status_method` argument, but
retrieves only currently active NDC associations. For historical NDC
mapping, use the explicit
[`map_rxcui_to_ndc()`](https://www.stevenmsmith.org/rxref/reference/map_rxcui_to_ndc.md)
workflow.

### How status retrieval affects performance

In a cold-cache comparison with the same two product RxCUIs and
`history = "all"`, all three methods returned identical results across
1,946 historical association rows. HTTP calls include metadata requests.

| Status method  | HTTP calls | Individual status calls | Elapsed seconds |
|----------------|-----------:|------------------------:|----------------:|
| `"individual"` |      1,832 |                   1,830 |             385 |
| `"bulk"`       |          6 |                       0 |            7.75 |
| `"auto"`       |          6 |                       0 |            5.50 |

Both bulk and automatic selection downloaded the same two status lists.
The timing difference between them comes from single runs. Repeating
each method with its cache populated required no HTTP calls.

In a separate benchmark from the [BP Track
project](https://bptrack.org/), focused on antihypertensive drugs,
automatic selection mapped 2,052 product RxCUIs to 65,254 distinct NDCs
in 479 seconds with an empty memory cache and 38.8 seconds with a
populated cache. These times reflect historical NDC mapping only. All
86,339 output rows (including 871 without an NDC) matched the archived
reference when comparing identifiers and intervals. One missing
reference status was independently verified as OBSOLETE. After that
correction, all status values matched as well.

These measurements illustrate the effect of request volume and cache
reuse. Of course, timings will vary with the inputs, network and API.
The repository includes benchmark scripts in
`data-raw/benchmark_ndc_mapping.R` and
`data-raw/benchmark_product_pipeline.R`.

## Drug class relationships

`rxref` includes selected helpers for querying RxClass relationships,
including ATC, EPC, and MED-RT classes.

``` r

get_atc("29046")
#> # A tibble: 1 × 10
#>   input rxcui drug_name  drug_tty class_id class_name class_type class_url rela 
#>   <chr> <chr> <chr>      <chr>    <chr>    <chr>      <chr>      <chr>     <chr>
#> 1 29046 29046 lisinopril IN       C09AA    ACE inhib… ATC1-4     <NA>      ""   
#> # ℹ 1 more variable: rela_source <chr>
get_epc("29046")
#> # A tibble: 2 × 10
#>   input rxcui  drug_name drug_tty class_id class_name class_type class_url rela 
#>   <chr> <chr>  <chr>     <chr>    <chr>    <chr>      <chr>      <chr>     <chr>
#> 1 29046 15460… lisinopr… PIN      N000017… Angiotens… EPC        <NA>      has_…
#> 2 29046 15460… lisinopr… PIN      N000017… Angiotens… EPC        <NA>      has_…
#> # ℹ 1 more variable: rela_source <chr>
get_medrt("29046")
#> # A tibble: 43 × 10
#>    input rxcui drug_name drug_tty class_id class_name class_type class_url rela 
#>    <chr> <chr> <chr>     <chr>    <chr>    <chr>      <chr>      <chr>     <chr>
#>  1 29046 1546… lisinopr… PIN      D000799  Angioedema DISEASE    <NA>      ci_w…
#>  2 29046 1546… lisinopr… PIN      D003928  Diabetic … DISEASE    <NA>      may_…
#>  3 29046 1546… lisinopr… PIN      D003928  Diabetic … DISEASE    <NA>      may_…
#>  4 29046 1546… lisinopr… PIN      D004342  Drug Hype… DISEASE    <NA>      ci_w…
#>  5 29046 1546… lisinopr… PIN      D006333  Heart Fai… DISEASE    <NA>      may_…
#>  6 29046 1546… lisinopr… PIN      D006929  Hyperaldo… DISEASE    <NA>      ci_w…
#>  7 29046 1546… lisinopr… PIN      D006973  Hypertens… DISEASE    <NA>      may_…
#>  8 29046 1546… lisinopr… PIN      D007022  Hypotensi… DISEASE    <NA>      ci_w…
#>  9 29046 1546… lisinopr… PIN      D009203  Myocardia… DISEASE    <NA>      may_…
#> 10 29046 1546… lisinopr… PIN      D011247  Pregnancy  DISEASE    <NA>      ci_w…
#> # ℹ 33 more rows
#> # ℹ 1 more variable: rela_source <chr>
```

## API use and caching

### Running a large job

The default memory cache lasts for the R session. To reuse eligible
responses across sessions, enable the disk cache **before** the first
lookup in each session. After an interruption, rerun the same script.
Cached responses can save requests, but you still need to save your
results separately.

``` r

library(rxref)

rxref_cache_use_disk()
rxref_cache_info()
```

Cache keys include server URLs and reported release identifiers where
available. Version metadata refreshes every 15 minutes by default.
Explicit provenance checks refresh it immediately. RxClass responses
without identifiable cache versions are excluded from reuse.

Bulk status lists share the configured cache and can require substantial
memory. If a bulk download fails, mapping stops. To avoid bulk
downloads, set `status_method = "individual"` and allow time for more
requests.

### Timeouts and retries

Starting in 0.7.0, each HTTP attempt has a 60-second timeout by default.
For transient failures, rxref makes up to three attempts in total.
Retries use exponential backoff and honor a valid Retry-After header. If
the server requests a wait longer than 300 seconds, the request fails
without another attempt.

For example, allow up to two minutes per attempt on a slow connection.

``` r

rxref_conf(timeout = 120, max_tries = 3L, retry_messages = TRUE)
```

Keep the default rate delay of 0.1 seconds in mind when planning a run.
Follow the [NLM terms of
service](https://lhncbc.nlm.nih.gov/RxNav/TermsofService.html) when
sharing an IP address across jobs.

### Progress and request statistics

With `Rscript`, set `show_progress = TRUE` for progress messages on
standard error. Longer stages report completed inputs at most once per
minute between start and completion. Slow requests can delay updates.
Retry messages are controlled separately by `retry_messages`.

Progress counts include cached inputs. To measure network activity for
one operation in 0.7.0, reset the session counters before the call. This
preserves cached responses.

``` r

rxref_stats_reset()

historical <- map_rxcui_to_ndc(
  c("314077", "998673"),
  history = "all",
  show_progress = TRUE
)

rxref_stats() |>
  dplyr::select(service, endpoint, request_type, cache_hits,
                http_calls, http_attempts, http_retries, http_failures)
```

A logical HTTP call can take several attempts. A successful retry
increases `http_retries` without increasing `http_failures`. Version
checks and bulk cache lookups appear separately. A bulk cache hit can
supply both status lists.

## Reproducibility and data provenance

RxNorm concepts and NDC mappings can change over time. Researchers may
wish to apture provenance before querying the API, check the observed
versions before saving, and retain both the provenance and the
medication-definition tables.

``` r

settings <- list(x = "314077", history = "all", status_method = "auto")
provenance <- rxref_provenance()
ndcs <- do.call(map_rxcui_to_ndc, settings)

stopifnot(isTRUE(rxref_check_version(provenance)))

study <- list(
  settings = settings,
  ndcs = ndcs,
  provenance = provenance
)
saveRDS(study, "medication-list.rds")
```

Use
[`rxnorm_version()`](https://www.stevenmsmith.org/rxref/reference/rxnorm_version.md)
and
[`rxclass_version()`](https://www.stevenmsmith.org/rxref/reference/rxclass_version.md)
to inspect reported versions independently. For a class-based workflow,
pass all relevant RxClass sources (e.g.,
`rela_sources = c("ATC", "MEDRT")`) to
[`rxref_provenance()`](https://www.stevenmsmith.org/rxref/reference/rxref_provenance.md).
Sources without a comparable version identifier cannot be verified. A
successful check is not a guarantee of a frozen API release or
reproducible future queries; retain the actual study inputs, settings
and outputs.

## Notes

`rxref` is intended to support research workflows and
medication-definition development. Users should review outputs carefully
before using them in any high-stakes regulatory, clinical, or production
settings.

## Funding

Development of `rxref` was supported in part by the U.S. National Heart,
Lung and Blood Institute (NHLBI), grants K01HL138172 and R01HL171387.
The content is solely the responsibility of the author and does not
necessarily represent the official views of the National Institutes of
Health.
