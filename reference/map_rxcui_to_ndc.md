# Map RxCUIs to NDCs

Convenience wrapper around
[`map_to()`](https://www.stevenmsmith.org/rxref/reference/map_to.md) for
mapping RxNorm Concept Unique Identifiers (RxCUIs) to National Drug
Codes (NDCs).

## Usage

``` r
map_rxcui_to_ndc(
  x,
  status = NULL,
  history = c("active", "direct", "all"),
  show_progress = interactive(),
  status_method = NULL
)
```

## Arguments

- x:

  Character vector of RxCUIs.

- status:

  Optional character vector of NDC statuses to retain, such as
  `"ACTIVE"`, `"OBSOLETE"`, `"ALIEN"`, or `"UNKNOWN"`. If `NULL`, no
  status-based filtering is applied to the retrieved NDCs. Note that
  `history = "active"` uses RxNorm's active NDC endpoint, so returned
  NDCs are expected to be active even when `status = NULL`.

- history:

  For `to = "ndc"` only, the NDC association history to retrieve. One of
  `"active"`, `"direct"`, or `"all"`.

  - `"active"` retrieves currently active NDCs associated with the
    supplied RxCUI.

  - `"direct"` retrieves NDCs ever directly associated with the supplied
    RxCUI.

  - `"all"` retrieves NDCs ever directly or indirectly associated with
    the supplied RxCUI, including associations through remapped or
    archived concepts.

  If `NULL` and `to = "ndc"`, defaults to `"active"`. Ignored when
  `to = "rxcui"`.

- show_progress:

  Logical. Show interactive progress bars or, in scripts, progress
  messages when explicitly enabled. Defaults to
  [`interactive()`](https://rdrr.io/r/base/interactive.html). For at
  least five inputs, scripts report the start, elapsed time and
  completion, with intermediate updates at most once per minute.

- status_method:

  Method for assigning current NDC status (for RxCUI-to-NDC mapping
  only). `NULL` (default) uses `"auto"` for all history modes.
  Individual lookups run once per distinct NDC per call. All its
  associations share the result, including a missing status after
  exhausted retries. `"individual"` uses only these lookups. `"bulk"`
  uses release-specific ACTIVE and OBSOLETE NDC lists with individual
  lookups for unmatched codes; `"none"` returns `NA_character_` in
  `ndc_status` without status requests. For active-only mapping,
  `"auto"` assigns `"ACTIVE"` to valid 11-digit NDCs returned by
  RxNorm's active NDC endpoint without separate status requests;
  unexpected nonempty code formats are checked individually. For
  historical mapping, `"auto"` uses bulk retrieval if the current bulk
  lists are cached or at least 100 unique nonmissing, nonempty NDCs are
  mapped, and individual retrieval otherwise. `"none"` cannot be
  combined with a non-NULL `status` filter.

## Value

A tibble with one row per RxCUI/NDC mapping.

For `history = "active"`, returns columns:

- rxcui:

  Input RxCUI.

- ndc11:

  Mapped NDC.

- ndc_status:

  Current RxNorm NDC status, inferred from the active endpoint or
  retrieved separately, depending on `status_method`.

For `history = "direct"` or `"all"`, the output may also include:

- related_rxcui:

  RxCUI associated with the historical NDC record. This may differ from
  the input RxCUI when historical or indirect associations are
  retrieved.

- ndc_start_date:

  Start date of the NDC association, when available.

- ndc_end_date:

  End date of the NDC association, when available.

## Details

By default, this function retrieves currently active NDCs associated
with the supplied RxCUIs. Use `history = "direct"` or `history = "all"`
to retrieve historical NDC associations.

`status = NULL` means that no status filter is applied after NDCs are
retrieved. It does not, by itself, request historical NDCs. To retrieve
historical NDCs, set `history = "direct"` or `history = "all"`. See
[`map_to()`](https://www.stevenmsmith.org/rxref/reference/map_to.md) for
details of bulk status retrieval and caching.

## Examples

``` r
if (FALSE) { # \dontrun{
# Current active NDCs
map_rxcui_to_ndc("1049630")

# NDCs ever directly associated with this RxCUI
map_rxcui_to_ndc("1049630", history = "direct")

# All historical NDCs, retaining obsolete NDCs only
map_rxcui_to_ndc(
  "1049630",
  history = "all",
  status = "OBSOLETE"
)
} # }
```
