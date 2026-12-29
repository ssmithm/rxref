# Package index

## Resolve and inspect RxNorm concepts

Find RxNorm concepts from drug names or identifiers and retrieve basic
concept-level metadata.

- [`resolve()`](https://www.stevenmsmith.org/rxref/reference/resolve.md)
  : Resolve free text, RxCUI, or NDC to RxCUI and preferred name
- [`search_drug()`](https://www.stevenmsmith.org/rxref/reference/search_drug.md)
  : Search free-text drug name and return product CUIs and/or NDCs
- [`get_properties()`](https://www.stevenmsmith.org/rxref/reference/get_properties.md)
  : Get core RxNorm properties for one or more RxCUIs

## Build product-level medication lists

Start from ingredient names or RxCUIs, then expand to clinical or
branded drug products suitable for cohort construction, exposure
definitions, or medication-list development.

- [`find_ingredients()`](https://www.stevenmsmith.org/rxref/reference/find_ingredients.md)
  : Resolve a free-text drug name to ingredient CUIs (IN/PIN)
- [`ingredients_for_rxcui()`](https://www.stevenmsmith.org/rxref/reference/ingredients_for_rxcui.md)
  : Get ingredient concepts for RxCUIs
- [`products_for_ingredients()`](https://www.stevenmsmith.org/rxref/reference/products_for_ingredients.md)
  : Expand ingredient CUIs to product CUIs that truly contain the
  ingredient

## Map between RxCUIs and NDCs

Convert between RxNorm concept identifiers and National Drug Codes,
including active and historical NDC associations.

- [`map_to()`](https://www.stevenmsmith.org/rxref/reference/map_to.md) :
  Map between NDCs and RxCUIs
- [`map_ndc_to_rxcui()`](https://www.stevenmsmith.org/rxref/reference/map_ndc_to_rxcui.md)
  : Map NDCs to RxCUIs
- [`map_rxcui_to_ndc()`](https://www.stevenmsmith.org/rxref/reference/map_rxcui_to_ndc.md)
  : Map RxCUIs to NDCs
- [`ndc_status()`](https://www.stevenmsmith.org/rxref/reference/ndc_status.md)
  : Get RxNav status for NDCs

## Drug classes and therapeutic categories

Retrieve drug class assertions from RxClass and convenience wrappers for
common class vocabularies such as ATC, EPC, MED-RT, and VA classes.

- [`get_drug_classes()`](https://www.stevenmsmith.org/rxref/reference/get_drug_classes.md)
  **\[experimental\]** : Get class-like RxClass assertions for RxNorm
  drugs
- [`get_classes()`](https://www.stevenmsmith.org/rxref/reference/get_classes.md)
  **\[experimental\]** : Get RxClass assertions for RxNorm drugs
- [`find_classes()`](https://www.stevenmsmith.org/rxref/reference/find_classes.md)
  : Find RxClass drug classes by class name
- [`get_class_members()`](https://www.stevenmsmith.org/rxref/reference/get_class_members.md)
  : Get RxNorm members of an RxClass class
- [`get_atc()`](https://www.stevenmsmith.org/rxref/reference/get_atc.md)
  : Get ATC classes for RxNorm drugs
- [`get_atcprod()`](https://www.stevenmsmith.org/rxref/reference/get_atcprod.md)
  : Get ATC product-level classes for RxNorm drugs
- [`get_epc()`](https://www.stevenmsmith.org/rxref/reference/get_epc.md)
  : Get FDA/SPL established pharmacologic classes
- [`get_va()`](https://www.stevenmsmith.org/rxref/reference/get_va.md) :
  Get VA drug classes for RxNorm drugs

## Specialized RxClass relationships

Retrieve selected RxClass relationship types such as mechanisms of
action, physiologic effects, indications, contraindications, and
chemical structure.

- [`get_medrt()`](https://www.stevenmsmith.org/rxref/reference/get_medrt.md)
  : Get MED-RT assertions for RxNorm drugs
- [`get_medrt_moa()`](https://www.stevenmsmith.org/rxref/reference/get_medrt_moa.md)
  : Get MED-RT mechanism-of-action assertions
- [`get_medrt_pe()`](https://www.stevenmsmith.org/rxref/reference/get_medrt_pe.md)
  : Get MED-RT physiologic-effect assertions
- [`get_may_treat()`](https://www.stevenmsmith.org/rxref/reference/get_may_treat.md)
  : Get indication/treatment assertions from MED-RT
- [`get_contraindications()`](https://www.stevenmsmith.org/rxref/reference/get_contraindications.md)
  : Get contraindication assertions from MED-RT
- [`get_chemical_structure()`](https://www.stevenmsmith.org/rxref/reference/get_chemical_structure.md)
  : Get chemical-structure assertions

## Clinical attribute utilities

Derive clinically useful product attributes, including ingredients,
strength, dose form, route, and route-specific product filtering.

- [`get_clinical_attributes()`](https://www.stevenmsmith.org/rxref/reference/get_clinical_attributes.md)
  : Clinical attributes from the concept (SCD/SBD) or related SCD/SBD
- [`rxref_routes`](https://www.stevenmsmith.org/rxref/reference/rxref_routes.md)
  : How rxref assigns route categories

## Product filtering

Fine-tuned filtering of product RxCUI lists.

- [`filter_products_by_route()`](https://www.stevenmsmith.org/rxref/reference/filter_products_by_route.md)
  : Filter RxNorm product concepts by route of administration.
- [`exclude_products_with_ingredients()`](https://www.stevenmsmith.org/rxref/reference/exclude_products_with_ingredients.md)
  : Exclude products containing specified ingredients

## Concept type helpers

Helpers for working with RxNorm term types, including default and
extended product-level term type sets.

- [`tty_catalogue()`](https://www.stevenmsmith.org/rxref/reference/tty_catalogue.md)
  : Catalogue of RxNorm TTY (Term Types)
- [`product_ttys()`](https://www.stevenmsmith.org/rxref/reference/product_ttys.md)
  : RxNorm product term type sets
- [`default_product_ttys()`](https://www.stevenmsmith.org/rxref/reference/default_product_ttys.md)
  : Default RxNorm product term types
- [`extended_product_ttys()`](https://www.stevenmsmith.org/rxref/reference/extended_product_ttys.md)
  : Extended RxNorm product term types
- [`extended_ttys()`](https://www.stevenmsmith.org/rxref/reference/extended_ttys.md)
  : Extended RxNorm term types

## RxClass metadata

Inspect available RxClass relationship sources, relationship names, and
source-relationship combinations. For source-specific data release
information, see rxclass_version() under Data versions and
reproducibility.

- [`rxclass_rela_sources()`](https://www.stevenmsmith.org/rxref/reference/rxclass_rela_sources.md)
  : Get RxClass relationship sources
- [`rxclass_relas()`](https://www.stevenmsmith.org/rxref/reference/rxclass_relas.md)
  : Get RxClass relationship types
- [`rxclass_relationships()`](https://www.stevenmsmith.org/rxref/reference/rxclass_relationships.md)
  : Summarize RxClass relationship types for drugs

## Data versions and reproducibility

Inspect reported RxNorm and RxClass release identifiers, capture
medication-definition provenance, and check for observed version
changes.

- [`rxnorm_version()`](https://www.stevenmsmith.org/rxref/reference/rxnorm_version.md)
  : Get the current RxNorm release and API versions
- [`rxclass_version()`](https://www.stevenmsmith.org/rxref/reference/rxclass_version.md)
  : Get RxClass relationship-source versions
- [`rxref_provenance()`](https://www.stevenmsmith.org/rxref/reference/rxref_provenance.md)
  : Capture rxref data-source provenance
- [`rxref_check_version()`](https://www.stevenmsmith.org/rxref/reference/rxref_check_version.md)
  : Check whether observed API versions match captured provenance

## Package configuration

Configure timeouts, retries, rate delays and version checks. Manage
memory and disk caches.

- [`rxref_conf()`](https://www.stevenmsmith.org/rxref/reference/rxref_conf.md)
  : Configure rxref
- [`rxref_cache()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md)
  [`rxref_cache_info()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md)
  [`rxref_cache_clear()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md)
  [`rxref_cache_use_memory()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md)
  [`rxref_cache_use_disk()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md)
  [`rxref_cache_disable()`](https://www.stevenmsmith.org/rxref/reference/rxref_cache.md)
  : Manage the rxref cache

## Performance monitoring

Compare HTTP calls, attempts, retries and cache hits by endpoint. Reset
statistics without clearing cached responses.

- [`rxref_stats()`](https://www.stevenmsmith.org/rxref/reference/rxref_stats.md)
  [`rxref_stats_reset()`](https://www.stevenmsmith.org/rxref/reference/rxref_stats.md)
  : Inspect or reset rxref session statistics
