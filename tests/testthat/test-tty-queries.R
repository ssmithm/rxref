test_that("product expansion shares only matching ingredient queries", {
  withr::local_options(list(rxref.cache = cachem::cache_mem()))
  queries <- list()

  # Keep the real cache in the test. Only replace the network calls.
  related <- function(id, name, tty) {
    concept <- list(rxcui = id, name = name, tty = tty)
    group <- list(tty = tty, conceptProperties = list(concept))
    list(relatedGroup = list(conceptGroup = list(group)))
  }

  fetch <- function(path, query = list(), ...) {
    if (path == "/rxcui/10/properties") {
      return(list(properties = list(name = "example", tty = "IN")))
    }
    if (!endsWith(path, "/related")) return(list())

    queries[[length(queries) + 1L]] <<- query
    if (path == "/rxcui/20/related") return(related("10", "example", "IN"))
    if (identical(query$tty, "PIN")) return(list())
    related("20", "example 1 MG", "SCD")
  }

  local_mocked_bindings(
    .rxref_rxnorm_version = function(...) {
      list(rxnorm_version = "test", api_version = "test")
    },
    rx_get_json_uncached = fetch
  )

  products <- products_for_ingredients(
    "10", ttys = c("SCD", "SBD", "SCD"), show_progress = FALSE
  )
  expect_identical(products$product_rxcui, "20")
  expect_identical(queries, list(
    list(tty = "PIN", rela = "has_precise_ingredient"),
    list(tty = "SCD SBD", rela = "ingredient_of"),
    list(tty = "SCD SBD"),
    list(tty = "IN PIN")
  ))

  # Clinical retrieval should reuse the product verification response.
  rxref_stats_reset()
  .rxref_get_ingredients_for_rxcui("20", include_pin = TRUE, include_min = FALSE)
  expect_equal(sum(rxref_stats()$cache_hits), 1)
  expect_length(queries, 4L)

  # Asking for MIN as well requires a separate response.
  .rxref_get_ingredients_for_rxcui("20", include_pin = TRUE, include_min = TRUE)
  expect_identical(queries[[5L]], list(tty = "IN PIN MIN"))
})
