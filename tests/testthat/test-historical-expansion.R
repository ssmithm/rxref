test_that("historical expansion keeps product fields aligned across status lists", {
  concept <- function(id) list(rxcui = id, name = paste("example", id), tty = "SCD")
  local_mocked_bindings(
    rx_get_json = function(path, query = list()) {
      if (path == "/allstatus") {
        rows <- switch(query$status,
          Obsolete = list(concept("30"), list(name = "example", tty = "SCD"),
                          list(rxcui = "40", tty = "SCD"), concept("20"), concept("30")),
          Remapped = concept("50"),
          list()
        )
        return(list(minConceptGroup = list(minConcept = rows)))
      }
      if (path == "/rxcui/10/properties") {
        return(list(properties = list(name = "example", tty = "IN")))
      }
      if (endsWith(path, "/historystatus")) {
        status <- if (path == "/rxcui/50/historystatus") "Remapped" else "Obsolete"
        return(list(rxcuiStatusHistory = list(
          metaData = list(status = status),
          definitionalFeatures = list(ingredientAndStrength = list(
            list(baseRxcui = "10", baseName = "example")
          ))
        )))
      }
      list()
    }
  )
  result <- products_for_ingredients(
    "10", ttys = "SCD", concept_status = "active_and_historical", show_progress = FALSE
  )
  expect_identical(result$product_rxcui, c("30", "20", "50"))
  expect_identical(result$name, c("example 30", "example 20", "example 50"))
  expect_identical(result$concept_status, c("Obsolete", "Obsolete", "Remapped"))
})
