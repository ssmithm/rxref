test_that("irrigation is a distinct group and an exact fallback", {
  form <- c(NA_character_, "Irrigation Solution", "Irrigation Solution",
            "Ophthalmic Irrigation Solution", "Ophthalmic Irrigation Solution",
            "Irrigation Solution", "Irrigation", "Irrigation Solution")
  group <- c("Irrigation Product", NA, "", NA, "Ophthalmic Product",
             "Unknown", NA, "Injectable Product; Irrigation Product")
  expect_identical(
    .rxref_route_from_dose_form(form, group),
    c("IRRIGATION", "IRRIGATION", "IRRIGATION", "OPHTHALMIC", "OPHTHALMIC",
      NA_character_, NA_character_, NA_character_)
  )
})

test_that("route filters distinguish irrigation from injection and topical use", {
  fake_attributes <- function(rxcui, ...) {
    group <- c("Irrigation Product", "Injectable Product", "Topical Product")
    tibble::tibble(
      rxcui = rxcui,
      dose_form = rep(NA_character_, 3),
      dose_form_group = group,
      route = .rxref_route_from_dose_form(dose_form, dose_form_group)
    )
  }
  testthat::local_mocked_bindings(
    get_clinical_attributes = fake_attributes, .package = "rxref"
  )
  products <- tibble::tibble(product_rxcui = c("10", "11", "12"))
  selected <- function(route) filter_products_by_route(products, route)$product_rxcui
  expect_identical(selected("IRRIGATION"), "10")
  expect_identical(selected("INJECTION"), "11")
  expect_identical(selected("TOPICAL"), "12")
  expect_setequal(selected(c("INJECTION", "IRRIGATION")), c("10", "11"))
})
