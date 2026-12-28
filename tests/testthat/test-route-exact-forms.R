test_that("specific dose forms fill missing routes when no group is available", {
  form <- c("Chewable Tablet", "Sublingual Tablet", "Injection", "Injectable Solution")
  expect_identical(.rxref_route_from_dose_form(form, NA_character_),
                   c("ORAL", "ORAL", "INJECTION", "INJECTION"))
})

test_that("chewable groups must agree with all other groups", {
  group <- c("Chewable Product", "Oral Product; Pill; Chewable Product",
             "Chewable Product; Topical Product", "Chewable Product; Unknown")
  expect_identical(.rxref_route_from_dose_form(rep(NA_character_, 4), group),
                   c("ORAL", "ORAL", NA_character_, NA_character_))
})

test_that("exact fallback leaves unsupported forms and existing routes alone", {
  form <- c("Suspension", "Solution for Injection", "Injection", "Chewable Tablet",
            "Injectable Solution", "Topical Gel")
  group <- c(NA, NA, "Other", "Topical Product", "Pill; Unknown", "Chewable Product")
  expect_identical(.rxref_route_from_dose_form(form, group),
                   c(NA, NA, NA, "TOPICAL", NA, "TOPICAL"))
})

test_that("only the full RxNorm labels support these additional mappings", {
  form <- c("Extended Release Suspension", "Prefilled Syringe", "Suspension", "Syringe")
  expect_identical(.rxref_route_from_dose_form(form, NA_character_),
                   c("ORAL", "INJECTION", NA_character_, NA_character_))
})
