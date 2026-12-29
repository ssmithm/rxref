test_that("concordant historical groups recover missing routes", {
  form <- c("Extended Release Suspension [Nexiclon]", "Sublingual Tablet",
            NA_character_, NA_character_)
  group <- c("Oral Product; Oral Liquid Product",
             "Oral Product; Pill; Sublingual Product",
             " Topical Product ;Transdermal Product ", "Pill; Pill")
  expect_identical(.rxref_route_from_dose_form(form, group),
                   c("ORAL", "ORAL", "TOPICAL", "ORAL"))
})

test_that("ambiguous, missing and malformed groups cannot supply a route", {
  group <- c("Oral Product; Topical Product", "Pill; Unknown", "Unknown; Unknown",
             "Pill;", "; Pill", "Pill; ; Pill", NA_character_)
  expect_identical(.rxref_route_from_dose_form(rep(NA_character_, length(group)), group),
                   rep(NA_character_, length(group)))
})

test_that("existing text and single-group classifications retain precedence", {
  form <- c("Topical Gel", "Oral Tablet", "Suspension", NA_character_)
  group <- c("Oral Product; Pill", "Pill; Unknown", NA_character_, "Injectable Product")
  expect_identical(.rxref_route_from_dose_form(form, group),
                   c("TOPICAL", "ORAL", NA_character_, "INJECTION"))
})
