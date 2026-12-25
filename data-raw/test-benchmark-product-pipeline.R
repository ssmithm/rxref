# Run from the project root after devtools::load_all().
script <- "benchmark_product_pipeline.R"
if (file.exists(file.path("data-raw", script))) script <- file.path("data-raw", script)
source(script, local = TRUE)

testthat::test_that("stages share an isolated cache and retain complete measurements", {
  testthat::local_mocked_bindings(
    rxref_provenance = function() list(rxnorm_version = "fixture"),
    rxref_check_version = function(...) TRUE, .package = "rxref"
  )
  original <- getOption("rxref.cache")
  seen <- logical()
  stages <- list(
    expansion = function(x) {
      cache <- getOption("rxref.cache")
      seen <<- c(seen, cache$exists("products"))
      cache$set("products", TRUE)
      data.frame(product_rxcui = c("123", "123"))
    },
    routed = function(x) {
      stopifnot(getOption("rxref.cache")$exists("products"))
      x$expansion
    }
  )
  out <- tempfile()
  result <- benchmark_product_pipeline(stages, out)
  testthat::expect_identical(seen, c(FALSE, TRUE))
  testthat::expect_identical(original, getOption("rxref.cache"))
  testthat::expect_true(all(result$summary$checks_passed))
  testthat::expect_equal(result$summary$n_products, rep(1L, 4))
  testthat::expect_equal(result$summary$n_rows, rep(2L, 4))
  testthat::expect_true(file.exists(file.path(out, "cold-routed.rds")))
  testthat::expect_error(benchmark_product_pipeline(stages, out), "new output")
})

testthat::test_that("lost duplicate rows and warnings are flagged", {
  testthat::local_mocked_bindings(
    rxref_provenance = function() list(rxnorm_version = "fixture"),
    rxref_check_version = function(...) TRUE, .package = "rxref"
  )
  n <- 3L
  stage <- function(x) {
    n <<- n - 1L
    if (n == 1L) warning("Missing value")
    data.frame(product_rxcui = rep("123", n))
  }
  testthat::expect_warning(
    result <- benchmark_product_pipeline(list(expansion = stage), tempfile()),
    "Review benchmark"
  )
  testthat::expect_identical(result$summary$warm_equal, c(NA, FALSE))
  testthat::expect_equal(result$summary$n_warnings, c(0, 1))
  testthat::expect_identical(result$summary$checks_passed, c(TRUE, FALSE))
})

testthat::test_that("a change in provenance aborts before publishing the stage", {
  verified <- TRUE
  testthat::local_mocked_bindings(
    rxref_provenance = function() list(rxnorm_version = "fixture"),
    rxref_check_version = function(...) verified, .package = "rxref"
  )
  stage <- function(x) {
    verified <<- FALSE
    data.frame(product_rxcui = "123")
  }
  out <- tempfile()
  testthat::expect_error(benchmark_product_pipeline(list(expansion = stage), out),
                         "provenance")
  testthat::expect_false(file.exists(file.path(out, "cold-expansion.rds")))
})

testthat::test_that("saved comparisons reject API drift and detect record changes", {
  version <- "1"
  testthat::local_mocked_bindings(
    rxref_provenance = function() list(rxnorm_version = "release", api_version = version,
                                       rxnorm_base_url = "https://example.org"),
    rxref_check_version = function(...) TRUE, .package = "rxref"
  )
  first <- tempfile()
  second <- tempfile()
  third <- tempfile()
  benchmark_product_pipeline(list(expand = function(x) data.frame(id = 1)), first)
  benchmark_product_pipeline(list(expand = function(x) data.frame(id = 2)), second)
  testthat::expect_false(any(compare_product_pipelines(first, second)$checks_passed))
  testthat::expect_true(all(compare_product_pipelines(first, first)$checks_passed))
  version <- "2"
  benchmark_product_pipeline(list(expand = function(x) data.frame(id = 1)), third)
  testthat::expect_error(compare_product_pipelines(first, third), "provenance")
})
