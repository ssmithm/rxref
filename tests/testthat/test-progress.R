test_that("scripts report completed work at most once a minute between endpoints", {
  clock <- 0
  local_mocked_bindings(
    .rxref_interactive = function() FALSE,
    .rxref_stats_now = function() clock
  )
  work <- function(x, offset) {
    clock <<- x
    tibble::tibble(value = x + offset)
  }

  times <- c(59, 60, 61, 120, 180)
  log <- capture_progress_messages(
    result <- .rxref_progress_map_dfr(
      times, work, offset = 1, name = "Stage", show_progress = TRUE
    )
  )
  expect_identical(result$value, times + 1)
  expect_identical(log, c(
    "Stage: 0/5 (0%), 0 s elapsed",
    "Stage: 2/5 (40%), 60 s elapsed",
    "Stage: 4/5 (80%), 120 s elapsed",
    "Stage: 5/5 (100%), 180 s elapsed"
  ))
})

test_that("disabled, empty and short stages stay quiet", {
  local_mocked_bindings(.rxref_interactive = function() FALSE)
  work <- function(x) tibble::tibble(value = x)
  expect_silent(.rxref_progress_map_dfr(1:6, work, show_progress = FALSE))
  expect_silent(.rxref_progress_map_dfr(integer(), work, show_progress = TRUE))
  expect_silent(.rxref_progress_map_dfr(1:4, work, show_progress = TRUE))
  log <- capture_progress_messages(
    one <- .rxref_progress_map_dfr(1L, work, show_progress = TRUE, min_n = 1L)
  )
  expect_length(log, 2L)
})

test_that("failed script stages do not report completion", {
  local_mocked_bindings(.rxref_interactive = function() FALSE)
  log <- capture_progress_messages(
    expect_error(.rxref_progress_map_dfr(
      1:5, function(x) stop("lookup failed"), show_progress = TRUE
    ), "lookup failed")
  )
  expect_length(log, 1L)
  expect_match(log, "0/5")
})

test_that("interactive sessions update and close a cli bar", {
  updates <- 0L
  closed <- 0L
  local_mocked_bindings(.rxref_interactive = function() TRUE)
  local_mocked_bindings(
    cli_progress_bar = function(...) "bar",
    cli_progress_update = function(id) updates <<- updates + 1L,
    cli_progress_done = function(id) closed <<- closed + 1L,
    .package = "cli"
  )
  work <- function(x) tibble::tibble(value = x)
  result <- .rxref_progress_map_dfr(1:5, work, show_progress = TRUE)
  expect_identical(result$value, 1:5)
  expect_equal(updates, 5)
  expect_equal(closed, 1)
  expect_error(.rxref_progress_map_dfr(
    1:5, function(x) stop("failed"), show_progress = TRUE
  ), "failed")
  expect_equal(closed, 2)
})

test_that("mapping distinguishes RxCUI associations from unique status lookups", {
  calls <- character()
  local_mocked_bindings(
    .rxref_interactive = function() FALSE,
    rx_get_json = function(path, query = list()) {
      calls <<- c(calls, path)
      if (path == "/ndcstatus") return(list(ndcStatus = list(status = "ACTIVE")))
      id <- strsplit(path, "/", fixed = TRUE)[[1]][3]
      record <- list(ndc = sprintf("%011d", as.integer(id)), startDate = "202101",
                     endDate = "202612")
      list(historicalNdcConcept = list(historicalNdcTime = list(
        list(rxcui = id, ndcTime = list(record))
      )))
    }
  )
  run <- function(show) {
    map_rxcui_to_ndc(as.character(c(1:5, 1)), history = "all",
                     status_method = "individual", show_progress = show)
  }
  expect_silent(quiet <- run(FALSE))
  expected_calls <- calls
  calls <- character()
  log <- capture_progress_messages(visible <- run(TRUE))
  expect_identical(visible, quiet)
  expect_identical(calls, expected_calls)
  expect_length(log, 4L)
  expect_match(log[2], "historical NDC associations by RxCUI: 6/6")
  expect_match(log[4], "individual NDC statuses: 5/5")
})
