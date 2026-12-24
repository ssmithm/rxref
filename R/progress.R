# Small vector operations stay quiet unless a stage sets a lower threshold.
.rxref_show_progress <- function(show_progress, x, min_n = 5L) {
  isTRUE(show_progress) && length(x) >= min_n
}

# Keep terminal detection separate so tests can exercise both output modes.
.rxref_interactive <- function() interactive()

# Script output uses ordinary messages so redirected data on stdout stays clean.
.rxref_progress_message <- function(name, completed, total, elapsed) {
  percent <- floor(100 * completed / total)
  message(sprintf("%s: %d/%d (%d%%), %.0f s elapsed",
                  name, completed, total, percent, elapsed))
}

# Both row-binding maps and character-vector maps count completed inputs.
# Cache hits count as work. HTTP attempts are tracked separately by rxref_stats().
.rxref_progress_map <- function(
    .x, .f, ...,
    name, show_progress, min_n, mapper
) {
  if (!.rxref_show_progress(show_progress, .x, min_n)) {
    return(mapper(.x, .f, ...))
  }

  total <- length(.x)
  if (.rxref_interactive()) {
    id <- cli::cli_progress_bar(name = name, total = total, type = "iterator")
    on.exit(cli::cli_progress_done(id = id), add = TRUE)

    return(mapper(.x, function(value) {
      result <- .f(value, ...)
      cli::cli_progress_update(id = id)
      result
    }))
  }

  started <- .rxref_stats_now()
  last_update <- started
  completed <- 0L
  .rxref_progress_message(name, 0L, total, 0)

  result <- mapper(.x, function(value) {
    item <- .f(value, ...)
    completed <<- completed + 1L

    # Check the clock between items. A slow request can delay the next update.
    now <- .rxref_stats_now()
    if (completed < total && now - last_update >= 60) {
      .rxref_progress_message(name, completed, total, now - started)
      last_update <<- now
    }
    item
  })

  # Report completion only after the mapper has assembled its result.
  .rxref_progress_message(name, total, total, .rxref_stats_now() - started)
  result
}

.rxref_progress_map_dfr <- function(
    .x, .f, ...,
    name = "Working", show_progress = interactive(), min_n = 5L
) {
  .rxref_progress_map(
    .x, .f, ..., name = name, show_progress = show_progress,
    min_n = min_n, mapper = purrr::map_dfr
  )
}
