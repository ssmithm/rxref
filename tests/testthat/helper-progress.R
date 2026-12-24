# Capture each R message before the console adds formatting or control codes.
# Keep warnings and errors visible to the test runner.
capture_progress_messages <- function(expr) {
  messages <- character()
  withCallingHandlers(
    expr,
    message = function(event) {
      text <- sub("\r?\n$", "", conditionMessage(event))
      messages <<- c(messages, text)
      invokeRestart("muffleMessage")
    }
  )
  messages
}
