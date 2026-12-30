# Fatal input validation must reach the engine's error handler. Call only after
# validation has refused the analysis, outside catches for optional computations.
.diagRejectInputErrors <- function(notices) {
  errors <- Filter(function(notice) identical(notice$type, "ERROR"), notices)
  if (length(errors)) {
    message <- paste(vapply(errors, function(notice) {
      paste(notice$title, notice$content, sep = ": ")
    }, character(1)), collapse = " ")
    # A slot, not the message itself: reject() formats its first argument, so a level or
    # variable name containing braces would be read as a placeholder.
    jmvcore::reject("{}", msg = message)
  }
  invisible(NULL)
}
