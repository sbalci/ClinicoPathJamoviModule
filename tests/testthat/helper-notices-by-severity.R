# The visible native notices of the given severities ("ERROR", "STRONG_WARNING", "WARNING", "INFO"),
# one line each, for tests that ask how loudly a message is said. Needs helper-notices.R.
.native_notice_of <- function(res, type) {
  ns <- .native_notices(res)[.native_notice_types(res) %in% type]
  paste(vapply(ns, function(n) as.character(n$content), character(1)), collapse = "\n")
}
