# Shared helpers for asserting against native jmvcore::Notice items emitted via
# .renderNativeNotices() or jmvcore::Notice$new().

.native_notices <- function(res) {
  if (is.null(res)) return(list())
  items <- if (inherits(res, "Analysis")) {
    res$results$items
  } else if (inherits(res, "Group")) {
    res$items
  } else {
    list()
  }
  Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), items)
}

.native_notice_text <- function(res) {
  ns <- .native_notices(res)
  if (length(ns) == 0L) return("")
  paste(vapply(ns, function(n) as.character(n$content), character(1)), collapse = "\n\n")
}

.native_notice_types <- function(res) {
  ns <- .native_notices(res)
  if (length(ns) == 0L) return(character(0))
  vapply(ns, function(n) {
    tp <- n$.__enclos_env__$private$.type
    if (identical(tp, jmvcore::NoticeType$ERROR)) return("ERROR")
    if (identical(tp, jmvcore::NoticeType$STRONG_WARNING)) return("STRONG_WARNING")
    if (identical(tp, jmvcore::NoticeType$WARNING)) return("WARNING")
    if (identical(tp, jmvcore::NoticeType$INFO)) return("INFO")
    as.character(tp)
  }, character(1), USE.NAMES = FALSE)
}

.native_notice_has <- function(res, type = NULL, pattern = NULL, fixed = TRUE) {
  ns <- .native_notices(res)
  if (length(ns) == 0L) return(FALSE)
  types <- .native_notice_types(res)
  for (i in seq_along(ns)) {
    if (!is.null(type) && !(types[[i]] %in% type)) next
    if (is.null(pattern) || grepl(pattern, as.character(ns[[i]]$content), fixed = fixed)) {
      return(TRUE)
    }
  }
  FALSE
}
