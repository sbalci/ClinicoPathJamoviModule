# Shared helpers for asserting against native jmvcore::Notice items emitted via
# .renderNativeNotices() or jmvcore::Notice$new().

.native_notices <- function(res) {
  if (is.null(res)) return(list())
  # Banners live in the top-level results tree; a nested Group is resolved to it.
  items <- if (inherits(res, "Analysis")) {
    res$results$items
  } else if (inherits(res, "Group")) {
    top <- tryCatch(res$analysis$results, error = function(e) NULL)
    if (inherits(top, "Group")) top$items else res$items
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

# References carried by the visible native notices (set per banner by .renderNativeNotices()).
.native_notice_refs <- function(res) {
  unique(unlist(lapply(.native_notices(res), function(n) n$getRefs()), use.names = FALSE))
}

# Titles of the visible banners. A banner reads "title: content"; the title is recognised
# from the titles the analysis raised (its private notice list), else the text before ": ".
.native_notice_titles <- function(res) {
  shown <- vapply(.native_notices(res), function(n) as.character(n$content), character(1))
  analysis <- if (inherits(res, "Analysis")) res else res$analysis
  raised <- tryCatch(analysis$.__enclos_env__$private$.noticeList, error = function(e) NULL)
  titles <- unlist(lapply(raised, function(n) as.character(n$title)))
  vapply(shown, function(s) {
    hit <- titles[startsWith(s, paste0(titles, ": "))]
    if (length(hit)) hit[which.max(nchar(hit))] else sub(": .*$", "", s)
  }, character(1), USE.NAMES = FALSE)
}

# One row per visible banner: a word for its type, the title and the body text.
.native_notice_table <- function(res, words = c(ERROR = "Error", STRONG_WARNING = "Serious warning",
                                                WARNING = "Warning", INFO = "Note")) {
  shown <- vapply(.native_notices(res), function(n) as.character(n$content), character(1))
  title <- .native_notice_titles(res)
  data.frame(severity = unname(words[.native_notice_types(res)]), title = title,
             content = substring(shown, nchar(title) + 3L), stringsAsFactors = FALSE)
}

# "<severity word>: <banner text>" for each visible banner, in display order: for tests that
# assert a notice's severity together with its title.
.native_notice_prefixed <- function(res, words = c(ERROR = "Error", STRONG_WARNING = "Strong warning",
                                                   WARNING = "Warning", INFO = "Info")) {
  ns <- .native_notices(res)
  if (length(ns) == 0L) return("")
  paste(paste0(words[.native_notice_types(res)], ": ",
               vapply(ns, function(n) as.character(n$content), character(1))), collapse = "\n\n")
}

# kappaSize* calculators: each warning is a banner, and the answer sentence and method text
# stay in the Html panel `methodology`. Both as one string, banners first, each banner led by
# a word for its type, for tests that read everything the calculator tells the planner.
.kappa_warnings <- function(res)
  .native_notice_prefixed(res, words = c(STRONG_WARNING = "Important warning", WARNING = "Warning", INFO = "Note"))
.kappa_notes <- function(res) {
  grp <- if (inherits(res, "Analysis")) res$results else res
  paste(c(.kappa_warnings(res), grp$methodology$content), collapse = "\n")
}

# The same string from what a calculator's private .buildNotices() returns: the notice entries
# (kappaSizeFixedN) or list(notices = <entries>, html = <panel>) (kappaSizeCI, kappaSizePower).
.kappa_built <- function(x) {
  entries <- if (is.null(x$notices) && is.null(x$html)) x else x$notices
  words <- c(STRONG_WARNING = "Important warning", WARNING = "Warning", INFO = "Note")
  paste(c(vapply(entries, function(e) paste0(words[[e$type]], ": ", e$content), character(1)), x$html),
        collapse = "\n")
}

# Every cell footnote of a jamovi Table, joined: a row that could not be filled gives its reason there.
.footnotes <- function(table) {
  notes <- unlist(lapply(seq_len(table$rowCount), function(i)
    lapply(table$getRow(rowNo = i), function(cell) cell$footnotes)))
  paste(unique(notes), collapse = "\n")
}
