# jamovi can finish an incomplete request at initialization, before .run().
# A nonempty replacement prevents both restoration of stale HTML from the
# saved response and retention of the previous report in the desktop preview.
.clearIncompleteHtml <- function(results, panels = NULL) {
  for (item in results$items) {
    if (inherits(item, "Html") && item$name != "todo" &&
        (is.null(panels) || item$name %in% panels))
      item$setContent("<div></div>")
  }
  invisible(NULL)
}

# Notes and plot data belong to one fitted cohort. clearWith does not run
# on same-instance reruns, and an incomplete selection can exit before any
# of these results are rewritten. The recode scaffold also depends on the
# event mode. Keep the scaffold unless a change in mode requires new rows.
.resetSurvivalRunState <- function(self) {
  for (item in self$results$items) {
    if (inherits(item, "Table")) {
      for (key in names(item$notes)) item$setNote(key, NULL)
    } else if (inherits(item, "Image")) {
      item$setState(NULL)
    }
  }
  recode <- self$results$eventRecodeTable
  competing <- .competingDeclared(self$options, self$data)
  if (!recode$rowCount || competing != ("competing" %in% recode$rowKeys)) {
    .deleteTableRows(recode)
    .initEventRecodeTable(recode, self$options, self$data)
  } else {
    for (i in seq_len(recode$rowCount))
      recode$setRow(rowNo = i, values = list(levels = "", n = ""))
  }
  self$results$todo$setContent("<div></div>")
  self$results$todo$setVisible(FALSE)
  invisible(NULL)
}

# finalfit::finalfit() stops when a category name contains a colon. Such names go in with a stand-in
# character and come back in the table and the metrics as the user wrote them.
.finalfitTable <- function(.data, explanatory, ...) {
  stand_in <- "\uE03A"
  swap <- function(x, from, to) {
    if (is.data.frame(x)) x[] <- lapply(x, swap, from, to)
    else if (is.list(x)) x <- lapply(x, swap, from, to)
    else if (is.factor(x)) levels(x) <- gsub(from, to, levels(x), fixed = TRUE)
    else if (is.character(x)) x[] <- gsub(from, to, x, fixed = TRUE)
    x
  }
  for (v in intersect(explanatory, names(.data))) {
    label <- attr(.data[[v]], "label", exact = TRUE)
    .data[[v]] <- swap(.data[[v]], ":", stand_in)
    attr(.data[[v]], "label") <- label
  }
  swap(finalfit::finalfit(.data = .data, explanatory = explanatory, ...), stand_in, ":")
}

# Rows laid out before the run keep their place when the run has no value for them: each cell that was
# never filled becomes "" (a blank cell; a missing number is drawn as "NaN"), and `col` carries the
# reason (NULL: a table note gives it). Filled rows are not touched.
.blankOpenRows <- function(table, col, note, keys = table$rowKeys) {
  for (key in keys) {
    open <- Filter(function(n) {
      value <- table$getCell(rowKey = key, col = n)$value
      length(value) == 0L || is.na(value[1L])
    }, names(table$columns))
    for (n in open) table$setCell(rowKey = key, col = n, value = "")
    if (!is.null(note) && col %in% open) table$addFootnote(rowKey = key, col = col, note = note)
  }
  invisible(table)
}

# Populate a native result grid without interpreting its display strings.
# finalfit combines estimates and intervals in text cells; retain that precision.
# Titles and text cells go through .rocLabel(): the client parses both as HTML, so a level or
# variable named "<LOD" would open a tag and render blank. "p<0.001" is untouched.
.populateSurvivalTable <- function(table, data, formats = NULL) {
  .deleteTableRows(table)
  for (column in table$columns) column$setVisible(FALSE)
  for (key in names(table$notes)) table$setNote(key, NULL, init = FALSE)
  data <- as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE)
  ids <- paste0("column", seq_along(data))
  for (i in seq_along(data)) {
    is_int <- is.integer(data[[i]])
    is_num <- is.numeric(data[[i]]) && !is_int
    table$addColumn(name = ids[i], title = .rocLabel(names(data)[i], note = FALSE),
      type = if (is_int) "integer" else if (is_num) "number" else "text",
      format = if (!is.null(formats)) formats[i] else if (is_num) "sf:6" else "")
  }
  for (i in seq_len(nrow(data))) {
    values <- lapply(data, function(x) {
      val <- x[i]
      if (is.factor(x) || is.character(x)) {
        if (is.na(val)) NA_character_ else .rocLabel(val, note = FALSE)
      } else if (is.numeric(x) && !is.integer(x) && is.na(val)) {
        NULL
      } else {
        val
      }
    })
    table$addRow(rowKey = as.character(i), values = stats::setNames(values, ids))
  }
  invisible(table)
}

# A cox.zph result is rows of a Table (term,
# chisq, df, p), never printed console text; returns the terms with p < 0.05
.fillCoxZphTable <- function(table, zph, display = NULL) {
  .deleteTableRows(table)
  tab <- zph$table
  if (is.null(tab) || nrow(tab) == 0) return(invisible(character(0)))
  cn <- colnames(tab)
  col_chisq <- if ("chisq" %in% cn) "chisq" else cn[1]
  col_df <- if ("df" %in% cn) "df" else cn[min(2, length(cn))]
  col_p <- if ("p" %in% cn) "p" else cn[length(cn)]
  terms <- .displayTerm(rownames(tab), display)   # the user's column names, not the cleaned ones
  for (i in seq_len(nrow(tab))) {
    table$addRow(rowKey = i, values = list(
      term = .rocLabel(terms[i], note = FALSE),
      chisq = unname(tab[i, col_chisq]),
      df = as.integer(round(unname(tab[i, col_df]))),
      p = unname(tab[i, col_p])))
  }
  invisible(setdiff(terms[which(tab[, col_p] < 0.05)], "GLOBAL"))
}

# A model term shown with the user's column names. `display` maps a cleaned name to the name as
# typed (multisurvival's .displayNames()); a part it does not know is kept as it is. Interaction
# parts are mapped one by one and joined with " * ", and a factor coefficient ("<name><level>")
# becomes "<Name>: <level>".
.displayTerm <- function(term, display = NULL) {
  term <- as.character(term)
  if (is.null(display) || length(display) == 0) return(term)
  known <- names(display)
  one <- function(part) {
    bare <- gsub("^`|`$", "", part)
    if (bare %in% known) return(unname(display[[bare]]))
    hit <- known[startsWith(bare, known)]
    if (length(hit) == 0) return(part)
    hit <- hit[which.max(nchar(hit))]
    paste0(unname(display[[hit]]), ": ", substring(bare, nchar(hit) + 1L))
  }
  vapply(term, function(t) paste(vapply(strsplit(t, ":", fixed = TRUE)[[1]], one, character(1)),
                                 collapse = " * "), character(1), USE.NAMES = FALSE)
}

# Cox's fitters can return coefficients after warning that iterations failed or
# that a coefficient may diverge. These are not usable for model-based inference.
.coxConvergenceFailures <- function(messages) {
    messages[grepl(
        "did not converge|ran out of iterations|may be infinite",
        messages, ignore.case = TRUE
    )]
}

# A jamovi filter leaves gaps in spreadsheet row numbers. R callers may
# instead supply arbitrary identifiers. Integer conversion must be lossless
# for the entire cohort before any rows are omitted or reordered.
.survivalRowIds <- function(data) {
  ids <- rownames(data)
  rows <- suppressWarnings(as.integer(ids))
  if (length(rows) != nrow(data) || anyNA(rows) || any(rows <= 0L) ||
      anyDuplicated(rows) || any(as.character(rows) != ids))
    return(seq_len(nrow(data)))
  rows
}

# finalfit writes its model-metrics line in English (with the counts and the
# concordance already corrected above). Read its numbers back and say the same
# thing through one translatable sentence. A line not in finalfit's layout is
# returned unchanged, so a finalfit format change degrades to English, not to
# a wrong number.
.coxMetricsText <- function(x) {
  . <- .callerTranslator(parent.frame())
  rx <- paste0(
    "^Number in dataframe = ([0-9]+), Number in model = ([0-9]+), Missing = ([0-9]+)",
    "(?:, Excluded by landmark = ([0-9]+))?, Number of events = ([0-9]+), ",
    "Concordance = ([^ ,]+)(?: \\(SE = ([^)]+)\\))?, ",
    "R-squared = ([^ ,]+) \\(max possible = ([^)]+)\\), ",
    "Likelihood ratio test = ([^ ,]+) \\(df = ([^,)]+), (p [<=] [^)]+)\\)$")
  vapply(x, function(line) {
    m <- regmatches(line, regexec(rx, line, perl = TRUE))[[1]]
    if (length(m) == 0L) return(line)
    conc <- if (nzchar(m[8])) .fmt(.("{value} (SE = {se})"), value = m[7], se = m[8]) else m[7]
    args <- list(ndata = m[2], nmodel = m[3], nmissing = m[4], nlandmark = m[5],
                 nevents = m[6], concordance = conc, rsq = m[9], rsqmax = m[10],
                 lrt = m[11], df = m[12], p = m[13])
    template <- if (nzchar(m[5]))
      .("Number in dataframe = {ndata}, Number in model = {nmodel}, Missing = {nmissing}, Excluded by landmark = {nlandmark}, Number of events = {nevents}, Concordance = {concordance}, R-squared = {rsq} (max possible = {rsqmax}), Likelihood ratio test = {lrt} (df = {df}, {p})")
    else
      .("Number in dataframe = {ndata}, Number in model = {nmodel}, Missing = {nmissing}, Number of events = {nevents}, Concordance = {concordance}, R-squared = {rsq} (max possible = {rsqmax}), Likelihood ratio test = {lrt} (df = {df}, {p})")
    # Older catalogs translate the landmark label separately.
    if (nzchar(m[5]) && grepl("Excluded by landmark", template, fixed = TRUE))
      template <- sub("Excluded by landmark", .("Excluded by landmark"), template, fixed = TRUE)
    do.call(.fmt, c(list(template), args))
  }, character(1), USE.NAMES = FALSE)
}

# Preserve the chosen increment and the original CI method. If fixed decimals
# erase a positive limit, use significant figures for the whole estimate.
.ratioInterval <- function(estimate, lower, upper, digits = 2L) {
  values <- c(estimate, lower, upper)
  small <- is.finite(values) & values > 0 & round(values, digits) == 0
  text <- if (any(small)) sprintf("%.4g", values) else sprintf("%.*f", digits, values)
  paste0(text[1], " (", text[2], "-", text[3])
}

# The rows of a table that are known before the calculation. `rows` holds one named list of label
# cells per key. `blank` starts a run: the same rows with nothing in the other cells.
.layoutLabelledRows <- function(table, rows, blank = FALSE) {
  if (length(rows) > 200L) rows <- NULL   # .run() adds them
  if (blank) .deleteTableRows(table)
  .layoutRows(table, names(rows), unname(rows))
  if (blank && length(rows)) {
    cells <- setdiff(names(table$columns), names(rows[[1]]))
    for (key in table$rowKeys)
      table$setRow(rowKey = key, values = stats::setNames(rep(list(""), length(cells)), cells))
  }
  invisible(table)
}

# A laid-out row this run has no result for keeps its labels; the footnote says why.
.footnoteUnfilled <- function(table, filled, col, note) {
  for (key in setdiff(unlist(table$rowKeys), filled))
    table$addFootnote(rowKey = key, col = col, note = note)
  invisible(table)
}

# Did the run put a value in this column? Laid-out rows alone are not a result.
.tableHasValues <- function(table, col) {
  any(vapply(table$rowKeys, function(key) {
    value <- table$getCell(rowKey = key, col = col)$value
    length(value) == 1L && !is.na(value) && nzchar(value)
  }, logical(1)))
}
