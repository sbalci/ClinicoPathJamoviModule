# Readers for the jjstatsplot results that became native tables on 2026-12-31 (review guide
# section 26). Tests assert on cell values through these, never on markup.

# One line per row, "label: cell cell", then the table's notes.
.jj_table_text <- function(table) {
  rows <- vapply(seq_len(table$rowCount), function(i) {
    cells <- vapply(table$getRow(rowNo = i), function(cell) as.character(cell$value), "")
    paste0(cells[1], ": ", paste(cells[-1][nzchar(cells[-1])], collapse = " "))
  }, "")
  paste(c(rows, .jj_notes(table)), collapse = "\n")
}

.jj_notes <- function(table)
  paste(vapply(table$notes, function(n) as.character(n$note), ""), collapse = "\n")

# Outlier Analysis (raincloud, hullplot): the count per group, NA where the group was not assessed.
.jj_outliers <- function(res) {
  df <- res$outliers$asDF
  stats::setNames(as.integer(df$outliers), as.character(df$group))
}

# Arc Diagram: the cells of one Network Statistics row, NULL when the row is absent.
.arc_row <- function(res, key) {
  table <- res$networkStats
  if (key %in% unlist(table$rowKeys)) lapply(table$getRow(rowKey = key), function(cell) cell$value)
}

# Arc Diagram: the statistics table and its interpretation as one string.
.arc_stats_text <- function(res)
  paste(.jj_table_text(res$networkStats), res$networkInterpretation$content, sep = "\n")
