# Tables lay out their known rows before the run (2026-12-31), so "nothing was estimated" is a table
# whose labelled rows hold no number. Passes on a table without rows as well. The first column and
# `labels` name the row.
expect_no_values <- function(table, info = NULL,
                             labels = c("time", "Levels", "levels", "level", "cutpoint_number")) {
  type <- vapply(table$columns, function(column) column$type, "")[-1L]
  type <- type[!names(type) %in% labels]
  # a table that prints its estimates as text has no number column
  if (any(type %in% c("number", "integer"))) type <- type[type %in% c("number", "integer")]
  stopifnot(length(type) > 0L)
  cells <- unlist(lapply(as.list(table$asDF)[names(type)], as.character))
  testthat::expect_true(all(is.na(cells) | cells == ""),
                        info = paste(c(info, "values found:", utils::head(stats::na.omit(cells))), collapse = " "))
}
