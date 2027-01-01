# chisqposttest has one column per category of the column variable: "1[observed]", "2[observed]".
# One statistic of a table as a matrix, with the categories of the column variable as column names.
# `total`: keep the total row and column.
chisq_wide <- function(table, statistic, total = FALSE) {
  df <- table$asDF
  keep <- grepl(paste0("^([0-9]+|total)\\[", statistic, "\\]$"), names(df))
  if (!total) keep <- keep & grepl("^[0-9]", names(df))
  out <- as.matrix(df[keep])
  last <- vapply(table$rowKeys, function(key) grepl("total$", key), logical(1))
  dimnames(out) <- list(df$rowLevel, vapply(table$columns[names(df)[keep]], function(col) col$title, ""))
  if (total) out else out[!last, , drop = FALSE]
}

# TRUE for each cell of the residual table that carries the significance mark.
chisq_marked <- function(table) {
  cols <- table$columns[grepl("^[0-9]+\\[residual\\]$", names(table$columns))]
  unname(vapply(cols, function(col) vapply(col$cells, function(cell) "*" %in% cell$symbols, logical(1)),
                logical(table$rowCount)))
}
