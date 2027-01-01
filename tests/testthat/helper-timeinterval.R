# One cell of Time Interval's summaryTable: unrounded, "" when the statistic is not estimable.
.ti_cell <- function(res, row, col = if (row %in% c("n", "missing")) "count" else "value")
  res$summaryTable$getCell(rowKey = row, col = col)$value
