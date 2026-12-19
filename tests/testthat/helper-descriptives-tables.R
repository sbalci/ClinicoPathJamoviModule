# Readers for the two outputs that became native jamovi tables on 2026-12-18 (review guide
# section 26): tableone's janitor-style frequency table and crosstable's finalfit table.
# Tests assert on cell values through these, never on markup.

.dt_notes <- function(table) {
  paste(vapply(table$notes, function(n) as.character(n$note), ""), collapse = " ")
}

# tableone, janitor style: one data frame per tabulated variable, in table order. `percent` and
# `validPercent` are proportions; the missing row has no valid percent (NA).
tableone_freq <- function(results) {
  df <- results$frequencyTable$asDF
  if (nrow(df) == 0L) return(list())
  lapply(split(df[c("level", "n", "percent", "validPercent")],
               factor(df$variable, levels = unique(df$variable))),
         function(x) { rownames(x) <- NULL; x })
}

# The same table as plain text: "variable level n 40.0% 44.4%" per row, then its notes.
tableone_freq_text <- function(results) {
  table <- results$frequencyTable
  df <- table$asDF
  pc <- function(x) ifelse(is.na(x), "", sprintf("%.1f%%", 100 * x))
  rows <- if (nrow(df) > 0L)
    paste(df$variable, df$level, df$n, pc(df$percent), pc(df$validPercent))
  else character()
  paste(c(rows, .dt_notes(table)), collapse = "\n")
}

# The main output of a tableone style as text: Html/Preformatted content for t1-t3, the
# frequency table for t4.
tableone_main_text <- function(results, style) {
  if (identical(style, "t4")) return(tableone_freq_text(results))
  as.character(results[[paste0("tablestyle", substring(style, 2))]]$content)
}

# crosstable, finalfit style: the visible cells, named by column TITLE (the group columns carry
# the level names; the level/statistic column has an empty title and is named "levels" here).
crosstable_finalfit <- function(results) {
  table <- results$finalfitTable
  shown <- Filter(function(col) isTRUE(col$visible), table$columns)
  df <- table$asDF[names(shown)]
  titles <- vapply(shown, function(col) col$title, "")
  titles[names(shown) == "levels"] <- "levels"
  names(df) <- titles
  rownames(df) <- NULL
  # asDF reads an empty text cell as NA; keep it "" so `df$Variable == "x"` selects rows
  for (nm in names(df)) if (is.character(df[[nm]])) df[[nm]][is.na(df[[nm]])] <- ""
  df
}

# The same table as plain text: titles, then one line per row (p to three decimals), then notes.
crosstable_finalfit_text <- function(results) {
  df <- crosstable_finalfit(results)
  if (nrow(df) == 0L) return(.dt_notes(results$finalfitTable))
  cells <- lapply(names(df), function(nm) {
    x <- df[[nm]]
    if (is.numeric(x)) ifelse(is.na(x), "", ifelse(x < 0.001, "<0.001", sprintf("%.3f", x)))
    else ifelse(is.na(x), "", as.character(x))
  })
  paste(c(paste(names(df), collapse = " "), do.call(paste, cells),
          .dt_notes(results$finalfitTable)), collapse = "\n")
}
