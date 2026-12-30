# Helpers for the agreement test files.

# Run the analysis class directly. `outputs` names jamovi Output options
# (consensusVar, loaOutput) to switch on. Passing them to agreementOptions$new() or
# to the agreement() wrapper is silently DROPPED - OptionOutput$value reads
# isTRUE(private$.value$value) - so a test that passes consensusVar = TRUE that way
# is testing the OFF state. Same shape as run_survivalcont_jamovi().
agreement_run <- function(data, ..., outputs = character()) {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package)))
        stop("Cannot determine package under test", call. = FALSE)
    ns <- asNamespace(package)
    options <- get("agreementOptions", ns, inherits = FALSE)$new(...)
    for (nm in outputs) {
        opt <- options$option(nm)   # an R6 reference, so this sets it on `options`
        opt$value <- list(value = TRUE, synced = FALSE)
    }
    analysis <- get("agreementClass", ns, inherits = FALSE)$new(options = options, data = data)
    suppressWarnings(suppressMessages(analysis$run()))
    analysis
}

# The note TEXTS on a jmvcore Table, keyed by note key.
agreement_notes <- function(table) {
    vapply(table$notes, function(n) n$note, character(1))
}

# A result item by name, at the top or inside a section Group (the headings became Groups,
# library-audit 2026-10-23 meddecide [LOW]). Works on any analysis's results.
agreement_item <- function(results, name) {
    hit <- results$items[[name]]
    if (!is.null(hit)) return(hit)
    for (group in results$items)
        if (inherits(group, "Group") && !is.null(group$items[[name]])) return(group$items[[name]])
    NULL
}

# The WARNING notice a failed optional sub-analysis raises for `table` ("" when there is none).
# They used to be an "error" footnote on the empty table (library-audit 2026-10-23 meddecide [LOW]).
agreement_subanalysis_notice <- function(table) {
    notice <- table$analysis$results$items[[paste0("agreement_", table$name)]]
    if (is.null(notice) || !isTRUE(notice$visible)) "" else notice$content
}

# A row that could not be computed stays, blank (library-audit 2026-12-29 meddecide [MEDIUM]): TRUE when
# every cell of row `key` but those in `filled` is "" (never NA, which jamovi shows as "." or "NaN").
agreement_blank_row <- function(table, key, filled) {
    cols <- setdiff(agreement_column_names(table), filled)
    length(cols) > 0 && all(vapply(cols, function(col)
        identical(table$getCell(rowKey = key, col)$value, ""), logical(1)))
}

# The names of every declared column, hidden ones included (asDF drops hidden
# columns, so a "column is gone" check against asDF passes vacuously).
agreement_column_names <- function(table) {
    vapply(table$columns, function(col) col$name, character(1))
}

# An error that looks like jmvcore's .checkpoint() restart signal.
agreement_restart_error <- function() {
    structure(class = c("error", "condition"),
              list(message = "restart", call = NULL, code = "restart"))
}
