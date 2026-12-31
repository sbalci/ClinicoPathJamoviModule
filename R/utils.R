# ============================================================================
# CLINICOPATH UTILITY FUNCTIONS
# ============================================================================
# This file contains shared utility functions used across the ClinicoPath module
# Functions are organized by category and should be generic and reusable

# ============================================================================
# PACKAGE DEPENDENCIES AND OPERATORS
# ============================================================================

#' @importFrom stats binomial qbeta glm predict quantile cov var
#' @importFrom utils sessionInfo tail
NULL

# Suppress R CMD CHECK notes for global variables used in NSE / auto-generated
# class references that are defined in other sub-packages or lazily.
utils::globalVariables(c(
    # NSE / ggplot2 aesthetics used inside functions
    "label",
    "lo_y",
    "type",
    "x",
    # library-audit 2026-09-16 jjstatsplot [INFO] DONE: keep shared NSE symbols module-neutral
    # Additional ggplot2 aes() columns used across shared plot helpers
    "level",
    "lower",
    "n_show",
    "or_text",
    "upper",
    "var_show",
    "y"
))

#' Run third-party code without leaking package chatter into the results
#'
#' jamovi's engine captures `message()` and `warning()` conditions raised while
#' an analysis runs and renders them in the "Analysis Notes" panel, where users
#' see them. Third-party modelling packages emit a lot of chatter that is
#' meaningless to a pathologist reading their results -- glmnet's `cox.ties`
#' migration notice, for example, appeared twelve times in a single Lasso-Cox
#' run.
#'
#' Wrap a third-party call in `.quietly()` to keep that noise out of the
#' results pane. It suppresses ALL messages (package chatter is never the user's
#' problem) but muffles only *deprecation-flavoured* warnings, matched by
#' `deprecation_pattern`. Substantive warnings -- non-convergence, NAs
#' introduced, rank deficiency -- still propagate, because those change how the
#' output should be read and must not be hidden.
#'
#' @param expr Expression to evaluate.
#' @param deprecation_pattern Regex matched against warning messages; matches are
#'   muffled. Defaults to the usual deprecation/migration vocabulary.
#' @return The value of `expr`.
#' @keywords internal
#' @examples
#' \dontrun{
#' fit <- .quietly(glmnet::cv.glmnet(x, y, family = "cox"))
#' }
.quietly <- function(expr,
                     deprecation_pattern = paste(
                         "deprecat", "defunct", "superseded", "will change from",
                         "is no longer", "renamed", "future version", "startup",
                         sep = "|")) {
    withCallingHandlers(
        suppressMessages(suppressPackageStartupMessages(expr)),
        warning = function(w) {
            if (grepl(deprecation_pattern, conditionMessage(w), ignore.case = TRUE))
                invokeRestart("muffleWarning")
        }
    )
}

#' Interpolate a translated string without risking an unbounded substitution loop
#'
#' `jmvcore::format()` re-scans the ENTIRE string from position 1 after each
#' substitution. If a substituted value contains its own placeholder -- e.g.
#' `jmvcore::format("LR ({value})", value = "x {value} y")` -- the substituter finds
#' that placeholder again, substitutes again, and never terminates. The loop runs in
#' code that does not poll R's interrupt handler, so it survives `setTimeLimit()` and
#' has to be SIGKILLed; inside jamovi it freezes the analysis engine rather than
#' raising an error.
#'
#' Two realistic ways in: a translator copies a `{placeholder}` into the msgstr of the
#' very string that placeholder belongs to, or a dataset carries a column/level named
#' literally `{n}` that is then interpolated by name.
#'
#' This wrapper is a pass-through. When no supplied value contains a brace -- the
#' overwhelming majority of calls -- it delegates untouched and the output is
#' byte-identical to calling `jmvcore::format()` directly. Only when a value actually
#' contains an opening brace are that value's braces neutralised, so a pathological input
#' degrades to slightly different text instead of hanging.
#'
#' Verified trigger conditions (R, jmvcore 2.7.x): a value containing its OWN
#' placeholder name hangs; a value containing a DIFFERENT supplied name substitutes and
#' terminates; an UNKNOWN `{name}` renders as an ellipsis; a bare `{ }` is left literal.
#'
#' @param .format_string Format string, normally wrapped in `.()`.
#' @param ... Named placeholder values.
#' @return The interpolated string.
#' @keywords internal
.fmt <- function(.format_string, ...) {
    values <- list(...)
    risky <- vapply(values, function(v) {
        v <- tryCatch(as.character(v), error = function(e) "")
        length(v) > 0L && any(grepl("{", v, fixed = TRUE), na.rm = TRUE)
    }, logical(1))

    if (any(risky)) {
        # Only the offending values are touched, and only their braces. A brace in a
        # variable name or an error message is display text, never markup, so replacing
        # it with a lookalike keeps the message readable and cannot re-enter the loop.
        values[risky] <- lapply(values[risky], function(v) {
            v <- as.character(v)
            v <- gsub("{", "(", v, fixed = TRUE)
            gsub("}", ")", v, fixed = TRUE)
        })
    }

    # jmvcore::format() does not recognise a placeholder whose name contains an
    # underscore: "{min_mean}" is left in the text as typed, with no warning. Fill those
    # here (after the brace neutralising above, so a value cannot open a new placeholder).
    for (nm in grep("_", names(values), fixed = TRUE, value = TRUE)) {
        .format_string <- gsub(paste0("{", nm, "}"), paste(as.character(values[[nm]]), collapse = ", "),
                               .format_string, fixed = TRUE)
        values[[nm]] <- NULL
    }

    do.call(jmvcore::format, c(list(.format_string), values))
}


# A translatable paste0(). The pieces of `template` (normally wrapped in .()) and the named values
# are pasted in the order the template gives them, so a translation can move a placeholder. Because
# the work is done by paste0() itself, vectors recycle, NULL and character(0) vanish and numbers
# print exactly as they did in the paste0() call this replaces; .fmt() prints "..." for a NULL.
# With the template "The median was {med} months." and med = med, the result is exactly
# paste0("The median was ", med, " months."). (No literal call is shown here: the catalogue
# extractor reads comments too.)
# Placeholder names are letters and digits. Written by tools/i18n_wrap_templates.py.
.pasteT <- function(template, ...) {
    values <- list(...)
    found <- gregexpr("\\{[A-Za-z][A-Za-z0-9_]*\\}", template)
    keys <- regmatches(template, found)[[1]]
    text <- regmatches(template, found, invert = TRUE)[[1]]
    parts <- list()
    for (i in seq_along(text)) {
        if (nzchar(text[i])) parts[[length(parts) + 1L]] <- text[i]
        if (i <= length(keys))
            parts[length(parts) + 1L] <- list(values[[substr(keys[i], 2L, nchar(keys[i]) - 1L)]])
    }
    out <- do.call(paste0, parts)
    if (length(out) == 0L) "" else out
}


#' Null-coalescing operator
#' @name null_coalescing
#' @aliases %||%
#' @param x Left-hand side value
#' @param y Right-hand side default value
#' @return `x` if it is not `NULL`, otherwise `y`.
#' @keywords internal
#' @export
# Defined locally rather than re-exported from rlang. rlang's %||% was deprecated
# once base R 4.4 gained its own, and taking it from rlang made loading this
# package depend on that one symbol still being exported: devtools::document()
# failed here with "object '%||%' is not exported by 'namespace:rlang'", which
# blocks EVERY regeneration in the module, not just this file. The operator is
# one line; owning it removes the coupling.
#
# Plain `#` comments on purpose - roxygen consumes any `#'` lines after @export
# as that tag's VALUE, which is the "@export must be only 1 line long" warning.
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Pipe operator
#' @name %>%
#' @rdname pipe
#' @param lhs A value passed into the right-hand side function.
#' @param rhs A function call to which `lhs` is supplied as the first argument.
#' @return The result of calling `rhs` with `lhs` as its first argument.
#' @keywords internal
#' @export
#' @importFrom magrittr %>%
#' @usage lhs \%>\% rhs
NULL


# ============================================================================
# BOOTSTRAP UTILITIES
# ============================================================================


# ============================================================================
# USER-SUPPLIED NAMES IN STRING OPERATIONS
# ============================================================================

#' Strip a literal prefix from a string
#'
#' A user's column or level name is not a regular expression. `Age (years)`,
#' `BMI-1`, `A+B` and `Grade 2/3` are all ordinary jamovi column names, and
#' pasting one into a pattern makes the engine read `(` as a group, `+` as a
#' quantifier and `.` as a wildcard - so the strip either fails or removes the
#' wrong text, silently corrupting a label in the results.
#'
#' `sub(paste0("^", name), "", x)` is the shape to avoid. This does the same job
#' with no regex at all.
#'
#' @param x character vector to strip from.
#' @param prefix literal prefix; elements of `x` that do not start with it are
#'   returned unchanged.
#' @return `x` with `prefix` removed from the front of each element that has it.
#' @noRd
.stripPrefix <- function(x, prefix) {
    if (length(prefix) != 1L || is.na(prefix) || !nzchar(prefix))
        return(x)
    hit <- !is.na(x) & startsWith(x, prefix)
    x[hit] <- substring(x[hit], nchar(prefix) + 1L)
    x
}

#' Empty a jmvcore Table, row names included
#'
#' jmvcore's `Table$deleteRows()` resets the row keys, the cells and the row
#' count but not the private row names, which only `addRow()` rewrites. A table
#' emptied after holding rows therefore keeps phantom names: `$asDF` fails with
#' "invalid 'row.names' length" and `fromProtoBuf()` indexes past the keys
#' (measured on jmvcore 2.7.38: rowCount 0, rowKeys 0, names 2).
#'
#' jmvcore has no public setter, so the names are reset to `character(0)`, the
#' value a newly built Table starts with. Once jmvcore clears them itself, the
#' guard never fires. If a jmvcore release renames the field, the write lands
#' nowhere and the regression test in `test-utils-delete-table-rows.R` fails.
#'
#' @param table a `jmvcore::Table`.
#' @return `table`, invisibly.
#' @noRd
.deleteTableRows <- function(table) {
    if (is.null(table) || !is.function(table$deleteRows)) return(invisible(table))
    table$deleteRows()
    if (length(table$names) > 0)
        table$.__enclos_env__$private$.rowNames <- character()
    invisible(table)
}

#' Fill a row that `.init()` scaffolded, or add it when this run has a row the options did not
#' foresee.
#'
#' A table whose row set follows from the options is scaffolded in `.init()`, so it never shows an
#' empty header that then restructures (library review guide section 6); `.run()` fills it here.
#'
#' @param table a `jmvcore::Table`.
#' @param rowKey the row key.
#' @param values a named list of cell values.
#' @return `table`, invisibly.
#' @noRd
.fillRow <- function(table, rowKey, values) {
    if (rowKey %in% table$rowKeys) table$setRow(rowKey = rowKey, values = values)
    else table$addRow(rowKey = rowKey, values = values)
    invisible(table)
}

# Rows that are known before the calculation (levels of a grouping variable, pairs of selected
# variables). `.init()` lays them out so the table does not grow under the reader, and `.run()` calls
# this again: the rows stay unless the keys differ (a level that only the values reveal).
# `labels` holds one named list of label cells per key.
.layoutRows <- function(table, keys, labels) {
    if (!identical(as.character(unlist(table$rowKeys)), as.character(unlist(keys)))) {
        .deleteTableRows(table)
        for (i in seq_along(keys))
            table$addRow(rowKey = keys[[i]], values = labels[[i]])
    }
    invisible(table)
}

# A laid-out row with nothing to report: the labels, blank cells and a footnote with the reason.
.blankRow <- function(table, rowKey, labels, col, note) {
    values <- stats::setNames(rep(list(""), length(table$columns)), names(table$columns))
    values[names(labels)] <- labels
    table$setRow(rowKey = rowKey, values = values)
    table$addFootnote(rowKey = rowKey, col = col, note = note)
    invisible(table)
}

#' Blank the missing cells of a filled row and footnote them.
#'
#' A numeric `NA` reaches jamovi as a double and is shown as "NaN"; `""` is the only blank cell
#' (`$asDF` still reads it back as `NA` in a number column). Footnotes with the same text share one
#' letter. Call after `addRow()`/`setRow()`, which clear the row's footnotes.
#'
#' @param table a `jmvcore::Table`.
#' @param rowKey the row key.
#' @param values the named list of cell values the row was filled with.
#' @param note the footnote explaining why the value is missing.
#' @return `table`, invisibly.
#' @noRd
.footnoteMissingCells <- function(table, rowKey, values, note) {
    for (col in names(values)) {
        v <- values[[col]]
        if (length(v) == 1L && !is.character(v) && is.na(v)) {
            table$setCell(rowKey = rowKey, col = col, value = "")
            table$addFootnote(rowKey = rowKey, col = col, note = note)
        }
    }
    invisible(table)
}

# "p < 0.001" or "p = 0.042". The comparison sign travels with the value, so a template can never
# read "p = < 0.001" (format.pval(eps =) returns "<0.001").
.pValueText <- function(p, digits = 3) {
    if (length(p) != 1L || !is.finite(p)) return("p not available")
    if (p < 10^-digits) sprintf("p < %s", format(10^-digits, scientific = FALSE))
    else sprintf("p = %.*f", digits, p)
}

# finalfit's metrics line prints a p that rounds to zero as "p = 0.000" and glues
# "R-squared = 0.126( Max possible = 0.999)".
.tidyFinalfitMetrics <- function(x) {
    x <- gsub("p = 0\\.000(?![0-9])", "p < 0.001", x, perl = TRUE)
    gsub("( Max possible", " (max possible", x, fixed = TRUE)
}

# Which outcome level is the positive class, and why (enhancedROC, psychopdaROC). Never taken
# from level order: only a NUMERIC 0/1 outcome defaults (1 = positive), as .defineEventIndicator()
# does. Pure - the analyses translate `status`. A blank "" is missing, like an explicit NA level
# (R path only: jamovi stores an empty cell as missing); both analyses drop those rows too.
.rocOutcomeCoding <- function(outcome, positive = NULL) {
    numeric01 <- is.numeric(outcome) && all(outcome[!is.na(outcome)] %in% c(0, 1))
    x <- droplevels(factor(if (is.factor(outcome)) outcome else factor(outcome), exclude = c(NA, "")))  # explicit NA level or "" = missing
    lv <- levels(x)
    pos <- if (length(positive) && !is.na(positive[1]) && nzchar(positive[1])) as.character(positive[1])
    status <- if (length(lv) < 2L) "single" else if (!is.null(pos)) (if (pos %in% lv) "selected" else "invalid")
              else if (numeric01) "default01" else "unset"
    if (identical(status, "default01")) pos <- "1"
    list(levels = lv, counts = as.integer(table(x)), positive = pos, status = status,  # table() follows level order; [lv] would miss a level named ""
         numeric = is.numeric(outcome), n_missing = sum(is.na(x)), values = x)
}
# A level or variable name placed in a table note or cell: jamovi parses both as HTML, so break a "<"
# that would open a tag (never htmlEscape: the client shows entities literally). setNote() also
# re-translates its text and cuts it at " [", so for notes map [] to (); cells are never translated
# (jmvcore Cell$asProtoBuf), so a cell passes note = FALSE and keeps the real name.
.rocLabel <- function(x, note = TRUE) {
    x <- as.character(x)
    if (note) x <- chartr("[]", "()", x)
    gsub("<([A-Za-z/!?])", "< \\1", x)
}
# .rocLabel() for everything an analysis displays: each item title, column title and text cell under
# `item`. Call it once from on.exit() in .run(), on self$results: labels then stay raw while the
# analysis computes and matches on them. Only for analyses that put no markup in cells or titles.
.safeResultLabels <- function(item) {
    fix <- function(x, set) if (is.character(x) && length(x) == 1L && !is.na(x)) {
        safe <- .rocLabel(x, note = FALSE)
        if (!identical(safe, x)) set(safe)
    }
    fix(item$title, item$setTitle)
    if (inherits(item, "Table")) {
        for (col in item$columns) {
            fix(col$title, col$setTitle)
            fix(col$superTitle, col$setSuperTitle)
            # Assigned, not setCell(): that would drop the cell's footnotes.
            for (cell in col$cells) fix(cell$value, function(v) cell$value <- v)
        }
    } else if (inherits(item, "Group") || inherits(item, "Array")) {
        for (child in item$items) .safeResultLabels(child)
    }
    invisible(NULL)
}
