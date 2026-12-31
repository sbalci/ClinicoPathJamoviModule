#' @title Variable Tree
#'
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom DiagrammeRsvg export_svg
#' @importFrom labelled set_variable_labels var_label
#' @importFrom janitor clean_names
#' @importFrom vtree vtree
#'
#' @return An \code{R6} class generator object for the \code{vartreeClass} backend; used internally by the jamovi analysis wrapper and not called directly.
# Enhanced implementation supporting current CRAN vtree version 5.7.0
# Consolidates functionality from legacy versions with modern vtree features

vartreeClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "vartreeClass",
    inherit = vartreeBase,
    public = list(
        #' @description Validate the R selection before loading columns.
        #' @param noThrow Whether initialization errors are stored in the results.
        init = function(noThrow = FALSE) {
            if (identical(self$status, "none"))
                private$.data <- .descriptivesInput(private$.data, self$options)
            .descriptivesWithWeights(private, super$init(noThrow))
        },
        #' @description Expand dataset weights only for the current run.
        #' @param noThrow Whether execution errors are stored in the results.
        run = function(noThrow = FALSE) {
            .descriptivesWithWeights(private, super$run(noThrow), self$options)
        }
    ),
    private = list(

        # Escape all character options, drop list payloads, and drop undeclared
        # option names when rendering the jamovi R syntax pane (Category G1).
        .sourcifyOption = function(option) {
            if (identical(option$name, "data"))
                return("data = data")
            if (!option$name %in% names(formals(vartree)))
                return("")
            value <- option$value
            if (is.list(value))
                return("")
            if (is.character(value)) {
                if (identical(value, option$default) || length(value) == 0L || anyNA(value))
                    return("")
                if (length(value) == 1L)
                    return(paste0(option$name, " = ", encodeString(value, quote = '"')))
                return(paste0(
                    option$name, " = c(",
                    paste(encodeString(value, quote = '"'), collapse = ", "),
                    ")"
                ))
            }
            super$.sourcifyOption(option)
        },

        # Internal sentinels used to keep genuine missing values (NA) distinct from
        # a literal observed category named "NA" (e.g. "Not Applicable").
        .REAL_NA_KEY = "\001NA",
        .LITERAL_NA_SENTINEL = "__VT_LITERAL_NA__",

        # Notice collection helpers using a single Preformatted (plain-text) output
        # item so notice content stays plain text with no HTML injection surface. ====
        .noticeList = list(),
        .checking = FALSE,   # TRUE while .run() validates: a refused run must not show its warnings

        # Titles/contents arrive .()-wrapped from the call sites in .run(); the
        # severity prefixes are translated in .renderNotices().
        .addNotice = function(type, title, content) {
            private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                type = type,
                title = title,
                content = content
            )
            if (!private$.checking) private$.renderNotices()
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        # Show the collected notices and clear the previous cohort, once a run is
        # accepted or when no variable is chosen.
        .startRun = function() {
            private$.checking <- FALSE
            private$.renderNotices()
            self$results$text1$setContent(" ")
            .deleteTableRows(self$results$text2)
            self$results$reportSentence$setContent("")
            self$results$interpretation$setContent(" ")
        },

        # Normalize factors carrying an explicit NA level (e.g. from addNA() or
        # factor(..., exclude = NULL)) so is.na() and jmvcore::naOmit() detect
        # genuine missing rows properly.
        .stripExplicitNA = function(x) {
            if (is.factor(x) && any(is.na(levels(x)))) {
                lv <- levels(x)
                return(factor(as.character(x), levels = lv[!is.na(lv)], ordered = is.ordered(x)))
            }
            x
        },

        # Encode a vector to character keys where real NA uses .REAL_NA_KEY and
        # any literal string "NA" remains "NA".
        .encodeKeyCol = function(x) {
            out <- as.character(x)
            out[is.na(x)] <- private$.REAL_NA_KEY
            out
        },

        # Protect clinical labels from vtree:::convertToHTML()'s markdown parser
        # (*italic*, **bold**, ^sup^, ~sub~, %%color text%%) using 1-char PUA
        # sentinels so splitlines() widths stay exact, then restore them on the
        # DOT diagram right before Graphviz SVG layout.
        .protectVtreeMarkup = function(x) {
            if (is.null(x) || length(x) == 0L) return(x)
            x <- gsub("~", "\uE001", x, fixed = TRUE)
            x <- gsub("*", "\uE002", x, fixed = TRUE)
            x <- gsub("^", "\uE003", x, fixed = TRUE)
            x <- gsub("%%", "\uE004", x, fixed = TRUE)
            x
        },

        .restoreVtreeMarkup = function(x) {
            if (is.null(x) || length(x) == 0L) return(x)
            x <- gsub("\uE001", "~", x, fixed = TRUE)
            x <- gsub("\uE002", "*", x, fixed = TRUE)
            x <- gsub("\uE003", "^", x, fixed = TRUE)
            x <- gsub("\uE004", "%%", x, fixed = TRUE)
            x
        },

        # Normalize only values whose squared deviations risk overflowing or
        # underflowing. Center first for large values close to one another.
        .summarySD = function(x) {
            if (length(x) < 2L) return(NA_real_)
            ordinary <- stats::sd(x)
            if (is.finite(ordinary) && ordinary > sqrt(.Machine$double.xmin))
                return(ordinary)
            centered <- x - mean(x)
            if (!all(is.finite(centered))) centered <- x
            scale <- max(abs(centered))
            if (scale == 0) return(0)
            result <- stats::sd(centered / scale) * scale
            if (!is.finite(result))
                jmvcore::reject(.("The standard deviation is too large to display. Rescale the summary variable and try again."))
            result
        },

        # Format a continuous summary statistic with scale-aware or fixed precision,
        # avoiding vtree:::around()'s 1-significant-digit truncation at >= 1e12 and
        # 0.0 collapse on sub-1 clinical biomarkers (e.g. hs-Troponin, even with
        # high acute outliers elsewhere in the dataset).
        .formatSummaryNum = function(val, digits_mode = "auto", col_scale = 1) {
            if (is.null(val) || length(val) == 0L) return("NA")
            if (is.nan(val)) return("NaN")
            if (is.na(val)) return("NA")
            if (!is.finite(val)) return(as.character(val))

            ax <- abs(val)
            if (identical(digits_mode, "auto")) {
                if (ax >= 1e9 || (ax > 0 && ax < 1e-3)) {
                    res <- formatC(val, digits = 3L, format = "g")
                } else if ((ax > 0 && ax < 1) || (is.finite(col_scale) && col_scale > 0 && col_scale < 1)) {
                    res <- formatC(val, digits = 3L, format = "f")
                } else {
                    res <- formatC(val, digits = 1L, format = "f")
                }
            } else {
                d <- suppressWarnings(as.integer(digits_mode))
                if (length(d) != 1L || is.na(d) || d < 0L) d <- 1L
                if (ax >= 1e9) {
                    res <- formatC(val, digits = max(3L, d + 1L), format = "g")
                } else {
                    res <- formatC(val, digits = d, format = "f")
                }
            }
            if (grepl("^-0(\\.0+)?$", res)) {
                res <- substring(res, 2L)
            }
            res
        },

        # Format a percentage value with exact pctdigits (0..2).
        .formatPct = function(num, den, pctdigits = 0L) {
            if (den <= 0) return("")
            res <- formatC(100 * num / den, digits = pctdigits, format = "f")
            if (grepl("^-0(\\.0+)?$", res)) res <- substring(res, 2L)
            res
        },

        # Compute display label for a cleaned column name.
        .varLabel = function(all_labels, nm) {
            lab <- if (nm %in% names(all_labels)) unname(all_labels[[nm]]) else NULL
            if (is.null(lab) || is.na(lab) || !nzchar(lab)) nm else as.character(lab)
        },

        # .labelData ----
        # Prepare data by cleaning names and setting original labels.
        .labelData = function() {
            mydata <- self$data
            original_names <- names(mydata)
            # Clean variable names.
            mydata <- janitor::clean_names(mydata)
            # Normalize any explicit NA factor levels before downstream naOmit/validation.
            for (nm in names(mydata)) {
                mydata[[nm]] <- private$.stripExplicitNA(mydata[[nm]])
            }
            # Create a mapping of cleaned names to original names.
            corrected_labels <- stats::setNames(original_names, names(mydata))
            # Apply the labels.
            mydata <- labelled::set_variable_labels(.data = mydata, .labels = corrected_labels)
            # Store all_labels as a named character vector (not a list).
            all_labels <- vapply(labelled::var_label(mydata), function(x) {
                if (is.null(x) || length(x) == 0L || is.na(x)) "" else as.character(x)[1]
            }, character(1))

            # A lookup miss returns character(0), not NULL. Collapse misses to NULL.
            orNull <- function(x) if (length(x) == 0) NULL else x

            # Match the user-specified variables
            myvars <- self$options$vars
            myvars <- names(all_labels)[match(myvars, all_labels)]

            # Handle optional variables
            percvar <- NULL
            if (!is.null(self$options$percvar)) {
                percvar <- orNull(names(all_labels)[all_labels == self$options$percvar])
            }

            summaryvar <- NULL
            if (!is.null(self$options$summaryvar)) {
                summaryvar <- orNull(names(all_labels)[all_labels == self$options$summaryvar])
            }

            prunebelow <- NULL
            if (!is.null(self$options$prunebelow)) {
                prunebelow <- orNull(names(all_labels)[all_labels == self$options$prunebelow])
            }

            follow <- NULL
            if (!is.null(self$options$follow)) {
                follow <- orNull(names(all_labels)[all_labels == self$options$follow])
            }

            return(list(
                "mydata" = mydata,
                "myvars" = myvars,
                "percvar" = percvar,
                "summaryvar" = summaryvar,
                "prunebelow" = prunebelow,
                "follow" = follow,
                "all_labels" = all_labels
            ))
        },

        # Compute Pattern Table directly from mydata so surviving counts and labels
        # always match, single-variable tables keep their variable header, user columns
        # named "n"/"pct" keep their categories, space-containing levels never collide,
        # and summaries work cleanly alongside small-node pruning.
        .buildPatternTable = function(data, vars, all_labels, pctdigits = 0L,
                                      threshold = NULL, vp = TRUE,
                                      perc_active = FALSE, percvar = NULL,
                                      perc_level = NULL, perc_label = NULL,
                                      summaryvar = NULL, summary_label = NULL,
                                      summarystat = "meansd", digits_mode = "auto",
                                      col_scale = 1,
                                      lbl_mean = "mean", lbl_sd = "SD",
                                      lbl_median = "median", lbl_iqr = "IQR",
                                      literal_na = "NA", na_label = "NA") {
            if (nrow(data) == 0L || length(vars) == 0L) {
                return(data.frame())
            }

            encoded_cols <- lapply(vars, function(v) private$.encodeKeyCol(data[[v]]))
            row_keys <- do.call(paste, c(encoded_cols, sep = "\037"))
            groups <- split(seq_len(nrow(data)), row_keys)

            n_groups <- length(groups)
            counts <- vapply(groups, length, integer(1))
            is_1var_real_na <- if (length(vars) == 1L) {
                vapply(groups, function(idx) is.na(data[[vars[1]]][idx[1]]), logical(1))
            } else {
                rep(FALSE, n_groups)
            }

            # Denominator matches vtree's pattern/sequence SVG rules:
            # 1-variable with vp=TRUE excludes real NA from denominator;
            # >=2 variables or vp=FALSE uses full N.
            use_valid_1var <- (length(vars) == 1L) && isTRUE(vp) && any(is_1var_real_na)
            denom <- if (use_valid_1var) sum(counts[!is_1var_real_na]) else nrow(data)

            pcts <- vapply(seq_len(n_groups), function(i) {
                if (use_valid_1var && is_1var_real_na[i]) return(NA_real_)
                if (denom <= 0) return(NA_real_)
                round(100 * counts[i] / denom, digits = pctdigits)
            }, numeric(1))

            # Extract exact variable values (a genuine NA carries the missing-value label).
            var_mat <- matrix("", nrow = n_groups, ncol = length(vars))
            for (j in seq_along(vars)) {
                col_vec <- data[[vars[j]]]
                var_mat[, j] <- vapply(groups, function(idx) {
                    v <- as.character(col_vec[idx[1]])
                    if (is.na(v)) na_label else if (v == "NA") literal_na else v
                }, character(1))
            }

            # Filter by prunesmaller if set (matching SVG survival exactly).
            keep <- rep(TRUE, n_groups)
            if (!is.null(threshold) && is.finite(threshold) && threshold > 0) {
                keep <- counts >= threshold | (is_1var_real_na & isTRUE(vp))
            }
            if (!any(keep)) {
                cols <- list(integer(0), numeric(0))
                col_names <- c("n", "pct")
                for (j in seq_along(vars)) {
                    cols[[length(cols) + 1L]] <- character(0)
                    col_names <- c(col_names, private$.varLabel(all_labels, vars[j]))
                }
                return(structure(
                    cols,
                    names = col_names,
                    class = "data.frame",
                    row.names = integer(0)
                ))
            }

            groups <- groups[keep]
            counts <- counts[keep]
            pcts <- pcts[keep]
            var_mat <- var_mat[keep, , drop = FALSE]

            # Sort descending by count, breaking ties deterministically by label tuple.
            tie_key <- apply(var_mat, 1L, paste, collapse = "\037")
            ord <- order(-counts, tie_key)
            groups <- groups[ord]
            counts <- counts[ord]
            pcts <- pcts[ord]
            var_mat <- var_mat[ord, , drop = FALSE]

            cols <- list(as.integer(counts), as.numeric(pcts))
            col_names <- c("n", "pct")
            for (j in seq_along(vars)) {
                cols[[length(cols) + 1L]] <- var_mat[, j]
                col_names <- c(col_names, private$.varLabel(all_labels, vars[j]))
            }

            if (isTRUE(perc_active) && !is.null(percvar)) {
                perc_vals <- vapply(groups, function(idx) {
                    v <- data[[percvar]][idx]
                    mv <- sum(is.na(v))
                    den <- length(v) - mv
                    k <- sum(as.character(v) == perc_level, na.rm = TRUE)
                    if (den <= 0L) {
                        if (mv > 0L) paste0("mv=", mv) else "NA"
                    } else {
                        p_str <- private$.formatPct(k, den, pctdigits)
                        paste0(k, " (", p_str, "%)", if (mv > 0L) paste0(" mv=", mv) else "")
                    }
                }, character(1))
                cols[[length(cols) + 1L]] <- perc_vals
                col_names <- c(col_names, paste0(perc_label, "=", perc_level))
            }

            if (!is.null(summaryvar)) {
                sum_vals <- vapply(groups, function(idx) {
                    w <- data[[summaryvar]][idx]
                    w_fin <- w[is.finite(w)]
                    grp_scale <- if (length(w_fin) > 0L) max(abs(w_fin)) else col_scale
                    mv <- sum(!is.finite(w))
                    mv_sfx <- if (mv > 0L) paste0(" mv=", mv) else ""
                    if (identical(summarystat, "medianiqr")) {
                        med_v <- if (length(w_fin) > 0L) stats::median(w_fin) else NA_real_
                        q25_v <- if (length(w_fin) > 0L) unname(stats::quantile(w_fin, 0.25, names = FALSE)) else NA_real_
                        q75_v <- if (length(w_fin) > 0L) unname(stats::quantile(w_fin, 0.75, names = FALSE)) else NA_real_
                        paste0(
                            lbl_median, "=", private$.formatSummaryNum(med_v, digits_mode, grp_scale), mv_sfx,
                            ", ", lbl_iqr, "=",
                            private$.formatSummaryNum(q25_v, digits_mode, grp_scale), ", ",
                            private$.formatSummaryNum(q75_v, digits_mode, grp_scale), mv_sfx
                        )
                    } else {
                        m_v <- if (length(w_fin) > 0L) mean(w_fin) else NA_real_
                        s_v <- private$.summarySD(w_fin)
                        # An SD needs two observations; print the mean alone below that.
                        paste0(
                            lbl_mean, "=", private$.formatSummaryNum(m_v, digits_mode, grp_scale), mv_sfx,
                            if (length(w_fin) > 1L) paste0(
                                ", ", lbl_sd, "=", private$.formatSummaryNum(s_v, digits_mode, grp_scale), mv_sfx)
                        )
                    }
                }, character(1))
                cols[[length(cols) + 1L]] <- sum_vals
                col_names <- c(col_names, summary_label)
            }

            structure(
                cols,
                names = col_names,
                class = "data.frame",
                row.names = .set_row_names(length(counts))
            )
        },

        # Populate native jmvcore Table for Pattern Table without HTML double-escaping
        # and matching N/Percent columns strictly by position (ci == 1 / 2) so user
        # variables named "n" or "pct" keep their text type and true categories.
        .populatePatternTable = function(ptable_df, pctdigits = 0L) {
            tbl <- self$results$text2
            .deleteTableRows(tbl)
            if (!is.data.frame(ptable_df) || ncol(ptable_df) == 0L)
                return(invisible(NULL))

            orig_names <- names(ptable_df)
            col_keys <- make.names(orig_names, unique = TRUE)
            existing <- names(tbl$columns)

            for (cn in setdiff(existing, col_keys)) {
                tbl$getColumn(cn)$setVisible(FALSE)
            }

            pct_fmt <- paste0("dp:", as.integer(pctdigits))

            for (ci in seq_along(col_keys)) {
                ck <- col_keys[ci]
                raw_name <- orig_names[ci]
                is_count_col <- (ci == 1L && identical(raw_name, "n"))
                is_pct_col <- (ci == 2L && identical(raw_name, "pct"))
                col_type <- if (is_count_col) "integer" else if (is_pct_col) "number" else "text"
                col_title <- if (is_count_col) {
                    .("N")
                } else if (is_pct_col) {
                    .("Percent")
                } else {
                    .descriptivesCellText(gsub("\r\n|\n|\r", " ", raw_name))
                }
                if (ck %in% existing) {
                    col_obj <- tbl$getColumn(ck)
                    if (is_pct_col && !identical(col_obj$format, pct_fmt)) {
                        tbl$addColumn(name = ck, title = col_title, type = col_type, format = pct_fmt)
                    } else {
                        col_obj$setTitle(col_title)
                        col_obj$setVisible(TRUE)
                    }
                } else if (is_pct_col) {
                    tbl$addColumn(name = ck, title = col_title, type = col_type, format = pct_fmt)
                } else {
                    tbl$addColumn(name = ck, title = col_title, type = col_type)
                }
            }

            for (ri in seq_len(nrow(ptable_df))) {
                vals <- list()
                for (ci in seq_along(col_keys)) {
                    ck <- col_keys[ci]
                    raw_name <- orig_names[ci]
                    v <- ptable_df[[ci]][ri]
                    if (ci == 1L && identical(raw_name, "n")) {
                        vals[[ck]] <- if (is.null(v) || length(v) == 0L || is.na(v)) "" else as.integer(v)
                    } else if (ci == 2L && identical(raw_name, "pct")) {
                        vals[[ck]] <- if (is.null(v) || length(v) == 0L || is.na(v) || !is.finite(v)) "" else as.numeric(v)
                    } else {
                        vals[[ck]] <- if (is.null(v) || length(v) == 0L || is.na(v)) "NA" else
                            .descriptivesCellText(v)
                    }
                }
                tbl$addRow(rowKey = as.character(ri), values = vals)
            }
            invisible(NULL)
        },

        # The guide shown until a variable is chosen.
        .showWelcome = function() {
            todo <- paste0(
                "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border-radius: 5px; color: inherit;'>",
                "<h3 style='color: inherit; margin-top: 0;'>", .("Welcome to Variable Tree Analysis"), "</h3>",
                "<p>", .("This tool creates hierarchical visualizations of categorical variables to identify subgroups and clinical patterns."), "</p>",

                "<h4 style='color: inherit;'>", .("Quick Start Guide:"), "</h4>",
                "<ol>",
                "<li><b>", .("Select Variables:"), "</b> ", .("Choose 2-4 categorical variables (diagnosis, treatment, stage, etc.)"), "</li>",
                "<li><b>", .("Optional Summaries:"), "</b> ", .("Add a continuous variable for statistical summaries (mean/SD or median/IQR)"), "</li>",
                "<li><b>", .("Choose Style:"), "</b> ", .("Default (colorful), Clean (white nodes), or Minimal (one flat tone per level)"), "</li>",
                "<li><b>", .("Enable Interpretation:"), "</b> ", .("Get an automatic plain-language description of what the tree shows"), "</li>",
                "</ol>",

                "<h4 style='color: inherit;'>", .("Typical Uses:"), "</h4>",
                "<ul>",
                "<li>", .("How cases are distributed across combinations of risk factors"), "</li>",
                "<li>", .("How often each treatment-and-response combination occurs"), "</li>",
                "<li>", .("Which combinations of candidate prognostic factors are well represented, and which are near-empty"), "</li>",
                "<li>", .("Checking data completeness and coding before modeling"), "</li>",
                "</ul>",

                "<p><b>", .("Tip:"), "</b> ", .("Start with 2-3 most important variables. You can always add more complexity later."), "</p>",
                "</div>"
            )
            self$results$todo$setContent(todo)
            self$results$todo$setVisible(TRUE)
            self$results$text1$setVisible(FALSE)
            # Their visible: bindings read options only, so they would show empty and titled.
            self$results$reportSentence$setVisible(FALSE)
            self$results$interpretation$setVisible(FALSE)
        },

        # Refuse a selection the tree cannot use. Returns TRUE when the reference-level
        # percentage is drawn (variable, level and the Percentages option are all set).
        .checkSelectedVariables = function(full_data, myvars, percvar, perc_level, summaryvar, prunebelow, follow) {
            # Validate requested tree variables exist
            if (!is.null(myvars)) {
                for (i in seq_along(self$options$vars)) {
                    v_clean <- myvars[i]
                    if (is.na(v_clean) || !v_clean %in% names(full_data)) {
                        jmvcore::reject(.fmt(.("Variable '{name}' not found in dataset. Please verify variable selection."),
                                 name = self$options$vars[i]))
                    }
                }
                if (anyDuplicated(myvars) > 0L) {
                    dup_vars <- unique(self$options$vars[duplicated(myvars)])
                    private$.addNotice("WARNING", .("Duplicate Variables Selected"), .fmt(
                        .("Selected more than once in Variables: {variables}. Each repeated variable splits into an identical branch beneath itself."),
                        variables = paste(dup_vars, collapse = ", ")))
                }
            }

            # Validate percvar and decide BEFORE column selection / naOmit whether it is
            # actually active, so an inactive percvar (pct=FALSE or unset percvarLevel)
            # never causes jmvcore::naOmit() to silently drop cases.
            perc_active <- FALSE
            if (!is.null(self$options$percvar)) {
                if (is.null(percvar) || !percvar %in% names(full_data)) {
                    jmvcore::reject(.('Percentage variable not found in dataset. Please verify your variable selection.'))
                }
                avail_perc_levels <- levels(as.factor(full_data[[percvar]]))
                if (!is.null(perc_level)) {
                    if (!as.character(perc_level) %in% avail_perc_levels) {
                        jmvcore::reject(.fmt(
                            .("Selected percentage level '{level}' not present in percentage variable. Available levels: {available}"),
                            level = as.character(perc_level),
                            available = paste(avail_perc_levels, collapse = ", ")))
                    }
                    if (isTRUE(self$options$pct)) {
                        perc_active <- TRUE
                    } else {
                        private$.addNotice('WARNING', .('Reference-Level Percentage Not Shown'), .fmt(
                            .("A reference variable ('{variable}') and level ('{level}') are selected, but the 'Percentages' option is switched off, so no percentage for that level is drawn in any node. Tick 'Percentages' to display it."),
                            variable = self$options$percvar, level = as.character(perc_level)))
                    }
                } else {
                    private$.addNotice('WARNING', .('Reference Level Not Selected'), .fmt(
                        .("'{variable}' is selected as the reference variable, but no level is chosen, so no reference-level percentage is drawn. Pick a level from: {available}."),
                        variable = self$options$percvar,
                        available = paste(avail_perc_levels, collapse = ", ")))
                }
            }

            # Validate summaryvar before selecting columns
            if (!is.null(self$options$summaryvar)) {
                if (is.null(summaryvar) || !summaryvar %in% names(full_data)) {
                    jmvcore::reject(.('Summary variable not found in dataset. Please verify your variable selection.'))
                }
                if (!is.numeric(full_data[[summaryvar]])) {
                    jmvcore::reject(.fmt(
                        .("Summary variable '{variable}' must be numeric (got {cls}). Select a continuous numeric variable for statistical summaries."),
                        variable = self$options$summaryvar,
                        cls = paste(class(full_data[[summaryvar]]), collapse = "/")))
                }
            }

            # Validate prunebelow / follow existence against full_data (they are NOT
            # added to columns_to_select so missingness in an outside variable never
            # drops rows under excl=TRUE).
            if (!is.null(self$options$prunebelow) && (is.null(prunebelow) || !prunebelow %in% names(full_data))) {
                jmvcore::reject(.('Prune below variable not found in dataset. Please verify your variable selection.'))
            }
            if (!is.null(self$options$follow) && (is.null(follow) || !follow %in% names(full_data))) {
                jmvcore::reject(.('Follow variable not found in dataset. Please verify your variable selection.'))
            }
            perc_active
        },

        # Display and mode options, with a usable value for each one an R caller left malformed.
        .readTreeOptions = function() {
            horizontal <- isTRUE(self$options$horizontal)
            sline <- isTRUE(self$options$sline)
            raw_title <- self$options$mytitle
            mytitle <- if (is.character(raw_title) && length(raw_title) == 1L && !is.na(raw_title)) raw_title else ""

            use_pattern <- isTRUE(self$options$pattern)
            use_sequence <- isTRUE(self$options$sequence)
            if (use_pattern && use_sequence) {
                private$.addNotice('WARNING', .('Both Pattern and Sequence Mode Selected'),
                    .('Both Pattern tree and Sequence tree were enabled simultaneously. Pattern mode takes precedence; switch off one mode to avoid ambiguity.'))
                use_sequence <- FALSE
            }
            pattern_mode <- use_pattern || use_sequence

            pctdigits <- suppressWarnings(as.integer(self$options$pctdigits))
            if (length(pctdigits) != 1L || is.na(pctdigits)) pctdigits <- 0L
            pctdigits <- max(0L, min(2L, pctdigits))

            summarystat <- self$options$summarystat
            if (is.null(summarystat) || !summarystat %in% c("meansd", "medianiqr")) {
                summarystat <- "meansd"
            }
            cdigits_mode <- self$options$cdigits
            if (is.null(cdigits_mode) || !as.character(cdigits_mode) %in% c("auto", "0", "1", "2", "3", "4")) {
                cdigits_mode <- "auto"
            } else {
                cdigits_mode <- as.character(cdigits_mode)
            }

            style <- self$options$style
            if (!is.character(style) || length(style) != 1L || !style %in% c("default", "clean", "minimal")) {
                style <- "default"
            }
            palette_opt <- self$options$palette
            if (!is.character(palette_opt) || length(palette_opt) != 1L || !palette_opt %in% c("default", "colorblind")) {
                palette_opt <- "default"
            }
            summarylocation <- self$options$summarylocation
            if (!is.character(summarylocation) || length(summarylocation) != 1L || !summarylocation %in% c("allnodes", "leafonly")) {
                summarylocation <- "leafonly"
            }

            # Handle small-node pruning option
            xprunesmaller <- NULL
            useprunesmaller <- isTRUE(self$options$useprunesmaller)
            if (useprunesmaller) {
                xprunesmaller <- suppressWarnings(as.integer(ceiling(self$options$prunesmaller)))
                if (length(xprunesmaller) != 1L || is.na(xprunesmaller) || xprunesmaller < 2L) {
                    xprunesmaller <- NULL
                    private$.addNotice('WARNING', .('Small-Node Pruning Not Applied'),
                        .("The 'Prune counts <' threshold has to be a whole number of 2 or more before it can hide anything, because every displayed node holds at least one case. The current setting removed no branches."))
                }
            }

            list(
                horizontal = horizontal, sline = sline, mytitle = mytitle,
                use_pattern = use_pattern, use_sequence = use_sequence, pattern_mode = pattern_mode,
                pctdigits = pctdigits, summarystat = summarystat, cdigits_mode = cdigits_mode,
                style = style, palette = palette_opt, summarylocation = summarylocation,
                prune_threshold = xprunesmaller   # NULL: nothing is hidden for its size
            )
        },

        # The vtree() arguments that style the figure.
        .treeColors = function(style, palette_opt, n_vars, pattern_mode) {
            xsplitspaces <- FALSE
            xfillcolor <- NULL
            xfillnodes <- TRUE
            xNAfillcolor <- "white"
            xrootfillcolor <- "#EFF3FF"
            # In pattern/sequence mode, vtree prepends a synthetic "pattern"/"sequence"
            # layer, so xpalette needs n_vars + 1 entries to avoid falling back
            # to vtree's default Greens on the final variable.
            xpalette <- if (identical(palette_opt, "colorblind")) {
                rep_len(c(2L, 4L, 5L, 9L), n_vars + as.integer(pattern_mode))
            } else {
                NULL
            }
            xgradient <- TRUE
            xrevgradient <- FALSE
            xsinglecolor <- 2
            xcolorvarlabels <- TRUE
            xshowroot <- TRUE
            xplain <- FALSE

            if (style == "clean") {
                xNAfillcolor <- "#FFFFFF"
                xrootfillcolor <- "#FFFFFF"
                xfillcolor <- "#FFFFFF"
                xcolorvarlabels <- FALSE
            } else if (style == "minimal") {
                # Respect user's sline setting rather than silently overriding it.
                xplain <- TRUE
                xNAfillcolor <- "#FFFFFF"
                xrootfillcolor <- "#FFFFFF"
                xcolorvarlabels <- FALSE
            }

            list(
                splitspaces = xsplitspaces,
                fillcolor = xfillcolor,
                fillnodes = xfillnodes,
                NAfillcolor = xNAfillcolor,
                rootfillcolor = xrootfillcolor,
                palette = xpalette,
                gradient = xgradient,
                revgradient = xrevgradient,
                singlecolor = xsinglecolor,
                colorvarlabels = xcolorvarlabels,
                plain = xplain,
                showroot = xshowroot
            )
        },

        # Missing value exclusion (on active columns only).
        .excludeIncompleteCases = function(mydata, myvars, percvar, perc_active, summaryvar) {
            original_n <- nrow(mydata)
            excl <- isTRUE(self$options$excl)
            excluded_n <- 0L

            if (excl) {
                before_n <- nrow(mydata)
                if (perc_active && !percvar %in% myvars && anyNA(mydata[[percvar]])) {
                    private$.addNotice("INFO", .("Reference variable and case exclusion"), .fmt(
                        .("With percentages enabled, missing values in the reference variable '{name}' exclude cases from the entire tree and pattern table. Turning off percentages can change the analyzed sample."),
                        name = self$options$percvar))
                }
                # Cases complete on every other active column that go only because
                # the continuous summary variable is missing. A summary variable that
                # is also a tree variable is excluded as a tree variable, not here.
                if (!is.null(summaryvar) && !summaryvar %in% myvars) {
                    n_summary_only <- sum(is.na(mydata[[summaryvar]]) & stats::complete.cases(
                        mydata[, setdiff(names(mydata), summaryvar), drop = FALSE]))
                    if (n_summary_only > 0L) {
                        summary_excl_tpl <- if (n_summary_only == 1L) {
                            .("Missing-value exclusion also requires a recorded value of the summary variable '{name}': 1 case with every other selected variable recorded was removed from the entire tree and pattern table for that reason alone. Clear the summary variable or turn off missing-value exclusion to keep it.")
                        } else {
                            .("Missing-value exclusion also requires a recorded value of the summary variable '{name}': {k} cases with every other selected variable recorded were removed from the entire tree and pattern table for that reason alone. Clear the summary variable or turn off missing-value exclusion to keep them.")
                        }
                        private$.addNotice("WARNING", .("Summary variable and case exclusion"), .fmt(
                            summary_excl_tpl, name = self$options$summaryvar, k = n_summary_only))
                    }
                }
                mydata <- jmvcore::naOmit(mydata)
                excluded_n <- as.integer(before_n - nrow(mydata))

                if (excluded_n > 0L) {
                    excluded_pct <- round(100 * excluded_n / original_n, 1)
                    private$.addNotice('STRONG_WARNING', .('Case Exclusion'), .fmt(
                        if (excluded_n == 1L) {
                            .('Case exclusion: 1 case ({pct}%) excluded due to missing values. Original N={original}, Final N={final}. Tree counts and percentages reflect complete cases only. Consider implications for generalizability.')
                        } else {
                            .('Case exclusion: {excluded} cases ({pct}%) excluded due to missing values. Original N={original}, Final N={final}. Tree counts and percentages reflect complete cases only. Consider implications for generalizability.')
                        },
                        excluded = excluded_n, pct = excluded_pct, original = original_n, final = nrow(mydata)))
                }
            }

            if (nrow(mydata) == 0L) {
                jmvcore::reject(.('All cases were removed by missing-value exclusion. No complete observations remain for the selected variables. Disable missing-value exclusion (NA) or check your data.'))
            }

            if (nrow(mydata) < 50L) {
                private$.addNotice('WARNING', .('Small Sample Size'), .fmt(
                    .('Only {n} cases are available. Each additional variable splits those cases further, so the subgroups at the bottom of the tree will hold very few cases and their percentages move substantially with a single observation. N>=50 is a common rule of thumb for describing subgroups stably. Consider using fewer variables or collapsing levels so each node keeps a usable count.'),
                    n = nrow(mydata)))
            }

            list(data = mydata, original_n = original_n, excluded_n = excluded_n)
        },

        # Empty category names cannot serve as environment keys or visible
        # node labels. Preserve their rows and keep them distinct from NA.
        .nameBlankCategories = function(mydata, myvars1, percvar, perc_active, perc_level) {
            split_labels <- unique(unlist(lapply(mydata[myvars1], function(x) {
                if (is.factor(x)) levels(x) else as.character(x)
            }), use.names = FALSE))
            if ("" %in% split_labels) {
                labels <- c(split_labels, .("(Blank)"))
                blank <- make.unique(labels, sep = " ")[length(labels)]
                for (nm in unique(myvars1)) {
                    col <- mydata[[nm]]
                    if (is.factor(col)) {
                        levels(col)[levels(col) == ""] <- blank
                    } else if (is.character(col)) {
                        col[!is.na(col) & col == ""] <- blank
                    }
                    mydata[[nm]] <- col
                }
                if (perc_active && percvar %in% myvars1 && identical(perc_level, ""))
                    perc_level <- blank
                private$.addNotice("INFO", .("Blank Category Labels"), .fmt(
                    .("Empty text labels are shown as '{label}' and counted as a separate category. Missing values follow the missing-value exclusion setting."),
                    label = blank))
            }
            list(data = mydata, perc_level = perc_level)
        },

        # Complexity & observed combinations (distinguishing real NA from literal "NA"), and
        # the labels that stand for a missing value and for a recorded category called NA.
        .countCombinations = function(mydata, myvars1, excl, all_labels) {
            encoded_all <- lapply(myvars1, function(v) private$.encodeKeyCol(mydata[[v]]))
            observed_levels <- lapply(encoded_all, unique)
            var_level_counts <- stats::setNames(lengths(observed_levels), myvars1)
            max_combinations <- prod(as.numeric(var_level_counts))

            # vtree calls missing nodes NA. Disambiguate an observed "NA" category
            # when both occur, or when exclusion is on (a node called NA then reads as
            # missing cases that survived), leaving the raw levels intact for filters and rates.
            used_labels <- unique(unlist(observed_levels, use.names = FALSE))
            literal_na <- "NA"
            if ("NA" %in% used_labels && (excl || private$.REAL_NA_KEY %in% used_labels)) {
                candidates <- c(used_labels, .("NA (category)"))
                literal_na <- make.unique(candidates, sep = " ")[length(candidates)]
            }
            # Missing nodes, Pattern Table cells and notices say "Missing". vtree's own
            # word is NA, which in a pathology dataset also reads as "not applicable".
            # A recorded category with that name keeps vtree's NA.
            na_label <- if (.("Missing") %in% used_labels) "NA" else .("Missing")
            combo_counts <- table(do.call(paste, c(encoded_all, sep = "\037")))
            observed_combinations <- length(combo_counts)

            if (max_combinations > 500) {
                level_tmpl <- .("{name} (levels: {n})")
                var_summary <- paste(vapply(seq_along(myvars1), function(i)
                    .fmt(level_tmpl,
                         name = private$.varLabel(all_labels, myvars1[i]),
                         n = var_level_counts[[i]]),
                    character(1)), collapse = ", ")
                private$.addNotice('WARNING', .('Large Tree Complexity'), .fmt(
                    .('The selected variables allow up to {possible} subgroup combinations ({variables}); {observed} of them contain at least one case. A tree this wide is hard to read on screen and to print. Consider: (1) using fewer variables, (2) collapsing variable levels, or (3) using the pruning options to focus on the larger branches.'),
                    possible = base::format(max_combinations, big.mark = ",", scientific = FALSE),
                    variables = var_summary, observed = observed_combinations))
            }

            wide_vars <- myvars1[var_level_counts > 12L]
            if (length(wide_vars) > 0L) {
                wide_labels <- vapply(wide_vars, function(v) private$.varLabel(all_labels, v), character(1))
                wide_msg <- if (length(wide_vars) > 1L)
                    .("These variables have more than 12 levels ({levels}), so the tree fans out into that many branches at that split and every branch below it holds only a few cases. Consider collapsing rare levels into an 'Other' category, or using the pruning options.")
                else
                    .("This variable has more than 12 levels ({levels}), so the tree fans out into that many branches at that split and every branch below it holds only a few cases. Consider collapsing rare levels into an 'Other' category, or using the pruning options.")
                private$.addNotice('WARNING', .('Variable With Many Levels'), .fmt(wide_msg,
                    levels = paste(sprintf("'%s': %d", wide_labels, var_level_counts[wide_vars]), collapse = ", ")))
            }

            list(
                used_labels = used_labels,
                literal_na = literal_na,
                na_label = na_label,
                observed = observed_combinations
            )
        },

        # Resolve and validate prunebelow / follow options.
        .pruneFollowRules = function(mydata, full_data, myvars1, prunebelow, follow, all_labels) {
            xprunebelow <- private$.buildConditionalOption(
                prunebelow, self$options$pruneLevel1, self$options$pruneLevel2)
            xfollow <- private$.buildConditionalOption(
                follow, self$options$followLevel1, self$options$followLevel2)

            if (!is.null(self$options$prunebelow) && is.null(xprunebelow)) {
                private$.addNotice('WARNING', .('Prune-Below Level Not Selected'), .fmt(
                    .("'{name}' is selected as the prune-below variable, but no level is chosen, so no branch is pruned. Pick Level 1 (and optionally Level 2) from: {levels}."),
                    name = self$options$prunebelow,
                    levels = paste(levels(as.factor(full_data[[prunebelow]])), collapse = ", ")))
            }
            if (!is.null(self$options$follow) && is.null(xfollow)) {
                private$.addNotice('WARNING', .('Follow-Below Level Not Selected'), .fmt(
                    .("'{name}' is selected as the follow-below variable, but no level is chosen, so the tree is drawn in full below every level. Pick Level 1 (and optionally Level 2) from: {levels}."),
                    name = self$options$follow,
                    levels = paste(levels(as.factor(full_data[[follow]])), collapse = ", ")))
            }

            # Validate that selected prune/follow levels actually exist in their variables
            if (!is.null(xprunebelow)) {
                avail_p <- levels(as.factor(full_data[[prunebelow]]))
                bad_p <- setdiff(xprunebelow[[1]], avail_p)
                if (length(bad_p) > 0L) {
                    private$.addNotice('WARNING', .('Invalid Prune-Below Level'), .fmt(
                        if (length(bad_p) == 1L) {
                            .("Prune-below level '{bad}' not found in '{name}'. Available levels: {levels}.")
                        } else {
                            .("Prune-below levels '{bad}' not found in '{name}'. Available levels: {levels}.")
                        },
                        bad = paste(bad_p, collapse = ", "),
                        name = self$options$prunebelow,
                        levels = paste(avail_p, collapse = ", ")))
                    valid_p <- intersect(xprunebelow[[1]], avail_p)
                    xprunebelow <- if (length(valid_p) > 0L) stats::setNames(list(valid_p), prunebelow) else NULL
                }
            }
            if (!is.null(xfollow)) {
                avail_f <- levels(as.factor(full_data[[follow]]))
                bad_f <- setdiff(xfollow[[1]], avail_f)
                if (length(bad_f) > 0L) {
                    private$.addNotice('WARNING', .('Invalid Follow-Below Level'), .fmt(
                        if (length(bad_f) == 1L) {
                            .("Follow-below level '{bad}' not found in '{name}'. Available levels: {levels}.")
                        } else {
                            .("Follow-below levels '{bad}' not found in '{name}'. Available levels: {levels}.")
                        },
                        bad = paste(bad_f, collapse = ", "),
                        name = self$options$follow,
                        levels = paste(avail_f, collapse = ", ")))
                    valid_f <- intersect(xfollow[[1]], avail_f)
                    xfollow <- if (length(valid_f) > 0L) stats::setNames(list(valid_f), follow) else NULL
                }
            }

            # Warn if prune/follow variable is not in vars, or is the final variable
            prune_follow_vars <- unique(c(names(xprunebelow), names(xfollow)))
            for (nm in prune_follow_vars) {
                nm_label <- private$.varLabel(all_labels, nm)
                if (!nm %in% myvars1) {
                    private$.addNotice('WARNING', .('Prune / Follow Variable Not in the Tree'), .fmt(
                        .("'{name}' is selected as a prune-below or follow-below variable, but it is not one of the tree variables, so it has no effect on the figure. Add it to Variables, or clear the setting."),
                        name = nm_label))
                } else if (match(nm, myvars1) == length(myvars1)) {
                    private$.addNotice('WARNING', .('Prune / Follow Below Last Variable Has No Effect'), .fmt(
                        .("'{name}' is the last variable in the tree, so there are no branches below it to prune or follow. Move it earlier in Variables or clear the setting."),
                        name = nm_label))
                }
            }

            # Effective prune/follow specs that genuinely stop at least one non-final layer
            # (using .encodeKeyCol so genuine NA is never confused with literal string "NA").
            eff_prunebelow <- NULL
            if (!is.null(xprunebelow) && names(xprunebelow)[1] %in% myvars1) {
                pos <- match(names(xprunebelow)[1], myvars1)
                if (pos < length(myvars1)) {
                    obs_vals <- unique(private$.encodeKeyCol(mydata[[names(xprunebelow)[1]]]))
                    if (any(xprunebelow[[1]] %in% obs_vals)) eff_prunebelow <- xprunebelow
                }
            }
            eff_follow <- NULL
            if (!is.null(xfollow) && names(xfollow)[1] %in% myvars1) {
                pos <- match(names(xfollow)[1], myvars1)
                if (pos < length(myvars1)) {
                    obs_vals <- unique(private$.encodeKeyCol(mydata[[names(xfollow)[1]]]))
                    # Truncates only if at least one observed value (including real NA) is NOT in follow levels
                    if (any(!obs_vals %in% xfollow[[1]])) eff_follow <- xfollow
                }
            }

            list(
                prunebelow = xprunebelow,
                follow = xfollow,
                eff_prunebelow = eff_prunebelow,
                eff_follow = eff_follow
            )
        },

        # Largest finite summary value, for auto decimal precision; discloses non-finite ones.
        .summaryScale = function(mydata, summaryvar, summary_label) {
            col_scale <- 1
            if (!is.null(summaryvar)) {
                sv_vals <- mydata[[summaryvar]]
                n_nonfin <- sum(is.infinite(sv_vals) | is.nan(sv_vals))
                if (n_nonfin > 0L) {
                    private$.addNotice("WARNING", .("Non-Finite Summary Values"), .fmt(
                        if (n_nonfin == 1L) {
                            .("'{variable}' contains 1 non-finite value (Inf, -Inf, or NaN), which was excluded from continuous summaries.")
                        } else {
                            .("'{variable}' contains {n} non-finite values (Inf, -Inf, or NaN), which were excluded from continuous summaries.")
                        },
                        variable = summary_label, n = n_nonfin))
                }
                sv_fin <- sv_vals[is.finite(sv_vals)]
                if (length(sv_fin) > 0L) col_scale <- max(abs(sv_fin))
            }
            col_scale
        },

        # Small-subgroup warnings based on actual displayed nodes & finite summary counts.
        .noteSmallSummaries = function(metrics, summary_label, summarystat) {
            has_summary <- !metrics$all_hidden && !is.na(metrics$min_summary_n)
            missing_summary <- !metrics$all_hidden && isTRUE(metrics$empty_summary)
            if (missing_summary) {
                private$.addNotice("WARNING", .("Unavailable Continuous Summaries"), .fmt(
                    .("At least one displayed node has no finite values for '{variable}'. Its summary is unavailable. The node count still includes those rows."),
                    variable = summary_label))
            }
            small_summary_nodes <- has_summary && metrics$min_summary_n < 3L
            if (small_summary_nodes) {
                if (identical(summarystat, "medianiqr")) {
                    private$.addNotice('WARNING', .('Median and IQR Shown for Very Small Subgroups'), .fmt(
                        .("At least one displayed subgroup has a non-missing count of only {n} for '{variable}', and Median and IQR (Q1, Q3) are printed there in the same form as for large nodes. For a single case the quartiles collapse to that one value, and a summary over two cases carries very low precision. Summaries describe only the non-missing values of '{variable}' within each node. Read the node count and mv=N next to each summary before using it."),
                        n = metrics$min_summary_n, variable = summary_label))
                } else {
                    private$.addNotice('WARNING', .('Mean Shown for Very Small Subgroups'), .fmt(
                        .("The smallest number of finite values used to calculate a mean for '{variable}' is {n}. A mean based on one or two observations is sensitive to individual values. SD is omitted when only one observation is available."),
                        n = metrics$min_summary_n, variable = summary_label))
                }
            }
            list(drawn = has_summary, missing = missing_summary, small = small_summary_nodes)
        },

        # Very small denominators, and which denominator each percentage uses.
        .notePercentages = function(metrics, ptable_active, pattern_mode, perc_active, pctdigits, n_vars, n_cases) {
            shows_tree_pct <- isTRUE(self$options$pct)
            shows_ptable_pct <- ptable_active
            min_pct_n_eff <- if (shows_tree_pct || shows_ptable_pct) metrics$min_shown_pct_n else 0L

            if ((shows_tree_pct || shows_ptable_pct) && min_pct_n_eff > 0L && min_pct_n_eff < 5L) {
                private$.addNotice('WARNING', .('Percentages Shown for Very Small Subgroups'), .fmt(
                    .('The smallest subgroup with a percentage in this output has a case count of {n}. A percentage based on a count that small moves by a large amount with a single observation, and it is printed in the same form as a percentage from a large node. Read the count beside each percentage.'),
                    n = min_pct_n_eff))
            }

            # Accurate denominator explanation for tree and/or Pattern Table percentages
            if (shows_tree_pct) {
                if (pattern_mode && n_vars >= 2L) {
                    denom_note <- .fmt(
                        .("In multi-variable pattern/sequence mode, the first split and the Pattern Table use the total sample size (N={n}), including combinations with missing values. Child nodes use their parent as the denominator and can show 100% when all its cases follow the same path. Decimal places used for percentages: {d}."),
                        n = n_cases, d = pctdigits)
                } else if (isTRUE(self$options$vp)) {
                    denom_note <- .fmt(
                        .("Node percentages use the count in the node directly above as the denominator (the root node at the first split). 'Valid percentages' is ON, so cases with a missing value on the splitting variable are left out of that denominator and appear in a separate missing-value node with no percentage. Decimal places used for percentages: {d}."),
                        d = pctdigits)
                } else {
                    denom_note <- .fmt(
                        .("Node percentages use the count in the node directly above as the denominator (the root node at the first split). 'Valid percentages' is OFF, so cases with a missing value on the splitting variable are counted in that denominator and the missing-value node carries its own percentage. Decimal places used for percentages: {d}."),
                        d = pctdigits)
                }
                if (isTRUE(perc_active)) {
                    denom_note <- paste(denom_note,
                        .("The reference-level percentage printed inside each node uses a different denominator: that node's count of cases with a non-missing value on the reference variable. 'mv=N' beside it reports how many cases were left out."),
                        sep = "\n")
                }
                private$.addNotice('INFO', .('How the Percentages Are Calculated'), denom_note)
            } else if (shows_ptable_pct) {
                if (n_vars == 1L && isTRUE(self$options$vp)) {
                    pt_denom_note <- .fmt(
                        .("Pattern Table percentages use the non-missing case count as the denominator because 'Valid percentages' is ON (missing rows appear without a percentage). Decimal places used for percentages: {d}."),
                        d = pctdigits)
                } else {
                    pt_denom_note <- .fmt(
                        .("Pattern Table percentages use the total sample size (N={n}) as the denominator across all observed combinations (including missing-value combinations). Decimal places used for percentages: {d}."),
                        n = n_cases, d = pctdigits)
                }
                private$.addNotice('INFO', .('How the Percentages Are Calculated'), pt_denom_note)
            }
        },

        # Steps 0 and 1 of .buildVtreeInput().
        .renameReservedColumns = function(mydata, vars, percvar, perc_active, summaryvar, prunebelow, follow, pattern_mode) {
            vtree_data <- mydata
            vtree_vars <- vars
            vtree_perc_col <- NULL
            if (isTRUE(perc_active) && !is.null(percvar)) {
                raw_perc_nm <- make.unique(c(names(vtree_data), "vt_perc_raw"))[ncol(vtree_data) + 1L]
                vtree_data[[raw_perc_nm]] <- mydata[[percvar]]
                vtree_perc_col <- raw_perc_nm
            }
            vtree_sum_col <- summaryvar
            vtree_prunebelow <- prunebelow
            vtree_follow <- follow

            # (1) Protect unique reserved column names in pattern_mode
            if (pattern_mode) {
                for (vn in unique(vtree_vars)) {
                    if (vn %in% c("pattern", "sequence")) {
                        safe_nm <- make.unique(c(names(vtree_data), paste0("vt_col_", vn)))[ncol(vtree_data) + 1L]
                        names(vtree_data)[names(vtree_data) == vn] <- safe_nm
                        vtree_vars[vtree_vars == vn] <- safe_nm
                        if (identical(vtree_sum_col, vn)) vtree_sum_col <- safe_nm
                        if (!is.null(vtree_prunebelow) && identical(names(vtree_prunebelow)[1], vn)) {
                            names(vtree_prunebelow) <- safe_nm
                        }
                        if (!is.null(vtree_follow) && identical(names(vtree_follow)[1], vn)) {
                            names(vtree_follow) <- safe_nm
                        }
                    }
                }
            }

            list(data = vtree_data, vars = vtree_vars, perc_col = vtree_perc_col, sum_col = vtree_sum_col,
                 prunebelow = vtree_prunebelow, follow = vtree_follow)
        },

        # Step 2 of .buildVtreeInput().
        .labelMissingNodes = function(vtree_data, vtree_vars, vtree_prunebelow, vtree_follow, used_labels, literal_na, na_label) {
            xlabelnode <- list()
            # (2) Protect literal string level "NA" in any tree variable
            lit_sent <- private$.LITERAL_NA_SENTINEL
            while (any(grepl(lit_sent, used_labels, fixed = TRUE)))
                lit_sent <- paste0(lit_sent, "_")
            any_lit_na <- FALSE
            for (vn in unique(vtree_vars)) {
                col_v <- vtree_data[[vn]]
                if (is.factor(col_v)) {
                    lv <- levels(col_v)
                    if ("NA" %in% lv) {
                        any_lit_na <- TRUE
                        lv[lv == "NA"] <- lit_sent
                        levels(vtree_data[[vn]]) <- lv
                        xlabelnode[[vn]] <- stats::setNames(lit_sent, literal_na)
                    }
                } else if (is.character(col_v) && any(!is.na(col_v) & col_v == "NA")) {
                    any_lit_na <- TRUE
                    col_v[!is.na(col_v) & col_v == "NA"] <- lit_sent
                    vtree_data[[vn]] <- col_v
                    xlabelnode[[vn]] <- stats::setNames(lit_sent, literal_na)
                }
                if (!is.null(vtree_prunebelow[[vn]])) {
                    vtree_prunebelow[[vn]][vtree_prunebelow[[vn]] == "NA"] <- lit_sent
                }
                if (!is.null(vtree_follow[[vn]])) {
                    vtree_follow[[vn]][vtree_follow[[vn]] == "NA"] <- lit_sent
                }
            }

            # (2b) Name the missing-value node of each variable (a label only: counts,
            #      percentages and fill colour of the node are unchanged).
            if (!identical(na_label, "NA")) {
                for (vn in unique(vtree_vars)) {
                    if (anyNA(vtree_data[[vn]]))
                        xlabelnode[[vn]] <- c(xlabelnode[[vn]], stats::setNames("NA", na_label))
                }
            }

            list(data = vtree_data, prunebelow = vtree_prunebelow, follow = vtree_follow,
                 labelnode = xlabelnode, lit_sent = lit_sent, any_lit_na = any_lit_na)
        },

        # Step 3 of .buildVtreeInput().
        .separatePatternNames = function(vtree_data, vtree_vars, vtree_prunebelow, vtree_follow) {
            # (3) Guard against space-concatenation collisions in pattern_mode
            if (length(vtree_vars) >= 2L) {
                sp_keys <- do.call(paste, c(lapply(vtree_vars, function(vn) {
                    x <- vtree_data[[vn]]
                    ifelse(is.na(x), "NA", as.character(x))
                }), sep = " "))
                ex_keys <- do.call(paste, c(lapply(vtree_vars, function(vn) {
                    private$.encodeKeyCol(vtree_data[[vn]])
                }), sep = "\037"))
                if (length(unique(sp_keys)) < length(unique(ex_keys))) {
                    for (vn in unique(vtree_vars)) {
                        col_v <- vtree_data[[vn]]
                        if (is.factor(col_v)) {
                            levels(vtree_data[[vn]]) <- gsub(" ", "\u00A0", levels(col_v), fixed = TRUE)
                        } else if (is.character(col_v)) {
                            vtree_data[[vn]] <- gsub(" ", "\u00A0", col_v, fixed = TRUE)
                        }
                        if (!is.null(vtree_prunebelow[[vn]])) {
                            vtree_prunebelow[[vn]] <- gsub(" ", "\u00A0", vtree_prunebelow[[vn]], fixed = TRUE)
                        }
                        if (!is.null(vtree_follow[[vn]])) {
                            vtree_follow[[vn]] <- gsub(" ", "\u00A0", vtree_follow[[vn]], fixed = TRUE)
                        }
                    }
                }
            }
            list(data = vtree_data, prunebelow = vtree_prunebelow, follow = vtree_follow)
        },

        # Step 4 of .buildVtreeInput().
        .protectTreeText = function(vtree_data, vtree_vars, vtree_prunebelow, vtree_follow) {
            # (4) Protect ~, *, ^, %% in tree levels, prune/follow specs, and title
            for (vn in unique(vtree_vars)) {
                col_v <- vtree_data[[vn]]
                if (is.factor(col_v)) {
                    levels(vtree_data[[vn]]) <- private$.protectVtreeMarkup(levels(col_v))
                } else if (is.character(col_v)) {
                    idx_ok <- !is.na(col_v)
                    col_v[idx_ok] <- private$.protectVtreeMarkup(col_v[idx_ok])
                    vtree_data[[vn]] <- col_v
                }
                if (!is.null(vtree_prunebelow[[vn]])) {
                    vtree_prunebelow[[vn]] <- private$.protectVtreeMarkup(vtree_prunebelow[[vn]])
                }
                if (!is.null(vtree_follow[[vn]])) {
                    vtree_follow[[vn]] <- private$.protectVtreeMarkup(vtree_follow[[vn]])
                }
            }
            list(data = vtree_data, prunebelow = vtree_prunebelow, follow = vtree_follow)
        },

        # The protected title, never equal to the text of a node.
        .rootTitle = function(mytitle, vtree_data, vtree_vars, pattern_mode) {
            protected_title <- private$.protectVtreeMarkup(mytitle)
            # vtree names the root entry by the title and places each node's extra text
            # with match(label, names(counts)), which finds the root first. A title equal
            # to a node value (a level, a pattern string, "NA") would take that node's
            # summary, so make it differ by a zero-width space the figure does not show.
            if (length(protected_title) == 1L && !is.na(protected_title) && nzchar(protected_title)) {
                node_vals <- unlist(lapply(unique(vtree_vars), function(vn) {
                    x <- as.character(vtree_data[[vn]])
                    unique(ifelse(is.na(x), "NA", x))
                }), use.names = FALSE)
                if (pattern_mode) {
                    node_vals <- c(node_vals, unique(do.call(paste, c(lapply(vtree_vars, function(vn) {
                        x <- as.character(vtree_data[[vn]])
                        ifelse(is.na(x), "NA", x)
                    }), sep = " "))))
                }
                if (protected_title %in% c(node_vals, "NA"))
                    protected_title <- paste0(protected_title, "\u200B")
            }
            protected_title
        },

        # The synthetic "pattern"/"sequence" layer prints vtree's own combination
        # strings. Show the missing-value label and the literal "NA" category there
        # as everywhere else. Built per variable, so a level that merely contains
        # the letters NA is never touched.
        .patternLayerLabels = function(vtree_data, vtree_vars, lit_sent, literal_na, na_label) {
            pat_cols <- lapply(vtree_vars, function(vn) as.character(vtree_data[[vn]]))
            pat_raw <- do.call(paste, c(lapply(pat_cols, function(x)
                ifelse(is.na(x), "NA", x)), sep = " "))
            pat_shown <- do.call(paste, c(lapply(pat_cols, function(x)
                ifelse(is.na(x), na_label, gsub(lit_sent, literal_na, x, fixed = TRUE))), sep = " "))
            changed <- !duplicated(pat_raw) & pat_raw != pat_shown
            if (any(changed)) stats::setNames(pat_raw[changed], pat_shown[changed]) else NULL
        },

        # Prepare vtree_data safely:
        #  0) Keep an untouched shadow copy of percvar (vt_perc_raw) so in-place
        #     sentinel, NBSP, or markup mutations on vars never alter percvar matching.
        #  1) Rename unique user columns named "pattern"/"sequence" in pattern_mode so
        #     vtree's z$pattern <- PATTERN never overwrites user data.
        #  2) Recode literal "NA" string levels to .LITERAL_NA_SENTINEL and restore
        #     their display label via labelnode so vtree does not treat them as missing.
        #  3) Prevent space-concatenation collisions in pattern_mode via NBSP.
        #  4) Protect ~, *, ^, %% from vtree:::convertToHTML() markup stripping and
        #     restore them on the DOT diagram right before Graphviz SVG layout.
        .buildVtreeInput = function(mydata, vars, percvar, perc_active, summaryvar, rules, combos, all_labels, opt) {
            pattern_mode <- opt$pattern_mode
            vt <- private$.renameReservedColumns(mydata, vars, percvar, perc_active, summaryvar,
                                                 rules$prunebelow, rules$follow, pattern_mode)

            # Build named character vector labelvar mapped to unique vt$vars
            uniq_idx <- !duplicated(vt$vars)
            xlabelvar <- stats::setNames(
                vapply(vars[uniq_idx], function(v) {
                    private$.protectVtreeMarkup(private$.varLabel(all_labels, v))
                }, character(1)),
                vt$vars[uniq_idx]
            )
            # vtree adds a layer named "pattern" / "sequence" (a user column of that name was
            # renamed above); label it so its heading is not that internal English word.
            if (pattern_mode)
                xlabelvar[[if (opt$use_pattern) "pattern" else "sequence"]] <-
                    if (opt$use_pattern) .("Pattern") else .("Sequence")

            named <- private$.labelMissingNodes(vt$data, vt$vars, vt$prunebelow, vt$follow,
                                                combos$used_labels, combos$literal_na, combos$na_label)
            xlabelnode <- named$labelnode
            step <- named[c("data", "prunebelow", "follow")]
            if (pattern_mode)
                step <- private$.separatePatternNames(step$data, vt$vars, step$prunebelow, step$follow)
            step <- private$.protectTreeText(step$data, vt$vars, step$prunebelow, step$follow)
            title <- private$.rootTitle(opt$mytitle, step$data, vt$vars, pattern_mode)

            if (pattern_mode && (named$any_lit_na || !identical(combos$na_label, "NA")))
                xlabelnode[[if (opt$use_pattern) "pattern" else "sequence"]] <- private$.patternLayerLabels(
                    step$data, vt$vars, named$lit_sent, combos$literal_na, combos$na_label)

            list(data = step$data, vars = vt$vars, perc_col = vt$perc_col, sum_col = vt$sum_col,
                 prunebelow = step$prunebelow, follow = step$follow,
                 labelvar = xlabelvar, labelnode = xlabelnode, title = title)
        },

        # What .nodeText() needs to know; vtree hands it on as `args`.
        .nodeTextArgs = function(vt, perc_active, perc_level, perc_var_label, has_summary, summary_label, col_scale, opt) {
            list(
                perc_active = isTRUE(perc_active),
                perc_col = vt$perc_col,
                perc_level = if (isTRUE(perc_active)) as.character(perc_level) else NULL,
                perc_level_disp = if (isTRUE(perc_active)) private$.protectVtreeMarkup(as.character(perc_level)) else NULL,
                perc_label = private$.protectVtreeMarkup(perc_var_label),
                pctdigits = opt$pctdigits,
                sum_active = has_summary,
                sum_col = vt$sum_col,
                sum_label = private$.protectVtreeMarkup(summary_label),
                summarystat = opt$summarystat,
                summarylocation = opt$summarylocation,
                digits_mode = opt$cdigits_mode,
                col_scale = col_scale,
                pattern_mode = opt$pattern_mode,
                prunebelow = vt$prunebelow,
                follow = vt$follow,
                prune_threshold = opt$prune_threshold,
                vp = isTRUE(self$options$vp),
                next_var = stats::setNames(as.list(c(vt$vars[-1L], NA_character_)), vt$vars),
                summary_sd = private$.summarySD,
                fmt_num = private$.formatSummaryNum,
                fmt_pct = private$.formatPct,
                lbl_mean = private$.protectVtreeMarkup(.("mean")),
                lbl_sd = private$.protectVtreeMarkup(.("SD")),
                lbl_median = private$.protectVtreeMarkup(.("median")),
                lbl_iqr = private$.protectVtreeMarkup(.("IQR"))
            )
        },

        # Text vtree adds to one node when percvar or summaryvar is active.
        # This replaces vtree::parseSummary (avoiding underscore/space zeroing,
        # @/# wildcard crashes, leafonly disappearance in pattern mode, pruned-leaf
        # summary omission, and 1-sig-fig truncation on >=1e12 values).
        .nodeText = function(u, varname, value, args) {
            parts <- character(0)
            if (isTRUE(args$perc_active) && !is.null(args$perc_col)) {
                v <- u[[args$perc_col]]
                mv <- sum(is.na(v))
                den <- length(v) - mv
                k <- sum(as.character(v) == args$perc_level, na.rm = TRUE)
                if (den <= 0L) {
                    npct_str <- if (mv > 0L) paste0("mv=", mv) else "NA"
                } else {
                    p_str <- args$fmt_pct(k, den, args$pctdigits)
                    npct_str <- paste0(k, " (", p_str, "%)", if (mv > 0L) paste0(" mv=", mv) else "")
                }
                parts <- c(parts, paste0("\n\n", args$perc_label, "=", args$perc_level_disp, ": ", npct_str))
            }
            if (isTRUE(args$sum_active) && !is.null(args$sum_col)) {
                show_here <- FALSE
                if (identical(args$summarylocation, "allnodes")) {
                    show_here <- TRUE
                } else if (isTRUE(args$pattern_mode)) {
                    show_here <- !isTRUE(args$root)
                } else {
                    is_p_stop <- !is.na(value) && !is.null(args$prunebelow[[varname]]) &&
                        (as.character(value) %in% args$prunebelow[[varname]])
                    is_f_stop <- !is.null(args$follow[[varname]]) &&
                        (is.na(value) || !(as.character(value) %in% args$follow[[varname]]))
                    # A node whose children are all hidden by 'Prune counts <' is drawn
                    # as a terminal node, so it carries the leaf summary too.
                    nv <- args$next_var[[varname]]
                    is_all_pruned <- !is.null(args$prune_threshold) &&
                        !is.null(nv) && !is.na(nv) && !is.null(u[[nv]]) && {
                            ch <- u[[nv]]
                            n_na <- sum(is.na(ch))
                            ch_n <- table(as.character(ch[!is.na(ch)]))
                            all(ch_n < args$prune_threshold) &&
                                (n_na == 0L || (!isTRUE(args$vp) && n_na < args$prune_threshold))
                        }
                    show_here <- !isTRUE(args$root) &&
                        (isTRUE(args$leaf) || is_p_stop || is_f_stop || is_all_pruned)
                }
                if (show_here) {
                    w <- u[[args$sum_col]]
                    w_fin <- w[is.finite(w)]
                    node_scale <- if (length(w_fin) > 0L) max(abs(w_fin)) else args$col_scale
                    mv <- sum(!is.finite(w))
                    mv_sfx <- if (mv > 0L) paste0(" mv=", mv) else ""
                    if (identical(args$summarystat, "medianiqr")) {
                        med_v <- if (length(w_fin) > 0L) stats::median(w_fin) else NA_real_
                        q25_v <- if (length(w_fin) > 0L) unname(stats::quantile(w_fin, 0.25, names = FALSE)) else NA_real_
                        q75_v <- if (length(w_fin) > 0L) unname(stats::quantile(w_fin, 0.75, names = FALSE)) else NA_real_
                        parts <- c(parts, paste0(
                            "\n\n", args$sum_label, "\n",
                            args$lbl_median, "=", args$fmt_num(med_v, args$digits_mode, node_scale), mv_sfx, "\n",
                            args$lbl_iqr, "=",
                            args$fmt_num(q25_v, args$digits_mode, node_scale), ", ",
                            args$fmt_num(q75_v, args$digits_mode, node_scale), mv_sfx
                        ))
                    } else {
                        m_v <- if (length(w_fin) > 0L) mean(w_fin) else NA_real_
                        s_v <- args$summary_sd(w_fin)
                        parts <- c(parts, paste0(
                            "\n\n", args$sum_label, "\n",
                            args$lbl_mean, "=", args$fmt_num(m_v, args$digits_mode, node_scale), mv_sfx,
                            if (length(w_fin) > 1L) paste0(
                                "\n", args$lbl_sd, "=", args$fmt_num(s_v, args$digits_mode, node_scale), mv_sfx)
                        ))
                    }
                }
            }
            if (length(parts) == 0L) "" else paste0(paste(parts, collapse = ""), "\n")
        },

        # Run vtree() and put back the text it had to be protected from.
        .drawVtree = function(vtree_args) {
            # vtree serializes numeric graph attributes in DOT, whose syntax
            # requires decimal points regardless of the user's display locale.
            old_decimal <- options(OutDec = ".")
            on.exit(options(old_decimal), add = TRUE)
            results <- private$.quietVtree(
                vtree_args,
                onError = function(e) {
                    reason <- conditionMessage(e)
                    # vtree's own text names its maxNodes argument, which the panel does not offer.
                    if (grepl("Too many nodes", reason, fixed = TRUE))
                        jmvcore::reject(.("The variable tree would have more than 1000 nodes, which is more than can be drawn. Select fewer variables or variables with fewer levels, or hide small branches with 'Prune counts <' or the prune / follow options."))
                    jmvcore::reject(.fmt(
                        .("The variable tree could not be generated: {reason}. Try selecting fewer variables, or adjusting the pruning / follow options."),
                        reason = sub("[.[:space:]]+$", "", reason)))
                })

            # Restore literal ~, *, ^, %% characters in the DOT source right before SVG layout
            if (!is.null(results$x) && is.character(results$x$diagram)) {
                results$x$diagram <- private$.restoreVtreeMarkup(results$x$diagram)
                # With counts off vtree still writes the ", " that separates a label
                # from its count: "a,  (67%)", and "NA, " where nothing follows.
                if (!isTRUE(self$options$showcount)) {
                    results$x$diagram <- gsub(",  (", " (", results$x$diagram, fixed = TRUE)
                    results$x$diagram <- gsub(", (<BR/>|>)", "\\1", results$x$diagram)
                    # vtree still prints the root count but drops its separator on one
                    # line: title "Cohort" and N = 150 read "Cohort150". Put ", " back.
                    if (vtree_args$sameline)
                        results$x$diagram <- gsub(
                            paste0("(Node_1\\[label=<[^>]*?[^,> ])(", nrow(vtree_args$z), ")>"),
                            "\\1, \\2>", results$x$diagram)
                }
            }
            results
        },

        # Pruning disclosure notice.
        .noteHiddenBranches = function(pruned, threshold, pattern_mode, n_vars, all_hidden) {
            if (!is.null(pruned) && pruned$nodes > 0L) {
                shown <- pruned$labels
                if (length(shown) > 8L)
                    shown <- c(shown[seq_len(8L)],
                               .fmt(.("{n} more hidden"), n = length(shown) - 8L))
                if (pattern_mode) {
                    if (n_vars == 1L && isTRUE(self$options$vp)) {
                        hidden_lines <- c(
                            .fmt(.("'Prune counts <' is set to {threshold}, which hides part of the figure. Patterns not shown: {nodes}; cases they hold in total: {cases}."),
                                 nodes = pruned$nodes, cases = pruned$cases, threshold = threshold),
                            .("Percentages of remaining categories still use all non-missing cases in the denominator, so displayed percentages do not add up to 100%."))
                    } else {
                        hidden_lines <- c(
                            .fmt(.("'Prune counts <' is set to {threshold}, which hides part of the figure. Patterns not shown: {nodes}; cases they hold in total: {cases}. In pattern / sequence mode the setting removes every complete combination held by fewer cases than that, including combinations with a missing value."),
                                 nodes = pruned$nodes, cases = pruned$cases, threshold = threshold),
                            .("Percentages are still taken from the full N, so the displayed patterns do not add up to 100%."))
                    }
                } else {
                    hidden_lines <- c(
                        .fmt(.("'Prune counts <' is set to {threshold}, which hides part of the figure. Branches not shown: {nodes}; cases they hold: {cases}."),
                             nodes = pruned$nodes, cases = pruned$cases, threshold = threshold),
                        .("Counts within a branch will therefore not add up to the count above it."))
                }
                na_exempt_line <- if (((!pattern_mode) || n_vars == 1L) &&
                                      isTRUE(self$options$vp) &&
                                      pruned$min_shown > 0L &&
                                      pruned$min_shown < threshold) {
                    .("Missing-value nodes are exempt from the threshold while 'Valid percentages' is on, so a missing-value node holding fewer cases than the threshold is still drawn.")
                } else {
                    NULL
                }
                private$.addNotice(
                    "WARNING",
                    .("Branches hidden by the minimum-size setting"),
                    paste(c(
                        hidden_lines,
                        .fmt(.("Hidden: {hidden}."), hidden = paste(shown, collapse = "; ")),
                        na_exempt_line,
                        .("Turn the setting off to see every branch.")),
                        collapse = "\n"))
            }

            if (all_hidden) {
                private$.addNotice(
                    "STRONG_WARNING",
                    .("All Branches Hidden"),
                    .fmt(.("Every top-level branch has fewer than {threshold} cases, so the figure is blank. Lower 'Prune counts <' or disable small-node pruning to display the tree."),
                         threshold = threshold))
            }
        },

        # The drawn tree as a scrollable SVG, no wider than the Maximum width option.
        .treeSvg = function(results) {
            old_decimal <- options(OutDec = ".")   # as in .drawVtree()
            on.exit(options(old_decimal), add = TRUE)
            # Export SVG
            results1 <- tryCatch(
                DiagrammeRsvg::export_svg(gv = results),
                error = function(e) jmvcore::reject(.fmt(
                    .("The variable tree could not be rendered to SVG: {reason}."),
                    reason = conditionMessage(e))))

            # Cap rendered width proportionally (downward only)
            maxwidth <- suppressWarnings(as.integer(self$options$maxwidth))
            if (length(maxwidth) != 1L || is.na(maxwidth)) maxwidth <- 600L
            if (maxwidth < 100L) {
                private$.addNotice(
                    "WARNING",
                    .("Maximum Width Adjusted"),
                    .fmt(.("Maximum width ({requested} pt) is below the minimum supported width of 100 pt and was clamped to 100 pt."),
                         requested = maxwidth))
                maxwidth <- 100L
            }

            dims <- regmatches(results1,
                               regexpr('width="[0-9.]+pt" height="[0-9.]+pt"', results1))
            if (length(dims) == 1L) {
                nums <- suppressWarnings(as.numeric(
                    regmatches(dims, gregexpr('[0-9.]+', dims))[[1]]))
                if (length(nums) == 2L && all(is.finite(nums)) && nums[1] > maxwidth) {
                    results1 <- sub(dims,
                                    sprintf('width="%dpt" height="%dpt"',
                                            maxwidth,
                                            max(1L, as.integer(round(nums[2] * maxwidth / nums[1])))),
                                    results1, fixed = TRUE)
                }
            }

            paste0('<div style="width: 100%; overflow-x: auto; white-space: nowrap;">',
                   results1,
                   '</div>')
        },

        # The plain-language panel and the copy-ready sentence.
        .writeInterpretation = function(combos, excluded, rules, summaries, metrics, pruned, n_vars, perc_active, all_labels, opt) {
            interpretation <- private$.generateInterpretation(
                small_nodes = summaries$small,
                perc_spec_drawn = isTRUE(perc_active),
                summarystat = opt$summarystat,
                pattern_mode = opt$pattern_mode,
                has_summary_drawn = summaries$drawn,
                missing_summary = summaries$missing
            )
            clinical_summary <- private$.generateClinicalSummary(
                summarystat = opt$summarystat, has_summary_drawn = summaries$drawn)
            about_section <- private$.generateAboutSection(summarystat = opt$summarystat)
            glossary <- private$.generateTreeGlossary()

            report_sentence <- private$.generateReportSentence(
                n_vars = n_vars,
                observed_combinations = combos$observed,
                final_n = nrow(excluded$data),
                original_n = excluded$original_n,
                excluded_n = excluded$excluded_n,
                pruned = pruned,
                prune_threshold = opt$prune_threshold,
                eff_prunebelow = rules$eff_prunebelow,
                eff_follow = rules$eff_follow,
                all_labels = all_labels,
                use_pattern = opt$use_pattern,
                use_sequence = opt$use_sequence,
                summarystat = opt$summarystat,
                all_hidden = isTRUE(metrics$all_hidden),
                singleton = isTRUE(metrics$min_summary_n == 1L),
                has_summary_drawn = summaries$drawn,
                missing_summary = summaries$missing
            )
            self$results$reportSentence$setContent(report_sentence)

            enhanced_content <- if (metrics$all_hidden) {
                .("All branches are hidden. Lower the minimum count to see the tree and its interpretation.")
            } else {
                paste(about_section, clinical_summary, interpretation, glossary, sep = "<br><br>")
            }
            self$results$interpretation$setContent(enhanced_content)
        },

        .noteCompletion = function(n_vars, n_cases, observed_combinations, pruned, all_hidden, opt) {
            # Analysis completion notice (INFO) - skipped when all branches are hidden
            # so a blank 0-node figure does not carry a misleading completion banner below
            # the Strong warning.
            if (!all_hidden) {
                complete_msg <- .fmt(
                    .('Tree built from the selected categorical variables across N={n}. Number of variables: {nvars}; combinations of them that occur in the data: {combos}.'),
                    nvars = n_vars, n = n_cases, combos = observed_combinations)
                if (!is.null(pruned) && pruned$nodes > 0L)
                    complete_msg <- paste(complete_msg, .fmt(
                        .("Branches hidden by the minimum-size setting: {hidden}."), hidden = pruned$nodes))
                private$.addNotice('INFO', .('Analysis Complete'), complete_msg)
            }

            # Accurate Pattern / Sequence mode explanations (mutually exclusive)
            if (opt$use_pattern && !all_hidden) {
                private$.addNotice('INFO', .('Pattern Mode'),
                    .('Pattern mode orders visible combinations by frequency, without directional arrows. Enable Pattern table for a tabular listing.'))
            } else if (opt$use_sequence && !all_hidden) {
                private$.addNotice('INFO', .('Sequence Mode'),
                    .('Sequence mode orders visible combinations by frequency. Arrows follow the selected variable order and do not establish a time sequence in the data.'))
            }
        },

        .run = function() {
            # library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): .run() only orders the phases of the
            #   analysis; each one is a method of its own, with what it needs as arguments.
            private$.noticeList <- list()
            private$.checking <- TRUE

            # Initial check for variables
            if (is.null(self$options$vars) || length(self$options$vars) == 0) {
                private$.startRun()
                private$.showWelcome()
                return()
            } else {
                self$results$todo$setContent(" ")
                self$results$todo$setVisible(FALSE)
                self$results$text1$setVisible(TRUE)
                self$results$reportSentence$setVisible(isTRUE(self$options$showInterpretation))
                self$results$interpretation$setVisible(isTRUE(self$options$showInterpretation))
            }

            # Error Message - Check for empty dataset
            if (nrow(self$data) == 0) {
                jmvcore::reject(.('The dataset has no rows, so there is nothing to build a tree from. Check that a data file is loaded and that any row filters are not excluding every case.'))
            }

            # Read and label data
            labeledData <- private$.labelData()
            full_data <- labeledData$mydata
            myvars <- labeledData$myvars
            percvar <- labeledData$percvar
            summaryvar <- labeledData$summaryvar
            prunebelow <- labeledData$prunebelow
            follow <- labeledData$follow
            all_labels <- labeledData$all_labels

            perc_level <- self$options$percvarLevel
            perc_active <- private$.checkSelectedVariables(
                full_data, myvars, percvar, perc_level, summaryvar, prunebelow, follow)

            # Select ONLY columns that actively participate in the figure / summaries.
            columns_to_select <- unique(c(
                myvars,
                if (isTRUE(perc_active)) percvar else NULL,
                summaryvar
            ))
            mydata <- jmvcore::select(df = full_data, columnNames = columns_to_select)

            opt <- private$.readTreeOptions()
            excluded <- private$.excludeIncompleteCases(mydata, myvars, percvar, perc_active, summaryvar)
            named <- private$.nameBlankCategories(excluded$data, myvars, percvar, perc_active, perc_level)
            mydata <- named$data
            perc_level <- named$perc_level
            combos <- private$.countCombinations(mydata, myvars, isTRUE(self$options$excl), all_labels)
            rules <- private$.pruneFollowRules(mydata, full_data, myvars, prunebelow, follow, all_labels)

            summary_label <- if (!is.null(summaryvar)) private$.varLabel(all_labels, summaryvar) else NULL
            perc_var_label <- if (isTRUE(perc_active)) private$.varLabel(all_labels, percvar) else NULL
            col_scale <- private$.summaryScale(mydata, summaryvar, summary_label)

            # Single-pass analysis of surviving and pruned nodes across the displayed tree
            tree_info <- private$.analyzeTreeStructure(
                data = mydata,
                vars = myvars,
                threshold = opt$prune_threshold,
                vp = isTRUE(self$options$vp),
                pattern = opt$pattern_mode,
                prunebelow = rules$eff_prunebelow,
                follow = rules$eff_follow,
                summaryvar = summaryvar,
                summarylocation = opt$summarylocation,
                literal_na = combos$literal_na,
                na_label = combos$na_label
            )
            pruned <- if (!is.null(opt$prune_threshold)) tree_info$pruned else NULL
            metrics <- tree_info$metrics
            summaries <- private$.noteSmallSummaries(metrics, summary_label, opt$summarystat)

            # Pattern Table is gated on Pattern mode (matching .u.yaml enable and .r.yaml visible)
            ptable_active <- opt$use_pattern && isTRUE(self$options$ptable)
            private$.notePercentages(metrics, ptable_active, opt$pattern_mode, perc_active, opt$pctdigits,
                                     n_vars = length(myvars), n_cases = nrow(mydata))

            vt <- private$.buildVtreeInput(mydata, myvars, percvar, perc_active, summaryvar,
                                           rules, combos, all_labels, opt)
            has_node_text <- isTRUE(perc_active) || !is.null(summaryvar)

            # vtree:::labelsAndLegends wraps `if (showlegend)` inside `if (showvarnames)`,
            # so auto-enable showvarnames whenever the user ticks Legend.
            eff_showvarnames <- isTRUE(self$options$varnames) || isTRUE(self$options$legend)

            # Run vtree function
            private$.checkpoint()
            vtree_args <- list(
                z = vt$data,
                vars = vt$vars,
                sameline = opt$sline,
                title = vt$title,
                horiz = opt$horizontal,
                showvarnames = eff_showvarnames,
                showlegend = isTRUE(self$options$legend),
                # The legend prints marginal percentages unless told not to; follow 'Percentages'.
                showlpct = isTRUE(self$options$pct),
                showpct = isTRUE(self$options$pct),
                digits = opt$pctdigits,
                prunebelow = if (is.null(vt$prunebelow)) list() else vt$prunebelow,
                follow = if (is.null(vt$follow)) list() else vt$follow,
                prunesmaller = opt$prune_threshold,
                seq = opt$use_sequence,
                pattern = opt$use_pattern,
                shownodelabels = isTRUE(self$options$nodelabel),
                showcount = isTRUE(self$options$showcount),
                vp = isTRUE(self$options$vp),
                nodefunc = if (has_node_text) private$.nodeText,
                nodeargs = if (has_node_text) private$.nodeTextArgs(
                    vt, perc_active, perc_level, perc_var_label, !is.null(summaryvar), summary_label, col_scale, opt),
                retain = if (has_node_text) unique(c(vt$perc_col, vt$sum_col)),
                labelvar = vt$labelvar,
                labelnode = vt$labelnode,
                pngknit = FALSE,
                ptable = FALSE
            )
            vtree_args <- c(vtree_args, private$.treeColors(opt$style, opt$palette, length(myvars), opt$pattern_mode))
            results <- private$.drawVtree(vtree_args)

            private$.noteHiddenBranches(pruned, opt$prune_threshold, opt$pattern_mode, length(myvars),
                                        all_hidden = isTRUE(metrics$all_hidden))
            svg <- private$.treeSvg(results)

            # Build Pattern Table directly from mydata (Pattern mode only)
            if (ptable_active) {
                private$.checkpoint()
                ptable_df <- private$.buildPatternTable(
                    data = mydata,
                    vars = myvars,
                    literal_na = combos$literal_na,
                    na_label = combos$na_label,
                    all_labels = all_labels,
                    pctdigits = opt$pctdigits,
                    threshold = opt$prune_threshold,
                    vp = isTRUE(self$options$vp),
                    perc_active = isTRUE(perc_active),
                    percvar = percvar,
                    perc_level = if (isTRUE(perc_active)) as.character(perc_level) else NULL,
                    perc_label = perc_var_label,
                    summaryvar = summaryvar,
                    summary_label = summary_label,
                    summarystat = opt$summarystat,
                    digits_mode = opt$cdigits_mode,
                    col_scale = col_scale,
                    lbl_mean = .("mean"),
                    lbl_sd = .("SD"),
                    lbl_median = .("median"),
                    lbl_iqr = .("IQR")
                )
            }

            # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
            #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
            private$.startRun()
            if (ptable_active)
                private$.populatePatternTable(ptable_df, pctdigits = opt$pctdigits)
            self$results$text1$setContent(svg)
            if (isTRUE(self$options$showInterpretation))
                private$.writeInterpretation(combos, excluded, rules, summaries, metrics, pruned,
                                             length(myvars), perc_active, all_labels, opt)

            private$.noteCompletion(length(myvars), nrow(mydata), combos$observed, pruned,
                                    all_hidden = isTRUE(metrics$all_hidden), opt)
        },

        # Enhanced interpretation generation grounded in the active options
        .generateInterpretation = function(small_nodes = FALSE, perc_spec_drawn = FALSE,
                                           summarystat = "meansd", pattern_mode = FALSE,
                                           has_summary_drawn = TRUE, missing_summary = FALSE) {
            show_c <- isTRUE(self$options$showcount)
            show_p <- isTRUE(self$options$pct)
            node_desc <- if (show_c && show_p) {
                .("Each node shows case counts and percentages for variable combinations")
            } else if (show_c) {
                .("Each node shows case counts for variable combinations (percentages are currently off)")
            } else if (show_p) {
                .("Each node shows percentages for variable combinations (counts are currently off)")
            } else {
                .("Each node shows category labels only (both counts and percentages are currently off)")
            }

            interp_parts <- c(
                paste0("<b>", .("Variable Tree Interpretation:"), "</b><br>"),
                paste0("\u2022 ", .("The tree displays hierarchical relationships between categorical variables"), "<br>"),
                paste0("\u2022 ", node_desc, "<br>")
            )

            if (show_p) {
                pct_bullet <- if (isTRUE(pattern_mode) && length(self$options$vars) >= 2L) {
                    .("In multi-variable pattern/sequence mode, the first split and Pattern Table use the total sample size N. Each child percentage uses the count in its parent node.")
                } else if (isTRUE(self$options$vp)) {
                    .("Percentages are calculated relative to the node directly above (the root node at the first split), leaving out cases with a missing value on the splitting variable because 'Valid percentages' is on")
                } else {
                    .("Percentages are calculated relative to the node directly above (the root node at the first split)")
                }
                interp_parts <- c(interp_parts, paste0("\u2022 ", pct_bullet, "<br>"))
            }

            if (!is.null(self$options$summaryvar)) {
                stat_lbl <- if (identical(summarystat, "medianiqr")) .("median, IQR") else .("mean, SD")
                summary_bullet <- if (!isTRUE(has_summary_drawn)) {
                    .("No finite values are available for a continuous summary at the displayed nodes.")
                } else if (isTRUE(small_nodes) || isTRUE(missing_summary)) {
                    if (identical(summarystat, "medianiqr"))
                        .("Medians and quartiles require at least one finite observation per node. With one value, both quartiles equal the median.")
                    else
                        .("A mean requires at least one finite observation per node. An SD requires at least two.")
                } else {
                    .fmt(.("Statistical summaries ({stat}) are shown for the continuous variable"),
                         stat = stat_lbl)
                }
                interp_parts <- c(interp_parts, paste0("\u2022 ", summary_bullet, "<br>"))
            }

            if (isTRUE(perc_spec_drawn)) {
                interp_parts <- c(interp_parts, paste0("\u2022 ", .fmt(
                    .("Percentage calculated for the '{level}' level of '{variable}'"),
                    level = htmltools::htmlEscape(self$options$percvarLevel),
                    variable = htmltools::htmlEscape(self$options$percvar)), "<br>"))
            }

            style_val <- self$options$style
            if (!is.character(style_val) || length(style_val) != 1L || !style_val %in% c("default", "clean", "minimal")) {
                style_val <- "default"
            }
            palette_val <- self$options$palette
            if (!is.character(palette_val) || length(palette_val) != 1L || !palette_val %in% c("default", "colorblind")) {
                palette_val <- "default"
            }

            if (identical(palette_val, "colorblind") && identical(style_val, "default")) {
                interp_parts <- c(interp_parts, paste0("\u2022 ", .("Color-blind-safe palette applied: blue, orange, purple and brown shades in place of the default red/green rotation"), "<br>"))
            }

            style_note <- switch(style_val,
                "clean" = paste0("\u2022 ", .("Clean style applied: white nodes and uncolored labels, focus on data structure"), "<br>"),
                "minimal" = paste0("\u2022 ", .("Minimal style applied: one flat tone per level instead of a gradient, no label coloring, and more space between nodes"), "<br>"),
                NULL
            )
            if (!is.null(style_note)) {
                interp_parts <- c(interp_parts, style_note)
            }

            interp_parts <- c(interp_parts, paste0("\u2022 ", .("Tree structure helps identify patterns and relationships in categorical data"), "<br>"))

            return(paste(interp_parts, collapse = ""))
        },

        # Unified observed-group traversal computing both pruning disclosures and
        # displayed-node metrics in O(k * N) with hashed ancestor lookups (never
        # allocating prod(levels) and handling arbitrarily high-cardinality trees).
        .analyzeTreeStructure = function(data, vars, threshold = NULL, vp = TRUE, pattern = FALSE,
                                         prunebelow = NULL, follow = NULL,
                                         summaryvar = NULL, summarylocation = "leafonly",
                                         literal_na = "NA", na_label = "NA") {
            empty_pruned <- list(nodes = 0L, cases = 0L, labels = character(0), min_shown = 0L, min_shown_pct = 0L)
            empty_metrics <- list(min_shown_n = 0L, min_shown_pct_n = 0L,
                                  min_summary_n = NA_integer_, empty_summary = FALSE,
                                  all_hidden = FALSE)
            vars <- vars[vars %in% names(data)]
            if (nrow(data) == 0L || length(vars) == 0L) {
                return(list(pruned = empty_pruned, metrics = empty_metrics))
            }

            real_na_key <- private$.REAL_NA_KEY
            sep_key <- "\037"
            has_thresh <- !is.null(threshold) && is.finite(threshold) && threshold > 0
            label_tmpl <- .("{node} (n={count})")

            n_pruned <- 0L
            n_pruned_cases <- 0L
            pruned_labels <- character(0)
            min_shown_n <- Inf
            min_shown_pct_n <- Inf
            # Track unavailable summaries separately. Zero finite observations
            # yield an NA placeholder, not a small but estimable summary.
            min_summary_n <- Inf
            empty_summary <- FALSE
            record_summary <- function(x) {
                n <- sum(is.finite(x))
                if (n == 0L)
                    empty_summary <<- TRUE
                else
                    min_summary_n <<- min(min_summary_n, n)
            }
            if (!is.null(summaryvar) && identical(summarylocation, "allnodes"))
                record_summary(data[[summaryvar]])
            shown_depth1 <- 0L

            if (isTRUE(pattern)) {
                encoded <- lapply(vars, function(v) private$.encodeKeyCol(data[[v]]))
                keys <- do.call(paste, c(encoded, sep = sep_key))
                groups <- split(seq_len(nrow(data)), keys)
                for (k_name in names(groups)) {
                    idx <- groups[[k_name]]
                    cnt <- length(idx)
                    is_1var_na <- (length(vars) == 1L) && identical(k_name, real_na_key)
                    exempt <- is_1var_na && isTRUE(vp)
                    if (has_thresh && cnt < threshold && !exempt) {
                        n_pruned <- n_pruned + 1L
                        n_pruned_cases <- n_pruned_cases + cnt
                        parts <- strsplit(k_name, sep_key, fixed = TRUE)[[1]]
                        parts[parts == "NA"] <- literal_na
                        parts[parts == real_na_key] <- na_label
                        pruned_labels <- c(pruned_labels, .fmt(label_tmpl,
                            node = paste(parts, collapse = " > "), count = cnt))
                        next
                    }
                    shown_depth1 <- shown_depth1 + 1L
                    min_shown_n <- min(min_shown_n, cnt)
                    if (!exempt) min_shown_pct_n <- min(min_shown_pct_n, cnt)
                    if (!is.null(summaryvar)) {
                        record_summary(data[[summaryvar]][idx])
                    }
                }
                ms <- if (is.finite(min_shown_n)) as.integer(min_shown_n) else 0L
                msp <- if (is.finite(min_shown_pct_n)) as.integer(min_shown_pct_n) else 0L
                pruned_out <- if (has_thresh) {
                    list(nodes = n_pruned, cases = as.integer(n_pruned_cases),
                         labels = pruned_labels, min_shown = ms, min_shown_pct = msp)
                } else {
                    empty_pruned
                }
                metrics_out <- list(
                    min_shown_n = ms,
                    min_shown_pct_n = msp,
                    min_summary_n = if (is.finite(min_summary_n)) as.integer(min_summary_n) else NA_integer_,
                    empty_summary = empty_summary,
                    all_hidden = (shown_depth1 == 0L)
                )
                return(list(pruned = pruned_out, metrics = metrics_out))
            }

            encoded_mat <- lapply(vars, function(v) private$.encodeKeyCol(data[[v]]))
            pruned_env <- new.env(hash = TRUE, parent = emptyenv())
            stopped_env <- new.env(hash = TRUE, parent = emptyenv())
            has_blocked_anc <- function(combo, d) {
                if (d <= 1L) return(FALSE)
                prefix <- combo[1L]
                if (exists(prefix, envir = pruned_env, inherits = FALSE) ||
                    exists(prefix, envir = stopped_env, inherits = FALSE)) {
                    return(TRUE)
                }
                if (d > 2L) {
                    for (j in seq.int(2L, d - 1L)) {
                        prefix <- paste0(prefix, sep_key, combo[j])
                        if (exists(prefix, envir = pruned_env, inherits = FALSE) ||
                            exists(prefix, envir = stopped_env, inherits = FALSE)) {
                            return(TRUE)
                        }
                    }
                }
                FALSE
            }

            for (d in seq_along(vars)) {
                cur_var <- vars[d]
                keys_d <- if (d == 1L) encoded_mat[[1L]] else do.call(paste, c(encoded_mat[seq_len(d)], sep = sep_key))
                groups <- split(seq_len(nrow(data)), keys_d)
                for (k_name in names(groups)) {
                    combo <- strsplit(k_name, sep_key, fixed = TRUE)[[1]]
                    if (has_blocked_anc(combo, d)) next

                    idx <- groups[[k_name]]
                    cnt <- length(idx)
                    is_real_na <- identical(combo[d], real_na_key)
                    exempt <- is_real_na && isTRUE(vp)

                    if (has_thresh && cnt < threshold && !exempt) {
                        assign(k_name, TRUE, envir = pruned_env)
                        n_pruned <- n_pruned + 1L
                        n_pruned_cases <- n_pruned_cases + cnt
                        disp_combo <- combo
                        disp_combo[disp_combo == "NA"] <- literal_na
                        disp_combo[disp_combo == real_na_key] <- na_label
                        pruned_labels <- c(pruned_labels, .fmt(label_tmpl,
                            node = paste(disp_combo, collapse = " > "), count = cnt))
                        next
                    }

                    if (d == 1L) shown_depth1 <- shown_depth1 + 1L
                    min_shown_n <- min(min_shown_n, cnt)
                    # A displayed node carries a percentage iff vp=FALSE or its own depth is non-NA
                    if (!exempt) min_shown_pct_n <- min(min_shown_pct_n, cnt)

                    stopped_here <- (d < length(vars)) && (
                        if (is_real_na) {
                            !is.null(follow[[cur_var]])
                        } else {
                            (!is.null(prunebelow[[cur_var]]) && combo[d] %in% prunebelow[[cur_var]]) ||
                                (!is.null(follow[[cur_var]]) && !(combo[d] %in% follow[[cur_var]]))
                        }
                    )
                    if (stopped_here) assign(k_name, TRUE, envir = stopped_env)

                    if (!is.null(summaryvar)) {
                        # Every child hidden by the threshold: drawn as a terminal node.
                        all_children_hidden <- has_thresh && d < length(vars) && !stopped_here && {
                            ch_n <- table(encoded_mat[[d + 1L]][idx])
                            ch_exempt <- names(ch_n) == real_na_key & isTRUE(vp)
                            !any(ch_exempt) && all(ch_n < threshold)
                        }
                        is_terminal <- (d == length(vars)) || stopped_here || all_children_hidden
                        if (identical(summarylocation, "allnodes") || is_terminal) {
                            record_summary(data[[summaryvar]][idx])
                        }
                    }
                }
            }

            ms <- if (is.finite(min_shown_n)) as.integer(min_shown_n) else 0L
            msp <- if (is.finite(min_shown_pct_n)) as.integer(min_shown_pct_n) else 0L
            pruned_out <- if (has_thresh) {
                list(nodes = n_pruned, cases = as.integer(n_pruned_cases),
                     labels = pruned_labels, min_shown = ms, min_shown_pct = msp)
            } else {
                empty_pruned
            }
            metrics_out <- list(
                min_shown_n = ms,
                min_shown_pct_n = msp,
                min_summary_n = if (is.finite(min_summary_n)) as.integer(min_summary_n) else NA_integer_,
                empty_summary = empty_summary,
                all_hidden = (shown_depth1 == 0L)
            )
            list(pruned = pruned_out, metrics = metrics_out)
        },

        # Direct wrapper preserved for helper unit tests.
        .prunedByThreshold = function(data, vars, threshold, vp = TRUE, pattern = FALSE,
                                      prunebelow = NULL, follow = NULL) {
            if (is.null(threshold) || !is.finite(threshold) || threshold <= 0) {
                return(list(nodes = 0L, cases = 0L, labels = character(0), min_shown = 0L, min_shown_pct = 0L))
            }
            private$.analyzeTreeStructure(
                data = data, vars = vars, threshold = threshold, vp = vp,
                pattern = pattern, prunebelow = prunebelow, follow = follow
            )$pruned
        },

        # Direct wrapper preserved for helper unit tests.
        .treeNodeMetrics = function(data, vars, threshold = NULL, vp = TRUE, pattern = FALSE,
                                    prunebelow = NULL, follow = NULL,
                                    summaryvar = NULL, summarylocation = "leafonly") {
            private$.analyzeTreeStructure(
                data = data, vars = vars, threshold = threshold, vp = vp,
                pattern = pattern, prunebelow = prunebelow, follow = follow,
                summaryvar = summaryvar, summarylocation = summarylocation
            )$metrics
        },

        # Runs vtree::vtree() with console chatter and macOS PATH_MAX == 1024 warning contained.
        .quietVtree = function(args, onError) {
            tryCatch(
                withCallingHandlers(
                    suppressMessages(do.call(vtree::vtree, args)),
                    warning = function(w) {
                        if (startsWith(conditionMessage(w), "expanded path length"))
                            invokeRestart("muffleWarning")
                    }),
                error = onError)
        },

        .buildConditionalOption = function(variable, level1, level2) {
            if (is.null(variable)) {
                return(NULL)
            }

            levels_to_use <- character()
            if (!is.null(level1) && nchar(as.character(level1)) > 0) {
                levels_to_use <- c(levels_to_use, as.character(level1))
            }
            if (!is.null(level2) && nchar(as.character(level2)) > 0) {
                levels_to_use <- c(levels_to_use, as.character(level2))
            }

            if (length(levels_to_use) == 0L) {
                return(NULL)
            }

            stats::setNames(list(unique(levels_to_use)), as.character(variable))
        },

        # Generate clinical summary with practical guidance
        .generateClinicalSummary = function(summarystat = "meansd", has_summary_drawn = TRUE) {
            count_bullet <- if (isTRUE(self$options$showcount)) {
                .("Case counts (n) are shown as text within each node (not encoded by node size) and reflect rows in the dataset, not unique patients if multiple specimens per patient are present")
            } else {
                .("Node counts are hidden; each node summarizes row-level subgroups in the dataset (not unique patients if multiple specimens per patient are present)")
            }

            summary_parts <- c(
                "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 10px; border-left: 4px solid #007bff; margin: 10px 0; color: inherit;'>",
                paste0("<b>", .("Clinical Summary:"), "</b><br>"),
                paste0("\u2022 ", .("Variable trees help identify subgroups and treatment patterns"), "<br>"),
                paste0("\u2022 ", .("Each branch represents a unique combination of categorical characteristics"), "<br>"),
                paste0("\u2022 ", count_bullet, "<br>")
            )

            if (!is.null(self$options$summaryvar) && has_summary_drawn) {
                stat_msg <- if (identical(summarystat, "medianiqr")) {
                    .("Medians and quartiles (Q1, Q3, R type 7) use finite measurements within each subgroup.")
                } else {
                    .("Means use finite measurements. Standard deviations require at least two such measurements.")
                }
                summary_parts <- c(summary_parts, paste0("\u2022 ", stat_msg, "<br>"))
            }

            summary_parts <- c(summary_parts, "</div>")
            return(paste(summary_parts, collapse = ""))
        },

        # Generate About This Analysis section
        .generateAboutSection = function(summarystat = "meansd") {
            stat_text <- if (identical(summarystat, "medianiqr")) {
                .("Counts and percentages per subgroup, and optionally the median and IQR of one continuous variable within each subgroup. It fits no model and performs no test.")
            } else {
                .("Counts and percentages per subgroup, and optionally the mean and SD of one continuous variable within each subgroup. It fits no model and performs no test.")
            }
            about_parts <- c(
                "<div style='background-color: rgba(33, 149, 188, 0.1); padding: 10px; border-left: 4px solid #28a745; margin: 10px 0; color: inherit;'>",
                paste0("<b>", .("About This Analysis:"), "</b><br>"),
                paste0("\u2022 <b>", .("Purpose:"), "</b> ", .("Explore relationships between categorical variables in clinical data"), "<br>"),
                paste0("\u2022 <b>", .("Best for:"), "</b> ", .("Showing how many cases fall into each combination of categorical variables"), "<br>"),
                paste0("\u2022 <b>", .("What it reports:"), "</b> ", stat_text, "<br>"),
                paste0("\u2022 <b>", .("Data Requirements:"), "</b> ", .("Categorical variables (diagnosis, treatment, stage, etc.)"), "<br>"),
                "</div>"
            )
            return(paste(about_parts, collapse = ""))
        },

        # Generate copy-ready report sentence
        .generateReportSentence = function(n_vars, observed_combinations, final_n, original_n,
                                           excluded_n, pruned = NULL, prune_threshold = NULL,
                                           eff_prunebelow = NULL, eff_follow = NULL,
                                           all_labels = NULL,
                                           use_pattern = FALSE, use_sequence = FALSE,
                                           summarystat = "meansd", all_hidden = FALSE, singleton = FALSE,
                                           has_summary_drawn = TRUE, missing_summary = FALSE) {
            quoted <- paste0("'", self$options$vars, "'")
            if (n_vars == 1L) {
                var_text <- quoted[1]
            } else if (n_vars == 2L) {
                var_text <- .fmt(.("{a} and {b}"), a = quoted[1], b = quoted[2])
            } else {
                var_text <- .fmt(.("{rest}, and {last}"),
                    rest = paste(quoted[seq_len(n_vars - 1L)], collapse = ", "), last = quoted[n_vars])
            }

            base_tmpl <- if (n_vars > 1L && observed_combinations > 1L)
                .("Variable tree analysis examined {n} categorical variables ({vars}) across N={total} observations, in which {k} distinct subgroup combinations occurred.")
            else if (n_vars > 1L)
                .("Variable tree analysis examined {n} categorical variables ({vars}) across N={total} observations, in which {k} distinct subgroup combination occurred.")
            else if (observed_combinations > 1L)
                .("Variable tree analysis examined {n} categorical variable ({vars}) across N={total} observations, in which {k} distinct subgroup combinations occurred.")
            else
                .("Variable tree analysis examined {n} categorical variable ({vars}) across N={total} observations, in which {k} distinct subgroup combination occurred.")
            sentence <- .fmt(base_tmpl, n = n_vars, vars = var_text,
                             total = final_n, k = observed_combinations)

            if (excluded_n > 0L) {
                excluded_pct <- sprintf("%.1f", 100 * excluded_n / original_n)
                excl_tmpl <- if (excluded_n > 1L)
                    .("Missing value exclusion removed {n} cases ({pct}%).")
                else
                    .("Missing value exclusion removed {n} case ({pct}%).")
                sentence <- paste(sentence, .fmt(excl_tmpl, n = excluded_n, pct = excluded_pct))
            }

            # Disclose conditional branch truncation (prunebelow / follow)
            if (!is.null(eff_prunebelow)) {
                p_var <- names(eff_prunebelow)[1]
                p_lbl <- if (!is.null(all_labels)) private$.varLabel(all_labels, p_var) else p_var
                p_lvs <- paste(paste0("'", eff_prunebelow[[1]], "'"), collapse = ", ")
                sentence <- paste(sentence, .fmt(
                    .("Branches below '{variable}' = {levels} were pruned from display."),
                    variable = p_lbl, levels = p_lvs))
            }
            if (!is.null(eff_follow)) {
                f_var <- names(eff_follow)[1]
                f_lbl <- if (!is.null(all_labels)) private$.varLabel(all_labels, f_var) else f_var
                f_lvs <- paste(paste0("'", eff_follow[[1]], "'"), collapse = ", ")
                sentence <- paste(sentence, .fmt(
                    .("Only branches below '{variable}' = {levels} were followed."),
                    variable = f_lbl, levels = f_lvs))
            }

            if (!is.null(pruned) && pruned$nodes > 0L) {
                pruned_tmpl <- if (pruned$nodes > 1L)
                    .("{nodes} branches holding fewer than {threshold} cases each were not displayed ({cases} cases in total).")
                else if (pruned$cases > 1L)
                    .("{nodes} branch holding fewer than {threshold} cases was not displayed ({cases} cases in total).")
                else
                    .("{nodes} branch holding fewer than {threshold} cases was not displayed ({cases} case in total).")
                sentence <- paste(sentence, .fmt(pruned_tmpl,
                    nodes = pruned$nodes, threshold = prune_threshold, cases = pruned$cases))
            }

            if (isTRUE(use_pattern) || isTRUE(use_sequence)) {
                shown <- observed_combinations - if (is.null(pruned)) 0L else pruned$nodes
                mode_text <- if (isTRUE(use_pattern))
                    .("Pattern mode displayed {shown} of {total} observed combinations without directional arrows.")
                else
                    .("Sequence mode displayed {shown} of {total} observed combinations with directional arrows.")
                sentence <- paste(sentence, .fmt(mode_text, shown = shown, total = observed_combinations))
            }

            if (!is.null(self$options$summaryvar)) {
                if (isTRUE(all_hidden)) {
                    sentence <- paste(sentence, .("No nodes met the minimum-size threshold, so no continuous summaries were displayed."))
                } else if (!isTRUE(has_summary_drawn)) {
                    sentence <- paste(sentence, .fmt(
                        .("No finite values of '{variable}' were available for summaries at the displayed nodes."),
                        variable = self$options$summaryvar))
                } else if (missing_summary || (singleton && identical(summarystat, "meansd"))) {
                    text <- if (identical(summarystat, "medianiqr"))
                        .("Medians and quartiles for '{variable}' were available only at nodes with at least one finite value.")
                    else
                        .("Means for '{variable}' required one or more finite values per node. Standard deviations required at least two.")
                    sentence <- paste(sentence, .fmt(text, variable = self$options$summaryvar))
                } else {
                    stat_lbl <- if (identical(summarystat, "medianiqr")) .("median, IQR") else .("mean, SD")
                    is_allnodes <- identical(self$options$summarylocation, "allnodes")
                    if (isTRUE(use_pattern)) {
                        summary_tmpl <- if (!is_allnodes)
                            .("Statistical summaries ({stat}) for '{variable}' were displayed at pattern nodes.")
                        else
                            .("Statistical summaries ({stat}) for '{variable}' were displayed at the root and pattern nodes.")
                    } else if (isTRUE(use_sequence)) {
                        summary_tmpl <- if (!is_allnodes)
                            .("Statistical summaries ({stat}) for '{variable}' were displayed at sequence nodes.")
                        else
                            .("Statistical summaries ({stat}) for '{variable}' were displayed at the root and sequence nodes.")
                    } else {
                        summary_tmpl <- if (!is_allnodes)
                            .("Statistical summaries ({stat}) for '{variable}' were displayed at leaf nodes only.")
                        else
                            .("Statistical summaries ({stat}) for '{variable}' were displayed at all nodes.")
                    }
                    sentence <- paste(sentence, .fmt(summary_tmpl, stat = stat_lbl, variable = self$options$summaryvar))
                }
            }

            return(sentence)
        },

        # Generate tree terminology glossary
        .generateTreeGlossary = function() {
            glossary_parts <- c(
                "<div style='background-color: rgba(255, 202, 33, 0.23); padding: 10px; border-left: 4px solid #ffc107; margin: 10px 0; color: inherit;'>",
                paste0("<b>", .("Tree Terminology Guide:"), "</b><br>"),
                paste0("\u2022 <b>", .("Root Node:"), "</b> ", .("Top of tree showing total sample size (N) and starting point for all branches"), "<br>"),
                paste0("\u2022 <b>", .("Branch:"), "</b> ", .("Path from root to leaf representing a sequence of variable splits"), "<br>"),
                paste0("\u2022 <b>", .("Leaf Node:"), "</b> ", .("Terminal node with no further splits, representing a final subgroup"), "<br>"),
                paste0("\u2022 <b>", .("Internal Node:"), "</b> ", .("Non-terminal node that splits into further branches"), "<br>"),
                paste0("\u2022 <b>", .("Node Count:"), "</b> ", .("Number (n) of observations (rows) in that subgroup"), "<br>"),
                paste0("\u2022 <b>", .("Node Percentage:"), "</b> ", if (isTRUE(self$options$vp))
                    .("Percentage of the count in the parent node. While 'Valid percentages' is on, cases with a missing value on the splitting variable are left out of that count and appear in a missing-value node with no percentage. At the first split the parent is the root. In multi-variable pattern/sequence mode only the first split and Pattern Table use the total sample size N.")
                else
                    .("Percentage of the count in the parent node. At the first split the parent is the root. In multi-variable pattern/sequence mode only the first split and Pattern Table use the total sample size N."), "<br>"),
                paste0("\u2022 <b>", .("mv=N:"), "</b> ", .("Number of cases with a missing value that were left out of the statistic printed beside it"), "<br>"),
                paste0("\u2022 <b>", .("Pruning:"), "</b> ", .("Removing branches below certain conditions to simplify tree"), "<br>"),
                paste0("\u2022 <b>", .("Pattern:"), "</b> ", .("Unique ordered combination of variable values displayed without directional arrows"), "<br>"),
                paste0("\u2022 <b>", .("Sequence:"), "</b> ", .("Unique ordered combination of variable values displayed with directional arrows to emphasize progression"), "<br>"),
                paste0("\u2022 <b>", .("IQR (Q1, Q3):"), "</b> ", .("First and third quartiles (interquartile interval) computed with R's default type 7 quantile method"), "<br>"),
                "</div>"
            )
            return(paste(glossary_parts, collapse = ""))
        }
    )
)
