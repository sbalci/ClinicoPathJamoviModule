#' @title Multi-Variable Visual Quality
#' @return HTML summary of data quality issues including duplicates and missing values
#'
#' @importFrom R6 R6Class
#' @import jmvcore
#
# NOTE: no other @importFrom tags here on purpose. Every call in this file is
# fully namespaced (visdat::, ggplot2::, htmltools::, stats::), and the tags that
# used to sit here named symbols the file never uses - magrittr's %>%,
# dplyr::n_distinct, htmltools::HTML, ggplot2::ggsave/theme_minimal - which only
# inflated NAMESPACE and fed the module-wide import-collision warnings.
dataqualityClass <- if (requireNamespace("jmvcore")) R6::R6Class("dataqualityClass",
    inherit = dataqualityBase, private = list(

    # Notice collection helpers. A single Preformatted (plain-text) output item
    # is used by project convention for multi-line plain-text notices. ====
    .noticeList = list(),

    # HTML assembly for the translated report. Tags and styles stay outside
    # .(); a translated sentence is escaped BEFORE its {placeholders} are
    # filled, so a placeholder may carry trusted inline markup (<em>, <code>)
    # while any data value inside it is escaped by the caller.
    .h = function(text, ...) {
        text <- htmltools::htmlEscape(text)
        if (...length() == 0)
            return(text)
        .fmt(text, ...)
    },
    # <li><strong>head</strong> body</li>, both escaped plain text
    .li = function(head, body = NULL) {
        paste0("<li><strong>", htmltools::htmlEscape(head), "</strong>",
               if (is.null(body)) "" else paste0(" ", htmltools::htmlEscape(body)),
               "</li>")
    },
    .lip = function(text) paste0("<li>", htmltools::htmlEscape(text), "</li>"),

    # Missingness-threshold test on a summary row. Integer cross-multiplication
    # with a small floating-point tolerance avoids both pre-rounding mismatches
    # (251/2500 = 10.04% vs 10%) and IEEE-754 boundary breaches (323/1000 == 32.3%
    # vs 1000 * 32.3 / 100 = 322.99999999999994).
    .missingAbove = function(row, pct) {
        if (row$n <= 0)
            return(FALSE)
        lhs <- as.numeric(row$missing) * 100
        rhs <- as.numeric(row$n) * as.numeric(pct)
        eps <- 64 * .Machine$double.eps * max(1, abs(lhs), abs(rhs))
        lhs > rhs + eps
    },

    # Normalize factors that carry an explicit NA level (e.g. addNA() or
    # factor(..., exclude = NULL)) so genuine missing values are recognized by
    # is.na() and naOmit(), while literal "NA" strings remain observed categories.
    .normalizeFactorNA = function(df) {
        for (nm in names(df)) {
            col <- df[[nm]]
            if (is.factor(col) && anyNA(levels(col))) {
                valid_lvls <- levels(col)[!is.na(levels(col))]
                df[[nm]] <- factor(
                    as.character(col),
                    levels = valid_lvls,
                    ordered = is.ordered(col)
                )
            }
        }
        df
    },

    .addNotice = function(type, title, content) {
        duplicate <- vapply(private$.noticeList, function(notice) {
            identical(notice$type, type) &&
                identical(notice$title, title) &&
                identical(notice$content, content)
        }, logical(1))
        if (any(duplicate))
            return()

        private$.noticeList[[length(private$.noticeList) + 1]] <- list(
            type = type,
            title = title,
            content = content
        )
        # Render immediately so early-return validation aborts still display the notice
        private$.renderNotices()
    },

    .renderNotices = function() {
        if (length(private$.noticeList) == 0) {
            self$results$notices$setContent("")
            return()
        }

        # Plain text only notices avoid HTML by project convention; the Preformatted
        # output item renders this literally (no markup, no injection surface).
        blocks <- vapply(private$.noticeList, function(notice) {
            prefix <- switch(notice$type,
                ERROR          = paste0(.("Error"), ": "),
                STRONG_WARNING = paste0(.("Warning"), ": "),
                WARNING        = paste0(.("Warning"), ": "),
                "")
            paste0(prefix, notice$title, "\n", notice$content)
        }, character(1))

        self$results$notices$setContent(paste(blocks, collapse = "\n\n"))
    },

    # A plot renderer cannot populate a results element, so when a plot fails the
    # explanation has to travel inside the plot itself.
    .placeholderPlot = function(message) {
        plot <- ggplot2::ggplot() +
            ggplot2::geom_text(
                ggplot2::aes(
                    x = 0.5,
                    y = 0.5,
                    label = paste(strwrap(message, width = 70), collapse = "\n")
                ),
                size = 4
            ) +
            ggplot2::xlim(0, 1) +
            ggplot2::ylim(0, 1) +
            ggplot2::theme_void()

        print(plot)
        return(TRUE)
    },

    .mcarTestMessage = function(data) {
        numeric_all <- data[vapply(data, is.numeric, logical(1))]
        n_non_numeric <- ncol(data) - ncol(numeric_all)

        # Exclude all-NA and constant (zero-variance) numeric columns before
        # calling naniar::mcar_test(): all-NA columns deflate df = sum(kj) - ncol
        # (and can yield df = 0, p = 0.0000), constant-with-NA columns inflate df
        # via norm::em.norm() numerical residuals, and constant-without-NA columns
        # trigger singular matrix inversion errors.
        is_all_na <- vapply(numeric_all, function(x) all(is.na(x)), logical(1))
        is_const <- vapply(numeric_all, function(x) {
            obs <- x[!is.na(x)]
            length(obs) > 0L && length(unique(obs)) <= 1L
        }, logical(1))
        excluded_num <- names(numeric_all)[is_all_na | is_const]
        numeric_data <- numeric_all[!(is_all_na | is_const)]

        excluded_note <- if (length(excluded_num) > 0L) {
            paste0(" ", .fmt(
                .("Excluded {nExcl} all-missing or constant numeric variable(s) ({names}) from Little's MCAR test because they carry no testable variance."),
                nExcl = length(excluded_num),
                names = paste(excluded_num, collapse = ", ")
            ))
        } else {
            ""
        }
        # The test runs on the eligible numeric columns ONLY, while the
        # per-variable missingness printed above covers every selected variable,
        # so the scope is stated explicitly.
        scope_note <- if (n_non_numeric > 0L) {
            paste0(" ", .fmt(
                .("Computed on the {nNum} numeric variable(s) ({names}); missingness in the {nNon} non-numeric variable(s) was not tested."),
                nNum = ncol(numeric_data),
                names = paste(names(numeric_data), collapse = ", "),
                nNon = n_non_numeric
            ))
        } else {
            ""
        }
        assumption_note <- paste0(" ",
            .("Little's test assumes multivariate normality within missing-data patterns (using MLE covariance in naniar, which differs by factor n/(n-1) from SPSS MVA in small samples) and has little power when patterns contain few cases.")
        )
        if (ncol(numeric_data) < 2L) {
            return(paste0(
                .fmt(
                    .("Little's MCAR test was not run because it requires at least two numeric variables with non-zero variance; it is computed on numeric variables only, and the selection contains {n} eligible numeric variable(s)."),
                    n = ncol(numeric_data)
                ),
                excluded_note
            ))
        }
        if (!anyNA(numeric_data)) {
            return(paste0(
                .("Little's MCAR test was not run because the selected numeric variables have no missing values."),
                excluded_note
            ))
        }
        if (ncol(numeric_data) > 53L) {
            return(.("Little's MCAR test was not run because more than 53 varying numeric variables were selected (exceeding naniar::mcar_test's bitmask precision limit). Select 53 or fewer numeric variables."))
        }

        if (!requireNamespace("naniar", quietly = TRUE)) {
            return(.("Little's MCAR test is unavailable because the optional naniar package is not installed."))
        }

        skew_vars <- names(numeric_data)[vapply(numeric_data, function(x) {
            obs <- x[!is.na(x)]
            if (length(obs) < 10L) return(FALSE)
            s <- stats::sd(obs)
            if (!is.finite(s) || s <= 0) return(FALSE)
            abs(mean(((obs - mean(obs)) / s)^3)) > 2
        }, logical(1))]
        skew_note <- if (length(skew_vars) > 0L) {
            paste0(" ", .fmt(
                .("Caution: {names} show(s) pronounced skewness (|skewness| > 2), which violates Little's multivariate normality assumption and may inflate false-positive rejections."),
                names = paste(skew_vars, collapse = ", ")
            ))
        } else {
            ""
        }

        tryCatch({
            # Anonymize column names so a user column named 'miss_pattern'
            # cannot collide with naniar::mcar_test()'s internal column.
            mcar_input <- stats::setNames(numeric_data, paste0("v", seq_len(ncol(numeric_data))))
            result <- as.data.frame(.quietly(naniar::mcar_test(mcar_input)))[1, , drop = FALSE]

            # Guard against zero/negative df or non-finite output (e.g. co-missing
            # columns or zero complete cases), where 1 - pchisq(d2, 0) yields 0.
            if (!is.finite(result$df) || result$df <= 0 ||
                !is.finite(result$statistic) || !is.finite(result$p.value)) {
                return(paste0(
                    .("Little's MCAR test could not be computed because the missing-data patterns provide zero degrees of freedom (for example, variables are missing on identical rows or no complete cases exist across them)."),
                    excluded_note
                ))
            }

            p_str <- if (result$p.value < 0.0001) "< 0.0001" else sprintf("= %.4f", result$p.value)
            interpretation <- if (result$p.value < 0.05) {
                .("The data provide evidence against the MCAR assumption.")
            } else {
                .("The test does not reject the MCAR assumption, but this does not prove that the data are MCAR.")
            }
            paste0(
                .fmt(
                    .("Little's MCAR test (naniar): chi-square = {chi2}, df = {df}, p {p}, missing patterns = {patterns}. {interp}"),
                    chi2 = sprintf("%.2f", result$statistic),
                    df = as.integer(result$df),
                    p = p_str,
                    patterns = as.integer(result$missing.patterns),
                    interp = interpretation
                ),
                scope_note,
                excluded_note,
                assumption_note,
                skew_note
            )
        }, error = function(e) {
            .("Little's MCAR test could not be computed for the selected variables. Review variable types and missing-data patterns.")
        })
    },

    # library-audit 2026-10-23 meddecide [HIGH] DONE (same class): scaffold fixed rows in .init() for native summary Tables (guide §6, §26)
    .init = function() {
        vars <- self$options$vars
        if (!is.null(vars) && length(vars) > 0L) {
            qs <- self$results$qualitySummary
            for (v in as.character(vars)) {
                qs$addRow(rowKey = v, values = list(variable = v))
            }
        }
        vo <- self$results$visualOverview
        vo$addRow(rowKey = "variables", values = list(metric = .("Variables")))
        vo$addRow(rowKey = "observations", values = list(metric = .("Observations")))
        vo$addRow(rowKey = "missing_vars", values = list(metric = .("Variables with Missing")))
        vo$addRow(rowKey = "complete_vars", values = list(metric = .("Complete Variables")))
    },

    .blankQualityTables = function() {
        qs <- self$results$qualitySummary
        qs$setNote("flags", NULL)
        for (i in seq_len(qs$rowCount)) {
            qs$setRow(rowNo = i, values = list(
                type = "", n = "", missing = "", missing_pct = "",
                unique = "", dup_pct = "", constant = "", high_card = "",
                outliers = "", outlier_pct = ""
            ))
        }
        vo <- self$results$visualOverview
        for (i in seq_len(vo$rowCount)) {
            vo$setRow(rowNo = i, values = list(count = "", details = ""))
        }
    },

    .run = function() {

        # Reset notices so the same message is not appended once per run cycle
        private$.noticeList <- list()
        private$.renderNotices()

        # Clear every HTML report block and blank native tables up front.
        private$.blankQualityTables()
        self$results$text$setContent("")
        self$results$text$setVisible(FALSE)
        self$results$summary$setContent("")
        self$results$recommendations$setContent("")
        self$results$explanations$setContent("")
        # Invalidate old drawings before ordinary validation returns. A later
        # valid run below repopulates only the requested plots.
        self$results$plotDataOverview$setState(NULL)
        self$results$plotMissingPatterns$setState(NULL)
        self$results$plotDataTypes$setState(NULL)

        h <- private$.h
        li <- private$.li
        lip <- private$.lip
        esc <- htmltools::htmlEscape

        # Check if variables have been selected. If not, display a welcoming message.
        if (length(self$options$vars) == 0) {
            self$results$todo$setContent(paste0(
                "<div style='background-color: rgba(33, 159, 33, 0.1); padding: 20px; border-radius: 8px; margin: 20px 0; color: inherit;'>",
                "<h3 style='color: inherit; margin-top: 0;'>", h(.("Welcome to Enhanced Data Quality Assessment!")), "</h3>",
                "<p><strong>", h(.("Comprehensive data quality analysis with visual exploration capabilities")), "</strong></p>",
                "<p>", h(.("Includes visual data exploration through the {pkg} package"), pkg = "<strong>visdat</strong>"), "</p>",
                "<h4 style='color: inherit;'>", h(.("Quick Start:")), "</h4>",
                "<ol>",
                li(.("Select Variables:"), .("Choose one or more variables to assess")),
                li(.("Configure Analysis:"), .("Enable duplicate detection, missing value analysis")),
                li(.("Visual Exploration:"), .("Use visdat for visual data quality assessment")),
                li(.("Run Analysis:"), .("Get comprehensive data quality insights")),
                "</ol>",
                "<h4 style='color: inherit;'>", h(.("Analysis Features:")), "</h4>",
                "<ul>",
                li(.("Missing Value Analysis:"), .("Patterns and statistical summaries")),
                li(.("Duplicate Detection:"), .("Row and value-level duplicate analysis")),
                li(.("Data Completeness:"), .("Complete cases across variables")),
                li(.("Visual Data Overview:"), .("visdat integration for visual exploration")),
                li(.("Data Type Analysis:"), .("Automatic type detection and validation")),
                "</ul>",
                "</div>"
            ))
            return()
        } else {
            self$results$todo$setContent("")
        }

        # Validate that the dataset contains rows (rendered as styled HTML in todo).
        if (nrow(self$data) == 0) {
            self$results$todo$setContent(paste0(
                "<div style='padding: 15px; background-color: rgba(216, 33, 50, 0.18); border-left: 4px solid #dc3545; color: inherit; border-radius: 5px;'><strong>",
                .("Error"), ":</strong> ",
                .("Dataset contains no rows. Please provide data with at least one observation."),
                "</div>"
            ))
            return()
        }

        dataset <- self$data

        # Determine variables to analyze
        if (length(self$options$vars) > 0) {
            # Use raw variable names from self$options$vars for subsetting.
            # jmvcore::composeTerm is typically for constructing formulas, not for direct dataframe subsetting,
            # as it can add backticks that might prevent correct column selection.
            var_list <- self$options$vars

            # Validate that all requested variables exist in the dataset
            missing_vars <- var_list[!var_list %in% names(dataset)]
            if (length(missing_vars) > 0) {
                missing_safe <- paste(vapply(missing_vars, htmltools::htmlEscape, character(1)), collapse = ", ")
                self$results$todo$setContent(paste0(
                    "<div style='padding: 15px; background-color: rgba(216, 33, 50, 0.18); border-left: 4px solid #dc3545; color: inherit; border-radius: 5px;'><strong>",
                    .("Error"), ":</strong> ",
                    .fmt(.("Variables not found in dataset: {vars}. Please check variable names and try again."), vars = missing_safe),
                    "</div>"
                ))
                return()
            }

            # Safely extract columns and normalize explicit NA factor levels
            analysis_data <- private$.normalizeFactorNA(dataset[, var_list, drop = FALSE])
        }

        quality_results <- list()
        summary_rows <- list()

        # Helper to record per-variable summary for structured HTML
        add_summary_row <- function(var, data_vec) {
            n_total <- length(data_vec)
            n_missing <- sum(is.na(data_vec))
            missing_pct <- if (n_total > 0) round(n_missing / n_total * 100, 1) else NA
            n_nonmiss <- n_total - n_missing
            n_unique <- length(unique(jmvcore::naOmit(data_vec)))
            dup_pct <- if (n_nonmiss > 0) round((n_nonmiss - n_unique) / n_nonmiss * 100, 1) else NA
            vtype <- paste(class(data_vec), collapse = "/")

            near_zero_var <- FALSE
            high_card <- FALSE
            outlier_n <- NA
            # Constant = a single observed value, for numeric and categorical
            # alike. This detects EXACTLY constant variables, not "near-zero
            # variance" in the caret::nearZeroVar sense: a variable with
            # sd = 1e-9 - genuinely degenerate and quite capable of breaking a
            # model - is not flagged, because any absolute SD cut-off is
            # scale-dependent (metres vs millimetres gives SDs 1000x apart). A
            # proper frequency-ratio / percent-unique screen would be a new
            # feature. The former numeric rule (sd < .Machine$double.eps) left
            # a single non-missing value unflagged (sd is NA) while the
            # categorical rule flagged the same shape.
            near_zero_var <- n_nonmiss > 0 && n_unique <= 1
            if (is.numeric(data_vec)) {
                # High cardinality is expected/normal for continuous numeric
                # variables (e.g. tumor size, lab values), so it is only flagged
                # for non-numeric (ID-like / categorical) variables below to
                # reduce false alarms.
                if (n_nonmiss > 10) {
                    q <- stats::quantile(data_vec, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE)
                    iqr <- q[2] - q[1]
                    if (!is.na(iqr) && is.finite(iqr)) {
                        lower <- q[1] - 1.5 * iqr
                        upper <- q[2] + 1.5 * iqr
                        scale_ref <- max(abs(q[1]), abs(q[2]), abs(iqr))
                        eps <- if (scale_ref > 0) 64 * .Machine$double.eps * scale_ref else 0
                        outlier_n <- sum(data_vec < (lower - eps) | data_vec > (upper + eps), na.rm = TRUE)
                    } else {
                        outlier_n <- NA_integer_
                    }
                }
            } else if (is.factor(data_vec) || is.character(data_vec)) {
                high_card <- n_unique > 50 && n_unique > 0.5 * n_nonmiss
            }

            # Return the row; the caller appends it (avoids `<<-` into the
            # enclosing scope while keeping identical behaviour).
            return(data.frame(
                variable = var,
                type = vtype,
                n = n_total,
                missing = n_missing,
                missing_pct = missing_pct,
                unique = n_unique,
                dup_pct = dup_pct,
                near_zero_var = near_zero_var,
                high_card = high_card,
                outlier_n = outlier_n,
                # An outlier COUNT cannot be read without the sample size behind
                # it: Tukey's 1.5xIQR rule puts about 0.7% of normally
                # distributed observations outside the fences, so 7 outliers in
                # n=1000 is expected while 3 in n=15 is 20% of the data.
                outlier_pct = if (!is.na(outlier_n) && n_nonmiss > 0) {
                    round(outlier_n / n_nonmiss * 100, 1)
                } else {
                    NA
                },
                stringsAsFactors = FALSE
            ))
        }

        # Pre-compute per-variable summaries for downstream reporting.
        # .checkpoint() lets jamovi cancel a wide-table scan instead of freezing.
        for (nm in names(analysis_data)) {
            private$.checkpoint()
            summary_rows[[length(summary_rows) + 1]] <- add_summary_row(nm, analysis_data[[nm]])
        }

        # Check for high missingness (>50%)
        high_missing_vars <- vapply(summary_rows, function(r) {
            if (private$.missingAbove(r, 50)) r$variable else NA_character_
        }, character(1))
        high_missing_vars <- high_missing_vars[!is.na(high_missing_vars)]

        # Total sample size (used for small-sample checks and downstream reporting)
        n_total <- nrow(analysis_data)

        # Check for constant (zero variance), high cardinality, and severe outliers (>5%)
        near_zero_vars <- vapply(summary_rows, function(r) {
            if (isTRUE(r$near_zero_var)) r$variable else NA_character_
        }, character(1))
        near_zero_vars <- near_zero_vars[!is.na(near_zero_vars)]

        high_card_vars <- vapply(summary_rows, function(r) {
            if (isTRUE(r$high_card)) r$variable else NA_character_
        }, character(1))
        high_card_vars <- high_card_vars[!is.na(high_card_vars)]

        high_outlier_vars <- vapply(summary_rows, function(r) {
            n_nonmiss_r <- r$n - r$missing
            if (!is.na(r$outlier_n) && n_nonmiss_r > 0 &&
                (r$outlier_n * 100 > n_nonmiss_r * 5 + 64 * .Machine$double.eps * max(1, n_nonmiss_r * 5))) {
                r$variable
            } else {
                NA_character_
            }
        }, character(1))
        high_outlier_vars <- high_outlier_vars[!is.na(high_outlier_vars)]

        # Surface critical warnings in the `text` output so they persist even
        # when the plain-language summary and recommendations panels are toggled off.
        critical_warnings <- character(0)
        if (length(high_missing_vars) > 0) {
            critical_warnings <- c(critical_warnings, paste0(
                "<strong>", h(.("High missingness (>50%):")), "</strong> ",
                esc(paste(high_missing_vars, collapse = ", "))))
        }
        if (length(near_zero_vars) > 0) {
            critical_warnings <- c(critical_warnings, paste0(
                "<strong>", h(.("Constant (zero variance):")), "</strong> ",
                esc(paste(near_zero_vars, collapse = ", "))))
        }
        if (n_total < 20) {
            critical_warnings <- c(critical_warnings, paste0(
                "<strong>", h(.("Very small sample size (n={n}):"), n = n_total), "</strong> ",
                h(.("estimates may be unstable"))))
        }
        if (length(critical_warnings) > 0) {
            quality_results$critical_warnings <- paste0(
                "<div style='background-color: rgba(255, 202, 33, 0.23); padding: 15px; border-left: 4px solid #ffc107; border-radius: 5px; color: inherit;'>",
                "<h4 style='margin-top: 0; color: inherit;'>", h(.("Critical Data Quality Warnings")), "</h4>",
                "<ul style='margin-bottom: 0;'><li>",
                paste(critical_warnings, collapse = "</li><li>"),
                "</li></ul></div>"
            )
        }

        # Missing value analysis
        if (self$options$check_missing) {
            # OPTIMIZED: Extract directly from summary_rows instead of re-iterating
            missing_summary <- setNames(
                vapply(summary_rows, function(row) {
                    h(.("Missing: {missing}/{n} ({pct}%)"),
                      missing = row$missing, n = row$n, pct = row$missing_pct)
                }, character(1)),
                vapply(summary_rows, function(r) r$variable, character(1))
            )

            # Case-level missingness distribution
            case_missing <- rowSums(is.na(analysis_data))
            case_summary <- h(
                .("Case-level missing: median {median}, mean {mean}, max {max} (of {nvars} vars)"),
                median = sprintf("%.1f", stats::median(case_missing)),
                mean = sprintf("%.1f", mean(case_missing)),
                max = as.integer(max(case_missing)),
                nvars = ncol(analysis_data))

            private$.checkpoint()
            mcar_msg <- private$.mcarTestMessage(analysis_data)

            # Threshold flagging
            threshold <- self$options$missing_threshold_visual
            flags <- vapply(summary_rows, function(row) {
                if (private$.missingAbove(row, threshold)) row$variable else NA_character_
            }, character(1))
            flags <- flags[!is.na(flags)]

            flag_html <- if (length(flags) > 0) {
                paste0("<p><strong>", h(.("Variables exceeding {threshold}% missing:"), threshold = threshold),
                       "</strong> ", esc(paste(flags, collapse = ", ")), "</p>")
            } else {
                ""
            }

            quality_results$missing <- paste0(
                "<h4>", h(.("Missing Value Analysis")), "</h4>",
                paste(esc(names(missing_summary)), missing_summary, sep = ": ", collapse = "<br>"),
                "<br>", case_summary,
                "<br>", esc(mcar_msg),
                flag_html
            )
        }

        # Initialize duplicate_rows and na_dup_rows (set if duplicate analysis runs)
        duplicate_rows <- NA
        na_dup_rows <- 0L

        # Duplicate analysis
        if (self$options$check_duplicates) {
            if (isTRUE(self$options$row_level_duplicates)) {
                # When only one variable is selected, explain that multi-column row
                # signatures need >=2 variables, while still applying true row-level
                # duplicate semantics (counting repeated NA rows consistently with
                # multi-variable row mode).
                if (length(var_list) <= 1L) {
                    quality_results$duplicate_mode_note <- paste0(
                        "<div style='background-color: rgba(33, 144, 246, 0.11); color: inherit; padding: 10px; ",
                        "border-left: 4px solid #2196f3; border-radius: 4px; margin-bottom: 10px;'>",
                        h(.("Row-level duplicate analysis needs at least two variables to compare multi-column row signatures. With one variable selected, the row-level count below counts repeated values including repeated missing (NA) entries (unlike value-level mode, which excludes NAs). Select more variables to compare full row signatures.")),
                        "</div>")
                }

                # Check for duplicate rows across all selected variables
                total_rows <- nrow(analysis_data)
                dup_idx <- duplicated(analysis_data)
                duplicate_rows <- sum(dup_idx)
                unique_rows <- total_rows - duplicate_rows
                duplicate_pct <- round(duplicate_rows / total_rows * 100, 1)
                na_dup_rows <- sum(dup_idx & rowSums(is.na(analysis_data)) > 0L)

                # Identify top duplicated row signatures
                dup_keys <- ""
                if (duplicate_rows > 0) {
                    # Pasting every row into a signature and tabulating it is the
                    # most expensive step here on a large registry export.
                    private$.checkpoint()
                    # unname() is load bearing: lapply() preserves column names, so a
                    # selected column called `sep`, `collapse`, or `recycle0` would be
                    # matched as a formal argument of paste() instead of a value vector.
                    # Group by integer-coded tuples, not delimiter-bearing values.
                    row_keys <- do.call(paste, c(unname(lapply(analysis_data, function(x) {
                        match(x, unique(x))
                    })), sep = ":"))
                    group_id <- match(row_keys, unique(row_keys))
                    first_rows <- which(!duplicated(group_id))
                    patterns <- do.call(paste, c(unname(lapply(analysis_data, function(x) {
                        values <- as.character(x[first_rows])
                        if (any(grepl("||", values, fixed = TRUE), na.rm = TRUE))
                            values <- encodeString(values, quote = '"')
                        values
                    })), sep = "||"))
                    key_freq <- data.frame(Var1 = patterns, Freq = tabulate(group_id))
                    key_freq <- key_freq[key_freq$Freq > 1, ]
                    key_freq <- key_freq[order(-key_freq$Freq), ]
                    top_keys <- head(key_freq, 5)
                    top_lines <- vapply(seq_len(nrow(top_keys)), function(i) {
                        h(.("{pattern} (n={n})"),
                          pattern = esc(as.character(top_keys$Var1[i])),
                          n = top_keys$Freq[i])
                    }, character(1))
                    dup_keys <- paste0("<br><em>", h(.("Top duplicated patterns (first 5):")), "</em><br>",
                                       paste(top_lines, collapse = "<br>"))
                }

                na_dup_note <- if (na_dup_rows > 0L) {
                    paste0(
                        "<p style='margin-top: 8px; font-size: 0.9em; color: inherit; opacity: 0.85;'>",
                        "<em>", h(.("Missing-Value Duplicate Note:")), "</em> ",
                        h(.("{na_dups} of the {dups} duplicate row(s) contain missing values (NA). Distinct patients who share the same unmeasured fields match as duplicate rows; verify patient identifiers before deduplicating."),
                          na_dups = na_dup_rows, dups = duplicate_rows),
                        "</p>"
                    )
                } else {
                    ""
                }

                quality_results$duplicates <- paste0(
                    "<h4>", h(.("Duplicate Row Analysis")), "</h4>",
                    h(.("Total rows: {n}"), n = total_rows), "<br>",
                    h(.("Unique rows: {n}"), n = unique_rows), "<br>",
                    h(.("Duplicate rows: {n} ({pct}%)"), n = duplicate_rows, pct = duplicate_pct),
                    dup_keys,
                    na_dup_note
                )
            } else {
                # Check for duplicates within each variable, read from the
                # per-variable profile already computed above (non-missing minus
                # unique) rather than re-scanning every column. The total feeds
                # the plain-language summary and recommendations so they report
                # a non-zero count in value-level mode.
                dup_counts <- vapply(summary_rows, function(r) (r$n - r$missing) - r$unique, integer(1))
                duplicate_rows <- sum(dup_counts)

                dup_summary <- setNames(
                    vapply(seq_along(summary_rows), function(i) {
                        r <- summary_rows[[i]]
                        if (is.na(r$dup_pct)) {
                            h(.("Unique: {unique}, Duplicates: {dups} (N/A - no non-missing values)"),
                              unique = r$unique, dups = dup_counts[i])
                        } else {
                            h(.("Unique: {unique}, Duplicates: {dups} ({pct}% of non-missing)"),
                              unique = r$unique, dups = dup_counts[i], pct = r$dup_pct)
                        }
                    }, character(1)),
                    vapply(summary_rows, function(r) r$variable, character(1))
                )

                quality_results$duplicates <- paste0(
                    "<h4>", h(.("Duplicate Value Analysis")), "</h4>",
                    paste(esc(names(dup_summary)), dup_summary, sep = ": ", collapse = "<br>"),
                    "<p style='margin-top: 10px; font-size: 0.9em; color: inherit; opacity: 0.75;'>",
                    "<em>", h(.("Interpretation Note:")), "</em> ",
                    h(.("For categorical variables with few unique levels (e.g., 'Gender', 'Status'), a high number of 'Duplicates' often reflects data redundancy (many observations sharing the same valid value), not necessarily data errors. For identifier variables (e.g., 'Patient ID'), duplicates would typically indicate errors.")),
                    "</p>"
                )
            }
        }

        # Complete cases analysis
        if (length(var_list) > 1) {
            complete_cases <- sum(complete.cases(analysis_data))
            total_cases <- nrow(analysis_data)
            complete_pct <- round(complete_cases / total_cases * 100, 1)

            quality_results$completeness <- paste0(
                "<h4>", h(.("Data Completeness")), "</h4>",
                h(.("Complete cases: {complete}/{total} ({pct}%)"),
                  complete = complete_cases, total = total_cases, pct = complete_pct)
            )
        }

        # visdat Visual Analysis - Individual plot options
        if (self$options$plot_data_overview || self$options$plot_missing_patterns ||
            self$options$plot_data_types) {
            if (!requireNamespace("visdat", quietly = TRUE)) {
                private$.addNotice(
                    "WARNING",
                    .("Visual plots unavailable"),
                    .("The requested visual data quality plots cannot be drawn because the visdat package is not installed on this computer. All numeric checks above - missing values, duplicates, constant variables and outliers - are complete and unaffected. To get the plots, install the package with install.packages('visdat') and re-run the analysis; otherwise switch the plot options off to hide the empty plot areas.")
                )
            }
            # One argument: .generate_visdat_analysis() builds its narrative from the
            # data and the plot options alone. It was briefly called with a second
            # `summary_rows` argument, which made every plot option abort .run() with
            # "unused argument (summary_rows)".
            visdat_results <- private$.generate_visdat_analysis(analysis_data)
            quality_results$visual <- visdat_results
        }

        # Populate native Variable Quality Summary Table (guide §26)
        if (length(summary_rows) > 0) {
            qs <- self$results$qualitySummary
            existing_keys <- unlist(qs$rowKeys)
            for (r in summary_rows) {
                n_total <- as.integer(r$n)
                n_miss <- as.integer(r$missing)
                n_nonmiss <- n_total - n_miss
                n_uniq <- as.integer(r$unique)
                miss_prop <- if (n_total > 0L) n_miss / n_total else ""
                dup_prop <- if (n_nonmiss > 0L) (n_nonmiss - n_uniq) / n_nonmiss else ""
                out_n <- if (!is.na(r$outlier_n)) as.integer(r$outlier_n) else ""
                out_prop <- if (!is.na(r$outlier_n) && n_nonmiss > 0L) r$outlier_n / n_nonmiss else ""
                vals <- list(
                    variable = as.character(r$variable),
                    type = as.character(r$type),
                    n = n_total,
                    missing = n_miss,
                    missing_pct = miss_prop,
                    unique = n_uniq,
                    dup_pct = dup_prop,
                    constant = if (isTRUE(r$near_zero_var)) .("Yes") else .("No"),
                    high_card = if (isTRUE(r$high_card)) .("Yes") else .("No"),
                    outliers = out_n,
                    outlier_pct = out_prop
                )
                if (r$variable %in% existing_keys) {
                    qs$setRow(rowKey = r$variable, values = vals)
                } else {
                    qs$addRow(rowKey = r$variable, values = vals)
                }
            }
            qs$setNote("flags", paste(
                .("Flags: constant (zero-variance) variables, high cardinality (many unique values), and IQR-based outlier counts for numeric variables."),
                .("The constant flag identifies variables with no variation at all; it does not screen for the broader near-zero variance case (very low but non-zero variation), for which caret::nearZeroVar() is the appropriate tool."),
                .("The high-cardinality flag is applied to categorical and text variables only (>50 unique values and >50% of non-missing observations); numeric, date/time, and logical variables are deliberately not flagged."),
                .("A high %Duplicates is expected for categorical variables with few levels (a binary variable in n=500 reads about 99.6%) and only signals a problem for identifier variables."),
                .fmt(.("Read %Outliers rather than the raw count: under Tukey's 1.5{times}IQR rule (computed with Hyndman-Fan type-7 quartiles, which can differ from boxplot hinges in small samples), about 0.7% of normally distributed observations fall outside the fences (the expected proportion does not grow with sample size, though it is estimated imprecisely in small samples, and the rule is not applied at all to variables with 10 or fewer non-missing values)."), times = "\u00d7")
            ))
        }

        # Combine all results and hide the HTML summary block when nothing populated it
        final_results <- paste(unlist(quality_results), collapse = "<br><br>")
        self$results$text$setContent(final_results)
        self$results$text$setVisible(nzchar(final_results))

        # library-audit 2026-09-16 ClinicoPathDescriptives [LOW]: the visdat plots draw every cell of the
        #   selection, so state holds the variable names, not the rows (state is saved in the .omv); each
        #   renderer rebuilds the frame from self$data, which jamovi re-reads for it (requiresData: true).
        plotData <- list(
            vars = var_list,
            threshold = self$options$missing_threshold_visual
        )

        if (self$options$plot_data_overview) {
            private$.checkpoint()
            self$results$plotDataOverview$setState(plotData)
        }

        if (self$options$plot_missing_patterns) {
            private$.checkpoint()
            self$results$plotMissingPatterns$setState(plotData)
        }

        if (self$options$plot_data_types) {
            private$.checkpoint()
            # visdat::vis_guess() type-guesses every individual CELL, so its cost
            # is proportional to rows x columns and it runs on the render thread
            # where nothing can cancel it. Above this size the plot is replaced by
            # an explanation rather than freezing jamovi.
            n_cells <- nrow(analysis_data) * ncol(analysis_data)
            if (n_cells > 2e5) {
                # Plain text: it is drawn with geom_text, not rendered as HTML.
                plotData$skip_message <- .fmt(
                    .("The data types plot was not drawn because the selection is too large: {rows} rows x {cols} variables is {cells} cells, and this plot guesses a type for every cell individually (the limit is 200,000 cells). Nothing else in the report is affected - the 'Type' column of the Variable Quality Summary above reports each variable's storage type for the full selection. To see the plot, select fewer variables or apply a row filter, then run again."),
                    rows = nrow(analysis_data),
                    cols = ncol(analysis_data),
                    # base:: is REQUIRED here: `@import jmvcore` brings
                    # jmvcore::format into this namespace, which masks
                    # base::format and silently swallows big.mark/scientific.
                    cells = base::format(n_cells, big.mark = ",", scientific = FALSE)
                )
            }
            self$results$plotDataTypes$setState(plotData)
        }

        # Generate clinical summaries if requested
        if (self$options$showSummary) {
            private$.generateSummary(
                summary_rows, n_total, high_missing_vars, near_zero_vars,
                duplicate_rows, high_card_vars, high_outlier_vars
            )
        }

        if (self$options$showRecommendations) {
            private$.generateRecommendations(
                summary_rows, n_total, high_missing_vars, near_zero_vars,
                duplicate_rows, high_card_vars, high_outlier_vars, na_dup_rows
            )
        }

        if (self$options$showExplanations) {
            private$.generateExplanations()
        }

    },

    .generate_visdat_analysis = function(data) {
        # Generate visdat analysis based on individual plot selections

        # Safely require visdat
        if (!requireNamespace("visdat", quietly = TRUE)) {
            return(paste0(
                "<div style='background-color: rgba(255, 202, 33, 0.23); padding: 15px; border-left: 4px solid #ffc107; margin: 10px 0; color: inherit;'>",
                "<strong> Warning:</strong> visdat package not installed. Visual exploration disabled.<br>",
                "Install via: <code>install.packages('visdat')</code>",
                "</div>"
            ))
        }

        missing_threshold <- self$options$missing_threshold_visual

        # Determine which analyses are enabled
        enabled_analyses <- c()
        if (self$options$plot_data_overview) enabled_analyses <- c(enabled_analyses, "Data Overview")
        if (self$options$plot_missing_patterns) enabled_analyses <- c(enabled_analyses, "Missing Patterns")
        if (self$options$plot_data_types) enabled_analyses <- c(enabled_analyses, "Data Types")

        # Generate visual analysis summary
        header_html <- paste0(
            "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; margin-bottom: 20px; color: inherit;'>",
            "<h3 style='color: #1976d2; margin-top: 0;'>Visual Data Exploration (visdat)</h3>",
            "<p>Visual data quality assessment via visdat (Tierney, 2017, Journal of Open Source Software)</p>",
            "<p><strong>Enabled Analyses:</strong> ", paste(enabled_analyses, collapse = ", "), "</p>",
            "</div>"
        )

        # Populate native Visual Analysis Overview Table (guide §26)
        n_vars <- as.integer(ncol(data))
        n_obs <- as.integer(nrow(data))
        missing_vars <- as.integer(sum(sapply(data, function(x) any(is.na(x)))))
        complete_vars <- as.integer(n_vars - missing_vars)

        vo <- self$results$visualOverview
        vo_keys <- unlist(vo$rowKeys)
        fill_vo <- function(key, metric, count, details = "") {
            vals <- list(metric = metric, count = as.integer(count), details = details)
            if (key %in% vo_keys) vo$setRow(rowKey = key, values = vals)
            else vo$addRow(rowKey = key, values = vals)
        }
        fill_vo("variables", .("Variables"), n_vars)
        fill_vo("observations", .("Observations"), n_obs)
        fill_vo("missing_vars", .("Variables with Missing"), missing_vars,
                details = paste0(missing_vars, " / ", n_vars))
        fill_vo("complete_vars", .("Complete Variables"), complete_vars,
                details = paste0(complete_vars, " / ", n_vars))

        # Analysis insights based on enabled plots
        insights_html <- private$.generate_visdat_insights(data, missing_threshold)

        return(paste0(header_html, insights_html))
    },

    .generate_visdat_insights = function(data, threshold) {
        # Generate insights based on enabled plot types

        insights_html <- paste0(
            "<div style='background-color: rgba(255, 203, 33, 0.14); padding: 15px; border-radius: 8px; margin-bottom: 15px; color: inherit;'>",
            "<h4 style='color: #f57f17; margin-top: 0;'>Visual Analysis Insights</h4>"
        )

        if (self$options$plot_data_overview) {
            # Data overview insights
            # Collapse multiple classes into single string to avoid length mismatch errors
            var_types <- sapply(data, function(x) paste(class(x), collapse = "/"))
            type_summary <- table(var_types)

            insights_html <- paste0(insights_html,
                "<p><strong>Data Type Distribution:</strong></p>",
                "<ul>"
            )

            for (type in names(type_summary)) {
                insights_html <- paste0(insights_html,
                    "<li><strong>", type, ":</strong> ", type_summary[type], " variables</li>"
                )
            }
            insights_html <- paste0(insights_html, "</ul>")
        }

        if (self$options$plot_missing_patterns) {
            # Missing pattern insights using the exact same tolerance-safe helper
            missing_counts <- vapply(data, function(x) sum(is.na(x)), integer(1))
            vars_above_threshold <- sum(vapply(missing_counts, function(mc) {
                private$.missingAbove(list(n = nrow(data), missing = mc), threshold)
            }, logical(1)))

            insights_html <- paste0(insights_html,
                "<p><strong>Missing Value Patterns:</strong></p>",
                "<ul>",
                "<li>Variables above ", threshold, "% missing threshold: ", vars_above_threshold, "</li>",
                "<li>Total missing values: ", sum(missing_counts), "</li>",
                "</ul>"
            )
        }

        if (self$options$plot_data_types) {
            # Storage class summary across ALL selected variables (sum always == ncol(data));
            # see Data Types plot below for cell-level vis_guess() type inference.
            char_vars <- sum(vapply(data, is.character, logical(1)))
            numeric_vars <- sum(vapply(data, is.numeric, logical(1)))
            factor_vars <- sum(vapply(data, is.factor, logical(1)))
            date_vars <- sum(vapply(data, function(x) inherits(x, c("Date", "POSIXt")), logical(1)))
            logical_vars <- sum(vapply(data, is.logical, logical(1)))
            other_vars <- ncol(data) - (char_vars + numeric_vars + factor_vars + date_vars + logical_vars)

            type_items <- paste0(
                "<li>Character variables: ", char_vars, " (may need conversion)</li>",
                "<li>Numeric variables: ", numeric_vars, " (ready for analysis)</li>",
                "<li>Factor variables: ", factor_vars, " (categorical analysis ready)</li>",
                "<li>Date/Time variables: ", date_vars, "</li>",
                "<li>Logical variables: ", logical_vars, "</li>",
                if (other_vars > 0L) paste0("<li>Other variable types: ", other_vars, "</li>") else ""
            )

            insights_html <- paste0(insights_html,
                "<p><strong>Type Detection Results (Storage Types; see vis_guess plot below for cell-level inference):</strong></p>",
                "<ul>",
                type_items,
                "</ul>"
            )
        }

        # Add recommendations
        insights_html <- paste0(insights_html,
            "<p><strong>Recommendations:</strong></p>",
            "<ul>",
            "<li>Review visual plots below for detailed patterns</li>",
            "<li>Address missing value issues before analysis</li>",
            "<li>Validate data types match analysis requirements</li>",
            "</ul>",
            "</div>"
        )

        return(insights_html)
    },

    # The selection a visdat plot draws: the same columns .run() analysed, rebuilt from self$data
    # (requiresData: true), with explicit NA factor levels normalized identically to .run().
    .visdatFrame = function(plotData) {
        if (is.null(plotData) || length(plotData$vars) == 0 || is.null(self$data)) return(NULL)
        if (!all(plotData$vars %in% names(self$data))) return(NULL)
        d <- private$.normalizeFactorNA(as.data.frame(self$data[, plotData$vars, drop = FALSE]))
        if (nrow(d) == 0) NULL else d
    },

    .plotDataOverview = function(image, ggtheme, theme, ...) {
        # Get plot state
        plotData <- image$state
        if (is.null(plotData)) {
            return(FALSE)
        }

        plotFrame <- private$.visdatFrame(plotData)
        if (is.null(plotFrame)) {
            return(FALSE)
        }

        # Check if visdat package is available
        if (!requireNamespace("visdat", quietly = TRUE)) {
            return(FALSE)
        }

        tryCatch({
            # Create data overview plot
            plot <- .quietly(visdat::vis_dat(plotFrame)) +
                ggtheme +
                ggplot2::theme(
                    axis.text.x = ggplot2::element_text(
                        angle = 45,
                        hjust = 0,
                        vjust = 0.5,
                        margin = ggplot2::margin(t = 5)
                    ),
                    plot.margin = ggplot2::margin(t = 5, r = 5, b = 40, l = 5)
                )

            print(plot)
            return(TRUE)

        }, error = function(e) {
            private$.placeholderPlot(.fmt(
                .("The data overview plot could not be drawn for the {n} selected variable(s). Every other data quality check above is unaffected - only this picture is missing. This usually means one of the selected variables has a type the overview cannot display, such as a wide free-text field, a date/time column or a list column. Try removing those variables from the selection, or turn off 'Data overview plot' and read the Variable Quality Summary table instead. Technical detail: {detail}"),
                n = ncol(plotFrame), detail = conditionMessage(e)
            ))
        })
    },

    .plotMissingPatterns = function(image, ggtheme, theme, ...) {
        # Get plot state
        plotData <- image$state
        if (is.null(plotData)) {
            return(FALSE)
        }

        plotFrame <- private$.visdatFrame(plotData)
        if (is.null(plotFrame)) {
            return(FALSE)
        }

        # Check if visdat package is available
        if (!requireNamespace("visdat", quietly = TRUE)) {
            return(FALSE)
        }

        tryCatch({
            # Create missing patterns plot
            # Note: visdat::vis_miss doesn't have threshold highlighting capability
            # It shows all missing values with sort_miss option
            plot <- .quietly(visdat::vis_miss(
                plotFrame,
                sort_miss = TRUE,  # Sort by missingness for clarity
                show_perc = TRUE,  # Show percentage missing
                show_perc_col = TRUE  # Show percentage by column
            )) +
                ggplot2::labs(
                    subtitle = .fmt(.("Missing value patterns (threshold for warnings: {threshold}%)"), threshold = plotData$threshold)
                ) +
                ggtheme +
                ggplot2::theme(
                    axis.text.x = ggplot2::element_text(
                        angle = 45,
                        hjust = 0,
                        vjust = 0.5,
                        margin = ggplot2::margin(t = 5)
                    ),
                    plot.margin = ggplot2::margin(t = 5, r = 5, b = 40, l = 5)
                )

            print(plot)
            return(TRUE)

        }, error = function(e) {
            private$.placeholderPlot(.fmt(
                .("The missing-values pattern plot could not be drawn for the {n} selected variable(s). The missing-value counts and percentages in the summary table above are unaffected - only this picture is missing, so you cannot see how the gaps line up across variables. This usually means a selected variable has a type the plot cannot display, or that no value is missing at all. Try removing wide free-text or date variables from the selection and running again. Technical detail: {detail}"),
                n = ncol(plotFrame), detail = conditionMessage(e)
            ))
        })
    },

    .plotDataTypes = function(image, ggtheme, theme, ...) {
        # Get plot state
        plotData <- image$state

        if (is.null(plotData)) {
            return(FALSE)
        }

        # .run() refused this plot on size grounds; say so where the user is looking
        if (!is.null(plotData$skip_message)) {
            return(private$.placeholderPlot(plotData$skip_message))
        }

        plotFrame <- private$.visdatFrame(plotData)
        if (is.null(plotFrame)) {
            return(FALSE)
        }

        # Check if visdat package is available
        if (!requireNamespace("visdat", quietly = TRUE)) {
            return(FALSE)
        }

        tryCatch({
            # Create data types plot
            plot <- .quietly(visdat::vis_guess(plotFrame)) +
                ggtheme +
                ggplot2::theme(
                    axis.text.x = ggplot2::element_text(
                        angle = 45,
                        hjust = 0,
                        vjust = 0.5,
                        margin = ggplot2::margin(t = 5)
                    ),
                    plot.margin = ggplot2::margin(t = 5, r = 5, b = 40, l = 5)
                )

            print(plot)
            return(TRUE)

        }, error = function(e) {
            private$.placeholderPlot(.fmt(
                .("The data types plot could not be drawn for the {n} selected variable(s). The 'Type' column of the Variable Quality Summary table above still reports each variable's storage type - only this value-by-value guess is missing. Guessing types cell by cell is also slow on large tables, so this can fail on very wide or very long data. Try selecting fewer variables, or turn off 'Data types plot' and use the summary table instead. Technical detail: {detail}"),
                n = ncol(plotFrame), detail = conditionMessage(e)
            ))
        })
    },

    .generateSummary = function(summary_rows, n_total, high_missing_vars, near_zero_vars,
                                duplicate_rows, high_card_vars = character(0),
                                high_outlier_vars = character(0)) {
        # Generate plain-language summary of data quality assessment

        n_vars_analyzed <- length(summary_rows)
        threshold <- self$options$missing_threshold_visual

        # Identify the single worst variable for missingness using UNROUNDED
        # proportions (VAL-dataquality-04) so 50.04% always beats 49.96% and
        # agrees with high_missing_vars.
        miss_props <- vapply(summary_rows, function(r) {
            if (r$n > 0) r$missing / r$n else 0
        }, numeric(1))
        worst_idx <- if (length(miss_props) > 0) which.max(miss_props) else integer(0)
        worst_missing_var <- if (length(worst_idx) > 0) summary_rows[[worst_idx]]$variable else NA_character_
        max_missing_pct_exact <- if (length(worst_idx) > 0) miss_props[worst_idx] * 100 else 0
        max_missing_pct_str <- if (max_missing_pct_exact > 50 && round(max_missing_pct_exact, 1) == 50) {
            sprintf("%.2f%%", max_missing_pct_exact)
        } else {
            sprintf("%.1f%%", max_missing_pct_exact)
        }

        # Get duplicate info
        dup_count <- if (!is.null(duplicate_rows) && !is.na(duplicate_rows)) duplicate_rows else 0
        row_level_dupes <- isTRUE(self$options$row_level_duplicates)
        dup_type <- if (row_level_dupes) "rows" else "values"

        # Count variables exceeding the user's own stated missingness tolerance
        vars_above_threshold <- sum(vapply(summary_rows, function(r) {
            private$.missingAbove(r, threshold)
        }, logical(1)))

        # Shared "no flags" criterion covering every flag raised in the summary
        # table and Recommended Actions (including high cardinality and >5% outliers).
        no_flags_raised <- length(high_missing_vars) == 0 &&
            vars_above_threshold == 0 &&
            (!row_level_dupes || dup_count == 0) &&
            length(near_zero_vars) == 0 &&
            length(high_card_vars) == 0 &&
            length(high_outlier_vars) == 0 &&
            n_total >= 30

        # Determine overall assessment. This describes what the checks found, not
        # whether the data are fit for any particular purpose.
        overall_assessment <- if (no_flags_raised) {
            "No quality flags raised by the checks that were run"
        } else if (n_total < 20 || length(high_missing_vars) > 0) {
            "Quality flags raised - see Recommended Actions below"
        } else {
            "Minor quality flags raised - see Recommended Actions below"
        }

        summary_html <- paste0(
            "<div style='background-color: rgba(33, 159, 43, 0.1); padding: 20px; border-radius: 8px; border-left: 5px solid #4caf50; color: inherit;'>",
            "<h3 style='color: #2e7d32; margin-top: 0;'> Plain-Language Summary</h3>",

            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<p style='font-size: 1.1em; line-height: 1.6;'>",
            sprintf("Analyzed <strong>%d variable%s</strong> from <strong>%d observation%s</strong>. ",
                    n_vars_analyzed, if (n_vars_analyzed == 1) "" else "s",
                    n_total, if (n_total == 1) "" else "s"),
            "</p>",

            "<h4 style='color: #2e7d32; margin-top: 15px;'>Key Findings:</h4>",
            "<ul style='line-height: 1.8;'>",

            # Missing data summary: emitted whenever check_missing is on OR any
            # missingness flag fired (VAL-dataquality-08), so Key Findings always
            # explains why Overall Assessment raised a flag.
            if (self$options$check_missing || vars_above_threshold > 0 || length(high_missing_vars) > 0) {
                paste0(
                    sprintf("<li><strong>Missing Data:</strong> %d variable%s exceed%s %g%% missing threshold",
                            vars_above_threshold,
                            if (vars_above_threshold == 1) "" else "s",
                            if (vars_above_threshold == 1) "s" else "",
                            threshold),
                    if (length(high_missing_vars) > 0 && !is.na(worst_missing_var)) {
                        sprintf(" (highest: <em>%s</em> at %s missing)",
                                htmltools::htmlEscape(worst_missing_var), max_missing_pct_str)
                    } else {
                        ""
                    },
                    "</li>"
                )
            } else {
                ""
            },

            # Duplicate summary
            if (self$options$check_duplicates) {
                sprintf("<li><strong>Duplicates:</strong> %d duplicate %s detected%s</li>",
                        dup_count, dup_type,
                        if (dup_count == 0) {
                            ""
                        } else if (row_level_dupes) {
                            " - review for data entry errors, valid repetitions, or shared missingness patterns"
                        } else {
                            " - expected for categorical variables; only diagnostic for identifier variables"
                        })
            } else {
                ""
            },

            # Constant variables flag
            if (length(near_zero_vars) > 0) {
                sprintf("<li><strong>Constant Variables:</strong> %d variable%s ha%s no variation at all (<em>%s</em>)</li>",
                        length(near_zero_vars),
                        if (length(near_zero_vars) == 1) "" else "s",
                        if (length(near_zero_vars) == 1) "s" else "",
                        paste(htmltools::htmlEscape(near_zero_vars), collapse = ", "))
            } else {
                ""
            },

            # High cardinality flag (categorical/text only)
            if (length(high_card_vars) > 0) {
                sprintf("<li><strong>High Cardinality:</strong> %d categorical/text variable%s flagged (<em>%s</em>)</li>",
                        length(high_card_vars),
                        if (length(high_card_vars) == 1) "" else "s",
                        paste(htmltools::htmlEscape(high_card_vars), collapse = ", "))
            } else {
                ""
            },

            # Severe outliers (>5% outside Tukey 1.5xIQR fences)
            if (length(high_outlier_vars) > 0) {
                sprintf("<li><strong>Outliers (&gt;5%%):</strong> %d numeric variable%s exceed 5%% outside Tukey 1.5\u00d7IQR fences (<em>%s</em>)</li>",
                        length(high_outlier_vars),
                        if (length(high_outlier_vars) == 1) "" else "s",
                        paste(htmltools::htmlEscape(high_outlier_vars), collapse = ", "))
            } else {
                ""
            },

            # Sample size assessment (rows; clustering caveat included)
            sprintf("<li><strong>Sample Size:</strong> n=%d ", n_total),
            if (n_total < 20) {
                "- very small, estimates may be unstable"
            } else if (n_total < 30) {
                "- small, use caution with complex analyses"
            } else if (n_total < 100) {
                "- adequate for basic analyses"
            } else {
                "- good for most statistical analyses"
            },
            " (counts rows; if multiple cores, slides, or visits exist per patient, effective sample size is the number of independent patients)</li>",

            "</ul>",
            "</div>",

            # Overall assessment box. Translucent tints (they composite to the
            # former #d1f2eb / #fff3cd over a white ground) plus an explicit
            # color: inherit, so the text stays readable in jamovi's dark theme.
            sprintf(
                "<div style='background-color: %s; color: inherit; padding: 15px; border-radius: 5px; border-left: 4px solid %s;'>",
                if (no_flags_raised) "rgba(25, 190, 155, 0.2)" else "rgba(255, 195, 5, 0.2)",
                if (no_flags_raised) "#00695c" else "#ff8f00"
            ),
            "<p style='margin: 0; font-weight: bold;'>Overall Assessment: ", overall_assessment, "</p>",
            "</div>",

            "<p style='margin-top: 15px; font-size: 0.9em; color: inherit; opacity: 0.75;'>",
            "<em> This summary is written in plain language for clinical documentation. ",
            "Copy this text for inclusion in study reports, quality control logs, or data management plans.</em>",
            "</p>",

            "</div>"
        )

        self$results$summary$setContent(summary_html)
    },

    .generateRecommendations = function(summary_rows, n_total, high_missing_vars, near_zero_vars,
                                        duplicate_rows, high_card_vars = character(0),
                                        high_outlier_vars = character(0), na_dup_rows = 0L) {
        # Generate actionable recommendations for addressing quality issues

        recs_html <- paste0(
            "<div style='background-color: rgba(255, 169, 33, 0.14); padding: 20px; border-radius: 8px; border-left: 5px solid #ff8f00; color: inherit;'>",
            "<h3 style='color: #e65100; margin-top: 0;'> Recommended Actions</h3>",

            "<p style='font-size: 1.05em; margin-bottom: 20px;'>",
            "Based on the quality assessment, here are specific actions to improve your data before analysis:",
            "</p>"
        )

        has_recommendations <- FALSE

        # High missingness recommendations
        if (length(high_missing_vars) > 0) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: #e65100; margin-top: 0;'> High Missingness (>50%)</h4>",
                "<p><strong>Variables affected:</strong> ", paste(htmltools::htmlEscape(high_missing_vars), collapse = ", "), "</p>",
                "<p><strong>Actions:</strong></p>",
                "<ol style='line-height: 1.8;'>",
                "<li><strong>Investigate root cause:</strong> Why is data missing? (not collected, measurement failure, data entry error)</li>",
                "<li><strong>Consider exclusion:</strong> Variables with >50% missing often provide limited information</li>",
                "<li><strong>If retaining, use imputation:</strong>",
                "<ul>",
                "<li>Multiple imputation (mice package): <code>mice::mice(data, m=50)</code> (uses variable-type-appropriate defaults such as pmm for numeric and logreg/polyreg for factors; White, Royston &amp; Wood 2011 recommend setting m at least equal to the percentage of incomplete cases)</li>",
                "<li>Review Little's MCAR test when available, but do not infer MAR solely from this test</li>",
                "<li>Report imputation method and sensitivity analysis in your manuscript</li>",
                "</ul></li>",
                "<li><strong>Alternative:</strong> Restrict to complete cases but report potential selection bias</li>",
                "</ol>",
                "<p style='background-color: rgba(255, 202, 33, 0.23); padding: 10px; border-radius: 4px; margin-top: 10px; color: inherit;'>",
                "<strong> Warning:</strong> Listwise deletion (complete-case analysis) with >50% missing can severely bias results. ",
                "Consult a statistician if you're uncertain about the best approach.",
                "</p>",
                "</div>"
            )
        }

        # Moderate missingness: above the user's flag threshold, up to 50%. The
        # lower bound used to be a fixed 10, so the summary and this panel could
        # flag different variables for the same data.
        threshold <- self$options$missing_threshold_visual
        moderate_missing_vars <- vapply(summary_rows, function(r) {
            if (private$.missingAbove(r, threshold) && !private$.missingAbove(r, 50)) {
                r$variable
            } else {
                NA_character_
            }
        }, character(1))
        moderate_missing_vars <- moderate_missing_vars[!is.na(moderate_missing_vars)]

        if (length(moderate_missing_vars) > 0) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                sprintf("<h4 style='color: #ff8f00; margin-top: 0;'> Moderate Missingness (%g-50%%)</h4>", threshold),
                "<p><strong>Variables affected:</strong> ", paste(htmltools::htmlEscape(moderate_missing_vars), collapse = ", "), "</p>",
                "<p><strong>Recommended approach:</strong></p>",
                "<ul style='line-height: 1.8;'>",
                "<li><strong>Preferred:</strong> Multiple imputation with sensitivity analysis</li>",
                "<li><strong>Complete-case analysis:</strong> Consider only when MCAR is substantively plausible; a non-significant Little's test does not prove MCAR</li>",
                "<li><strong>Report:</strong> Compare baseline characteristics between complete vs. incomplete cases</li>",
                "<li><strong>Document:</strong> State missingness mechanism and handling method in Methods section</li>",
                "</ul>",
                "</div>"
            )
        }

        # Duplicate recommendations
        dup_count <- if (!is.null(duplicate_rows) && !is.na(duplicate_rows)) duplicate_rows else 0
        if (dup_count > 0) {
            row_level_dupes <- isTRUE(self$options$row_level_duplicates)
            if (row_level_dupes)
                has_recommendations <- TRUE
            dup_type <- if (row_level_dupes) "duplicate rows" else "duplicate values"
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: #e65100; margin-top: 0;'> ", dup_count, " ", dup_type, " Detected</h4>",
                "<p><strong>Actions:</strong></p>",
                "<ol style='line-height: 1.8;'>",
                if (row_level_dupes) {
                    paste0(
                        "<li><strong>Review patient identifiers:</strong> Check if duplicates represent same patient (data entry error), repeated specimens/visits, or distinct patients sharing missing values (NA)</li>",
                        if (na_dup_rows > 0L) {
                            sprintf("<li><strong>Check missing-value matches:</strong> %d of the %d duplicate row(s) contain NA values; do not run <code>dplyr::distinct()</code> blindly or distinct patients with unmeasured fields will be dropped</li>", na_dup_rows, dup_count)
                        } else {
                            ""
                        },
                        "<li><strong>If same patient:</strong> Merge records, keeping most complete/recent data</li>",
                        "<li><strong>If different patients:</strong> Check for ID assignment errors or add patient ID to the selection before deduplicating</li>",
                        "<li><strong>Remove confirmed duplicates only:</strong> Use <code>dplyr::distinct()</code> after verifying patient identifiers</li>"
                    )
                } else {
                    paste0(
                        "<li><strong>For categorical variables:</strong> High duplicates are normal (e.g., many patients with 'Male' gender)</li>",
                        "<li><strong>For continuous variables:</strong> Investigate if duplicates are biologically plausible</li>",
                        "<li><strong>For ID variables:</strong> Duplicates likely indicate data errors - review source data</li>"
                    )
                },
                "</ol>",
                "</div>"
            )
        }

        # High cardinality recommendations (categorical/text variables)
        if (length(high_card_vars) > 0) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: #ff8f00; margin-top: 0;'> High-Cardinality Categorical/Text Variables</h4>",
                "<p><strong>Variables affected:</strong> ", paste(htmltools::htmlEscape(high_card_vars), collapse = ", "), "</p>",
                "<p><strong>Actions:</strong></p>",
                "<ul style='line-height: 1.8;'>",
                "<li><strong>Identifier or free-text fields:</strong> Exclude patient/specimen IDs and unstructured notes from statistical models</li>",
                "<li><strong>Sparse categories:</strong> Collapse rare levels before regression or cross-tabulation to avoid quasi-separation and excessive degrees of freedom</li>",
                "<li><strong>Check spelling/formatting:</strong> High cardinality can stem from inconsistent capitalization or trailing spaces</li>",
                "</ul>",
                "</div>"
            )
        }

        # Severe outlier (>5%) recommendations
        if (length(high_outlier_vars) > 0) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: #ff8f00; margin-top: 0;'> Elevated Outlier Proportion (&gt;5% Outside Tukey 1.5\u00d7IQR Fences)</h4>",
                "<p><strong>Variables affected:</strong> ", paste(htmltools::htmlEscape(high_outlier_vars), collapse = ", "), "</p>",
                "<p><strong>Actions:</strong></p>",
                "<ul style='line-height: 1.8;'>",
                "<li><strong>Check for missing-value sentinels:</strong> Verify whether extreme values (e.g. 999, -99) represent uncoded missing data or unit-entry errors</li>",
                "<li><strong>Assess distribution shape:</strong> Skewed clinical biomarkers (e.g. PSA, CRP, length of stay) naturally exceed 5% outside symmetric IQR fences without being errors</li>",
                "<li><strong>Do not delete automatically:</strong> Verify against source records and run sensitivity analyses or use robust/rank-based methods</li>",
                "</ul>",
                "</div>"
            )
        }

        # Near-zero variance recommendations
        if (length(near_zero_vars) > 0) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: #ff8f00; margin-top: 0;'> Constant (Zero-Variance) Variables</h4>",
                "<p><strong>Variables affected:</strong> ", paste(htmltools::htmlEscape(near_zero_vars), collapse = ", "), "</p>",
                "<p><strong>Actions:</strong></p>",
                "<ul style='line-height: 1.8;'>",
                "<li><strong>Exclude from models:</strong> Variables with no variation cannot predict outcomes</li>",
                "<li><strong>Investigate:</strong> Is lack of variation a data quality issue or a true population characteristic?</li>",
                "<li><strong>Consider:</strong> May still be useful for descriptive statistics or subgroup identification</li>",
                "<li><strong>Wider screen:</strong> This flag catches only variables with <em>no</em> variation. For the broader near-zero-variance case (very low but non-zero variation, which can destabilise models just as badly), use <code>caret::nearZeroVar()</code></li>",
                "</ul>",
                "</div>"
            )
        }

        # Small sample recommendations
        if (n_total < 20) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: #e65100; margin-top: 0;'> Very Small Sample Size (n=", n_total, ")</h4>",
                "<p><strong>Critical limitations:</strong></p>",
                "<ul style='line-height: 1.8;'>",
                "<li><strong>Statistical power:</strong> Severely underpowered for most analyses</li>",
                "<li><strong>Model stability:</strong> Regression models may not converge or produce unreliable estimates</li>",
                "<li><strong>Generalizability:</strong> Results may not generalize beyond this specific sample</li>",
                "</ul>",
                "<p><strong>Recommended actions:</strong></p>",
                "<ol style='line-height: 1.8;'>",
                "<li><strong>Primary recommendation:</strong> Increase sample size if possible (target n\u{2265}30 minimum)</li>",
                "<li><strong>If sample size fixed:</strong>",
                "<ul>",
                "<li>Limit to descriptive statistics only</li>",
                "<li>Use exact tests instead of asymptotic (e.g., Fisher's exact vs. chi-square)</li>",
                "<li>Avoid multivariable regression (rule of thumb: need \u{2265}10 events per predictor)</li>",
                "<li>Consider case series or qualitative analysis instead</li>",
                "</ul></li>",
                "<li><strong>Reporting:</strong> Clearly state sample size limitation in Discussion section</li>",
                "</ol>",
                "</div>"
            )
        } else if (n_total < 30) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: #ff8f00; margin-top: 0;'> Small Sample Size (n=", n_total, ")</h4>",
                "<p><strong>Recommendations:</strong></p>",
                "<ul style='line-height: 1.8;'>",
                "<li><strong>Prefer exact tests:</strong> Use exact methods when possible (Fisher's exact, permutation tests)</li>",
                "<li><strong>Limit model complexity:</strong> Base predictor count on outcome events and formal sample-size criteria (Riley et al. 2020), not total row count N; binary or survival studies with few events may not support multivariable regression at all</li>",
                "<li><strong>Account for clustering:</strong> If multiple specimens, cores, or visits exist per patient, effective sample size is the number of independent patients</li>",
                "<li><strong>Use cross-validation:</strong> LOOCV (leave-one-out) or bootstrap optimism correction instead of a single train/test split</li>",
                "<li><strong>Report uncertainty:</strong> Always include confidence intervals, not just p-values</li>",
                "<li><strong>Consider pilot study:</strong> Frame results as preliminary findings requiring validation</li>",
                "</ul>",
                "</div>"
            )
        }

        # If no issues detected
        if (!has_recommendations) {
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(33, 192, 159, 0.21); padding: 15px; border-radius: 5px; color: inherit;'>",
                "<h4 style='color: inherit; margin-top: 0;'> No Critical Issues Detected</h4>",
                "<p style='line-height: 1.8;'>",
                "Your data quality appears acceptable for analysis. However, always:",
                "</p>",
                "<ul style='line-height: 1.8;'>",
                "<li>Check assumptions specific to your planned analysis (normality, homoscedasticity, etc.)</li>",
                "<li>Visualize distributions and relationships before modeling</li>",
                "<li>Screen for outliers that may influence results</li>",
                "<li>Document any data transformations or exclusions in your analysis plan</li>",
                "</ul>",
                "</div>"
            )
        }

        recs_html <- paste0(recs_html,
            "<p style='margin-top: 20px; font-size: 0.9em; color: inherit; opacity: 0.75;'>",
            "<em> These recommendations are based on general statistical best practices. ",
            "Consult with a biostatistician for guidance specific to your research question and study design.</em>",
            "</p>",
            "</div>"
        )

        self$results$recommendations$setContent(recs_html)
    },

    .generateExplanations = function() {
        # Generate educational explanations of quality metrics

        expl_html <- paste0(
            "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; border-left: 5px solid #1976d2; color: inherit;'>",
            "<h3 style='color: inherit; margin-top: 0;'> Understanding Quality Metrics</h3>",

            "<p style='font-size: 1.05em; margin-bottom: 20px;'>",
            "This guide explains the quality metrics used in this analysis and how to interpret them.",
            "</p>",

            # Missing Data section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: #1976d2; margin-top: 0;'>Missing Data Analysis</h4>",

            "<p><strong>What it measures:</strong> Percentage of observations with missing values for each variable.</p>",

            "<p><strong>Heuristic conventions (context-dependent; even &lt;5% missingness can bias results under MNAR or in rare subgroups):</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li><strong>&lt;5% missing:</strong> Generally low - still check mechanism and rare subgroups</li>",
            "<li><strong>5% to \u{2264}10% missing:</strong> Mild - document and address appropriately</li>",
            "<li><strong>&gt;10% to \u{2264}20% missing:</strong> Moderate concern - consider multiple imputation</li>",
            "<li><strong>&gt;20% to \u{2264}50% missing:</strong> Serious concern - complete-case results may be biased</li>",
            "<li><strong>&gt;50% missing:</strong> Critical - consider excluding variable or using sensitivity analyses</li>",
            "</ul>",

            "<p><strong>Little's MCAR Test (Little, 1988):</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li><strong>What it tests:</strong> Whether missing data are consistent with Missing Completely at Random (MCAR) vs. systematic missingness (MAR/MNAR)</li>",
            "<li><strong>Scope:</strong> Computed on the selected varying <em>numeric</em> variables only (all-missing and constant numeric columns are excluded); missingness in factor, text, logical, and date variables is reported in the table above but is not part of the test</li>",
            "<li><strong>Assumptions &amp; implementation:</strong> Assumes multivariate normality within each missing-data pattern and has low power when patterns contain few cases. <code>naniar::mcar_test()</code> uses the MLE covariance (denominator n), so test statistics differ by factor n/(n-1) from SPSS MVA in small samples</li>",
            "<li><strong>Interpretation:</strong>",
            "<ul>",
            "<li>p \u{2265} 0.05: The test does not reject MCAR; it does not prove MCAR</li>",
            "<li>p &lt; 0.05: The data provide evidence against MCAR; use caution with complete-case analysis</li>",
            "</ul></li>",
            "<li><strong>Clinical relevance:</strong> Even when MCAR is plausible, deleting cases reduces power and should be reported</li>",
            "</ul>",
            "</div>",

            # Duplicate Detection section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: #1976d2; margin-top: 0;'>Duplicate Detection</h4>",

            "<p><strong>Two types checked:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li><strong>Duplicate rows:</strong> Identical combinations across all selected variables (may indicate data entry errors or repeated measurements)</li>",
            "<li><strong>Duplicate values:</strong> Repeated values within each variable (normal for categorical data, unusual for IDs)</li>",
            "</ul>",

            "<p><strong>When duplicates are concerning:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li>Patient ID variables should have ~0% duplicates</li>",
            "<li>Exact matches across many variables may indicate copy-paste errors</li>",
            "<li>Unexpected patterns (e.g., same tumor size for multiple patients)</li>",
            "</ul>",

            "<p><strong>When duplicates are normal:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li>Categorical variables (Gender, Stage, etc.) expected to have many duplicates</li>",
            "<li>Rounded measurements (e.g., age in years)</li>",
            "<li>Binary outcomes (yes/no, positive/negative)</li>",
            "</ul>",
            "</div>",

            # Constant / zero-variance section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: #1976d2; margin-top: 0;'>Constant (Zero-Variance) Variables</h4>",

            "<p><strong>What it means:</strong> Every observation of the variable has the same value, so its standard deviation is zero.</p>",

            "<p><strong>What this check does NOT cover:</strong> variables with very low but non-zero variation (\"near-zero variance\"). Those can destabilise a model just as badly but are not flagged here, because any absolute cut-off on the standard deviation depends on the measurement scale - the same quantity in metres and millimetres differs by a factor of 1000. Use caret::nearZeroVar(), which screens on the frequency ratio and percent-unique instead, if you need that wider check.</p>",

            "<p><strong>Why it matters:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li>Cannot predict outcomes if predictor doesn't vary</li>",
            "<li>May cause numerical instability in regression models</li>",
            "<li>Often indicates all patients have same value (e.g., all 'Stage IV')</li>",
            "</ul>",

            "<p><strong>Actions:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li><strong>For analysis:</strong> Exclude from regression models</li>",
            "<li><strong>For reporting:</strong> State as constant in descriptive statistics</li>",
            "<li><strong>For study design:</strong> May indicate homogeneous sample (affects generalizability)</li>",
            "</ul>",
            "</div>",

            # High Cardinality section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: #1976d2; margin-top: 0;'>High Cardinality</h4>",

            "<p><strong>Definition:</strong> Variable has &gt;50 unique non-missing values AND these represent &gt;50% of non-missing observations. ",
            "This flag is applied to categorical (factor) and text (character) variables only - many distinct values are expected and normal for continuous numeric measurements and dates, ",
            "so numeric, date/time, and logical variables are deliberately never flagged and the High card column reads \"No\" for all of them.</p>",

            "<p><strong>Examples that are flagged:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li>Patient ID stored as text (each patient unique) - very high cardinality</li>",
            "<li>Free-text fields such as a diagnosis comment or specimen description</li>",
            "<li>A site or surgeon code with almost as many levels as patients</li>",
            "</ul>",

            "<p><strong>Implications:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li><strong>For categorical variables:</strong> May need to collapse categories (e.g., group age into bands)</li>",
            "<li><strong>For continuous variables:</strong> Normal and expected - a tumour size in mm or an age in years has many distinct values by construction, which is why the flag is not raised for them</li>",
            "<li><strong>For factors in regression:</strong> High cardinality increases parameters and reduces power</li>",
            "</ul>",
            "</div>",

            # Outliers section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: #1976d2; margin-top: 0;'>Outlier Detection (IQR Method)</h4>",

            "<p><strong>Method used:</strong> Tukey's IQR (Interquartile Range) rule (Tukey, 1977), computed with Hyndman-Fan type-7 quartiles (<code>stats::quantile(..., type = 7)</code>, which can differ from boxplot hinges in small samples)</p>",

            "<p><strong>Formula:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li>Lower bound = Q1 - 1.5 \u{D7} IQR</li>",
            "<li>Upper bound = Q3 + 1.5 \u{D7} IQR</li>",
            "<li>Values strictly outside these bounds are flagged as outliers</li>",
            "</ul>",

            "<p><strong>Heuristic interpretation:</strong> judge the <em>proportion</em> (%Outliers column), not the raw count. ",
            "Under this rule roughly 0.7% (exact: 0.698%) of observations drawn from a normal distribution fall outside the fences at any sample size (the expected proportion is the same, though estimated imprecisely when n is small), ",
            "so about 7 flagged values in n=1000 is expected for a clean normal variable, while 3 flagged values in n=15 is 20% of the data.</p>",
            "<ul style='line-height: 1.8;'>",
            "<li><strong>\u{2264}1%:</strong> typical for an approximately normal distribution</li>",
            "<li><strong>&gt;1% to \u{2264}5%:</strong> suggests mild skew or heavier tails than normal</li>",
            "<li><strong>&gt;5%:</strong> suggests marked skew, a mixture of subpopulations, or a coding problem (e.g. 999 entered as a missing indicator)</li>",
            "<li><strong>Blank cell (NA in R):</strong> the variable is non-numeric, or has 10 or fewer non-missing values, so the rule was not applied to it</li>",
            "</ul>",

            "<p><strong>Actions:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li><strong>Don't automatically delete outliers</strong> - may represent true biological variation</li>",
            "<li>Verify against source data for transcription errors</li>",
            "<li>Consider robust statistical methods (median-based, trimmed means)</li>",
            "<li>Run sensitivity analysis with/without outliers</li>",
            "</ul>",
            "</div>",

            # Sample Size section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: #1976d2; margin-top: 0;'>Sample Size Guidelines</h4>",

            "<p><strong>Heuristic conventions (assuming independent patients; repeated slides, cores, blocks, or visits reduce effective sample size):</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li><strong>n &lt; 20 (Very small):</strong> Descriptive only; avoid complex inference</li>",
            "<li><strong>n = 20\u{2013}29 (Small):</strong> Simple comparisons; prefer exact tests</li>",
            "<li><strong>n = 30\u{2013}99 (Adequate for basic):</strong> Basic analyses acceptable; check event counts before multivariable modeling</li>",
            "<li><strong>n = 100\u{2013}499 (Larger series):</strong> Multivariable regression may be feasible depending on outcome events and predictors</li>",
            "<li><strong>n \u{2265} 500 (Large series):</strong> Complex models may be feasible if event counts and predictor complexity satisfy formal sample-size criteria</li>",
            "</ul>",

            "<p style='margin-top: 15px;'><strong>Events per variable (EPV) and modern sample-size criteria:</strong></p>",
            "<ul style='line-height: 1.8;'>",
            "<li><strong>Historical rule of thumb:</strong> 10 events per predictor variable (Peduzzi et al., 1996) is an informal lower heuristic, not a guarantee of model stability</li>",
            "<li><strong>Recommended standard:</strong> Use formal sample-size calculations based on outcome prevalence, candidate parameters, and expected performance (Riley et al., 2020, BMJ)</li>",
            "<li><strong>Survival and binary outcomes:</strong> Effective information depends on the number of events (or smaller outcome group), not total row count N</li>",
            "</ul>",
            "</div>",

            # Visual exploration section
            if (self$options$plot_data_overview || self$options$plot_missing_patterns || self$options$plot_data_types) {
                paste0(
                    "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                    "<h4 style='color: #1976d2; margin-top: 0;'>Visual Data Exploration (visdat)</h4>",

                    "<p><strong>Package background:</strong> visdat provides visual exploratory data analysis for whole data frames (Tierney, 2017, Journal of Open Source Software, 2(16):355; doi:10.21105/joss.00355).</p>",

                    "<p><strong>Plot interpretations:</strong></p>",
                    "<ul style='line-height: 1.8;'>",
                    if (self$options$plot_data_overview) {
                        "<li><strong>Data Overview (vis_dat):</strong> Shows data types and missing patterns in matrix format. Each row = observation, each column = variable. Colors indicate data type. Gray = missing.</li>"
                    } else {
                        ""
                    },
                    if (self$options$plot_missing_patterns) {
                        "<li><strong>Missing Patterns (vis_miss):</strong> Shows where values are missing, with variables sorted by missingness; the subtitle quotes the flag threshold used in the report. Look for systematic patterns (MAR) vs. random scatter (MCAR).</li>"
                    } else {
                        ""
                    },
                    if (self$options$plot_data_types) {
                        "<li><strong>Data Types (vis_guess):</strong> Shows R's guess at appropriate data type. Useful for validating that character variables should be factors, numeric variables aren't accidentally stored as text, etc.</li>"
                    } else {
                        ""
                    },
                    "</ul>",

                    "<p><strong>Clinical applications:</strong></p>",
                    "<ul style='line-height: 1.8;'>",
                    "<li>Quickly spot data collection issues (e.g., missing Stage for all patients after certain date)</li>",
                    "<li>Identify variables that should be recoded (e.g., '999' used as missing indicator)</li>",
                    "<li>Verify data types match intended analysis (factors for categorical, numeric for continuous)</li>",
                    "</ul>",
                    "</div>"
                )
            } else {
                ""
            },

            # Footer
            "<p style='margin-top: 20px; font-size: 0.9em; color: inherit; opacity: 0.75;'>",
            "<em> These explanations provide general guidance for clinical researchers. ",
            "For detailed statistical consultation, work with a biostatistician familiar with your research domain.</em>",
            "</p>",

            "</div>"
        )

        self$results$explanations$setContent(expl_html)
    }

    )
)
