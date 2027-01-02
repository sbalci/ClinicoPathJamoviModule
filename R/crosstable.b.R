#' @title Cross Table for Clinicopathological Comparisons
#'
#' @description
#' This function generates cross tables comparing a dependent variable (rows)
#' with a grouping variable (columns) and automatically selects hypothesis tests
#' appropriate for clinical research. The result is a jamovi table in one of several
#' styles (e.g., arsenal, finalfit, gtsummary, NEJM, Lancet, hmisc); the styled HTML version
#' of the same table is optional. Intended for pathologists and oncologists.
#'
#' @details
#' The function cleans variable names and applies original labels. It then builds
#' a formula based on the cleaned data and performs the appropriate statistical
#' test (e.g. chi-square or Fisher's exact test). Detailed user guidance is provided
#' via HTML messages.
#'
#' Currently implemented features:
#' \itemize{
#'   \item Multiple table styles (arsenal, finalfit, gtsummary, NEJM, Lancet, hmisc)
#'   \item Test selection (chi-square, Fisher's exact, ANOVA, Kruskal-Wallis; which one
#'         applies depends on the table style and on whether means or medians are shown)
#'   \item Multiple testing correction (Bonferroni, Holm, BH, BY)
#'   \item Standardized mean differences (SMD) balance table for two-group cohorts
#'   \item Cochran-Armitage test for trend of two-category variables across ordered groups
#'   \item Plain-language summary sentence naming tests applied and significant variables
#'   \item Variable name safety (handles spaces, special characters, and R reserved words)
#'   \item Data quality validation warnings (sample size, expected counts, skewness, unequal variances)
#'   \item Unweighted per-row analysis assuming independent observations (\code{weightsSupport: none})
#' }
#'
#' Note: Pairwise post-hoc comparisons, residual analysis, correspondence analysis,
#' and mosaic plots are not currently implemented.
#'
#' @param data A data frame containing the study data.
#' @param vars A set of variables used as the dependent variables (rows).
#' @param group A variable (factor) used as the grouping variable (columns).
#' @param sty A string indicating the desired table style.
#'            Options include: "arsenal", "finalfit", "gtsummary", "nejm", "lancet", "hmisc".
#' @param excl Logical. If TRUE, rows with missing values will be excluded.
#' @param cont A string ("mean" or "median") giving the summary shown for continuous
#'            variables. In the arsenal and finalfit styles this also selects the test
#'            (ANOVA for "mean", Kruskal-Wallis for "median"); in the gtsummary style it
#'            changes only the displayed statistic, since gtsummary always tests
#'            continuous variables with a rank-based test.
#' @param pcat A string ("chisq" or "fisher") giving the test for categorical variables.
#'            Applied by the arsenal, finalfit and gtsummary styles; the NEJM, Lancet and
#'            hmisc styles use their own built-in tests.
#' @param p_adjust A string naming the multiple-testing correction applied across
#'            variables ("none", "bonferroni", "holm", "BH", "BY"). Available in the
#'            gtsummary style only.
#' @param showSMD Logical. If TRUE, adds an unweighted standardized mean difference
#'            table quantifying between-group balance. Requires exactly two groups.
#' @param showSummary Logical. If TRUE, adds a copy-ready plain-language paragraph
#'            below the table: sample size, groups, the tests the chosen style applied,
#'            and the variables that differed at p < 0.05 (adjusted p < 0.05 for
#'            Bonferroni/Holm or q < 0.05 for BH/BY under a gtsummary p-value adjustment).
#'
#' @param styledTable Logical. If TRUE, adds the styled HTML version below the jamovi table.
#'
#' @param trendTest Logical. If TRUE, adds a Cochran-Armitage test for trend for each
#'            two-category variable. Requires an ordered grouping factor with three or more groups.
#'
#' @return A results object whose main table is a jamovi Table in the selected style.
#'
#' @import jmvcore
#' @importFrom gtsummary tbl_summary modify_header add_n add_overall bold_labels add_p add_q all_continuous all_categorical all_stat_cols
#' @importFrom magrittr %>%
#' @noRd
NULL

# Helper function to escape variable names with special characters.
# Defensive only: the sole caller passes names that jmvcore::toB64() has already
# reduced to [A-Za-z0-9._] in .labelData(), so nothing matches the pattern
# below in practice and the formula never carries a backticked term. Kept so a
# future change to the name-cleaning step cannot silently produce an invalid
# formula. Use it ONLY when building formula text - never as a data[[]] key,
# where the backticks would turn the lookup into NULL.
.crosstableEscapeVariableNames <- function(var_names) {
    # Check if variable names contain special characters that need escaping
    need_escaping <- grepl("[^a-zA-Z0-9._]", var_names)
    var_names[need_escaping] <- paste0("`", var_names[need_escaping], "`")
    return(var_names)
}

# TRUE when every recorded value is a whole number. Category codes are; a
# measurement such as a dose of 0.25 / 0.5 / 0.75 is not, however few distinct
# values it takes.
.crosstableWholeNumbers <- function(v) {
    v <- v[is.finite(v)]
    all(v == round(v))
}

# The display-table variable-typing rule.
# A numeric column with 6 or fewer distinct non-missing whole-number values is
# almost always an encoded category (grade 1/2/3, stage codes) rather than a
# measurement, and a mean or an ANOVA on those codes is not a meaningful summary.
# The data-quality checks, the coded-variable note and the gtsummary table all
# call this one function so they cannot drift apart. The SMD table is the
# deliberate exception: it keeps numeric codes on the continuous SMD (see
# .populateSMD for why) and labels such rows "continuous (numeric codes)" so the
# two never contradict.
.crosstableIsCategorical <- function(v) {
    is.factor(v) || is.character(v) || is.logical(v) ||
        (is.numeric(v) && length(unique(stats::na.omit(v))) <= 6 &&
             .crosstableWholeNumbers(v))
}

# Decimals for one continuous variable: the style's default, or as many as it
# takes (6 at most) for its spread and typical value not to print as zero. The
# spread is the SD, or the quartile range when medians are displayed.
.crosstableContDigits <- function(x, default, median = FALSE) {
    x <- x[is.finite(x)]
    if (length(x) < 2L) return(as.integer(default))
    scale <- if (median) c(diff(stats::quantile(x, c(0.25, 0.75), names = FALSE)), abs(stats::median(x)))
             else c(stats::sd(x), abs(mean(x)))
    # A mean near zero says nothing about scale when the values straddle zero.
    if (!(all(x >= 0) || all(x <= 0))) scale <- scale[1L]
    scale <- scale[is.finite(scale) & scale > 0]
    if (!length(scale) || min(scale) >= 0.5 * 10^(-default)) return(as.integer(default))
    as.integer(min(6, max(default, ceiling(-log10(min(scale))) + 1)))
}

# Style-specific categorical-test routing: returns TRUE iff `sty` actually
# summarizes and tests `v` as categorical (chi-square / Fisher), so assumption
# warnings and 2x2 continuity-correction notes never fire on numeric columns
# that the active style tests with ANOVA, Kruskal-Wallis, or rank-F.
.crosstableUsesCatTest <- function(v, sty) {
    if (is.factor(v) || is.character(v) || is.logical(v)) return(TRUE)
    if (!is.numeric(v)) return(FALSE)
    if (identical(sty, "gtsummary")) return(.crosstableIsCategorical(v))
    if (identical(sty, "finalfit")) return(dplyr::n_distinct(v) < 5 && .crosstableWholeNumbers(v))
    FALSE
}

# Helper function to get display name from mapping
.crosstableDisplayName <- function(cleaned_name, name_mapping) {
    # Guard before `[[`: name_mapping is a named character vector, where `[[` on
    # a missing key throws "subscript out of bounds" instead of returning NULL.
    if (is.null(name_mapping) || !(cleaned_name %in% names(name_mapping))) {
        return(unname(cleaned_name))
    }
    original_name <- name_mapping[[cleaned_name]]
    if (is.null(original_name) || is.na(original_name)) {
        return(unname(cleaned_name))
    }
    # unname() is load-bearing: the mapping can carry names through, and
    # jmvcore's Table$setRow() matches rowKeys with identical(), which is
    # type-strict -- c(num = "num") is NOT identical to "num", so a named
    # result makes setRow() fail with "rowKey '<name>' not found".
    return(unname(original_name))
}

# Helper function to validate variable names. jmvcore::toB64() gives different
# names different codes, so the duplicate check is defensive. Names with spaces or
# punctuation round-trip correctly through the label mapping and are NOT
# reported: a warning the user cannot act on is noise.
.validateCrosstableVariableNames <- function(original_names, cleaned_names) {
    issues <- list()

    # Check for duplicate names after cleaning
    duplicated_cleaned <- duplicated(cleaned_names) | duplicated(cleaned_names, fromLast = TRUE)
    if (any(duplicated_cleaned)) {
        duplicate_originals <- original_names[duplicated_cleaned]
        duplicate_cleaned <- unique(cleaned_names[duplicated_cleaned])

        issues <- append(issues, paste0(
            "Duplicate variable names after cleaning: ",
            paste(duplicate_originals, collapse = ", "),
            " \u2192 ", paste(duplicate_cleaned, collapse = ", ")
        ))
    }

    return(list(issues = issues))
}

#' @title Cross Tables Analysis Class
#'
#' @description R6 class for generating cross tables for clinicopathological comparisons.
#' @name crosstableClass
#' @return An \code{R6} class generator object for the \code{crosstableClass} backend; used internally by the jamovi analysis wrapper and not called directly.
crosstableClass <- if (requireNamespace("jmvcore"))
    R6::R6Class(
        "crosstableClass",
        inherit = crosstableBase,
        private = list(

            # Configured failures reject. Warnings are native jmvcore::Notice banners
            # (.renderNativeNotices()); INFO methodology notes go to the `notes` item below
            # the tables, so a long note never pushes the table off the first screen.
            .noticeList = list(),
            .checking = FALSE,   # TRUE until the table is built: a refused run must not show its warnings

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
                if (!private$.checking) private$.renderNotices()
            },

            .renderNotices = function() {
                is_info <- vapply(private$.noticeList, function(n) identical(n$type, "INFO"), logical(1))
                top_list <- private$.noticeList[!is_info]
                bot_list <- private$.noticeList[is_info]

                .renderNativeNotices(self, top_list)

                blocks <- vapply(bot_list, function(notice) {
                    paste0(notice$title, "\n", notice$content)
                }, character(1))
                self$results$notes$setContent(if (length(blocks)) paste(blocks, collapse = "\n\n") else " ")
            },

            .htmlSafeTableData = function(data) {
                escape <- function(value) {
                    as.character(htmltools::htmlEscape(as.character(value)))
                }

                for (i in seq_along(data)) {
                    value <- data[[i]]
                    if (is.factor(value)) {
                        levels(value) <- escape(levels(value))
                    } else if (is.character(value)) {
                        value[] <- escape(value)
                    }

                    label <- attr(value, "label", exact = TRUE)
                    if (is.null(label))
                        label <- names(data)[i]
                    attr(value, "label") <- escape(label)

                    units <- attr(value, "units", exact = TRUE)
                    if (is.character(units))
                        attr(value, "units") <- escape(units)

                    value_labels <- attr(value, "labels", exact = TRUE)
                    if (!is.null(value_labels) && !is.null(names(value_labels))) {
                        names(value_labels) <- escape(names(value_labels))
                        attr(value, "labels") <- value_labels
                    }

                    data[[i]] <- value
                }

                data
            },

            # Pass dynamic labels as a value so braces remain literal.
            .rejectTable = function(title, detail) {
                jmvcore::reject("{}", code = NULL, .noticeText(c(title, detail)))
            },

            .reportTableError = function(e) {
                if (identical(e$code, "restart")) stop(e)
                private$.rejectTable("", .fmt(.("Table generation failed: {err}"),
                                             err = conditionMessage(e)))
            },

            # .validateAnalysisAssumptions ----
            # Validate sample size, expected counts, variance equality, and missingness.
            # Kept inside the R6 class so user-facing warnings use .() for i18n.
            .validateAnalysisAssumptions = function(mydata, myvars, mygroup, name_mapping = NULL,
                                                    full_data = mydata, sty = "gtsummary",
                                                    pcat = "chisq", cont = "mean") {
                acc <- new.env(parent = emptyenv())
                acc$messages <- list()
                add <- function(type, text) acc$messages[[length(acc$messages) + 1]] <- list(type = type, text = text)
                group_sizes <- integer(0)
                sparse_pearson <- character()
                blocked_anova <- character()

                .display <- function(name) {
                    if (!is.null(name_mapping) && name %in% names(name_mapping) && !is.na(name_mapping[[name]]))
                        return(unname(name_mapping[[name]]))
                    unname(name)
                }

                # Check overall sample size
                n_total <- nrow(mydata)
                if (n_total < 20) {
                    add(if (n_total < 10) "STRONG_WARNING" else "WARNING",
                        sprintf(.("Very small sample size (n = %d). Results may be unreliable."), n_total))
                }

                # Check group sizes and variable-specific assumptions
                if (!is.null(mygroup) && mygroup %in% names(mydata)) {
                    group_sizes <- table(mydata[[mygroup]])
                    group_sizes <- group_sizes[group_sizes > 0]
                    min_group_size <- if (length(group_sizes) > 0) min(group_sizes) else 0L

                    if (length(group_sizes) > 0 && min_group_size < 5) {
                        add("STRONG_WARNING",
                            sprintf(.("Small group detected (n = %d). Consider combining categories or using exact tests."), min_group_size))
                    }

                    for (var in myvars) {
                        if (var %in% names(mydata)) {
                            if (.crosstableUsesCatTest(mydata[[var]], sty)) {
                                cont_table <- table(mydata[[var]], mydata[[mygroup]])
                                nz <- cont_table[rowSums(cont_table) > 0, colSums(cont_table) > 0, drop = FALSE]
                                if (all(dim(nz) >= 2) && any(nz == 0)) {
                                    add("WARNING", sprintf(
                                        .("Empty cells detected in %s \u00D7 %s table. Results may be unstable."),
                                        .display(var), .display(mygroup)
                                    ))
                                }

                                # Cochran's condition (Cochran, 1954): expected counts >= 5.
                                if (all(dim(nz) >= 2)) {
                                    expected <- tryCatch(
                                        suppressWarnings(stats::chisq.test(nz)$expected),
                                        error = function(e) NULL
                                    )
                                    fisher_selected <- sty %in% c("arsenal", "finalfit") && identical(pcat, "fisher")
                                    # Publication-ready switches to Fisher on any expected count
                                    # below 5. Elsewhere Cochran's own condition: a 2x2 needs every
                                    # expected count >= 5; a larger table none below 1 and at most
                                    # 20% below 5.
                                    sparse <- !is.null(expected) && all(is.finite(expected)) && (
                                        if (identical(sty, "gtsummary") || all(dim(nz) == 2L)) any(expected < 5)
                                        else any(expected < 1) || mean(expected < 5) > 0.2)
                                    if (sparse && !fisher_selected) {
                                        min_exp_txt <- base::format(round(min(expected), 2), nsmall = 2)
                                        if (!identical(sty, "gtsummary"))
                                            sparse_pearson <- c(sparse_pearson, .display(var))
                                        if (identical(sty, "gtsummary")) {
                                            if (identical(pcat, "fisher")) {
                                                add("WARNING", sprintf(
                                                    .("Low expected counts in %s \u00D7 %s table (smallest expected count %s; Cochran, 1954). Fisher's exact test is selected, so its p-value is exact (or seeded Monte Carlo if exact workspace is exceeded); the sparse cells still make its percentages imprecise."),
                                                    .display(var), .display(mygroup), min_exp_txt
                                                ))
                                            } else {
                                                add("WARNING", sprintf(
                                                    .("Low expected counts in %s \u00D7 %s table (smallest expected count %s; Cochran, 1954). The Publication-ready style switches this variable to Fisher's exact test automatically, so its p-value is exact (or seeded Monte Carlo if exact workspace is exceeded); the sparse cells still make its percentages imprecise."),
                                                    .display(var), .display(mygroup), min_exp_txt
                                                ))
                                            }
                                        } else if (sty %in% c("nejm", "lancet", "hmisc")) {
                                            add("STRONG_WARNING", sprintf(
                                                .("Low expected counts in %s \u00D7 %s table (smallest expected count %s; Cochran, 1954). The chi-square approximation is unreliable here, and the NEJM, Lancet and Quartile summary styles always apply an uncorrected Pearson chi-square and never switch to an exact test, so this variable's p-value should not be relied on. Choose the Publication-ready style, which switches to Fisher's exact test automatically, or the Comprehensive comparison or Clinical summary style with Fisher's exact test selected."),
                                                .display(var), .display(mygroup), min_exp_txt
                                            ))
                                        } else {
                                            add("STRONG_WARNING", sprintf(
                                                .("Low expected counts in %s \u00D7 %s table (smallest expected count %s; Cochran, 1954). The chi-square approximation is unreliable here, so this variable's chi-square p-value should not be relied on. Select Fisher's exact test in Options."),
                                                .display(var), .display(mygroup), min_exp_txt
                                            ))
                                        }
                                    }
                                }
                            } else if (sty %in% c("arsenal", "finalfit") && identical(cont, "mean") &&
                                       is.numeric(mydata[[var]])) {
                                x <- mydata[[var]]
                                g <- mydata[[mygroup]]
                                ok <- is.finite(x) & !is.na(g)
                                if (any(ok)) {
                                    g_ok <- droplevels(as.factor(g[ok]))
                                    x_ok <- x[ok]
                                    g_ns <- as.numeric(table(g_ok))
                                    g_sds <- as.numeric(tapply(x_ok, g_ok, stats::sd))
                                    valid_g <- g_ns >= 2 & is.finite(g_sds)
                                    # A model fit can turn exact within-arm constants into
                                    # a tiny positive residual from floating-point noise.
                                    # Check the observations before calling either engine.
                                    if (length(g_ns) >= 2L && length(unique(x_ok)) > 1L &&
                                        all(x_ok == x_ok[match(g_ok, g_ok)])) {
                                        blocked_anova <- c(blocked_anova, var)
                                    } else if (sum(valid_g) >= 2 && min(g_sds[valid_g]) == 0 && max(g_sds[valid_g]) > 0) {
                                        add("STRONG_WARNING", sprintf(
                                            .("Unequal group variances in %s (one group has zero variance while another varies). The %s style uses pooled-variance ANOVA when Mean (SD) is selected, which assumes equal variances and can inflate false-positive rates; consider switching to Median (Q1, Q3) (Kruskal-Wallis) or using the Publication-ready style."),
                                            .display(var), private$.styleTitle(sty)
                                        ))
                                    } else if (sum(valid_g) >= 2 && min(g_sds[valid_g]) > 0) {
                                        sds_v <- g_sds[valid_g]
                                        ns_v  <- g_ns[valid_g]
                                        sd_ratio <- max(sds_v) / min(sds_v)
                                        if (sd_ratio > 2) {
                                            n_ratio <- max(ns_v) / min(ns_v)
                                            smaller_more_var <- (ns_v[which.max(sds_v)] < ns_v[which.min(sds_v)])
                                            if (n_ratio > 1.5 && smaller_more_var) {
                                                add("STRONG_WARNING", sprintf(
                                                    .("Unequal group variances in %s (SD ratio = %.1f). The %s style uses pooled-variance ANOVA when Mean (SD) is selected, which assumes equal variances and can inflate false-positive rates substantially when the smaller group has larger variance; consider switching to Median (Q1, Q3) (Kruskal-Wallis) or using the Publication-ready style."),
                                                    .display(var), sd_ratio, private$.styleTitle(sty)
                                                ))
                                            } else {
                                                add("WARNING", sprintf(
                                                    .("Unequal group variances in %s (SD ratio = %.1f). The %s style uses pooled-variance ANOVA when Mean (SD) is selected, which assumes equal variances and can inflate false-positive rates; consider switching to Median (Q1, Q3) (Kruskal-Wallis) or using the Publication-ready style."),
                                                    .display(var), sd_ratio, private$.styleTitle(sty)
                                                ))
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }

                # Check for excessive missing data before any missing-value exclusion
                for (var in c(myvars, mygroup)) {
                    if (var %in% names(full_data)) {
                        missing_pct <- mean(is.na(full_data[[var]])) * 100
                        if (missing_pct > 20) {
                            add("WARNING", sprintf(
                                .("High missing data in %s (%s%%). Consider imputation or sensitivity analysis."),
                                .display(var), base::format(round(missing_pct, 1), nsmall = 1, trim = TRUE)
                            ))
                        }
                    }
                }

                return(list(
                    messages = acc$messages,
                    sparse_pearson = sparse_pearson,
                    blocked_anova = blocked_anova,
                    group_sizes = group_sizes
                ))
            },

            # .labelData ----
            # Prepare data by cleaning names and setting original labels with robust handling.
            .labelData = function() {
                mydata <- self$data
                # A genuine NA factor level has a nonmissing integer code. Normalize it
                # before missing-data checks and engines; retain literal "NA" and metadata.
                for (name in names(mydata)) {
                    if (is.factor(mydata[[name]]) && anyNA(levels(mydata[[name]])))
                        levels(mydata[[name]]) <- levels(mydata[[name]])
                }
                original_names <- names(mydata)

                # Encoded names, as in jmv, so that no variable can be taken for something
                # of R or of a table engine: arsenal::tableby() reads `terms` from its data
                # and gtsummary refuses a grouping variable called `variable`. The user's
                # names come back from the labels below.
                names(mydata) <- jmvcore::toB64(original_names)

                cleaned_names <- names(mydata)

                # Validate variable names and report issues
                validation_results <- .validateCrosstableVariableNames(original_names, cleaned_names)

                # Report any critical issues
                if (length(validation_results$issues) > 0) {
                    jmvcore::reject(.("Variable name issues detected: {}"),
                                    code = NULL,
                                    paste(validation_results$issues, collapse = "; "))
                }

                # Mapping cleaned_name -> original_name, used to label every
                # user-facing name in the results.
                original_names_mapping <- stats::setNames(original_names, cleaned_names)

                # Apply labels to preserve original names
                mydata <- labelled::set_variable_labels(
                    .data = mydata,
                    .labels = original_names_mapping
                )

                # Retrieve all variable labels
                all_labels <- labelled::var_label(mydata)

                # Robust variable matching with error handling
                tryCatch({
                    # Match user-specified variables to cleaned names
                    user_vars <- unique(self$options$vars)
                    if (length(user_vars) > 0) {
                        matched_indices <- match(user_vars, all_labels)
                        if (any(is.na(matched_indices))) {
                            missing_vars <- user_vars[is.na(matched_indices)]
                            private$.addNotice(
                                "WARNING",
                                .("Some selected variables were left out of the table"),
                                .fmt(
                                    .("These variables could not be matched to a column in the data: {vars} - so no rows are shown for them and they are not included in any test. This usually happens when a column was renamed, removed or re-typed after it was selected. Re-select them in the Dependent Variables box, or drop them from the selection to clear this message."),
                                    vars = paste(missing_vars, collapse = ", ")
                                )
                            )
                        }
                        myvars <- names(all_labels)[matched_indices[!is.na(matched_indices)]]
                    } else {
                        myvars <- character(0)
                    }

                    # Match grouping variable
                    if (!is.null(self$options$group) && self$options$group != "") {
                        group_match <- which(all_labels == self$options$group)
                        if (length(group_match) > 0) {
                            mygroup <- names(all_labels)[group_match[1]]  # Take first match
                        } else {
                            mygroup <- character(0)
                        }
                    } else {
                        mygroup <- character(0)
                    }

                }, error = function(e) {
                    jmvcore::reject(
                        .fmt(
                            .("The selected variables could not be matched to the columns in the data, so no cross table could be built. Re-select the variables and grouping variable, or check that the data still contains those columns. Technical detail: {err}"),
                            err = conditionMessage(e)
                        ),
                        code = NULL
                    )
                })

                # If any user-specified variable could not be matched, block analysis.
                # Reported here rather than inside the tryCatch() above, whose error handler
                # would otherwise swallow the message and replace it with a generic one.
                if (length(mygroup) == 0) {
                    jmvcore::reject(
                        .fmt(
                            .("The grouping variable '{group}' could not be matched to a column in the data, so there are no groups to compare across and no table can be built. This usually happens when the column was renamed, removed or re-typed after it was selected. Re-select the grouping variable in the Grouping Variable box."),
                            group = self$options$group
                        ),
                        code = NULL
                    )
                }
                if (length(myvars) == 0) {
                    jmvcore::reject(
                        .("None of the selected variables could be matched to a column in the data, so the table would have no rows. This usually happens when the columns were renamed or removed after they were selected. Re-select the variables in the Dependent Variables box.")
                    )
                }

                return(list(
                    "mydata" = mydata,
                    "myvars" = myvars,
                    "mygroup" = mygroup,
                    "original_names_mapping" = original_names_mapping
                ))
            },


            # .init ----
            .init = function() {
                # The SMD and trend tables carry one row per selected variable, which
                # is fully determined by the options. Build that structure here so a
                # table does not appear empty and then restructure on every run;
                # .populateSMD() and .populateTrend() fill the computed cells with setRow().
                # Row keys are the ORIGINAL variable names, which is what
                # .crosstableDisplayName() resolves the cleaned names back to.
                for (item in c("smdTable", "trendTable")) {
                    tab <- self$results[[item]]
                    tab$deleteRows()
                    if (!isTRUE(if (item == "smdTable") self$options$showSMD else self$options$trendTest)) next
                    for (v in unique(self$options$vars)) {
                        key <- unname(as.character(v))
                        tab$addRow(rowKey = key, values = list(variable = private$.cellText(key)))
                    }
                }
                private$.initStyleTable()
            },

            # A user's level label reaches a table cell or column title as HTML:
            # break a "<" that would open a tag instead of escaping it.
            .cellText = function(x) gsub("<(?=[A-Za-z/!?])", "< ", as.character(x), perl = TRUE),

            # A style as the Table style dropdown titles it (crosstable.a.yaml).
            .styleTitle = function(sty) switch(sty,
                arsenal = .("Comprehensive comparison"),
                finalfit = .("Clinical summary"),
                gtsummary = .("Publication-ready"),
                nejm = "NEJM", lancet = "Lancet", hmisc = .("Quartile summary"), sty),

            # The native table of each style, and its styled HTML version (option styledTable).
            .nativeTable = function(sty = self$options$sty) switch(sty,
                arsenal = self$results$arsenalTable,
                finalfit = self$results$finalfitTable,
                gtsummary = self$results$gtsummaryTable,
                nejm = , lancet = , hmisc = self$results$tangramTable),
            .nativeTableNames = c("arsenalTable", "finalfitTable", "gtsummaryTable", "tangramTable"),
            .styledTables = c(arsenal = "tablestyle1", finalfit = "tablestyle2", gtsummary = "tablestyle3",
                              nejm = "tablestyle4", lancet = "tablestyle4", hmisc = "tablestyle4"),

            # What a style shows for a measurement: the text of its Statistic cells, one row each.
            .statLabels = function(sty = self$options$sty) {
                mean <- identical(self$options$cont, "mean")
                switch(sty,
                    arsenal = if (mean) .("Mean (SD)") else c(.("Median"), .("Q1, Q3")),
                    finalfit = if (mean) .("Mean (SD)") else .("Median (Q1 to Q3)"),
                    gtsummary = if (mean) .("Mean (SD)") else .("Median (Q1, Q3)"),
                    .("Q1 / median / Q3"))
            },

            # The label of the first row, which holds the size of each group.
            .sizeLabel = function(sty = self$options$sty)
                switch(sty, finalfit = "Total N (%)", gtsummary = .("N (%)"), .("N")),

            # Every table has one column per level of the grouping variable. The levels are known from
            # the data header, and so are most rows: one per level of a factor, the statistics of any
            # other variable. They are laid down here, so that the table does not restructure when the run
            # finishes. .fillStyleTable() lays the rows out again only when the values change them: missing
            # values, a coded number or text column shown by category, a variable left out. It also hides the
            # column of a level that has no rows left.
            .initStyleTable = function() {
                sty <- self$options$sty
                for (name in private$.nativeTableNames)
                    .deleteTableRows(self$results[[name]])
                group <- self$options$group
                table <- private$.nativeTable()
                if (is.null(group) || is.null(table) || !group %in% names(self$data))
                    return()
                # Three styles share this table, so the .r.yaml title cannot name the one chosen.
                if (identical(table$name, "tangramTable")) {
                    heading <- list(group = private$.cellText(group), style = private$.styleTitle(sty))
                    table$setTitle(.pasteT(.("Cross Table - {group} ({style})"), group = heading$group, style = heading$style))
                    self$results$tablestyle4$setTitle(
                        .pasteT(.("Cross Table - {group} ({style}, styled)"), group = heading$group, style = heading$style))
                }
                if (identical(sty, "gtsummary") && self$options$p_adjust %in% c("bonferroni", "holm"))
                    table$getColumn("q")$setTitle(.("Adjusted p"))
                private$.groupColumns(table, levels(self$data[[group]]))
                rows <- list(private$.styleRow(label = private$.sizeLabel()))
                for (v in intersect(self$options$vars, names(self$data))) {
                    lv <- levels(self$data[[v]])
                    lv <- lv[!is.na(lv)]
                    # A two-level variable is one row there, for its second level.
                    if (identical(table$name, "tangramTable") && length(lv) == 2L) lv <- lv[2L]
                    shown <- if (length(lv)) lv else if (is.numeric(self$data[[v]])) private$.statLabels() else ""
                    for (i in seq_along(shown))
                        rows[[length(rows) + 1L]] <- private$.styleRow(
                            name = v, level = if (length(lv) || i > 1L) shown[i],
                            label = if (i == 1L) v else "", levels = shown[i])
                }
                if (length(rows) > 1L && length(rows) <= 200L)
                    .layoutRows(table, lapply(rows, `[[`, "key"), lapply(rows, `[[`, "values"))
            },

            # One row of a native table. Its key is the variable and level, so a restored row never lands
            # on another one. `var` is the place of the variable among the tabulated ones (0 for the group
            # sizes), `cells` its text per group, `missing` marks a count of missing values and `test`
            # names the test behind p.
            .styleRow = function(name = "", level = NULL, label = "", levels = "", cells = NULL, var = 0L,
                                 missing = FALSE, test = NULL, ...) {
                if (!is.null(level) && !nzchar(trimws(level))) levels <- .("Recorded blank")
                list(key = if (missing) paste0(name, "\n\nmissing")
                           else if (is.null(level)) name else paste(name, level, sep = "\n"),
                     values = list(label = private$.cellText(label), levels = private$.cellText(levels), ...),
                     cells = cells, var = var, missing = missing, test = test)
            },

            # Returns the column name of each group level, adding the columns that are missing.
            .groupColumns = function(table, level_names) {
                titles <- private$.cellText(level_names)
                is_group <- grepl("^g[0-9]+$", names(table$columns))
                existing <- vapply(table$columns[is_group], function(col) col$title, character(1))
                # They stand after the label columns and, where the style has one, N.
                lead <- max(match(c("levels", "n"), names(table$columns)), na.rm = TRUE)
                out <- character(length(titles))
                for (i in seq_along(titles)) {
                    free <- setdiff(names(existing)[existing == titles[i]], out)
                    if (length(free) > 0) {
                        out[i] <- free[1]
                    } else {
                        out[i] <- paste0("g", length(existing) + 1L)
                        table$addColumn(name = out[i], index = lead + length(existing) + 1L,
                                        title = titles[i], type = "text",
                                        superTitle = private$.cellText(self$options$group))
                        existing[out[i]] <- titles[i]
                    }
                }
                if ("total" %in% names(table$columns))
                    table$getColumn("total")$setTitle(private$.aggregateLabel(
                        titles, overall = identical(self$options$sty, "gtsummary")))
                out
            },

            # Writes the rows an engine returned (see .engineTable()) into the native table of the style.
            # rows-in-run: arsenalTable missing values, numbers shown as categories and variables left out are found in the data
            # rows-in-run: finalfitTable the same
            # rows-in-run: gtsummaryTable the same
            # rows-in-run: tangramTable the same
            .fillStyleTable = function(built, mydata, myvars, mygroup) {
                table <- private$.nativeTable()
                group_cols <- private$.groupColumns(table, built$groups)
                for (name in grep("^g[0-9]+$", names(table$columns), value = TRUE))
                    table$getColumn(name)$setVisible(name %in% group_cols)
                .layoutRows(table, lapply(built$rows, `[[`, "key"), vector("list", length(built$rows)))
                blank <- stats::setNames(rep(list(""), length(table$columns)), names(table$columns))
                recorded <- private$.recordedByGroup(mydata, myvars, mygroup, built$groups)
                for (i in seq_along(built$rows)) {
                    row <- built$rows[[i]]
                    values <- blank
                    values[names(row$values)] <- row$values
                    values[group_cols] <- row$cells
                    # An engine prints "NA (NA)" or "0 (NaN%)" for a group without recorded values.
                    empty <- if (row$var > 0L && !row$missing) group_cols[recorded[[row$var]] == 0L]
                    values[empty] <- ""
                    # and "5.0 (NA)" for a group with a single one.
                    no_sd <- names(values)[grepl(" \\((NA|NaN)\\)($| \\(n = )", values)]
                    no_sd <- intersect(no_sd, c(group_cols, "total"))
                    values[no_sd] <- sub(" \\((NA|NaN)\\)", "", values[no_sd])
                    p <- row$values$p
                    if (!is.null(p) && !is.finite(p)) values$p <- ""
                    if (!is.null(row$values$q) && !is.finite(row$values$q)) values$q <- ""
                    table$setRow(rowNo = i, values = values)
                    for (name in empty)
                        table$addFootnote(rowNo = i, col = name, .("The variable has no recorded value in this group."))
                    for (name in no_sd)
                        table$addFootnote(rowNo = i, col = name, .("The standard deviation cannot be computed from these values."))
                    if (!is.null(p))
                        table$addFootnote(rowNo = i, col = "p",
                            if (is.finite(p)) row$test else .("The requested test could not be computed for this variable."))
                }
                for (key in names(table$notes)) table$setNote(key, NULL)
                for (key in names(built$notes)) table$setNote(key, built$notes[[key]], init = FALSE)
            },

            # The recorded values of each variable, counted per group.
            .recordedByGroup = function(mydata, myvars, mygroup, groups) {
                g <- factor(mydata[[mygroup]], levels = groups)
                lapply(myvars, function(v) as.integer(table(g[!is.na(mydata[[v]])])))
            },

            # The test an engine reports, in the words of the footnotes.
            .testName = function(method, n_groups) {
                if (grepl("simulated|Monte Carlo", method))
                    .fmt(.("Fisher's exact test, estimated by Monte Carlo simulation with 10,000 draws (random seed {seed})"), seed = 20260101L)
                else if (grepl("fisher", method, ignore.case = TRUE)) .("Fisher's exact test")
                else if (grepl("chi", method, ignore.case = TRUE)) .("Pearson's chi-square test without continuity correction")
                else if (grepl("wilcox", method, ignore.case = TRUE)) .("Wilcoxon rank-sum test")
                else if (grepl("kruskal", method, ignore.case = TRUE)) .("Kruskal-Wallis test")
                else if (n_groups == 2L) .("One-way ANOVA, which for two groups is the pooled-variance t-test")
                else .("One-way ANOVA")
            },

            # The rows and notes of finalfitTable. finalfit makes the descriptive grid; the table and
            # the copied summary share one full-precision test result per variable. `styled` is the grid
            # with the same cells, for the styled version.
            .rowsFinalfit = function(df, pvalues, mydata, myvars, mygroup) {
                level_idx <- setdiff(seq_len(ncol(df)), c(1L, 2L, ncol(df)))
                groups <- names(df)[level_idx]
                recorded <- private$.recordedByGroup(mydata, myvars, mygroup, groups)
                # Each variable starts on its labelled row after Total N (%).
                owner <- cumsum(replace(nzchar(df[[1]]), 1L, FALSE))
                cat_missing_notes <- character(0)
                rows <- list()
                for (i in seq_len(nrow(df))) {
                    k <- owner[i]
                    if (k == 0L) {
                        rows[[i]] <- private$.styleRow(label = df[[1]][i], levels = df[[2]][i],
                                                       cells = unlist(df[i, level_idx]), total = df[[ncol(df)]][i])
                        next
                    }
                    is_cat <- .crosstableUsesCatTest(mydata[[myvars[k]]], "finalfit")
                    first <- nzchar(df[[1]][i])
                    n_valid <- sum(recorded[[k]])
                    if (first && n_valid < nrow(mydata)) {
                        if (is_cat) {
                            cat_missing_notes <- c(cat_missing_notes, .fmt(
                                .("{var} (n = {total} non-missing; {groups})"),
                                var = .rocLabel(pvalues$display[k], note = TRUE), total = n_valid,
                                groups = paste(paste0(.rocLabel(groups, note = TRUE), ": ", recorded[[k]]), collapse = ", ")))
                        } else {
                            columns <- c(level_idx, ncol(df))
                            counts <- c(recorded[[k]], n_valid)
                            for (j in seq_along(columns))
                                df[[columns[j]]][i] <- .fmt(.("{estimate} (n = {n})"),
                                                            estimate = df[[columns[j]]][i], n = counts[j])
                        }
                    }
                    # finalfit labels the row "Median (IQR)" but prints Q1 to Q3.
                    if (!is_cat) df[[2]][i] <- private$.statLabels("finalfit")
                    row <- list(name = pvalues$display[k], level = if (is_cat) df[[2]][i],
                                label = df[[1]][i], levels = df[[2]][i], var = k,
                                cells = unlist(df[i, level_idx]), total = df[[ncol(df)]][i])
                    if (first) row <- c(row, list(p = pvalues$p[k], test = pvalues$test[k]))
                    rows[[i]] <- do.call(private$.styleRow, row)
                }
                notes <- list(method = paste(c(
                    .("Numeric variables that take fewer than 5 distinct whole-number values, counting missing as one of them, are summarized as categories rather than as measurements."),
                    if (identical(self$options$cont, "mean"))
                        .("One-way ANOVA assumes equal variances in the groups; a warning is shown when the standard deviation of one group is more than twice that of another or one group has no spread.")),
                    collapse = " "))
                notes$precision <- private$.finalfitPrecisionNote(mydata, myvars)
                if (length(cat_missing_notes) > 0L)
                    notes$missing_n <- .fmt(.("Categorical percentages use non-missing observations: {details}."),
                                            details = paste(cat_missing_notes, collapse = "; "))
                list(rows = rows, groups = groups, notes = notes, styled = df)
            },

            # finalfit takes one number of decimals for the whole table.
            .finalfitPrecisionNote = function(mydata, myvars) {
                too_small <- myvars[vapply(myvars, function(v) {
                    x <- mydata[[v]]
                    is.numeric(x) && !.crosstableUsesCatTest(x, "finalfit") &&
                        .crosstableContDigits(x, 1L, identical(self$options$cont, "median")) > 1L
                }, logical(1))]
                if (length(too_small) == 0L) return(NULL)
                small_labels <- vapply(too_small, function(v) {
                    lbl <- attr(mydata[[v]], "label", exact = TRUE)
                    .rocLabel(if (is.null(lbl) || !nzchar(lbl)) v else lbl, note = TRUE)
                }, character(1))
                .fmt(
                    .("The Clinical summary style prints every continuous variable to one decimal, which is too coarse for {variables}: their summaries can read 0.0. The Comprehensive comparison, Publication-ready, NEJM, Lancet and Quartile summary styles choose the decimals of each variable."),
                    variables = paste(small_labels, collapse = ", "))
            },

            # User decision: the styled HTML tables are what Cross Tables is for, so a style keeps
            #   its HTML table and a native Table with the same values stands above it. Do not remove either.
            # styled-html: .styledFinalfit the finalfit layout, beside finalfitTable
            .styledFinalfit = function(styled, p_text) {
                styled$p <- sub("^= ", "", p_text)
                kableExtra::kable(styled, format = "html", row.names = FALSE, escape = TRUE)
            },

            # `keep` is the native table that the run fills next: it reuses the rows of an accepted run.
            .clearComputedResults = function(keep = "") {
                for (name in c(unique(private$.styledTables), "summary", "qvalueExplanation"))
                    self$results$get(name)$setContent(" ")
                for (name in setdiff(private$.nativeTableNames, keep)) {
                    .deleteTableRows(self$results[[name]])
                    for (key in names(self$results[[name]]$notes)) self$results[[name]]$setNote(key, NULL)
                }
                tab <- self$results$smdTable
                for (key in unique(self$options$vars)) {
                    if (isTRUE(self$options$showSMD))
                        tab$setRow(rowKey = unname(as.character(key)), values = list(
                            vtype = NULL, smd = NULL, absSMD = NULL, balance = NULL))
                    if (isTRUE(self$options$trendTest))
                        self$results$trendTable$setRow(rowKey = unname(as.character(key)), values = list(
                            level = NULL, direction = NULL, statistic = NULL, df = NULL, p = NULL))
                }
                tab$setNote("smd", NULL)
                for (key in names(self$results$trendTable$notes)) self$results$trendTable$setNote(key, NULL)
            },

            # Restored options can bypass their UI types before syntax is serialized.
            .sourcifyOption = function(option) {
                if (!option$name %in% names(formals(crosstable))) return("")
                value <- option$value
                if (is.list(value)) return("")
                if (is.character(value)) {
                    if (length(value) != 1L || is.na(value)) return("")
                    val <- unname(value)
                    if (identical(val, option$default)) return("")
                    return(paste0(option$name, " = ", encodeString(val, quote = '"')))
                }
                super$.sourcifyOption(option)
            },

            # A saved file can carry an option value the lists do not offer.
            .checkOptions = function() {
                sty <- self$options$sty
                if (!is.character(sty) || length(sty) != 1L ||
                    !(sty %in% c("arsenal", "finalfit", "gtsummary", "nejm", "lancet", "hmisc")))
                    jmvcore::reject(.("Invalid table style selected."))
                if (!is.character(self$options$cont) || length(self$options$cont) != 1L ||
                    !(self$options$cont %in% c("mean", "median")))
                    jmvcore::reject(.("Invalid continuous summary option selected."))
                if (!is.character(self$options$pcat) || length(self$options$pcat) != 1L ||
                    !(self$options$pcat %in% c("chisq", "fisher")))
                    jmvcore::reject(.("Invalid categorical test option selected."))
                if (!is.character(self$options$p_adjust) || length(self$options$p_adjust) != 1L ||
                    !(self$options$p_adjust %in% c("none", "bonferroni", "holm", "BH", "BY")))
                    jmvcore::reject(.("Invalid p-value adjustment method selected."))
            },

            # Instructions, while the variables or the group are not chosen.
            .showWelcome = function() {
                private$.checking <- FALSE
                private$.renderNotices()
                private$.clearComputedResults()
                # Reserve the welcome-only state for an untouched analysis.
                if (length(self$options$vars) || length(self$options$group)) {
                    prompt <- if (length(self$options$vars))
                        .("Select a Grouping Variable to compare the selected variables.")
                    else .("Add at least one variable to Dependent Variables.")
                    .renderNativeNotices(self, list(list(type = "INFO", content = prompt)))
                }
                todo <- paste0(
                    "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 20px; margin: 15px 0; border-radius: 8px; border-left: 5px solid #007bff; color: inherit;'>",
                    "<h3 style='margin-top: 0; color: #007bff;'>", .("Welcome to Cross Table Analysis"), "</h3>",
                    "<p>", .("Purpose: Compare distributions of clinical variables across groups with automatic test selection."), "</p>",
                    "<h4 style='margin-top: 15px;'>", .("Quick Start:"), "</h4>",
                    "<ol style='margin-left: 20px;'>",
                    "<li>", .("Select dependent variables (rows) - continuous or categorical measures."), "</li>",
                    "<li>", .("Select grouping variable (columns) - treatment groups, disease stages, etc."), "</li>",
                    "<li>", .("Choose table style from Options (Publication-ready by default; Comprehensive comparison, Clinical summary, NEJM, Lancet and Quartile summary are also available)."), "</li>",
                    "</ol>",
                    "<h4 style='margin-top: 15px;'>", .("Test Selection:"), "</h4>",
                    "<ul style='margin-left: 20px;'>",
                    "<li>", .("Categorical variables: Chi-square or Fisher's exact test, as chosen in Options (the Publication-ready style switches to Fisher automatically when an expected cell count is below 5)."), "</li>",
                    "<li>", .("Continuous variables: ANOVA or Kruskal-Wallis, depending on the style and on whether means or medians are displayed; the Publication-ready style always uses a rank-based test."), "</li>",
                    "<li>", .("Multiple testing correction: Benjamini-Hochberg (FDR) recommended for exploratory analysis."), "</li>",
                    "</ul>",
                    "<h4 style='margin-top: 15px;'>", .("Table Styles Available:"), "</h4>",
                    "<ul style='margin-left: 20px;'>",
                    "<li>", .("Publication-ready: Modern layout with optional adjusted p-values / q-values (recommended)."), "</li>",
                    "<li>", .("NEJM, Lancet and Quartile summary: Quartiles, proportions and the test statistic."), "</li>",
                    "<li>", .("Clinical summary: Clinical research standard."), "</li>",
                    "<li>", .("Comprehensive comparison: Comprehensive tables with many options."), "</li>",
                    "</ul>",
                    "<p style='margin-top: 15px;'><em>", .("Tip: Use the Publication-ready style and choose a P-value adjustment method under Advanced to add FWER-adjusted p-values or FDR q-values."), "</em></p>",
                    "</div>"
                )
                self$results$todo$setContent(todo)
            },

            # Refuse data without rows, and say when a selection is large enough to be slow or hard to read.
            .noteLargeSelection = function() {
                # Check if data has complete rows.
                if (nrow(self$data) == 0) {
                    private$.rejectTable("",
                        .("The data has no rows to analyze. If a row filter is active, it excludes every row; widen or remove it."))
                }

                # Performance safeguards for large datasets
                n_rows <- nrow(self$data)
                n_vars <- length(self$options$vars)
                # na.omit(): unique() keeps NA as a value, which would inflate the
                # level count reported back to the user in the notice below and trip
                # the combination threshold one selection early.
                n_group_levels <- length(unique(stats::na.omit(self$data[[self$options$group]])))
                n_combinations <- n_vars * n_group_levels

                if (n_rows > 50000) {
                    private$.addNotice(
                        "INFO",
                        .("Large dataset - the table may take a while to appear"),
                        sprintf(
                            .("The data has %s rows, well above the 50,000-row point where building this table starts to feel slow. Nothing is wrong with the results - every row is used - but the table can take a while to appear and is rebuilt each time you change an option. If you are still exploring, apply a row filter while you settle on the options and remove it for the final table."),
                            base::format(n_rows, big.mark = ",", scientific = FALSE, trim = TRUE)
                        )
                    )
                }

                if (n_combinations > 100) {
                    private$.addNotice(
                        "INFO",
                        .("Many variable-by-group combinations"),
                        sprintf(
                            .("This selection produces %d variable-by-group combinations (%d variables x %d group levels). Each variable adds rows and one more significance test, so the table becomes long to read and the multiple-testing correction gets more conservative - genuine differences are harder to detect. Consider splitting the variables over two or three separate Cross Table analyses, or grouping rare levels of the grouping variable together."),
                            n_combinations, n_vars, n_group_levels
                        )
                    )
                }
            },

            .dropMissingRows = function(mydata, myvars, mygroup, name_mapping) {
                # Exclude missing data if requested, and say how much went. A
                # Table One that silently drops a quarter of the cohort is not
                # something a clinician can report; the pre-exclusion data is kept
                # so the missing-percentage check below still sees what was there.
                # When excl = TRUE, drop variables that are completely missing
                # (within non-missing group rows) BEFORE listwise deletion so one
                # empty column does not wipe out the entire cohort.
                full_data <- mydata
                n_dropped <- 0L
                n_missing_group <- 0L
                all_missing_pre <- character(0)
                if (self$options$excl) {
                    non_na_grp <- !is.na(mydata[[mygroup]])
                    n_distinct_pre <- vapply(myvars, function(v) {
                        length(unique(stats::na.omit(mydata[[v]][non_na_grp])))
                    }, integer(1))
                    all_missing_pre <- myvars[n_distinct_pre == 0L]
                    if (length(all_missing_pre) > 0L) {
                        private$.addNotice(
                            "WARNING",
                            .("Variables with no values were left out"),
                            sprintf(
                                .("These variables have no non-missing values among the rows being analyzed, so nothing can be tabulated for them and they were left out of the table: %s."),
                                paste(vapply(all_missing_pre, function(v) .crosstableDisplayName(v, name_mapping), character(1)), collapse = ", ")
                            )
                        )
                        myvars <- setdiff(myvars, all_missing_pre)
                        if (length(myvars) == 0L) {
                            private$.rejectTable(
                                .("Nothing left to tabulate"),
                                .("Every selected variable was left out for the reasons given in the other messages, so there is no table to build. Select at least one variable that has values in the rows being analyzed.")
                            )
                        }
                        mydata <- mydata[, c(myvars, mygroup), drop = FALSE]
                        for (nm in names(mydata)) {
                            lbl <- attr(full_data[[nm]], "label", exact = TRUE)
                            if (!is.null(lbl)) attr(mydata[[nm]], "label") <- lbl
                        }
                    }
                    mydata <- jmvcore::naOmit(mydata)
                    if (nrow(mydata) == 0L) {
                        private$.rejectTable(
                            .("No complete rows"),
                            .("Every row has a missing value in at least one of the selected variables or the grouping variable, so missing-value exclusion leaves no rows to tabulate. Switch off Missing-value exclusion to summarize each variable on its own non-missing values, or remove the variables with the most missing values.")
                        )
                    }
                    n_dropped <- nrow(full_data) - nrow(mydata)
                    if (n_dropped > 0) {
                        pct_dropped <- 100 * n_dropped / nrow(full_data)
                        private$.addNotice(
                            if (pct_dropped > 20) "WARNING" else "INFO",
                            .("Rows excluded for missing values"),
                            sprintf(
                                .("Missing-value exclusion removed %d of %d rows (%s%%) that had a missing value in at least one of the selected variables. Every statistic in the table is computed on the remaining %d rows."),
                                n_dropped, nrow(full_data),
                                base::format(round(pct_dropped, 1), nsmall = 1), nrow(mydata)
                            )
                        )
                    }
                } else if (anyNA(mydata[[mygroup]])) {
                    # Even without listwise exclusion, rows missing the grouping
                    # variable cannot belong to any group column or test. Drop them
                    # here so tangram's N column, summary N, and small-sample guards
                    # agree with gtsummary, arsenal, and finalfit.
                    n_missing_group <- sum(is.na(mydata[[mygroup]]))
                    pct_mg <- 100 * n_missing_group / nrow(full_data)
                    mydata <- mydata[!is.na(mydata[[mygroup]]), , drop = FALSE]
                    for (nm in names(mydata)) {
                        lbl <- attr(full_data[[nm]], "label", exact = TRUE)
                        if (!is.null(lbl)) attr(mydata[[nm]], "label") <- lbl
                    }
                    private$.addNotice(
                        if (pct_mg > 20) "WARNING" else "INFO",
                        .("Rows excluded for missing grouping variable"),
                        sprintf(
                            .("%d of %d rows (%s%%) had a missing value in '%s' and were excluded from all group columns and hypothesis tests. Every statistic in the table is computed on the remaining %d rows."),
                            n_missing_group, nrow(full_data),
                            base::format(round(pct_mg, 1), nsmall = 1),
                            .crosstableDisplayName(mygroup, name_mapping),
                            nrow(mydata)
                        )
                    )
                }

                # Empty levels of the grouping variable would appear as an all-zero
                # column in gtsummary, finalfit and the tangram layouts, and a
                # chi-square on such a table is NaN. Drop them here. Row variables
                # keep their empty levels: a "Grade 4: 0 (0%)" row is legitimate
                # Table One content.
                if (is.factor(mydata[[mygroup]])) {
                    # droplevels() returns a fresh factor and silently discards
                    # the variable label set in .labelData(); without it finalfit
                    # prints the cleaned column name as its dependent label.
                    group_label_attr <- attr(mydata[[mygroup]], "label", exact = TRUE)
                    mydata[[mygroup]] <- droplevels(mydata[[mygroup]])
                    attr(mydata[[mygroup]], "label") <- group_label_attr
                }
                list(mydata = mydata, myvars = myvars, n_dropped = n_dropped, n_missing_group = n_missing_group)
            },

            # Returns the variables the chosen style can tabulate, after naming the others in a notice.
            .dropUntestable = function(mydata, myvars, mygroup, name_mapping, sty) {
                # Variables no engine can tabulate. An all-missing column makes
                # arsenal and finalfit fail with an internal contrasts/dplyr error;
                # a single-valued or single-arm column makes finalfit fail the same
                # way while the other engines show it without a p-value. Say so, and
                # leave them out of the engines that cannot take them, instead of
                # surfacing the engine's error as the whole table.
                n_distinct <- vapply(myvars, function(v) length(unique(stats::na.omit(mydata[[v]]))), integer(1))
                n_groups_present <- vapply(myvars, function(v) {
                    ok <- !is.na(mydata[[v]]) & !is.na(mydata[[mygroup]])
                    length(unique(mydata[[mygroup]][ok]))
                }, integer(1))
                all_missing <- myvars[n_distinct == 0]
                constant <- myvars[n_distinct == 1]
                n_total_groups <- length(unique(stats::na.omit(mydata[[mygroup]])))
                one_arm_only <- if (n_total_groups >= 2) myvars[n_distinct > 1 & n_groups_present < 2] else character(0)
                dropped_vars <- all_missing
                if (identical(sty, "finalfit")) dropped_vars <- unique(c(dropped_vars, constant, one_arm_only))
                if (length(all_missing) > 0) {
                    private$.addNotice(
                        "WARNING",
                        .("Variables with no values were left out"),
                        sprintf(
                            .("These variables have no non-missing values among the rows being analyzed, so nothing can be tabulated for them and they were left out of the table: %s."),
                            paste(vapply(all_missing, function(v) .crosstableDisplayName(v, name_mapping), character(1)), collapse = ", ")
                        )
                    )
                }
                if (length(constant) > 0) {
                    constant_labels <- paste(vapply(constant, function(v) .crosstableDisplayName(v, name_mapping), character(1)), collapse = ", ")
                    private$.addNotice(
                        "WARNING",
                        .("Single-valued variables cannot be compared"),
                        if (identical(sty, "finalfit"))
                            sprintf(.("These variables take a single value in the rows being analyzed, so no comparison between the groups is possible for them: %s. The Clinical summary style cannot build a table that contains them, so they were left out; choose another style to see their row."), constant_labels)
                        else
                            sprintf(.("These variables take a single value in the rows being analyzed, so no comparison between the groups is possible for them and their p-value is blank: %s."), constant_labels)
                    )
                }
                if (length(one_arm_only) > 0) {
                    one_arm_labels <- paste(vapply(one_arm_only, function(v) .crosstableDisplayName(v, name_mapping), character(1)), collapse = ", ")
                    private$.addNotice(
                        "WARNING",
                        .("Variables present in only one group cannot be compared"),
                        if (identical(sty, "finalfit"))
                            sprintf(.("These variables have non-missing values in only one group, so no between-group test can be computed: %s. The Clinical summary style cannot build a table that contains them, so they were left out; choose another style to see their summaries."), one_arm_labels)
                        else
                            sprintf(.("These variables have non-missing values in only one group, so no between-group test can be computed and their p-value is blank: %s."), one_arm_labels)
                    )
                }
                if (length(dropped_vars) > 0) {
                    myvars <- setdiff(myvars, dropped_vars)
                    if (length(myvars) == 0) {
                        private$.rejectTable(
                            .("Nothing left to tabulate"),
                            .("Every selected variable was left out for the reasons given in the other messages, so there is no table to build. Select at least one variable that has values in the rows being analyzed.")
                        )
                    }
                }
                myvars
            },

            .requireTwoGroups = function(group_sizes, mygroup, name_mapping) {
                # A grouping variable with fewer than two non-empty levels produces
                # a table with no p-values at all; arsenal and tangram both return
                # successfully after only a bare R warning, so without this the user
                # sees a complete-looking table containing no comparison.
                if (length(group_sizes) < 2) {
                    group_label <- .crosstableDisplayName(mygroup, name_mapping)
                    present <- if (length(group_sizes) == 1)
                        sprintf(
                            .("Only the level '%s' is left, holding all %d rows."),
                            names(group_sizes)[1], as.integer(group_sizes)[1]
                        )
                    else
                        .("No level of it has any rows left.")
                    private$.rejectTable(
                        .("Only one group - nothing to compare"),
                        sprintf(
                            .("The grouping variable '%s' has fewer than two groups among the rows being analyzed, so there is nothing to compare across and no significance test can be computed. %s Rows dropped by a row filter or by the missing-value setting are not counted here. Widen or remove the row filter, switch off missing-value exclusion, or choose a grouping variable that has at least two levels present in the data."),
                            group_label, present
                        )
                    )
                }
            },

            .engineTable = function(sty, mydata, myvars, mygroup, name_mapping, blocked) {
                # Each engine lives in its own method and returns the rows of its native table
                # (rows, groups, notes: see .fillStyleTable()), the per-variable p-values it
                # displays and, when styledTable is on, the styled HTML. It rejects on an error.
                switch(sty,
                    arsenal   = private$.tableArsenal(mydata, myvars, mygroup, name_mapping, blocked),
                    finalfit  = private$.tableFinalfit(mydata, myvars, mygroup, name_mapping, blocked),
                    gtsummary = private$.tableGtsummary(mydata, myvars, mygroup, name_mapping),
                    private$.tableTangram(mydata, myvars, mygroup, name_mapping)
                )
            },

            .showTable = function(built, sty, mydata, myvars, mygroup) {
                private$.fillStyleTable(built, mydata, myvars, mygroup)
                if (!is.null(built$html))
                    self$results$get(private$.styledTables[[sty]])$setContent(built$html)
                if (!is.null(built$qvalue))
                    self$results$qvalueExplanation$setContent(built$qvalue)
            },

            .completionNotice = function(myvars, style_display) {
                n_vars <- length(myvars)
                group_display <- self$options$group

                private$.addNotice(
                    "INFO",
                    .("Analysis completed"),
                    paste(
                        .fmt(if (n_vars == 1L)
                                 .("{n} variable compared across the levels of {group} using the {style} style.")
                             else
                                 .("{n} variables compared across the levels of {group} using the {style} style."),
                             n = n_vars, group = group_display, style = style_display),
                        .("All hypothesis tests and SMDs are unweighted and assume independent observations (one row per subject); clustered pathology data such as multiple biopsy cores, blocks, or slides per patient require patient-level aggregation or clustered/mixed-effects models.")
                    )
                )
            },

            # .run ----
            .run = function() {
                # Reset notices so the same message is not appended once per run cycle
                private$.noticeList <- list()

                sty <- self$options$sty
                private$.checkOptions()
                # If required options are missing, show a welcome message with instructions.
                if (length(self$options$vars) == 0 || length(self$options$group) == 0) {
                    private$.showWelcome()
                    return()
                }
                self$results$todo$setContent(" ")

                # Every reject() comes before the first write, so a refused run leaves the previous
                # results for jamovi to grey.
                private$.checking <- TRUE

                private$.noteLargeSelection()

                # Read and label data with robust variable name handling.
                cleaneddata <- private$.labelData()
                mydata <- cleaneddata$mydata
                myvars <- cleaneddata$myvars
                mygroup <- cleaneddata$mygroup
                original_names_mapping <- cleaneddata$original_names_mapping

                # Warn explicitly if jamovi dataset weights are attached: crosstable
                # runs unweighted per row (weightsSupport: none) so fractional IPTW or
                # survey weights are never silently rounded or row-duplicated.
                if (!is.null(attr(self$data, "jmv-weights", exact = TRUE))) {
                    private$.addNotice(
                        "WARNING",
                        .("Dataset weights are not applied"),
                        .("This analysis runs unweighted per row (weightsSupport: none); active dataset weights are ignored rather than rounded or row-duplicated. Weighted or propensity-weighted cohorts require dedicated survey/weighted estimators.")
                    )
                }

                # Refuse when the grouping variable is also selected in dependent variables.
                if (mygroup %in% myvars) {
                    group_label <- .crosstableDisplayName(mygroup, original_names_mapping)
                    private$.rejectTable(
                        .("Grouping variable also selected as a dependent variable"),
                        sprintf(
                            .("The grouping variable '%s' is also included in Dependent variables, so it cannot be compared against itself. Remove '%s' from Dependent variables or choose a different Grouping variable."),
                            group_label, group_label
                        )
                    )
                }

                full_data <- mydata
                rows <- private$.dropMissingRows(mydata, myvars, mygroup, original_names_mapping)
                mydata <- rows$mydata
                smd_vars <- rows$myvars
                myvars <- private$.dropUntestable(mydata, smd_vars, mygroup, original_names_mapping, sty)

                # Validate analysis assumptions and data quality. The validator
                # returns typed messages; severity is carried as data, not parsed
                # back out of the wording.
                validation_results <- private$.validateAnalysisAssumptions(
                    mydata,
                    myvars,
                    mygroup,
                    name_mapping = original_names_mapping,
                    full_data = full_data,
                    sty = sty,
                    pcat = self$options$pcat,
                    cont = self$options$cont
                )
                # Each data-quality message is one banner of its own severity.
                for (m in validation_results$messages)
                    private$.addNotice(m$type, "", m$text)
                private$.requireTwoGroups(validation_results$group_sizes, mygroup, original_names_mapping)

                # Emit style-specific methodology INFO notes (coded categories,
                # skewness, Hyndman-Fan quantile type, 2x2 Yates correction).
                private$.emitStyleNotes(mydata, myvars, mygroup, original_names_mapping, sty)

                blocked <- validation_results$blocked_anova
                anova_note <- NULL
                if (length(blocked)) {
                    labels <- vapply(blocked, .crosstableDisplayName, character(1),
                                     name_mapping = original_names_mapping)
                    anova_note <- .fmt(
                        .("ANOVA was omitted for {variables} because there is no within-group variation to estimate the residual variance. Only descriptive results are shown for these variables."),
                        variables = paste(labels, collapse = ", "))
                    private$.addNotice("STRONG_WARNING", "", anova_note)
                }
                built <- private$.engineTable(sty, mydata, myvars, mygroup, original_names_mapping, blocked)

                # The table is built: only now replace the previous results.
                private$.checking <- FALSE
                private$.renderNotices()
                private$.clearComputedResults(keep = private$.nativeTable(sty)$name)
                if (is.null(built)) return()
                private$.showTable(built, sty, mydata, myvars, mygroup)
                style_display <- private$.styleTitle(sty)
                private$.checkIgnoredOptions(style_display)
                private$.completionNotice(myvars, style_display)

                # Standardized mean differences (balance diagnostic, style-independent)
                if (isTRUE(self$options$showSMD))
                    private$.populateSMD(
                        data = mydata,
                        vars = smd_vars,
                        group = mygroup,
                        name_mapping = original_names_mapping
                    )

                # Cochran-Armitage test for trend (style-independent)
                if (isTRUE(self$options$trendTest))
                    private$.populateTrend(mydata, smd_vars, mygroup, original_names_mapping)

                # Copy-ready plain-language summary
                if (isTRUE(self$options$showSummary)) {
                    self$results$summary$setContent(private$.summarySentence(
                        mydata, myvars, mygroup, original_names_mapping,
                        group_sizes = validation_results$group_sizes,
                        sparse_pearson = validation_results$sparse_pearson,
                        n_dropped = rows$n_dropped,
                        n_missing_group = rows$n_missing_group,
                        style_display = style_display,
                        pvalues = built$pvalues,
                        method_note = c(anova_note, built$method_note),
                        blocked = blocked
                    ))
                }
            },

            # ----------------------------------------------------------------
            # Style-specific methodology notes and ignored-options guard
            # ----------------------------------------------------------------
            .emitStyleNotes = function(mydata, myvars, mygroup, original_names_mapping, sty) {
                # Numeric columns that look like coded categories
                numeric_as_cat <- myvars[vapply(
                    mydata[myvars],
                    function(v) is.numeric(v) && .crosstableIsCategorical(v),
                    logical(1)
                )]
                if (length(numeric_as_cat) > 0) {
                    numeric_as_cat_labels <- vapply(
                        numeric_as_cat,
                        function(v) .crosstableDisplayName(v, original_names_mapping),
                        character(1)
                    )
                    private$.addNotice(
                        "INFO",
                        .("Numeric variables that look like coded categories"),
                        sprintf(
                            .("These variables are stored as numbers but take 6 or fewer distinct values, so they are most likely category codes such as grade 1, 2, 3: %s. The styles handle them differently: the Publication-ready style tabulates them and uses a chi-square or Fisher's exact test; the Clinical summary style does so only below 5 distinct values, counting missing as one, so a four-value score with missing data is continuous there; the Comprehensive comparison, NEJM, Lancet and Quartile summary styles treat them as continuous (ANOVA or Kruskal-Wallis). Their p-value can therefore change with the style alone. To get the same handling in every style, set their measure type to Nominal or Ordinal in the data. If they really are measurements, choose the Comprehensive comparison, NEJM, Lancet or Quartile summary style: the Publication-ready and Clinical summary styles tabulate them as categories even when their measure type is Continuous."),
                            paste(numeric_as_cat_labels, collapse = ", ")
                        )
                    )
                }

                # Skewness > 1 warning when Mean (SD) is shown (Bulmer, 1979)
                if (identical(self$options$cont, "mean") && sty %in% c("arsenal", "finalfit", "gtsummary")) {
                    skewed <- myvars[vapply(myvars, function(v) {
                        x <- mydata[[v]]
                        if (!is.numeric(x) || .crosstableUsesCatTest(x, sty)) return(FALSE)
                        x <- x[is.finite(x)]
                        if (length(x) < 10) return(FALSE)
                        mx <- mean(x)
                        m2 <- mean((x - mx)^2)
                        m3 <- mean((x - mx)^3)
                        is.finite(m2) && m2 > 0 && abs(m3 / (m2^(3 / 2))) > 1
                    }, logical(1))]
                    if (length(skewed) > 0) {
                        skewed_labels <- vapply(skewed, function(v) .crosstableDisplayName(v, original_names_mapping), character(1))
                        private$.addNotice(
                            "INFO",
                            .("Skewed continuous variables shown as Mean (SD)"),
                            sprintf(
                                .("These continuous variables look markedly skewed, with a long tail on one side (skewness coefficient above 1): %s. Mean (SD) can misrepresent such distributions (Bulmer, 1979); consider switching the statistic to Median (Q1, Q3) in Options."),
                                paste(skewed_labels, collapse = ", ")
                            )
                        )
                    }
                }

                # Disclose Hyndman-Fan quantile type whenever quartiles are displayed
                shows_quartiles <- (sty %in% c("nejm", "lancet", "hmisc")) ||
                    (sty %in% c("arsenal", "finalfit", "gtsummary") && identical(self$options$cont, "median"))
                has_cont_display <- any(vapply(myvars, function(v) {
                    is.numeric(mydata[[v]]) && !.crosstableUsesCatTest(mydata[[v]], sty)
                }, logical(1)))
                if (shows_quartiles && has_cont_display) {
                    q_note <- if (identical(sty, "gtsummary")) {
                        .("Quartiles (Q1, Q3) in the Publication-ready style use Hyndman-Fan quantile type 2 (SAS default), which can differ slightly at small n from R's default type 7 used by the Comprehensive comparison and Clinical summary styles or type 8 used by NEJM, Lancet and Quartile summary (Hyndman & Fan, 1996).")
                    } else if (sty %in% c("arsenal", "finalfit")) {
                        sprintf(.("Quartiles (Q1, Q3) in the %s style use Hyndman-Fan quantile type 7 (R default; Hyndman & Fan, 1996), which can differ slightly at small n from type 2 in the Publication-ready style or type 8 in NEJM, Lancet and Quartile summary."), private$.styleTitle(sty))
                    } else {
                        .("Quartiles in the NEJM, Lancet and Quartile summary styles use Hyndman-Fan quantile type 8 (Hyndman & Fan, 1996), which can differ slightly at small n from type 2 in the Publication-ready style or type 7 in the Comprehensive comparison and Clinical summary styles.")
                    }
                    private$.addNotice("INFO", .("Quartile definition (quantile type)"), q_note)
                }

                # Yates' continuity correction on 2x2 tables
                if (identical(self$options$pcat, "chisq") &&
                    sty %in% c("arsenal", "finalfit", "gtsummary")) {
                    two_by_two <- myvars[vapply(myvars, function(v) {
                        if (!.crosstableUsesCatTest(mydata[[v]], sty)) return(FALSE)
                        tab <- table(mydata[[v]], mydata[[mygroup]])
                        tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                        if (!all(dim(tab) == 2)) return(FALSE)
                        if (identical(sty, "gtsummary")) {
                            exp_c <- tryCatch(suppressWarnings(stats::chisq.test(tab)$expected), error = function(e) NULL)
                            if (!is.null(exp_c) && any(exp_c < 5)) return(FALSE)
                        }
                        TRUE
                    }, logical(1))]
                    if (length(two_by_two) > 0) {
                        two_by_two_labels <- vapply(
                            two_by_two,
                            function(v) .crosstableDisplayName(v, original_names_mapping),
                            character(1)
                        )
                        private$.addNotice(
                            "INFO",
                            .("Chi-square on 2x2 tables is not the same test in every style"),
                            sprintf(
                                .("These variables form a two-by-two table with the grouping variable: %s. With Chi-square selected, the Clinical summary style applies Yates' continuity correction to them while the Comprehensive comparison and Publication-ready styles report the uncorrected Pearson chi-square. The corrected p-value is never the smaller of the two, so a two-by-two p-value can move to the other side of 0.05 when nothing but the style is changed. Fisher's exact test does not involve this choice."),
                                paste(two_by_two_labels, collapse = ", ")
                            )
                        )
                    }
                }
            },

            .checkIgnoredOptions = function(style_display) {
                sty_now <- self$options$sty
                honours <- list(
                    arsenal   = c("pcat", "cont"),
                    finalfit  = c("pcat", "cont"),
                    gtsummary = c("pcat", "cont", "p_adjust"),
                    nejm      = character(0),
                    lancet    = character(0),
                    hmisc     = character(0)
                )
                supported <- honours[[sty_now]]
                if (is.null(supported)) supported <- character(0)

                requested <- character(0)
                if (!identical(self$options$pcat, "chisq"))
                    requested <- c(requested, pcat = .("Chi-square vs Fisher's exact test"))
                if (!identical(self$options$cont, "mean"))
                    requested <- c(requested, cont = .("Mean vs median"))
                if (!identical(self$options$p_adjust, "none"))
                    requested <- c(requested, p_adjust = .("P-value adjustment method"))

                ignored <- requested[!(names(requested) %in% supported)]
                if (length(ignored) > 0) {
                    ignored_text <- paste(
                        .fmt(if (length(ignored) == 1L)
                                 .("The {style} style does not apply the following setting, so the table below is unchanged by it: {settings}.")
                             else
                                 .("The {style} style does not apply the following settings, so the table below is unchanged by them: {settings}."),
                             style = style_display, settings = paste(unname(ignored), collapse = "; ")),
                        if (sty_now %in% c("nejm", "lancet", "hmisc"))
                            .("These styles use their own built-in tests. Choose the Comprehensive comparison, Clinical summary or Publication-ready style to control the test; p-value adjustment is available in the Publication-ready style only.")
                        else
                            .("P-value adjustment is available in the Publication-ready style only."))
                    private$.addNotice("WARNING", "", ignored_text)
                }
            },

            # ----------------------------------------------------------------
            # Table engines. Each returns the list described in .engineTable().
            # pvalues is data.frame(display, p, p_text, q): the per-variable
            # p-values the rendered table shows, consumed by .summarySentence().
            # ----------------------------------------------------------------
            # Select the aggregate caption in the active language, then check
            # it against *every* stratum, including the fallback captions.
            .aggregateLabel = function(groups, overall = FALSE) {
                candidates <- c(if (!overall) .("Total"), .("Overall"), .("All groups"))
                free <- setdiff(candidates, groups)
                if (length(free)) return(free[1L])
                utils::tail(make.unique(c(groups, .("All groups")), sep = " "), 1L)
            },

            # Engines reserve aggregate names and metadata column names. Give
            # conflicting strata internal codes, preserving their factor order.
            .maskGroupLevels = function(mydata, mygroup, mask_all = FALSE) {
                g <- as.factor(mydata[[mygroup]])
                hit <- mask_all | levels(g) %in% c("Total", "Overall", "label", "levels", "p",
                    ".", "variable", "term", "test", "p.value", "group.term", "group.label",
                    "strata.term", "variable.type", names(mydata))
                # Restoring text in rendered HTML must not touch a genuine
                # category label, column name or user-facing variable label.
                labels <- unlist(lapply(mydata, function(x)
                    c(attr(x, "label", exact = TRUE), levels(x),
                      if (is.character(x)) unique(x))), use.names = FALSE)
                prefix <- "crosstablegrouplevel"
                while (any(grepl(prefix, c(labels, names(mydata)), fixed = TRUE)))
                    prefix <- paste0(prefix, "x")
                tokens <- sprintf("%s%08dx", prefix, which(hit))
                map <- stats::setNames(levels(g)[hit], tokens)
                if (any(hit)) {
                    levels(g)[hit] <- names(map)
                    mydata[[mygroup]] <- g
                }
                list(data = mydata, map = map)
            },

            .restoreGroups = function(html, map) {
                for (token in names(map))
                    html <- gsub(token, htmltools::htmlEscape(map[[token]]), html, fixed = TRUE)
                html
            },

            .tableArsenal = function(mydata, myvars, mygroup, name_mapping, blocked = character()) {
                private$.checkpoint()
                cat_test_choice <- if (self$options$pcat == "fisher") "fe" else "chisq"
                categories <- unlist(lapply(mydata[myvars], function(x)
                    if (is.character(x)) unique(x) else levels(x)), use.names = FALSE)
                missing <- .("N-Miss")
                if (missing %in% categories)
                    missing <- utils::tail(make.unique(c(categories, .("Missing (NA)"))), 1L)
                arsenal_control <- arsenal::tableby.control(
                    test = TRUE,
                    total = TRUE,
                    numeric.test = if (self$options$cont == "mean") "anova" else "kwt",
                    cat.test = cat_test_choice,
                    # Override arsenal's default ordered.test = "trend" so jamovi
                    # Ordinal (ordered factor) variables honour the selected pcat test
                    # and agree with the summary sentence and other styles.
                    ordered.test = cat_test_choice,
                    # Allow tests on categorical variables that retain unused row
                    # factor levels (e.g. "Grade 4: 0 (0%)"); untestable single-valued
                    # or single-arm variables are wrapped in notest() below.
                    test.always = TRUE,
                    numeric.stats = if (self$options$cont == "mean") c("Nmiss", "meansd") else c("Nmiss", "median", "q1q3"),
                    stats.labels = list(
                        meansd = .("Mean (SD)"), median = .("Median"), q1q3 = .("Q1, Q3"),
                        Nmiss = missing, Nmiss2 = missing,
                        total = private$.aggregateLabel(levels(as.factor(mydata[[mygroup]]))))
                )

                escaped_group <- .crosstableEscapeVariableNames(mygroup)
                show_median <- identical(self$options$cont, "median")
                ars_terms <- vapply(myvars, function(v) {
                    ev <- .crosstableEscapeVariableNames(v)
                    ok <- !is.na(mydata[[v]]) & !is.na(mydata[[mygroup]])
                    n_dist <- length(unique(mydata[[v]][ok]))
                    n_grp  <- length(unique(mydata[[mygroup]][ok]))
                    untestable <- n_dist < 2L || n_grp < 2L || v %in% blocked
                    # A measurement too small for one decimal ("0.0 (0.0)") carries
                    # its own digits; arsenal reads them from the term, which then
                    # has to name the test the control would have chosen anyway.
                    digits <- if (is.numeric(mydata[[v]]))
                        .crosstableContDigits(mydata[[v]], 1L, show_median) else 1L
                    if (digits > 1L)
                        sprintf("%s(%s, digits = %d)",
                                if (untestable) "notest" else if (show_median) "kwt" else "anova",
                                ev, digits)
                    else if (untestable) paste0("notest(", ev, ")")
                    else ev
                }, character(1))
                ars_formula <- jmvcore::asFormula(
                    paste(escaped_group, "~", paste(ars_terms, collapse = " + ")),
                    additional_allowed_functions = c("notest", "anova", "kwt")
                )

                masked <- private$.maskGroupLevels(mydata, mygroup)
                arsenal_data <- private$.htmlSafeTableData(masked$data)
                fexact <- new.env(parent = emptyenv())
                fexact$failed <- FALSE
                tablearsenal <- tryCatch(arsenal::tableby(
                    formula = ars_formula,
                    data = arsenal_data,
                    control = arsenal_control,
                    digits = 1,
                    digits.count = 0
                ), error = function(e) {
                    if (identical(cat_test_choice, "fe") && grepl("FEXACT", conditionMessage(e), fixed = TRUE)) {
                        fexact$failed <- TRUE
                        return(NULL)
                    }
                    private$.reportTableError(e)
                    NULL
                })
                if (is.null(tablearsenal) && fexact$failed) {
                    # Deterministic seeded Monte Carlo fallback with isolated RNG state
                    mc_seed <- 20260101L
                    arsenal_control$simulate.p.value <- TRUE
                    arsenal_control$B <- 10000L
                    tablearsenal <- tryCatch(
                        withr::with_seed(mc_seed, arsenal::tableby(
                            formula = ars_formula,
                            data = arsenal_data,
                            control = arsenal_control,
                            digits = 1,
                            digits.count = 0
                        )),
                        error = function(e) { private$.reportTableError(e); NULL }
                    )
                    if (!is.null(tablearsenal)) {
                        private$.addNotice(
                            "INFO",
                            .("Monte Carlo Fisher's exact test used"),
                            .fmt(.("Exact Fisher's exact test exceeded memory workspace on a large contingency table in the Comprehensive comparison style, so a Monte Carlo Fisher p-value (B = 10,000, random seed {seed}) was computed instead for every categorical variable in the table."), seed = mc_seed)
                        )
                    }
                }
                if (is.null(tablearsenal)) return(NULL)
                # Per-variable p-values as arsenal computed them.
                pvalues <- private$.pvaluesFromArsenal(tablearsenal, name_mapping)
                c(private$.rowsArsenal(tablearsenal, mydata, myvars, mygroup, pvalues),
                  list(html = if (isTRUE(self$options$styledTable)) private$.styledArsenal(tablearsenal, masked$map),
                       pvalues = pvalues,
                       method_note = if (fexact$failed)
                           .fmt(.("Fisher p-values were estimated by Monte Carlo simulation with 10,000 draws (random seed {seed})."), seed = 20260101L)))
            },

            # styled-html: .styledArsenal the arsenal layout, beside arsenalTable
            # printed-output: .styledArsenal arsenal has no other way to give its markup
            .styledArsenal = function(tab, map) {
                html <- paste(capture.output(summary(tab, text = "html", pfootnote = "html")), collapse = "\n")
                private$.restoreGroups(html, map)
            },

            # .htmlSafeTableData() undone, for a cell that is not markup.
            .unescape = function(x)
                gsub("&amp;", "&", gsub("&gt;", ">", gsub("&lt;", "<", x, fixed = TRUE), fixed = TRUE), fixed = TRUE),

            # The rows and notes of arsenalTable. The cells are arsenal's own data frame of formatted
            # statistics. arsenal gives a variable a heading row, then the missing count (if any), then its
            # statistics or levels. Here the heading and p stand on the first statistic, the missing count last.
            .rowsArsenal = function(tab, mydata, myvars, mygroup, pvalues) {
                raw <- as.data.frame(tab)
                shown <- as.data.frame(summary(tab, text = NULL))
                groups <- levels(as.factor(mydata[[mygroup]]))
                sizes <- summary(tab, text = NULL)$totals[[1L]]
                total <- length(groups) + 2L
                rows <- list(private$.styleRow(label = private$.sizeLabel("arsenal"),
                                               cells = as.character(sizes[seq_along(groups)]),
                                               total = as.character(sizes[length(groups) + 1L])))
                missing_label <- NULL
                for (k in seq_along(myvars)) {
                    idx <- which(raw$variable == myvars[k])
                    lines <- idx[-1L]
                    if (anyNA(mydata[[myvars[k]]])) {
                        lines <- c(lines[-1L], lines[1L])
                    }
                    is_cat <- !is.numeric(mydata[[myvars[k]]])
                    shown_names <- private$.unescape(raw$label[lines])
                    if (!is_cat) {
                        stats <- private$.statLabels("arsenal")
                        shown_names[seq_along(stats)] <- stats
                    }
                    # "N-Miss", or another name when a category is called that
                    if (anyNA(mydata[[myvars[k]]])) missing_label <- shown_names[length(lines)]
                    for (i in seq_along(lines)) {
                        name <- shown_names[i]
                        row <- list(name = pvalues$display[k], level = if (is_cat || i > 1L) name,
                                    label = if (i == 1L) pvalues$display[k] else "", levels = name, var = k,
                                    missing = i == length(lines) && anyNA(mydata[[myvars[k]]]),
                                    cells = unlist(shown[lines[i], 1L + seq_along(groups)], use.names = FALSE),
                                    total = shown[[total]][lines[i]])
                        if (i == 1L) row <- c(row, list(p = pvalues$p[k],
                                                        test = private$.testName(raw$test[idx[1L]], length(groups))))
                        rows[[length(rows) + 1L]] <- do.call(private$.styleRow, row)
                    }
                }
                notes <- list()
                if (any(vapply(mydata[myvars], Negate(is.numeric), logical(1))))
                    notes$categories <- .("Categories show the count and its percentage of the recorded values in the group.")
                if (!is.null(missing_label))
                    notes$missing <- .fmt(.("{label} is the number of missing values."), label = missing_label)
                list(rows = rows, groups = groups, notes = notes)
            },

            .tableFinalfit = function(mydata, myvars, mygroup, name_mapping, blocked = character()) {
                private$.checkpoint()
                # Asking the engine for p-values aborts the entire grid on
                # one FEXACT error. Isolate each test in .pvaluesFromFinalfit().
                masked <- private$.maskGroupLevels(mydata, mygroup)
                # finalfit summarises a numeric column with fewer than 5 distinct
                # values (n_distinct, so NA counts) as a category: its cont_cut
                # rule, which does mutate_at(as.factor) on its copy of the data.
                # The same conversion is made here instead, and only for
                # whole-number codes, so that a measurement such as a dose of
                # 0.25 / 0.5 / 0.75 / 1.25 stays continuous as in every other style.
                ff_data <- masked$data
                # finalfit builds its table with columns of its own (label, n, value, prop,
                # col_total ...), and a user's variable with such a name stops it. Every
                # variable and the group get a neutral name for the call; the label
                # attribute keeps the user's name for the table.
                myvars_term <- sprintf("crosstablevar%04dx", seq_along(myvars))
                group_term <- "crosstablegroupx"
                ff_data <- ff_data[c(mygroup, myvars)]
                for (v in names(ff_data)) {
                    if (is.null(attr(ff_data[[v]], "label", exact = TRUE)))
                        attr(ff_data[[v]], "label") <- v
                }
                names(ff_data) <- c(group_term, myvars_term)
                for (v in myvars_term) {
                    if (is.numeric(ff_data[[v]]) && .crosstableUsesCatTest(ff_data[[v]], "finalfit")) {
                        lbl <- attr(ff_data[[v]], "label", exact = TRUE)
                        ff_data[[v]] <- factor(ff_data[[v]])
                        attr(ff_data[[v]], "label") <- lbl
                    }
                }
                tablefinalfit <- tryCatch(ff_data %>%
                    finalfit::summary_factorlist(
                        .data = .,
                        dependent = group_term,
                        explanatory = myvars_term,
                        total_col = TRUE,
                        p = FALSE,
                        add_dependent_label = TRUE,
                        na_include = FALSE,
                        na_to_p = FALSE,
                        cont = self$options$cont,
                        cont_nonpara = NULL,
                        # cont_cut = 0 switches finalfit's own numeric-to-category
                        # rule off: the loop above has already applied it. Coded
                        # variables stay categories on purpose. This analysis fits no
                        # model, and on the bundled histopathology data the columns
                        # concerned are Grade, Anti-X/Anti-Y intensity (1/2/3) and the
                        # 0/1 markers: Grade prints 25 (31.2) / 27 (33.8) / 28 (35.0),
                        # chisq p = 0.529, not a meaningless "Mean (SD) 2.1 (0.8)".
                        cont_cut = 0,
                        cont_range = TRUE,
                        p_cont_para = "aov",
                        p_cat = self$options$pcat,
                        dependent_label_prefix = "Dependent: ",
                        dependent_label_suffix = "",
                        row_totals_colname = "Total N",
                        row_missing_colname = "Missing N",
                        column = TRUE,
                        orderbytotal = FALSE,
                        digits = c(1, 1, 3, 1, 0),
                        na_include_dependent = FALSE,
                        na_complete_cases = FALSE,
                        fit_id = FALSE,
                        na_to_prop = TRUE,
                        add_col_totals = TRUE,
                        include_col_totals_percent = TRUE,
                        col_totals_rowname = NULL,
                        col_totals_prefix = "",
                        add_row_totals = FALSE,
                        include_row_totals_percent = TRUE,
                        include_row_missing_col = TRUE,
                        catTest = NULL,
                        weights = NULL
                    ), error = function(e) { private$.reportTableError(e); NULL })
                if (is.null(tablefinalfit)) return(NULL)
                restored <- match(names(tablefinalfit), names(masked$map))
                names(tablefinalfit)[!is.na(restored)] <- masked$map[restored[!is.na(restored)]]
                pvalues <- private$.pvaluesFromFinalfit(mydata, myvars, mygroup, name_mapping, blocked)
                # Each variable starts on its labelled row after Total N (%).
                if (length(setdiff(which(nzchar(tablefinalfit[[1]])), 1L)) != length(myvars))
                    jmvcore::reject(.("Could not align test results with the variable labels in the table."))
                unavailable <- which(!is.finite(pvalues$p) & !(myvars %in% blocked))
                note <- NULL
                if (length(unavailable)) {
                    failed <- pvalues$display[unavailable]
                    note <- .fmt(.("The requested p-value was unavailable for {variables}. These estimates are descriptive only."),
                                 variables = paste(failed, collapse = ", "))
                    fisher <- identical(self$options$pcat, "fisher") &&
                        any(vapply(mydata[myvars[unavailable]], .crosstableUsesCatTest,
                                   logical(1), sty = "finalfit"))
                    if (fisher) {
                        note <- paste(note, .("Fisher's exact test could not be completed. No substitute test was used."))
                    }
                    private$.addNotice("WARNING", .("Some tests could not be computed"), note)
                }
                built <- private$.rowsFinalfit(tablefinalfit, pvalues, mydata, myvars, mygroup)
                c(built[c("rows", "groups", "notes")],
                  list(html = if (isTRUE(self$options$styledTable)) {
                           first <- which(nzchar(built$styled[[1]]))[-1L]
                           private$.styledFinalfit(built$styled, replace(character(nrow(built$styled)), first,
                                                                         ifelse(is.finite(pvalues$p), pvalues$p_text, "")))
                       },
                       pvalues = pvalues, method_note = note))
            },

            .tableGtsummary = function(mydata, myvars, mygroup, name_mapping) {
                private$.checkpoint()
                mydata_subset <- private$.gtsummaryData(mydata, myvars, mygroup)
                cat_vars <- setdiff(names(mydata_subset)[vapply(mydata_subset, is.factor, logical(1))], mygroup)
                cont_vars <- setdiff(myvars, cat_vars)

                # The variables whose Fisher's exact test needed the Monte Carlo fallback.
                mc_fisher_vars <- new.env(parent = emptyenv())
                mc_fisher_vars$vars <- character(0)
                gts_test <- private$.gtsummaryTests(mydata_subset, cat_vars, mygroup, mc_fisher_vars)

                # Displayed statistic and test are coupled in arsenal and finalfit
                # but not here: asking for means does not switch gtsummary off its
                # rank-based default.
                if (identical(self$options$cont, "mean") && length(cont_vars) > 0) {
                    private$.addNotice(
                        "INFO",
                        .("Continuous p-values are rank-based in the Publication-ready style"),
                        .("Continuous variables are displayed as Mean (SD), but the Publication-ready style tests them with a rank-based test - Wilcoxon rank-sum for two groups, Kruskal-Wallis for three or more - so the p-value compares the distributions rather than the means. The two do not have to agree. Choose the Comprehensive comparison or Clinical summary style if you need the test to match the statistic on display: both run ANOVA (for two groups, the pooled-variance t-test, which assumes equal variances) when means are shown and Kruskal-Wallis when medians are shown.")
                    )
                }

                tablegtsummary <- private$.gtsummaryObject(mydata_subset, cat_vars, cont_vars, mygroup, gts_test)
                mc_labels <- vapply(mc_fisher_vars$vars, function(v) .crosstableDisplayName(v, name_mapping), character(1))
                if (length(mc_labels) > 0) {
                    private$.addNotice(
                        "INFO",
                        .("Monte Carlo Fisher's exact test used"),
                        sprintf(
                            .("Exact Fisher's exact test exceeded memory workspace for %s, so a Monte Carlo Fisher p-value (B = 10,000, random seed %d) was computed instead."),
                            paste(mc_labels, collapse = ", "), 20260101L
                        )
                    )
                }

                pvalues <- private$.pvaluesFromGtsummary(tablegtsummary, name_mapping)
                private$.noteBlankGtsummaryTests(tablegtsummary, mydata_subset, mygroup, name_mapping)
                c(private$.rowsGtsummary(tablegtsummary, mydata_subset, myvars, mygroup, pvalues, mc_fisher_vars$vars),
                  list(html = if (isTRUE(self$options$styledTable)) private$.styledGtsummary(tablegtsummary),
                       pvalues = pvalues,
                       qvalue = if (!identical(self$options$p_adjust, "none"))
                           private$.qvalueExplanation(self$options$p_adjust),
                       method_note = if (length(mc_labels))
                           .fmt(.("Fisher p-values for {variables} were estimated by Monte Carlo simulation with 10,000 draws (random seed {seed})."),
                                variables = paste(mc_labels, collapse = ", "), seed = 20260101L)))
            },

            # The analysis variables, each categorical one as a factor with its label.
            .gtsummaryData = function(mydata, myvars, mygroup) {
                mydata_subset <- mydata[, c(myvars, mygroup), drop = FALSE]
                for (v in names(mydata_subset)) {
                    x <- mydata_subset[[v]]
                    # A number with few distinct values is a coded category, not a measurement.
                    if (is.factor(x) || !(identical(v, mygroup) || .crosstableIsCategorical(x))) next
                    mydata_subset[[v]] <- factor(x)
                    attr(mydata_subset[[v]], "label") <- attr(x, "label", exact = TRUE)
                }
                mydata_subset
            },

            # The test of each categorical variable, for add_p().
            .gtsummaryTests = function(mydata_subset, cat_vars, mygroup, mc_fisher_vars) {
                # Safe Fisher's exact test wrapper for gtsummary:
                # 1. Drops unused zero-sum rows/columns before calling fisher.test().
                # 2. Uses workspace = 2e7 so large 4x4 sparse tables compute exact p-values
                #    instead of silently blanking out on FEXACT error 6.
                # 3. If exact workspace is still exceeded on huge tables, falls back to
                #    deterministic seeded Monte Carlo Fisher (B = 10,000), restores
                #    .Random.seed, and records the variable for an explicit INFO notice.
                safe_fisher <- function(data, variable, by, ...) {
                    tab <- table(data[[variable]], data[[by]])
                    tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                    if (!all(dim(tab) >= 2L)) {
                        return(dplyr::tibble(p.value = NA_real_, method = "Fisher's exact test"))
                    }
                    res <- tryCatch(stats::fisher.test(tab, workspace = 2e7), error = function(e) NULL)
                    if (!is.null(res)) {
                        return(dplyr::tibble(p.value = res$p.value, method = "Fisher's exact test"))
                    }
                    mc_seed <- 20260101L
                    res_sim <- withr::with_seed(
                        mc_seed,
                        stats::fisher.test(tab, simulate.p.value = TRUE, B = 10000L)
                    )
                    mc_fisher_vars$vars <- unique(c(mc_fisher_vars$vars, variable))
                    dplyr::tibble(p.value = res_sim$p.value, method = "Fisher's exact test (Monte Carlo, B = 10,000)")
                }

                # Assign categorical tests per variable using ACTIVE (non-zero) rows and
                # columns so retained unused factor levels ("Grade 4: 0 (0%)") do not
                # trigger a false switch from Pearson chi-square to Fisher's exact test
                # when all observed cells have expected count >= 5.
                if (length(cat_vars) == 0L) return(NULL)
                stats::setNames(lapply(cat_vars, function(v) {
                    use_fisher <- identical(self$options$pcat, "fisher")
                    if (!use_fisher) {
                        tab <- table(mydata_subset[[v]], mydata_subset[[mygroup]])
                        nz <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                        if (all(dim(nz) >= 2L)) {
                            exp_c <- tryCatch(suppressWarnings(stats::chisq.test(nz)$expected), error = function(e) NULL)
                            if (!is.null(exp_c) && any(exp_c < 5)) use_fisher <- TRUE
                        }
                    }
                    if (use_fisher) safe_fisher else "chisq.test.no.correct"
                }), cat_vars)
            },

            .gtsummaryObject = function(mydata_subset, cat_vars, cont_vars, mygroup, gts_test) {
                stats_cont <- if (self$options$cont == "mean") "{mean} ({sd})" else "{median} ({p25}, {p75})"
                # Two decimals, or more for a measurement too small for two.
                show_median <- identical(self$options$cont, "median")
                gts_digits <- list(all_continuous() ~ 2)
                for (v in cont_vars) {
                    d <- .crosstableContDigits(mydata_subset[[v]], 2L, show_median)
                    if (d > 2L)
                        gts_digits <- c(gts_digits, rlang::new_formula(rlang::call2("all_of", v), d))
                }

                # Keep the missing-value row distinct from real category labels.
                category_labels <- unlist(lapply(mydata_subset[cat_vars], levels), use.names = FALSE)
                missing_label <- .("(Missing)")
                if (missing_label %in% category_labels)
                    missing_label <- utils::tail(make.unique(c(category_labels, .("Missing (NA)"))), 1L)

                tablegtsummary <- tryCatch(
                  mydata_subset %>%
                  tbl_summary(
                    by = dplyr::all_of(mygroup),
                    statistic = list(
                      all_continuous()  ~ stats_cont,
                      all_categorical() ~ "{n}/{N} ({p}%)"
                    ),
                    digits       = gts_digits,
                    missing_text = missing_label,
                    type = list(
                        dplyr::all_of(cat_vars) ~ "categorical",
                        dplyr::all_of(cont_vars) ~ "continuous"
                    )
                  ) %>%
                  add_n() %>%
                  add_overall() %>%
                  add_p(test = gts_test,
                        pvalue_fun = ~ gtsummary::style_pvalue(.x, digits = 3)),
                  error = function(e) { private$.reportTableError(e); NULL })

                p_adjust_method <- self$options$p_adjust
                # Add adjusted p-values/q-values only if adjustment method is not "none"
                if (p_adjust_method != "none") {
                    # Adjusting with only one variable is a no-op; say so below
                    # the table rather than in the warnings panel above it.
                    if (length(cat_vars) + length(cont_vars) == 1) {
                        private$.addNotice(
                            "INFO",
                            .("P-value adjustment with one variable has no effect"),
                            .("The adjusted p-value equals the original p-value: a multiple-testing correction only changes anything when several variables are tested at once.")
                        )
                    }

                    # Determine if this is FWER or FDR method
                    is_fdr <- p_adjust_method %in% c("BH", "BY")

                    # Set column header based on method type
                    adjusted_col_header <- paste0("**",
                        if (is_fdr) .("q-value") else .("adjusted p"), "**")

                    tablegtsummary <- tablegtsummary %>%
                      add_q(
                        # gtsummary calls Benjamini-Hochberg "fdr".
                        method = if (p_adjust_method == "BH") "fdr" else p_adjust_method,
                        pvalue_fun = ~ gtsummary::style_pvalue(.x, digits = 3)
                      ) %>%
                      modify_header(
                        all_stat_cols() ~ "**{level}**\nN = {n} ({style_percent(p)}%)",
                        p.value      ~ paste0("**", .("p-value"), "**"),
                        q.value      ~ adjusted_col_header
                      )
                } else {
                    tablegtsummary <- tablegtsummary %>%
                      modify_header(
                        all_stat_cols() ~ "**{level}**\nN = {n} ({style_percent(p)}%)",
                        p.value      ~ paste0("**", .("p-value"), "**")
                      )
                }

                caption <- private$.aggregateLabel(levels(mydata_subset[[mygroup]]), overall = TRUE)
                tablegtsummary %>%
                  modify_header(stat_0 ~ paste0("**", caption, "**\nN = {n} ({style_percent(p)}%)")) %>%
                  bold_labels()
            },

            # gtsummary leaves p blank when add_p() fails for a variable. Say so.
            .noteBlankGtsummaryTests = function(tablegtsummary, mydata_subset, mygroup, name_mapping) {
                tb_lab <- tryCatch(tablegtsummary$table_body[tablegtsummary$table_body$row_type == "label", , drop = FALSE],
                                   error = function(e) NULL)
                if (!is.null(tb_lab) && nrow(tb_lab) > 0) {
                    unexpected_na <- vapply(seq_len(nrow(tb_lab)), function(i) {
                        if (!is.na(tb_lab$p.value[i])) return(FALSE)
                        v <- as.character(tb_lab$variable[i])
                        if (!(v %in% names(mydata_subset))) return(FALSE)
                        ok <- !is.na(mydata_subset[[v]]) & !is.na(mydata_subset[[mygroup]])
                        length(unique(mydata_subset[[v]][ok])) >= 2L &&
                            length(unique(mydata_subset[[mygroup]][ok])) >= 2L
                    }, logical(1))
                    if (any(unexpected_na)) {
                        na_labels <- vapply(as.character(tb_lab$variable[unexpected_na]),
                                            function(v) .crosstableDisplayName(v, name_mapping), character(1))
                        private$.addNotice(
                            "WARNING",
                            .("Some hypothesis tests could not be computed"),
                            sprintf(
                                .("The Publication-ready style returned a blank p-value for: %s. Inspect cell counts or try an alternative test option."),
                                paste(na_labels, collapse = ", ")
                            )
                        )
                    }
                }
            },

            # styled-html: .styledGtsummary the gtsummary layout, beside gtsummaryTable
            .styledGtsummary = function(tablegtsummary) {
                # gtsummary only Suggests kableExtra and jamovi installs Imports alone,
                # so the dependency is declared here, where it is used. If the package
                # is missing, as_kable_extra() stops with gtsummary's own message.
                requireNamespace("kableExtra", quietly = TRUE)
                table_html <- gtsummary::as_kable_extra(tablegtsummary)
                # kableExtra 1.4.1 pastes a missing style attribute into its footnote CSS.
                # Limit the repair to the opening tag and keep the kable attributes.
                table_html[] <- sub(
                    '^(<[^>]+ style=")NAborder-bottom: 0;"',
                    '\\1border-bottom: 0;"', table_html
                )
                table_html
            },

            # The rows and notes of gtsummaryTable, read from the table body gtsummary keeps. A categorical
            # variable has a heading row there; here the heading, N and p stand on its first level.
            .rowsGtsummary = function(tbl, mydata, myvars, mygroup, pvalues, mc_vars) {
                body <- tbl$table_body
                head <- tbl$table_styling$header
                head <- head[match(c(sprintf("stat_%d", seq_len(nlevels(mydata[[mygroup]]))), "stat_0"), head$column), ]
                cells <- as.matrix(body[head$column])
                cells[is.na(cells)] <- ""
                n_groups <- nrow(head) - 1L
                sizes <- sprintf("%s (%s%%)", head$modify_stat_n, gtsummary::style_percent(head$modify_stat_p))
                rows <- list(private$.styleRow(label = private$.sizeLabel("gtsummary"),
                                               cells = sizes[seq_len(n_groups)], total = sizes[n_groups + 1L]))
                adjusted <- !identical(self$options$p_adjust, "none")
                for (k in seq_along(myvars)) {
                    v <- myvars[k]
                    is_cat <- is.factor(mydata[[v]])
                    lines <- which(body$variable == v & (body$row_type != "label" | !is_cat))
                    for (i in seq_along(lines)) {
                        missing <- body$row_type[lines[i]] == "missing"
                        name <- if (is_cat || missing) body$label[lines[i]] else private$.statLabels("gtsummary")
                        row <- list(name = pvalues$display[k], level = if (is_cat) name,
                                    label = if (i == 1L) pvalues$display[k] else "", levels = name, var = k,
                                    missing = missing, cells = unname(cells[lines[i], seq_len(n_groups)]),
                                    total = unname(cells[lines[i], n_groups + 1L]))
                        if (i == 1L) {
                            method <- body$test_name[body$variable == v][1L]
                            row <- c(row, list(n = sum(!is.na(mydata[[v]])), p = pvalues$p[k], q = if (adjusted) pvalues$q[k],
                                test = private$.testName(if (v %in% mc_vars) "Monte Carlo"
                                                         else if (is_cat && !grepl("chi", method)) "fisher" else method, n_groups)))
                        }
                        rows[[length(rows) + 1L]] <- do.call(private$.styleRow, row)
                    }
                }
                notes <- list(n = .("N is the number of recorded values of the variable in all groups."))
                if (any(vapply(mydata[myvars], is.factor, logical(1))))
                    notes$categories <- .("Categories show the count, the number of recorded values in the group, and the percentage.")
                if (adjusted)
                    notes$adjusted <- .fmt(
                        .("The last column holds the p-values adjusted across all variables of the table by the {method} method."),
                        method = private$.adjustMethod(self$options$p_adjust))
                list(rows = rows, groups = levels(mydata[[mygroup]]), notes = notes)
            },

            .adjustMethod = function(p_adjust_method) switch(p_adjust_method,
                bonferroni = .("Bonferroni"),
                holm = .("Holm"),
                BH = .("Benjamini-Hochberg (FDR)"),
                BY = .("Benjamini-Yekutieli (FDR)")),

            # What the adjusted p-values of the chosen method mean (Html panel).
            .qvalueExplanation = function(p_adjust_method) {
                # Determine method type
                is_fdr <- p_adjust_method %in% c("BH", "BY")

                method_descriptions <- list(
                    "bonferroni" = .("Conservative Family-Wise Error Rate (FWER) control. Multiplies each p-value by the number of tests. Controls probability of any false positive."),
                    "holm" = .("Step-down Family-Wise Error Rate (FWER) control. Less conservative than Bonferroni while maintaining strong control against any false positive."),
                    "BH" = .("False Discovery Rate (FDR) control. Controls the expected proportion of false positives among discoveries. Less conservative than FWER methods."),
                    "BY" = .("False Discovery Rate (FDR) control with additional correction for dependent tests. More conservative than Benjamini-Hochberg but still controls FDR not FWER.")
                )

                q_vs_fwer_bullet <- if (identical(p_adjust_method, "BY")) {
                    paste0("<li>", .("Q-values are greater than or equal to raw p-values. Benjamini-Yekutieli corrects for arbitrary dependence between the tests, and with a small number of variables its q-values can be larger than Bonferroni- or Holm-adjusted p-values."), "</li>")
                } else {
                    paste0("<li>", .("Q-values are greater than or equal to raw p-values and generally smaller than Bonferroni- or Holm-adjusted p-values."), "</li>")
                }

                # Generate method-specific explanation
                if (is_fdr) {
                    paste0(
                        "<div style='background-color: rgba(33, 152, 255, 0.07); padding: 15px; margin-top: 20px; border-radius: 5px; border: 1px solid #4682b4; color: inherit;'>",
                        "<h4 style='margin-top: 0;'>", .fmt(.("Multiple Testing Correction: {method}"), method = private$.adjustMethod(p_adjust_method)), "</h4>",
                        "<p>", .fmt(.("Method: {desc}"), desc = method_descriptions[[p_adjust_method]]), "</p>",
                        "<p><strong>", .("What are Q-values?"), "</strong><br>",
                        .("Q-values represent the False Discovery Rate (FDR) - the expected proportion of false positives among your discoveries. Unlike FWER methods that control the probability of any false positive, FDR methods allow a controlled proportion of false discoveries."), "</p>",
                        "<p><strong>", .("How to interpret:"), "</strong></p>",
                        "<ul>",
                        "<li>", .("Q-value = 0.05: At a 0.05 threshold, the expected false-discovery proportion is at most 5% over repeated samples under the method's assumptions."), "</li>",
                        "<li>", .("Q-value = 0.10: Target FDR at most 10% over repeated samples (an exploratory convention)."), "</li>",
                        q_vs_fwer_bullet,
                        "</ul>",
                        "<p><strong>", .("When to use FDR control:"), "</strong></p>",
                        "<ul>",
                        "<li>", .("Exploratory analyses where discovering patterns is the goal."), "</li>",
                        "<li>", .("Genomic/proteomic studies with hundreds or thousands of tests."), "</li>",
                        "<li>", .("Screening studies to generate hypotheses for follow-up."), "</li>",
                        "<li>", .("When you can tolerate a small proportion of false positives."), "</li>",
                        "</ul>",
                        "<p><strong>", .("Important considerations:"), "</strong></p>",
                        "<ul>",
                        "<li>", .("BH requires independence or suitable positive dependence; BY controls FDR under arbitrary dependence between tests."), "</li>",
                        "<li>", .("FDR and FWER are different error criteria; BY can be more conservative than Bonferroni/Holm."), "</li>",
                        "<li>", .("Should not replace careful hypothesis planning and validation."), "</li>",
                        "</ul>",
                        "<p><small><em>", .fmt(.("Correction applied using the {method} method."), method = private$.adjustMethod(p_adjust_method)), "</em></small></p>",
                        "</div>"
                    )
                } else {
                    paste0(
                        "<div style='background-color: rgba(33, 152, 255, 0.07); padding: 15px; margin-top: 20px; border-radius: 5px; border: 1px solid #4682b4; color: inherit;'>",
                        "<h4 style='margin-top: 0;'>", .fmt(.("Multiple Testing Correction: {method}"), method = private$.adjustMethod(p_adjust_method)), "</h4>",
                        "<p>", .fmt(.("Method: {desc}"), desc = method_descriptions[[p_adjust_method]]), "</p>",
                        "<p><strong>", .("What are Adjusted P-values?"), "</strong><br>",
                        .("Adjusted p-values control the Family-Wise Error Rate (FWER) - the probability of making at least one false positive across all tests. FWER methods (Bonferroni; Holm, 1979) provide strong control against any false positive across the tested variables."), "</p>",
                        "<p><strong>", .("How to interpret:"), "</strong></p>",
                        "<ul>",
                        "<li>", .("Adjusted p < 0.05: Meets the conventional \u03B1 = 0.05 FWER threshold across the tested variables."), "</li>",
                        "<li>", .("Adjusted p \u2265 0.05: Does not reach the \u03B1 = 0.05 threshold after correction."), "</li>",
                        "<li>", .("Adjusted p-values are greater than or equal to raw p-values (capped at 1; Holm is uniformly at least as powerful as Bonferroni, while Benjamini-Yekutieli FDR can exceed Bonferroni/Holm for small numbers of tests)."), "</li>",
                        "</ul>",
                        "<p><strong>", .("When to use FWER control:"), "</strong></p>",
                        "<ul>",
                        "<li>", .("Confirmatory studies where false positives are costly."), "</li>",
                        "<li>", .("Clinical trials with regulatory requirements."), "</li>",
                        "<li>", .("When testing pre-specified hypotheses."), "</li>",
                        "<li>", .("When even a single false positive is unacceptable."), "</li>",
                        "</ul>",
                        "<p><strong>", .("Important considerations:"), "</strong></p>",
                        "<ul>",
                        "<li>", .("Very conservative - may miss true effects (reduced power)."), "</li>",
                        "<li>", .("With many tests (>10), corrections can be extremely stringent."), "</li>",
                        "<li>", .("Consider FDR methods (BH/BY) for exploratory research with many tests."), "</li>",
                        "</ul>",
                        "<p><small><em>", .fmt(.("Correction applied using the {method} method."), method = private$.adjustMethod(p_adjust_method)), "</em></small></p>",
                        "</div>"
                    )
                }
            },

            .tableTangram = function(mydata, myvars, mygroup, name_mapping) {
                private$.checkpoint()
                # Decimals are set per continuous variable ("age[1]") instead of
                # with one digits argument for the whole table: digits = 1 also
                # rounded every proportion to one decimal (0.252 and 0.349 both
                # "0.3"). Proportions now keep tangram's three decimals; a
                # continuous row keeps one decimal, or more when its values are
                # too small for that (tangram's own estimate).
                tangram_terms <- vapply(myvars, function(v) {
                    term <- .crosstableEscapeVariableNames(v)
                    if (!is.numeric(mydata[[v]])) return(term)
                    # format_guess() has no answer for an all-missing or constant
                    # column; one decimal is the fallback, as for ordinary scales.
                    d <- tryCatch(suppressWarnings(as.integer(tangram::format_guess(mydata[[v]]))[1L]),
                                  error = function(e) NA_integer_)
                    sprintf("%s[%d]", term, if (is.na(d)) 1L else max(1L, d))
                }, character(1))
                # Tangram assigns the pooled measurements to its Overall key.
                masked <- private$.maskGroupLevels(mydata, mygroup, mask_all = TRUE)
                tab <- tryCatch(tangram::tangram(
                    paste(.crosstableEscapeVariableNames(mygroup), "~", paste(tangram_terms, collapse = " + ")),
                    masked$data,
                    transform = tangram::hmisc,
                    id = "tbl3",
                    test = TRUE,
                    include_p = TRUE
                ), error = function(e) { private$.reportTableError(e); NULL })
                pvalues <- private$.pvaluesRecomputed(mydata, myvars, mygroup, name_mapping)
                notes <- list(
                    cells = .("Continuous variables show the lower quartile, the median and the upper quartile. Categorical variables show the proportion followed by the count over the number of non-missing observations in that group for that variable."),
                    tests = .("The F statistic of a continuous variable is a one-way analysis of variance on the ranks. It approximates the Wilcoxon rank-sum test for two groups and the Kruskal-Wallis test for three or more; its p-value can differ slightly from the exact form of those tests. Categorical variables are tested with Pearson's chi-square test without continuity correction."))
                c(private$.rowsTangram(tab, mydata, myvars, mygroup, pvalues),
                  list(html = if (isTRUE(self$options$styledTable)) private$.styledTangram(tab, masked$map, notes),
                       notes = c(notes, list(second = if (any(vapply(mydata[myvars], function(x) nlevels(tangram::as.categorical(x)) == 2L && !is.numeric(x), logical(1))))
                           .("A variable with two categories is shown by its second category only."))),
                       pvalues = pvalues))
            },

            # styled-html: .styledTangram the NEJM, Lancet and Hmisc layouts, beside tangramTable
            # No .htmlSafeTableData(): tangram::html5() escapes the labels and factor levels itself, and
            # escaping them before showed "Ki-67 &gt;20%". No caption: the results item is already titled.
            .styledTangram = function(tab, map, notes) {
                html <- tryCatch(
                    tangram::html5(tab, fragment = TRUE, id = "tbl3",
                                   style = jmvcore::composeTerm(components = self$options$sty)),
                    error = function(e) { private$.reportTableError(e); NULL })
                html <- private$.restoreGroups(html, map)
                # Grammar of the engine's own footnote ("non-missing value.").
                html <- sub("non-missing value.", "non-missing values.", html, fixed = TRUE)
                # A single-valued or one-arm variable has no test; tangram writes
                # "NA" in its statistic cell where the notices promise a blank one.
                html <- gsub('(<td class="(?:odd|even)">)NA(</td>)', "\\1\\2", html, perl = TRUE)
                paste0(html, paste0("<p style='color: inherit;'>", notes, "</p>", collapse = ""))
            },

            # The rows of tangramTable, read from the cells tangram keeps. A measurement and a variable with one or two
            # categories take one row; any other variable has a heading row there, and here the heading, N and
            # the test stand on its first category. A proportion cell reads "0.513 \\frac{ 61}{119}".
            .rowsTangram = function(tab, mydata, myvars, mygroup, pvalues) {
                g <- as.factor(mydata[[mygroup]])
                at <- seq_len(nlevels(g)) + 2L
                text <- function(line) vapply(tab[[line]][at], function(cell) {
                    cell <- gsub("**", "", as.character(cell), fixed = TRUE)
                    sub("\\\\frac\\{ *([0-9]+)\\}\\{([0-9]+)\\}", "(\\1/\\2)", cell)
                }, character(1), USE.NAMES = FALSE)
                rows <- list(private$.styleRow(label = private$.sizeLabel("hmisc"), cells = as.character(as.integer(table(g)))))
                line <- 2L      # two heading rows
                for (k in seq_along(myvars)) {
                    x <- mydata[[myvars[k]]]
                    is_cat <- !is.numeric(x)
                    lv <- if (is_cat) levels(tangram::as.categorical(x)) else private$.statLabels("hmisc")
                    line <- line + 1L
                    head <- line
                    if (length(lv) <= 2L) lv <- lv[length(lv)]
                    else line <- line + 1L
                    for (i in seq_along(lv)) {
                        cells <- text(line)
                        # "37.0 49.5 64.2": the three quartiles of a measurement
                        if (!is_cat) cells <- gsub(" +", " / ", trimws(cells))
                        row <- list(name = pvalues$display[k], level = if (is_cat) lv[i],
                                    label = if (i == 1L) pvalues$display[k] else "", levels = lv[i], var = k, cells = cells)
                        if (i == 1L) row <- c(row, list(
                            n = as.integer(tab[[head]][[2L]]), p = pvalues$p[k], test = pvalues$test[k],
                            statistic = if (is.finite(pvalues$p[k])) pvalues$statistic[k] else "", df = pvalues$df[k]))
                        rows[[length(rows) + 1L]] <- do.call(private$.styleRow, row)
                        if (i < length(lv)) line <- line + 1L
                    }
                }
                if (line != length(tab))
                    jmvcore::reject(.("Could not align test results with the variable labels in the table."))
                list(rows = rows, groups = levels(g))
            },

            # ----------------------------------------------------------------
            # Per-variable p-values, read back from each engine's own object so
            # the summary sentence can never disagree with the table.
            # ----------------------------------------------------------------
            .pvaluesFrame = function(display, p, p_text = NULL, q = NA_real_) {
                if (is.null(p_text)) p_text <- private$.formatP(p)
                data.frame(display = unname(display), p = as.numeric(p), p_text = p_text,
                           q = as.numeric(q), stringsAsFactors = FALSE)
            },

            # "= 0.028", "< 0.001" or "n/a"; the caller supplies the "p"/"q".
            .formatP = function(p) {
                # A p-value just under 0.05 gets the extra decimals that keep it
                # from printing as "= 0.050" in a sentence that calls it < 0.05.
                # Past six decimals it is written as "< 0.05".
                digits <- ifelse(!is.na(p) & p < 0.05,
                    3L + (round(p, 3) >= 0.05) + (round(p, 4) >= 0.05) + (round(p, 5) >= 0.05),
                    3L)
                ifelse(is.na(p), "n/a",
                       ifelse(p < 0.001, "< 0.001",
                              ifelse(p < 0.05 & round(p, 6) >= 0.05, "< 0.05",
                                     paste0("= ", sprintf("%.*f", digits, p)))))
            },

            .pvaluesFromArsenal = function(tab, name_mapping) {
                df <- tryCatch(unique(as.data.frame(tab)[, c("variable", "p.value")]), error = function(e) NULL)
                if (is.null(df) || nrow(df) == 0) return(NULL)
                private$.pvaluesFrame(
                    display = vapply(as.character(df$variable), function(v) .crosstableDisplayName(v, name_mapping), character(1)),
                    p = df$p.value)
            },

            .pvaluesFromFinalfit = function(mydata, myvars, mygroup, name_mapping, blocked = character()) {
                # Preserve finalfit's test choices, including its low-cardinality
                # numeric rule and the continuity correction for 2 x 2 tables.
                g <- mydata[[mygroup]]
                p_num <- vapply(myvars, function(v) {
                    private$.checkpoint()
                    if (v %in% blocked) return(NA_real_)
                    x <- mydata[[v]]
                    ok <- !is.na(x) & !is.na(g)
                    tryCatch({
                        gg <- droplevels(factor(g[ok]))
                        if (nlevels(gg) < 2L) return(NA_real_)
                        is_cat <- .crosstableUsesCatTest(x, "finalfit")
                        if (is_cat) {
                            tab <- table(droplevels(factor(x[ok])), gg)
                            tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                            if (!all(dim(tab) >= 2L)) return(NA_real_)
                            if (identical(self$options$pcat, "fisher")) {
                                stats::fisher.test(tab)$p.value
                            } else {
                                suppressWarnings(stats::chisq.test(tab, correct = TRUE)$p.value)
                            }
                        } else if (identical(self$options$cont, "mean")) {
                            stats::anova(stats::lm(x[ok] ~ gg))[["Pr(>F)"]][1]
                        } else {
                            stats::kruskal.test(x[ok] ~ gg)$p.value
                        }
                    }, error = function(e) NA_real_)
                }, numeric(1))
                # The test behind each p-value above, for the footnote on its cell.
                tests <- vapply(myvars, function(v) {
                    x <- mydata[[v]]
                    ok <- !is.na(x) & !is.na(g)
                    two_groups <- length(unique(g[ok])) == 2L
                    if (.crosstableUsesCatTest(x, "finalfit")) {
                        if (identical(self$options$pcat, "fisher")) .("Fisher's exact test")
                        else if (two_groups && length(unique(x[ok])) == 2L)
                            .("Pearson's chi-square test with Yates' continuity correction")
                        else .("Pearson's chi-square test")
                    } else if (identical(self$options$cont, "mean")) {
                        if (two_groups) .("One-way ANOVA, which for two groups is the pooled-variance t-test")
                        else .("One-way ANOVA")
                    } else {
                        .("Kruskal-Wallis test")
                    }
                }, character(1))
                disp <- vapply(myvars, function(v) .crosstableDisplayName(v, name_mapping), character(1))
                cbind(private$.pvaluesFrame(display = disp, p = p_num),
                      test = unname(tests), stringsAsFactors = FALSE)
            },

            .pvaluesFromGtsummary = function(tbl, name_mapping) {
                tb <- tryCatch(tbl$table_body, error = function(e) NULL)
                if (is.null(tb) || !all(c("variable", "row_type", "p.value") %in% names(tb))) return(NULL)
                lab <- tb[tb$row_type == "label", , drop = FALSE]
                if (nrow(lab) == 0) return(NULL)
                private$.pvaluesFrame(
                    display = vapply(as.character(lab$variable), function(v) .crosstableDisplayName(v, name_mapping), character(1)),
                    p = lab$p.value,
                    q = if ("q.value" %in% names(lab)) lab$q.value else NA_real_)
            },

            .pvaluesRecomputed = function(mydata, myvars, mygroup, name_mapping) {
                # tangram does not expose its test results, so they are recomputed
                # with the tests its table actually prints: Pearson's chi-square
                # without continuity correction for factors, and for numeric
                # columns the Hmisc-style F approximation to the Wilcoxon /
                # Kruskal-Wallis test, i.e. an ANOVA on the ranks (verified: the
                # NEJM table prints "F 1,118 = 4.68, P = 0.03" and this reproduces
                # F = 4.6814, P = 0.0325; kruskal.test() would give 0.0331). The
                # test suite checks both against the rendered table.
                g <- mydata[[mygroup]]
                none <- list(p = NA_real_, statistic = NA_real_, df = "", test = "")
                tests <- lapply(myvars, function(v) {
                    x <- mydata[[v]]
                    ok <- !is.na(x) & !is.na(g)
                    tryCatch({
                        gg <- droplevels(factor(g[ok]))
                        if (nlevels(gg) < 2L || length(unique(x[ok])) < 2L) return(none)
                        if (is.numeric(x)) {
                            fit <- stats::anova(stats::lm(rank(x[ok]) ~ gg))
                            list(p = fit[["Pr(>F)"]][1], statistic = fit[["F value"]][1],
                                 df = paste(fit[["Df"]], collapse = ", "),
                                 test = if (nlevels(gg) == 2L) .("Wilcoxon rank-sum test, F approximation")
                                        else .("Kruskal-Wallis test, F approximation"))
                        } else {
                            tab <- table(droplevels(factor(x[ok])), gg)
                            tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                            if (!all(dim(tab) >= 2L)) return(none)
                            fit <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
                            list(p = fit$p.value, statistic = unname(fit$statistic), df = as.character(fit$parameter),
                                 test = .("Pearson's chi-square test without continuity correction"))
                        }
                    }, error = function(e) none)
                })
                field <- function(name, type) vapply(tests, `[[`, type, name)
                cbind(private$.pvaluesFrame(
                          display = vapply(myvars, function(v) .crosstableDisplayName(v, name_mapping), character(1)),
                          p = field("p", 0)),
                      statistic = field("statistic", 0), df = field("df", ""), test = field("test", ""),
                      stringsAsFactors = FALSE)
            },

            # ----------------------------------------------------------------
            # Copy-ready plain-language summary (shown when showSummary is on)
            # ----------------------------------------------------------------
            .summarySentence = function(mydata, myvars, mygroup, name_mapping, group_sizes,
                                        n_dropped, style_display, pvalues, n_missing_group = 0L,
                                        sparse_pearson = character(), method_note = NULL, blocked = character()) {
                # Assembled as plain text and HTML-escaped ONCE at the end: that
                # covers the user's variable names and the "<" in "p < 0.05"
                # alike, with no double escaping.
                sty <- self$options$sty
                cont <- self$options$cont
                pcat <- self$options$pcat
                p_adjust <- self$options$p_adjust
                n_groups <- length(group_sizes)

                var_labels <- vapply(myvars, function(v) .crosstableDisplayName(v, name_mapping), character(1))
                group_label <- .crosstableDisplayName(mygroup, name_mapping)
                group_sizes_txt <- paste(
                    sprintf("%s n = %d", names(group_sizes), as.integer(group_sizes)),
                    collapse = "; ")

                # The tests each style actually runs (see the notices for why they
                # differ); wording is kept in step with those notices.
                cat_test <- switch(sty,
                    arsenal   = if (identical(pcat, "fisher")) .("Fisher's exact test") else .("Pearson's chi-square test without continuity correction"),
                    finalfit  = if (identical(pcat, "fisher")) .("Fisher's exact test") else .("the chi-square test with Yates' continuity correction on 2x2 tables"),
                    gtsummary = if (identical(pcat, "fisher")) .("Fisher's exact test") else .("the chi-square test, switching to Fisher's exact test where an expected count was below 5"),
                    .("Pearson's chi-square test"))
                cont_test <- if (sty %in% c("arsenal", "finalfit")) {
                    if (identical(cont, "mean")) {
                        if (n_groups == 2) .("one-way ANOVA, which for two groups is the pooled-variance t-test") else .("one-way ANOVA")
                    } else {
                        .("the Kruskal-Wallis test")
                    }
                } else if (identical(sty, "gtsummary")) {
                    if (n_groups == 2) .("the Wilcoxon rank-sum test") else .("the Kruskal-Wallis test")
                } else {
                    if (n_groups == 2) .("the Wilcoxon rank-sum test, through the F approximation the NEJM, Lancet and Quartile summary styles use") else .("the Kruskal-Wallis test, through the F approximation the NEJM, Lancet and Quartile summary styles use")
                }

                parts <- sprintf(
                    if (length(myvars) == 1L)
                        .("Cross table of %d rows comparing %d variable (%s) across %s (%s) using the %s style.")
                    else
                        .("Cross table of %d rows comparing %d variables (%s) across %s (%s) using the %s style."),
                    nrow(mydata), length(myvars), paste(var_labels, collapse = ", "),
                    group_label, group_sizes_txt, style_display)
                if (n_dropped > 0) {
                    n_all <- nrow(mydata) + n_dropped
                    parts <- c(parts, sprintf(
                        .("%d of %d rows (%s%%) were excluded for missing values in the selected variables."),
                        n_dropped, n_all, base::format(round(100 * n_dropped / n_all, 1), nsmall = 1)))
                } else if (n_missing_group > 0) {
                    n_all <- nrow(mydata) + n_missing_group
                    parts <- c(parts, sprintf(
                        .("%d of %d rows (%s%%) were excluded for missing values in %s."),
                        n_missing_group, n_all, base::format(round(100 * n_missing_group / n_all, 1), nsmall = 1),
                        group_label))
                }
                test_vars <- setdiff(myvars, blocked)
                if (!length(test_vars)) {
                    text <- htmltools::htmlEscape(paste(c(parts, method_note), collapse = " "))
                    return(paste0("<p>", text, "</p>"))
                }
                uses_cat <- vapply(mydata[test_vars], .crosstableUsesCatTest, logical(1), sty = sty)
                parts <- c(parts, if (all(uses_cat))
                    .fmt(.("Categorical variables were compared with {test}."), test = cat_test)
                else if (!any(uses_cat))
                    .fmt(.("Continuous variables were compared with {test}."), test = cont_test)
                else sprintf(
                    .("Categorical variables were compared with %s and continuous variables with %s."),
                    cat_test, cont_test))
                parts <- c(parts, method_note)

                if (is.null(pvalues) || nrow(pvalues) == 0 || all(is.na(pvalues$p))) {
                    parts <- c(parts, .("Per-variable p-values could not be read from the table, so no significance summary is given."))
                } else {
                    # With one variable the adjusted value is the p-value itself.
                    use_q <- identical(sty, "gtsummary") && !identical(p_adjust, "none") &&
                        sum(!is.na(pvalues$q)) > 1L
                    if (use_q) {
                        method <- c(bonferroni = "Bonferroni", holm = "Holm",
                                    BH = "Benjamini-Hochberg", BY = "Benjamini-Yekutieli")[[p_adjust]]
                        is_fdr <- p_adjust %in% c("BH", "BY")
                        n_adj <- sum(!is.na(pvalues$q))
                        sig <- pvalues[!is.na(pvalues$q) & pvalues$q < 0.05, , drop = FALSE]
                        item <- if (is_fdr) .("{variable} (p {p}, q {q})") else .("{variable} (p {p}, adjusted p {q})")
                        listing <- paste(vapply(seq_len(nrow(sig)), function(i)
                            .fmt(item, variable = sig$display[i], p = sig$p_text[i],
                                 q = private$.formatP(sig$q[i])), character(1)), collapse = ", ")
                        parts <- c(parts, if (nrow(sig) > 0) {
                            .fmt(if (is_fdr)
                                     .("After {method} adjustment across the {n} variables, {k} differed between the groups at q < 0.05: {listing}.")
                                 else
                                     .("After {method} adjustment across the {n} variables, {k} differed between the groups at an adjusted p-value below 0.05: {listing}."),
                                 method = method, n = n_adj, k = nrow(sig), listing = listing)
                        } else {
                            .fmt(if (is_fdr)
                                     .("After {method} adjustment across the {n} variables, none differed between the groups at q < 0.05.")
                                 else
                                     .("After {method} adjustment across the {n} variables, none differed between the groups at an adjusted p-value below 0.05."),
                                 method = method, n = n_adj)
                        })
                    } else {
                        # Keep the reported p-values, but carry the reliability
                        # warning into the summary when it is copied on its own.
                        sparse <- pvalues$display %in% sparse_pearson & !is.na(pvalues$p)
                        if (any(sparse)) {
                            listing <- sprintf("%s (p %s)", pvalues$display[sparse],
                                               pvalues$p_text[sparse])
                            parts <- c(parts, sprintf(
                                .("The chi-square approximation is unreliable for %s because of low expected counts. Check these comparisons with an exact test before drawing conclusions."),
                                paste(listing, collapse = ", ")))
                            pvalues <- pvalues[!sparse, , drop = FALSE]
                        }
                        n_tested <- sum(!is.na(pvalues$p))
                        sig <- pvalues[!is.na(pvalues$p) & pvalues$p < 0.05, , drop = FALSE]
                        listing <- paste(sprintf("%s (p %s)", sig$display, sig$p_text), collapse = ", ")
                        if (n_tested > 0) parts <- c(parts, if (nrow(sig) > 0) {
                            if (n_tested == 1L)
                                .fmt(.("At p < 0.05, the one variable tested differed between the groups: {listing}."),
                                     listing = listing)
                            else
                                sprintf(.("At p < 0.05, %d of %d variables differed between the groups: %s."),
                                        nrow(sig), n_tested, listing)
                        } else
                            if (any(sparse))
                                .("No other variable differed between the groups at p < 0.05.")
                            else .("No variable differed between the groups at p < 0.05."))
                        if (n_tested > 1L)
                            parts <- c(parts, .fmt(
                                .("These {n} p-values are not adjusted for multiple testing, so about 1 in 20 variables that do not truly differ between the groups still reaches p < 0.05 by chance; the Publication-ready style offers a P-value adjustment method."),
                                n = n_tested))
                    }
                }
                paste0("<p style='color: inherit;'>",
                       htmltools::htmlEscape(paste(parts, collapse = " ")),
                       "</p>")
            },

            # ----------------------------------------------------------------
            # Standardized mean differences (balance diagnostic for two groups)
            # ----------------------------------------------------------------
            .populateSMD = function(data, vars, group, name_mapping = NULL) {
                tab <- self$results$smdTable
                if (length(vars) == 0 || length(group) == 0) return()

                # Every row starts blank: an unset cell is drawn as a missing
                # value, also for a variable that was left out of the table.
                for (key in tab$rowKeys)
                    tab$setRow(rowKey = key, values = list(
                        vtype = "", smd = "", absSMD = "", balance = ""))

                g <- data[[group]]
                if (!is.factor(g)) g <- as.factor(g)
                g <- droplevels(g)
                if (nlevels(g) != 2) {
                    tab$setNote("smd", sprintf(
                        .("Standardized mean differences require exactly two groups; cells are left empty because the grouping variable has %d levels."),
                        nlevels(g)), init = FALSE)
                    return()
                }
                levs <- levels(g)
                i1 <- !is.na(g) & g == levs[1]
                i2 <- !is.na(g) & g == levs[2]
                any_undefined <- FALSE

                for (v in vars) {
                    private$.checkpoint()
                    x <- data[[v]]
                    isNum <- is.numeric(x) && !is.factor(x)
                    smd <- NA_real_; vtype <- .("categorical")
                    if (isNum) {
                        # Label numeric codes so this row cannot contradict the
                        # coded-variable note above the table. Keep an all-missing
                        # numeric column plain (0 distinct values is not coded categories).
                        vtype <- if (any(!is.na(x)) && .crosstableIsCategorical(x))
                            .("continuous (numeric codes)") else .("continuous")
                        x1 <- x[i1]; x2 <- x[i2]
                        smd <- private$.smdContinuous(x1, x2)
                    } else {
                        parent_lv <- if (is.factor(x)) levels(x) else NULL
                        smd <- private$.smdCategorical(x[i1], x[i2], parent_levels = parent_lv)
                    }
                    if (is.na(smd)) any_undefined <- TRUE
                    a <- abs(smd)
                    bal <- if (is.na(a)) "-"
                           else if (a < 0.1) .("negligible (< 0.1)")
                           else if (a < 0.2) .("small (0.1-0.2)")
                           else .("notable (>= 0.2)")
                    display_name <- .crosstableDisplayName(v, name_mapping)
                    tab$setRow(rowKey = display_name, values = list(
                        variable = private$.cellText(display_name), vtype = vtype,
                        # A categorical SMD has no direction: the binary formula
                        # is signed by whichever level sorts first.
                        smd = if (is.na(smd) || !isNum) "" else smd,
                        absSMD = if (is.na(a)) "" else a, balance = bal))
                }
                base_note <- sprintf(
                    .("Unweighted SMD between '%s' and '%s'. Continuous: (m1 - m2) / sqrt((s1^2 + s2^2)/2); numeric columns with 6 or fewer distinct whole-number values are labeled 'continuous (numeric codes)' and assume an ordered interval scale (not suitable for unordered nominal codes). Categorical: multinomial SMD (Yang & Dalton, 2012). |SMD| < 0.1 conventionally indicates negligible imbalance (Austin, 2009); in small samples, |SMD| frequently exceeds 0.1 by sampling variation alone."),
                    .rocLabel(levs[1], note = TRUE), .rocLabel(levs[2], note = TRUE))
                base_note <- paste(
                    base_note,
                    .("A categorical SMD has no direction, so the SMD cell of a categorical variable is left empty and its size is given under |SMD|.")
                )
                if (any_undefined) {
                    base_note <- paste(
                        base_note,
                        .("A blank |SMD| cell and a dash in Balance indicate an undefined SMD. Possible causes include zero within-group variance, complete separation or too few observations in a group.")
                    )
                }
                tab$setNote("smd", base_note, init = FALSE)
            },

            # Cochran-Armitage test for trend: does the proportion of the second category of a
            # two-category variable change linearly over the ordered groups?
            .populateTrend = function(data, vars, group, name_mapping = NULL) {
                tab <- self$results$trendTable
                for (key in tab$rowKeys)
                    tab$setRow(rowKey = key, values = list(
                        level = "", direction = "", statistic = "", df = "", p = ""))

                g <- data[[group]]
                if (!is.ordered(g)) {
                    tab$setNote("trend",
                        .("The trend test needs groups with a natural order, such as grade or stage. Set the measure type of the grouping variable to Ordinal (in R, use an ordered factor) and check the order of its levels."),
                        init = FALSE)
                    return()
                }
                g <- droplevels(g)
                if (nlevels(g) < 3L) {
                    tab$setNote("trend",
                        .("The trend test needs at least three groups. With two groups, use the p-value in the cross table."),
                        init = FALSE)
                    return()
                }

                tested <- 0L
                sparse <- character()
                for (v in vars) {
                    private$.checkpoint()
                    x <- data[[v]]
                    if (!.crosstableIsCategorical(x)) next
                    counts <- table(g, droplevels(as.factor(x)))
                    n <- rowSums(counts)
                    if (ncol(counts) != 2L || sum(n > 0) < 3L) next
                    # A group without data for this variable leaves the test; the others keep their scores.
                    score <- which(n > 0)
                    counts <- counts[score, , drop = FALSE]
                    n <- n[score]
                    test <- stats::prop.trend.test(counts[, 2L], n, score = score)
                    slope <- sum((score - sum(n * score) / sum(n)) * counts[, 2L])
                    expected <- outer(n, colSums(counts)) / sum(n)
                    display_name <- .crosstableDisplayName(v, name_mapping)
                    if (any(expected < 1) || mean(expected < 5) > 0.2)
                        sparse <- c(sparse, .rocLabel(display_name, note = TRUE))
                    level <- colnames(counts)[2L]
                    tab$setRow(rowKey = display_name, values = list(
                        level = if (nzchar(trimws(level))) private$.cellText(level) else .("Recorded blank"),
                        direction = if (abs(slope) < 1e-8) .("none")
                                    else if (slope > 0) .("increasing") else .("decreasing"),
                        statistic = unname(test$statistic), df = 1L, p = test$p.value))
                    tested <- tested + 1L
                }

                if (tested > 0L)
                    tab$setNote("trend",
                        .("Two-sided Cochran-Armitage test for a linear trend in the proportion of the category counted. Groups are scored 1, 2, 3 and so on in the order of their levels, so neighboring groups are treated as equally far apart. A large p-value does not exclude a pattern that rises and then falls."),
                        init = FALSE)
                if (length(sparse))
                    tab$setNote("sparse", .fmt(
                        .("Expected counts are low for {variables}, so the p-value is approximate and should be read with caution."),
                        variables = paste(sparse, collapse = ", ")), init = FALSE)
                if (tested > 1L)
                    tab$setNote("multiple", .("The p-values of the trend test are not adjusted for multiple testing."), init = FALSE)
                if (tested < length(tab$rowKeys))
                    tab$setNote("blank", .("A blank row means that the variable could not be tested: the trend test needs a variable with exactly two categories and data in at least three groups."), init = FALSE)
            },

            .smdContinuous = function(x1, x2) {
                x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
                if (length(x1) < 2 || length(x2) < 2) return(NA_real_)
                s1 <- stats::var(x1); s2 <- stats::var(x2)
                denom <- sqrt((s1 + s2) / 2)
                if (!is.finite(denom) || denom == 0) return(NA_real_)
                (mean(x1) - mean(x2)) / denom
            },

            .smdCategorical = function(x1, x2, parent_levels = NULL) {
                x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
                obs_lv <- union(levels(factor(x1)), levels(factor(x2)))
                # Preserve parent factor level ordering so a level absent from group 1
                # does not silently reorder lv and flip the sign of a binary SMD.
                lv <- if (!is.null(parent_levels)) {
                    c(intersect(parent_levels, obs_lv), setdiff(obs_lv, parent_levels))
                } else {
                    obs_lv
                }
                k <- length(lv)
                if (k < 2 || length(x1) < 1 || length(x2) < 1) return(NA_real_)
                p1 <- as.numeric(prop.table(table(factor(x1, levels = lv))))
                p2 <- as.numeric(prop.table(table(factor(x2, levels = lv))))
                if (k == 2) {
                    # binary reduces to the two-proportion SMD
                    a <- p1[1]; b <- p2[1]
                    denom <- sqrt((a * (1 - a) + b * (1 - b)) / 2)
                    if (!is.finite(denom) || denom == 0) return(NA_real_)
                    return((a - b) / denom)
                }
                # multinomial SMD (Yang & Dalton 2012): drop last (reference) level
                P1 <- p1[-k]; P2 <- p2[-k]
                Tm <- P1 - P2
                covm <- function(P) { M <- -outer(P, P); diag(M) <- P * (1 - P); M }
                S <- (covm(P1) + covm(P2)) / 2
                Sinv <- tryCatch(MASS::ginv(S), error = function(e) NULL)
                if (is.null(Sinv)) return(NA_real_)
                if (qr(S)$rank < (k - 1)) return(NA_real_)
                val <- as.numeric(t(Tm) %*% Sinv %*% Tm)
                if (!is.finite(val) || val < 0) return(NA_real_)
                sqrt(val)
            }
        ), # End of private list
        public = list(
            #' @description Validate the R selection before loading columns.
            #' @param noThrow Whether initialization errors are stored in the results.
            init = function(noThrow = FALSE) {
                if (identical(self$status, "none"))
                    private$.data <- .descriptivesInput(private$.data, self$options)
                super$init(noThrow = noThrow)
            },
            #' @description
            #' Generate R source code for Cross Table analysis
            #' @return Character string with R syntax for reproducible analysis
            asSource = function() {
                vars <- self$options$vars
                group <- self$options$group

                if (!is.character(vars) || length(vars) == 0 || anyNA(vars) ||
                    !is.character(group) || length(group) != 1 || is.na(group))
                    return('')

                # `encodeString(unname(...), quote = '"')` strips any vector names
                # and produces safely escaped R string literals (handles spaces,
                # internal quotes, backslashes, and newlines).
                vars_lit  <- encodeString(unname(vars), quote = '"')
                vars_arg  <- if (length(vars_lit) == 1L) paste0("vars = ", vars_lit) else
                    paste0("vars = c(", paste(vars_lit, collapse = ", "), ")")
                group_arg <- paste0("group = ", encodeString(unname(group), quote = '"'))

                # Get other arguments using base helper (if available).
                # .asArgs re-emits every option, so strip vars/group to avoid
                # duplicating the manually-built (correctly backtick-quoted) versions.
                args <- ''
                if (!is.null(private$.asArgs)) {
                    args <- private$.asArgs(incData = FALSE)
                }
                if (args != '') {
                    args_lines <- strsplit(args, ",\\s*\\n\\s*")[[1]]
                    args_lines <- args_lines[!grepl("^\\s*(vars|group)\\s*=", args_lines)]
                    args <- if (length(args_lines) > 0) paste(args_lines, collapse = ',\n    ') else ''
                }
                if (args != '')
                    args <- paste0(',\n    ', args)

                # Get package name dynamically
                pkg_name <- utils::packageName()
                if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

                # Build complete function call
                paste0(pkg_name, '::crosstable(\n    data = data,\n    ',
                       vars_arg, ',\n    ', group_arg, args, ')')
            }
        ) # End of public list
    )
