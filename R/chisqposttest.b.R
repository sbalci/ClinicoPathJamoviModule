#' @title Chi-Square Post-Hoc Tests - Enhanced Implementation
#' @description
#' Comprehensive post-hoc analysis for chi-square tests including residuals analysis,
#' pairwise comparisons, and multiple testing corrections. Integrates methods from
#' jamovi forum recommendations and best practices from statistical literature.
#' 
#' @details
#' This enhanced implementation provides three complementary approaches:
#' 1. Residuals Analysis - Identifies which cells contribute to significance (recommended first step)
#' 2. Pairwise Comparisons - Formal hypothesis testing between group pairs
#' 3. Comprehensive Analysis - Combines both approaches with educational guidance
#' 
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom stats chisq.test p.adjust fisher.test qnorm pnorm pchisq qchisq uniroot rmultinom xtabs quantile
#' @importFrom htmltools HTML div h3 h4 h5 p strong em br
#' @importFrom withr with_seed local_seed
#' @importFrom rlang .data
#'
#' @return An \code{R6} class generator object for the \code{chisqposttestClass} backend; used internally by the jamovi analysis wrapper and not called directly.

chisqposttestClass <- if (requireNamespace("jmvcore")) R6::R6Class(
    "chisqposttestClass",
    inherit = chisqposttestBase,
    public = list(
        #' @description Initialize safely when the supplied data has no selected variables.
        #' @param noThrow Whether initialization errors are stored in the results.
        init = function(noThrow = FALSE) {
            if (!is.null(private$.data) && length(self$options$varsRequired) == 0L) {
                private$.data <- data.frame()
            }
            super$init(noThrow = noThrow)
        },

        #' @description
        #' Generate R source code for chisqposttest analysis
        #' @return Character string with R syntax for reproducible analysis
        asSource = function() {
            is_scalar_chr <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
            rows <- self$options$rows
            cols <- self$options$cols
            counts <- self$options$counts

            if (!is_scalar_chr(rows) || !is_scalar_chr(cols))
                return("")

            rows_arg <- paste0("rows = ", encodeString(rows, quote = "\""))
            cols_arg <- paste0("cols = ", encodeString(cols, quote = "\""))
            counts_arg <- if (is_scalar_chr(counts)) {
                paste0(",\n    counts = ", encodeString(counts, quote = "\""))
            } else {
                ""
            }

            # Get other arguments using base helper (if available)
            args <- ""
            if (!is.null(private$.asArgs)) {
                args <- private$.asArgs(incData = FALSE)
            }
            if (args != "") {
                args_lines <- strsplit(args, ",\\s*\\n\\s*")[[1]]
                args_lines <- args_lines[!grepl("^\\s*(rows|cols|counts)\\s*=", args_lines)]
                args <- if (length(args_lines) > 0) {
                    paste(args_lines, collapse = ",\n    ")
                } else {
                    ""
                }
            }
            if (args != "")
                args <- paste0(",\n    ", args)

            # Resolve the namespace this class was DEFINED in, not the one that
            # happens to be calling. utils::packageName() defaults to parent.frame(),
            # which from inside an R6 method is the caller's frame - so it returned
            # the caller's package (or NULL, falling through to a hard-coded
            # "ClinicoPath" that a ClinicoPathDescriptives-only user cannot load).
            pkg_name <- environmentName(topenv(environment(self$asSource)))
            if (!is.character(pkg_name) || !nzchar(pkg_name) ||
                pkg_name %in% c("R_GlobalEnv", "base"))
                pkg_name <- "ClinicoPath"  # fallback

            # Build complete function call
            paste0(pkg_name, "::chisqposttest(\n    data = data,\n    ",
                   rows_arg, ",\n    ", cols_arg, counts_arg, args, ")")
        }
    ), # End of public list
    private = list(

        # Escape character scalars and drop undeclared/list/named option payloads
        # when generating the jamovi R syntax pane (defense against poisoned .omv/.omt).
        .sourcifyOption = function(option) {
            if (!option$name %in% names(formals(chisqposttest)))
                return("")
            value <- option$value
            if (is.list(value) || !is.null(names(value)) || length(value) != 1L)
                return("")
            if (is.character(value)) {
                if (is.na(value) || identical(value, option$default))
                    return("")
                return(paste0(option$name, " = ", encodeString(value, quote = "\"")))
            }
            super$.sourcifyOption(option)
        },

        # Notice collection helpers. A single Preformatted (plain-text) output item
        # centralizes all analysis notices in plain text (project convention:
        # notice content must be plain text, no HTML). ====
        .noticeList = list(),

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
            .renderNativeNotices(self, private$.noticeList)
        },

        # Red error box for the `todo` element. Callers push the SAME sentence to
        # the notices panel first, so the two never disagree and the panel is not
        # left empty on the very runs where it matters most.
        .errorBox = function(msg) {
            paste0("<div style='padding: 15px; background-color: rgba(216, 33, 50, 0.18); border: 1px solid #f5c6cb; color: inherit;'>",
                   "<strong>", .("Error:"), "</strong> ", msg, "</div>")
        },

        # Observation counts for prose. A weighted (counts) table can sum to a
        # non-integer, and sprintf("%d") aborts the whole run on one: whole
        # numbers print as integers, fractional totals keep one decimal.
        .fmtCount = function(x) {
            if (isTRUE(all.equal(x, round(x)))) sprintf("%.0f", x) else sprintf("%.1f", x)
        },

        # Format p-values for narrative prose without rounding a significant
        # p < alpha onto "= alpha" (e.g. p = 0.049996 must not print "= 0.050"
        # alongside "statistically significant at alpha = 0.05").
        .fmtPval = function(p, alpha = NULL) {
            if (!is.finite(p)) return("= NA")
            if (p < 0.001) return("< 0.001")
            if (!is.null(alpha) && is.finite(alpha) && p < alpha && round(p, 3) >= alpha) {
                d <- max(4L, min(6L, as.integer(ceiling(-log10(max(alpha - p, 1e-6)))) + 1L))
                if (round(p, d) < alpha) {
                    return(sprintf(paste0("= %.", d, "f"), p))
                }
                return(sprintf("< %g", alpha))
            }
            sprintf("= %.3f", p)
        },

        # Format integer replicate counts with thousands separators (prettyNum
        # handles 4-digit integers like 2000 -> "2,000", unlike base format()).
        .fmtBigInt = function(x) {
            prettyNum(as.integer(x), big.mark = ",", preserve.width = "none")
        },

        # Protect category/variable labels placed into jmvcore::Table cells:
        # jamovi's client parses table cell text as HTML, so "<pT2" or "<Grade2"
        # would open a tag and disappear (do not use htmlEscape, which shows
        # literal "&lt;" in table cells; insert a space after "<" before tag chars).
        .safeTableLabel = function(x) {
            gsub("<([A-Za-z/!?])", "< \\1", as.character(x))
        },

        # Format format.pval() output with "=" only when format.pval() did not
        # already prepend "<" (prevents malformed "p = <2e-16" double operators).
        .fmtPvalEq = function(p, digits = 3) {
            s <- format.pval(p, digits = digits)
            if (startsWith(trimws(s), "<")) s else paste("=", s)
        },

        # Display label for the machine key kept in result$test_used. Every
        # branch in the code compares the KEY, so translating the label cannot
        # change which test the code believes it ran.
        .testMethodLabel = function(key) {
            switch(key,
                fisher    = .("Fisher's exact"),
                fisher_mc = .("Fisher's exact (Monte Carlo)"),
                .("Chi-square"))
        },

        .init = function() {
            # Prevent analysis from running without variables selected
            if (is.null(self$options$rows) || is.null(self$options$cols)) {
                return()
            }
        },
        
        # Enhanced helper functions for comprehensive analysis ----
        
        # Analyze residuals with proper statistical corrections and explicit methodology
        .analyzeResiduals = function(chi_result, contingency_table, alpha = 0.05, cutoff = NULL) {
            # Calculate basic components
            observed <- contingency_table
            expected <- chi_result$expected
            total_sample <- sum(observed)
            
            # Adjusted standardized residuals (accounting for variance structure).
            # This is the quantity used everywhere in this analysis - the table, the
            # plot and the export all read it - so the "> 2" rule of thumb quoted in
            # the guidance panel applies to the number the user actually sees.
            adjusted_residuals <- chi_result$stdres

            # Calculate critical value using configurable approach
            critical_z <- private$.calculateResidualsCriticalValue(contingency_table, alpha, cutoff)

            # Determine significance and the |z| band the cell falls in
            significant_cells <- abs(adjusted_residuals) > critical_z
            effect_magnitude <- private$.classifyResidualMagnitude(adjusted_residuals)
            
            # 6. Generate interpretations
            cell_interpretations <- private$.generateResidualInterpretations(
                adjusted_residuals, significant_cells, effect_magnitude
            )
            
            # Compile comprehensive results
            results <- list(
                # Data components
                observed = observed,
                expected = expected,
                total_sample = total_sample,
                
                # Residual type actually reported
                adjusted_residuals = adjusted_residuals,
                
                # Statistical decision components
                critical_value = critical_z,
                alpha_level = alpha,
                significant_cells = significant_cells,
                
                # Interpretation components
                effect_magnitude = effect_magnitude,
                interpretation = cell_interpretations,
                
                # Summary statistics
                num_significant_cells = sum(significant_cells),
                proportion_significant = sum(significant_cells) / length(significant_cells),
                max_absolute_residual = max(abs(adjusted_residuals), na.rm = TRUE)
            )
            
            return(results)
        },
        
        # Calculate critical value for residuals significance testing
        .calculateResidualsCriticalValue = function(contingency_table, alpha, custom_cutoff) {
            if (!is.null(custom_cutoff)) {
                # Use user-specified cutoff
                return(custom_cutoff)
            }
            
            # Bonferroni-corrected critical value: alpha divided by the number of tests the cells
            # make. In a 2x2 table that is one - the four adjusted residuals are equal in size
            # (each is the square root of the Pearson chi-square statistic) - and dividing alpha
            # by four labelled every cell "As expected" beside a significant overall test.
            num_tests <- if (all(dim(contingency_table) == 2L)) 1L else length(contingency_table)
            corrected_alpha <- alpha / num_tests
            critical_z <- qnorm(1 - (corrected_alpha / 2))
            
            return(critical_z)
        },
        
        # Band a cell by the size of its adjusted standardized residual.
        #
        # These are deliberately NOT effect-size labels ("Small"/"Large"). An
        # adjusted standardized residual is a z-type test statistic: its magnitude
        # grows with sqrt(n), so the same departure from independence gives |z| = 1.2
        # at n = 100 and |z| = 3.8 at n = 1000. Labelling it "Large" would tell the
        # reader a big study found a big effect when it found a well-powered small
        # one. The bands therefore name the statistic, not an effect size.
        .classifyResidualMagnitude = function(residuals) {
            abs_residuals <- abs(residuals)
            magnitude_matrix <- matrix(
                ifelse(abs_residuals < 1.0, "|z| < 1",
                       ifelse(abs_residuals < 2.0, "|z| 1-2",
                              ifelse(abs_residuals < 3.0, "|z| 2-3",
                                     ifelse(abs_residuals < 4.0, "|z| 3-4", "|z| >= 4")))),
                nrow = nrow(residuals), 
                ncol = ncol(residuals),
                dimnames = dimnames(residuals)
            )
            return(magnitude_matrix)
        },
        
        # Generate comprehensive interpretations for residual analysis
        .generateResidualInterpretations = function(residuals, significant_cells, magnitude) {
            interpretation_matrix <- matrix(
                NA, 
                nrow = nrow(residuals), 
                ncol = ncol(residuals),
                dimnames = dimnames(residuals)
            )
            
            for (i in seq_len(nrow(residuals))) {
                for (j in seq_len(ncol(residuals))) {
                    residual_val <- residuals[i, j]
                    is_sig <- significant_cells[i, j]
                    mag <- magnitude[i, j]
                    
                    if (!is_sig) {
                        interpretation_matrix[i, j] <- .("As expected")
                    } else {
                        direction <- if (residual_val > 0) .("Over-represented") else .("Under-represented")
                        interpretation_matrix[i, j] <- paste(direction, paste0("(", mag, ")"))
                    }
                }
            }
            
            return(interpretation_matrix)
        },

        # chisq.test() emits "Chi-squared approximation may be incorrect" whenever
        # an expected count is small. The analysis already reports that condition
        # properly in its Assumptions panel - with the exact number of cells below
        # 5 and below 1, and the recommendation to use Fisher's exact test - so the
        # raw warning is redundant: a jamovi GUI user never sees it, and an R-API
        # caller just gets noise on stderr.
        #
        # Only THAT message is muffled; any other warning still propagates, so a
        # genuinely unexpected condition is not hidden.
        .chisqQuiet = function(...) {
            withCallingHandlers(
                stats::chisq.test(...),
                warning = function(w) {
                    if (grepl("Chi-squared approximation", conditionMessage(w), fixed = TRUE))
                        invokeRestart("muffleWarning")
                })
        },

        # Number of pairwise sub-comparisons the post-hoc family actually contains.
        #
        # A dimension with exactly TWO levels contributes nothing. Its single "pair"
        # is rows/columns 1 and 2 crossed with the whole of the other variable, i.e.
        # the entire table - so that comparison IS the omnibus chi-square already
        # printed above the post-hoc table, not a sub-comparison of it. Counting it
        # made the family one test too large and inflated every genuine adjusted
        # p-value (a 3x2 table divided by 4 instead of 3), and on a 2x2 table it
        # produced two copies of the omnibus test whose Bonferroni-doubled p-value
        # could read "Significant: No" for the very test reported as significant in
        # the pane above.
        # Fisher's exact test for one pairwise sub-table, with a disclosed fallback.
        #
        # fisher.test() on a 2xC sub-table fails for a RESOURCE reason (the FEXACT
        # workspace) as readily as for a data reason. Dropping straight back to
        # chi-square handed the user the very p-value the auto-selection had just
        # judged untrustworthy, with nothing on screen to say the exact test had been
        # attempted and abandoned. Try the Monte Carlo exact test first, and if that
        # fails too, say which comparison fell back.
        # Fisher's exact test for the WHOLE table, used when the user explicitly
        # selects 'Always Fisher's exact'. Same disclosed fallback as the pairwise
        # helper: exact first, Monte Carlo second, and a notice if both fail so the
        # reported chi-square is never silently passed off as the exact test.
        .fisherOmnibusPvalue = function(contTable) {
            fisher_test <- try(stats::fisher.test(contTable), silent = TRUE)
            if (!inherits(fisher_test, "try-error"))
                return(list(p = fisher_test$p.value, method = "fisher", B = NA_integer_))

            # Retry exact test with a moderately larger FEXACT workspace (2e6,
            # capped to avoid uninterruptible multi-second C hangs on balanced RxC
            # tables) before falling back to scaled-B Monte Carlo simulation.
            private$.checkpoint()
            fisher_test <- try(stats::fisher.test(contTable, workspace = 2e6), silent = TRUE)
            if (!inherits(fisher_test, "try-error"))
                return(list(p = fisher_test$p.value, method = "fisher", B = NA_integer_))

            private$.checkpoint()
            # Monte Carlo: seeded so the p-value is reproducible; scale B so the
            # floor 1/(B + 1) sits comfortably below alpha.
            alpha <- self$options$sig
            B_mc <- max(2000L, min(100000L, as.integer(ceiling(20 / alpha))))
            fisher_test <- try(withr::with_seed(self$options$seed,
                stats::fisher.test(contTable, simulate.p.value = TRUE, B = B_mc)),
                silent = TRUE)
            if (!inherits(fisher_test, "try-error"))
                return(list(p = fisher_test$p.value, method = "fisher_mc", B = B_mc))

            private$.addNotice(
                "STRONG_WARNING",
                .("The exact test could not be computed for the whole table"),
                .("'Always Fisher's exact' is selected, but Fisher's exact test could not be computed for this table, and the Monte Carlo version of it failed as well. The Pearson chi-square result is shown instead. It relies on a large-sample approximation, so read it with that in mind, and consider merging sparse categories.")
            )
            return(NULL)
        },

        .fisherPvalue = function(subtable, comparison_label, total_comparisons = 1L, test_selection = "auto") {
            fisher_test <- try(stats::fisher.test(subtable), silent = TRUE)
            if (!inherits(fisher_test, "try-error"))
                return(list(p = fisher_test$p.value, method = "fisher", B = NA_integer_))

            # Retry exact test with a moderately larger FEXACT workspace (2e6,
            # capped to avoid uninterruptible multi-second C hangs) before falling
            # back to scaled-B Monte Carlo simulation.
            private$.checkpoint()
            fisher_test <- try(stats::fisher.test(subtable, workspace = 2e6), silent = TRUE)
            if (!inherits(fisher_test, "try-error"))
                return(list(p = fisher_test$p.value, method = "fisher", B = NA_integer_))

            private$.checkpoint()
            # Scale Monte Carlo replicates B so the minimum possible p-value
            # 1/(B + 1) stays well below alpha / m; otherwise strong effects can
            # be mathematically unable to reach adjusted significance.
            alpha <- self$options$sig
            m_eff <- max(1L, as.integer(total_comparisons))
            B_mc <- max(2000L, min(100000L, as.integer(ceiling(20 * m_eff / alpha))))
            fisher_test <- try(withr::with_seed(self$options$seed,
                stats::fisher.test(subtable, simulate.p.value = TRUE, B = B_mc)),
                silent = TRUE)
            if (!inherits(fisher_test, "try-error")) {
                if (1 / (B_mc + 1) >= alpha / m_eff) {
                    private$.addNotice(
                        "STRONG_WARNING",
                        .("Monte Carlo exact p-value floor limits multiple-testing power"),
                        sprintf(
                            .("Fisher's exact test for %s used Monte Carlo simulation (B = %d), whose smallest possible raw p-value (1/%d = %.6f) cannot reach significance after adjusting for %d comparisons at \u03b1 = %g. Consider merging categories or using the chi-square option when expected counts allow."),
                            comparison_label, B_mc, B_mc + 1L, 1 / (B_mc + 1), m_eff, alpha))
                }
                return(list(p = fisher_test$p.value, method = "fisher_mc", B = B_mc))
            }

            reason_msg <- if (identical(test_selection, "fisher")) {
                sprintf(
                    .("Fisher's exact test was selected in the options for the comparison %s, but it could not be computed, and the Monte Carlo version of it failed as well. The chi-square p-value is reported for that comparison instead."),
                    comparison_label)
            } else {
                sprintf(
                    .("Fisher's exact test was selected for the comparison %s because at least one of its expected counts is below 5, but it could not be computed, and the Monte Carlo version of it failed as well. The chi-square p-value is reported for that comparison instead. It relies on a large-sample approximation that the low expected counts undermine, so read it with that in mind."),
                    comparison_label)
            }
            private$.addNotice(
                "STRONG_WARNING",
                .("An exact test could not be computed for one comparison"),
                reason_msg)
            return(NULL)
        },

        # Evaluate one pairwise 2xC or Rx2 subtable (shared by standard and chunked paths).
        .evaluatePairwiseSubtable = function(subtable, comparison_label, comp_type, comp_var,
                                              test_selection, total_comparisons) {
            if (any(dim(subtable) < 2) || sum(subtable) == 0)
                return(NULL)

            # Check whether both compared levels carry observations.
            both_present <- if (identical(comp_type, "row_comparison")) {
                all(rowSums(subtable) > 0)
            } else {
                all(colSums(subtable) > 0)
            }
            if (!both_present)
                return(NULL)

            sub_clean <- subtable[rowSums(subtable) > 0, colSums(subtable) > 0, drop = FALSE]

            # Homogeneous pair: both compared groups fall 100% into a single category
            # of the other variable (sub_clean collapses to 2x1 or 1x2). Dropping the
            # pair silently shrinks the multiplicity family m and makes the remaining
            # adjusted p-values anti-conservative. Keep the pair with X2 = 0, p = 1, V = 0.
            if (any(dim(sub_clean) < 2)) {
                homog_df <- max(1L, as.integer(
                    if (identical(comp_type, "row_comparison")) ncol(subtable) - 1L else nrow(subtable) - 1L))
                test_used_h <- if (identical(test_selection, "fisher")) "fisher" else "chisq"
                return(list(
                    variable = comp_var,
                    comparison = comparison_label,
                    type = comp_type,
                    subtable = subtable,
                    expected = NULL,
                    chi_statistic = 0,
                    chi_df = homog_df,
                    chi_pvalue = 1,
                    fisher_pvalue = if (identical(test_used_h, "fisher")) 1 else NA_real_,
                    fisher_B = NA_integer_,
                    sample_size = sum(subtable),
                    effect_size = 0,
                    phi_ci = "",
                    phi_ci_method = if (self$options$phiCI) "degenerate" else "none",
                    test_selection = test_selection,
                    test_used = test_used_h,
                    actual_pvalue = 1
                ))
            }

            test_result <- try({
                # Always compute uncorrected chi-square for effect size
                chi_test <- private$.chisqQuiet(sub_clean, correct = FALSE)
                expected_counts <- chi_test$expected

                # Determine which test provides the p-value
                fisher_res <- NULL
                use_fisher <- identical(test_selection, "fisher") ||
                              (identical(test_selection, "auto") && any(expected_counts < 5))
                if (use_fisher)
                    fisher_res <- private$.fisherPvalue(sub_clean, comparison_label,
                                                        total_comparisons = total_comparisons,
                                                        test_selection = test_selection)

                ci_info <- if (self$options$phiCI) {
                    private$.calculatePhiCI(sub_clean)
                } else {
                    list(text = "", method = "none")
                }

                result <- list(
                    variable = comp_var,
                    comparison = comparison_label,
                    type = comp_type,
                    subtable = sub_clean,
                    expected = expected_counts,
                    chi_statistic = unname(chi_test$statistic),
                    chi_df = as.integer(unname(chi_test$parameter)),
                    chi_pvalue = chi_test$p.value,
                    sample_size = sum(sub_clean),
                    effect_size = unname(sqrt(chi_test$statistic / sum(sub_clean))),
                    phi_ci = ci_info$text,
                    phi_ci_method = ci_info$method,
                    test_selection = test_selection
                )

                if (!is.null(fisher_res)) {
                    result$fisher_pvalue <- fisher_res$p
                    result$fisher_B <- fisher_res$B
                    result$test_used <- fisher_res$method
                    result$actual_pvalue <- fisher_res$p
                } else {
                    result$fisher_pvalue <- NA_real_
                    result$fisher_B <- NA_integer_
                    result$test_used <- "chisq"
                    result$actual_pvalue <- chi_test$p.value
                }

                result
            }, silent = TRUE)

            if (inherits(test_result, "try-error")) return(NULL)
            test_result
        },

        .pairwiseComparisonCount = function(contingency_table) {
            dimensions <- dim(contingency_table)
            sum(vapply(dimensions, function(n) {
                if (n < 3) 0 else choose(n, 2)
            }, numeric(1)))
        },
        
        # Human-readable name of the adjustment method for prose panels: the
        # option key ("fdr") reads badly in a sentence meant for a manuscript.
        .posthocMethodLabel = function() {
            switch(self$options$posthoc,
                bonferroni = .("Bonferroni"),
                holm       = .("Holm"),
                fdr        = .("Benjamini-Hochberg (FDR)"),
                self$options$posthoc)
        },

        # Robust pairwise chi-square testing with optimized resource management
        .robustPairwiseTests = function(contingency_table, method = "bonferroni", test_selection = "auto",
                                        row_var_name = NULL, col_var_name = NULL) {
            # Check if we need memory optimization for large tables
            total_comparisons <- private$.pairwiseComparisonCount(contingency_table)

            # Guard against pathological tables (e.g. continuous variables with thousands of combinations)
            if (total_comparisons > 500) {
                private$.addNotice(
                    "WARNING",
                    .("Pairwise comparisons disabled for high-cardinality table"),
                    sprintf(.("The contingency table generates %d pairwise comparisons, exceeding the safety threshold of 500. Pairwise comparisons were disabled to avoid computational freezing and extreme multiple-testing penalties. Please bin continuous variables or group factor levels."), total_comparisons)
                )
                return(list())
            }

            # Use chunked processing for moderate-sized tables to prevent resource limits
            if (total_comparisons > 25) {
                return(private$.robustPairwiseTestsChunked(
                    contingency_table, method, test_selection,
                    row_var_name = row_var_name, col_var_name = col_var_name))
            }

            row_names <- rownames(contingency_table)
            col_names <- colnames(contingency_table)
            row_var <- if (!is.null(row_var_name) && nzchar(row_var_name)) row_var_name else .("Rows")
            col_var <- if (!is.null(col_var_name) && nzchar(col_var_name)) col_var_name else .("Columns")
            # Prefix comparison labels with the variable name only when both dimensions
            # contribute pairs AND share at least one category name, so disjoint level
            # names keep the standard "A vs B" form while identical names stay distinct.
            disambiguate <- length(row_names) >= 3 && length(col_names) >= 3 &&
                length(intersect(row_names, col_names)) > 0
            vs_tpl <- .("{a} vs {b}")

            pairwise_results <- list()
            comparison_index <- 1L

            if (length(row_names) >= 3) {
                for (i in 1:(length(row_names) - 1)) {
                    for (j in (i + 1):length(row_names)) {
                        private$.checkpoint()
                        subtable <- contingency_table[c(i, j), , drop = FALSE]
                        base_label <- .fmt(vs_tpl, a = row_names[i], b = row_names[j])
                        comparison_label <- if (disambiguate) paste0(row_var, ": ", base_label) else base_label
                        res <- private$.evaluatePairwiseSubtable(
                            subtable, comparison_label, "row_comparison", row_var,
                            test_selection, total_comparisons)
                        if (!is.null(res)) {
                            pairwise_results[[comparison_index]] <- res
                            comparison_index <- comparison_index + 1L
                        }
                    }
                }
            }

            if (length(col_names) >= 3) {
                for (i in 1:(length(col_names) - 1)) {
                    for (j in (i + 1):length(col_names)) {
                        private$.checkpoint()
                        subtable <- contingency_table[, c(i, j), drop = FALSE]
                        base_label <- .fmt(vs_tpl, a = col_names[i], b = col_names[j])
                        comparison_label <- if (disambiguate) paste0(col_var, ": ", base_label) else base_label
                        res <- private$.evaluatePairwiseSubtable(
                            subtable, comparison_label, "column_comparison", col_var,
                            test_selection, total_comparisons)
                        if (!is.null(res)) {
                            pairwise_results[[comparison_index]] <- res
                            comparison_index <- comparison_index + 1L
                        }
                    }
                }
            }

            if (length(pairwise_results) > 0) {
                actual_pvalues <- vapply(pairwise_results, function(x) x$actual_pvalue, numeric(1))
                actual_adjusted <- stats::p.adjust(actual_pvalues, method = method)
                for (i in seq_along(pairwise_results)) {
                    pairwise_results[[i]]$actual_pvalue_adjusted <- actual_adjusted[i]
                    pairwise_results[[i]]$adjustment_method <- method
                }
            }

            return(pairwise_results)
        },

        # Memory-optimized chunked processing for large contingency tables
        .robustPairwiseTestsChunked = function(contingency_table, method = "bonferroni", test_selection = "auto",
                                               chunk_size = 50, row_var_name = NULL, col_var_name = NULL) {
            row_names <- rownames(contingency_table)
            col_names <- colnames(contingency_table)
            row_var <- if (!is.null(row_var_name) && nzchar(row_var_name)) row_var_name else .("Rows")
            col_var <- if (!is.null(col_var_name) && nzchar(col_var_name)) col_var_name else .("Columns")
            disambiguate <- length(row_names) >= 3 && length(col_names) >= 3 &&
                length(intersect(row_names, col_names)) > 0
            vs_tpl <- .("{a} vs {b}")

            total_comparisons <- private$.pairwiseComparisonCount(contingency_table)
            all_pairwise_results <- list()
            overall_index <- 1L

            comparison_pairs <- list()
            pair_index <- 1L

            if (length(row_names) >= 3) {
                for (i in 1:(length(row_names) - 1)) {
                    for (j in (i + 1):length(row_names)) {
                        comparison_pairs[[pair_index]] <- list(indices = c(i, j), type = "row")
                        pair_index <- pair_index + 1L
                    }
                }
            }

            if (length(col_names) >= 3) {
                for (i in 1:(length(col_names) - 1)) {
                    for (j in (i + 1):length(col_names)) {
                        comparison_pairs[[pair_index]] <- list(indices = c(i, j), type = "column")
                        pair_index <- pair_index + 1L
                    }
                }
            }

            num_chunks <- ceiling(length(comparison_pairs) / chunk_size)

            for (chunk_idx in seq_len(num_chunks)) {
                start_idx <- (chunk_idx - 1L) * chunk_size + 1L
                end_idx <- min(chunk_idx * chunk_size, length(comparison_pairs))
                chunk_pairs <- comparison_pairs[start_idx:end_idx]

                chunk_results <- list()
                chunk_result_idx <- 1L

                for (pair_idx in seq_along(chunk_pairs)) {
                    private$.checkpoint()

                    pair_info <- chunk_pairs[[pair_idx]]
                    i <- pair_info$indices[1]
                    j <- pair_info$indices[2]
                    comp_type <- pair_info$type

                    if (identical(comp_type, "row")) {
                        subtable <- contingency_table[c(i, j), , drop = FALSE]
                        comp_names <- row_names
                        comp_var <- row_var
                    } else {
                        subtable <- contingency_table[, c(i, j), drop = FALSE]
                        comp_names <- col_names
                        comp_var <- col_var
                    }

                    base_label <- .fmt(vs_tpl, a = comp_names[i], b = comp_names[j])
                    comparison_label <- if (disambiguate) paste0(comp_var, ": ", base_label) else base_label
                    res <- private$.evaluatePairwiseSubtable(
                        subtable, comparison_label, paste0(comp_type, "_comparison"), comp_var,
                        test_selection, total_comparisons)
                    if (!is.null(res)) {
                        chunk_results[[chunk_result_idx]] <- res
                        chunk_result_idx <- chunk_result_idx + 1L
                    }
                }

                if (length(chunk_results) > 0) {
                    for (result in chunk_results) {
                        all_pairwise_results[[overall_index]] <- result
                        overall_index <- overall_index + 1L
                    }
                }

                chunk_results <- NULL
                chunk_pairs <- NULL
            }

            if (length(all_pairwise_results) > 0) {
                actual_pvalues <- vapply(all_pairwise_results, function(x) x$actual_pvalue, numeric(1))
                actual_adjusted <- stats::p.adjust(actual_pvalues, method = method)
                for (i in seq_along(all_pairwise_results)) {
                    all_pairwise_results[[i]]$actual_pvalue_adjusted <- actual_adjusted[i]
                    all_pairwise_results[[i]]$adjustment_method <- method
                }
            }

            return(all_pairwise_results)
        },
        
        # Create detailed HTML table for individual pairwise comparisons
        .createDetailedComparisonHTML = function(pairwise_results, row_var_name = NULL, col_var_name = NULL) {
            if (length(pairwise_results) == 0) return("")
            
            # Separate row and column comparisons
            row_comparisons <- pairwise_results[sapply(pairwise_results, function(x) x$type == "row_comparison")]
            col_comparisons <- pairwise_results[sapply(pairwise_results, function(x) x$type == "column_comparison")]
            
            html_parts <- list()
            
            # Row comparisons section
            if (length(row_comparisons) > 0) {
                row_title <- htmltools::h3(
                    style = "color: inherit; margin-top: 20px;", 
                    paste(.("Row-wise Pairwise Comparisons"), if (!is.null(row_var_name)) paste0(" (", row_var_name, ")") else "")
                )
                row_comparisons_html <- private$.createComparisonSection(row_comparisons, row_var_name, col_var_name)
                html_parts <- c(html_parts, list(row_title, row_comparisons_html))
            }
            
            # Column comparisons section
            if (length(col_comparisons) > 0) {
                col_title <- htmltools::h3(
                    style = "color: inherit; margin-top: 20px;", 
                    paste(.("Column-wise Pairwise Comparisons"), if (!is.null(col_var_name)) paste0(" (", col_var_name, ")") else "")
                )
                col_comparisons_html <- private$.createComparisonSection(col_comparisons, row_var_name, col_var_name)
                html_parts <- c(html_parts, list(col_title, col_comparisons_html))
            }
            
            main_content <- htmltools::div(
                style = "margin: 20px 0;",
                htmltools::h3(style = "color: inherit;", .("Detailed Pairwise Comparison Tables")),
                html_parts
            )
            
            return(as.character(main_content))
        },
        
        # Helper function to create a section of comparisons
        .createComparisonSection = function(comparisons, row_var_name = NULL, col_var_name = NULL) {
            # Translated once, outside the closure: .() resolves the translator
            # through `self` in the calling frame.
            lbl <- list(
                heading       = .("Test Results:"),
                sig           = .("Significant"),
                notsig        = .("Not significant"),
                test_chisq    = .("Chi-square test"),
                test_fisher   = .("Fisher's exact test"),
                test_fishermc = .("Fisher's exact test (Monte Carlo)"),
                method_chi    = .("Method: %s (standard approach)"),
                method_low    = .("Method: %s (used because an expected count is below 5)"),
                method_forced = .("Method: %s (chosen in the options for every comparison)"),
                stats_chi     = .("Chi-square(%d) = %s, p %s, adjusted p %s"),
                stats_fisher  = .("p %s, adjusted p %s"),
                effect        = .("Effect size (Phi/V) = %s"))

            comparison_divs <- lapply(seq_along(comparisons), function(i) {
                result <- comparisons[[i]]
                subtable <- result$subtable

                # Determine test method and significance. Anything but the
                # chi-square key is an exact-test p-value, Monte Carlo included.
                use_fisher <- !identical(result$test_used, "chisq")
                p_adj <- result$actual_pvalue_adjusted
                is_significant <- p_adj < self$options$sig

                # Create significance indicator
                sig_indicator <- if (is_significant) {
                    htmltools::span(style = "color: #d32f2f; font-weight: bold;", lbl$sig)
                } else {
                    htmltools::span(style = "color: inherit; opacity: 0.75;", lbl$notsig)
                }

                # Test results summary. The reason given for Fisher must match WHY it
                # was used: with "Always Fisher's exact" selected it is the user's
                # choice, not a low-count fallback.
                test_method <- switch(result$test_used,
                    fisher    = lbl$test_fisher,
                    fisher_mc = lbl$test_fishermc,
                    lbl$test_chisq)
                method_tpl <- if (!use_fisher) lbl$method_chi
                    else if (identical(result$test_selection, "fisher")) lbl$method_forced
                    else lbl$method_low
                p_value <- result$actual_pvalue
                stats_line <- if (use_fisher) {
                    sprintf(lbl$stats_fisher,
                            private$.fmtPvalEq(p_value, digits = 3),
                            private$.fmtPvalEq(p_adj, digits = 3))
                } else {
                    sprintf(lbl$stats_chi,
                            as.integer(result$chi_df),
                            round(result$chi_statistic, 3),
                            private$.fmtPvalEq(p_value, digits = 3),
                            private$.fmtPvalEq(p_adj, digits = 3))
                }

                test_results <- htmltools::div(
                    style = "margin-bottom: 15px; padding: 10px; background-color: rgba(88, 88, 88, 0.06); border-radius: 3px; color: inherit;",
                    htmltools::strong(lbl$heading), htmltools::br(),
                    sprintf(method_tpl, test_method), htmltools::br(),
                    stats_line, htmltools::br(),
                    sprintf(lbl$effect, round(result$effect_size, 3)), htmltools::br(),
                    sig_indicator
                )
                
                # Create contingency table using htmltools
                contingency_table <- private$.createContingencyTableHTML(subtable, row_var_name, col_var_name)
                
                # Wrap in comparison div
                htmltools::div(
                    style = "margin: 20px 0; padding: 15px; border: 1px solid #ddd; border-radius: 5px;",
                    htmltools::h4(style = "margin-top: 0; color: inherit;", result$comparison),
                    test_results,
                    contingency_table
                )
            })
            
            return(comparison_divs)
        },
        
        # Helper function to create main contingency table HTML
        .createMainContingencyTableHTML = function(contTable, expValues = NULL, row_var_name = NULL, col_var_name = NULL) {
            row_names <- rownames(contTable)
            col_names <- colnames(contTable)
            
            # Create header row with variable names
            header_cells <- list(
                htmltools::tags$th(
                    style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center; background-color: rgba(138, 155, 172, 0.06); color: inherit;", 
                    htmltools::div(
                        style = "font-weight: bold; color: inherit;",
                        if (!is.null(col_var_name)) paste0(col_var_name, " \u2192") else "",
                        htmltools::br(),
                        if (!is.null(row_var_name)) paste0(row_var_name, " \u2193") else ""
                    )
                )
            )
            
            # Add column headers with variable name context
            for (col in col_names) {
                header_cells[[length(header_cells) + 1]] <- htmltools::tags$th(
                    style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center; background-color: rgba(33, 152, 239, 0.13); color: inherit;", 
                    htmltools::div(
                        style = "font-weight: bold;",
                        if (!is.null(col_var_name)) {
                            list(
                                htmltools::div(style = "font-size: 11px; color: inherit; opacity: 0.75; margin-bottom: 2px;", col_var_name),
                                htmltools::div(style = "font-size: 13px; color: inherit;", col)
                            )
                        } else {
                            col
                        }
                    )
                )
            }
            header_row <- htmltools::tags$tr(style = "background-color: rgba(33, 152, 239, 0.13); color: inherit;", header_cells)
            
            # Create data rows
            data_rows <- lapply(seq_along(row_names), function(i) {
                row_cells <- list(
                    htmltools::tags$th(
                        style = "border: 1px solid #e1e5e9; padding: 8px; background-color: rgba(33, 152, 239, 0.13); font-weight: bold; color: inherit;",
                        if (!is.null(row_var_name)) {
                            htmltools::div(
                                htmltools::div(style = "font-size: 11px; color: inherit; opacity: 0.75; margin-bottom: 2px;", row_var_name),
                                htmltools::div(style = "font-size: 13px; color: inherit;", row_names[i])
                            )
                        } else {
                            row_names[i]
                        }
                    )
                )
                
                # Add data cells
                for (j in seq_along(col_names)) {
                    obs <- contTable[i, j]
                    
                    if (!is.null(expValues)) {
                        exp <- round(expValues[i, j], 1)
                        cell_content <- list(obs, htmltools::br(), htmltools::tags$small(paste0("(", exp, ")")))
                    } else {
                        cell_content <- obs
                    }
                    
                    row_cells <- c(row_cells, list(
                        htmltools::tags$td(
                            style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center;",
                            cell_content
                        )
                    ))
                }
                
                htmltools::tags$tr(row_cells)
            })
            
            # Create complete table with jamovi-like styling
            table_content <- htmltools::tags$table(
                style = "border-collapse: collapse; width: 100%; margin: 15px 0; font-family: 'Segoe UI', system-ui, sans-serif; font-size: 13px; color: inherit; box-shadow: 0 1px 3px rgba(0,0,0,0.1);",
                htmltools::tags$thead(header_row),
                htmltools::tags$tbody(data_rows)
            )
            
            # Add explanation if expected values are shown
            if (!is.null(expValues)) {
                full_content <- htmltools::div(
                    htmltools::p(.("Values shown as: Observed"), htmltools::br(), htmltools::tags$small(.("(Expected)"))),
                    table_content
                )
                return(as.character(full_content))
            } else {
                return(as.character(table_content))
            }
        },
        
        # Helper function to create contingency table HTML using htmltools
        .createContingencyTableHTML = function(subtable, row_var_name = NULL, col_var_name = NULL) {
            row_names <- rownames(subtable)
            col_names <- colnames(subtable)
            row_totals <- rowSums(subtable)
            col_totals <- colSums(subtable)
            grand_total <- sum(subtable)

            # Create table header (iterate over every column, not just the first two,
            # so 2xC / Rx2 subtables render all categories)
            header_cells <- list(
                htmltools::tags$th(
                    style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center; background-color: rgba(138, 155, 172, 0.06); color: inherit;",
                    if (!is.null(col_var_name) || !is.null(row_var_name)) {
                        htmltools::div(
                            style = "font-weight: bold; color: inherit; font-size: 11px;",
                            if (!is.null(col_var_name)) paste0(col_var_name, " \u2192") else "",
                            htmltools::br(),
                            if (!is.null(row_var_name)) paste0(row_var_name, " \u2193") else ""
                        )
                    } else {
                        ""
                    }
                )
            )
            for (col in col_names) {
                header_cells[[length(header_cells) + 1]] <- htmltools::tags$th(
                    style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center;",
                    if (!is.null(col_var_name)) {
                        htmltools::div(
                            htmltools::div(style = "font-size: 11px; color: inherit; opacity: 0.75; margin-bottom: 2px;", col_var_name),
                            htmltools::div(style = "font-size: 13px; color: inherit;", col)
                        )
                    } else {
                        col
                    }
                )
            }
            header_cells[[length(header_cells) + 1]] <- htmltools::tags$th(
                style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center;", htmltools::strong(.("Total")))
            header_row <- htmltools::tags$tr(style = "background-color: rgba(33, 152, 239, 0.13); color: inherit;", header_cells)

            # Create data rows (iterate over every row and every column)
            data_rows <- lapply(seq_along(row_names), function(i) {
                cells <- list(
                    htmltools::tags$td(
                        style = "border: 1px solid #e1e5e9; padding: 8px; background-color: rgba(33, 152, 239, 0.13); font-weight: bold; color: inherit;",
                        if (!is.null(row_var_name)) {
                            htmltools::div(
                                htmltools::div(style = "font-size: 11px; color: inherit; opacity: 0.75; margin-bottom: 2px;", row_var_name),
                                htmltools::div(style = "font-size: 13px; color: inherit;", row_names[i])
                            )
                        } else {
                            row_names[i]
                        }
                    )
                )
                for (j in seq_along(col_names)) {
                    row_pct <- if (row_totals[i] > 0) round(subtable[i, j] / row_totals[i] * 100, 1) else 0
                    cells[[length(cells) + 1]] <- htmltools::tags$td(
                        style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center;",
                        subtable[i, j], htmltools::br(), htmltools::tags$small(paste0("(", row_pct, "%)"))
                    )
                }
                cells[[length(cells) + 1]] <- htmltools::tags$td(
                    style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center; font-weight: bold;",
                    row_totals[i]
                )
                htmltools::tags$tr(cells)
            })

            # Create total row (iterate over every column)
            total_cells <- list(
                htmltools::tags$td(style = "border: 1px solid #e1e5e9; padding: 8px;", .("Total"))
            )
            for (j in seq_along(col_names)) {
                col_pct <- if (grand_total > 0) round(col_totals[j] / grand_total * 100, 1) else 0
                total_cells[[length(total_cells) + 1]] <- htmltools::tags$td(
                    style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center;",
                    col_totals[j], htmltools::br(), htmltools::tags$small(paste0("(", col_pct, "%)"))
                )
            }
            total_cells[[length(total_cells) + 1]] <- htmltools::tags$td(
                style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center;",
                grand_total
            )
            total_row <- htmltools::tags$tr(style = "background-color: rgba(88, 88, 88, 0.06); font-weight: bold; color: inherit;", total_cells)

            # Build complete table with percentage-denominator legend
            htmltools::div(
                htmltools::tags$table(
                    style = "border-collapse: collapse; width: 100%; margin: 10px 0;",
                    htmltools::tags$thead(header_row),
                    htmltools::tags$tbody(data_rows, total_row)
                ),
                htmltools::p(
                    style = "margin: 4px 0 0 0; font-size: 11px; color: inherit; opacity: 0.75;",
                    .("Cell percentages are row percentages; Total row percentages are column shares of the sub-table total.")
                )
            )
        },

        # Validate chi-square test assumptions
        .validateAssumptions = function(contTable, chiSqTest) {
            expected <- chiSqTest$expected
            total_cells <- length(expected)
            low_expected_5 <- sum(expected < 5)
            low_expected_1 <- sum(expected < 1)

            # Calculate proportions
            prop_low_5 <- low_expected_5 / total_cells
            prop_low_1 <- low_expected_1 / total_cells

            pearson_omnibus <- is.null(chiSqTest$omnibus_method) ||
                identical(chiSqTest$omnibus_method, "chisq")

            # Determine warning level
            warning_level <- "none"
            warning_msg <- character(0)
            recommendation <- character(0)

            if (pearson_omnibus) {
                if (prop_low_1 > 0) {
                    warning_level <- "severe"
                    warning_msg <- c(warning_msg, sprintf(.("Critical: %.0f%% of cells have expected counts < 1"), prop_low_1 * 100))
                    if (prop_low_5 > 0.2) {
                        warning_msg <- c(warning_msg, sprintf(.("Warning: %.0f%% of cells have expected counts < 5"), prop_low_5 * 100))
                    }
                    recommendation <- c(recommendation, .("Chi-square test is not valid. Use Fisher's exact test instead."))
                } else if (prop_low_5 > 0.2) {
                    warning_level <- "moderate"
                    warning_msg <- c(warning_msg, sprintf(.("Warning: %.0f%% of cells have expected counts < 5"), prop_low_5 * 100))
                    recommendation <- c(recommendation, .("Consider using Fisher's exact test for more reliable results."))
                } else if (low_expected_5 > 0) {
                    warning_level <- "mild"
                    warning_msg <- c(warning_msg, sprintf(.("Note: %d cell(s) have expected counts < 5"), low_expected_5))
                    recommendation <- c(recommendation, .("Results should be interpreted with caution."))
                }
            } else if (low_expected_5 > 0) {
                # Exact omnibus is already active: do not contradict it by warning that
                # the chi-square test is invalid or recommending switching to Fisher.
                warning_level <- "mild"
                warning_msg <- c(warning_msg, sprintf(
                    .("Note: %d of %d cells (%.0f%%) have expected counts < 5 (%d < 1). The overall p-value is already from an exact test, so the large-sample chi-square limit does not apply to it."),
                    low_expected_5, total_cells, prop_low_5 * 100, low_expected_1))
                recommendation <- c(recommendation, .("Standardized residuals and Cram\u00e9r's V are still computed from the chi-square statistic and should be interpreted as approximate on sparse tables."))
            }
            
            # Check sample size
            total_n <- sum(contTable)
            if (total_n < 20) {
                # Escalate only. A "severe" expected-count violation and a small
                # sample co-occur in exactly the tables where the flag matters, and
                # this used to overwrite "severe" with "moderate", changing the
                # panel's colour and severity.
                if (warning_level %in% c("none", "mild"))
                    warning_level <- "moderate"
                warning_msg <- c(warning_msg, sprintf(.("Small sample size (n=%s)"), private$.fmtCount(total_n)))
                recommendation <- c(recommendation, .("Results may be unreliable with small samples."))
            }
            
            
            # Check power (qualify asymptotic chi-square power when Fisher omnibus is active)
            power_results <- private$.checkPower(total_n, chiSqTest$parameter, self$options$sig,
                                                 pearson_omnibus = pearson_omnibus)
            if (power_results$underpowered) {
                # If we don't already have a severe warning, set to moderate
                if (warning_level == "none" || warning_level == "mild") {
                    warning_level <- "moderate"
                }
                warning_msg <- c(warning_msg, power_results$warning_msg)
                recommendation <- c(recommendation, power_results$recommendation)
            }
            
            return(list(
                warning_level = warning_level,
                warning_msg = warning_msg,
                recommendation = recommendation,
                low_expected_5 = low_expected_5,
                low_expected_1 = low_expected_1,
                prop_low_5 = prop_low_5,
                prop_low_1 = prop_low_1,
                total_n = total_n,
                power_n_required = power_results$n_required
            ))
        },
        
        # Check statistical power for chi-square test (medium effect convention w = 0.3)
        .checkPower = function(total_n, df, alpha = 0.05, pearson_omnibus = TRUE) {
            # Cohen (1988) medium effect size convention (w = 0.3)
            medium_effect <- 0.3
            target_power <- 0.8

            underpowered <- FALSE
            warning_msg <- NULL
            recommendation <- NULL
            n_required <- NULL
            power_val <- NA_real_

            if (requireNamespace("pwr", quietly = TRUE)) {
                power_actual <- try(pwr::pwr.chisq.test(w = medium_effect, df = df, N = total_n, sig.level = alpha), silent = TRUE)
                power_required <- try(pwr::pwr.chisq.test(w = medium_effect, df = df, power = target_power, sig.level = alpha), silent = TRUE)
                if (!inherits(power_actual, "try-error") && !inherits(power_required, "try-error")) {
                    power_val <- power_actual$power
                    n_required <- ceiling(power_required$N)
                }
            }

            # Exact base-R non-central chi-square fallback when pwr is unavailable
            if (!is.finite(power_val) || is.null(n_required)) {
                crit_chi <- stats::qchisq(1 - alpha, df = df)
                power_val <- stats::pchisq(crit_chi, df = df, ncp = total_n * medium_effect^2, lower.tail = FALSE)
                root_res <- try(stats::uniroot(
                    function(N) stats::pchisq(crit_chi, df = df, ncp = N * medium_effect^2, lower.tail = FALSE) - target_power,
                    interval = c(1, 1e6)
                ), silent = TRUE)
                if (!inherits(root_res, "try-error") && is.finite(root_res$root)) {
                    n_required <- ceiling(root_res$root)
                }
            }

            if (is.finite(power_val) && !is.null(n_required) && power_val < target_power) {
                underpowered <- TRUE
                warning_msg <- if (pearson_omnibus) {
                    sprintf(.("The study may be underpowered (Power = %.1f%% at \u03B1 = %g) to detect a medium effect size (w = 0.3, Cohen's convention)."), power_val * 100, alpha)
                } else {
                    sprintf(.("The study may be underpowered (Power = %.1f%% at \u03B1 = %g, asymptotic chi-square approximation; exact Fisher power is typically lower on small tables) to detect a medium effect size (w = 0.3, Cohen's convention)."), power_val * 100, alpha)
                }
                recommendation <- sprintf(.("A total sample size of at least n=%d is recommended to achieve 80%% asymptotic chi-square power."), n_required)
            }

            return(list(
                underpowered = underpowered,
                warning_msg = warning_msg,
                recommendation = recommendation,
                n_required = n_required
            ))
        },
        
        # Generate clinical summary
        .generateClinicalSummary = function(chiSqTest, contTable, pairwise_results = NULL, rows = NULL, cols = NULL) {
            # Calculate effect size (Cramer's V)
            n <- sum(contTable)
            k <- min(nrow(contTable), ncol(contTable))
            cramers_v <- sqrt(chiSqTest$statistic / (n * (k - 1)))
            
            # Interpret the effect size against Cohen's benchmarks.
            #
            # Cohen's w cut-points (0.1 / 0.3 / 0.5) translate to Cramer's V by
            # dividing by sqrt(df*), where df* = min(r, c) - 1 -- the SAME quantity V
            # is normalised by, and NOT the chi-square df = (r-1)(c-1). Keying the
            # bands on the chi-square df mis-grades every non-square table: a 3x2
            # table (three grades x a binary outcome) has df = 2 but df* = 1, so
            # V = 0.25 was being reported as a "medium" effect when Cohen's benchmark
            # makes it small.
            dfstar <- k - 1
            cuts <- c(0.1, 0.3, 0.5) / sqrt(dfstar)
            effect_interpretation <- if (cramers_v < cuts[1]) .("negligible")
                else if (cramers_v < cuts[2]) .("small")
                else if (cramers_v < cuts[3]) .("medium")
                else .("large")

            alpha <- self$options$sig

            # Count significant pairwise comparisons
            n_significant_pairs <- 0
            if (!is.null(pairwise_results) && length(pairwise_results) > 0) {
                n_significant_pairs <- sum(sapply(pairwise_results, function(x) {
                    x$actual_pvalue_adjusted < alpha
                }))
            }
            
            # Generate natural language summary
            var_names <- if (!is.null(rows) && !is.null(cols)) {
                sprintf(.("'%s' and '%s'"), rows, cols)
            } else {
                .("the row and column variables")
            }
            
            # One rung, not three. A p-value is not a measure of how strong or how
            # true an effect is, so "highly significant" / "very significant" was
            # dropped: the magnitude claim belongs to Cramer's V, which is reported
            # in the same sentence.
            significance_text <- if (chiSqTest$omnibus_p < alpha) {
                sprintf(.("statistically significant at \u03B1 = %g"), alpha)
            } else {
                sprintf(.("not statistically significant at \u03B1 = %g"), alpha)
            }
            
            # The sentence names the test whose p-value it prints: a Fisher p-value after
            # a chi-square statistic would attribute it to the wrong test.
            p_text <- private$.fmtPval(chiSqTest$omnibus_p, alpha)
            mc_B <- if (!is.null(chiSqTest$omnibus_B) && is.finite(chiSqTest$omnibus_B)) {
                private$.fmtBigInt(chiSqTest$omnibus_B)
            } else {
                "2,000"
            }
            summary_text <- switch(chiSqTest$omnibus_method,
                fisher = sprintf(
                    .("The association between %s was %s (Fisher's exact test, p %s, n = %s). The effect size was %s (Cram\u00e9r's V = %.3f) based on Cohen's (1988) benchmarks."),
                    var_names, significance_text, p_text, private$.fmtCount(n), effect_interpretation, cramers_v),
                fisher_mc = sprintf(
                    .("The association between %s was %s (Fisher's exact test, Monte Carlo p %s from %s simulated tables, n = %s). The effect size was %s (Cram\u00e9r's V = %.3f) based on Cohen's (1988) benchmarks."),
                    var_names, significance_text, p_text, mc_B, private$.fmtCount(n), effect_interpretation, cramers_v),
                sprintf(
                    .("The association between %s was %s (\u03c7\u00b2(%d) = %.2f, p %s, n = %s). The effect size was %s (Cram\u00e9r's V = %.3f) based on Cohen's (1988) benchmarks."),
                    var_names, significance_text, chiSqTest$parameter, chiSqTest$statistic, p_text,
                    private$.fmtCount(n), effect_interpretation, cramers_v))
            
            # Add post-hoc information if applicable
            if (self$options$posthoc == "none") {
                summary_text <- paste(summary_text, .("Pairwise post-hoc comparisons were not performed because the post-hoc method is set to 'None'."))
            } else if (chiSqTest$omnibus_p < alpha && !is.null(pairwise_results) && length(pairwise_results) > 0) {
                posthoc_text <- sprintf(
                    .("Post-hoc analysis revealed %d significant pairwise difference(s) out of %d comparisons after %s correction."),
                    n_significant_pairs,
                    length(pairwise_results),
                    private$.posthocMethodLabel()
                )
                # paste(), not paste0(): these are two complete sentences and this
                # panel is offered for copying into reports.
                summary_text <- paste(summary_text, posthoc_text)
            }

            return(list(
                summary_text = summary_text,
                effect_size = cramers_v,
                effect_interpretation = effect_interpretation,
                n_significant_pairs = n_significant_pairs,
                significant = chiSqTest$omnibus_p < alpha
            ))
        },

        # Generate copy-ready report sentences
        .generateReportSentences = function(chiSqTest, contTable, clinical_summary, assumptions, pairwise_results = NULL) {
            sentences <- list()

            # Methods sentence: report only what was actually performed (omnibus +
            # sparse-cell disclosure + post-hoc pairwise procedure when executed).
            is_2x2 <- nrow(contTable) == 2 && ncol(contTable) == 2
            mc_B <- if (!is.null(chiSqTest$omnibus_B) && is.finite(chiSqTest$omnibus_B)) {
                private$.fmtBigInt(chiSqTest$omnibus_B)
            } else {
                "2,000"
            }
            methods_core <- switch(chiSqTest$omnibus_method,
                fisher = if (is_2x2)
                    .("Fisher's exact test was performed to examine the relationship between two binary categorical variables.")
                else
                    .("Fisher's exact test was performed to examine the relationship between two categorical variables."),
                fisher_mc = sprintf(
                    .("Fisher's exact test, with its p-value estimated from %s Monte Carlo simulated tables, was performed to examine the relationship between two categorical variables."),
                    mc_B),
                if (is_2x2)
                    .("A chi-square test of independence, without continuity correction, was performed to examine the relationship between two binary categorical variables.")
                else
                    .("A chi-square test of independence, without continuity correction, was performed to examine the relationship between two categorical variables."))
            sentences$methods <- if (assumptions$low_expected_5 > 0)
                paste(methods_core,
                      .fmt(.("{k} of the {m} cells had an expected count below 5."),
                           k = assumptions$low_expected_5, m = length(chiSqTest$expected)))
            else
                methods_core

            if (!is.null(pairwise_results) && length(pairwise_results) > 0) {
                pair_test_phrase <- switch(self$options$testSelection,
                    fisher    = .("Fisher's exact tests"),
                    chisquare = .("uncorrected Pearson chi-square tests"),
                    .("uncorrected Pearson chi-square tests (with automatic Fisher's exact tests where expected counts fell below 5)"))
                pair_mc_rows <- pairwise_results[vapply(pairwise_results, function(x) identical(x$test_used, "fisher_mc"), logical(1))]
                if (length(pair_mc_rows) > 0) {
                    pair_mc_Bs <- unique(vapply(pair_mc_rows, function(x) as.integer(x$fisher_B), integer(1)))
                    pair_mc_Bs <- pair_mc_Bs[is.finite(pair_mc_Bs)]
                    pair_mc_B_str <- if (length(pair_mc_Bs) > 0) paste(vapply(pair_mc_Bs, private$.fmtBigInt, character(1)), collapse = "/") else "2,000"
                    pair_test_phrase <- sprintf(
                        .("%s (with Monte Carlo simulation, B = %s, where exact computation overflowed)"),
                        pair_test_phrase, pair_mc_B_str)
                }
                posthoc_methods <- sprintf(
                    .("Following the significant overall test, %d pairwise sub-table comparisons were evaluated using %s with %s p-value adjustment."),
                    length(pairwise_results), pair_test_phrase, private$.posthocMethodLabel())
                sentences$methods <- paste(sentences$methods, posthoc_methods)
            }

            # Results sentence
            sentences$results <- clinical_summary$summary_text

            # Statistical conclusion
            sentences$conclusion <- if (chiSqTest$omnibus_p < self$options$sig) {
                sprintf(
                    .("The null hypothesis of independence was rejected at the \u03b1 = %g significance level."),
                    self$options$sig
                )
            } else {
                sprintf(
                    .("The null hypothesis of independence could not be rejected at the \u03b1 = %g significance level. Absence of evidence against independence is not evidence of independence."),
                    self$options$sig
                )
            }

            return(sentences)
        },
        
        # Create statistical glossary
        .createGlossaryPanel = function() {
            glossary <- htmltools::div(
                style = "padding: 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #6c757d; margin: 10px 0; color: inherit;",
                htmltools::h4(.("Statistical Terms Glossary"), style = "color: inherit; margin-top: 0;"),

                htmltools::tags$dl(
                    htmltools::tags$dt(htmltools::strong(.("Chi-square test (\u03C7\u00B2)"))),
                    htmltools::tags$dd(.("Tests whether two categorical variables are independent. Used when you want to know if categories of one variable are associated with categories of another.")),

                    htmltools::tags$dt(htmltools::strong(.("p-value"))),
                    htmltools::tags$dd(.("The probability of observing results at least as extreme as what was found, assuming no real association exists. A result is called statistically significant when the p-value falls below the significance level set in the options (0.05 by default). A p-value is not the probability that there is no association, and a large p-value is not evidence that the variables are independent.")),

                    htmltools::tags$dt(htmltools::strong(.("Cram\u00E9r's V"))),
                    htmltools::tags$dd(.("Effect size measure for chi-square tests. Ranges from 0 (no association) to 1 (perfect association). Cohen's benchmarks depend on the table shape: they are 0.1 (small), 0.3 (medium) and 0.5 (large) divided by the square root of min(rows, columns) - 1. So they are 0.1 / 0.3 / 0.5 for a 2xC or Rx2 table, and 0.07 / 0.21 / 0.35 for a table with three categories on both sides.")),

                    htmltools::tags$dt(htmltools::strong(.("Adjusted Standardized Residuals"))),
                    htmltools::tags$dd(.("Show which specific cell combinations contribute to significance. Each is a z-type statistic, so a cell is flagged when it exceeds the critical value printed beneath the residuals table (2.0 is the usual rule of thumb; the Bonferroni criterion uses a larger value that accounts for the number of cells). Because they grow with sample size, they rank cells within one table but are not an effect size.")),

                    htmltools::tags$dt(htmltools::strong(.("Expected Counts"))),
                    htmltools::tags$dd(.("The number of observations expected in each cell if the variables were independent. Chi-square test requires most cells to have expected counts \u2265 5.")),

                    htmltools::tags$dt(htmltools::strong(.("Fisher's Exact Test"))),
                    htmltools::tags$dd(.("Alternative to chi-square when expected counts are low. Provides exact p-values rather than approximations.")),

                    htmltools::tags$dt(htmltools::strong(.("Bonferroni Correction"))),
                    htmltools::tags$dd(.("Adjusts p-values when multiple comparisons are made to control false positive rate. Divides significance level by number of tests.")),

                    htmltools::tags$dt(htmltools::strong(.("Post-hoc Tests"))),
                    htmltools::tags$dd(.("Follow-up tests performed after a significant overall result to identify which specific group pairs differ significantly."))
                )
            )

            return(as.character(glossary))
        },
        
        # Create educational HTML panels
        .createEducationalPanel = function(type = "overview", num_comparisons = NULL, alpha = 0.05) {
            if (type == "overview") {
                return(htmltools::div(
                    style = "padding: 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #1976d2; margin: 10px 0; color: inherit;",
                    htmltools::h4(.("Chi-Square Post-Hoc Analysis Guide"), style = "color: inherit; margin-top: 0;"),
                    htmltools::p(htmltools::strong(.("Three-Step Comprehensive Analysis:"))),
                    htmltools::div(
                        "1. ", htmltools::strong(.("Overall Chi-Square Test:")), " ", .("Tests if there's any association between variables"), htmltools::br(),
                        "2. ", htmltools::strong(.("Residuals Analysis:")), " ", .("Identifies which specific cells contribute to significance"), htmltools::br(),
                        "3. ", htmltools::strong(.("Pairwise Comparisons:")), " ", .("Formal hypothesis testing between group pairs")
                    ),
                    htmltools::p(htmltools::em(.("Recommended approach: Start with residuals analysis for pattern identification, then use pairwise tests for formal hypothesis testing.")))
                ))
            } else if (type == "residuals") {
                return(htmltools::div(
                    style = "padding: 15px; background-color: rgba(33, 159, 33, 0.1); border-left: 4px solid #4caf50; margin: 10px 0; color: inherit;",
                    htmltools::h4(.("Standardized Residuals Interpretation"), style = "color: inherit; margin-top: 0;"),
                    htmltools::p(htmltools::strong(.("What are standardized residuals?"))),
                    htmltools::p(.("Standardized residuals measure how much each cell deviates from what we would expect if there was no association. The Pearson residual is (Observed - Expected) / \u221AExpected; the adjusted standardized residual reported here divides that by \u221A((1 - row proportion)(1 - column proportion)), which gives it an approximately standard normal distribution so it can be read like a z score.")),
                    htmltools::div(
                        style = "background-color: rgba(114, 184, 33, 0.1); padding: 10px; border-radius: 3px; color: inherit;",
                        htmltools::strong(.("Interpretation Guidelines:")), htmltools::br(),
                        .("\u2022 |Residual| > 2.0: Unadjusted single-cell rule of thumb for deviation"), htmltools::br(),
                        .("\u2022 |Residual| > 3.0: Strong unadjusted single-cell deviation"), htmltools::br(),
                        .("\u2022 Note: Cell flagging in the table below uses the active criterion (Bonferroni-corrected z by default, printed beneath the table) rather than the unadjusted 2.0 rule."), htmltools::br(),
                        .("\u2022 Positive values: Over-represented (more than expected)"), htmltools::br(),
                        .("\u2022 Negative values: Under-represented (fewer than expected)")
                    )
                ))
            } else if (type == "multiple_testing" && !is.null(num_comparisons)) {
                # jmvcore's .() is a lookup, not a template engine: it performs no
                # brace interpolation, so "{num_comparisons}" used to reach the user
                # literally. Build the numbers with sprintf instead.
                method_name <- private$.posthocMethodLabel()
                return(htmltools::div(
                    style = "padding: 15px; background-color: rgba(255, 169, 33, 0.14); border-left: 4px solid #ff9800; margin: 10px 0; color: inherit;",
                    htmltools::h4(.("Multiple Testing Correction"), style = "color: inherit; margin-top: 0;"),
                    htmltools::p(htmltools::strong(.("Why correction is needed:"))),
                    htmltools::p(sprintf(
                        .("When several tests are performed, the chance of at least one false positive grows. With %d comparisons at \u03B1 = %g, that chance would be about %.0f%% if the tests were independent and no correction were applied."),
                        num_comparisons, alpha, 100 * (1 - (1 - alpha)^num_comparisons))),
                    htmltools::div(
                        style = "background-color: rgba(230, 33, 99, 0.12); padding: 10px; border-radius: 3px; color: inherit;",
                        htmltools::strong(.("Correction Applied:")), htmltools::br(),
                        .("\u2022 Number of comparisons:"), " ", num_comparisons, htmltools::br(),
                        .("\u2022 Method:"), " ", method_name, htmltools::br(),
                        if (identical(self$options$posthoc, "bonferroni")) {
                            per_comp_alpha <- alpha / num_comparisons
                            per_comp_str <- if (per_comp_alpha >= 0.0001) {
                                as.character(round(per_comp_alpha, 4))
                            } else {
                                format(signif(per_comp_alpha, 3), scientific = FALSE, trim = TRUE)
                            }
                            list(.("\u2022 Equivalent per-comparison level:"), " \u03b1 = ",
                                 per_comp_str, htmltools::br())
                        },
                        if (identical(self$options$posthoc, "fdr"))
                            list(.("\u2022 Note: Benjamini-Hochberg controls the false discovery rate under independence or positive dependence; overlapping contingency sub-tables share margins."), htmltools::br()),
                        sprintf(.("\u2022 Compare the adjusted p-values against \u03b1 = %g, not the raw ones"), alpha)
                    )
                ))
            }
        },
        
        # Create detailed guidance HTML for residuals interpretation
        .createResidualsGuidanceHTML = function(cutoff, criterion = "bonferroni", single_test = FALSE) {
            criterion_text <- if (identical(criterion, "fixed")) {
                sprintf(.("Criterion: fixed cutoff, taken from the 'Residual significance cutoff' box (\u00b1%.3f)."), cutoff)
            } else if (single_test) {
                sprintf(.("Criterion: normal deviate at the chosen significance level (\u00b1%.3f here). In a 2x2 table the four residuals are equal in size and make one test, the chi-square test without continuity correction, so no correction for the number of cells is applied. Switch the 'Residual significance criterion' to 'Fixed cutoff' to use the value in the cutoff box instead."), cutoff)
            } else {
                sprintf(.("Criterion: Bonferroni-corrected normal deviate, which accounts for the number of cells tested (\u00b1%.3f here). Switch the 'Residual significance criterion' to 'Fixed cutoff' to use the value in the cutoff box instead."), cutoff)
            }
            guidance <- htmltools::div(
                style = "padding: 15px; background-color: rgba(33, 137, 255, 0.07); color: inherit; border-left: 4px solid #1976d2; margin: 10px 0; font-family: 'Segoe UI', system-ui, sans-serif;",
                htmltools::h4(.("Residuals Interpretation Guidance"), style = "color: inherit; margin-top: 0;"),
                htmltools::p(
                    htmltools::strong(.("How to read the Residuals Table:")),
                    htmltools::br(),
                    .("Standardized residuals identify which specific cells in the table drive the overall significant association. They represent the distance (in standard deviations) between the observed count and the expected count.")
                ),
                htmltools::div(
                    style = "background-color: rgba(255, 255, 255, 0.06); padding: 12px; border: 1px solid #d1e3f8; border-radius: 5px; margin-bottom: 15px; color: inherit;",
                    htmltools::tags$ul(
                        style = "margin: 0; padding-left: 20px;",
                        htmltools::tags$li(
                            htmltools::strong(.("Positive values (+)")), ": ",
                            .("Over-represented. There are MORE observations in this cell than expected.")
                        ),
                        htmltools::tags$li(
                            htmltools::strong(.("Negative values (-)")), ": ",
                            .("Under-represented. There are FEWER observations in this cell than expected.")
                        ),
                        htmltools::tags$li(
                            htmltools::strong(.("Significance:")), " ",
                            sprintf(.("Values exceeding \u00b1%.3f are flagged."), cutoff),
                            " ", criterion_text
                        )
                    )
                ),
                htmltools::div(
                    style = "font-style: italic; background-color: rgba(138, 155, 172, 0.06); padding: 10px; border-radius: 4px; border: 1px dashed #dee2e6; color: inherit;",
                    htmltools::strong(.("Example Interpretation:")), htmltools::br(),
                    sprintf(.("If the cell 'Grade 3 \u00d7 Positive' has a residual of +3.2 (with cutoff \u00b1%.2f):"), cutoff), htmltools::br(),
                    if (3.2 > cutoff)
                        .("The positive residual exceeds the selected cutoff, so this cell is flagged as over-represented relative to independence.")
                    else
                        .("The positive residual does not exceed the selected cutoff, so this cell is not flagged as over-represented relative to independence.")
                )
            )
            return(as.character(guidance))
        },

        # Bootstrap CI for the pairwise effect size.
        #
        # The statistic is sqrt(chi-square / n). Every subtable tested here is 2xC or
        # Rx2, so min(r, c) - 1 = 1 and this is exactly Cramer's V (and equals |phi|
        # when the subtable is 2x2). Returns list(text, method) so callers can
        # accurately disclose BCa-to-percentile fallbacks or failures.
        .calculatePhiCI = function(subtable, conf_level = 0.95, n_boot = 999) {
            fail_res <- list(text = "", method = "failed")
            counts <- as.vector(subtable)
            total_n <- sum(counts)
            if (any(!is.finite(counts)) || any(counts < 0) ||
                    any(counts != round(counts)) || total_n < 2) {
                return(fail_res)
            }

            # Save and restore global RNG state via withr::local_seed() so seeding
            # here never perturbs the caller's session stream.
            seed <- if (self$options$has("seed")) self$options$seed else 42L
            withr::local_seed(seed)

            probs_ci <- c((1 - conf_level) / 2, 1 - (1 - conf_level) / 2)

            # Fast multinomial + O(r*c) exact cell-jackknife BCa path for large
            # tables (N > 2000), avoiding O(N^2) case-level expansion while producing
            # a genuine nonparametric BCa interval for large cohorts (e.g., registries).
            if (total_n > 2000 || !requireNamespace("boot", quietly = TRUE)) {
                if (total_n > .Machine$integer.max) {
                    return(list(text = "", method = "cap_exceeded"))
                }
                nr <- nrow(subtable)
                nc <- ncol(subtable)
                t0_chi <- try(private$.chisqQuiet(subtable, correct = FALSE), silent = TRUE)
                if (inherits(t0_chi, "try-error")) return(fail_res)
                t0 <- unname(sqrt(t0_chi$statistic / total_n))

                draws <- try(stats::rmultinom(n_boot, size = as.integer(total_n), prob = counts / total_n), silent = TRUE)
                if (inherits(draws, "try-error")) return(fail_res)

                t_star <- apply(draws, 2L, function(vec) {
                    m <- matrix(vec, nrow = nr, ncol = nc)
                    m <- m[rowSums(m) > 0, colSums(m) > 0, drop = FALSE]
                    if (any(dim(m) < 2L)) return(NA_real_)
                    chi <- try(private$.chisqQuiet(m, correct = FALSE), silent = TRUE)
                    if (inherits(chi, "try-error")) return(NA_real_)
                    unname(sqrt(chi$statistic / sum(m)))
                })
                finite_t <- t_star[is.finite(t_star)]
                if (length(finite_t) < 100L) return(fail_res)

                ci_method <- "perc"
                interval <- unname(stats::quantile(finite_t, probs = probs_ci))

                if (length(finite_t) == n_boot) {
                    nz <- which(counts > 0)
                    jack_vals <- vapply(nz, function(k) {
                        c2 <- counts
                        c2[k] <- c2[k] - 1
                        m <- matrix(c2, nrow = nr, ncol = nc)
                        m <- m[rowSums(m) > 0, colSums(m) > 0, drop = FALSE]
                        if (any(dim(m) < 2L)) return(NA_real_)
                        chi <- try(private$.chisqQuiet(m, correct = FALSE), silent = TRUE)
                        if (inherits(chi, "try-error")) return(NA_real_)
                        unname(sqrt(chi$statistic / sum(m)))
                    }, numeric(1))
                    if (all(is.finite(jack_vals))) {
                        w <- counts[nz]
                        jack_mean <- sum(w * jack_vals) / sum(w)
                        L <- jack_mean - jack_vals
                        denom <- 6 * (sum(w * L^2))^(3 / 2)
                        acc <- if (is.finite(denom) && denom > 0) sum(w * L^3) / denom else NA_real_
                        prop_less <- sum(finite_t < t0) / length(finite_t)
                        z0 <- if (prop_less > 0 && prop_less < 1) stats::qnorm(prop_less) else NA_real_
                        z_a <- stats::qnorm(probs_ci)
                        if (is.finite(acc) && is.finite(z0) && all(1 - acc * (z0 + z_a) > 0)) {
                            adj_p <- stats::pnorm(z0 + (z0 + z_a) / (1 - acc * (z0 + z_a)))
                            if (all(is.finite(adj_p)) && all(adj_p > 0 & adj_p < 1) && adj_p[1] < adj_p[2]) {
                                interval <- unname(stats::quantile(finite_t, probs = adj_p, type = 7))
                                ci_method <- "bca"
                            }
                        }
                    }
                }
                if (length(interval) != 2L || any(!is.finite(interval))) return(fail_res)
                return(list(text = sprintf("[%.3f, %.3f]", interval[1], interval[2]), method = ci_method))
            }

            # Standard boot::boot case-resampling BCa path for N <= 2000
            phi_fun <- function(data, indices) {
                d <- data[indices, ]
                tab <- table(d[[1]], d[[2]])
                if (any(dim(tab) < 2)) return(NA_real_)
                chi <- try(private$.chisqQuiet(tab, correct = FALSE), silent = TRUE)
                if (inherits(chi, "try-error")) return(NA_real_)
                unname(sqrt(chi$statistic / sum(tab)))
            }

            row_names <- rownames(subtable)
            col_names <- colnames(subtable)
            cases <- expand.grid(R = row_names, C = col_names, stringsAsFactors = FALSE)
            df <- cases[rep(seq_len(nrow(cases)), counts), ]

            boot_res <- try(boot::boot(data = df, statistic = phi_fun, R = n_boot), silent = TRUE)
            if (inherits(boot_res, "try-error")) return(fail_res)

            finite_t <- boot_res$t[is.finite(boot_res$t)]
            if (length(finite_t) < 100L) return(fail_res)

            ci_method <- "bca"
            if (length(finite_t) < n_boot) {
                interval <- unname(stats::quantile(finite_t, probs_ci))
                ci_method <- "perc"
            } else {
                ci_res <- try(boot::boot.ci(boot_res, conf = conf_level, type = "bca"), silent = TRUE)
                if (inherits(ci_res, "try-error") || is.null(ci_res$bca)) {
                    ci_res <- try(boot::boot.ci(boot_res, conf = conf_level, type = "perc"), silent = TRUE)
                    ci_method <- "perc"
                }
                if (inherits(ci_res, "try-error") || is.null(ci_res)) return(fail_res)
                interval <- if (!is.null(ci_res$bca)) ci_res$bca[4:5] else ci_res$percent[4:5]
            }

            if (length(interval) != 2L || any(!is.finite(interval))) return(fail_res)
            return(list(text = sprintf("[%.3f, %.3f]", interval[1], interval[2]), method = ci_method))
        },
        
        # Helper method to handle initial setup and validation
        .handleInitialSetup = function() {
            # ToDo Message ----
            if (is.null(self$options$rows) || is.null(self$options$cols)) {
                todo <- paste0("
                <br>", .("Welcome to ClinicoPath Chi-Square Post-Hoc Tests"), "
                <br><br>
                ", .("This tool performs a Chi-Square test followed by pairwise post-hoc tests for all combinations of category levels when the overall Chi-Square test is significant."), "
                <br><br>
                <strong>", .("Data Input Options:"), "</strong>
                <br>\u2022 <strong>", .("Individual observations:"), "</strong> ", .("Select row and column variables from raw data"), "
                <br>\u2022 <strong>", .("Frequency counts:"), "</strong> ", .("Select row and column variables plus a counts variable for aggregated data"), "
                <br><br>
                ", .("The post-hoc tests help identify which specific group combinations contribute to the significant overall effect."), "
                <hr><br>
                ")
                html <- self$results$todo
                html$setContent(todo)
                return(FALSE) # Indicates setup not complete
            } else {
                todo <- ""
                html <- self$results$todo
                html$setContent(todo)
                return(TRUE) # Setup complete
            }
        },
        
        # Helper method to prepare and validate data
        .prepareAndValidateData = function() {
            # Error Message ----
            if (nrow(self$data) == 0) {
                msg <- .("Data contains no (complete) rows. Please check your dataset and variable selections.")
                private$.addNotice("ERROR", .("The analysis cannot proceed"), msg)
                self$results$todo$setContent(private$.errorBox(msg))
                return(NULL)
            }

            # Prepare Data ----
            data <- self$data
            rows <- self$options$rows
            cols <- self$options$cols
            counts <- self$options$counts

            # Guard against selecting the same variable for both rows and columns
            # (under counts mode, xtabs(n ~ v + v) collapses to a 1D table and
            # crashes downstream at rowSums()).
            if (identical(rows, cols)) {
                msg <- .("Rows and columns must be two different variables. Select distinct row and column variables and re-run.")
                private$.addNotice("ERROR", .("The analysis cannot proceed"), msg)
                self$results$todo$setContent(private$.errorBox(msg))
                return(NULL)
            }

            # Check if counts variable exists when specified
            if (!is.null(counts) && !(counts %in% names(data))) {
                tpl <- .("The counts variable '%s' does not exist in the data. Please select a valid numeric variable for counts.")
                private$.addNotice("ERROR", .("The analysis cannot proceed"), sprintf(tpl, counts))
                self$results$todo$setContent(private$.errorBox(sprintf(tpl, htmltools::htmlEscape(counts))))
                return(NULL)
            }

            # Missing values are handled in ONE place, .buildContingencyTable().
            return(list(data = data, rows = rows, cols = cols, counts = counts))
        },
        
        # Shared helper method to create contingency table
        .buildContingencyTable = function(data, rows, cols, counts, show_warnings = TRUE) {
            # Missing values are ALWAYS excluded from the cross-classification.
            #
            # Carrying them in as an <NA> category - which is what the raw-rows path
            # used to do out of the box, because the missing-value checkbox is off by
            # default - makes NA a genuine level of the table: the chi-square df grows
            # from (r-1)(c-1) to r*c, the statistic and p-value are wrong, and the
            # post-hoc table fills with comparisons labelled "<NA> vs Grade 1".
            # droplevels() cannot prevent this, because NA is not a level. The
            # weighted (counts) path always dropped them via xtabs, so this also makes
            # the raw-rows and frequency-count analyses of the same data agree.
            analysis_vars <- intersect(c(rows, cols, counts), names(data))
            n_before <- nrow(data)
            # A genuine NA factor level has a nonmissing integer code. Normalize it
            # locally before listwise deletion; keep the literal label "NA" intact.
            for (name in analysis_vars) {
                if (is.factor(data[[name]]) && anyNA(levels(data[[name]])))
                    levels(data[[name]]) <- levels(data[[name]])
            }
            if (length(analysis_vars) > 0)
                data <- jmvcore::naOmit(jmvcore::select(data, analysis_vars))
            n_dropped <- n_before - nrow(data)
            if (n_dropped > 0 && show_warnings)
                private$.addNotice(
                    "STRONG_WARNING",
                    .("Rows with missing values were excluded"),
                    sprintf(
                        .("%d of %d rows (%.1f%%) had a missing value on %s and were dropped before the contingency table was built, so every result below describes the remaining %d rows. Missing values are never counted as a category of their own: that would add a row or column and change the degrees of freedom of the test. If the dropped rows may differ systematically from the rest, say so when reporting the association, or analyze missingness explicitly."),
                        n_dropped, n_before, 100 * n_dropped / n_before,
                        paste(analysis_vars, collapse = ", "), nrow(data)))

            # Drop unused factor levels so empty observed categories do not create
            # zero-margin rows/columns that would make the chi-square test undefined.
            if (is.factor(data[[rows]])) data[[rows]] <- droplevels(data[[rows]])
            if (is.factor(data[[cols]])) data[[cols]] <- droplevels(data[[cols]])

            if (!is.null(counts)) {
                frequency <- suppressWarnings(as.numeric(as.character(data[[counts]])))
                if (any(!is.finite(frequency)) || any(frequency < 0) ||
                        any(frequency != round(frequency))) {
                    msg <- .("Counts must be finite, non-negative whole numbers. No test was computed. Supply observed frequencies rather than fractional weights.")
                    private$.addNotice("ERROR", .("Invalid frequency counts"), msg)
                    self$results$todo$setContent(private$.errorBox(msg))
                    return(NULL)
                }
            }

            # Create contingency table
            contTable <- try({
                if (!is.null(counts)) {
                    # Build weighted contingency table using fixed internal column names
                    # so user column names never enter formula parsing (also supports backticks)
                    tab_df <- data.frame(
                        w = as.numeric(as.character(data[[counts]])),
                        r = data[[rows]],
                        c = data[[cols]],
                        stringsAsFactors = FALSE
                    )
                    xtabs(w ~ r + c, data = tab_df)
                } else {
                    # Regular individual observation data. useNA = "no" is the whole
                    # point of the listwise deletion above - see the comment there.
                    table(data[[rows]], data[[cols]], useNA = "no")
                }
            }, silent = TRUE)
            
            # Handle errors
            if (inherits(contTable, "try-error")) {
                if (show_warnings) {
                    msg <- .("The contingency table could not be created. Please check your data format and variable selections, and ensure the row and column variables are categorical.")
                    private$.addNotice("ERROR", .("The analysis cannot proceed"), msg)
                    self$results$todo$setContent(private$.errorBox(msg))
                }
                return(NULL)
            }

            # Validate table dimensions (require strictly 2D table with >= 2 rows & cols)
            if (length(dim(contTable)) != 2L || any(dim(contTable) < 2)) {
                if (show_warnings) {
                    msg <- .("The contingency table must have at least 2 rows and 2 columns. Please check that each variable has at least 2 categories.")
                    private$.addNotice("ERROR", .("The analysis cannot proceed"), msg)
                    self$results$todo$setContent(private$.errorBox(msg))
                }
                return(NULL)
            }

            return(contTable)
        },
        
        # Helper method to perform chi-square test and populate results
        .performChiSquareTest = function(contTable, rows = NULL, cols = NULL) {
            # Guard against degenerate tables that make the chi-square test undefined.
            # .buildContingencyTable already rejects tables with < 2 rows/columns, but a table
            # can still have a zero row/column margin (a category with no observations) or be
            # entirely empty - both give zero expected counts and NaN statistics, and some
            # inputs make chisq.test error outright. Reject with an actionable message instead
            # of emitting NaN results or a cryptic error.
            if (sum(contTable) == 0)
                jmvcore::reject(.("The contingency table is empty: no rows are complete on both selected variables. Check the selected variables, and the counts variable if one is used."))
            empty_rows <- rownames(contTable)[rowSums(contTable) == 0]
            empty_cols <- colnames(contTable)[colSums(contTable) == 0]
            if (length(empty_rows) > 0 || length(empty_cols) > 0) {
                parts <- c(
                    if (length(empty_rows) > 0) sprintf(.("row categories with no observations: %s"), paste(empty_rows, collapse = ", ")),
                    if (length(empty_cols) > 0) sprintf(.("column categories with no observations: %s"), paste(empty_cols, collapse = ", ")))
                jmvcore::reject(sprintf(.("The chi-square test is undefined because of %s. Drop or merge empty categories and re-run."), paste(parts, collapse = "; ")))
            }

            # Perform Chi-Square Test (wrapped: pathological but non-empty tables can still error) ----
            failure_tpl <- .("The chi-square test could not be computed: %s. Check that both variables are categorical with valid, nonnegative counts.")
            chiSqTest <- tryCatch(
                private$.chisqQuiet(contTable, correct = FALSE),
                error = function(e) jmvcore::reject(sprintf(failure_tpl, conditionMessage(e))))

            # Add omnibus results to the table ----
            #
            # 'Always Fisher's exact' used to reach only the pairwise comparisons, so a
            # user who followed the sparse-table warning and switched to it saw an
            # unchanged omnibus p-value beside a warning still telling them to switch.
            # Honour the explicit choice here as well. An exact test has no statistic
            # and no degrees of freedom, so those cells are left empty; the residual
            # analysis below keeps using the chi-square object, which is where
            # standardized residuals are defined.
            omnibus_values <- list(
                stat = .("Pearson chi-square (no continuity correction)"),
                value = chiSqTest$statistic,
                df = chiSqTest$parameter,
                p = chiSqTest$p.value
            )

            self$results$chisqTable$setNote("seed", NULL)
            fisher_omnibus <- NULL
            if (identical(self$options$testSelection, "fisher")) {
                fisher_omnibus <- private$.fisherOmnibusPvalue(contTable)
                if (identical(fisher_omnibus$method, "fisher_mc"))
                    self$results$chisqTable$setNote("seed", .fmt(.("Random seed: {seed}"), seed = self$options$seed))
                if (!is.null(fisher_omnibus))
                    omnibus_values <- list(
                        stat = if (identical(fisher_omnibus$method, "fisher_mc"))
                                   sprintf(.("Fisher's exact test (Monte Carlo, B = %s)"), private$.fmtBigInt(fisher_omnibus$B))
                               else
                                   .("Fisher's exact test"),
                        value = "",
                        df = "",
                        p = fisher_omnibus$p
                    )
            }

            self$results$chisqTable$setRow(rowNo = 1, values = omnibus_values)

            # The p-value in this row is the one every gate and sentence downstream must
            # read: the post-hoc gate, the summaries, the export and the notices use
            # chiSqTest$omnibus_p, never chiSqTest$p.value. With 'Always Fisher's exact'
            # they read the Pearson p-value, so when the two fell on opposite sides of
            # alpha the table said one thing and the panels below said the other.
            # Residuals, expected counts and Cramer's V stay on the Pearson object.
            chiSqTest$omnibus_p <- omnibus_values$p
            chiSqTest$omnibus_method <- if (is.null(fisher_omnibus)) "chisq" else fisher_omnibus$method
            chiSqTest$omnibus_B <- if (is.null(fisher_omnibus)) NA_integer_ else fisher_omnibus$B

            # Disclose the correction choice: jamovi's own Contingency Tables applies
            # Yates' continuity correction to a 2x2 by default, so the same 2x2 table
            # gives a different statistic there and the reader needs to know why.
            if (identical(chiSqTest$omnibus_method, "chisq") && nrow(contTable) == 2 && ncol(contTable) == 2)
                self$results$chisqTable$setNote(
                    "continuity",
                    .("Computed without Yates' continuity correction."))
            else
                self$results$chisqTable$setNote("continuity", NULL)

            # Format contingency table with optional expected values ----
            expValues <- if (self$options$exp) chiSqTest$expected else NULL
            tableHtml <- private$.createMainContingencyTableHTML(contTable, expValues, rows, cols)
            self$results$contingencyTable$setContent(tableHtml)
            
            return(chiSqTest)
        },
        
        # Helper method to handle residuals analysis
        .handleResidualsAnalysis = function(chiSqTest, contTable, rows = NULL, cols = NULL) {
            if (!self$options$showResiduals) return()
            
            # The cutoff box is honoured only when the criterion is set to "fixed".
            # Previously the box's own default value (2.0) was used as a sentinel for
            # "unset", so the documented 2.0 cutoff could never actually be requested,
            # and dialling the box from 3.0 back to 2.0 silently switched the analysis
            # to a Bonferroni-corrected z (2.64 for a 2x3 table) with no way back.
            cutoff_value <- if (identical(self$options$residualsCriterion, "fixed"))
                self$options$residualsCutoff else NULL
            residuals_analysis <- private$.analyzeResiduals(chiSqTest, contTable, self$options$sig, cutoff_value)

            # Create residuals guidance panel and results using htmltools
            residuals_guidance <- private$.createResidualsGuidanceHTML(
                residuals_analysis$critical_value, self$options$residualsCriterion,
                single_test = all(dim(contTable) == 2L))
            
            # Create residuals interpretation panel and results using htmltools
            residuals_panel <- private$.createEducationalPanel("residuals")
            residuals_table <- private$.createResidualsTableHTML(residuals_analysis, contTable, rows, cols)
            
            # Combine panel and table
            full_content <- htmltools::div(
                style = "margin: 15px 0;",
                residuals_panel,
                residuals_table,
                htmltools::p(
                    style = "margin-top: 10px;",
                    htmltools::tags$small(
                        htmltools::strong(.("Critical value for significance:")),
                        " \u00B1", round(residuals_analysis$critical_value, 3)
                    )
                )
            )
            
            self$results$residualsGuidance$setContent(residuals_guidance)
            self$results$residualsAnalysis$setContent(as.character(full_content))
        },
        
        # Helper method to create residuals table using htmltools
        .createResidualsTableHTML = function(residuals_analysis, contTable, row_var_name = NULL, col_var_name = NULL) {
            row_names <- rownames(contTable)
            col_names <- colnames(contTable)
            
            # Create header row with variable names
            header_cells <- list(
                htmltools::tags$th(
                    style = "border: 1px solid #e1e5e9; padding: 8px; background-color: rgba(138, 155, 172, 0.06); color: inherit;", 
                    htmltools::div(
                        style = "font-weight: bold; color: inherit;",
                        if (!is.null(col_var_name)) paste0(col_var_name, " \u2192") else "",
                        htmltools::br(),
                        if (!is.null(row_var_name)) paste0(row_var_name, " \u2193") else ""
                    )
                )
            )
            
            # Add column headers with variable name context
            for (col in col_names) {
                header_cells[[length(header_cells) + 1]] <- htmltools::tags$th(
                    style = "border: 1px solid #e1e5e9; padding: 8px; text-align: center; background-color: rgba(33, 159, 33, 0.1); color: inherit;", 
                    htmltools::div(
                        style = "font-weight: bold;",
                        if (!is.null(col_var_name)) {
                            list(
                                htmltools::div(style = "font-size: 11px; color: inherit; opacity: 0.75; margin-bottom: 2px;", col_var_name),
                                htmltools::div(style = "font-size: 13px; color: inherit;", col)
                            )
                        } else {
                            col
                        }
                    )
                )
            }
            header_row <- htmltools::tags$tr(style = "background-color: rgba(33, 159, 33, 0.1); color: inherit;", header_cells)
            
            # Create data rows
            data_rows <- lapply(seq_along(row_names), function(i) {
                # Row header
                row_cells <- list(
                    htmltools::tags$td(
                        style = "border: 1px solid #e1e5e9; padding: 8px; font-weight: bold; background-color: rgba(88, 88, 88, 0.06); color: inherit;",
                        if (!is.null(row_var_name)) {
                            htmltools::div(
                                htmltools::div(style = "font-size: 11px; color: inherit; opacity: 0.75; margin-bottom: 2px;", row_var_name),
                                htmltools::div(style = "font-size: 13px; color: inherit;", row_names[i])
                            )
                        } else {
                            row_names[i]
                        }
                    )
                )
                
                # Data cells
                for (j in seq_along(col_names)) {
                    residual_val <- round(residuals_analysis$adjusted_residuals[i, j], 3)
                    is_significant <- residuals_analysis$significant_cells[i, j]
                    interpretation <- residuals_analysis$interpretation[i, j]
                    
                    # Determine cell styling based on significance
                    cell_style <- if (is_significant) {
                        if (residual_val > 0) {
                            "border: 1px solid #e1e5e9; padding: 8px; text-align: center; background-color: rgba(255, 33, 67, 0.09); color: inherit; font-weight: bold;"
                        } else {
                            "border: 1px solid #e1e5e9; padding: 8px; text-align: center; background-color: rgba(33, 152, 239, 0.13); color: inherit; font-weight: bold;"
                        }
                    } else {
                        "border: 1px solid #e1e5e9; padding: 8px; text-align: center; background-color: rgba(155, 155, 155, 0.06); color: inherit;"
                    }
                    
                    row_cells <- c(row_cells, list(
                        htmltools::tags$td(
                            style = cell_style,
                            residual_val,
                            htmltools::br(),
                            htmltools::tags$small(interpretation)
                        )
                    ))
                }
                
                htmltools::tags$tr(row_cells)
            })
            
            # Create complete table with jamovi-like styling
            htmltools::tags$table(
                style = "border-collapse: collapse; width: 100%; margin: 15px 0; font-family: 'Segoe UI', system-ui, sans-serif; font-size: 13px; color: inherit; box-shadow: 0 1px 3px rgba(0,0,0,0.1);",
                htmltools::tags$thead(header_row),
                htmltools::tags$tbody(data_rows)
            )
        },
        
        # Helper method to handle post-hoc testing
        .handlePostHocTesting = function(chiSqTest, contTable, rows = NULL, cols = NULL, pairwise_results = NULL) {
            # addRow() appends unconditionally - it does not replace a row with the
            # same rowKey - and the table's clearWith list does not name every option
            # that re-runs .run() (ticking the glossary, for instance). Without this
            # the pairwise rows were appended a second and third time, so a 3x3 table
            # grew from 6 rows to 12 to 18 as the user toggled unrelated checkboxes.
            .deleteTableRows(self$results$posthocTable)
            # Set again below by whichever branch leaves the table without rows.
            self$results$posthocTable$setNote("norows", NULL)

            # CRITICAL FIX: Check if user wants to disable post-hoc tests entirely
            # When posthoc = "none", skip all pairwise testing
            #
            # NOTE (release review): "None" here means "run no pairwise tests",
            # not "run them without adjustment". That is a deliberate, documented
            # choice - the message below states it - and it produces no wrong
            # numbers, so it was left as is. Enabling unadjusted comparisons would
            # be a one-line change (p.adjust(p, "none") returns p unchanged) but is
            # a design decision, not a defect fix.
            if (self$options$posthoc == "none") {
                # Display post-hoc disabled guidance in multipleTestingInfo panel
                message_text <- .("You selected 'None' for the post-hoc method, so no pairwise comparisons were performed. Pairwise comparisons without p-value adjustment are not offered. Select Bonferroni, Holm or FDR to run pairwise tests with a multiple-testing correction.")
                self$results$multipleTestingInfo$setContent(
                    paste0("<div style='padding: 15px; background-color: rgba(216, 33, 50, 0.18); border: 1px solid #f5c6cb; color: inherit;'>",
                          "<strong>", .("Post-hoc Testing Disabled:"), "</strong> ",
                          message_text,
                          "</div>"))
                # Visibility is declared in the .r.yaml
                # (visible: (posthoc:bonferroni || posthoc:holm || posthoc:fdr)),
                # so the table is gated by the option itself rather than by a
                # setVisible() call whose effect outlives the run that made it.
                return(invisible(NULL))
            }

            # CRITICAL FIX: Enforce omnibus significance prerequisite
            # Only run post-hoc if overall chi-square is significant
            overall_significant <- chiSqTest$omnibus_p < self$options$sig

            if (!overall_significant) {
                # Display omnibus-gate guidance in multipleTestingInfo panel
                message_text <- sprintf(
                    if (identical(chiSqTest$omnibus_method, "chisq"))
                        .("The overall chi-square test is not significant (p = %s \u2265 %g). This analysis's policy is to run pairwise comparisons only after a significant overall test. A non-significant overall result does not establish that all groups are equivalent or rule out prespecified contrasts with an appropriate multiple-testing correction.")
                    else
                        .("The overall Fisher's exact test is not significant (p = %s \u2265 %g). This analysis's policy is to run pairwise comparisons only after a significant overall test. A non-significant overall result does not establish that all groups are equivalent or rule out prespecified contrasts with an appropriate multiple-testing correction."),
                    format.pval(chiSqTest$omnibus_p, digits = 3), self$options$sig)
                self$results$multipleTestingInfo$setContent(
                    paste0("<div style='padding: 15px; background-color: rgba(255, 202, 33, 0.23); border: 1px solid #ffc107; color: inherit;'>",
                          "<strong>", .("Post-hoc Testing Not Performed:"), "</strong> ",
                          message_text,
                          "</div>"))
                if (isTRUE(self$options$showDetailedTables)) {
                    self$results$detailedComparisons$setContent(
                        paste0("<div style='padding: 12px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #6c757d; color: inherit;'>",
                               .("Detailed pairwise sub-tables are not shown because the overall test was not statistically significant."),
                               "</div>"))
                }
                # The table stays visible and empty, with the explanation above it.
                # Hiding it here made visibility a function of the PREVIOUS run's
                # data: the pane collapsed and re-expanded as the user nudged the
                # significance level across the omnibus p-value. The note says why
                # it has no rows, so the header is not left standing unexplained.
                self$results$posthocTable$setNote("norows", .("No pairwise comparisons were run because the overall test is not significant; see Multiple Testing Information above."))
                return(invisible(NULL))
            }

            adjustMethod <- self$options$posthoc

            # Use robust pairwise testing approach with user-selected test method.
            # Computed once in .run() and passed in; recompute only if absent.
            if (is.null(pairwise_results))
                pairwise_results <- private$.robustPairwiseTests(
                    contTable, adjustMethod, self$options$testSelection,
                    row_var_name = rows, col_var_name = cols)
            
            if (length(pairwise_results) > 0) {
                fisher_used <- any(sapply(pairwise_results, function(x) !identical(x$test_used, "chisq")))
                fisher_mc_used <- any(sapply(pairwise_results, function(x) identical(x$test_used, "fisher_mc")))
                pair_mc_B_str <- ""
                if (fisher_mc_used) {
                    pair_mc_rows <- pairwise_results[vapply(pairwise_results, function(x) identical(x$test_used, "fisher_mc"), logical(1))]
                    pair_mc_Bs <- unique(vapply(pair_mc_rows, function(x) as.integer(x$fisher_B), integer(1)))
                    pair_mc_Bs <- pair_mc_Bs[is.finite(pair_mc_Bs)]
                    pair_mc_B_str <- if (length(pair_mc_Bs) > 0) paste(vapply(pair_mc_Bs, private$.fmtBigInt, character(1)), collapse = "/") else "2,000"
                }

                # Add Fisher method summary note to multipleTestingInfo panel
                fisher_notice <- NULL
                if (fisher_used) {
                    # The wording must match WHY Fisher was used: with "Always
                    # Fisher's exact" selected it is the user's choice for every
                    # comparison, not a low-count fallback.
                    fisher_reason <- if (identical(self$options$testSelection, "fisher"))
                        .("Method notice: Fisher's exact test was selected in the options and used for every pairwise comparison; the reported p-values use that exact method.")
                    else
                        .("Method notice: Pairwise comparisons with expected cell counts below 5 are automatically analyzed with Fisher's exact test; the reported p-values use that exact method.")
                    fisher_notice <- htmltools::div(
                        style = "padding: 10px; background-color: rgba(33, 152, 239, 0.13); border-left: 4px solid #1976d2; margin: 8px 0; color: inherit;",
                        htmltools::strong(fisher_reason),
                        if (fisher_mc_used) htmltools::div(sprintf(.("For at least one comparison the exact computation could not be completed, and Fisher's test was evaluated by Monte Carlo simulation (B = %s simulated tables) instead; the Test Method column names those comparisons."), pair_mc_B_str)) else NULL
                    )
                }

                # Create multiple testing correction panel (conditional)
                if (self$options$showEducational) {
                    correction_panel <- private$.createEducationalPanel("multiple_testing",
                                                                        length(pairwise_results),
                                                                        self$options$sig)
                    if (!is.null(fisher_notice)) {
                        combined <- htmltools::div(correction_panel, fisher_notice)
                        self$results$multipleTestingInfo$setContent(as.character(combined))
                    } else {
                        self$results$multipleTestingInfo$setContent(as.character(correction_panel))
                    }
                } else if (!is.null(fisher_notice)) {
                    self$results$multipleTestingInfo$setContent(as.character(fisher_notice))
                } else {
                    # Authoritatively rewrite the panel on EVERY run. Without this
                    # final else, a "Post-hoc Testing Not Performed" message written
                    # on an earlier run stayed on screen above a fully populated
                    # pairwise table once the user raised the significance level.
                    self$results$multipleTestingInfo$setContent("")
                }

                # Populate pairwise results table
                for (i in seq_along(pairwise_results)) {
                    result <- pairwise_results[[i]]
                    test_used <- result$test_used
                    is_fisher_row <- !identical(test_used, "chisq")
                    p_raw <- result$actual_pvalue
                    p_adj <- result$actual_pvalue_adjusted

                    sig_indicator <- if (p_adj < self$options$sig) .("Yes") else .("No")
                    self$results$posthocTable$addRow(
                        rowKey = i,
                        values = list(
                            variable = if (is.null(result$variable)) "" else private$.safeTableLabel(result$variable),
                            comparison = private$.safeTableLabel(result$comparison),
                            test_method = private$.testMethodLabel(test_used),
                            chi = if (is_fisher_row) "" else result$chi_statistic,
                            df = if (is_fisher_row) "" else as.integer(result$chi_df),
                            p = p_raw,
                            padj = p_adj,
                            effect_size = round(result$effect_size, 3),
                            phi_ci = if (is.null(result$phi_ci)) "" else result$phi_ci,
                            sig = sig_indicator
                        )
                    )
                }

                # Disclose percentile fallback, cap skips, and failed bootstrap intervals accurately
                if (self$options$phiCI) {
                    ci_methods <- vapply(pairwise_results, function(x) {
                        if (is.null(x$phi_ci_method)) "none" else x$phi_ci_method
                    }, character(1))
                    n_perc <- sum(ci_methods == "perc")
                    if (n_perc > 0)
                        private$.addNotice(
                            "INFO",
                            .("Percentile bootstrap used instead of BCa"),
                            .fmt(.("For {k} of {m} pairwise comparisons, BCa bootstrap was undefined (for example because the observed effect size is at the boundary V = 0 or some resampled tables lost a category), so a percentile 95% bootstrap interval is reported instead."),
                                 k = n_perc, m = length(pairwise_results)))

                    n_cap <- sum(ci_methods == "cap_exceeded")
                    if (n_cap > 0)
                        private$.addNotice(
                            "WARNING",
                            .("Bootstrap confidence interval skipped for very large count total"),
                            .fmt(.("The bootstrap interval for the effect size is blank for {k} of {m} pairwise comparisons because the sub-table total exceeds integer resampling limits. Point estimates and p-values are unaffected."),
                                 k = n_cap, m = length(pairwise_results)))

                    n_failed <- sum(ci_methods %in% c("failed", "degenerate"))
                    if (n_failed > 0)
                        private$.addNotice(
                            "WARNING",
                            .("A bootstrap confidence interval could not be computed"),
                            .fmt(.("The bootstrap interval for the effect size is blank for {k} of {m} pairwise comparisons because the sub-table had zero variation or too few resampled tables kept every category. The point estimates and p-values of those comparisons are unaffected."),
                                 k = n_failed, m = length(pairwise_results)))
                }

                # Disclose BOTH lack of multiplicity adjustment AND boundary V = 0 bias
                # (nonparametric bootstrap CIs for non-negative V under-cover when true V = 0).
                if (self$options$phiCI) {
                    perc_used <- any(vapply(pairwise_results, function(x) identical(x$phi_ci_method, "perc"), logical(1)))
                    phici_note <- if (perc_used) {
                        .("The bootstrap interval is computed at 95% for each comparison separately (BCa where defined; percentile fallback where BCa was undefined, such as at boundary V = 0 or when resamples lost a category) and is NOT adjusted for the number of comparisons. Because Cram\u00e9r's V is bounded below at 0, nonparametric bootstrap intervals are upward-biased near 0 and under-cover at the boundary V = 0; an interval excluding 0 does not imply significance.")
                    } else {
                        .("The bootstrap interval is computed at 95% (BCa) for each comparison separately and is NOT adjusted for the number of comparisons, unlike the adjusted p-value column. Because Cram\u00e9r's V is bounded below at 0, nonparametric bootstrap intervals are upward-biased near 0 and under-cover at the boundary V = 0; an interval excluding 0 does not imply significance.")
                    }
                    self$results$posthocTable$setNote("phici", phici_note)
                } else {
                    self$results$posthocTable$setNote("phici", NULL)
                }
                # the bootstrap interval and any Monte Carlo p-value both depend on the seed
                seed_note_ph <- if (fisher_mc_used) {
                    .fmt(.("Random seed: {seed} (pairwise Fisher Monte Carlo B = {b})"), seed = self$options$seed, b = pair_mc_B_str)
                } else if (self$options$phiCI) {
                    .fmt(.("Random seed: {seed}"), seed = self$options$seed)
                } else {
                    NULL
                }
                self$results$posthocTable$setNote("seed", seed_note_ph)

                # A two-level variable is deliberately not split into pairs: its one
                # pair is the whole table, i.e. the omnibus test reported above.
                if (nrow(contTable) < 3 || ncol(contTable) < 3)
                    self$results$posthocTable$setNote(
                        "twolevel",
                        .("A variable with only two categories is not split into pairs. Its single pair is the whole table, which is the chi-square test reported above, so including it would repeat that test inside its own post-hoc family and enlarge the multiple-testing correction. Only variables with three or more categories contribute pairwise comparisons."))
                else
                    self$results$posthocTable$setNote("twolevel", NULL)

                # Create detailed comparison tables (conditional)
                if (self$options$showDetailedTables) {
                    detailed_html <- private$.createDetailedComparisonHTML(pairwise_results, rows, cols)
                    self$results$detailedComparisons$setContent(detailed_html)
                }
            } else {
                # No valid pairwise comparisons possible. The (empty) posthoc
                # table is left visible: this is a failure state, not an
                # option-driven one, and hiding it makes the results pane
                # collapse and re-expand while the user picks variables.
                empty_message <- if (nrow(contTable) < 3 && ncol(contTable) < 3)
                    .("A 2x2 table has no pairwise sub-comparisons. Splitting either variable into a pair of levels reproduces the whole table, so the chi-square test reported above is already the only comparison there is. The residuals analysis shows which cells the association comes from.")
                else
                    .("No valid pairwise comparisons could be performed. This may be due to insufficient data in subtables or table structure.")
                self$results$multipleTestingInfo$setContent(
                    paste0("<div style='padding: 15px; background-color: rgba(255, 202, 33, 0.23); border: 1px solid #ffeaa7; color: inherit;'>", empty_message, "</div>"))
                self$results$posthocTable$setNote("norows", .("No pairwise comparisons could be made for this table; see Multiple Testing Information above."))
                if (isTRUE(self$options$showDetailedTables)) {
                    self$results$detailedComparisons$setContent(
                        paste0("<div style='padding: 12px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #6c757d; color: inherit;'>",
                               empty_message, "</div>"))
                }
            }

            # NOTE: The export table is generated once from .run() (not here) to
            # avoid populating exportTable twice per run (duplicate rowKeys).
        },


        # Generate comprehensive export table
        .generateExportTable = function(chiSqTest, contTable, pairwise_results = NULL) {
            # Same append-not-replace problem as posthocTable - see the note there.
            .deleteTableRows(self$results$exportTable)

            export_data <- list()
            row_index <- 1L
            exported_phi_ci <- FALSE

            # Overall Test Results (match chisqTable: omit Pearson X2/df when Fisher omnibus is active)
            if (identical(chiSqTest$omnibus_method, "chisq")) {
                export_data[[row_index]] <- list(
                    category = .("Overall Test"),
                    measure = .("Chi-Square Statistic"),
                    value = round(chiSqTest$statistic, 4),
                    interpretation = sprintf(.("Chi-square = %s"), round(chiSqTest$statistic, 4))
                )
                row_index <- row_index + 1L

                export_data[[row_index]] <- list(
                    category = .("Overall Test"),
                    measure = .("Degrees of Freedom"),
                    value = chiSqTest$parameter,
                    interpretation = sprintf(.("df = %s"), chiSqTest$parameter)
                )
                row_index <- row_index + 1L
            } else {
                export_data[[row_index]] <- list(
                    category = .("Overall Test"),
                    measure = .("Test Method"),
                    value = private$.testMethodLabel(chiSqTest$omnibus_method),
                    interpretation = sprintf(.("Test method: %s"), private$.testMethodLabel(chiSqTest$omnibus_method))
                )
                row_index <- row_index + 1L
            }

            export_data[[row_index]] <- list(
                category = .("Overall Test"),
                measure = switch(chiSqTest$omnibus_method,
                    fisher = .("P-value (Fisher's exact test)"),
                    fisher_mc = .("P-value (Fisher's exact test, Monte Carlo)"),
                    .("P-value")),
                value = format.pval(chiSqTest$omnibus_p, digits = 4),
                interpretation = if (chiSqTest$omnibus_p < self$options$sig)
                    sprintf(.("Statistically significant association at \u03b1 = %g"), self$options$sig)
                else
                    sprintf(.("No statistically significant association detected at \u03b1 = %g; absence of evidence is not evidence of absence, so read the effect size and its precision alongside this"), self$options$sig)
            )
            row_index <- row_index + 1L
            
            # Contingency Table Data
            row_names <- rownames(contTable)
            col_names <- colnames(contTable)
            for (i in seq_along(row_names)) {
                for (j in seq_along(col_names)) {
                    export_data[[row_index]] <- list(
                        category = .("Contingency Table"),
                        measure = private$.safeTableLabel(paste(row_names[i], "\u00D7", col_names[j])),
                        value = contTable[i, j],
                        interpretation = sprintf(.("Observed count: %s"), contTable[i, j])
                    )
                    row_index <- row_index + 1
                }
            }
            
            # Residuals Analysis (if enabled)
            if (self$options$showResiduals) {
                cutoff_value <- if (identical(self$options$residualsCriterion, "fixed"))
                    self$options$residualsCutoff else NULL
                residuals_analysis <- private$.analyzeResiduals(chiSqTest, contTable, self$options$sig, cutoff_value)
                
                export_data[[row_index]] <- list(
                    category = .("Residuals Analysis"),
                    measure = .("Critical Value"),
                    value = round(residuals_analysis$critical_value, 3),
                    interpretation = sprintf(.("\u00B1%s for significance"), round(residuals_analysis$critical_value, 3))
                )
                row_index <- row_index + 1
                
                export_data[[row_index]] <- list(
                    category = .("Residuals Analysis"),
                    measure = .("Significant Cells"),
                    value = residuals_analysis$num_significant_cells,
                    interpretation = sprintf(.("%d of %d cells significant"), residuals_analysis$num_significant_cells, length(residuals_analysis$significant_cells))
                )
                row_index <- row_index + 1
                
                # Individual residuals
                for (i in seq_along(row_names)) {
                    for (j in seq_along(col_names)) {
                        export_data[[row_index]] <- list(
                            category = .("Cell Residuals"),
                            measure = private$.safeTableLabel(paste(row_names[i], "\u00D7", col_names[j], .("Residual"))),
                            value = round(residuals_analysis$adjusted_residuals[i, j], 3),
                            interpretation = residuals_analysis$interpretation[i, j]
                        )
                        row_index <- row_index + 1
                    }
                }
            }
            
            # Post-hoc Results (only when post-hoc testing is enabled AND the
            # omnibus test is significant - the same gate the results pane uses)
            if (self$options$posthoc == "none") {
                export_data[[row_index]] <- list(
                    category = .("Pairwise Comparisons"),
                    measure = .("Post-hoc method"),
                    value = .("None"),
                    interpretation = .("No pairwise comparisons were performed. Select Bonferroni, Holm or FDR to obtain them.")
                )
                row_index <- row_index + 1
            } else if (chiSqTest$omnibus_p < self$options$sig) {
                # Reuse the pairwise results computed in .run(); recompute only if absent.
                if (is.null(pairwise_results)) {
                    pairwise_results <- private$.robustPairwiseTests(
                        contTable,
                        self$options$posthoc,
                        self$options$testSelection,
                        row_var_name = self$options$rows,
                        col_var_name = self$options$cols
                    )
                }
                
                if (length(pairwise_results) > 0) {
                    for (i in seq_along(pairwise_results)) {
                        result <- pairwise_results[[i]]
                        
                        test_name <- private$.testMethodLabel(result$test_used)
                        p_value <- result$actual_pvalue
                        p_adj <- result$actual_pvalue_adjusted
                        
                        comp_safe <- private$.safeTableLabel(result$comparison)
                        export_data[[row_index]] <- list(
                            category = .("Pairwise Comparisons"),
                            measure = paste(comp_safe, "-", .("Test")),
                            value = test_name,
                            interpretation = sprintf(.("Test method: %s"), test_name)
                        )
                        row_index <- row_index + 1L

                        if (identical(result$test_used, "chisq")) {
                            export_data[[row_index]] <- list(
                                category = .("Pairwise Comparisons"),
                                measure = paste(comp_safe, "-", .("Chi-square")),
                                value = round(result$chi_statistic, 4),
                                interpretation = sprintf(.("Chi-square(%d) = %s"), as.integer(result$chi_df), round(result$chi_statistic, 4))
                            )
                            row_index <- row_index + 1L
                        }

                        export_data[[row_index]] <- list(
                            category = .("Pairwise Comparisons"),
                            measure = paste(comp_safe, "-", .("Raw p-value")),
                            value = format.pval(p_value, digits = 4),
                            interpretation = sprintf(.("Raw p %s"), private$.fmtPvalEq(p_value, digits = 4))
                        )
                        row_index <- row_index + 1L

                        export_data[[row_index]] <- list(
                            category = .("Pairwise Comparisons"),
                            measure = paste(comp_safe, "-", .("Adjusted p-value")),
                            value = format.pval(p_adj, digits = 4),
                            interpretation = if (p_adj < self$options$sig) .("Significant after correction") else .("Not significant after correction")
                        )
                        row_index <- row_index + 1L

                        export_data[[row_index]] <- list(
                            category = .("Pairwise Comparisons"),
                            measure = paste(comp_safe, "-", .("Effect Size")),
                            value = round(result$effect_size, 3),
                            interpretation = sprintf(.("Effect size (Phi/V) = %s"), round(result$effect_size, 3))
                        )
                        row_index <- row_index + 1L

                        if (self$options$phiCI && !is.null(result$phi_ci) && nzchar(result$phi_ci)) {
                            exported_phi_ci <- TRUE
                            export_data[[row_index]] <- list(
                                category = .("Pairwise Comparisons"),
                                measure = paste(comp_safe, "-", .("Bootstrap 95% CI")),
                                value = result$phi_ci,
                                interpretation = sprintf(.("Bootstrap 95%% CI (Cram\u00e9r's V) = %s"), result$phi_ci)
                            )
                            row_index <- row_index + 1L
                        }
                    }
                }
            }

            # Attach seed note ONLY when exported rows actually depend on the RNG seed
            mc_used <- identical(chiSqTest$omnibus_method, "fisher_mc") ||
                (length(pairwise_results) > 0 && chiSqTest$omnibus_p < self$options$sig &&
                 self$options$posthoc != "none" &&
                 any(vapply(pairwise_results, function(x) identical(x$test_used, "fisher_mc"), logical(1))))
            self$results$exportTable$setNote("seed", if (exported_phi_ci || mc_used) .fmt(.("Random seed: {seed}"), seed = self$options$seed) else NULL)

            # Populate the export table
            for (i in seq_along(export_data)) {
                self$results$exportTable$addRow(
                    rowKey = i,
                    values = export_data[[i]]
                )
            }
        },
        
        # Clear computed output after a normal validation return, or before filling
        # optional panels for a new valid run. Keep the fixed omnibus row scaffold.
        .clearComputedResults = function(clear_main = TRUE) {
            for (name in c("posthocTable", "exportTable")) {
                .deleteTableRows(self$results[[name]])
                self$results[[name]]$setNote("seed", NULL)
            }
            self$results$posthocTable$setNote("phici", NULL)
            self$results$posthocTable$setNote("twolevel", NULL)
            self$results$posthocTable$setNote("norows", NULL)
            panels <- c("assumptionsCheck", "clinicalSummary", "educationalOverview",
                        "residualsGuidance", "residualsAnalysis", "multipleTestingInfo",
                        "detailedComparisons", "reportSentences", "glossaryPanel")
            if (is.null(self$options$counts))
                panels <- c(panels, "weightedDataInfo")
            if (clear_main) {
                self$results$plot$setState(NULL)
                self$results$chisqTable$setRow(rowNo = 1, values = list(
                    stat = "", value = "", df = "", p = ""))
                self$results$chisqTable$setNote("seed", NULL)
                self$results$chisqTable$setNote("continuity", NULL)
                panels <- c(panels, "contingencyTable")
            }
            for (name in panels)
                self$results[[name]]$setContent("<div></div>")
        },

        # Main analysis method - Core implementation
        .run = function() {
            # Reset the notice buffer: without this the same notice is appended once
            # per run cycle and the panel grows a duplicate on every option change.
            private$.noticeList <- list()
            private$.renderNotices()

            # The aggregated-counts panel is visible:(counts) in the .r.yaml, so it is
            # written here, before any early return, whenever a counts variable is
            # set. Explicitly distinguish observed frequency counts from survey weights.
            if (!is.null(self$options$counts)) {
                weight_info <- htmltools::div(
                    style = "padding: 10px; background-color: rgba(33, 181, 248, 0.14); border-left: 4px solid #0277bd; margin: 10px 0; color: inherit;",
                    htmltools::h5(.("Aggregated Frequency Counts"), style = "color: inherit; margin-top: 0;"),
                    htmltools::p(.("The data is being treated as observed integer frequency counts (each row supplies the case count for a category combination). Do not enter survey or sampling weights here: standard chi-square tests require unweighted case counts and are invalid for probability-weighted survey data."))
                )
                self$results$weightedDataInfo$setContent(as.character(weight_info))
            }

            # Initial setup and validation
            if (!private$.handleInitialSetup()) {
                private$.clearComputedResults()
                return()
            }

            # Prepare and validate data
            data_info <- private$.prepareAndValidateData()
            if (is.null(data_info)) {
                private$.clearComputedResults()
                return()  # Error notice already inserted
            }

            # Defense-in-depth option domain backstops (guard callers bypassing init())
            if (!is.numeric(self$options$sig) || length(self$options$sig) != 1L ||
                !is.finite(self$options$sig) || self$options$sig < 0.001 || self$options$sig > 0.1)
                jmvcore::reject(.("Significance level must be a finite number between 0.001 and 0.1."))
            if (!is.character(self$options$posthoc) || length(self$options$posthoc) != 1L ||
                !(self$options$posthoc %in% c("bonferroni", "holm", "fdr", "none")))
                jmvcore::reject(.("Invalid post-hoc adjustment method."))
            if (!is.character(self$options$testSelection) || length(self$options$testSelection) != 1L ||
                !(self$options$testSelection %in% c("auto", "chisquare", "fisher")))
                jmvcore::reject(.("Invalid statistical test selection."))
            if (!is.character(self$options$residualsCriterion) || length(self$options$residualsCriterion) != 1L ||
                !(self$options$residualsCriterion %in% c("bonferroni", "fixed")))
                jmvcore::reject(.("Invalid residual significance criterion."))
            if (!is.numeric(self$options$residualsCutoff) || length(self$options$residualsCutoff) != 1L ||
                !is.finite(self$options$residualsCutoff) || self$options$residualsCutoff < 1.5 || self$options$residualsCutoff > 4.0)
                jmvcore::reject(.("Residual significance cutoff must be a finite number between 1.5 and 4.0."))
            if (!is.numeric(self$options$seed) || length(self$options$seed) != 1L ||
                !is.finite(self$options$seed) || self$options$seed < 1)
                jmvcore::reject(.("Random seed must be a finite integer of at least 1."))

            data <- data_info$data
            rows <- data_info$rows
            cols <- data_info$cols
            counts <- data_info$counts

            # Create contingency table
            contTable <- private$.buildContingencyTable(data, rows, cols, counts, show_warnings = TRUE)
            if (is.null(contTable)) {
                private$.clearComputedResults()
                return()  # Error notice already inserted
            }
            
            # The "Exclude missing values" checkbox is inert: listwise deletion is
            # unconditional (see .buildContingencyTable). Only say so when the user
            # has actually cleared the box, so the notice never appears unprompted.
            if (!isTRUE(self$options$excl))
                private$.addNotice(
                    "WARNING",
                    .("The 'Missing-value exclusion (always applied)' box has no effect"),
                    .("Rows with a missing value on the row, column or counts variable are always excluded before the contingency table is built, whether or not this box is ticked. Counting missing values as a category of their own would add a row or a column to the table and change the degrees of freedom of the chi-square test."))

            # Perform main chi-square test
            chiSqTest <- private$.performChiSquareTest(contTable, rows, cols)
            private$.clearComputedResults(clear_main = FALSE)
            # library-audit 2026-09-16 ClinicoPathDescriptives [LOW]: the heatmap draws these r x c adjusted
            #   standardized residuals and one critical value - the numbers the residuals table uses - so a
            #   redraw rebuilds no table, runs no test and reads no dataset (requiresData: false).
            # Warn whenever residuals table OR residual plot ignores a custom cutoff
            if ((isTRUE(self$options$showResiduals) || isTRUE(self$options$plot)) &&
                !identical(self$options$residualsCriterion, "fixed") &&
                !isTRUE(all.equal(self$options$residualsCutoff, 2.0))) {
                bonf_crit <- private$.calculateResidualsCriticalValue(contTable, self$options$sig, NULL)
                private$.addNotice(
                    "WARNING",
                    .("The residual cutoff box is not in use"),
                    sprintf(
                        .("'Residual significance criterion' is set to the Bonferroni-corrected z, so cells are flagged at \u00b1%.3f and the 'Residual significance cutoff' value of %.2f is ignored. Set the criterion to 'Fixed cutoff' to use the value in the box."),
                        bonf_crit, self$options$residualsCutoff))
            }

            if (isTRUE(self$options$plot)) {
                cutoff_value <- if (identical(self$options$residualsCriterion, "fixed"))
                    self$options$residualsCutoff else NULL
                self$results$plot$setState(list(
                    stdres = unclass(chiSqTest$stdres),
                    critical = private$.calculateResidualsCriticalValue(contTable, self$options$sig, cutoff_value)))
            }
            # With a forced Fisher omnibus the chi-square approximation warnings below
            # would call the p-value in the table unreliable and tell the user to select
            # the test that is already in use.
            pearson_omnibus <- identical(chiSqTest$omnibus_method, "chisq")

            pairwise_results <- NULL
            need_pairwise <- self$options$posthoc != "none"
            if (need_pairwise && chiSqTest$omnibus_p < self$options$sig)
                pairwise_results <- private$.robustPairwiseTests(
                    contTable, self$options$posthoc, self$options$testSelection,
                    row_var_name = rows, col_var_name = cols)

            # Validate assumptions and show warnings
            assumptions <- private$.validateAssumptions(contTable, chiSqTest)
            if (self$options$showAssumptionsCheck) {
                private$.displayAssumptionsCheck(assumptions, chiSqTest)
            }

            # Emit assumption notices once in the notices panel (no duplicate HTML banner in todo)
            # Small sample size warning
            if (pearson_omnibus && assumptions$total_n < 20) {
                # What happened to the PAIRWISE comparisons is read off the results
                # that were actually produced, not assumed. Fisher is used only when
                # post-hoc testing is enabled, the omnibus test is significant, and
                # the test selection is Fisher or auto-with-low-expected-counts; the
                # old wording promised it unconditionally.
                fisher_pairwise <- length(pairwise_results) > 0 &&
                    any(vapply(pairwise_results,
                               function(x) !identical(x$test_used, "chisq"), logical(1)))
                pairwise_note <- if (fisher_pairwise)
                    .("Fisher's exact test was used for the pairwise comparisons whose expected counts fell below 5.")
                else if (length(pairwise_results) > 0)
                    .("The pairwise comparisons below were computed with the chi-square test and rest on the same approximation.")
                else
                    .("No pairwise comparisons were performed for this table.")
                private$.addNotice(
                    "STRONG_WARNING",
                    .("Sample too small for the chi-square approximation"),
                    paste(sprintf(
                        .("Only %s observations remain in the table. The chi-square statistic relies on a large-sample approximation, so the p-value reported above is unreliable at this size. For the overall table, an exact test or a larger sample is needed before the p-value can be read at face value."),
                        private$.fmtCount(assumptions$total_n)), pairwise_note))
            }

            # Low expected counts warning (include < 1 count whenever both Cochran rules fail)
            if (pearson_omnibus && assumptions$prop_low_5 > 0.2) {
                notice_body <- if (assumptions$low_expected_1 > 0) {
                    sprintf(
                        .("%d of %d cells (%.0f%%) have an expected count below 5, above the usual 20%% limit, and %d cell(s) are below 1. The chi-square approximation breaks down in that situation, so the overall p-value above is not dependable. Set 'Statistical test selection' to 'Always Fisher's exact' to replace it with an exact p-value that does not rely on the approximation, or merge categories that are sparse for substantive reasons. Turn on the Assumptions check panel for the per-cell detail."),
                        assumptions$low_expected_5, length(chiSqTest$expected), assumptions$prop_low_5 * 100, assumptions$low_expected_1)
                } else {
                    sprintf(
                        .("%d of %d cells (%.0f%%) have an expected count below 5, above the usual 20%% limit. The chi-square approximation breaks down in that situation, so the overall p-value above is not dependable. Set 'Statistical test selection' to 'Always Fisher's exact' to replace it with an exact p-value that does not rely on the approximation, or merge categories that are sparse for substantive reasons. Turn on the Assumptions check panel for the per-cell detail."),
                        assumptions$low_expected_5, length(chiSqTest$expected), assumptions$prop_low_5 * 100)
                }
                private$.addNotice(
                    "STRONG_WARNING",
                    .("Expected counts are too low for the chi-square approximation"),
                    notice_body)
            }

            # A single cell with an expected count below 1 invalidates the
            # approximation on its own, even when fewer than 20% of cells are below 5
            # (a large table with one sparse category). The block above does not fire
            # then, and the Assumptions check panel that does report it is opt-in.
            if (pearson_omnibus && assumptions$low_expected_1 > 0 && assumptions$prop_low_5 <= 0.2) {
                private$.addNotice(
                    "STRONG_WARNING",
                    .("At least one expected count is below 1"),
                    sprintf(
                        .("%d of %d cells have an expected count below 1. The chi-square approximation is not valid for that table even though most cells are adequate, so the overall p-value above is not dependable. Use Fisher's exact test, or merge the sparse category if there is a substantive reason to, and see the Assumptions check panel for the per-cell detail."),
                        assumptions$low_expected_1, length(chiSqTest$expected)))
            }

            # Mild case: some cells below 5, but within Cochran's 20% limit and none
            # below 1. chisq.test()'s own warning is muffled by .chisqQuiet() and the
            # Assumptions panel that counts the cells is opt-in, so without this the
            # omnibus p-value carried no default-visible caveat at all. The severity
            # ladder in .validateAssumptions() is untouched: this is a plain WARNING
            # and never fires when either STRONG_WARNING above has.
            if (pearson_omnibus && assumptions$low_expected_5 > 0 && assumptions$prop_low_5 <= 0.2 &&
                assumptions$low_expected_1 == 0)
                private$.addNotice(
                    "WARNING",
                    .("Some expected counts are below 5"),
                    .fmt(.("{k} of {m} cells ({pct}%) have an expected count below 5. That is within the usual 20% limit and no cell is below 1, so the chi-square approximation is generally acceptable, but the overall p-value above is less precise than it would be with larger expected counts. Turn on the Assumptions check panel for the per-cell detail, or use Fisher's exact test if the sparse cells matter to the conclusion."),
                         k = assumptions$low_expected_5, m = length(chiSqTest$expected),
                         pct = sprintf("%.0f", assumptions$prop_low_5 * 100)))

            # Fisher replaces the omnibus p-value only; the residuals and Cramer's V are
            # still chi-square quantities, so sparse cells still qualify them.
            if (!pearson_omnibus && assumptions$low_expected_5 > 0)
                private$.addNotice(
                    "INFO",
                    .("The overall p-value is from Fisher's exact test"),
                    .fmt(.("{k} of {m} cells have an expected count below 5. The overall p-value is from Fisher's exact test, so the large-sample limits of the chi-square approximation do not apply to it. The standardized residuals and Cram\u00E9r's V still come from the chi-square statistic and are approximate for a table this sparse."),
                         k = assumptions$low_expected_5, m = length(chiSqTest$expected)))

            # Show educational overview if requested
            if (self$options$showEducational) {
                overview_panel <- private$.createEducationalPanel("overview")
                self$results$educationalOverview$setContent(as.character(overview_panel))
            }
            
            # Handle residuals analysis (residuals are computed inside the handler)
            if (self$options$showResiduals) {
                private$.handleResidualsAnalysis(chiSqTest, contTable, rows, cols)
            }
            
            # Generate and display clinical summary (reuses shared pairwise_results)
            if (self$options$showClinicalSummary) {
                clinical_summary <- private$.generateClinicalSummary(chiSqTest, contTable, pairwise_results, rows, cols)
                private$.displayClinicalSummary(clinical_summary)
            }
            
            # Handle post-hoc testing (reuses shared pairwise_results)
            private$.handlePostHocTesting(chiSqTest, contTable, rows, cols, pairwise_results)
            
            # Detailed comparison tables are handled within post-hoc testing
            # No separate call needed as it's integrated into .handlePostHocTesting()
            
            # Generate report-ready sentences if requested
            if (self$options$copyReadySentences) {
                clinical_summary <- private$.generateClinicalSummary(chiSqTest, contTable, pairwise_results, rows, cols)
                sentences <- private$.generateReportSentences(chiSqTest, contTable, clinical_summary, assumptions, pairwise_results)
                private$.displayReportSentences(sentences)
            }
            
            # Show statistical glossary if requested
            if (self$options$showGlossary) {
                glossary <- private$.createGlossaryPanel()
                self$results$glossaryPanel$setContent(glossary)
            }
            
            # Export results if requested (reuses shared pairwise_results)
            if (self$options$exportResults) {
                private$.generateExportTable(chiSqTest, contTable, pairwise_results)
            }

            # One-line methodology summary, added last so it sits below any warning.
            # %g for n, not %d: a weighted table can sum to a non-integer.
            n_pairs <- length(pairwise_results)
            pairwise_text <- if (self$options$posthoc == "none")
                .("no pairwise comparisons (post-hoc method set to None)")
            else if (chiSqTest$omnibus_p >= self$options$sig)
                .("no pairwise comparisons (overall test not significant)")
            else if (n_pairs == 0)
                .("no pairwise sub-comparisons for this table shape")
            else
                sprintf(.("%d pairwise comparisons with %s adjustment, %d significant"),
                        n_pairs, private$.posthocMethodLabel(),
                        sum(vapply(pairwise_results,
                                   function(x) x$actual_pvalue_adjusted < self$options$sig, logical(1))))
            mc_B_summary <- if (!is.null(chiSqTest$omnibus_B) && is.finite(chiSqTest$omnibus_B)) {
                as.integer(chiSqTest$omnibus_B)
            } else {
                2000L
            }
            summary_body <- if (identical(chiSqTest$omnibus_method, "fisher")) {
                sprintf(
                    .("%g observations in a %d x %d table; Fisher's exact test, p %s at alpha = %g; %s. Assumes independent observations and unordered categories."),
                    sum(contTable), nrow(contTable), ncol(contTable),
                    private$.fmtPval(chiSqTest$omnibus_p, self$options$sig),
                    self$options$sig, pairwise_text)
            } else if (identical(chiSqTest$omnibus_method, "fisher_mc")) {
                sprintf(
                    .("%g observations in a %d x %d table; Fisher's exact test (Monte Carlo, B = %s), p %s at alpha = %g; %s. Assumes independent observations and unordered categories."),
                    sum(contTable), nrow(contTable), ncol(contTable), private$.fmtBigInt(mc_B_summary),
                    private$.fmtPval(chiSqTest$omnibus_p, self$options$sig),
                    self$options$sig, pairwise_text)
            } else {
                sprintf(
                    .("%g observations in a %d x %d table; Pearson chi-square without continuity correction, p %s at alpha = %g; %s. Assumes independent observations and unordered categories."),
                    sum(contTable), nrow(contTable), ncol(contTable),
                    private$.fmtPval(chiSqTest$omnibus_p, self$options$sig),
                    self$options$sig, pairwise_text)
            }
            private$.addNotice("INFO", .("Analysis summary"), summary_body)
        },
        
        # Display clinical summary
        .displayClinicalSummary = function(clinical_summary) {
            summary_style <- if (clinical_summary$significant) {
                "padding: 15px; background-color: rgba(33, 159, 33, 0.1); color: inherit; border-left: 4px solid #4caf50; margin: 10px 0;"
            } else {
                "padding: 15px; background-color: rgba(255, 169, 33, 0.14); color: inherit; border-left: 4px solid #ff9800; margin: 10px 0;"
            }
            
            summary_content <- htmltools::div(
                style = summary_style,
                htmltools::h4(.("Clinical Summary"), style = "margin-top: 0; color: inherit;"),
                htmltools::p(clinical_summary$summary_text),
                htmltools::div(
                    style = "margin-top: 10px; font-size: 12px; color: inherit; opacity: 0.75;",
                    htmltools::strong(sprintf(
                        .("Effect size interpretation: The effect size is %s (Cram\u00e9r's V = %.3f) based on Cohen's (1988) benchmarks."),
                        clinical_summary$effect_interpretation,
                        clinical_summary$effect_size
                    ))
                )
            )
            
            self$results$clinicalSummary$setContent(as.character(summary_content))
        },
        
        # Display assumptions check results
        .displayAssumptionsCheck = function(assumptions, chiSqTest) {
            # Translucent tints, not opaque pastels: each composites over white to
            # exactly the old colour in the light theme, and tints instead of
            # replacing the background in the dark theme, where an opaque pastel with
            # no foreground colour left this whole panel light-on-light.
            warning_colors <- list(
                none = "rgba(33, 162, 64, 0.19)",
                mild = "rgba(255, 202, 33, 0.23)",
                moderate = "rgba(255, 202, 33, 0.4)",
                severe = "rgba(216, 33, 50, 0.18)"
            )

            border_colors <- list(
                none = "#c3e6cb",
                mild = "#ffeaa7",
                moderate = "#fdcb6e",
                severe = "#dc3545"
            )
            
            style <- sprintf(
                "padding: 15px; background-color: %s; color: inherit; border-left: 4px solid %s; margin: 10px 0;",
                warning_colors[[assumptions$warning_level]],
                border_colors[[assumptions$warning_level]]
            )
            
            title_text <- if (assumptions$warning_level == "none") {
                .("Assumptions check: All conditions met")
            } else {
                .("Assumptions check: Review required")
            }
            
            assumptions_content <- htmltools::div(
                style = style,
                htmltools::h4(title_text, style = "margin-top: 0;"),
                if (length(assumptions$warning_msg) > 0) {
                    htmltools::div(
                        htmltools::div(htmltools::strong(.("Issues identified:")), style = "margin-bottom: 5px;"),
                        htmltools::tags$ul(
                            style = "margin-top: 0;",
                            lapply(assumptions$warning_msg, function(msg) htmltools::tags$li(msg))
                        )
                    )
                },
                if (length(assumptions$recommendation) > 0) {
                    htmltools::div(
                        htmltools::div(htmltools::strong(.("Recommendations:")), style = "margin-bottom: 5px;"),
                        htmltools::tags$ul(
                            style = "margin-top: 0;",
                            lapply(assumptions$recommendation, function(rec) htmltools::tags$li(rec))
                        )
                    )
                },
                htmltools::div(
                    style = "margin-top: 10px; font-size: 12px;",
                    sprintf(.("Sample size: %s | Expected counts < 5: %d/%d cells | Expected counts < 1: %d cells"),
                           private$.fmtCount(assumptions$total_n), assumptions$low_expected_5, length(chiSqTest$expected), assumptions$low_expected_1)
                ),
                htmltools::div(
                    style = "margin-top: 6px; font-size: 12px; opacity: 0.85;",
                    .("Design prerequisite (not verifiable from counts): Observations must be independent (one observation per independent subject; avoid repeated slides, cores, or paired measures per patient). Categories are treated as unordered; consider a trend test for ordered variables.")
                )
            )
            
            self$results$assumptionsCheck$setContent(as.character(assumptions_content))
        },

        # Display report sentences
        .displayReportSentences = function(sentences) {
            sentences_content <- htmltools::div(
                style = "padding: 15px; background-color: rgba(153, 33, 170, 0.12); border-left: 4px solid #9c27b0; margin: 10px 0; color: inherit;",
                htmltools::h4(.("Report-Ready Sentences"), style = "color: inherit; margin-top: 0;"),

                htmltools::div(
                    htmltools::h5(.("Methods:")),
                    htmltools::div(
                        style = "background: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 4px; margin: 5px 0; border: 1px solid #ddd;",
                        htmltools::p(sentences$methods)
                    )
                ),

                htmltools::div(
                    htmltools::h5(.("Results:")),
                    htmltools::div(
                        style = "background: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 4px; margin: 5px 0; border: 1px solid #ddd;",
                        htmltools::p(sentences$results)
                    )
                ),

                htmltools::div(
                    htmltools::h5(.("Conclusion:")),
                    htmltools::div(
                        style = "background: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 4px; margin: 5px 0; border: 1px solid #ddd;",
                        htmltools::p(sentences$conclusion)
                    )
                )
            )

            self$results$reportSentences$setContent(as.character(sentences_content))
        },

        .plot = function(image, ggtheme, theme, ...) {
            # Only draw if requested
            if (!self$options$plot)
                return(FALSE)

            # Sanity checks
            rows   <- self$options$rows
            cols   <- self$options$cols
            if (is.null(rows) || is.null(cols))
                return(FALSE)

            # Residuals and critical value from .run() (image$state).
            plotState <- image$state
            if (is.null(plotState) || is.null(plotState$stdres))
                return(FALSE)

            # $stdres (adjusted standardized residuals), NOT $residuals (Pearson).
            # The residuals table, the export table and the "|residual| > 2" rule of
            # thumb in the guidance panel all refer to the adjusted version, which is
            # always the larger of the two: plotting Pearson residuals printed a
            # different number in the same cell of the same table, and made cells the
            # table flagged as significant look unremarkable in the heatmap.
            resids <- plotState$stdres

            # Same critical value the table uses, so the two panels flag the same cells
            critical <- plotState$critical

            # Melt into a data.frame
            df <- as.data.frame(as.table(resids), responseName = "residual")
            names(df) <- c("Row", "Col", "Residual")
            df$Row <- factor(df$Row, levels = rev(rownames(resids)))
            df$Col <- factor(df$Col, levels = colnames(resids))
            is_sig_tile <- !is.na(df$Residual) & abs(df$Residual) > critical
            # Use 3 decimals on any boundary tile whose 2-decimal rounded value would
            # visually contradict the 3-decimal critical value printed in the subtitle
            # (flagged cell rounding <= cutoff, or unflagged cell rounding > cutoff).
            need_3dp <- !is.na(df$Residual) & (
                (is_sig_tile & round(abs(df$Residual), 2) <= round(critical, 3)) |
                (!is_sig_tile & round(abs(df$Residual), 2) > round(critical, 3))
            )
            num_lab <- ifelse(need_3dp, sprintf("%.3f", df$Residual), as.character(round(df$Residual, 2)))
            df$Label <- paste0(num_lab, ifelse(is_sig_tile, "*", ""))
            # scale_fill_gradient2() below is given no limits, so it rescales to the
            # data: rescale_mid() maps a residual r to 0.5 + r / (2 * max|residual|).
            # The label colour therefore has to key off that RELATIVE position. Keyed
            # to a constant 3, a table whose largest residual was 8 painted a cell of
            # 3.1 - which lands at 0.69, a pale pink - in white and made it
            # unreadable, and a table whose range never reached 3 printed dark text
            # on the darkest tiles.
            fill_extent <- suppressWarnings(max(abs(df$Residual), na.rm = TRUE))
            if (!is.finite(fill_extent) || fill_extent <= 0) fill_extent <- Inf
            df$OnDarkFill <- !is.na(df$Residual) & abs(df$Residual) > 0.8 * fill_extent

            # ColorBrewer RdBu endpoints rather than pure "blue"/"red": the same
            # diverging reading, but distinguishable under deuteranopia.
            low_color <- "#2166ac"
            high_color <- "#b2182b"

            # Build ggplot
            # ggtheme is added BEFORE the two scales, not after. jamovi's ggtheme is a
            # LIST that carries its own default DISCRETE colour and fill scales, so
            # appending it last replaced scale_fill_gradient2() with a discrete scale
            # and the render died with "Continuous value supplied to a discrete
            # scale" - the residual heatmap never drew at all.
            p <- suppressMessages(
                ggplot2::ggplot(df, ggplot2::aes(x = .data[["Col"]], y = .data[["Row"]], fill = .data[["Residual"]])) +
                    ggplot2::geom_tile(color = "grey80") +
                    ggplot2::geom_text(ggplot2::aes(label = .data[["Label"]], colour = .data[["OnDarkFill"]]), size = 3) +
                    ggtheme +
                    ggplot2::scale_colour_manual(
                        values = c(`FALSE` = "grey10", `TRUE` = "white"),
                        guide  = "none"
                    ) +
                    ggplot2::scale_fill_gradient2(
                        low    = low_color,
                        mid    = "#f7f7f7",
                        high   = high_color,
                        midpoint = 0,
                        name     = .("Adj. std. residual"),
                        guide    = ggplot2::guide_colorbar()
                    ) +
                    ggplot2::labs(
                        title = sprintf(.("Adjusted Standardized Residuals: %s vs %s"), rows, cols),
                        subtitle = sprintf(.("* marks cells with |residual| > %.3f"), critical),
                        x     = cols,
                        y     = rows
                    ) +
                    ggplot2::theme(
                        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                        panel.grid  = ggplot2::element_blank(),
                        plot.title  = ggplot2::element_text(hjust = 0.5),
                        plot.subtitle = ggplot2::element_text(hjust = 0.5)
                    )
            )

            # Print to jamovi's graphics device
            print(p)
            TRUE
        }
    ) # End of private list
)
