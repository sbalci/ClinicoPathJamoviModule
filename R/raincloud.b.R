#' @title Raincloud Plot for Distribution Visualization
#' @return Raincloud plot using ggdist for comprehensive distribution analysis
#'
#' @importFrom R6 R6Class
#' @importFrom jmvcore .
#' @importFrom magrittr %>%
#' @importFrom ggplot2 ggplot aes geom_boxplot coord_flip labs theme_minimal theme_classic
#' @importFrom ggplot2 scale_fill_manual scale_color_manual theme element_text facet_wrap
#' @importFrom ggplot2 theme_bw scale_fill_viridis_d scale_color_viridis_d
#' @importFrom ggdist stat_halfeye stat_dots
#' @importFrom dplyr group_by summarise mutate n
#' @importFrom RColorBrewer brewer.pal
#' @importFrom scales alpha
#' @importFrom stringr str_to_title
#' @importFrom htmltools HTML
#' @importFrom moments skewness kurtosis
#' @importFrom viridis viridis
raincloudClass <- if (requireNamespace("jmvcore")) R6::R6Class("raincloudClass",
    inherit = raincloudBase,
    private = list(

        .init = function() {
            # Input validation for numeric parameters
            if (!is.null(self$options$alpha_violin)) {
                if (self$options$alpha_violin < 0 || self$options$alpha_violin > 1) {
                    jmvcore::reject(.("Violin transparency must be between 0 and 1"), code = "")
                }
            }
            
            if (!is.null(self$options$alpha_dots)) {
                if (self$options$alpha_dots < 0 || self$options$alpha_dots > 1) {
                    jmvcore::reject(.("Dots transparency must be between 0 and 1"), code = "")
                }
            }
            
            if (!is.null(self$options$violin_width)) {
                if (self$options$violin_width < 0.1 || self$options$violin_width > 2) {
                    jmvcore::reject(.("Violin width must be between 0.1 and 2"), code = "")
                }
            }
            
            if (!is.null(self$options$box_width)) {
                if (self$options$box_width < 0.05 || self$options$box_width > 1) {
                    jmvcore::reject(.("Box plot width must be between 0.05 and 1"), code = "")
                }
            }
            
            if (!is.null(self$options$dots_size)) {
                if (self$options$dots_size < 0.1 || self$options$dots_size > 5) {
                    jmvcore::reject(.("Dots size must be between 0.1 and 5"), code = "")
                }
            }

            private$.initNativeTables()
        },

        # library-audit 2026-12-05 jjstatsplot [HIGH] DONE: scaffold fixed single-row comparison table in .init()
        .initNativeTables = function() {
            comp_tbl <- self$results$comparison
            if (!is.null(comp_tbl) && inherits(comp_tbl, "Table") && comp_tbl$rowCount == 0L) {
                comp_tbl$addRow(rowKey = "test", values = list(
                    method = "",
                    statistic = "",
                    df1 = "",
                    df2 = "",
                    p = "",
                    effect_size = ""
                ))
            }
        },

        .clearTable = function(table) {
            if (is.null(table)) return(invisible(NULL))
            if (exists(".deleteTableRows", mode = "function")) {
                .deleteTableRows(table)
            } else if (!is.null(table$deleteRows)) {
                table$deleteRows()
                if (length(table$names) > 0L)
                    table$.__enclos_env__$private$.rowNames <- character()
            }
            invisible(table)
        },

        .safeNum = function(x) {
            if (is.null(x) || length(x) == 0L) return(NA_real_)
            v <- suppressWarnings(as.numeric(unname(x[1L])))
            if (!is.finite(v)) NA_real_ else v
        },

        # library-audit 2026-12-05 jjstatsplot [HIGH] follow-up (2026-12-06): a number for a Table
        #   cell. An untestable statistic becomes "" (blank; $asDF reads it as NA): jamovi prints a
        #   double NA as "NaN" (protobuf d: nan). Keep .safeNum() for arithmetic and checks.
        .cellNum = function(x) {
            v <- private$.safeNum(x)
            if (is.na(v)) "" else v
        },

        .safeCellText = function(x) {
            gsub("<(?=[A-Za-z/!?])", "< ", as.character(x), perl = TRUE)
        },

        .setComparisonNotice = function(name, msg, type = jmvcore::NoticeType$WARNING) {
            if (is.null(self$results) || is.null(self$results$insert)) return(invisible(NULL))
            clean_msg <- .noticeText(msg)  # shared sink: strips markup, breaks "<LOD" (module audit 2026-12-07)
            existing <- self$results$items[[name]]
            if (!is.null(existing) && inherits(existing, "Notice")) {
                existing$set(type, clean_msg)
                existing$setVisible(TRUE)
                return(invisible(NULL))
            }
            notice <- jmvcore::Notice$new(options = self$options, name = name, type = type)
            notice$setContent(clean_msg)
            self$results$insert(1L, notice)
            invisible(NULL)
        },

        .clearComparisonNotices = function() {
            if (is.null(self$results) || is.null(self$results$items)) return(invisible(NULL))
            for (nm in c(".comparisonNotice", ".varianceNotice")) {
                existing <- self$results$items[[nm]]
                if (!is.null(existing) && inherits(existing, "Notice")) {
                    existing$setVisible(FALSE)
                }
            }
            invisible(NULL)
        },

        .sourcifyOption = function(option) {
            declared <- setdiff(names(formals(self$options$initialize)), "...")
            if (!option$name %in% declared) return("")
            value <- option$value
            if (is.list(value)) return("")
            if (is.character(value)) {
                if (length(value) != 1L || is.na(value) || identical(value, option$default))
                    return("")
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            super$.sourcifyOption(option)
        },

        .escapeVar = function(var_name) {
            # Safely escape variable names for FORMULA strings only (not data[[ ]] keys).
            # jmvcore::composeTerm() backtick-quotes AND escapes any embedded backtick,
            # so pathological column names cannot corrupt the formula string.
            if (is.null(var_name) || var_name == "") return(NULL)
            jmvcore::composeTerm(var_name)
        },

        .prepare_data = function() {
            dataset <- self$data
            dep_var <- self$options$dep_var
            group_var <- self$options$group_var
            facet_var <- self$options$facet_var
            color_var <- self$options$color_var

            # Keep categorical role conversion from overwriting the numeric outcome.
            if (!is.null(dep_var) && dep_var %in% c(group_var, facet_var, color_var)) {
                jmvcore::reject(
                    .("The dependent variable cannot be the grouping, facet, or color variable."))
            }

            stat_vars <- unique(c(dep_var, group_var))
            required_vars <- stat_vars
            has_facet <- !is.null(facet_var) && facet_var != ""
            has_color <- !is.null(color_var) && color_var != ""
            if (has_facet) {
                required_vars <- c(required_vars, facet_var)
            }
            if (has_color) {
                required_vars <- c(required_vars, color_var)
            }
            # A variable used in two roles (e.g. facet_var == group_var) must not
            # be selected twice: dataset[c("g","g")] silently yields a duplicate
            # column renamed "g.1", and the missing-value listing below then
            # reports the same variable twice.
            required_vars <- unique(required_vars)

            # Strip explicit NA factor levels (e.g. from addNA() or factor(..., exclude = NULL))
            # so missing values are genuinely NA for complete.cases() and missing counts
            # rather than being analysed as a real category named "NA".
            raw_subset <- dataset[required_vars]
            for (v in required_vars) {
                raw_subset[[v]] <- .jjNormalizeFactorNA(raw_subset[[v]])
            }

            # Decode jamovi's stored numeric values before row subsetting can drop
            # the factor metadata. Ordinary R factors can still use numeric labels.
            dep_values <- jmvcore::toNumeric(raw_subset[[dep_var]])
            if (!is.numeric(dep_values)) {
                if (is.factor(dep_values)) dep_values <- as.character(dep_values)
                dep_values <- suppressWarnings(as.numeric(dep_values))
            }

            # Keep statistical tables on complete cases of (dep_var, group_var) so
            # missing values in optional visual facet_var/color_var do not silently
            # alter unstratified statistics or group comparisons.
            row_id <- ".row_id"
            while (row_id %in% required_vars) row_id <- paste0(row_id, "_")
            raw_subset[[row_id]] <- seq_len(nrow(raw_subset))
            stats_cc <- complete.cases(raw_subset[stat_vars])
            stats_data <- raw_subset[stats_cc, c(stat_vars, row_id), drop = FALSE]
            n_missing_rows <- nrow(dataset) - nrow(stats_data)

            if (nrow(stats_data) == 0) {
                jmvcore::reject(.("Error: No complete cases found for the selected variables."))
            }

            stats_data[[dep_var]] <- dep_values[stats_cc]

            # complete.cases() follows is.na(), which is TRUE for NaN but FALSE
            # for Inf, so an infinite value survives the filter above and then
            # destroys every mean, SD and axis range downstream. The coercion may
            # also have just produced fresh NAs from unparseable text.
            n_before_finite <- nrow(stats_data)
            stats_data <- stats_data[is.finite(stats_data[[dep_var]]), , drop = FALSE]
            n_nonfinite <- n_before_finite - nrow(stats_data)
            if (nrow(stats_data) == 0)
                jmvcore::reject(.("No usable numeric values remain in the dependent variable after removing missing and non-finite entries."))

            stats_data[[group_var]] <- droplevels(as.factor(stats_data[[group_var]]))

            # Flag outliers on stats_data using the active outlier_method and carry
            # those exact row-level flags into plot_data so plotted outlier points
            # always agree with the Outlier Analysis table even when facet_var/color_var
            # omit some rows.
            stats_outlier_ids <- integer(0)
            if (isTRUE(self$options$show_outliers)) {
                outlier_method <- tryCatch(self$options$outlier_method, error = function(...) "iqr")
                if (is.null(outlier_method)) outlier_method <- "iqr"
                for (grp in levels(stats_data[[group_var]])) {
                    idx <- which(stats_data[[group_var]] == grp)
                    flags <- private$.detect_outliers(stats_data[[dep_var]][idx], outlier_method)
                    if (!is.null(flags)) {
                        stats_outlier_ids <- c(stats_outlier_ids, stats_data[[row_id]][idx[which(flags)]])
                    }
                }
            }

            # Build plot_data (also filtering on optional facet_var / color_var)
            plot_cc <- complete.cases(raw_subset[required_vars])
            plot_data <- raw_subset[plot_cc, c(required_vars, row_id), drop = FALSE]
            plot_data[[dep_var]] <- dep_values[plot_cc]
            plot_data <- plot_data[is.finite(plot_data[[dep_var]]), , drop = FALSE]
            if (nrow(plot_data) == 0)
                jmvcore::reject(.("Error: No complete cases found for the selected variables."))

            plot_data[[group_var]] <- droplevels(as.factor(plot_data[[group_var]]))
            if (has_facet) {
                plot_data[[facet_var]] <- droplevels(as.factor(plot_data[[facet_var]]))
            }
            if (has_color && color_var != group_var) {
                plot_data[[color_var]] <- droplevels(as.factor(plot_data[[color_var]]))
            }

            if (isTRUE(self$options$show_outliers)) {
                outlier_col <- ".is_outlier"
                while (outlier_col %in% required_vars) outlier_col <- paste0(outlier_col, "_")
                plot_data[[outlier_col]] <- plot_data[[row_id]] %in% stats_outlier_ids
            }
            stats_data[[row_id]] <- NULL
            plot_data[[row_id]] <- NULL

            list(
                stats_data = stats_data,
                plot_data = plot_data,
                raw_subset = raw_subset,
                required_vars = required_vars,
                n_missing_rows = n_missing_rows,
                n_nonfinite = n_nonfinite,
                has_facet = has_facet,
                has_color = has_color
            )
        },

        # Both guidance and rendering describe the plotted complete-case cohort.
        .logScaleAllowed = function(data, dep_var) {
            isTRUE(self$options$log_transform) && nrow(data) > 0L &&
                all(is.finite(data[[dep_var]]) & data[[dep_var]] > 0)
        },

        .run = function() {
            # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
            #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
            configured <- !is.null(self$options$dep_var) && !is.null(self$options$group_var)
            if (configured) {
                # Validate dataset
                if (nrow(self$data) == 0) {
                    jmvcore::reject(.("Error: The provided dataset contains no complete rows. Please check your data and try again."))
                }

                prep <- private$.prepare_data()
            }

            # Native notices persist across option changes, including when the
            # comparison is disabled and its generator does not run.
            private$.clearComparisonNotices()

            self$results$plot$setState(NULL)
            for (name in c("statistics", "normality", "pairwise"))
                private$.clearTable(self$results[[name]])
            for (name in c("outliers", "comparisonReport", "interpretation"))
                self$results[[name]]$setContent("<div></div>")
            for (key in c("variance", "auto", "independence", "adjust_info"))
                self$results$comparison$setNote(key, NULL, init = FALSE)
            self$results$statistics$setNote("definitions", NULL, init = FALSE)
            self$results$normality$setNote("shapiro", NULL, init = FALSE)
            self$results$pairwise$setNote("adjust", NULL, init = FALSE)
            if ("test" %in% self$results$comparison$rowKeys)
                self$results$comparison$setRow(rowKey = "test", values = list(
                    method = "", statistic = "", df1 = "", df2 = "", p = "", effect_size = ""))

            if (!configured) {
                private$.clearTable(self$results$comparison)

                intro_msg <- paste0(
                    "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; margin: 20px 0; color: inherit;'>",
                    "<h3 style='color: #1976d2; margin-top: 0;'> ", .("Welcome to Raincloud Plot Visualization!"), "</h3>",
                    "<p>", .("Comprehensive distribution analysis using ggdist raincloud plots."), "</p>",
                    "<p>", .("Based on R-Bloggers tutorial: 'Make a Raincloud Plot to Visualize Distribution in ggplot2'"), "</p>",
                    "<h4 style='color: #1976d2;'>", .("Required Variables:"), "</h4>",
                    "<ol>",
                    "<li><strong>", .("Dependent Variable:"), "</strong> ", .("Continuous variable for distribution analysis"), "</li>",
                    "<li><strong>", .("Grouping Variable:"), "</strong> ", .("Categorical variable for group comparisons"), "</li>",
                    "</ol>",
                    "<h4 style='color: #1976d2;'>", .("What Raincloud Plots Show:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Half-Violin Plot:"), "</strong> ", .("Probability density distribution shape"), "</li>",
                    "<li><strong>", .("Box Plot:"), "</strong> ", .("Median and quartiles; with 'Highlight outliers' on, outliers are marked as open circles"), "</li>",
                    "<li><strong>", .("Data Points:"), "</strong> ", .("Individual observations as dots"), "</li>",
                    "<li><strong>", .("Distribution Patterns:"), "</strong> ", .("Multimodality, skewness, spread"), "</li>",
                    "</ul>",
                    "<p>", .("With three or more groups and 'Group comparison test' on, choosing a method under 'Pairwise comparisons (p-value adjustment)' adds a table of pairwise comparisons; None turns it off."), "</p>",
                    "<h4 style='color: #1976d2;'>", .("Perfect For:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Clinical Research:"), "</strong> ", .("Compare patient groups and biomarker distributions"), "</li>",
                    "<li><strong>", .("Data Exploration:"), "</strong> ", .("Reveal patterns hidden in traditional box plots"), "</li>",
                    "<li><strong>", .("Quality Control:"), "</strong> ", .("Identify outliers and distribution anomalies"), "</li>",
                    "<li><strong>", .("Publications:"), "</strong> ", .("Comprehensive, publication-ready visualizations"), "</li>",
                    "</ul>",
                    "<p style='font-size: 12px; color: #555; margin-top: 20px;'>",
                    "<em>", .("Raincloud plots combine three visualization techniques for complete distribution understanding"), "</em>",
                    "</p></div>"
                )

                self$results$todo$setContent(intro_msg)
                return()
            } else {
                self$results$todo$setContent("")
            }

            # Get data and variables
            dataset <- self$data
            dep_var <- self$options$dep_var
            group_var <- self$options$group_var
            facet_var <- self$options$facet_var
            color_var <- self$options$color_var

            stats_data <- prep$stats_data
            plot_data <- prep$plot_data
            raw_subset <- prep$raw_subset
            required_vars <- prep$required_vars
            n_missing_rows <- prep$n_missing_rows
            n_nonfinite <- prep$n_nonfinite
            has_facet <- prep$has_facet
            has_color <- prep$has_color

            analysis_data <- stats_data

            # Summary info for users
            group_counts <- table(analysis_data[[group_var]])
            min_group <- min(group_counts)
            max_group <- max(group_counts)
            imbalance_note <- if (max_group / min_group > 5)
                paste0(" <span style='color:#d9534f'>", .("(unbalanced groups; interpret comparisons cautiously)"), "</span>")
            else ""

            missing_counts <- sapply(required_vars, function(v) sum(is.na(raw_subset[[v]])))
            missing_msg <- paste0(
                "<ul style='margin:6px 0;'>",
                paste0("<li>", htmltools::htmlEscape(required_vars), ": ", missing_counts, " ", .("missing"), "</li>", collapse = ""),
                "</ul>"
            )
            # Guard against a near-continuous grouping variable (permitted: numeric)
            # that coerces to hundreds of factor levels/palette colors.
            high_cardinality_note <- if (length(group_counts) > 20)
                paste0(" <span style='color:#d9534f'>",
                       .fmt(.("(the grouping variable has {n} levels; a near-continuous grouping variable yields an unreadable plot and unreliable tests - consider a categorical grouping variable)"),
                            n = length(group_counts)),
                       "</span>")
            else ""

            # Faceting by the grouping variable puts exactly one group in each
            # panel, which destroys the side-by-side comparison the plot exists
            # to make. It is accepted, but the user is told why the plot looks
            # degenerate instead of being left to guess.
            redundant_role_note <- if (has_facet && facet_var == group_var)
                paste0(" <span style='color:#d9534f'>", .("(the faceting variable is the same as the grouping variable, so each panel contains a single group and the groups can no longer be compared side by side)"), "</span>")
            else ""

            visual_drop_note <- ""
            if (nrow(plot_data) < nrow(stats_data)) {
                visual_drop_note <- paste0(
                    " <span style='color:#856404'>",
                    .fmt(.("({dropped} row(s) omitted from the plot due to missing facet/color values; summary statistics and group comparisons use all {total} complete cases and are pooled across facets)"),
                         dropped = nrow(stats_data) - nrow(plot_data), total = nrow(stats_data)),
                    "</span>")
            } else if (has_facet && facet_var != group_var) {
                visual_drop_note <- paste0(
                    " <span style='color:#6c757d'>",
                    .fmt(.("(summary statistics and group comparisons are grouped by {grp} and pooled across {facet})"),
                         grp = htmltools::htmlEscape(group_var), facet = htmltools::htmlEscape(facet_var)),
                    "</span>")
            }

            summary_msg <- paste0(
                "<div style='background-color: rgba(138, 155, 172, 0.06);padding:12px;border-radius:8px;margin-bottom:12px; color: inherit;'>",
                "<strong>", .("Data summary:"), "</strong> ",
                .fmt(.("{n} complete rows (removed {miss} with missing values). {k} groups:"),
                     n = nrow(analysis_data), miss = n_missing_rows, k = length(group_counts)), " ",
                paste(paste0(htmltools::htmlEscape(names(group_counts)), " (n=", group_counts, ")"), collapse = ", "),
                ".", imbalance_note, high_cardinality_note, redundant_role_note,
                if (n_nonfinite > 0) paste0(
                    " <span style='color:#d9534f'>",
                    .fmt(.("({n} further row(s) removed for non-finite or non-numeric values in {var})"),
                         n = n_nonfinite, var = htmltools::htmlEscape(dep_var)),
                    "</span>") else "",
                visual_drop_note,
                "<br><strong>", .("Missing by variable:"), "</strong>", missing_msg,
                if (min_group < 10) paste0(" <span style='color:#d9534f'>", .("(some groups have n < 10; estimates may be imprecise and assumptions need careful assessment)"), "</span>") else "",
                "</div>"
            )
            self$results$todo$setContent(summary_msg)

            # Generate summary statistics if requested
            if (self$options$show_statistics) {
                private$.checkpoint()  # Checkpoint before statistics calculation
                private$.generate_statistics(analysis_data, dep_var, group_var)
            }

            # Generate outlier analysis if requested
            if (self$options$show_outliers) {
                private$.checkpoint()  # Checkpoint before outlier detection
                outlier_html <- private$.generate_outlier_analysis(analysis_data, dep_var, group_var)
                self$results$outliers$setContent(outlier_html)
            }

            # Generate normality tests if requested
            if (self$options$normality_test) {
                private$.checkpoint()  # Checkpoint before normality tests
                private$.generate_normality_tests(analysis_data, dep_var, group_var)
            }

            # Generate group comparisons if requested
            if (self$options$comparison_test) {
                private$.checkpoint()  # Checkpoint before group comparison tests
                private$.generate_group_comparisons(analysis_data, dep_var, group_var)
            }
            
            # Generate interpretation guide
            interpretation_html <- private$.generate_interpretation_guide(
                analysis_data, dep_var, group_var, n_plotted = nrow(plot_data)
            )
            # Log-transform validation lives in .run() (never in the render function):
            # a non-positive dependent variable cannot be shown on a log scale.
            if (isTRUE(self$options$log_transform)) {
                if (!private$.logScaleAllowed(plot_data, dep_var)) {
                    interpretation_html <- paste0(
                        interpretation_html,
                        "<div style='background-color: rgba(216, 33, 50, 0.18);color: inherit;padding:12px;border-radius:8px;margin-top:12px;'>",
                        .("Log transform was requested but the dependent variable contains non-positive values; the log scale was skipped."),
                        "</div>"
                    )
                } else {
                    log_note <- if (identical(self$options$orientation, "horizontal")) {
                        .("Note: The plot X-axis (dependent variable) uses a log10 scale; summary statistics, outlier analysis, normality tests, and group comparisons are computed on the original (untransformed) scale. The box and whiskers are drawn from the log10 values, so they need not agree with the outlier markers, which use the selected outlier rule on the original values.")
                    } else {
                        .("Note: The plot Y-axis uses a log10 scale; summary statistics, outlier analysis, normality tests, and group comparisons are computed on the original (untransformed) scale. The box and whiskers are drawn from the log10 values, so they need not agree with the outlier markers, which use the selected outlier rule on the original values.")
                    }
                    interpretation_html <- paste0(
                        interpretation_html,
                        "<div style='background-color: rgba(33, 152, 239, 0.10);color: inherit;padding:10px;border-radius:6px;margin-top:12px;font-size:12px;'>",
                        log_note,
                        "</div>"
                    )
                }
            }
            self$results$interpretation$setContent(interpretation_html)

            # library-audit 2026-09-16 jjstatsplot [LOW] DONE: store only a compact readiness flag in image$state;
            # .plot() rebuilds plot_data from self$data under requiresData: true (visual options are in plot clearWith).
            self$results$plot$setState(list(ready = TRUE))

        },

        .plot = function(image, ggtheme, theme, ...) {
            # render-route: data - state holds readiness flag only (no raw rows); .plot() rebuilds from self$data
            st <- image$state
            if (is.null(st)) {
                return(FALSE)
            }
            if (is.list(st) && !is.null(st$data)) {
                # Backwards compatibility for legacy .omv files saved before 2026-11-26
                analysis_data <- st$data
            } else if (is.list(st) && isTRUE(st$ready)) {
                if (is.null(self$data) || nrow(self$data) == 0L) {
                    return(FALSE)
                }
                prep <- tryCatch(private$.prepare_data(), error = function(e) NULL)
                if (is.null(prep) || is.null(prep$plot_data) || nrow(prep$plot_data) == 0L) {
                    return(FALSE)
                }
                analysis_data <- prep$plot_data
            } else {
                return(FALSE)
            }
            dep_var <- self$options$dep_var
            group_var <- self$options$group_var
            facet_var <- self$options$facet_var
            color_var <- self$options$color_var
            
            # Determine color mapping
            color_mapping <- if (!is.null(color_var) && color_var != "" && color_var != group_var) {
                color_var
            } else {
                group_var
            }
            
            # Create base plot
            # Use aes() with .data pronoun for safety with special characters
            p <- ggplot2::ggplot(analysis_data, ggplot2::aes(x = .data[[group_var]], y = .data[[dep_var]],
                                                             fill = .data[[color_mapping]], color = .data[[color_mapping]]))
            
            # A colour variable other than the group splits each group into several clouds.
            # One shared dodge puts each colour's cloud, box, dots and outliers at the same
            # x (module audit 2026-12-21: only the boxes and outliers were dodged).
            dodged <- !identical(color_mapping, group_var)
            dodge_pos <- if (dodged) ggplot2::position_dodge(width = 0.8) else "identity"

            # Add raincloud components based on options
            if (self$options$show_violin) {
                p <- p + ggdist::stat_halfeye(
                    alpha = self$options$alpha_violin,
                    width = self$options$violin_width,
                    .width = 0,
                    point_colour = NA,
                    position = dodge_pos
                )
            }
            
            if (self$options$show_boxplot) {
                # Always suppress geom_boxplot's built-in IQR outliers so highlighted
                # outliers come exclusively from the active outlier_method on raw scale.
                p <- p + ggplot2::geom_boxplot(
                    width = self$options$box_width,
                    alpha = 0.7,
                    outlier.shape = NA,
                    position = if (dodged) dodge_pos else "dodge2"
                )
            }

            outlier_col <- ".is_outlier"
            selected <- c(dep_var, group_var, facet_var, color_var)
            while (outlier_col %in% selected) outlier_col <- paste0(outlier_col, "_")
            if (isTRUE(self$options$show_outliers) &&
                outlier_col %in% names(analysis_data) &&
                any(analysis_data[[outlier_col]], na.rm = TRUE)) {
                outlier_rows <- analysis_data[analysis_data[[outlier_col]], , drop = FALSE]
                p <- p + ggplot2::geom_point(
                    data = outlier_rows,
                    shape = 21,
                    fill = "white",
                    stroke = 1.2,
                    size = max(2.2, self$options$dots_size * 1.5),
                    position = dodge_pos,
                    show.legend = FALSE
                )
            }
            
            if (self$options$show_dots) {
                dots_side <- self$options$dots_side
                p <- p + ggdist::stat_dots(
                    side = dots_side,
                    dotsize = self$options$dots_size,
                    alpha = self$options$alpha_dots,
                    position = dodge_pos
                )
            }
            
            # Apply orientation
            if (self$options$orientation == "horizontal") {
                p <- p + ggplot2::coord_flip()
            }
            
            # Add faceting if specified
            if (!is.null(facet_var) && facet_var != "") {
                facet_safe <- private$.escapeVar(facet_var)
                p <- p + ggplot2::facet_wrap(jmvcore::asFormula(paste("~", facet_safe)))
            }
            
            # Apply color palette. Transparency is handled once by the geom alpha
            # (stat_halfeye / stat_dots); do not also pre-alpha the fill palette,
            # which would compound transparency and bleed into the boxplot fill.
            colors <- private$.get_color_palette(length(levels(analysis_data[[color_mapping]])))
            p <- p + ggplot2::scale_fill_manual(values = colors)
            p <- p + ggplot2::scale_color_manual(values = colors)
            
            # Apply theme
            p <- p + private$.get_plot_theme(ggtheme)
            
            # Axis titles. labs(x =) titles the group aesthetic, and coord_flip() carries
            # it to the vertical axis, so in the default horizontal layout the typed
            # "X-Axis Label" landed on the vertical axis (module audit 2026-12-21). Typed
            # labels name the drawn axes; the defaults name the variables.
            flipped <- identical(self$options$orientation, "horizontal")
            group_typed <- if (flipped) self$options$y_label else self$options$x_label
            dep_typed   <- if (flipped) self$options$x_label else self$options$y_label
            x_label <- if (nzchar(group_typed)) group_typed else group_var
            y_label <- if (nzchar(dep_typed)) dep_typed else dep_var
            # The option default is English and never translated; the untouched default goes through .().
            plot_title <- if (!self$options$plot_title %in% c("", "Raincloud Plot - Distribution Visualization"))
                self$options$plot_title else .("Raincloud Plot - Distribution Visualization")
            
            p <- p + ggplot2::labs(
                title = plot_title,
                x = x_label,
                y = y_label,
                fill = color_mapping,
                color = color_mapping
            )

            # Render-only: apply the log scale when valid. The non-positive-value
            # warning is emitted in .run() (render functions must not mutate other outputs).
            if (private$.logScaleAllowed(analysis_data, dep_var)) {
                p <- p + ggplot2::scale_y_continuous(trans = "log10")
            }
            
            print(p)
            TRUE
        },

        .get_color_palette = function(n_colors) {
            palette_name <- self$options$color_palette
            # `separator_prism` is the "--- GraphPad Prism Palettes ---" divider,
            # which the List makes selectable. It is not a palette; name it as the
            # default rather than letting it fall through the else branch unnamed.
            if (identical(palette_name, "separator_prism")) palette_name <- "default"
            
            if (palette_name == "viridis") {
                if (requireNamespace("viridis", quietly = TRUE)) {
                    return(viridis::viridis(n_colors))
                } else {
                    # Fallback to similar color scheme
                    return(grDevices::heat.colors(n_colors))
                }
            } else if (palette_name == "clinical") {
                clinical_colors <- c("#2E86AB", "#A23B72", "#F18F01", "#C73E1D", "#593E2C", "#8E6C8A")
                return(rep(clinical_colors, length.out = n_colors))
            } else if (palette_name == "pastel") {
                pastel_colors <- c("#FFB3BA", "#BAFFC9", "#BAE1FF", "#FFFFBA", "#FFDFBA", "#E0BBE4")
                return(rep(pastel_colors, length.out = n_colors))
            } else if (palette_name %in% c("set1", "set2", "dark2")) {
                palette_r_name <- switch(palette_name,
                    "set1" = "Set1",
                    "set2" = "Set2", 
                    "dark2" = "Dark2"
                )
                if (n_colors <= 8) {
                    return(RColorBrewer::brewer.pal(min(max(3, n_colors), 8), palette_r_name))
                } else {
                    base_colors <- RColorBrewer::brewer.pal(8, palette_r_name)
                    return(grDevices::colorRampPalette(base_colors)(n_colors))
                }
            # GraphPad Prism color palettes
            } else if (palette_name %in% c("prism_floral", "prism_candy_bright", "prism_office", 
                                          "prism_pastels", "prism_colorblind_safe", "prism_ocean", "prism_spring")) {
                return(private$.get_prism_palette_colors(palette_name, n_colors))
            } else {
                # Default ggplot2 colors
                return(scales::hue_pal()(n_colors))
            }
        },
        
        .get_prism_palette_colors = function(palette_name, n_colors) {
            # Convert internal palette names to ggprism names
            prism_name <- switch(palette_name,
                "prism_floral" = "floral",
                "prism_candy_bright" = "candy_bright",
                "prism_office" = "office",
                "prism_pastels" = "pastels",
                "prism_colorblind_safe" = "colorblind_safe",
                "prism_ocean" = "ocean",
                "prism_spring" = "spring",
                "floral"  # fallback
            )
            
            if (requireNamespace("ggprism", quietly = TRUE)) {
                # Get colors from ggprism package, interpolating smoothly when n_colors
                # exceeds the palette's native maximum (e.g. 6 for colorblind_safe, 9 for office).
                tryCatch({
                    cols <- suppressWarnings(ggprism::prism_colour_pal(palette = prism_name)(n_colors))
                    valid_cols <- cols[!is.na(cols)]
                    if (length(valid_cols) < n_colors) {
                        if (length(valid_cols) >= 2L) {
                            grDevices::colorRampPalette(valid_cols)(n_colors)
                        } else if (requireNamespace("viridis", quietly = TRUE)) {
                            viridis::viridis(n_colors)
                        } else {
                            grDevices::heat.colors(n_colors)
                        }
                    } else {
                        cols
                    }
                }, error = function(e) {
                    # Fallback to viridis if ggprism palette fails
                    if (requireNamespace("viridis", quietly = TRUE)) {
                        viridis::viridis(n_colors)
                    } else {
                        grDevices::heat.colors(n_colors)
                    }
                })
            } else {
                # Fallback to viridis if ggprism not available
                if (requireNamespace("viridis", quietly = TRUE)) {
                    viridis::viridis(n_colors)
                } else {
                    grDevices::heat.colors(n_colors)
                }
            }
        },

        .get_plot_theme = function(ggtheme = NULL) {
            theme_name <- self$options$plot_theme
            # As above: the "--- GraphPad Prism Themes ---" divider is selectable.
            if (identical(theme_name, "separator_theme")) theme_name <- "clinical"

            if (identical(theme_name, "jamovi")) {
                # Theme elements only: jamovi's ggtheme also carries colour scales, which
                # would replace the palette chosen here.
                th <- if (inherits(ggtheme, "theme")) list(ggtheme)
                      else Filter(function(el) inherits(el, "theme"), as.list(ggtheme))
                return(if (length(th) > 0L) th else ggplot2::theme_minimal())
            }

            base_theme <- switch(theme_name,
                "clinical" = ggplot2::theme_minimal() + 
                    ggplot2::theme(
                        panel.grid.minor = ggplot2::element_blank(),
                        panel.border = ggplot2::element_rect(fill = NA, color = "grey20"),
                        plot.title = ggplot2::element_text(size = 14, face = "bold", hjust = 0.5),
                        axis.title = ggplot2::element_text(size = 12),
                        legend.title = ggplot2::element_text(size = 11, face = "bold"),
                        strip.text = ggplot2::element_text(size = 11, face = "bold")
                    ),
                "minimal" = ggplot2::theme_minimal(),
                "classic" = ggplot2::theme_classic(),
                "publication" = ggplot2::theme_bw() +
                    ggplot2::theme(
                        plot.title = ggplot2::element_text(size = 16, face = "bold", hjust = 0.5),
                        axis.title = ggplot2::element_text(size = 14, face = "bold"),
                        axis.text = ggplot2::element_text(size = 12),
                        legend.title = ggplot2::element_text(size = 12, face = "bold"),
                        strip.text = ggplot2::element_text(size = 12, face = "bold")
                    ),
                "tidyquant" = ggplot2::theme_minimal() +
                    ggplot2::theme(
                        panel.grid.major = ggplot2::element_line(color = "grey90"),
                        panel.grid.minor = ggplot2::element_blank(),
                        plot.title = ggplot2::element_text(size = 14, face = "bold")
                    ),
                # GraphPad Prism themes
                "prism_default" = private$.get_prism_theme("default"),
                "prism_white" = private$.get_prism_theme("white"),
                "prism_publication" = private$.get_prism_theme("publication"),
                ggplot2::theme_minimal()  # fallback
            )
            
            return(base_theme)
        },
        
        .get_prism_theme = function(theme_type) {
            base_size <- 12
            
            if (requireNamespace("ggprism", quietly = TRUE)) {
                # Use authentic ggprism themes
                switch(theme_type,
                    "default" = ggprism::theme_prism(base_size = base_size),
                    "white" = ggprism::theme_prism(base_size = base_size, axis_text_angle = 0),
                    "publication" = ggprism::theme_prism(base_size = base_size) +
                        ggplot2::theme(
                            plot.title = ggplot2::element_text(size = base_size + 2, face = "bold", hjust = 0.5),
                            axis.title = ggplot2::element_text(size = base_size + 1, face = "bold"),
                            legend.background = ggplot2::element_rect(fill = "white", colour = "black"),
                            panel.border = ggplot2::element_rect(colour = "black", fill = NA)
                        ),
                    ggprism::theme_prism(base_size = base_size)  # fallback
                )
            } else {
                # Fallback themes that approximate Prism styling
                ggplot2::theme_minimal(base_size = base_size) +
                    ggplot2::theme(
                        panel.border = ggplot2::element_rect(colour = "black", fill = NA),
                        axis.line = ggplot2::element_line(colour = "black"),
                        panel.grid.major = ggplot2::element_blank(),
                        panel.grid.minor = ggplot2::element_blank(),
                        plot.title = ggplot2::element_text(size = base_size + 2, face = "bold", hjust = 0.5)
                    )
            }
        },

        # library-audit 2026-12-05 jjstatsplot [HIGH] DONE: populate native statistics Table with unrounded numbers
        .generate_statistics = function(data, dep_var, group_var) {
            # Calculate skewness and kurtosis with consistent guards for n and zero variance
            # before calling moments:: (otherwise moments:: emits NaN for constant groups
            # and 0/1 for n = 2).
            calc_skewness <- function(x) {
                x_clean <- x[is.finite(x)]
                n <- length(x_clean)
                if (n < 3) return(NA_real_)
                s <- sqrt(mean((x_clean - mean(x_clean))^2))
                if (!is.finite(s) || s == 0) return(NA_real_)
                if (requireNamespace("moments", quietly = TRUE)) {
                    tryCatch(moments::skewness(x_clean, na.rm = TRUE), error = function(e) NA_real_)
                } else {
                    m <- mean(x_clean)
                    sum((x_clean - m)^3) / (n * s^3)
                }
            }

            calc_kurtosis <- function(x) {
                x_clean <- x[is.finite(x)]
                n <- length(x_clean)
                if (n < 4) return(NA_real_)
                s <- sqrt(mean((x_clean - mean(x_clean))^2))
                if (!is.finite(s) || s == 0) return(NA_real_)
                if (requireNamespace("moments", quietly = TRUE)) {
                    tryCatch(moments::kurtosis(x_clean, na.rm = TRUE), error = function(e) NA_real_)
                } else {
                    m <- mean(x_clean)
                    sum((x_clean - m)^4) / (n * s^4)
                }
            }

            private$.checkpoint()  # Checkpoint before calculating statistics for all groups
            summary_input <- data.frame(.group = data[[group_var]], .value = data[[dep_var]])
            stats_summary <- summary_input |>
                dplyr::group_by(.data$.group) |>
                dplyr::summarise(
                    n = as.integer(dplyr::n()),
                    mean = mean(.data$.value, na.rm = TRUE),
                    median = stats::median(.data$.value, na.rm = TRUE),
                    sd = stats::sd(.data$.value, na.rm = TRUE),
                    mad = stats::mad(.data$.value, na.rm = TRUE),
                    iqr = stats::IQR(.data$.value, na.rm = TRUE),
                    min_val = min(.data$.value, na.rm = TRUE),
                    max_val = max(.data$.value, na.rm = TRUE),
                    skewness = calc_skewness(.data$.value),
                    kurtosis = calc_kurtosis(.data$.value),
                    .groups = "drop"
                )

            table <- if (!is.null(self$results)) self$results$statistics else NULL
            if (!is.null(table)) {
                private$.clearTable(table)
                for (i in seq_len(nrow(stats_summary))) {
                    grp_key <- as.character(stats_summary$.group[i])
                    table$addRow(
                        rowKey = grp_key,
                        values = list(
                            group = private$.safeCellText(grp_key),
                            n = as.integer(stats_summary$n[i]),
                            mean = private$.cellNum(stats_summary$mean[i]),
                            median = private$.cellNum(stats_summary$median[i]),
                            sd = private$.cellNum(stats_summary$sd[i]),
                            mad = private$.cellNum(stats_summary$mad[i]),
                            iqr = private$.cellNum(stats_summary$iqr[i]),
                            min = private$.cellNum(stats_summary$min_val[i]),
                            max = private$.cellNum(stats_summary$max_val[i]),
                            skewness = private$.cellNum(stats_summary$skewness[i]),
                            kurtosis = private$.cellNum(stats_summary$kurtosis[i])
                        )
                    )
                }
                # module audit 2026-12-07 [LOW]: the note says why an n = 1 SD cell is blank.
                table$setNote(
                    "definitions",
                    .("IQR = Interquartile Range, SD = Standard Deviation (requires n \u2265 2; blank for a group with one value), MAD = Median Absolute Deviation (scaled by 1.4826 for normal-distribution consistency). Skewness: 0 = symmetric, > 0 = right-skewed, < 0 = left-skewed (requires n \u2265 3 and SD > 0). Kurtosis: 3 = normal-tailed (excess 0; requires n \u2265 4 and SD > 0)."),
                    init = FALSE
                )
            }

            invisible(stats_summary)
        },

        .detect_outliers = function(group_data, outlier_method) {
            # Returns logical vector flagging outliers, or NULL when untestable (zero spread).
            if (outlier_method == "iqr") {
                q1 <- stats::quantile(group_data, 0.25, na.rm = TRUE)
                q3 <- stats::quantile(group_data, 0.75, na.rm = TRUE)
                iqr <- q3 - q1
                return(group_data < (q1 - 1.5 * iqr) | group_data > (q3 + 1.5 * iqr))
            } else if (outlier_method == "zscore") {
                s_dev <- stats::sd(group_data, na.rm = TRUE)
                if (!is.finite(s_dev) || s_dev == 0) return(NULL)
                z_scores <- abs((group_data - mean(group_data, na.rm = TRUE)) / s_dev)
                return(z_scores > 3)
            } else if (outlier_method == "modified_zscore") {
                median_val <- stats::median(group_data, na.rm = TRUE)
                mad_val <- stats::mad(group_data, constant = 1, na.rm = TRUE)
                if (!is.finite(mad_val) || mad_val == 0) return(NULL)
                modified_z <- 0.6745 * (group_data - median_val) / mad_val
                return(abs(modified_z) > 3.5)
            }
            rep(FALSE, length(group_data))
        },

        .generate_outlier_analysis = function(data, dep_var, group_var) {
            # Detect and analyze outliers
            
            outlier_method <- tryCatch(self$options$outlier_method, error = function(...) NULL)
            if (is.null(outlier_method)) outlier_method <- "iqr"
            outliers_list <- list()
            
            for (group in levels(data[[group_var]])) {
                private$.checkpoint(flush = FALSE)  # Poll for changes without re-pushing results
                group_data <- data[data[[group_var]] == group, dep_var]
                flags <- private$.detect_outliers(group_data, outlier_method)
                if (is.null(flags)) {
                    outliers_list[[group]] <- NA_integer_
                } else {
                    outliers_list[[group]] <- sum(flags, na.rm = TRUE)
                }
            }
            
            outlier_method_label <- switch(outlier_method,
                "iqr" = .("IQR"),
                "zscore" = .("Z-Score"),
                "modified_zscore" = .("Modified Z-Score"),
                stringr::str_to_title(gsub("_", " ", outlier_method))
            )
            small_z_groups <- character(0)
            if (identical(outlier_method, "zscore")) {
                for (group in levels(data[[group_var]])) {
                    if (sum(is.finite(data[data[[group_var]] == group, dep_var])) <= 10L) {
                        small_z_groups <- c(small_z_groups, group)
                    }
                }
            }
            samuelson_note <- if (length(small_z_groups) > 0L) {
                paste0(
                    " ",
                    sprintf(
                        .("Note: by Samuelson's inequality, |Z| cannot exceed (n - 1) / sqrt(n) <= 3 when n <= 10, so no observation can be flagged by |Z| > 3 in group(s): %s. Use IQR or Modified Z-Score for small groups."),
                        htmltools::htmlEscape(paste(small_z_groups, collapse = ", "))
                    )
                )
            } else {
                ""
            }

            outlier_html <- paste0(
                "<div style='background-color: rgba(255, 202, 33, 0.23); padding: 20px; border-radius: 8px; margin-bottom: 20px; color: inherit;'>",
                "<h3 style='color: #856404; margin-top: 0;'>", jmvcore::format(.("Outlier Detection ({method} Method)"), method = outlier_method_label), "</h3>",
                "<ul>"
            )
            
            total_outliers <- 0
            for (group in names(outliers_list)) {
                count <- outliers_list[[group]]
                if (is.na(count)) {
                    outlier_html <- paste0(outlier_html,
                        "<li><strong>", htmltools::htmlEscape(group), ":</strong> ",
                        .("not testable - the spread used by this method is zero (too many identical values); try the IQR method"),
                        "</li>")
                    next
                }
                total_outliers <- total_outliers + count
                outlier_html <- paste0(outlier_html,
                    "<li><strong>", htmltools::htmlEscape(group), ":</strong> ", jmvcore::format(.("{n} outliers detected"), n = count), "</li>"
                )
            }
            
            outlier_html <- paste0(outlier_html,
                "</ul>",
                "<p><strong>", .("Total potential outliers in assessed groups:"), "</strong> ", total_outliers, "</p>",
                "<p style='font-size: 12px; color: #856404; margin-top: 15px;'>",
                "<em>",
                switch(outlier_method,
                    "iqr" = .("IQR Method: Values beyond 1.5 \u00d7 IQR from Q1/Q3."),
                    "zscore" = .("Z-Score Method: |Z| > 3."),
                    "modified_zscore" = .("Modified Z-Score Method: |Modified Z| > 3.5.")
                ),
                " ", .("Consider investigating these points for data quality or interesting patterns."),
                samuelson_note,
                "</em>",
                "</p></div>"
            )
            
            return(outlier_html)
        },

        # library-audit 2026-12-05 jjstatsplot [HIGH] DONE: populate native normality Table with unrounded W and zto,pvalue p
        .generate_normality_tests = function(data, dep_var, group_var) {
            table <- if (!is.null(self$results)) self$results$normality else NULL
            if (is.null(table)) return(invisible(NULL))

            private$.clearTable(table)

            for (group in levels(data[[group_var]])) {
                private$.checkpoint(flush = FALSE)  # Poll for changes without re-pushing results
                group_data <- data[data[[group_var]] == group, dep_var]

                if (length(group_data) >= 3 && length(group_data) <= 5000) {
                    sw_test <- tryCatch(stats::shapiro.test(group_data), error = function(e) NULL)
                    if (!is.null(sw_test)) {
                        w_stat <- private$.safeNum(sw_test$statistic)
                        p_val <- private$.safeNum(sw_test$p.value)
                        # "Normal" from p > 0.05 accepts the null. Shapiro-Wilk
                        # can only fail to reject, and it is underpowered at small
                        # n - exactly where the claim matters most.
                        interpretation <- if (is.finite(p_val) && p_val > 0.05)
                            .("No evidence against normality") else .("Departs from normality")
                    } else {
                        # Constant / zero-variance group: shapiro.test errors out
                        w_stat <- NA_real_
                        p_val <- NA_real_
                        interpretation <- .("Not testable (constant values)")
                    }
                } else {
                    w_stat <- NA_real_
                    p_val <- NA_real_
                    interpretation <- .("Sample size not suitable")
                }

                table$addRow(
                    rowKey = group,
                    values = list(
                        group = private$.safeCellText(group),
                        statistic = private$.cellNum(w_stat),
                        p = private$.cellNum(p_val),
                        interpretation = interpretation
                    )
                )
            }

            table$setNote(
                "shapiro",
                .("Shapiro-Wilk test, valid for sample sizes 3-5000. A p above 0.05 means the test did not detect a departure from normality - it does not establish that the data ARE normal, and the test has little power at small n. One test is run per group, with no adjustment for the number of groups."),
                init = FALSE
            )

            invisible(NULL)
        },

        # Plain-text p-value formatter for native Table notes and jmvcore::Notice.
        .fmtPText = function(p) {
            if (is.null(p) || length(p) == 0 || is.na(p) || !is.finite(p)) return(.("not estimable"))
            if (p < 0.001) return("< 0.001")
            near05 <- .jjPValueNearCutoff(p, 0.05, 3L)
            if (!is.null(near05)) return(near05)
            near01 <- .jjPValueNearCutoff(p, 0.01, 3L)
            if (!is.null(near01)) return(near01)
            formatC(p, format = "f", digits = 3)
        },

        # "p < 0.001" / "p = 0.042" / "p not estimable" for use inside a sentence
        # (release 1.2.1: the variance notes used to read "p = < 0.001").
        .fmtPClause = function(p) {
            txt <- private$.fmtPText(p)
            if (is.null(p) || length(p) == 0 || is.na(p) || !is.finite(p)) return(paste("p", txt))
            if (startsWith(txt, "<")) paste("p", txt) else paste("p =", txt)
        },

        # HTML-safe p-value formatter for the Copy-Ready Result HTML prose box.
        .fmtP = function(p) {
            txt <- private$.fmtPText(p)
            if (identical(txt, "< 0.001")) "&lt; 0.001" else txt
        },

        .safe_shapiro_p = function(x) {
            # Locale/crash-safe Shapiro-Wilk p-value. Returns NA when the test is
            # not applicable (too few/many values, or a constant/zero-variance group).
            x <- x[!is.na(x)]
            if (length(x) < 3 || length(x) > 5000) return(NA_real_)
            tryCatch(stats::shapiro.test(x)$p.value, error = function(e) NA_real_)
        },

        # library-audit 2026-12-05 jjstatsplot [HIGH] DONE: populate native comparison and pairwise Tables with unrounded numbers
        .generate_group_comparisons = function(data, dep_var, group_var) {
            comp_tbl <- if (!is.null(self$results)) self$results$comparison else NULL
            pw_tbl <- if (!is.null(self$results)) self$results$pairwise else NULL
            report_item <- if (!is.null(self$results)) self$results$comparisonReport else NULL

            if (!is.null(comp_tbl)) {
                for (nk in c("variance", "auto", "independence", "adjust_info")) {
                    comp_tbl$setNote(nk, NULL, init = FALSE)
                }
            }
            if (!is.null(pw_tbl)) {
                private$.clearTable(pw_tbl)
                pw_tbl$setNote("adjust", NULL, init = FALSE)
            }

            set_comp_row <- function(values) {
                if (is.null(comp_tbl)) return(invisible(NULL))
                if ("test" %in% unlist(comp_tbl$rowKeys)) {
                    comp_tbl$setRow(rowKey = "test", values = values)
                } else {
                    private$.clearTable(comp_tbl)
                    comp_tbl$addRow(rowKey = "test", values = values)
                }
            }

            write_untestable <- function(status_label, notice_msg) {
                if (!is.null(comp_tbl)) {
                    comp_tbl$getColumn("statistic")$setTitle(.("Statistic"))
                    comp_tbl$getColumn("df1")$setTitle(.("df"))
                    comp_tbl$getColumn("df1")$setVisible(TRUE)
                    comp_tbl$getColumn("df2")$setVisible(FALSE)
                    set_comp_row(list(
                        method = status_label,
                        statistic = "",
                        df1 = "",
                        df2 = "",
                        p = "",
                        effect_size = ""
                    ))
                }
                if (!is.null(pw_tbl)) pw_tbl$setVisible(FALSE)
                if (!is.null(report_item)) report_item$setContent("<div></div>")
                private$.setComparisonNotice(".comparisonNotice", notice_msg, type = jmvcore::NoticeType$WARNING)
                invisible(NULL)
            }

            n_groups <- length(levels(data[[group_var]]))
            comparison_method <- tryCatch(self$options$comparison_method, error = function(...) NULL)
            if (is.null(comparison_method)) comparison_method <- "auto"
            adjust_method <- tryCatch(self$options$adjust_method, error = function(...) NULL)
            if (is.null(adjust_method)) adjust_method <- "none"
            effect_size_flag <- isTRUE(tryCatch(self$options$effect_size, error = function(...) FALSE))

            if (n_groups < 2) {
                return(write_untestable(
                    .("Not testable (fewer than two groups)"),
                    .("At least two groups are required for comparisons.")
                ))
            }

            # Determine an UNTRANSLATED test key so branch dispatch is
            # locale-independent. Group sizes decide what can be run at all.
            group_ns <- as.integer(table(data[[group_var]]))
            names(group_ns) <- levels(data[[group_var]])
            if (any(group_ns < 2)) {
                bad_groups <- paste(
                    sprintf("%s (n=%d)", names(group_ns)[group_ns < 2], group_ns[group_ns < 2]),
                    collapse = ", "
                )
                return(write_untestable(
                    .("Not testable (group size < 2)"),
                    # module audit 2026-12-07 [LOW]: .fmt() - a level containing "{groups}" looped jmvcore::format()
                    .fmt(
                        .("A group comparison needs at least two observations in every group. The following groups have fewer: {groups}."),
                        groups = bad_groups
                    )
                ))
            }

            # Every value identical: wilcox.test() returns p = 1 for a test that cannot be run.
            if (length(unique(data[[dep_var]])) < 2L) {
                return(write_untestable(
                    .("Not testable (all values identical)"),
                    .("All values of the dependent variable are identical, so there is no variability to compare between groups and no test was run.")
                ))
            }

            # Variance homogeneity via median-centered Levene / Brown-Forsythe test.
            grp_vars <- vapply(levels(data[[group_var]]), function(g) {
                v <- data[data[[group_var]] == g, dep_var]
                stats::var(v, na.rm = TRUE)
            }, numeric(1))
            has_zero_var <- any(is.finite(grp_vars) & grp_vars == 0)

            var_p <- NA_real_
            if (n_groups >= 2) {
                var_p <- tryCatch({
                    y_vec <- jmvcore::toNumeric(data[[dep_var]])
                    g_fac <- droplevels(as.factor(data[[group_var]]))
                    meds <- stats::ave(y_vec, g_fac, FUN = function(x) stats::median(x, na.rm = TRUE))
                    z_dev <- abs(y_vec - meds)
                    if (stats::var(z_dev, na.rm = TRUE) == 0) {
                        1.0
                    } else {
                        fit_bf <- stats::lm(z_dev ~ g_fac)
                        an_bf <- stats::anova(fit_bf)
                        as.numeric(an_bf[["Pr(>F)"]][1])
                    }
                }, error = function(e) NA_real_)
            }
            unequal_var <- !is.na(var_p) && var_p < 0.05

            if (comparison_method == "auto") {
                if (n_groups == 2) {
                    group1_data <- data[data[[group_var]] == levels(data[[group_var]])[1], dep_var]
                    group2_data <- data[data[[group_var]] == levels(data[[group_var]])[2], dep_var]

                    sw1 <- private$.safe_shapiro_p(group1_data)
                    sw2 <- private$.safe_shapiro_p(group2_data)
                    use_parametric <- (!has_zero_var && !is.na(sw1) && !is.na(sw2) && sw1 > 0.05 && sw2 > 0.05)

                    test_key <- if (use_parametric) "ttest" else "wilcoxon"
                } else {
                    sw_ps <- vapply(levels(data[[group_var]]), function(group) {
                        private$.checkpoint(flush = FALSE)
                        group_data <- data[data[[group_var]] == group, dep_var]
                        private$.safe_shapiro_p(group_data)
                    }, numeric(1))
                    sw_valid <- sw_ps[!is.na(sw_ps)]
                    any_testable <- length(sw_valid) > 0
                    sw_alpha <- if (unequal_var) 0.005 / max(1L, length(sw_valid)) else 0.05 / max(1L, length(sw_valid))
                    overall_normal <- !has_zero_var && any_testable && all(sw_valid > sw_alpha)
                    test_key <- if (overall_normal) {
                        if (unequal_var) "welch" else "anova"
                    } else {
                        "kruskal"
                    }
                }
            } else {
                test_key <- comparison_method
            }

            if (test_key %in% c("ttest", "wilcoxon") && n_groups != 2) {
                return(write_untestable(
                    .("Not testable (selected test requires two groups)"),
                    jmvcore::format(
                        .("The selected test (t-test or Wilcoxon) requires exactly two groups, but the grouping variable has {n} levels. Choose ANOVA or Kruskal-Wallis, or use Automatic selection."),
                        n = n_groups
                    )
                ))
            }

            # Human-readable (possibly translated) label, for DISPLAY only.
            test_method <- switch(test_key,
                "ttest" = .("Welch's t-test"),
                "wilcoxon" = .("Wilcoxon rank-sum test"),
                "anova" = .("one-way ANOVA"),
                "welch" = .("Welch's ANOVA"),
                "kruskal" = .("Kruskal-Wallis test"),
                test_key
            )

            stat_title <- .("Statistic")
            df1_title <- .("df")
            show_df1 <- TRUE
            show_df2 <- FALSE
            stat_val <- NA_real_
            df1_val <- NA_real_
            df2_val <- NA_real_
            p_value <- NA_real_
            es_val <- NA_real_
            stat_footnote <- NULL
            es_footnote <- NULL
            variance_note <- NULL
            test_details <- NULL

            run <- function(expr) tryCatch(expr, error = function(e) e)

            if (test_key == "ttest") {
                group_levels <- levels(data[[group_var]])
                group1_data <- data[data[[group_var]] == group_levels[1], dep_var]
                group2_data <- data[data[[group_var]] == group_levels[2], dep_var]

                test_result <- run(stats::t.test(group1_data, group2_data))
                if (!inherits(test_result, "condition")) {
                    stat_title <- .("t")
                    df1_title <- .("df")
                    stat_val <- private$.safeNum(test_result$statistic)
                    df1_val <- private$.safeNum(test_result$parameter)
                    p_value <- private$.safeNum(test_result$p.value)
                    test_details <- .fmt(.("t = {t}, df = {df}"), t = round(stat_val, 4), df = round(df1_val, 1))
                    if (effect_size_flag) {
                        # t.test() defaults to var.equal = FALSE (Welch's t), so pair it with
                        # the unpooled-SD standardiser rather than Student's pooled SD.
                        sd_unpooled <- sqrt((stats::var(group1_data) + stats::var(group2_data)) / 2)
                        d <- if (is.finite(sd_unpooled) && sd_unpooled > 0)
                            (mean(group1_data) - mean(group2_data)) / sd_unpooled else NA_real_
                        es_val <- private$.safeNum(d)
                        es_footnote <- if (is.na(es_val)) {
                            .("Cohen's d is not estimable (zero variance).")
                        } else {
                            # module audit 2026-12-07 [LOW]: .fmt() - user levels are brace-guarded
                            .fmt(
                                .("Cohen's d uses unpooled SD matching Welch's t ({g1} - {g2})."),
                                g1 = group_levels[1],
                                g2 = group_levels[2]
                            )
                        }
                    }
                }

            } else if (test_key == "wilcoxon") {
                group_levels <- levels(data[[group_var]])
                group1_data <- data[data[[group_var]] == group_levels[1], dep_var]
                group2_data <- data[data[[group_var]] == group_levels[2], dep_var]

                test_result <- run(stats::wilcox.test(group1_data, group2_data))
                if (!inherits(test_result, "condition")) {
                    stat_title <- .("W")
                    show_df1 <- FALSE
                    stat_val <- private$.safeNum(test_result$statistic)
                    p_value <- private$.safeNum(test_result$p.value)
                    w_mode <- if (grepl("continuity correction", test_result$method, fixed = TRUE))
                        .("normal approx., continuity-corrected") else .("exact")
                    stat_footnote <- jmvcore::format(.("Wilcoxon rank-sum test ({mode})."), mode = w_mode)
                    test_details <- .fmt(.("W = {w} ({mode})"), w = round(stat_val, 4), mode = w_mode)
                    if (effect_size_flag) {
                        es_footnote <- .("This panel reports standardized mean differences only with the t-test. A rank-based effect size for the Wilcoxon test is not implemented.")
                    }
                }

            } else if (test_key %in% c("anova", "welch")) {
                fml <- jmvcore::asFormula(jmvcore::constructFormula(dep_var, group_var))
                stat_title <- .("F")
                df1_title <- .("df1")
                show_df2 <- TRUE

                if (test_key == "welch") {
                    if (has_zero_var) {
                        return(write_untestable(
                            .("Not testable (zero variance in a group)"),
                            .("Welch's ANOVA is undefined when one or more groups have zero variance (identical values). Use Kruskal-Wallis or Automatic selection instead.")
                        ))
                    }
                    ow <- run(withBaseFormulaChar(
                        stats::oneway.test(fml, data = data, var.equal = FALSE)))
                    if (!inherits(ow, "condition")) {
                        stat_val <- private$.safeNum(ow$statistic)
                        df1_val <- private$.safeNum(ow$parameter[1])
                        df2_val <- private$.safeNum(ow$parameter[2])
                        p_value <- private$.safeNum(ow$p.value)
                        test_details <- .fmt(.("F({df1},{df2}) = {f}"), df1 = round(df1_val, 0),
                                             df2 = round(df2_val, 2), f = round(stat_val, 4))
                    }
                } else {
                    # Check the observed groups before aov() can turn exact zero
                    # residual variance into tiny nonzero floating-point residuals.
                    if (all(is.finite(grp_vars) & grp_vars == 0)) {
                        return(write_untestable(
                            .("Not testable (zero within-group variance)"),
                            .("Every group is constant. Ordinary ANOVA and pooled pairwise tests require positive within-group variation. Only descriptive summaries are available.")
                        ))
                    }
                    aov_result <- run(stats::aov(fml, data = data))
                    if (!inherits(aov_result, "condition")) {
                        summary_aov <- summary(aov_result)
                        stat_val <- private$.safeNum(summary_aov[[1]][["F value"]][1])
                        df1_val <- private$.safeNum(summary_aov[[1]]$Df[1])
                        df2_val <- private$.safeNum(summary_aov[[1]]$Df[2])
                        p_value <- private$.safeNum(summary_aov[[1]][["Pr(>F)"]][1])
                        test_details <- .fmt(.("F({df1},{df2}) = {f}"), df1 = summary_aov[[1]]$Df[1],
                                             df2 = summary_aov[[1]]$Df[2], f = round(stat_val, 4))
                    }
                    if (unequal_var) {
                        variance_note <- jmvcore::format(
                            .("Equal variances are doubtful (Brown-Forsythe {p}), and ordinary ANOVA assumes them. With unequal variances and unequal group sizes it can report a significant difference where none exists. Use Welch's ANOVA (choose Welch's ANOVA or Automatic) or Kruskal-Wallis."),
                            p = private$.fmtPClause(var_p)
                        )
                        private$.setComparisonNotice(".varianceNotice", variance_note, type = jmvcore::NoticeType$WARNING)
                    }
                }
                if (effect_size_flag && n_groups == 2) {
                    es_footnote <- .("Cohen's d is reported only with the t-test. Select t-test (or Automatic for normal groups) to display Cohen's d.")
                }

            } else if (test_key == "kruskal") {
                fml <- jmvcore::asFormula(jmvcore::constructFormula(dep_var, group_var))
                kw_result <- run(stats::kruskal.test(fml, data = data))
                if (!inherits(kw_result, "condition")) {
                    stat_title <- "\u03c7\u00b2"
                    df1_title <- .("df")
                    stat_val <- private$.safeNum(kw_result$statistic)
                    df1_val <- private$.safeNum(kw_result$parameter)
                    p_value <- private$.safeNum(kw_result$p.value)
                    test_details <- .fmt(.("\u03c7\u00b2 = {chisq}, df = {df}"), chisq = round(stat_val, 4), df = kw_result$parameter)
                }
                if (unequal_var) {
                    variance_note <- jmvcore::format(
                        .("Group variances appear unequal (Brown-Forsythe {p}). Kruskal-Wallis tests differences across overall distributions (including spread), not strictly equality of medians."),
                        p = private$.fmtPClause(var_p)
                    )
                }
                if (effect_size_flag && n_groups == 2) {
                    es_footnote <- .("This panel reports standardized mean differences only with the t-test. A rank-based effect size for Kruskal-Wallis is not implemented.")
                }
            }

            if (effect_size_flag && n_groups > 2 && is.null(es_footnote)) {
                es_footnote <- .("Cohen's d compares two groups, so it is not reported when there are more than two groups.")
            }

            if (is.na(p_value) || !is.finite(p_value)) {
                return(write_untestable(
                    .("Not testable"),
                    .("The group comparison could not be computed for this data. Check that every group has at least two distinct values.")
                ))
            }

            if (!is.null(comp_tbl)) {
                comp_tbl$getColumn("statistic")$setTitle(stat_title)
                comp_tbl$getColumn("df1")$setTitle(df1_title)
                comp_tbl$getColumn("df1")$setVisible(show_df1)
                comp_tbl$getColumn("df2")$setVisible(show_df2)
                set_comp_row(list(
                    method = test_method,
                    statistic = private$.cellNum(stat_val),
                    df1 = private$.cellNum(df1_val),
                    df2 = private$.cellNum(df2_val),
                    p = private$.cellNum(p_value),
                    effect_size = private$.cellNum(es_val)
                ))
                if (!is.null(stat_footnote)) {
                    comp_tbl$addFootnote(rowKey = "test", col = "statistic", note = stat_footnote)
                }
                if (!is.null(es_footnote) && effect_size_flag) {
                    comp_tbl$addFootnote(rowKey = "test", col = "effect_size", note = es_footnote)
                }
                if (!is.null(variance_note)) {
                    comp_tbl$setNote("variance", variance_note, init = FALSE)
                }
                if (comparison_method == "auto") {
                    auto_note <- if (n_groups == 2) {
                        jmvcore::format(
                            .("{method} was selected automatically from the normality check (data-dependent test selection can affect Type I error; choose a specific test directly when assumptions are known in advance)."),
                            method = test_method
                        )
                    } else {
                        jmvcore::format(
                            .("{method} was selected automatically from the normality and equal-variance checks: Welch's ANOVA or ANOVA when every group passes Shapiro-Wilk at alpha = 0.05 divided by the number of tested groups (0.005 divided by it when the Brown-Forsythe test is significant at 0.05), otherwise Kruskal-Wallis. Data-dependent test selection can affect Type I error; choose a specific test directly when assumptions are known in advance."),
                            method = test_method
                        )
                    }
                    comp_tbl$setNote("auto", auto_note, init = FALSE)
                }
                comp_tbl$setNote(
                    "independence",
                    .("Group comparison tests assume independent observations (one measurement per subject/unit); do not use them for paired before/after or clustered repeated-measures data."),
                    init = FALSE
                )
            }

            # Post-hoc pairwise comparisons in their own dedicated native Table.
            if (n_groups > 2 && adjust_method != "none") {
                pw <- run(if (test_key == "kruskal")
                              stats::pairwise.wilcox.test(data[[dep_var]], data[[group_var]],
                                                          p.adjust.method = adjust_method, exact = FALSE)
                          else
                              stats::pairwise.t.test(data[[dep_var]], data[[group_var]],
                                                     p.adjust.method = adjust_method,
                                                     pool.sd = (test_key == "anova")))
                pw_method_label <- if (test_key == "kruskal") {
                    .("Pairwise Wilcoxon rank-sum tests (normal approximation with continuity correction)")
                } else if (test_key == "anova") {
                    .("Pairwise pooled-SD t-tests")
                } else {
                    .("Pairwise Welch's t-tests (unpooled SD)")
                }
                adjust_label <- switch(adjust_method,
                    "holm" = .("Holm"),
                    "bonferroni" = .("Bonferroni"),
                    "BH" = .("Benjamini-Hochberg (FDR)"),
                    adjust_method
                )
                if (!inherits(pw, "condition") && !is.null(pw$p.value) && !is.null(pw_tbl)) {
                    pw_tbl$setVisible(TRUE)
                    m <- pw$p.value
                    # Lower triangle (i >= j) holds all k*(k-1)/2 valid pairs;
                    # upper triangle (i < j) is structural NA. Retaining i >= j
                    # keeps NaN pairs visible as a blank cell ("") with a footnote.
                    for (i in seq_len(nrow(m))) {
                        for (j in seq_len(ncol(m))) {
                            if (i < j) next
                            pair_key <- paste0(rownames(m)[i], " vs ", colnames(m)[j])
                            p_ij <- private$.safeNum(m[i, j])
                            pw_tbl$addRow(
                                rowKey = pair_key,
                                values = list(
                                    comparison = private$.safeCellText(pair_key),
                                    p = private$.cellNum(p_ij)
                                )
                            )
                            if (is.na(p_ij)) {
                                pw_tbl$addFootnote(
                                    rowKey = pair_key,
                                    col = "p",
                                    note = .("Not estimable (identical values in both groups).")
                                )
                            }
                        }
                    }
                    pw_tbl$setNote(
                        "adjust",
                        jmvcore::format(
                            .("P-values adjusted using the {method} method ({posthoc})."),
                            method = adjust_label,
                            posthoc = pw_method_label
                        ),
                        init = FALSE
                    )
                } else if (!is.null(pw_tbl)) {
                    pw_tbl$setVisible(FALSE)
                }
            } else if (adjust_method != "none") {
                if (!is.null(pw_tbl)) pw_tbl$setVisible(FALSE)
                if (!is.null(comp_tbl)) {
                    comp_tbl$setNote(
                        "adjust_info",
                        .("A p-value adjustment was requested, but only one comparison is being made, so there is nothing to adjust for. Adjustment applies to the pairwise comparisons shown when there are three or more groups."),
                        init = FALSE
                    )
                }
            } else if (!is.null(pw_tbl)) {
                pw_tbl$setVisible(FALSE)
            }

            if (!is.null(report_item)) {
                report_sentence <- private$.generate_report_sentence(
                    test_method, p_value, levels(data[[group_var]]), nrow(data),
                    test_details, test_key = test_key
                )
                report_item$setContent(report_sentence)
            }

            invisible(NULL)
        },

        .generate_interpretation_guide = function(data, dep_var, group_var, n_plotted = NULL) {
            # Generate interpretation guide
            
            n_groups <- length(levels(data[[group_var]]))
            n_total <- nrow(data)
            obs_desc <- if (!is.null(n_plotted) && is.finite(n_plotted) && n_plotted != n_total) {
                sprintf(.("%d plotted data points (%d complete observations analyzed)"), as.integer(n_plotted), as.integer(n_total))
            } else {
                sprintf(.("%d data points"), as.integer(n_total))
            }
            
            interpretation_html <- paste0(
                "<div style='background-color: rgba(33, 159, 33, 0.1); padding: 20px; border-radius: 8px; color: inherit;'>",
                "<h3 style='color: #2e7d32; margin-top: 0;'> ", .("Raincloud Plot Interpretation Guide"), "</h3>",
                
                "<h4 style='color: #2e7d32;'>", .("Plot Summary:"), "</h4>",
                "<ul>",
                "<li><strong>", .("Variable:"), "</strong> ", .fmt(.("{var} (distribution analysis)"), var = htmltools::htmlEscape(dep_var)), "</li>",
                "<li><strong>", .("Groups:"), "</strong> ", .fmt(.("{n} groups defined by {var}"), n = n_groups, var = htmltools::htmlEscape(group_var)), "</li>",
                "<li><strong>", .("Observations:"), "</strong> ", obs_desc, "</li>",
                "<li><strong>", .("Visualization:"), "</strong> ",
                paste(c(
                    if (self$options$show_violin) .("Half-violin (density)"),
                    if (self$options$show_boxplot) .("Box plot (quartiles)"),
                    if (self$options$show_dots) .("Data points (individual values)")
                ), collapse = " + "), "</li>",
                "</ul>",
                
                "<h4 style='color: #2e7d32;'>", .("How to Read Raincloud Plots:"), "</h4>",
                "<ul>",
                "<li><strong>", .("Half-Violin:"), "</strong> ", .("Shows probability density - wider areas indicate more data points"), "</li>",
                "<li><strong>", .("Box Plot:"), "</strong> ", .("Shows the median (line) and quartiles (box); whiskers reach the most extreme values within 1.5 IQR. Outliers are marked separately (open circles) by the selected outlier method when that option is on."), "</li>",
                "<li><strong>", .("Data Points:"), "</strong> ", .("Individual observations reveal fine-grained patterns"), "</li>",
                "<li><strong>", .("Shape Patterns:"), "</strong> ", .("Symmetric, skewed, bimodal, or multimodal distributions"), "</li>",
                "</ul>",
                
                "<h4 style='color: #2e7d32;'>", .("Distribution Patterns to Look For:"), "</h4>",
                "<ul>",
                "<li><strong>", .("Symmetry:"), "</strong> ", .("A symmetric, bell-shaped density is consistent with an approximately normal distribution; it does not prove normality"), "</li>",
                "<li><strong>", .("Skewness:"), "</strong> ", .("Tail extending to one side (left-skewed or right-skewed)"), "</li>",
                "<li><strong>", .("Multimodality:"), "</strong> ", .("Multiple peaks suggest subgroups within data"), "</li>",
                "<li><strong>", .("Outliers:"), "</strong> ", .("Points far from the main distribution"), "</li>",
                "<li><strong>", .("Spread:"), "</strong> ", .("Width of distribution indicates variability"), "</li>",
                "</ul>",
                
                "<h4 style='color: #2e7d32;'>", .("Clinical/Research Applications:"), "</h4>",
                "<ul>",
                "<li><strong>", .("Biomarker Analysis:"), "</strong> ", .("Compare distributions across patient groups"), "</li>",
                "<li><strong>", .("Treatment Arm Comparisons:"), "</strong> ", .("Compare distributions across independent treatment groups (for paired before/after or repeated-measures data, use a paired analysis rather than independent-group comparison tests)"), "</li>",
                "<li><strong>", .("Quality Control:"), "</strong> ", .("Identify unusual patterns in laboratory values"), "</li>",
                "<li><strong>", .("Subgroup Discovery:"), "</strong> ", .("Detect hidden subpopulations in data"), "</li>",
                "</ul>",
                
                "<p style='font-size: 12px; color: #2e7d32; margin-top: 15px;'>",
                "<em> ", .("Raincloud plots reveal distribution nuances that traditional box plots miss, making them ideal for exploratory data analysis and publication-quality visualizations."), "</em>",
                "</p></div>"
            )
            
            return(interpretation_html)
        },
        
        .generate_report_sentence = function(test_method, p_value, groups, n_total = NULL, test_details = NULL, test_key = NULL) {
            # This block is explicitly offered as "ready to copy into your research
            # report", so every word in it is a claim that ends up in a paper. The
            # previous wording made three that the data cannot support:
            #   "The t-test test comparing ..."      - test_method already says "test"
            #   "showed not significant differences" - accepts the null; absence of
            #                                          evidence is not evidence of absence
            #   "differ ... in their distributions"  - a t-test compares MEANS, and
            #                                          only Kruskal-Wallis/Wilcoxon
            #                                          speak to distributions
            # and printed "p = 0.000" for any small p.

            # `groups` is `levels(data[[group_var]])` (user factor labels) at the
            # caller - escape once here since they reach HTML <p> via report_text
            # below, then concatenated into comparison_html \u2192 setContent.
            groups <- htmltools::htmlEscape(groups)

            # What the test is actually about, so the sentence claims no more.
            # Prefer untranslated test_key so translated labels remain accurate.
            is_rank_test <- if (!is.null(test_key)) {
                test_key %in% c("wilcoxon", "kruskal")
            } else {
                grepl("Wilcoxon|Kruskal", test_method)
            }

            p_txt <- private$.fmtP(p_value)
            p_txt <- if (base::startsWith(p_txt, "&lt;")) paste0("p ", p_txt) else paste0("p = ", p_txt)

            detail_parts <- character(0)
            if (!is.null(n_total) && is.finite(n_total)) {
                detail_parts <- c(detail_parts, .fmt(.("N = {n}"), n = as.integer(n_total)))
            }
            if (!is.null(test_details) && nzchar(test_details)) {
                detail_parts <- c(detail_parts, test_details)
            }
            detail_clause <- if (length(detail_parts) > 0) {
                paste0(" (", paste(detail_parts, collapse = "; "), ")")
            } else {
                ""
            }

            # Whole sentences per case; the quantity word is not spliced in (module audit 2026-12-21).
            report_tpl <- if (p_value < 0.05) {
                if (is_rank_test)
                    .("A {test} comparing {groups}{details} found a statistically significant difference in distributions ({p}).")
                else
                    .("A {test} comparing {groups}{details} found a statistically significant difference in means ({p}).")
            } else {
                if (is_rank_test)
                    .("A {test} comparing {groups}{details} did not find a statistically significant difference in distributions ({p}). This does not establish that the groups are equivalent; the study may simply lack the power to detect a difference of clinical interest.")
                else
                    .("A {test} comparing {groups}{details} did not find a statistically significant difference in means ({p}). This does not establish that the groups are equivalent; the study may simply lack the power to detect a difference of clinical interest.")
            }
            report_text <- .fmt(report_tpl, test = test_method, groups = paste(groups, collapse = " vs "),
                                details = detail_clause, p = p_txt)
            
            return(paste0(
                "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 15px; border-radius: 5px; margin: 10px 0; color: inherit;'>",
                "<h4 style='margin-top: 0; color: #1976d2;'>", .("Copy-Ready Result"), "</h4>",
                "<p style='font-family: monospace; background-color: rgba(138, 155, 172, 0.08); color: inherit; padding: 10px; border: 1px solid #ddd; border-radius: 3px;'>",
                report_text,
                "</p>",
                "<small style='color: #666;'>", .("This sentence is ready to copy into your research report"), "</small>",
                "</div>"
            ))
        }

    ), # End of private list
    public = list(
        #' @description
        #' Generate R source code for Raincloud Plot analysis
        #' @return Character string with R syntax for reproducible analysis
        asSource = function() {
            dep_var <- self$options$dep_var

            if (is.null(dep_var))
                return("")

            # Emit every option EXACTLY ONCE via the base helper, which already
            # escapes variable names. Do NOT also emit dep_var/group_var manually:
            # .asArgs() iterates all options (including those two), so manual lines
            # would duplicate them and R would reject the repeated arguments.
            args <- ""
            if (!is.null(private$.asArgs)) {
                args <- private$.asArgs(incData = FALSE)
            }

            # Get package name dynamically
            pkg_name <- utils::packageName()
            if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

            # Build complete function call
            if (args != "")
                paste0(pkg_name, "::raincloud(\n    data = data,\n    ", args, ")")
            else
                paste0(pkg_name, "::raincloud(\n    data = data)")
        }
    ) # End of public list
)
