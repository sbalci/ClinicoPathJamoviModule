#' @title Advanced Ridge Plot
#' @description Creates advanced ridgeline plots with robust statistical analysis
#' @importFrom R6 R6Class
#' @importFrom jmvcore .
#' @importFrom ggplot2 aes after_stat annotate element_blank element_line
#' @importFrom ggplot2 element_rect element_text facet_wrap geom_text geom_vline
#' @importFrom ggplot2 ggplot labeller labs margin scale_fill_brewer
#' @importFrom ggplot2 scale_fill_gradient scale_fill_manual scale_fill_viridis_d
#' @importFrom ggplot2 theme theme_classic theme_minimal
#' @importFrom grid unit
#' @importFrom dplyr across all_of distinct group_by mutate n summarise
#' @importFrom magrittr %>%
#' @importFrom effectsize cohens_d hedges_g F_to_eta2 F_to_omega2
#'
#' @return An \code{R6} class generator object for the \code{jjridgesClass} backend; used internally by the jamovi analysis wrapper and not called directly.

jjridgesClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "jjridgesClass",
    inherit = jjridgesBase,
    
    # Constants for validation and defaults
    private = list(
        # Fixed seed for the sampling-based paths. Bayesian output uses
        # BayesFactor's MCMC and robust/effect-size CIs use bootstrapping, so
        # without this the SAME analysis reported different numbers on every
        # re-render - a credible interval that moves when nothing changed.

        # Clinical constants
        .MIN_SAMPLE_SIZE = 10,
        .MIN_GROUP_SIZE = 3,
        .MAX_OUTLIER_PROP = 0.05,
        .VIRIDIS_FALLBACK = c("#440154", "#414487", "#2A788E", "#22A884", "#7AD151", "#FDE725"),
        .CLINICAL_CB_SAFE_COLORS = c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b"),

        # Option overrides for presets
        overrides = list(),

        # Emit notices via shared native jmvcore::Notice helper
        .noticeList = list(),
        .suppressNotices = FALSE,
        .checking = FALSE,   # TRUE while .run() validates: a refused run must not show its warnings

        # Collects per-comparison assumption-violation auto-switch messages so a
        # single summarized notice is shown instead of one per pairwise comparison
        # (which floods the panel with many groups). Reset in .generateTests.
        .assumptionSwitches = character(0),
        # Variance-heterogeneity notes: reported, but they do NOT trigger a test switch
        # (Welch already covers unequal variances - see .performSingleTest).
        .assumptionNotes = character(0),
        # Per-comparison "this row could not be computed" explanations. .performSingleTest
        # used to build these strings and return them in a `warning` element that nothing
        # ever read, so a blank NA row appeared with no reason given. Collected here and
        # emitted as one summarized notice in .generateTests. Reset in .generateTests.
        .testWarnings = character(0),
        # Number of comparisons that were made. The table also has rows for pairs that could not be.
        .nTests = 0L,
        # release review 2026-12-06 [LOW]: effect-size-only skips (the test itself ran) kept apart from
        # .testWarnings so they are not headed "Some comparisons could not be computed". Reset in .generateTests.
        .effectSizeWarnings = character(0),

        # Display labels for option values shown in notices and panels (raw values such as
        # "density_ridges" are not words a user reads, and cannot be translated).
        .plotTypeLabel = function() {
            switch(private$.option("plot_type"),
                ridgeline               = .("Basic Ridgeline"),
                density_ridges          = .("Density Ridges"),
                density_ridges_gradient = .("Density with Gradient"),
                histogram_ridges        = .("Histogram Ridges"),
                violin_ridges           = .("Violin Ridges"),
                private$.option("plot_type"))
        },
        .testTypeLabel = function() {
            switch(private$.option("test_type"),
                parametric    = .("Parametric"),
                nonparametric = .("Non-parametric"),
                robust        = .("Robust"),
                bayes         = .("Bayesian"),
                private$.option("test_type"))
        },
        .comparisonLabel = function(group1, group2, stratum_label = "") {
            label <- .fmt(.("{first} vs {second}"), first = group1, second = group2)
            if (nzchar(stratum_label)) paste0(label, " (", stratum_label, ")") else label
        },

        .addNotice = function(type, title, content) {
            if (isTRUE(private$.suppressNotices))
                return(invisible(NULL))
            private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                type = type,
                title = title,
                content = content
            )
            # Render immediately so early-return validation aborts still display the notice
            if (!private$.checking) private$.renderNotices()   # render-state: .checking (FALSE on a fresh object)
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        .option = function(option) {
            if (option %in% names(private$overrides)) {
                return(private$overrides[[option]])
            }
            opt_obj <- self$options$option(option)
            if (!is.null(opt_obj))
                return(opt_obj$value)
            return(NULL)
        },

        # Auto-enable the fill legend when a fill variable is present but the user
        # left legend_position on "none". Recorded as an override so the fill colours
        # are explained in the plot. Because .applyClinicalPreset() resets
        # private$overrides <- list(), this MUST be re-applied after every
        # .applyClinicalPreset() call (both .init and .run) or the legend is hidden.
        .applyAutoLegendOverride = function() {
            # Only rescue the DEFAULT. This used to fire on any "none", so a user who
            # deliberately chose "Legend position: none" with a fill variable had it
            # rewritten to "right" and could never turn the legend off. self$options is
            # the raw, user-visible value; if it is anything other than the shipped
            # default the choice is deliberate and is left alone.
            default_pos <- "none"
            if (!is.null(self$options$fill_var) &&
                identical(self$options$legend_position, default_pos) &&
                private$.option("legend_position") == "none" &&
                isTRUE(self$options$show_fill_legend)) {
                private$overrides$legend_position <- "right"
            }
        },

        .init = function() {
            # Apply presets first to ensure overrides are ready (emit notices in .run() only)
            private$.applyClinicalPreset(emit_notices = FALSE)

            # Auto-enable legend when fill variable is specified
            private$.applyAutoLegendOverride()

            # Check if required variables are provided
            if (is.null(self$options$x_var) || is.null(self$options$y_var)) {
                self$results$instructions$setContent(paste0(
                    "<h3>", .("Ridge Plot Instructions"), "</h3>",
                    "<p>", .("Welcome to the Advanced Ridge Plot analysis!"), "</p>",

                    "<div style='background-color: rgba(33, 152, 255, 0.07); border-left:4px solid #2196F3; padding:15px; margin:15px 0; color: inherit;'>",
                        "<h4 style='color:#2196F3; margin-top:0;'> ", .("Clinical Guidance"), "</h4>",
                        "<p><strong>", .("When to Use Ridge Plots:"), "</strong></p>",
                        "<ul style='margin-bottom:10px;'>",
                            "<li>", .("Compare biomarker distributions between patient groups"), "</li>",
                            "<li>", .("Visualize treatment response patterns across disease stages"), "</li>",
                            "<li>", .("Show how continuous measures vary by pathological categories"), "</li>",
                            "<li>", .("Display age or tumor size distributions by clinical characteristics"), "</li>",
                        "</ul>",
                        "<p><strong>", .("Key Considerations:"), "</strong></p>",
                        "<ul style='margin-bottom:10px;'>",
                            "<li>", .("Minimum 3-5 observations per group for reliable curves"), "</li>",
                            "<li>", .("Wide ridges = high variability; narrow ridges = consistent values"), "</li>",
                            "<li>", .("Multiple peaks may indicate distinct clinical subgroups"), "</li>",
                            "<li>", .("Compare ridge positions (left/right shift) for group differences"), "</li>",
                        "</ul>",
                    "</div>",

                    "<p><strong>", .("Required:"), "</strong></p>",
                    "<ul>",
                        "<li><strong>", .("X Variable:"), "</strong> ", .("Continuous variable for distributions"), "</li>",
                        "<li><strong>", .("Y Variable:"), "</strong> ", .("Grouping variable for separate ridges"), "</li>",
                    "</ul>",
                    "<p><strong>", .("Optional:"), "</strong></p>",
                    "<ul>",
                        "<li><strong>", .("Fill Variable:"), "</strong> ", .("Color-code segments within ridges"), "</li>",
                        "<li><strong>", .("Facet Variable:"), "</strong> ", .("Create separate panels"), "</li>",
                    "</ul>",
                    "<p><strong>", .("Features:"), "</strong></p>",
                    "<ul>",
                        "<li>", .("Multiple plot types (density, histogram, gradient, violin)"), "</li>",
                        "<li>", .("Statistical overlays with p-values and effect sizes"), "</li>",
                        "<li>", .("Boxplots, quantiles, and mean/median lines"), "</li>",
                        "<li>", .("Publication-ready themes and customization"), "</li>",
                    "</ul>",
                    "<p><strong>", .("Export Options:"), "</strong></p>",
                    "<ul>",
                        "<li>", .("Adjust plot width and height in Export Options"), "</li>",
                        "<li>", .("Choose the export resolution in jamovi's Save Image As dialog"), "</li>",
                        "<li>", .("Use right-click \u2192 Save Image As for quick export"), "</li>",
                    "</ul>"
                ))
                self$results$instructions$setVisible(visible = TRUE)
                return()
            }

            # plot, statistics and interpretation follow `visible: (length(x_var) > 0 && length(y_var) > 0)` in
            # the .r.yaml. tests stays imperative: it follows the preset-effective
            # show_stats, which the client cannot see for R callers.
            self$results$instructions$setVisible(visible = FALSE)
            self$results$tests$setVisible(visible = private$.option("show_stats"))
            private$.layoutStatistics()
            private$.layoutTests()

            # Set plot dimensions - increase size if legends are likely to be shown
            plot_width <- self$options$width
            plot_height <- self$options$height

            # Get effective legend position (considering overrides)
            effective_legend_pos <- private$.option("legend_position")
            has_visible_legend <- (
                (!is.null(self$options$fill_var) && (self$options$show_fill_legend %||% TRUE)) ||
                identical(private$.option("plot_type"), "density_ridges_gradient")
            )

            # Increase width if a legend is shown on the side
            if (has_visible_legend && effective_legend_pos %in% c("right", "left")) {
                plot_width <- max(plot_width, 900)  # Minimum 900px when side legend is shown
            }

            # Increase height if a legend is shown at top/bottom
            if (has_visible_legend && effective_legend_pos %in% c("top", "bottom")) {
                plot_height <- max(plot_height, 650)  # Minimum 650px when top/bottom legend is shown
            }

            # Increase height if faceting is used
            if (!is.null(self$options$facet_var)) {
                plot_height <- max(plot_height, 700)  # Minimum 700px when faceting
            }

            self$results$plot$setSize(plot_width, plot_height)
        },
        
        .validateInputs = function() {
            warnings <- c()
            
            # Check variable selection
            if (is.null(self$options$x_var)) {
                jmvcore::reject(.("Please select a continuous variable for X (Distribution)"))
            }
            if (is.null(self$options$y_var)) {
                jmvcore::reject(.("Please select a grouping variable for Y (Groups)"))
            }

            # Check data availability
            if (is.null(self$data) || nrow(self$data) == 0) {
                jmvcore::reject(.("No data available for analysis"))
            }

            # Type checks (unwrap jamovi Nominal-integer factors via toNumeric first)
            x_col <- jmvcore::toNumeric(self$data[[self$options$x_var]])
            y_col <- self$data[[self$options$y_var]]
            if (!is.numeric(x_col)) {
                jmvcore::reject(.("X variable must be numeric for ridge plotting. Selected: {var}"), var = self$options$x_var)
            }
            if (!is.factor(y_col) && !is.character(y_col)) {
                jmvcore::reject(.("Y variable should be categorical (factor/character). Selected: {var}"), var = self$options$y_var)
            }

            # Backend range backstops for numeric options (protects non-jamovi / noThrow callers)
            scale_val <- private$.option("scale")
            if (!is.numeric(scale_val) || length(scale_val) != 1L || !is.finite(scale_val) || scale_val <= 0) {
                jmvcore::reject(.("Ridge scale must be a finite positive number."))
            }
            alpha_val <- private$.option("alpha")
            if (!is.numeric(alpha_val) || length(alpha_val) != 1L || !is.finite(alpha_val) || alpha_val < 0 || alpha_val > 1) {
                jmvcore::reject(.("Ridge transparency (alpha) must be a finite number between 0 and 1."))
            }
            point_alpha_val <- private$.option("point_alpha")
            if (!is.numeric(point_alpha_val) || length(point_alpha_val) != 1L || !is.finite(point_alpha_val) || point_alpha_val < 0 || point_alpha_val > 1) {
                jmvcore::reject(.("Point transparency (point_alpha) must be a finite number between 0 and 1."))
            }
            if (identical(private$.option("bandwidth"), "custom")) {
                bw_val <- private$.option("bandwidth_value")
                if (!is.numeric(bw_val) || length(bw_val) != 1L || !is.finite(bw_val) || bw_val <= 0) {
                    jmvcore::reject(.("Custom bandwidth must be a finite positive number."))
                }
            }
            if (identical(private$.option("plot_type"), "histogram_ridges")) {
                binw_val <- private$.option("binwidth")
                if (!is.numeric(binw_val) || length(binw_val) != 1L || !is.finite(binw_val) || binw_val < 0) {
                    jmvcore::reject(.("Histogram bin width must be 0 (automatic) or a finite positive number."))
                }
            }

            # Validate random seed (32-bit signed integer range required by set.seed)
            seed_val <- private$.option("seed")
            if (!is.numeric(seed_val) || length(seed_val) != 1L || !is.finite(seed_val) ||
                seed_val < -2147483647 || seed_val > 2147483647 || seed_val != floor(seed_val)) {
                jmvcore::reject(.("Random seed must be an integer between -2147483647 and 2147483647."))
            }

            # Validate gradient colors when density_ridges_gradient is selected
            if (identical(private$.option("plot_type"), "density_ridges_gradient")) {
                is_valid_col <- function(col) {
                    if (!is.character(col) || length(col) != 1L || !nzchar(col)) return(FALSE)
                    tryCatch({ grDevices::col2rgb(col); TRUE }, error = function(e) FALSE)
                }
                if (!is_valid_col(private$.option("gradient_low"))) {
                    warnings <- c(warnings, .fmt(.("Invalid gradient low color '{col}'; using '#0000FF' instead."), col = private$.option("gradient_low")))
                }
                if (!is_valid_col(private$.option("gradient_high"))) {
                    warnings <- c(warnings, .fmt(.("Invalid gradient high color '{col}'; using '#FF0000' instead."), col = private$.option("gradient_high")))
                }
            }

            # Check basic variability of X
            n_unique_x <- length(unique(x_col[is.finite(x_col)]))
            if (n_unique_x < 3) {
                warnings <- c(warnings, .("X variable has very few unique values; density shapes may be misleading."))
            }
            
            return(warnings)
        },
        
        .validateData = function(plot_data) {
            if (nrow(plot_data) == 0)
                jmvcore::reject(.("No valid data available for analysis. Check your variable selections and data."))

            warnings <- c()

            # Check minimum effective sample size (after NA and non-finite exclusions)
            if (nrow(plot_data) < private$.MIN_SAMPLE_SIZE) {
                warnings <- c(warnings, .fmt(
                    .("Sample size (n={n}) is below recommended minimum of {min} for reliable ridge plot analysis"),
                    n = nrow(plot_data), min = private$.MIN_SAMPLE_SIZE))
            }
            
            # Check for minimum group count
            n_groups <- length(unique(plot_data$y))
            if (n_groups < 2) {
                jmvcore::reject(.("At least 2 groups required for ridge plot comparison"))
            }
            
            # Check group sizes with clinical context
            group_counts <- table(plot_data$y)
            small_groups <- group_counts[group_counts < private$.MIN_GROUP_SIZE]
            if (length(small_groups) > 0) {
                warnings <- c(warnings, .fmt(
                    .("Groups with fewer than {min} observations cannot give a reliable density and may not be drawn at all: {groups}. Enable Data points to show their observations."),
                    min = private$.MIN_GROUP_SIZE, groups = paste(names(small_groups), collapse = ", ")))
            }
            
            # Check for extreme outliers within each group (avoiding false positives from
            # clean between-group separation)
            if (length(plot_data$x) > 0) {
                grp_list <- split(plot_data$x, plot_data$y)
                n_checked <- 0L
                n_outliers <- 0L
                for (gx in grp_list) {
                    gx <- gx[is.finite(gx)]
                    if (length(gx) >= 3L) {
                        sx <- stats::sd(gx)
                        if (is.finite(sx) && sx > 0) {
                            z_scores <- abs((gx - mean(gx)) / sx)
                            n_outliers <- n_outliers + sum(z_scores > 3)
                            n_checked <- n_checked + length(gx)
                        }
                    }
                }
                if (n_checked > 0L) {
                    outlier_prop <- n_outliers / n_checked
                    if (outlier_prop > private$.MAX_OUTLIER_PROP) {
                        warnings <- c(warnings, .fmt(
                            .("High proportion of within-group extreme outliers detected ({pct}%). Consider reviewing data quality or using robust statistical options."),
                            pct = round(outlier_prop * 100, 1)))
                    }
                }
            }
            
            # Check for highly skewed distributions within each group
            if (length(plot_data$x) > 10) {
                calc_skew <- function(v) {
                    v <- v[is.finite(v)]
                    if (length(v) <= 10L) return(NA_real_)
                    if (requireNamespace("moments", quietly = TRUE)) {
                        return(moments::skewness(v, na.rm = TRUE))
                    }
                    s <- stats::sd(v)
                    if (is.finite(s) && s > 0) sum(((v - mean(v)) / s)^3) / length(v) else 0
                }
                grp_list <- split(plot_data$x, plot_data$y)
                skewed_groups <- character(0)
                for (gname in names(grp_list)) {
                    sk <- calc_skew(grp_list[[gname]])
                    if (is.finite(sk) && abs(sk) > 2) {
                        skewed_groups <- c(skewed_groups, gname)
                    }
                }
                if (length(skewed_groups) > 0L) {
                    warnings <- c(warnings, .fmt(
                        .("Within-group high skewness detected ({groups}). Consider nonparametric/robust methods or log transformation if appropriate for your clinical context."),
                        groups = paste(skewed_groups, collapse = ", ")))
                }
            }
            
            return(warnings)
        },
        
        .validateQuantiles = function(quantile_string) {
            tryCatch({
                # suppressWarnings: the NA test below is the real check, and the raw
                # "NAs introduced by coercion" warning otherwise reached the Analysis
                # Notes panel duplicating the notice raised in the handler.
                vals <- suppressWarnings(
                    as.numeric(trimws(strsplit(quantile_string, ",")[[1]])))
                
                # Check for parsing errors
                if (any(is.na(vals))) {
                    stop(.("Non-numeric values detected in quantiles"))
                }
                
                # Check valid range
                if (any(vals < 0 | vals > 1)) {
                    stop(.("Quantile values must be between 0 and 1"))
                }
                
                # Check not empty
                if (length(vals) == 0) {
                    stop(.("No quantile values provided"))
                }
                
                # Sort quantiles
                vals <- sort(vals)
                return(vals)
                
            }, error = function(e) {
                # The plot is built inside .run(), so the silent substitution of the
                # default quantiles can be disclosed in the notices output (jamovi never
                # shows base warning() output to the user).
                private$.addNotice(
                    "WARNING",
                    .("Invalid quantiles"),
                    .fmt(
                        .("{error}. The default quantiles (0.25, 0.5, 0.75) were drawn instead."),
                        error = conditionMessage(e)))
                c(0.25, 0.5, 0.75)
            })
        },
        
        .generateClinicalSummary = function(data, has_stats = FALSE) {
            n_groups <- length(unique(data$y))
            n_total <- nrow(data)
            x_var_safe <- htmltools::htmlEscape(self$options$x_var)
            y_var_safe <- htmltools::htmlEscape(self$options$y_var)

            # Basic summary
            summary <- paste0(
                "<div class='clinical-summary' style='background-color: rgba(138, 155, 172, 0.06); border-left:4px solid #007bff; padding:15px; margin:10px 0; color: inherit;'>",
                "<h4 style='color:#007bff; margin-top:0;'>", .("Clinical Summary"), "</h4>",
                "<p><strong>", .("Analysis:"), "</strong> ",
                .fmt(.("Ridge plot comparing the distribution of <strong>{xvar}</strong> across <strong>{n} groups</strong> defined by <strong>{yvar}</strong>."),
                     xvar = x_var_safe, n = n_groups, yvar = y_var_safe), "</p>",
                "<p><strong>", .("Sample:"), "</strong> ",
                .fmt(.("n = {n} total observations across all groups."), n = n_total), "</p>"
            )
            
            # Add interpretation guidance
            summary <- paste0(summary,
                "<p><strong>", .("Interpretation Guide:"), "</strong></p>",
                "<ul style='margin-bottom:10px;'>",
                "<li><strong>", .("Ridge Shape:"), "</strong> ", .("Wider ridges = more variability; Narrow ridges = consistent values"), "</li>",
                "<li><strong>", .("Ridge Position:"), "</strong> ", .("Left/right shift indicates lower/higher average values"), "</li>",
                "<li><strong>", .("Multiple Peaks:"), "</strong> ", .("May indicate subgroups or distinct clinical phenotypes"), "</li>",
                "<li><strong>", .("Overlap:"), "</strong> ", .("Similar distributions between groups; Separation = distinct patterns"), "</li>",
                "</ul></div>"
            )
            
            return(summary)
        },

        .generateReportSummary = function(data, has_stats = FALSE) {
            # Generate copy-ready plain text summary for pathology reports
            x_var <- htmltools::htmlEscape(self$options$x_var)
            y_var <- htmltools::htmlEscape(self$options$y_var)
            n_groups <- length(unique(data$y))
            n_total <- nrow(data)

            # Calculate descriptive statistics matching .generateStatistics() stratification
            grouping_vars <- "y"
            if (!is.null(self$options$fill_var) && "fill" %in% names(data)) {
                grouping_vars <- c(grouping_vars, "fill")
            }
            if (!is.null(self$options$facet_var) && "facet" %in% names(data) &&
                !identical(self$options$facet_var, self$options$fill_var)) {
                grouping_vars <- c(grouping_vars, "facet")
            }

            stats_by_group <- data %>%
                group_by(across(all_of(grouping_vars))) %>%
                summarise(
                    n = n(),
                    mean = mean(x, na.rm = TRUE),
                    sd = sd(x, na.rm = TRUE),
                    median = median(x, na.rm = TRUE),
                    q1 = quantile(x, 0.25, na.rm = TRUE),
                    q3 = quantile(x, 0.75, na.rm = TRUE),
                    .groups = 'drop'
                )

            text_summary <- paste0(
                "<div style='background-color: rgba(127, 127, 127, 0.08); border:1px solid rgba(127, 127, 127, 0.35); padding:15px; margin:10px 0; font-family:monospace; color: inherit;'>",
                "<h4 style='margin-top:0;'>", .("Copy-Ready Report Summary"), "</h4>",
                "<p style='font-size:11px; opacity:0.75; margin-bottom:10px;'>",
                .("Select and copy the text below for inclusion in reports or presentations."), "</p>",
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding:12px; border:1px solid rgba(127, 127, 127, 0.35);'>",
                "<p><strong>", .("Ridge plot analysis"), "</strong></p><p>",
                .fmt(.("Variable: {variable} by {groups}"), variable = x_var, groups = y_var),
                "</p><p>", .fmt(.("Total N = {n} across {groups} groups"), n = n_total, groups = n_groups),
                "</p><p><strong>", .("Descriptive statistics by group:"), "</strong></p>"
            )
            labels <- lapply(stats_by_group[c("mean", "sd", "median", "q1", "q3")],
                             .jjMeasurementText, unavailable = .("not estimable"))
            for (i in seq_len(nrow(stats_by_group))) {
                row <- stats_by_group[i, ]
                grp_lbl <- as.character(row$y)
                if ("fill" %in% names(stats_by_group))
                    grp_lbl <- paste0(grp_lbl, " [", as.character(row$fill), "]")
                if ("facet" %in% names(stats_by_group))
                    grp_lbl <- paste0(grp_lbl, " (", as.character(row$facet), ")")
                text_summary <- paste0(text_summary, "<p>", .fmt(
                    .("{group} (n={n}): Mean={mean} (SD={sd}), Median={median} (IQR: {q1}-{q3})"),
                    group = htmltools::htmlEscape(grp_lbl), n = row$n,
                    mean = labels$mean[i], sd = labels$sd[i], median = labels$median[i],
                    q1 = labels$q1[i], q3 = labels$q3[i]), "</p>")
            }
            if (has_stats && private$.nTests > 0L) {
                text_summary <- paste0(text_summary, "<p><strong>",
                                       .("Statistical comparisons:"), "</strong></p>")
                test_type <- private$.option("test_type")
                requested <- switch(test_type, parametric = .("Parametric"),
                                    nonparametric = .("Nonparametric"), robust = .("Robust"),
                                    bayes = .("Bayesian"), test_type)
                methods_used <- tryCatch(self$results$tests$asDF$method,
                                         error = function(e) character())
                methods_used <- methods_used[!is.na(methods_used) & nzchar(methods_used)]
                method_line <- if (length(methods_used) == 0L) requested else {
                    tab <- sort(table(methods_used), decreasing = TRUE)
                    if (length(tab) == 1L) names(tab)[1L] else .fmt(
                        .("mixed - {methods}; requested {requested}"), requested = requested,
                        methods = paste0(names(tab), " (", as.integer(tab), ")", collapse = ", "))
                }
                text_summary <- paste0(text_summary, "<p>",
                    .fmt(.("Method: {method}"), method = htmltools::htmlEscape(method_line)), "</p>",
                    if (length(unique(methods_used)) > 1L) paste0("<p>",
                        .("Note: not every comparison used the same test. Some comparisons fell back to a different method or could not be computed; the Method column records what each row actually used."), "</p>") else "",
                    "<p>", .("See the statistical table for p-values, effect sizes, and confidence intervals."), "</p>")
            }
            text_summary <- paste0(text_summary, "</div><p style='font-size:10px; opacity:0.6; margin-top:10px;'>",
                                   .("Generated by jjstatsplot Advanced Ridge Plot Analysis"), "</p></div>")

            return(text_summary)
        },

        .generateAboutPanel = function() {
            # Comprehensive educational guide about ridge plots
            html <- paste0(
                "<div style='background-color: rgba(33, 159, 43, 0.1); border-left:4px solid #4caf50; padding:15px; margin:10px 0; color: inherit;'>",
                "<h3 style='color:#2e7d32; margin-top:0;'> ", .("About Ridge Plots"), "</h3>",

                "<h4 style='color:#2e7d32;'>", .("What are Ridge Plots?"), "</h4>",
                "<p>", .("Ridge plots (also called ridgeline plots or joyplots) display the distribution of a continuous variable across multiple groups as partially overlapping density curves. Each 'ridge' shows how values are distributed within one group, making it easy to compare distribution shapes, central tendencies, and variability across groups."), "</p>",

                "<h4 style='color:#2e7d32;'>", .("Clinical Applications"), "</h4>",
                "<ul>",
                "<li><strong>", .("Biomarker Analysis:"), "</strong> ", .("Compare Ki-67 index, CD3+ counts, or receptor expression across tumor grades"), "</li>",
                "<li><strong>", .("Treatment Response:"), "</strong> ", .("Visualize tumor size reduction across different treatment arms"), "</li>",
                "<li><strong>", .("Disease Staging:"), "</strong> ", .("Show age or biomarker distributions across TNM stages"), "</li>",
                "<li><strong>", .("Disease Progression Cohorts:"), "</strong> ", .("Compare cross-sectional lab values across independent disease stages (for repeated measurements on the same patients over time, use longitudinal/mixed models)"), "</li>",
                "<li><strong>", .("Pathology Scoring:"), "</strong> ", .("Compare continuous measurements (mitotic counts, vessel density) by diagnosis"), "</li>",
                "</ul>",

                "<h4 style='color:#2e7d32;'>", .("How to Interpret Ridge Plots"), "</h4>",
                "<ul>",
                "<li><strong>", .("Ridge Width:"), "</strong> ", .("Wide = high variability; Narrow = consistent values within group"), "</li>",
                "<li><strong>", .("Ridge Position:"), "</strong> ", .("Left-shifted = lower values; Right-shifted = higher values"), "</li>",
                "<li><strong>", .("Ridge Height:"), "</strong> ", .("Relative density within each group: every ridge encloses the same area whatever its sample size, so a small, tightly clustered group can be drawn taller than a large group. Height is not a count; enable Sample size to show each n"), "</li>",
                "<li><strong>", .("Multiple Peaks:"), "</strong> ", .("May indicate distinct subpopulations or bimodal distributions"), "</li>",
                "<li><strong>", .("Overlap:"), "</strong> ", .("Substantial overlap = similar distributions; Separation = distinct patterns"), "</li>",
                "<li><strong>", .("Skewness:"), "</strong> ", .("Asymmetric ridges indicate skewed data (common in pathology measurements)"), "</li>",
                "</ul>",

                "<h4 style='color:#2e7d32;'>", .("When to Use Ridge Plots vs. Alternatives"), "</h4>",
                "<p><strong>", .("Use Ridge Plots When:"), "</strong></p>",
                "<ul>",
                "<li>", .("You have 3+ groups to compare (works well up to ~10 groups)"), "</li>",
                "<li>", .("Understanding distribution shape is important (not just mean differences)"), "</li>",
                "<li>", .("You want to detect bimodality or subgroups within categories"), "</li>",
                "<li>", .("Data is continuous and group sample sizes are large enough to estimate smooth densities (as a rough rule of thumb, n\u226520 per group gives smoother curves, though this depends on distribution shape)"), "</li>",
                "</ul>",

                "<p><strong>", .("Consider Alternatives When:"), "</strong></p>",
                "<ul>",
                "<li>", .("Only 2 groups \u2192 Use violin plots or density plots side-by-side"), "</li>",
                "<li>", .("Focus on summary statistics only \u2192 Use box plots or error bars"), "</li>",
                "<li>", .("Categorical data \u2192 Use bar charts or mosaic plots"), "</li>",
                "<li>", .("Very small groups (e.g., n<10 as a rough guideline) \u2192 Enable 'Data points' or use dot/strip plots alongside densities"), "</li>",
                "</ul>",

                "<h4 style='color:#2e7d32;'>", .("Plot Type Options"), "</h4>",
                "<ul>",
                "<li><strong>", .("Basic Ridgeline:"), "</strong> ", .("Classic closed ridgeline curves drawn along each group baseline"), "</li>",
                "<li><strong>", .("Density Ridges:"), "</strong> ", .("Smooth open-bottom curves showing probability density (default, best for most cases)"), "</li>",
                "<li><strong>", .("Density with Gradient:"), "</strong> ", .("Color gradient maps the continuous value of the X variable along each ridge (overrides categorical fill colors)"), "</li>",
                "<li><strong>", .("Histogram Ridges:"), "</strong> ", .("Discrete bins instead of smooth curves (good for small samples or discrete values)"), "</li>",
                "<li><strong>", .("Violin Ridges:"), "</strong> ", .("Symmetric mirrored densities (emphasizes shape comparison)"), "</li>",
                "</ul>",

                "<h4 style='color:#2e7d32;'>", .("Statistical Considerations"), "</h4>",
                "<ul>",
                "<li><strong>", .("Independence:"), "</strong> ", .("Statistical tests assume independent observations (one per subject)"), "</li>",
                "<li><strong>", .("Sample Size:"), "</strong> ", .("At least 3 observations per group are required for effect-size CIs; larger groups (roughly 20+ as a rule of thumb) yield more stable density curves and higher statistical power"), "</li>",
                "<li><strong>", .("Effect Size:"), "</strong> ", .("Use nonparametric effect sizes (Cliff's Delta, Hodges-Lehmann) for skewed pathology data"), "</li>",
                "<li><strong>", .("Multiple Testing:"), "</strong> ", .("Apply p-value correction (Bonferroni, Holm, or FDR) when comparing many groups"), "</li>",
                "</ul>",

                "<h4 style='color:#2e7d32;'>", .("Publication Tips"), "</h4>",
                "<ul>",
                "<li>", .("Export at high resolution with right-click \u2192 Save image as (jamovi sets the resolution there)"), "</li>",
                "<li>", .("Use colorblind-safe palettes (Clinical or Viridis)"), "</li>",
                "<li>", .("Add boxplots inside ridges to show medians and quartiles (enable 'Data points' to inspect outliers)"), "</li>",
                "<li>", .("Label axes clearly with units (e.g., 'Ki-67 Index (%)', 'Tumor Size (mm)')"), "</li>",
                "<li>", .("Report statistical test choice and justification in figure legend"), "</li>",
                "</ul>",

                "</div>"
            )

            return(html)
        },

        .generateAssumptionsPanel = function() {
            # Statistical assumptions and caveats for selected test type
            test_type <- private$.option("test_type")
            has_stats <- private$.option("show_stats")

            if (!has_stats) {
                html <- paste0(
                    "<div>",
                    "<h4> ", .("Statistical Testing Disabled"), "</h4>",
                    "<p>", .("Enable 'Statistics' to view statistical assumptions and methodological notes."), "</p>",
                    "</div>"
                )
                return(html)
            }

            # Build assumptions based on test type
            html <- paste0(
                "<div>",
                "<h3> ", .("Statistical Assumptions &amp; Caveats"), "</h3>",
                "<p><strong>", .("Selected Test Type:"), "</strong> ", htmltools::htmlEscape(private$.testTypeLabel()), "</p>"
            )

            if (test_type == "parametric") {
                html <- paste0(html,
                    "<h4>", .("Parametric Test Assumptions (Welch's t-test)"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Normality:"), "</strong> ", .("Data within each group should be approximately normally distributed (or group sizes large enough for the sampling distribution of the mean to be approximately normal). Ridge plots showing symmetric, bell-shaped curves suggest normality; strongly skewed or heavy-tailed ridges may motivate nonparametric or robust methods."), "</li>",
                    "<li><strong>", .("Independence:"), "</strong> ", .("Each observation must be independent (one measurement per subject). Repeated measures, matched pairs, or clustered data violate independence."), "</li>",
                    "<li><strong>", .("Unequal Variances Permitted:"), "</strong> ", .("Welch's two-sample t-test does <em>not</em> assume equal variances across groups. Unpooled Cohen's d / Hedges' g (Delacre et al., 2021) and Welch one-way eta-squared / omega-squared likewise relax equal variances."), "</li>",
                    "</ul>",
                    "<p><strong>", .("Tests Used:"), "</strong> ", .("Welch's unequal-variance two-sample t-test on every pair of groups. With 3 or more groups this analysis reports PAIRWISE comparisons, not an omnibus one-way ANOVA; p-values are adjusted for multiplicity only when a P-value Adjustment method other than 'None' is selected."), "</p>",
                    "<p><strong>", .("When Violated:"), "</strong> ", .("Consider nonparametric tests (Wilcoxon with Cliff's Delta or Hodges-Lehmann) if distributions are strongly skewed, or robust trimmed-mean tests (Yuen) if outliers distort means."), "</p>"
                )
            } else if (test_type == "nonparametric") {
                html <- paste0(html,
                    "<h4>", .("Non-parametric Test Assumptions"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Independence:"), "</strong> ", .("Each observation must be independent (one row per subject). This is still required for non-parametric tests."), "</li>",
                    "<li><strong>", .("Ordinal or Continuous Data:"), "</strong> ", .("Variables should be at least ordinal scale."), "</li>",
                    "<li><strong>", .("Similar Distributions:"), "</strong> ", .("For Mann-Whitney/Wilcoxon, groups should have similar distribution shapes (ridges with similar shapes but different positions) to interpret the test strictly as a difference in medians. If shapes differ, the test evaluates stochastic dominance across distributions."), "</li>",
                    "</ul>",
                    "<p><strong>", .("Tests Used:"), "</strong> ", .("Mann-Whitney U (Wilcoxon rank-sum) test on every pair of groups. With 3 or more groups this analysis reports PAIRWISE comparisons, not an omnibus Kruskal-Wallis test; p-values are adjusted for multiplicity only when a P-value Adjustment method other than 'None' is selected."), "</p>",
                    "<p><strong>", .("Advantages:"), "</strong> ", .("Robust to outliers and skewed distributions common in pathology data (e.g., mitotic counts, lymph node involvement)."), "</p>",
                    "<p><strong>", .("Effect Sizes:"), "</strong> ", .("Cliff's Delta measures ordinal dominance P(X1 &gt; X2) \u2212 P(X1 &lt; X2), ranging from \u22121 to +1 (0 = no dominance); Hodges-Lehmann estimates the median pairwise difference in outcome units."), "</p>"
                )
            } else if (test_type == "robust") {
                html <- paste0(html,
                    "<h4>", .("Robust Test Assumptions"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Independence:"), "</strong> ", .("Each observation must be independent (one row per subject)."), "</li>",
                    "<li><strong>", .("Outlier Resistance:"), "</strong> ", .("Robust tests use trimmed means (default 20% trimming), reducing outlier influence."), "</li>",
                    "<li><strong>", .("Heterogeneity Tolerance:"), "</strong> ", .("Does not assume equal variances across groups."), "</li>",
                    "</ul>",
                    "<p><strong>", .("Tests Used:"), "</strong> ", .("Yuen's trimmed-means test (a Welch-type robust alternative to the t-test) on every pair of groups; no omnibus test is computed; p-values are adjusted for multiplicity only when a P-value Adjustment method other than 'None' is selected."), "</p>",
                    "<p><strong>", .("Best For:"), "</strong> ", .("Data with unequal variances, mild outliers, or slight departures from normality."), "</p>",
                    "<p><strong>", .("Clinical Scenarios:"), "</strong> ", .("Laboratory values with occasional extreme results, tumor measurements with outliers."), "</p>"
                )
            } else if (test_type == "bayes") {
                html <- paste0(html,
                    "<h4>", .("Bayesian Test Notes"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Bayes Factor Interpretation (Jeffreys, 1961; Lee &amp; Wagenmakers, 2013 conventions):"), "</strong> ", .("BF10 &gt; 3 = moderate evidence for difference; BF10 &gt; 10 = strong evidence; BF10 &lt; 1/3 = moderate evidence for the null (no difference). These are conventional benchmarks, not fixed decision rules."), "</li>",
                    "<li><strong>", .("Prior Assumptions:"), "</strong> ", .("Uses default JZS Cauchy prior (scale = 0.707; Rouder et al., 2009). Results are sensitive to prior scale choice."), "</li>",
                    "<li><strong>", .("Equal-Variance Likelihood:"), "</strong> ", .("<code>BayesFactor::ttestBF()</code> assumes equal population variances (pooled Student t likelihood) and within-group normality. When variances differ sharply across unequal group sizes, cross-check with Welch or robust tests."), "</li>",
                    "<li><strong>", .("Computational Requirements:"), "</strong> ", .("Requires BayesFactor package. May be slow for large datasets."), "</li>",
                    "</ul>",
                    "<p><strong>", .("Advantages:"), "</strong> ", .("Quantifies relative evidence for the null hypothesis (no difference) versus the alternative, rather than frequentist significance testing."), "</p>",
                    "<p><strong>", .("Limitations:"), "</strong> ", .("Requires understanding of Bayesian evidence scales; sensitive to prior specification and variance heterogeneity."), "</p>"
                )
            }

            eff_type_sel <- private$.option("effsize_type")
            estimand_mismatch <- (test_type == "robust" && eff_type_sel %in% c("d", "g", "eta", "omega")) ||
                (test_type == "nonparametric" && eff_type_sel %in% c("d", "g", "eta", "omega")) ||
                (test_type == "parametric" && eff_type_sel %in% c("cliff_delta", "hodges_lehmann"))
            if (isTRUE(estimand_mismatch)) {
                html <- paste0(html,
                    "<p><strong>", .("Estimand Note:"), "</strong> ",
                    .fmt(.("The selected test (<code>{test}</code>) and effect size (<code>{effect}</code>) target different population parameters (for example, trimmed means or ranks vs untrimmed means). Interpret the test statistic and effect size according to their respective definitions."),
                         test = htmltools::htmlEscape(test_type),
                         effect = htmltools::htmlEscape(eff_type_sel)),
                    "</p>"
                )
            }

            # Universal caveats
            html <- paste0(html,
                "<h4>", .("Universal Considerations"), "</h4>",
                "<ul>",
                "<li><strong>", .("Sample Size:"), "</strong> ", .("Small samples (e.g., n &lt; 20 per group as a rough rule of thumb, depending on effect size and variance) have limited statistical power. Non-significant results do not prove equivalence."), "</li>",
                "<li><strong>", .("Multiple Testing:"), "</strong> ", .("Comparing many groups increases false positive risk. Apply p-value correction (Bonferroni, Holm, or FDR) when making multiple comparisons."), "</li>",
                "<li><strong>", .("Clinical vs. Statistical Significance:"), "</strong> ", .("Statistically significant differences may not be clinically meaningful. Always report effect sizes and consider biological relevance."), "</li>",
                "<li><strong>", .("Data Quality:"), "</strong> ", .("Measurement error, missing data patterns, and selection bias affect all statistical tests."), "</li>",
                "<li><strong>", .("Repeated Measures:"), "</strong> ", .("Each row must be an independent observation (one per subject). This analysis cannot tell whether rows belong to the same subject, so multiple observations per subject (biopsies, timepoints) make the tests invalid without any warning. Aggregate to subject-level summaries or use specialized models."), "</li>",
                "</ul>",

                "<h4>", .("Recommendations for Pathology Data"), "</h4>",
                "<ul>",
                "<li>", .("Biomarker percentages (Ki-67, CD3+): Often skewed \u2192 Use nonparametric tests"), "</li>",
                "<li>", .("Cell counts (mitotic index, lymphocytes): Count data with overdispersion \u2192 Consider nonparametric or robust methods"), "</li>",
                "<li>", .("Tumor size measurements: May have outliers \u2192 Robust tests or nonparametric"), "</li>",
                "<li>", .("Age distributions: Often normal \u2192 Parametric tests appropriate"), "</li>",
                "<li>", .("Survival times: Always right-skewed and typically right-censored \u2192 Use ridge plots descriptively for uncensored durations only; use Kaplan-Meier, log-rank, or Cox survival analysis whenever censoring is present"), "</li>",
                "</ul>",

                "</div>"
            )

            return(html)
        },

        # Single source of truth for the clinical presets: (option, value, label).
        # jamovi/js/jjridges.events.js holds the SAME table so the GUI controls show the
        # values that actually run; tests/testthat/test-jjridges-residual.R parses both
        # files and fails if they ever drift apart.
        .PRESETS = list(
            biomarker_distribution = list(
                list("plot_type",       "density_ridges",      function(self) .("Plot type set to Density Ridges")),
                list("add_boxplot",     TRUE,                  function(self) .("Boxplots enabled")),
                list("add_quantiles",   TRUE,                  function(self) .("Quantile lines enabled")),
                list("quantiles",       "0.25, 0.5, 0.75",     function(self) .("Quantiles 0.25, 0.5, 0.75")),
                list("theme_style",     "theme_pubr",          function(self) .("Publication theme")),
                list("color_palette",   "clinical_colorblind", function(self) .("Clinical palette")),
                list("show_stats",      TRUE,                  function(self) .("Statistics enabled")),
                list("test_type",       "nonparametric",       function(self) .("Nonparametric tests")),
                list("effsize_type",    "cliff_delta",         function(self) .("Cliff's delta effect size")),
                list("p_adjust_method", "fdr",                 function(self) .("FDR correction"))),

            treatment_response = list(
                list("plot_type",       "violin_ridges",       function(self) .("Plot type set to Violin Ridges")),
                list("show_stats",      TRUE,                  function(self) .("Statistics enabled")),
                list("test_type",       "nonparametric",       function(self) .("Nonparametric tests")),
                list("effsize_type",    "cliff_delta",         function(self) .("Cliff's delta effect size")),
                list("theme_style",     "theme_pubr",          function(self) .("Publication theme")),
                list("color_palette",   "clinical_colorblind", function(self) .("Clinical palette")),
                list("add_boxplot",     TRUE,                  function(self) .("Boxplots enabled")),
                list("p_adjust_method", "bonferroni",          function(self) .("Bonferroni correction"))),

            age_by_stage = list(
                list("plot_type",       "density_ridges",      function(self) .("Plot type set to Density Ridges")),
                list("add_mean",        TRUE,                  function(self) .("Mean lines enabled")),
                list("add_median",      TRUE,                  function(self) .("Median lines enabled")),
                list("theme_style",     "theme_pubr",          function(self) .("Publication theme")),
                list("color_palette",   "viridis",             function(self) .("Viridis palette")),
                list("show_stats",      TRUE,                  function(self) .("Statistics enabled")),
                list("test_type",       "parametric",          function(self) .("Parametric tests")),
                list("effsize_type",    "d",                   function(self) .("Cohen's d effect size")),
                list("p_adjust_method", "holm",                function(self) .("Holm correction"))),

            tumor_size_comparison = list(
                list("plot_type",       "density_ridges",      function(self) .("Plot type set to Density Ridges")),
                list("add_boxplot",     TRUE,                  function(self) .("Boxplots enabled")),
                list("add_quantiles",   TRUE,                  function(self) .("Quantile lines enabled")),
                list("quantiles",       "0.25, 0.5, 0.75",     function(self) .("Quantiles 0.25, 0.5, 0.75")),
                list("theme_style",     "theme_pubr",          function(self) .("Publication theme")),
                list("color_palette",   "clinical_colorblind", function(self) .("Clinical palette")),
                list("show_stats",      TRUE,                  function(self) .("Statistics enabled")),
                list("test_type",       "nonparametric",       function(self) .("Nonparametric tests")),
                list("effsize_type",    "hodges_lehmann",      function(self) .("Hodges-Lehmann shift")),
                list("p_adjust_method", "holm",                function(self) .("Holm correction"))),

            lab_values_by_group = list(
                list("plot_type",       "density_ridges",      function(self) .("Plot type set to Density Ridges")),
                list("add_boxplot",     TRUE,                  function(self) .("Boxplots enabled")),
                list("theme_style",     "theme_pubr",          function(self) .("Publication theme")),
                list("color_palette",   "clinical_colorblind", function(self) .("Clinical palette")),
                list("show_stats",      TRUE,                  function(self) .("Statistics enabled")),
                list("test_type",       "robust",              function(self) .("Robust tests")),
                # Yuen's test compares trimmed means; an untrimmed Hedges' g is a different
                # estimand. No trimmed-mean effect size is offered, so the robust rank one is.
                list("effsize_type",    "cliff_delta",         function(self) .("Cliff's delta effect size")),
                list("p_adjust_method", "fdr",                 function(self) .("FDR correction"))),

            survival_time_distribution = list(
                list("plot_type",       "density_ridges",      function(self) .("Plot type set to Density Ridges")),
                list("add_median",      TRUE,                  function(self) .("Median lines enabled")),
                list("add_quantiles",   TRUE,                  function(self) .("Quantile lines enabled")),
                list("quantiles",       "0.25, 0.5, 0.75",     function(self) .("Quantiles 0.25, 0.5, 0.75")),
                list("theme_style",     "theme_pubr",          function(self) .("Publication theme")),
                list("color_palette",   "Set2",                function(self) .("Set2 palette")),
                list("show_stats",      FALSE,                 function(self) .("Descriptive only (right-censoring not modeled)")))
        ),

        .applyClinicalPreset = function(emit_notices = TRUE) {
            preset <- self$options$clinicalPreset
            private$overrides <- list()

            spec <- private$.PRESETS[[preset]]
            if (identical(preset, "custom") || is.null(spec))
                return()

            labels <- character(0)
            for (entry in spec) {
                name  <- entry[[1]]
                value <- entry[[2]]
                labels <- c(labels, if (is.function(entry[[3]])) entry[[3]](self) else entry[[3]])

                opt <- self$options$option(name)
                if (is.null(opt))
                    next

                # In the jamovi GUI, jjridges.events.js has already written this value
                # into the option, so the control the user sees agrees with what runs and
                # nothing is recorded here. Callers from R get no JavaScript, so the value
                # is recorded as an override and read back through private$.option().
                #
                # Do NOT write `opt$value <- value`: jamovi option objects are read-only at
                # runtime and the assignment is a crash risk on strict builds.
                #
                # Only an option still at its default is filled in. A value that differs
                # from the default was chosen by the user - in the GUI, an edit made after
                # the preset was applied - and overriding it silently undid that edit.
                if (!identical(opt$value, value) && identical(opt$value, opt$default))
                    private$overrides[[name]] <- value
            }

            preset_label <- tools::toTitleCase(gsub("_", " ", preset))
            preset_summary <- paste(labels, collapse = "; ")

            # The banner is built from the preset TABLE, not from private$overrides. It used
            # to be built from the overrides, so once the UI already carried the preset's
            # values there was nothing to record and the banner vanished - exactly the case
            # the events JS now creates for every GUI user.
            msg <- if (length(private$overrides) > 0) {
                .fmt(.("Clinical preset \u2014 {preset}: {summary}. These values were applied by the analysis and may not be reflected in the options panel."),
                     preset = preset_label, summary = preset_summary)
            } else {
                .fmt(.("Clinical preset \u2014 {preset}: {summary}. Change any of them individually in the options panel."),
                     preset = preset_label, summary = preset_summary)
            }

            if (!isTRUE(emit_notices)) {
                return(invisible(NULL))
            }

            if (identical(preset, "survival_time_distribution")) {
                censor_msg <- if (isTRUE(private$.option("show_stats"))) {
                    .("Right-censoring is NOT modeled by ridge plots. Treating censored follow-up times as observed events biases medians and group comparisons; statistical tests were explicitly enabled by the user despite right-censoring; interpret p-values with extreme caution. Use Kaplan-Meier, log-rank, or Cox regression (jsurvival) for censored survival data.")
                } else {
                    .("Right-censoring is NOT modeled by ridge plots. Treating censored follow-up times as observed events biases medians and group comparisons; statistical tests are disabled in this preset. Use Kaplan-Meier, log-rank, or Cox regression (jsurvival) for censored survival data.")
                }
                private$.addNotice(
                    type = "STRONG_WARNING",
                    title = .("Right-Censoring Not Accounted For"),
                    content = censor_msg
                )
            }

            private$.addNotice(
                type = "INFO",
                title = .("Clinical Preset"),
                content = msg
            )
        },

        # Clear the previous run's results and show the held notices.
        .startRun = function() {
            self$results$plot$setState(NULL)
            for (name in c("clinicalSummary", "reportSummary", "interpretation",
                           "aboutPanel", "assumptionsPanel"))
                self$results[[name]]$setContent("<div></div>")
            .deleteTableRows(self$results$tests)
            self$results$statistics$setNote("n1_sd", NULL, init = FALSE)
            for (key in c("seed", "effsize_method"))
                self$results$tests$setNote(key, NULL, init = FALSE)
            private$.checking <- FALSE
            private$.renderNotices()
        },

        .run = function() {
            private$.assumptionSwitches <- character(0)
            private$.noticeList <- list()

            if (is.null(self$options$x_var) || is.null(self$options$y_var)) {
                private$.startRun()
                .deleteTableRows(self$results$statistics)
                return()
            }

            # Every reject() comes before the first write, so a refused run leaves the previous results for
            # jamovi to grey.
            private$.checking <- TRUE
            # Apply clinical preset if selected (must be done before other processing)
            private$.applyClinicalPreset(emit_notices = TRUE)
            # Re-apply the fill-legend override wiped by .applyClinicalPreset()
            private$.applyAutoLegendOverride()

            # Validate inputs. jmvcore::reject() must reach jamovi, which puts the analysis in
            # its error state with the message; a catch-all tryCatch here used to turn it into
            # an ERROR notice on a "completed" analysis (check-module 2026-11-27, review guide
            # section 15). Every condition .validateInputs() raises is a reject(), so no handler.
            input_warnings <- private$.validateInputs()

            # Prepare data
            private$.checkpoint()
            plot_data <- private$.prepareData()

            # Validate data and collect additional warnings (rejects propagate, as above;
            # an empty prepared dataset is rejected there too)
            data_warnings <- private$.validateData(plot_data)
            private$.startRun()

            self$results$instructions$setVisible(visible = FALSE)
            self$results$tests$setVisible(visible = private$.option("show_stats"))
            
            # Display individual warnings as separate Notices
            all_warnings <- c(input_warnings, data_warnings)
            if (length(all_warnings) > 0) {
                for (i in seq_along(all_warnings)) {
                    private$.addNotice('WARNING', .("Data Quality Warning"), all_warnings[i])
                }
            }
            
            # Generate statistics
            private$.checkpoint()
            private$.generateStatistics(plot_data)
            
            # Generate statistical tests if requested
            show_stats <- private$.option("show_stats")
            tests_failed <- FALSE
            has_test_result <- FALSE
            if (show_stats) {
                private$.checkpoint()

                # Repeated measurements of one subject cannot be detected here: jamovi passes
                # only the selected columns, so an ID column is never visible. The assumptions
                # and about panels state that each row must be an independent observation.

                # The plot is built AFTER this call, so any exception raised while computing
                # the statistics used to destroy the figure as well as the table. A failed
                # table is a bad outcome; a failed table that also removes the ridge plot the
                # user actually asked for is a worse one.
                has_test_result <- tryCatch(
                    private$.generateTests(plot_data),
                    error = function(e) {
                        if (identical(e$code, "restart")) stop(e)
                        tests_failed <<- TRUE
                        private$.addNotice(
                            'ERROR', .("Statistical tests could not be computed"),
                            .fmt(.("{error}. The ridge plot below is unaffected; switch off 'Statistics' to remove this message."),
                                 error = conditionMessage(e))
                        )
                        FALSE
                    }
                )
            }
            
            # Validate plot options and collect plot-level
            # notices during .run(), but store only a compact ready flag and preset overrides in image$state
            # (never a serialised ggplot object); .plot() rebuilds from self$data under requiresData: true (guide Section 17)
            private$.checkpoint()
            invisible(private$.createPlot(plot_data))
            self$results$plot$setState(list(
                ready = TRUE,
                overrides = private$overrides
            ))
            
            # Educational narratives are optional; data-quality notices above
            # remain visible independently of these presentation choices.
            if (isTRUE(self$options$showInterpretation))
                private$.generateInterpretation(plot_data)
            else self$results$interpretation$setContent("")
            self$results$clinicalSummary$setContent(
                if (isTRUE(self$options$showClinicalSummary))
                    private$.generateClinicalSummary(plot_data, private$.option("show_stats")) else "")
            self$results$reportSummary$setContent(
                if (isTRUE(self$options$showReportSummary))
                    private$.generateReportSummary(plot_data, private$.option("show_stats")) else "")

            # Generate and set about panel (if requested)
            if (self$options$showAboutPanel) {
                about_panel <- private$.generateAboutPanel()
                self$results$aboutPanel$setContent(about_panel)
                self$results$aboutPanel$setVisible(TRUE)
            } else {
                self$results$aboutPanel$setVisible(FALSE)
            }

            # Generate and set assumptions panel (if requested)
            if (self$options$showAssumptions) {
                assumptions_panel <- private$.generateAssumptionsPanel()
                self$results$assumptionsPanel$setContent(assumptions_panel)
                self$results$assumptionsPanel$setVisible(TRUE)
            } else {
                self$results$assumptionsPanel$setVisible(FALSE)
            }

            # Add completion INFO notice
            n_obs <- nrow(plot_data)
            n_groups <- length(unique(plot_data$y))
            n_switches <- length(private$.assumptionSwitches)
            # Name the requested test, and count the comparisons whose normality diagnostics
            # were flagged (Welch is retained; module audit 2026-12-07 [LOW]: there is no
            # auto-switch to Wilcoxon any more).
            # module audit 2026-12-07 [LOW]: a failed tests step no longer reports
            # "Statistical tests: ..." under "Analysis Complete" beside its own ERROR.
            plot_only <- show_stats && !isTRUE(has_test_result)
            notice_msg <- if (tests_failed) {
                .fmt(.("Ridge plot drawn \u2022 {nObs} observations across {nGroups} groups \u2022 Plot type: {plotType} \u2022 Statistical tests were not computed; see the error above."),
                     nObs = n_obs, nGroups = n_groups, plotType = private$.plotTypeLabel())
            } else if (plot_only) {
                .fmt(.("Ridge plot drawn \u2022 {nObs} observations across {nGroups} groups \u2022 Plot type: {plotType} \u2022 No statistical tests produced a result."),
                     nObs = n_obs, nGroups = n_groups, plotType = private$.plotTypeLabel())
            } else if (!show_stats) {
                .fmt(.("Ridge plot analysis completed successfully \u2022 {nObs} observations across {nGroups} groups \u2022 Plot type: {plotType}"),
                     nObs = n_obs, nGroups = n_groups, plotType = private$.plotTypeLabel())
            } else if (n_switches == 0L) {
                .fmt(.("Ridge plot analysis completed successfully \u2022 {nObs} observations across {nGroups} groups \u2022 Plot type: {plotType} \u2022 Statistical tests: {testType}"),
                     nObs = n_obs, nGroups = n_groups, plotType = private$.plotTypeLabel(),
                     testType = private$.testTypeLabel())
            } else if (n_switches == 1L) {
                .fmt(.("Ridge plot analysis completed successfully \u2022 {nObs} observations across {nGroups} groups \u2022 Plot type: {plotType} \u2022 Statistical tests: {testType} (1 comparison flagged by normality diagnostics; Welch retained)"),
                     nObs = n_obs, nGroups = n_groups, plotType = private$.plotTypeLabel(),
                     testType = private$.testTypeLabel())
            } else {
                .fmt(.("Ridge plot analysis completed successfully \u2022 {nObs} observations across {nGroups} groups \u2022 Plot type: {plotType} \u2022 Statistical tests: {testType} ({nSwitches} comparisons flagged by normality diagnostics; Welch retained)"),
                     nObs = n_obs, nGroups = n_groups, plotType = private$.plotTypeLabel(),
                     testType = private$.testTypeLabel(), nSwitches = n_switches)
            }
            private$.addNotice(
                type = "INFO",
                title = if (plot_only) .("Plot Complete") else .("Analysis Complete"),
                content = notice_msg
            )

            # Render all collected notices as HTML
            private$.renderNotices()
        },
        
        # Strip explicit NA factor levels (e.g., from addNA() / factor(exclude=NULL))
        # so missing group labels become true NAs and are removed by jmvcore::naOmit().
        .cleanFactor = function(v) {
            f <- as.factor(v)
            if (anyNA(levels(f))) {
                f <- factor(as.character(f),
                            levels = levels(f)[!is.na(levels(f))],
                            ordered = is.ordered(f))
            }
            f
        },

        .prepareData = function(emit_notices = TRUE) {
            # Get data
            data <- self$data
            
            # Extract variables
            x_var <- self$options$x_var
            y_var <- self$options$y_var
            
            # Create base data frame
            plot_data <- data.frame(
                x = jmvcore::toNumeric(data[[x_var]]),
                y = private$.cleanFactor(data[[y_var]]),
                stringsAsFactors = FALSE
            )
            
            # Add optional variables
            if (!is.null(self$options$fill_var)) {
                plot_data$fill <- private$.cleanFactor(data[[self$options$fill_var]])
            }
            
            if (!is.null(self$options$facet_var)) {
                plot_data$facet <- private$.cleanFactor(data[[self$options$facet_var]])
            }
            
            # Remove missing values (jmvcore::naOmit preserves jamovi column attributes)
            n_before_na <- nrow(plot_data)
            plot_data <- jmvcore::naOmit(plot_data)
            n_removed_na <- n_before_na - nrow(plot_data)
            if (isTRUE(emit_notices) && n_removed_na > 0L) {
                private$.addNotice(
                    'INFO', .("Missing values excluded"),
                    .fmt(if (n_removed_na == 1L)
                        .("One row with missing values in selected variables was excluded (complete-case analysis). {remaining} observations remain.")
                    else .("{removed} rows with missing values in selected variables were excluded (complete-case analysis). {remaining} observations remain."),
                        removed = n_removed_na, remaining = nrow(plot_data))
                )
            }

            # naOmit keeps Inf/-Inf (is.na(Inf) is FALSE). A single Inf then poisons every
            # downstream number: mean/sd become Inf/NaN in the statistics table and in the
            # copy-ready report, and the skewness guard in .validateData evaluates NA, which
            # aborts the whole analysis with "missing value where TRUE/FALSE needed".
            n_nonfinite <- sum(!is.finite(plot_data$x))
            if (n_nonfinite > 0) {
                plot_data <- plot_data[is.finite(plot_data$x), , drop = FALSE]
                if (isTRUE(emit_notices)) {
                    private$.addNotice(
                        'WARNING', .("Non-finite values removed"),
                        .fmt(if (n_nonfinite == 1L)
                            .("One row with an infinite value in '{variable}' was excluded. {remaining} observations remain.")
                        else .("{removed} rows with an infinite value in '{variable}' were excluded. {remaining} observations remain."),
                            removed = n_nonfinite, variable = x_var, remaining = nrow(plot_data))
                    )
                }
            }

            # Levels with no surviving rows (filtered out upstream, or never present)
            # stay in the factor, and table() then counts them at 0. .validateData read
            # that as "a group with fewer than 3 observations" and named a group the user
            # cannot see anywhere in the output.
            plot_data$y <- droplevels(plot_data$y)
            if ("fill" %in% names(plot_data)) plot_data$fill <- droplevels(plot_data$fill)
            if ("facet" %in% names(plot_data)) plot_data$facet <- droplevels(plot_data$facet)

            # Note: reverse_order is presentation-only and is applied inside .createPlot() so it
            # never alters factor contrast direction or test/effect-size signs in statistical tables.
            return(plot_data)
        },
        
        .createPlot = function(data, ggtheme = NULL) {
            # Apply presentation-only Y order reversal on a local plot copy so
            # statistical tables, contrasts, and effect-size signs remain invariant.
            if (isTRUE(self$options$reverse_order)) {
                data$y <- factor(data$y, levels = rev(levels(data$y)))
            }

            # Base plot setup
            plot_type <- private$.option("plot_type")
            is_gradient <- identical(plot_type, "density_ridges_gradient")
            has_facet <- !is.null(self$options$facet_var) && "facet" %in% names(data)
            has_fill  <- !is.null(self$options$fill_var)  && "fill"  %in% names(data)
            strat_fill <- has_fill && !is_gradient
            
            # Create base plot based on type
            if (plot_type == "ridgeline" || plot_type == "density_ridges") {
                p <- private$.createDensityPlot(data)
            } else if (plot_type == "density_ridges_gradient") {
                p <- private$.createGradientPlot(data)
            } else if (plot_type == "histogram_ridges") {
                p <- private$.createHistogramPlot(data)
            } else if (plot_type == "violin_ridges") {
                p <- private$.createViolinPlot(data)
            } else {
                p <- private$.createDensityPlot(data)  # Default
            }
            
            # Add advanced features
            if (private$.option("add_boxplot")) {
                # Add boxplot elements using ggplot2 geoms; preserve fill stratification when active.
                # Center boxplots inside symmetric violin_ridges; nudge slightly above baseline on one-sided ridges.
                if (strat_fill) {
                    p <- p + ggplot2::geom_boxplot(
                        aes(group = interaction(y, fill), fill = fill),
                        width = 0.1,
                        # Violins are dodged across the full ridge width (`scale`), so the
                        # boxes must use the same dodge width to sit inside their violins.
                        position = ggplot2::position_dodge(
                            width = if (identical(plot_type, "violin_ridges")) self$options$scale else 0.25),
                        outlier.shape = NA,
                        alpha = 0.7,
                        color = "black",
                        show.legend = FALSE
                    )
                } else {
                    box_pos <- if (identical(plot_type, "violin_ridges")) {
                        "identity"
                    } else {
                        ggplot2::position_nudge(y = 0.15)
                    }
                    p <- p + ggplot2::geom_boxplot(
                        width = 0.1,
                        position = box_pos,
                        outlier.shape = NA,
                        alpha = 0.7,
                        color = "black"
                    )
                }
            }
            
            if (self$options$add_points) {
                # Add reproducible jittered points using ggplot2
                p <- p + ggplot2::geom_point(
                    alpha = self$options$point_alpha,
                    position = ggplot2::position_jitter(height = 0.1, width = 0, seed = self$options$seed),
                    size = 0.5
                )
            }
            
            # Quantile lines are NOT added as a second layer here. Doing so appended an
            # unstyled ggridges::stat_density_ridges() on top of the real one - default
            # grey70 fill, default scale - which painted over the palette and hid the
            # boxplots entirely. The quantile arguments are handed to the layer that
            # already exists instead (see .createDensityPlot/.createGradientPlot/
            # .createViolinPlot). stat = "binline" has no quantile support, so histogram
            # ridges say so rather than silently ignoring the option.
            if (private$.option("add_quantiles") && plot_type == "histogram_ridges") {
                private$.addNotice(
                    'WARNING', .("Quantile lines not available"),
                    .("Quantile lines are not drawn on histogram ridges (the binned histogram statistic does not compute quantiles). Choose a density-based plot type to show them.")
                )
            }
            
            overlay_grp <- c("y", if (strat_fill) "fill", if (has_facet) "facet")
            is_violin <- identical(plot_type, "violin_ridges")
            seg_lo_off <- if (is_violin) -min(0.4, self$options$scale * 0.4) else 0
            seg_hi_off <- if (is_violin) min(0.4, self$options$scale * 0.4) else min(0.85, max(0.35, self$options$scale * 0.45))

            # Vertical extent of each mean/median segment. With a Fill variable the
            # overlays are per y x fill (release review 2026-12-21 [MEDIUM]): violins are
            # dodged, so each segment is placed on its own violin; ridges share one
            # baseline, so the segments are told apart by colour (the fill palette).
            place_segments <- function(df) {
                base <- as.numeric(factor(df$y, levels = levels(data$y)))
                if (is_violin && strat_fill) {
                    w <- self$options$scale
                    pos <- data[, c("y", "fill", if (has_facet) "facet"), drop = FALSE]
                    cell_cols <- setdiff(names(pos), "fill")
                    cell <- do.call(paste, c(lapply(pos[cell_cols], as.character), sep = "\r"))
                    df_cell <- do.call(paste, c(lapply(df[cell_cols], as.character), sep = "\r"))
                    k <- vapply(seq_len(nrow(df)), function(i) {
                        length(unique(as.character(pos$fill[cell == df_cell[i]])))
                    }, numeric(1))
                    idx <- vapply(seq_len(nrow(df)), function(i) {
                        present <- levels(droplevels(pos$fill[cell == df_cell[i]]))
                        match(as.character(df$fill[i]), present)
                    }, numeric(1))
                    centre <- base - w / 2 + (idx - 0.5) * w / k
                    half <- 0.4 * w / k
                    df$y_lo <- centre - half
                    df$y_hi <- centre + half
                } else {
                    df$y_lo <- base + seg_lo_off
                    df$y_hi <- base + seg_hi_off
                }
                df
            }
            add_overlay <- function(p, df, value_col, colour, linetype) {
                df$value <- df[[value_col]]
                if (strat_fill) {
                    p + ggplot2::geom_segment(
                        data = df,
                        aes(x = value, xend = value, y = y_lo, yend = y_hi, colour = fill),
                        inherit.aes = FALSE, linetype = linetype,
                        linewidth = 0.8, alpha = 0.95, show.legend = FALSE)
                } else {
                    p + ggplot2::geom_segment(
                        data = df,
                        aes(x = value, xend = value, y = y_lo, yend = y_hi),
                        inherit.aes = FALSE, color = colour, linetype = linetype,
                        linewidth = 0.7, alpha = 0.85)
                }
            }

            if (private$.option("add_mean")) {
                mean_data <- data %>%
                    group_by(across(all_of(overlay_grp))) %>%
                    summarise(mean_x = mean(x, na.rm = TRUE), .groups = "drop")
                p <- add_overlay(p, place_segments(mean_data), "mean_x", "red", "dashed")
            }

            if (private$.option("add_median")) {
                median_data <- data %>%
                    group_by(across(all_of(overlay_grp))) %>%
                    summarise(median_x = median(x, na.rm = TRUE), .groups = "drop")
                p <- add_overlay(p, place_segments(median_data), "median_x", "blue",
                                 if (strat_fill) "dotted" else "dashed")
            }

            if (strat_fill && (isTRUE(private$.option("add_mean")) || isTRUE(private$.option("add_median")))) {
                private$.addNotice(
                    'INFO', .("Mean and median lines by fill level"),
                    .("With a Fill variable, mean (dashed) and median (dotted) lines are drawn for each fill level in that level's color.")
                )
            }

            # Apply faceting if requested
            if (!is.null(self$options$facet_var)) {
                show_facet_legend <- self$options$show_facet_legend %||% TRUE

                # Create custom labeller in a clean environment (avoids capturing self/private)
                lbl_prefix <- paste0(self$options$facet_var, ": ")
                lbl_env <- new.env(parent = baseenv())
                lbl_env$lbl_prefix <- lbl_prefix
                custom_labeller <- function(labels) {
                    lapply(labels, function(x) paste0(lbl_prefix, x))
                }
                environment(custom_labeller) <- lbl_env

                if (show_facet_legend) {
                    p <- p + facet_wrap(~ facet, scales = "free_x",
                                       labeller = labeller(facet = custom_labeller))
                } else {
                    p <- p + facet_wrap(~ facet, scales = "free_x") +
                        theme(strip.text = element_blank())
                }
            }
            
            # Apply theme
            p <- private$.applyTheme(p, ggtheme)
            
            # Apply labels
            p <- private$.applyLabels(p)
            
            # Add sample sizes if requested (facet- and fill-aware counts and per-facet x positioning)
            if (self$options$add_sample_size) {
                sample_sizes <- data %>%
                    group_by(across(all_of(overlay_grp))) %>%
                    summarise(n = n(), .groups = 'drop')

                if (strat_fill) {
                    lbl_grp <- c("y", if (has_facet) "facet")
                    sample_sizes <- sample_sizes %>%
                        group_by(across(all_of(lbl_grp))) %>%
                        summarise(
                            label = paste(paste0(as.character(fill), ": n=", n), collapse = ", "),
                            .groups = 'drop'
                        )
                } else {
                    sample_sizes <- sample_sizes %>%
                        mutate(label = paste0("n=", n))
                }

                if (has_facet) {
                    facet_pos <- data %>%
                        group_by(facet) %>%
                        summarise(
                            x_pos = min(x, na.rm = TRUE) + 0.9 * (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)),
                            .groups = 'drop'
                        )
                    sample_sizes <- merge(sample_sizes, facet_pos, by = "facet", all.x = TRUE, sort = FALSE)
                } else {
                    x_max <- max(data$x, na.rm = TRUE)
                    x_min <- min(data$x, na.rm = TRUE)
                    sample_sizes$x_pos <- x_min + 0.9 * (x_max - x_min)
                }
                
                p <- p + geom_text(
                    data = sample_sizes,
                    aes(x = x_pos, y = y, label = label),
                    hjust = 0.5,
                    vjust = -0.3,
                    size = 3,
                    fontface = "bold",
                    color = "black",
                    alpha = 0.8
                )
            }
            
            # Add density peak (mode X) values if requested (respecting facet, fill, and active bandwidth)
            if (self$options$add_density_values) {
                peak_grp <- c("y", if (strat_fill) "fill", if (has_facet) "facet")
                bw_active <- private$.calculateBandwidth(data, emit_notice = FALSE)
                # Compute per-facet joint nrd0 bandwidth when ggridges default (NULL) is active
                # ggridges picks one joint bandwidth PER PANEL (calc_panel_params): the mean
                # bw.nrd0 over the groups drawn in that panel.
                compute_joint_nrd0 <- function(sub_df) {
                    sub_cols <- c("y", if (strat_fill) "fill")
                    parts <- split(sub_df$x, interaction(sub_df[sub_cols], drop = TRUE))
                    bws <- vapply(parts, function(v) {
                        v <- v[is.finite(v)]
                        if (length(v) >= 2L) stats::bw.nrd0(v) else NA_real_
                    }, numeric(1))
                    bws <- bws[is.finite(bws) & bws > 0]
                    if (length(bws) > 0L) mean(bws) else NULL
                }
                # geom_violin (stat_ydensity) uses each group's own nrd0 bandwidth instead
                # (release review 2026-12-21 [LOW]), so violins get no joint bandwidth.
                bw_by_facet <- if (is.null(bw_active) && !is_violin && has_facet) {
                    lapply(split(data, data$facet), compute_joint_nrd0)
                } else if (is.null(bw_active) && !is_violin) {
                    compute_joint_nrd0(data)
                } else {
                    NULL
                }
                peak_data <- data %>%
                    group_by(across(all_of(peak_grp))) %>%
                    summarise(
                        peak_x = {
                            # n <= 2 has no density peak: no label (was the mean).
                            if (length(x) <= 2) {
                                NA_real_
                            } else if (stats::var(x, na.rm = TRUE) > 0) {
                                bw_use <- if (!is.null(bw_active) && is.finite(bw_active) && bw_active > 0) {
                                    bw_active
                                } else if (has_facet && is.list(bw_by_facet)) {
                                    bw_by_facet[[as.character(facet[1])]]
                                } else {
                                    bw_by_facet
                                }
                                dens <- if (!is.null(bw_use) && is.finite(bw_use) && bw_use > 0) {
                                    stats::density(x, bw = bw_use, na.rm = TRUE)
                                } else {
                                    stats::density(x, na.rm = TRUE)
                                }
                                dens$x[which.max(dens$y)]
                            } else {
                                x[1]
                            }
                        },
                        .groups = 'drop'
                    )
                peak_data$peak_label <- vapply(peak_data$peak_x, function(v) {
                    if (!is.finite(v)) "" else formatC(signif(v, 3), digits = 3, format = "g")
                }, character(1))
                
                p <- p + geom_text(
                    data = peak_data,
                    aes(x = peak_x, y = y, label = peak_label),
                    vjust = 1.2,
                    hjust = 0.5,
                    size = 2.5,
                    color = "darkred",
                    fontface = "bold",
                    alpha = 0.8
                )
            }
            
            # Add custom annotations if provided: format "x,y,text;x2,y2,text2"
            # Supports numeric y index OR exact group-level name, preserves commas in text,
            # and warns on any unparseable entries rather than silently dropping them.
            if (!is.null(self$options$custom_annotations) && nzchar(trimws(self$options$custom_annotations))) {
                annotations <- strsplit(self$options$custom_annotations, ";", fixed = TRUE)[[1]]
                y_levels <- levels(data$y)
                invalid_anns <- character(0)
                for (ann in annotations) {
                    ann_trim <- trimws(ann)
                    if (!nzchar(ann_trim)) next
                    parts <- strsplit(ann_trim, ",", fixed = TRUE)[[1]]
                    if (length(parts) >= 3L) {
                        x_val <- suppressWarnings(as.numeric(trimws(parts[1])))
                        y_raw <- trimws(parts[2])
                        y_val <- suppressWarnings(as.numeric(y_raw))
                        if (is.na(y_val) && y_raw %in% y_levels) {
                            y_val <- match(y_raw, y_levels)
                        }
                        lbl <- trimws(paste(parts[3:length(parts)], collapse = ","))
                        if (is.finite(x_val) && is.finite(y_val) && nzchar(lbl)) {
                            p <- p + annotate("text",
                                x = x_val,
                                y = y_val,
                                label = lbl,
                                size = 3.5,
                                color = "blue")
                        } else {
                            invalid_anns <- c(invalid_anns, ann_trim)
                        }
                    } else {
                        invalid_anns <- c(invalid_anns, ann_trim)
                    }
                }
                if (length(invalid_anns) > 0L) {
                    n_inv <- length(invalid_anns)
                    inv_list <- paste(invalid_anns, collapse = "; ")
                    private$.addNotice(
                        'WARNING', .("Invalid custom annotations"),
                        if (n_inv == 1L) {
                            .fmt(.("Skipped 1 malformed custom annotation (expected 'x,y,text' where y is a numeric index or Y group label): {items}"),
                                 items = inv_list)
                        } else {
                            .fmt(.("Skipped {n} malformed custom annotations (expected 'x,y,text' where y is a numeric index or Y group label): {items}"),
                                 n = n_inv, items = inv_list)
                        }
                    )
                }
            }
            
            return(p)
        },
        
        # Quantile probabilities for the primary ridge layer. Always safe to pass:
        # stat_density_ridges only draws them when quantile_lines is TRUE.
        # module audit 2026-12-07 [LOW]: validate (and warn about) the Quantiles string only when
        # quantile lines are on; a stale invalid string behind a disabled control drew nothing.
        .quantileValues = function() {
            if (!isTRUE(private$.option("add_quantiles"))) return(c(0.25, 0.5, 0.75))
            private$.validateQuantiles(private$.option("quantiles"))
        },

        .createDensityPlot = function(data) {
            p <- ggplot(data, aes(x = x, y = y))

            # "Basic Ridgeline" and "Density Ridges" used to render byte-identical figures
            # because both routed here. geom_density_ridges2 draws a CLOSED ridgeline
            # (outline carried along the baseline), which is the classic ridgeline look and
            # is visibly distinct from the open-topped geom_density_ridges.
            ridge_geom <- if (identical(private$.option("plot_type"), "ridgeline"))
                ggridges::geom_density_ridges2
            else
                ggridges::geom_density_ridges

            draw_quantiles <- isTRUE(private$.option("add_quantiles"))
            quantile_probs <- private$.quantileValues()

            # Handle fill_ridges option
            if (self$options$fill_ridges) {
                if (!is.null(self$options$fill_var)) {
                    # Show legend based on user preference when fill variable is used
                    show_fill_legend <- self$options$show_fill_legend %||% TRUE
                    p <- p + ridge_geom(
                        aes(fill = fill),
                        scale = self$options$scale,
                        alpha = self$options$alpha,
                        bandwidth = private$.calculateBandwidth(data),
                        quantile_lines = draw_quantiles,
                        quantiles = quantile_probs,
                        color = "black",
                        linewidth = 0.5,
                        show.legend = show_fill_legend
                    )
                } else {
                    # Hide legend for y-variable coloring (redundant with y-axis)
                    p <- p + ridge_geom(
                        aes(fill = y),
                        scale = self$options$scale,
                        alpha = self$options$alpha,
                        bandwidth = private$.calculateBandwidth(data),
                        quantile_lines = draw_quantiles,
                        quantiles = quantile_probs,
                        color = "black",
                        linewidth = 0.5,
                        show.legend = FALSE
                    )
                }
                # Apply color palette for filled ridges
                p <- private$.applyColorPalette(p, data = data)
            } else {
                # Outline only - no fill
                p <- p + ridge_geom(
                    scale = self$options$scale,
                    fill = NA,
                    color = "black",
                    linewidth = 0.75,
                    bandwidth = private$.calculateBandwidth(data),
                    quantile_lines = draw_quantiles,
                    quantiles = quantile_probs
                )
            }

            return(p)
        },

        .createGradientPlot = function(data) {
            has_fill_var <- !is.null(self$options$fill_var)
            no_fill_ridges <- !isTRUE(self$options$fill_ridges)
            if (has_fill_var || no_fill_ridges) {
                grad_msg <- if (has_fill_var && no_fill_ridges) {
                    .fmt(.("Plot type 'Density with Gradient' maps ridge fill color continuously to '{xVar}', so Fill Variable ('{fillVar}') and 'Fill ridges = FALSE' cannot be shown as ridge fill on the plot (descriptive and statistical tables still stratify by Fill Variable when provided). Choose 'Density Ridges', 'Basic Ridgeline', 'Histogram Ridges', or 'Violin Ridges' to display categorical fills."),
                         xVar = self$options$x_var, fillVar = self$options$fill_var)
                } else if (has_fill_var) {
                    .fmt(.("Plot type 'Density with Gradient' maps ridge fill color continuously to '{xVar}', so Fill Variable ('{fillVar}') cannot be shown as ridge fill on the plot (descriptive and statistical tables still stratify by Fill Variable when provided). Choose 'Density Ridges', 'Basic Ridgeline', 'Histogram Ridges', or 'Violin Ridges' to display categorical fills."),
                         xVar = self$options$x_var, fillVar = self$options$fill_var)
                } else {
                    .fmt(.("Plot type 'Density with Gradient' maps ridge fill color continuously to '{xVar}', so 'Fill ridges = FALSE' cannot be shown as ridge fill on the plot (descriptive and statistical tables still stratify by Fill Variable when provided). Choose 'Density Ridges', 'Basic Ridgeline', 'Histogram Ridges', or 'Violin Ridges' to display categorical fills."),
                         xVar = self$options$x_var)
                }
                private$.addNotice(
                    'WARNING', .("Gradient mode overrides categorical fill"),
                    grad_msg
                )
            }

            p <- ggplot(data, aes(x = x, y = y))

            p <- p + ggridges::geom_density_ridges_gradient(
                aes(fill = after_stat(x)),
                scale = self$options$scale,
                alpha = self$options$alpha,
                gradient_lwd = 1.0,
                bandwidth = private$.calculateBandwidth(data),
                quantile_lines = isTRUE(private$.option("add_quantiles")),
                quantiles = private$.quantileValues()
            )
            
            # Apply validated gradient colors
            safe_grad_col <- function(col, fallback) {
                if (!is.character(col) || length(col) != 1L || !nzchar(col)) return(fallback)
                tryCatch({ grDevices::col2rgb(col); col }, error = function(e) fallback)
            }
            p <- p + scale_fill_gradient(
                low = safe_grad_col(self$options$gradient_low, "#0000FF"),
                high = safe_grad_col(self$options$gradient_high, "#FF0000"),
                name = self$options$x_var
            )
            
            return(p)
        },
        
        .createHistogramPlot = function(data) {
            hist_bw <- private$.histogramBinwidth(data$x)
            p <- ggplot(data, aes(x = x, y = y))
            
            if (self$options$fill_ridges) {
                if (!is.null(self$options$fill_var)) {
                    # Show legend based on user preference when fill variable is used
                    show_fill_legend <- self$options$show_fill_legend %||% TRUE
                    p <- p + ggridges::geom_density_ridges(
                        aes(fill = fill),
                        stat = "binline",
                        binwidth = hist_bw,
                        scale = self$options$scale,
                        alpha = self$options$alpha,
                        color = "black",
                        linewidth = 0.5,
                        show.legend = show_fill_legend
                    )
                } else {
                    p <- p + ggridges::geom_density_ridges(
                        aes(fill = y),
                        stat = "binline",
                        binwidth = hist_bw,
                        scale = self$options$scale,
                        alpha = self$options$alpha,
                        color = "black",
                        linewidth = 0.5,
                        show.legend = FALSE
                    )
                }
                # Apply color palette
                p <- private$.applyColorPalette(p, data = data)
            } else {
                # Outline only
                p <- p + ggridges::geom_density_ridges(
                    stat = "binline",
                    binwidth = hist_bw,
                    scale = self$options$scale,
                    fill = NA,
                    color = "black",
                    linewidth = 0.75
                )
            }
            
            return(p)
        },
        
        # Bin width for histogram ridges, in X units. The option used to default to a fixed
        # 1.0 (min 0.1), so a variable with a range of ~0.05 was drawn as one bin per group and
        # a range of ~300 000 as ~300 000 bins (release review 2026-12-21 [MEDIUM]). 0 = auto:
        # Freedman-Diaconis on the pooled data (one width for all ridges, as stat_binline
        # uses one), falling back to range / 30. Bin counts outside 5-500 are reported, and
        # more than 500 bins are widened to 500.
        .histogramBinwidth = function(x) {
            x <- x[is.finite(x)]
            rng <- if (length(x) > 0L) diff(range(x)) else 0
            user_bw <- self$options$binwidth
            auto <- !is.numeric(user_bw) || length(user_bw) != 1L || !is.finite(user_bw) || user_bw <= 0
            if (!is.finite(rng) || rng <= 0) {
                return(if (auto) 1 else user_bw)
            }
            bw <- if (auto) {
                fd <- 2 * stats::IQR(x) / length(x)^(1 / 3)
                if (is.finite(fd) && fd > 0) fd else rng / 30
            } else {
                user_bw
            }
            n_bins <- rng / bw
            requested_bw <- bw
            if (n_bins > 500) {
                bw <- rng / 500
                private$.addNotice(
                    'WARNING', .("Histogram bin width widened"),
                    .fmt(.("A bin width of {requested} would give about {bins} bins across the range of '{variable}' ({range}); it was widened to {used} (500 bins)."),
                         requested = signif(requested_bw, 3), bins = round(n_bins),
                         variable = self$options$x_var, range = signif(rng, 3),
                         used = signif(bw, 3)))
            } else if (!auto && n_bins < 5) {
                private$.addNotice(
                    'WARNING', .("Very wide histogram bins"),
                    .fmt(.("The bin width {requested} spans most of the range of '{variable}' ({range}), giving fewer than 5 bins, so the histogram ridges show almost no shape. Set the bin width to 0 to choose it from the data."),
                         requested = signif(user_bw, 3), variable = self$options$x_var,
                         range = signif(rng, 3)))
            }
            if (auto && n_bins <= 500) {
                private$.addNotice(
                    'INFO', .("Histogram bin width"),
                    .fmt(.("Histogram bins are {width} units of '{variable}' wide, chosen from the data (Freedman-Diaconis rule). Enter a positive bin width to override."),
                         width = signif(bw, 3), variable = self$options$x_var))
            }
            bw
        },

        .createViolinPlot = function(data) {
            # This used to be geom_density_ridges(aes(height = stat(density))), which is
            # exactly what StatDensityRidges already maps - a no-op that made "Violin
            # Ridges" render byte-identically to "Density Ridges" (and emitted the ggplot2
            # stat() deprecation warning). A violin is a MIRRORED density, so draw a real
            # one: geom_violin(orientation = "y") along the same discrete y axis.
            has_fill <- !is.null(self$options$fill_var)
            fill_on  <- isTRUE(self$options$fill_ridges)

            args <- list(
                orientation = "y",
                # `scale` is the Ridge Height Scale control. geom_density_ridges
                # consumed it; geom_violin takes the equivalent as `width`, and
                # omitting it made the option inert for this plot type.
                width = self$options$scale,
                colour = "black",
                linewidth = if (fill_on) 0.5 else 0.75,
                show.legend = if (fill_on && has_fill) (self$options$show_fill_legend %||% TRUE) else FALSE
            )
            if (fill_on) {
                args$mapping <- if (has_fill) aes(fill = fill) else aes(fill = y)
                args$alpha <- self$options$alpha
            } else {
                args$fill <- NA
            }

            # .calculateBandwidth returns NULL for "nrd0" (meaning: use the geom default);
            # geom_violin has no NULL default, so only pass bw when we have a number.
            bw <- private$.calculateBandwidth(data)
            if (!is.null(bw))
                args$bw <- bw

            if (isTRUE(private$.option("add_quantiles"))) {
                if (utils::packageVersion("ggplot2") >= "4.0.0") {
                    args$quantiles <- private$.quantileValues()
                    # geom_violin defaults quantile.linetype to 0 ("do not draw"), so passing
                    # `quantiles` alone computes them and shows nothing. Measured: identical
                    # PNG md5 with and without `quantiles` until linetype is set.
                    args$quantile.linetype <- 1
                } else {
                    # ggplot2 3.5 knows neither argument and drops them as unknown parameters.
                    args$draw_quantiles <- private$.quantileValues()
                }
            }

            p <- ggplot(data, aes(x = x, y = y)) +
                do.call(ggplot2::geom_violin, args)

            # Apply color palette only when violins are filled
            if (fill_on) {
                p <- private$.applyColorPalette(p, data = data)
            }

            return(p)
        },
        
        .calculateBandwidth = function(x = NULL, emit_notice = TRUE) {
            method <- self$options$bandwidth
            if (method == "custom") {
                return(self$options$bandwidth_value)
            }
            if (!(method %in% c("nrd", "SJ"))) {
                return(NULL)  # nrd0 -> use ggridges default
            }

            # Compute per-group joint bandwidth (mirroring ggridges::stat_density_ridges)
            # instead of pooling across groups, which inflates bandwidth on separated groups.
            # Accepts either a prepared plot_data data.frame or a plain numeric vector.
            calc_one <- function(v) {
                v <- v[is.finite(v)]
                if (length(v) < 2L) return(list(bw = NA_real_, fallback = FALSE))
                used_fb_one <- FALSE
                bw <- if (method == "nrd") {
                    stats::bw.nrd(v)
                } else {
                    # module audit 2026-12-07 [LOW]: the fallback notice names nrd0, so an
                    # SJ error falls back to nrd0 too (it used bw.nrd, Scott's rule).
                    tryCatch(stats::bw.SJ(v), error = function(e) {
                        used_fb_one <<- TRUE
                        stats::bw.nrd0(v)
                    })
                }
                if (is.finite(bw) && bw > 0) {
                    return(list(bw = bw, fallback = used_fb_one))
                }
                bw_fb <- stats::bw.nrd0(v)
                if (is.finite(bw_fb) && bw_fb > 0) {
                    return(list(bw = bw_fb, fallback = TRUE))
                }
                list(bw = NA_real_, fallback = FALSE)
            }

            if (is.data.frame(x) && "x" %in% names(x) && "y" %in% names(x)) {
                is_grad <- identical(private$.option("plot_type"), "density_ridges_gradient")
                grp_cols <- c("y",
                              if (!is_grad && "fill" %in% names(x)) "fill",
                              if ("facet" %in% names(x)) "facet")
                grp_key <- interaction(x[grp_cols], drop = TRUE)
                parts <- split(x$x, grp_key)
            } else {
                parts <- list(x)
            }

            res_list <- lapply(parts, calc_one)
            bws <- vapply(res_list, function(r) r$bw, numeric(1))
            used_fb <- any(vapply(res_list, function(r) isTRUE(r$fallback), logical(1)))
            valid_bws <- bws[is.finite(bws) & bws > 0]

            if (length(valid_bws) > 0L) {
                bw_joint <- mean(valid_bws)
                if (used_fb && isTRUE(emit_notice)) {
                    private$.addNotice(
                        'WARNING', .("Bandwidth fallback applied"),
                        .fmt(.("Bandwidth method '{method}' failed or yielded a non-positive bandwidth in one or more groups (e.g., zero IQR from tied/zero-inflated values). Fell back to Silverman's nrd0 rule where needed (joint bw={bw})."),
                             method = method, bw = round(bw_joint, 4))
                    )
                }
                return(bw_joint)
            }
            return(NULL)
        },
        
        .applyColorPalette = function(p, data = NULL) {
            palette <- private$.option("color_palette")
            
            # Determine legend title
            legend_title <- if (!is.null(self$options$fill_var)) {
                self$options$fill_var
            } else {
                self$options$y_var
            }
            
            # scale_fill_manual() is a HARD ERROR when the palette is shorter than the number
            # of levels -- "Insufficient values in manual scale. 7 needed but only 6 provided"
            # -- and it takes the whole figure with it, not just the colours. The built-in
            # colourblind-safe palette holds 6 and the shipped custom_colors default holds 4,
            # so a 7-group comparison (or a 5-group one on the custom palette) produced no plot
            # at all, while the About panel advertises support for about ten groups.
            # Interpolating keeps every palette usable at any number of levels.
            n_levels <- tryCatch({
                if (is.data.frame(data)) {
                    col_nm <- if (!is.null(self$options$fill_var) && "fill" %in% names(data)) "fill" else "y"
                    length(unique(stats::na.omit(data[[col_nm]])))
                } else {
                    fv <- if (!is.null(self$options$fill_var)) self$options$fill_var else self$options$y_var
                    length(unique(stats::na.omit(self$data[[fv]])))
                }
            }, error = function(e) 0L)
            stretch <- function(cols) {
                cols <- cols[nzchar(cols)]
                if (length(cols) == 0) return(private$.CLINICAL_CB_SAFE_COLORS)
                if (n_levels > length(cols))
                    grDevices::colorRampPalette(cols)(n_levels)
                else cols
            }
            valid_colors <- function(cols) {
                cols <- cols[nzchar(cols)]
                ok <- vapply(cols, function(cl) {
                    tryCatch({ grDevices::col2rgb(cl); TRUE }, error = function(e) FALSE)
                }, logical(1))
                cols[ok]
            }

            if (palette == "custom") {
                raw_colors <- trimws(strsplit(self$options$custom_colors, ",")[[1]])
                colors <- valid_colors(raw_colors)
                if (length(colors) == 0L) {
                    private$.addNotice(
                        'WARNING', .("Invalid custom colors ignored"),
                        .("None of the custom colors were valid R color names or hex codes; using the clinical colorblind-safe palette instead.")
                    )
                    colors <- private$.CLINICAL_CB_SAFE_COLORS
                } else if (length(colors) < length(raw_colors[nzchar(raw_colors)])) {
                    private$.addNotice(
                        'WARNING', .("Some custom colors ignored"),
                        .("One or more invalid color specifications were omitted from Custom Colors.")
                    )
                }
                p <- p + scale_fill_manual(values = stretch(colors), name = legend_title, aesthetics = c("fill", "colour"))
            } else if (palette == "clinical_colorblind") {
                # Clinical colorblind-safe palette
                p <- p + scale_fill_manual(values = stretch(private$.CLINICAL_CB_SAFE_COLORS), name = legend_title, aesthetics = c("fill", "colour"))
            } else if (palette %in% c("viridis", "plasma", "inferno", "magma")) {
                if (requireNamespace("viridis", quietly = TRUE)) {
                    p <- p + scale_fill_viridis_d(option = tolower(palette), name = legend_title, aesthetics = c("fill", "colour"))
                } else {
                    # Use constant instead of hardcoded values
                    p <- p + scale_fill_manual(values = stretch(private$.VIRIDIS_FALLBACK), name = legend_title, aesthetics = c("fill", "colour"))
                }
            } else if (palette %in% c("Set1", "Set2", "Dark2", "Paired")) {
                # Use RColorBrewer palettes, interpolating smoothly when n_levels exceeds brewer maxcolors
                if (requireNamespace("RColorBrewer", quietly = TRUE)) {
                    max_n <- RColorBrewer::brewer.pal.info[palette, "maxcolors"]
                    if (n_levels > max_n) {
                        base_cols <- RColorBrewer::brewer.pal(max_n, palette)
                        p <- p + scale_fill_manual(values = stretch(base_cols), name = legend_title, aesthetics = c("fill", "colour"))
                    } else {
                        p <- p + scale_fill_brewer(palette = palette, name = legend_title, aesthetics = c("fill", "colour"))
                    }
                } else {
                    # Fallback to clinical colors
                    p <- p + scale_fill_manual(values = stretch(private$.CLINICAL_CB_SAFE_COLORS), name = legend_title, aesthetics = c("fill", "colour"))
                }
            } else {
                # Default to clinical colorblind-safe palette
                p <- p + scale_fill_manual(values = stretch(private$.CLINICAL_CB_SAFE_COLORS), name = legend_title, aesthetics = c("fill", "colour"))
            }
            
            return(p)
        },
        
        .applyTheme = function(p, ggtheme = NULL) {
            theme_style <- private$.option("theme_style")
            
            if (theme_style == "theme_ridges") {
                p <- p + ggridges::theme_ridges(grid = self$options$grid_lines)
            } else if (theme_style == "jamovi") {
                # Theme elements only: jamovi's ggtheme also carries colour scales, which
                # would replace the palette chosen here.
                th <- if (inherits(ggtheme, "theme")) list(ggtheme)
                      else Filter(function(el) inherits(el, "theme"), as.list(ggtheme))
                p <- p + (if (length(th) > 0L) th else theme_minimal())
            } else if (theme_style == "theme_minimal") {
                p <- p + theme_minimal()
            } else if (theme_style == "theme_classic") {
                p <- p + theme_classic()
            } else if (theme_style == "theme_dark") {
                # Create a dark theme
                p <- p + theme_minimal() +
                    theme(
                        plot.background = element_rect(fill = "#2E2E2E", color = NA),
                        panel.background = element_rect(fill = "#2E2E2E", color = NA),
                        panel.grid.major = element_line(color = "#555555", linewidth = 0.3),
                        panel.grid.minor = element_line(color = "#444444", linewidth = 0.2),
                        text = element_text(color = "#E0E0E0"),
                        axis.text = element_text(color = "#E0E0E0"),
                        axis.title = element_text(color = "#E0E0E0"),
                        legend.background = element_rect(fill = "#2E2E2E", color = NA),
                        legend.text = element_text(color = "#E0E0E0"),
                        legend.title = element_text(color = "#E0E0E0")
                    )
            } else if (theme_style == "theme_pubr") {
                p <- p + theme_minimal() +
                    theme(
                        panel.border = element_rect(fill = NA, color = "black"),
                        axis.line = element_line(color = "black")
                    )
            }

            # Honor grid_lines consistently across all themes (theme_ridges handles it natively)
            if (theme_style != "theme_ridges") {
                if (!isTRUE(self$options$grid_lines)) {
                    p <- p + theme(
                        panel.grid.major = element_blank(),
                        panel.grid.minor = element_blank()
                    )
                } else if (theme_style == "theme_classic") {
                    p <- p + theme(
                        panel.grid.major = element_line(color = "grey85", linewidth = 0.3)
                    )
                }
            }
            
            # Apply additional theme modifications
            if (self$options$expand_panels) {
                p <- p + theme(
                    plot.margin = margin(0, 0, 0, 0),
                    panel.spacing = unit(0, "lines")
                )
            }

            # Set legend position (use .option to respect overrides)
            p <- p + theme(legend.position = private$.option("legend_position"))

            return(p)
        },
        
        .applyLabels = function(p) {
            x_label <- if (self$options$x_label != "") self$options$x_label else self$options$x_var
            y_label <- if (self$options$y_label != "") self$options$y_label else self$options$y_var
            
            p <- p + labs(
                x = x_label,
                y = y_label,
                title = if (self$options$plot_title != "") self$options$plot_title else NULL,
                subtitle = if (self$options$plot_subtitle != "") self$options$plot_subtitle else NULL,
                caption = if (self$options$plot_caption != "") self$options$plot_caption else NULL
            )
            
            return(p)
        },
        
        # One row per Y level, laid out in .init() and filled in .run(). Fill and Facet are often nested in Y,
        # so which combinations exist is only known from the data; those rows are still added in .run().
        .layoutStatistics = function() {
            crossed <- setdiff(c(self$options$fill_var, self$options$facet_var), self$options$y_var)
            if (length(crossed) > 0L) return(NULL)
            lvls <- levels(private$.cleanFactor(self$data[[self$options$y_var]]))
            labels <- lvls
            if (!is.null(self$options$fill_var)) labels <- paste0(labels, " [", lvls, "]")
            if (!is.null(self$options$facet_var) &&
                !identical(self$options$facet_var, self$options$fill_var))
                labels <- paste0(labels, " (", lvls, ")")
            .layoutRows(self$results$statistics, seq_along(lvls),
                        lapply(labels, function(lab) list(group = .safeCellText(lab))))
            stats::setNames(labels, lvls)
        },

        # Pairs of Y levels, laid out like the statistics rows. NULL with Fill or Facet: which strata
        # exist, and which groups are in them, is only known from the data.
        # rows-in-run: tests strata of Fill and Facet, and the groups in each, are found in the data
        .layoutTests = function() {
            crossed <- setdiff(c(self$options$fill_var, self$options$facet_var), self$options$y_var)
            if (length(crossed) > 0L || !isTRUE(private$.option("show_stats"))) return(NULL)
            lvls <- levels(private$.cleanFactor(self$data[[self$options$y_var]]))
            if (length(lvls) < 2L || choose(length(lvls), 2) > 200) return(NULL)
            pairs <- utils::combn(lvls, 2, simplify = FALSE)
            .layoutRows(self$results$tests, seq_along(pairs), lapply(pairs, function(p)
                list(comparison = .safeCellText(private$.comparisonLabel(p[1], p[2])))))
            pairs
        },

        .generateStatistics = function(data) {
            stats_table <- self$results$statistics

            # addRow() does not reject a rowKey the table already holds, so rows that are not laid out
            # beforehand have to be emptied first, or a rerun adds a second set (and asDF then
            # throws "duplicate 'row.names' are not allowed").
            laid_out <- private$.layoutStatistics()
            if (is.null(laid_out)) .deleteTableRows(stats_table)

            # Build grouping variables: always include y, optionally add fill and facet
            grouping_vars <- "y"
            if (!is.null(self$options$fill_var) && "fill" %in% names(data)) {
                grouping_vars <- c(grouping_vars, "fill")
            }
            if (!is.null(self$options$facet_var) && "facet" %in% names(data) &&
                !identical(self$options$facet_var, self$options$fill_var)) {
                grouping_vars <- c(grouping_vars, "facet")
            }

            # Calculate statistics for each combination of grouping variables
            stats <- data %>%
                group_by(across(all_of(grouping_vars))) %>%
                summarise(
                    n = n(),
                    mean = mean(x, na.rm = TRUE),
                    sd = sd(x, na.rm = TRUE),
                    median = median(x, na.rm = TRUE),
                    q1 = quantile(x, 0.25, na.rm = TRUE),
                    q3 = quantile(x, 0.75, na.rm = TRUE),
                    min = min(x, na.rm = TRUE),
                    max = max(x, na.rm = TRUE),
                    .groups = "drop"
                )

            # Populate table
            for (i in seq_len(nrow(stats))) {
                private$.checkpoint()

                # Build group label from all grouping variables
                group_label <- as.character(stats$y[i])
                if ("fill" %in% names(stats)) {
                    group_label <- paste0(group_label, " [", stats$fill[i], "]")
                }
                if ("facet" %in% names(stats)) {
                    group_label <- paste0(group_label, " (", stats$facet[i], ")")
                }

                .fillRow(stats_table,
                    rowKey = if (is.null(laid_out)) i else match(as.character(stats$y[i]), names(laid_out)),
                    values = private$.blankNA(list(
                        # module audit 2026-12-07 [LOW]: cells are parsed as HTML ("<LOD" rendered blank)
                        group = .safeCellText(group_label),
                        n = stats$n[i],
                        mean = stats$mean[i],
                        sd = stats$sd[i],
                        median = stats$median[i],
                        q1 = stats$q1[i],
                        q3 = stats$q3[i],
                        min = stats$min[i],
                        max = stats$max[i]
                    ))
                )
            }
            for (key in which(!names(laid_out) %in% as.character(stats$y)))
                .blankRow(stats_table, key, list(group = .safeCellText(laid_out[[key]])), "group",
                          .("This group has no usable values."))
            # module audit 2026-12-07 [LOW]: say why an n = 1 SD cell is blank.
            stats_table$setNote("n1_sd", if (any(stats$n < 2L))
                .("SD is not estimable for groups with n = 1 (left blank).") else NULL, init = FALSE)
        },

        # Helper method: Perform a single statistical test with proper warnings
        .performSingleTest = function(data1, data2, group1, group2, stratum_label = "") {
            test_type <- private$.option("test_type")
            statistic <- NA
            p_value <- NA
            ci_lower <- NA
            ci_upper <- NA
            test_method <- ""
            warning_msg <- NULL

            # Guard for insufficient observations
            if (length(data1) < 2 || length(data2) < 2) {
                warning_msg <- .fmt(
                    .("Insufficient observations for comparison {first} vs {second}{stratum}. Need at least 2 observations per group."),
                    first = group1, second = group2,
                    stratum = if (nzchar(stratum_label)) paste0(" (", stratum_label, ")") else "")
                private$.testWarnings <- c(private$.testWarnings, warning_msg)
                return(list(
                    comparison = private$.comparisonLabel(group1, group2, stratum_label),
                    statistic = NA,
                    p_value = NA,
                    ci_lower = NA,
                    ci_upper = NA,
                    effect_size = NA,
                    effect_ci_lower = NA,
                    effect_ci_upper = NA,
                    # NOT test_type: that is the option VALUE ("parametric"), which read as a
                    # test name in the Method column of a row where no test was run.
                    test_method = .("not testable (n < 2)"),
                    warning = warning_msg
                ))
            }

            # A pair where BOTH groups are constant kills t.test() with "data are essentially
            # constant". shapiro.test() also errors (swallowed by the tryCatch below) and
            # Levene returns NaN, so nothing upstream catches it and the bare t.test() at the
            # end of the parametric branch throws. .generateTests() is called from .run()
            # before the plot is built, so the exception cost the ridge plot as well as the
            # table. Return an explicit NA row instead.
            if (stats::var(data1) == 0 && stats::var(data2) == 0 &&
                (test_type != "nonparametric" || length(unique(c(data1, data2))) == 1)) {
                warning_msg <- .fmt(
                    .("Comparison {first} vs {second}{stratum}: every value is identical within both groups, so there is no variability to test."),
                    first = group1, second = group2,
                    stratum = if (nzchar(stratum_label)) paste0(" (", stratum_label, ")") else "")
                private$.testWarnings <- c(private$.testWarnings, warning_msg)
                return(list(
                    comparison = private$.comparisonLabel(group1, group2, stratum_label),
                    statistic = NA, p_value = NA, ci_lower = NA, ci_upper = NA,
                    effect_size = NA, effect_ci_lower = NA, effect_ci_upper = NA,
                    test_method = .("not testable (no variability)"),
                    warning = warning_msg
                ))
            }

            if (test_type == "parametric") {
                assumption_violations <- c()
                fmt_p_diag <- function(p) if (p < 0.001) "<0.001" else sprintf("=%.3f", p)

                # Normality checks
                if (length(data1) >= 3 && length(data1) <= 500) {
                    sw1 <- tryCatch(shapiro.test(data1), error = function(e) NULL)
                    if (!is.null(sw1) && !is.na(sw1$p.value) && sw1$p.value < 0.05) {
                        assumption_violations <- c(assumption_violations, .fmt(
                            .("{group} non-normal (Shapiro p{p})"),
                            group = group1, p = fmt_p_diag(sw1$p.value)))
                    }
                }
                if (length(data2) >= 3 && length(data2) <= 500) {
                    sw2 <- tryCatch(shapiro.test(data2), error = function(e) NULL)
                    if (!is.null(sw2) && !is.na(sw2$p.value) && sw2$p.value < 0.05) {
                        assumption_violations <- c(assumption_violations, .fmt(
                            .("{group} non-normal (Shapiro p{p})"),
                            group = group2, p = fmt_p_diag(sw2$p.value)))
                    }
                }

                # Variance check
                if (requireNamespace("car", quietly = TRUE)) {
                    df_lv <- data.frame(
                        val = c(data1, data2),
                        grp = factor(rep(c("g1", "g2"), c(length(data1), length(data2))))
                    )
                    lv <- tryCatch(car::leveneTest(val ~ grp, data = df_lv, center = median), error = function(e) NULL)
                    if (!is.null(lv) && !is.na(lv$`Pr(>F)`[1]) && lv$`Pr(>F)`[1] < 0.05) {
                        # Recorded for the user, but deliberately NOT a reason to switch tests.
                        # t.test() is called below without var.equal, so it is already Welch,
                        # which is valid under unequal variances - that is the entire point of
                        # Welch. Switching to Wilcoxon instead makes matters worse, because
                        # Wilcoxon assumes equal shape/spread to test locations: simulated under
                        # a true null with n = 40 (sd 1) vs n = 10 (sd 4), 3000 replicates,
                        # Wilcoxon rejects at 0.146 against a nominal 0.05 while Welch holds at
                        # 0.0487. Only non-normality is grounds for the rank-based switch.
                        variance_note <- .fmt(
                            .("Variance heterogeneity (Levene p{p}); handled by Welch's t-test"),
                            p = fmt_p_diag(lv$`Pr(>F)`[1]))
                    }
                }

                if (exists("variance_note", inherits = FALSE) && !is.null(variance_note)) {
                    private$.assumptionNotes <- unique(c(private$.assumptionNotes,
                        paste0(private$.comparisonLabel(group1, group2, stratum_label),
                               ": ", variance_note)))
                }

                # A failed normality check is REPORTED, not acted on: selecting the test
                # from a diagnostic p-value inflates the type-I error of the test finally
                # reported. Welch's t-test is run either way; .generateTests summarises the
                # flagged comparisons in one notice (one per comparison floods the panel).
                if (length(assumption_violations) > 0) {
                    private$.assumptionSwitches <- c(
                        private$.assumptionSwitches,
                        paste0(
                            private$.comparisonLabel(group1, group2, stratum_label),
                            ": ", paste(assumption_violations, collapse = "; ")
                        )
                    )
                }

                test_result <- tryCatch(t.test(data1, data2), error = function(e) e)
                if (inherits(test_result, "error")) {
                    statistic <- NA_real_
                    p_value <- NA_real_
                    ci_lower <- NA_real_
                    ci_upper <- NA_real_
                    test_method <- .("not testable (Welch t-test failed)")
                    private$.testWarnings <- c(private$.testWarnings, .fmt(
                        .("Comparison {first} vs {second}{stratum}: Welch's t-test could not be computed ({err})."),
                        first = group1, second = group2, err = conditionMessage(test_result),
                        stratum = if (nzchar(stratum_label)) paste0(" (", stratum_label, ")") else ""))
                } else {
                    statistic <- test_result$statistic
                    p_value <- test_result$p.value
                    ci_lower <- test_result$conf.int[1]
                    ci_upper <- test_result$conf.int[2]
                    test_method <- .("Welch t-test")
                }

            } else if (test_type == "nonparametric") {
                test_result <- tryCatch(wilcox.test(data1, data2, conf.int = TRUE), error = function(e) e)
                if (inherits(test_result, "error")) {
                    statistic <- NA_real_
                    p_value <- NA_real_
                    ci_lower <- NA_real_
                    ci_upper <- NA_real_
                    test_method <- .("not testable (Wilcoxon failed)")
                    private$.testWarnings <- c(private$.testWarnings, .fmt(
                        .("Comparison {first} vs {second}{stratum}: Wilcoxon test could not be computed ({err})."),
                        first = group1, second = group2, err = conditionMessage(test_result),
                        stratum = if (nzchar(stratum_label)) paste0(" (", stratum_label, ")") else ""))
                } else {
                    statistic <- test_result$statistic
                    p_value <- test_result$p.value
                    ci_lower <- if (!is.null(test_result$conf.int) && is.finite(test_result$conf.int[1])) test_result$conf.int[1] else NA_real_
                    ci_upper <- if (!is.null(test_result$conf.int) && is.finite(test_result$conf.int[2])) test_result$conf.int[2] else NA_real_
                    test_method <- .("Wilcoxon")
                }

            } else if (test_type == "robust") {
                # CRITICAL FIX: Warn if WRS2 unavailable instead of silent fallback
                if (requireNamespace("WRS2", quietly = TRUE)) {
                    # WRS2::yuen requires formula interface; grp level 1 = g1 (data1), level 2 = g2 (data2)
                    df_robust <- data.frame(
                        val = c(data1, data2),
                        grp = factor(rep(c("g1", "g2"), c(length(data1), length(data2))), levels = c("g1", "g2"))
                    )
                    test_result <- tryCatch(WRS2::yuen(val ~ grp, data = df_robust), error = function(e) e)
                    if (inherits(test_result, "error")) {
                        statistic <- NA_real_
                        p_value <- NA_real_
                        ci_lower <- NA_real_
                        ci_upper <- NA_real_
                        test_method <- .("not testable (Yuen failed)")
                        private$.testWarnings <- c(private$.testWarnings, .fmt(
                            .("Comparison {first} vs {second}{stratum}: Yuen's robust test could not be computed ({err})."),
                            first = group1, second = group2, err = conditionMessage(test_result),
                            stratum = if (nzchar(stratum_label)) paste0(" (", stratum_label, ")") else ""))
                    } else {
                        raw_stat <- as.numeric(test_result$test)
                        raw_p    <- as.numeric(test_result$p.value)
                        raw_diff <- as.numeric(test_result$diff)
                        if (!is.finite(raw_stat) || !is.finite(raw_p)) {
                            statistic <- NA_real_
                            p_value <- NA_real_
                            ci_lower <- NA_real_
                            ci_upper <- NA_real_
                            test_method <- .("not testable (zero trimmed variance)")
                            private$.testWarnings <- c(private$.testWarnings, .fmt(
                                .("Comparison {first} vs {second}{stratum}: zero Winsorized variance after 20% trimming; Yuen's test is undefined."),
                                first = group1, second = group2,
                                stratum = if (nzchar(stratum_label)) paste0(" (", stratum_label, ")") else ""))
                        } else {
                            # WRS2::yuen()$test returns unsigned abs(t); restore contrast direction sign
                            # matching Welch's t-test (group1 < group2 => negative statistic).
                            statistic <- if (!is.na(raw_diff) && raw_diff < 0) -abs(raw_stat) else abs(raw_stat)
                            p_value <- raw_p
                            ci_lower <- test_result$conf.int[1]
                            ci_upper <- test_result$conf.int[2]
                            test_method <- .("Yuen (robust)")
                        }
                    }
                } else {
                    # Fallback with warning
                    test_result <- tryCatch(t.test(data1, data2), error = function(e) e)
                    if (inherits(test_result, "error")) {
                        statistic <- NA_real_
                        p_value <- NA_real_
                        ci_lower <- NA_real_
                        ci_upper <- NA_real_
                        test_method <- .("not testable (WRS2 unavailable)")
                    } else {
                        statistic <- test_result$statistic
                        p_value <- test_result$p.value
                        ci_lower <- test_result$conf.int[1]
                        ci_upper <- test_result$conf.int[2]
                        test_method <- .("Welch t-test (WRS2 unavailable)")
                    }

                    private$.addNotice('WARNING', .("WRS2 Package Unavailable"), .fmt(
                        .("WRS2 is unavailable for the robust test. Falling back to Welch's t-test for comparison {first} vs {second}{stratum}."),
                        first = group1, second = group2,
                        stratum = if (nzchar(stratum_label)) paste0(" (", stratum_label, ")") else ""))
                }

            } else if (test_type == "bayes") {
                # CRITICAL FIX: Implement Bayesian test or warn
                if (requireNamespace("BayesFactor", quietly = TRUE)) {
                    # Use BayesFactor for Bayesian t-test
                    bf_result <- tryCatch({
                        BayesFactor::ttestBF(x = data1, y = data2)
                    }, error = function(e) NULL)

                    if (!is.null(bf_result)) {
                        bf_log <- as.numeric(bf_result@bayesFactor$bf)
                        bf_val <- exp(bf_log)
                        if (!is.finite(bf_val)) {
                            statistic <- NA_real_
                            private$.testWarnings <- c(private$.testWarnings, .fmt(
                                .("Comparison {first} vs {second}{stratum}: Bayes factor exceeds floating-point range (log BF10 = {logbf}, BF10 > 1e300; overflow prevented)."),
                                first = group1, second = group2, logbf = sprintf("%.1f", bf_log),
                                stratum = if (nzchar(stratum_label)) paste0(" (", stratum_label, ")") else ""))
                        } else {
                            statistic <- bf_val
                        }
                        p_value <- NA  # Bayesian inference doesn't use p-values
                        ci_lower <- NA
                        ci_upper <- NA
                        test_method <- .("Bayesian t-test (BF10)")
                    } else {
                        statistic <- NA
                        p_value <- NA
                        ci_lower <- NA
                        ci_upper <- NA
                        test_method <- .("Bayesian (failed)")

                        private$.addNotice('WARNING', .("Bayesian Test Failed"), .fmt(
                            .("Bayesian test failed for {first} vs {second}."), first = group1, second = group2))
                    }
                } else {
                    statistic <- NA
                    p_value <- NA
                    ci_lower <- NA
                    ci_upper <- NA
                    test_method <- .("Bayesian (unavailable)")

                    private$.addNotice('WARNING', .("BayesFactor Package Unavailable"), .fmt(
                        .("BayesFactor is unavailable. Cannot perform the Bayesian test for {first} vs {second}."),
                        first = group1, second = group2))
                }

            } else {
                private$.addNotice('WARNING', .("Unknown Test Type"), .fmt(
                    .("Unknown test type '{type}' for {first} vs {second}."),
                    type = test_type, first = group1, second = group2))
            }

            # Calculate effect size with proper CIs
            effect_result <- private$.calculateEffectSizeWithCI(data1, data2)
            if (!is.null(effect_result$warning)) {
                private$.effectSizeWarnings <- c(private$.effectSizeWarnings, paste0(
                    private$.comparisonLabel(group1, group2, stratum_label), ": ", effect_result$warning))
            }

            # Build comparison label
            comparison_label <- private$.comparisonLabel(group1, group2, stratum_label)

            return(list(
                comparison = comparison_label,
                statistic = statistic,
                p_value = p_value,
                ci_lower = ci_lower,
                ci_upper = ci_upper,
                effect_size = effect_result$effect_size,
                effect_ci_lower = effect_result$ci_lower,
                effect_ci_upper = effect_result$ci_upper,
                test_method = test_method
            ))
        },

        # Helper method: Calculate effect size using effectsize package (robust and validated)
        .calculateEffectSizeWithCI = function(data1, data2) {
            effsize_type <- private$.option("effsize_type")
            effect_size <- NA
            ci_lower <- NA
            ci_upper <- NA
            warning_msg <- NULL

            n1 <- length(data1)
            n2 <- length(data2)

            # Check minimum sample sizes
            if (n1 < 3 || n2 < 3) {
                return(list(
                    effect_size = NA,
                    ci_lower = NA,
                    ci_upper = NA,
                    warning = .fmt(
                        .("Insufficient sample size for effect size (n1={first}, n2={second}). Minimum 3 observations per group required."),
                        first = n1, second = n2)
                ))
            }

            # Guard zero within-group variance for standardized/ANOVA effect sizes
            # (prevents silent -Inf/Inf/NaN when nonparametric mode runs on two constant different groups)
            if (effsize_type %in% c("d", "g", "eta", "omega") &&
                stats::var(data1) == 0 && stats::var(data2) == 0) {
                return(list(
                    effect_size = NA_real_,
                    ci_lower = NA_real_,
                    ci_upper = NA_real_,
                    warning = .fmt(.("Zero within-group variance in both groups; {effect} effect size is undefined."),
                                   effect = effsize_type)
                ))
            }

            # Use effectsize package for robust, validated calculations
            tryCatch({
                if (effsize_type == "d") {
                    # Unpooled (Welch-compatible) Cohen's d (Delacre et al., 2021): preserves
                    # duality with Welch's t-test and nominal 95% CI coverage under unequal variances.
                    if (requireNamespace("effectsize", quietly = TRUE)) {
                        result <- suppressMessages(
                            effectsize::cohens_d(data1, data2, pooled_sd = FALSE, ci = 0.95))
                        effect_size <- as.numeric(result$Cohens_d)
                        ci_lower <- result$CI_low
                        ci_upper <- result$CI_high
                    } else {
                        warning_msg <- .("effectsize package not available for Cohen's d")
                    }

                } else if (effsize_type == "g") {
                    # Unpooled (Welch-compatible) Hedges' g (Delacre et al., 2021)
                    if (requireNamespace("effectsize", quietly = TRUE)) {
                        result <- suppressMessages(
                            effectsize::hedges_g(data1, data2, pooled_sd = FALSE, ci = 0.95))
                        effect_size <- as.numeric(result$Hedges_g)
                        ci_lower <- result$CI_low
                        ci_upper <- result$CI_high
                    } else {
                        warning_msg <- .("effectsize package not available for Hedges' g")
                    }

                } else if (effsize_type == "eta") {
                    # Welch-compatible one-way eta squared via Welch F = t_Welch^2 with Welch df
                    # (preserves duality with Welch's t-test and nominal CI coverage under heteroscedasticity;
                    # also handles one zero-variance group cleanly unlike stats::oneway.test()).
                    if (requireNamespace("effectsize", quietly = TRUE)) {
                        wt <- stats::t.test(data1, data2, var.equal = FALSE)
                        f_w <- as.numeric(wt$statistic)^2
                        df_err <- as.numeric(wt$parameter)
                        result <- suppressMessages(
                            effectsize::F_to_eta2(f = f_w, df = 1, df_error = df_err,
                                                  ci = 0.95, alternative = "two.sided"))
                        effect_size <- as.numeric(result$Eta2_partial)
                        ci_lower <- result$CI_low
                        ci_upper <- result$CI_high
                    } else {
                        warning_msg <- .("effectsize package not available for Eta squared")
                    }

                } else if (effsize_type == "omega") {
                    # Welch-compatible one-way omega squared via Welch F = t_Welch^2 with Welch df
                    if (requireNamespace("effectsize", quietly = TRUE)) {
                        wt <- stats::t.test(data1, data2, var.equal = FALSE)
                        f_w <- as.numeric(wt$statistic)^2
                        df_err <- as.numeric(wt$parameter)
                        result <- suppressMessages(
                            effectsize::F_to_omega2(f = f_w, df = 1, df_error = df_err,
                                                    ci = 0.95, alternative = "two.sided"))
                        effect_size <- as.numeric(result$Omega2_partial)
                        ci_lower <- result$CI_low
                        ci_upper <- result$CI_high
                    } else {
                        warning_msg <- .("effectsize package not available for Omega squared")
                    }

                } else if (effsize_type == "cliff_delta") {
                    # Cliff's Delta (exact rank-based computation)
                    effect_size <- private$.calculateCliffsDelta(data1, data2)

                    # Stratified BCa bootstrap 95% CI for Cliff's Delta (falls back to percentile
                    # if BCa cannot be computed; uses Newcombe 2006 Method 5 analytical score bound
                    # on complete separation |delta| == 1 rather than a degenerate zero-width CI).
                    if (requireNamespace("boot", quietly = TRUE)) {
                        boot_fn <- function(data, indices) {
                            d1 <- data[indices[indices <= n1]]
                            d2 <- data[indices[indices > n1]]
                            private$.calculateCliffsDelta(d1, d2)
                        }
                        boot_result <- tryCatch({
                            withr::local_seed(self$options$seed)
                            boot::boot(c(data1, data2), boot_fn, R = 1000,
                                       strata = factor(rep(1:2, c(n1, n2))))
                        }, error = function(e) NULL)

                        if (!is.null(boot_result)) {
                            t_finite <- boot_result$t[is.finite(boot_result$t)]
                            if (length(unique(t_finite)) <= 1L) {
                                if (is.finite(effect_size) && abs(effect_size) == 1) {
                                    # Complete separation: non-parametric bootstrap has zero variance;
                                    # apply Newcombe (2006) Method 5 score bound on theta = (1+delta)/2.
                                    bci <- private$.cliffBoundaryCI(n1, n2, effect_size, conf = 0.95)
                                    ci_lower <- bci[["lower"]]
                                    ci_upper <- bci[["upper"]]
                                    warning_msg <- .fmt(
                                        .("Complete separation (Cliff's delta = {delta}); bootstrap replicates were constant, so a Newcombe (2006) Method 5 score boundary 95% CI was used instead of a degenerate zero-width interval."),
                                        delta = sprintf("%.2f", effect_size))
                                } else {
                                    ci_lower <- NA_real_
                                    ci_upper <- NA_real_
                                    warning_msg <- .("Constant bootstrap replicates; Cliff's delta CI could not be estimated.")
                                }
                            } else {
                                ci_result <- tryCatch(
                                    suppressWarnings(boot::boot.ci(boot_result, type = "bca")),
                                    error = function(e) NULL
                                )
                                if (!is.null(ci_result$bca)) {
                                    ci_lower <- max(-1, ci_result$bca[4])
                                    ci_upper <- min(1, ci_result$bca[5])
                                } else {
                                    ci_perc <- tryCatch(
                                        suppressWarnings(boot::boot.ci(boot_result, type = "perc")),
                                        error = function(e) NULL
                                    )
                                    if (!is.null(ci_perc$percent)) {
                                        ci_lower <- ci_perc$percent[4]
                                        ci_upper <- ci_perc$percent[5]
                                    }
                                }
                            }
                        }
                    }

                } else if (effsize_type == "hodges_lehmann") {
                    # Hodges-Lehmann shift (median of pairwise differences)
                    effect_size <- private$.calculateHodgesLehmann(data1, data2)

                    # CI from Wilcoxon test (sanitize non-finite -Inf/Inf bounds to NA)
                    wilcox_result <- suppressWarnings(wilcox.test(data1, data2, conf.int = TRUE))
                    if (!is.null(wilcox_result$conf.int)) {
                        raw_lo <- wilcox_result$conf.int[1]
                        raw_hi <- wilcox_result$conf.int[2]
                        if (is.finite(raw_lo) && is.finite(raw_hi)) {
                            ci_lower <- raw_lo
                            ci_upper <- raw_hi
                        } else {
                            ci_lower <- NA_real_
                            ci_upper <- NA_real_
                            warning_msg <- .("Hodges-Lehmann 95% confidence interval is unbounded or not finite at this sample size/tie pattern.")
                        }
                    }
                }

            }, error = function(e) {
                private$.addNotice('WARNING', .("Effect Size Calculation Error"),
                                  .fmt(.("Error calculating effect size: {error}"), error = conditionMessage(e)))
            })

            return(list(
                effect_size = effect_size,
                ci_lower = ci_lower,
                ci_upper = ci_upper,
                warning = warning_msg
            ))
        },

        # Helper method: Adjust p-values handling NA correctly
        .adjustPValues = function(p_values) {
            p_adjust_method <- private$.option("p_adjust_method")
            if (p_adjust_method == "none") {
                return(p_values)
            }

            # CRITICAL FIX: Handle NA values correctly
            # Apply adjustment only to non-NA values, preserve NA positions
            non_na_indices <- which(!is.na(p_values))

            if (length(non_na_indices) == 0) {
                # All NA, return as is
                return(p_values)
            }

            # Adjust only non-NA p-values
            adjusted <- p_values
            adjusted[non_na_indices] <- p.adjust(p_values[non_na_indices],
                                                 method = p_adjust_method)

            return(adjusted)
        },

        # Missing scalar cells -> "" (jamovi prints a double NA as "NaN"; $asDF still reads NA).
        # module audit 2026-12-07 [LOW]: logical NA (Bayesian p, not-testable and effect-size
        # failure rows) rendered "." because only doubles were blanked; blank every non-character NA.
        .blankNA = function(values) {
            lapply(values, function(v)
                if (length(v) == 1L && !is.character(v) && is.atomic(v) && is.na(v)) "" else v)
        },

        # Helper method: Add test row to table
        .addTestRow = function(tests_table, test_result, adjusted_p, row_key) {
            # Warnings are now handled via jmvcore::Notice API directly where they occur
            # No need to accumulate warnings in HTML

            # An effect size, CI or p-value that is undefined (e.g. zero variance in both groups) is a blank
            # cell (""), not a double NA, which jamovi prints as "NaN". Same for the descriptives table.
            .fillRow(tests_table,
                rowKey = row_key,
                values = private$.blankNA(list(
                    # module audit 2026-12-07 [LOW]: cells are parsed as HTML ("<LOD" rendered blank)
                    comparison = .safeCellText(test_result$comparison),
                    # Method label disambiguates the shared Statistic column: a Bayesian
                    # BF10, a Yuen statistic, a Wilcoxon W and a t all land
                    # in the same numeric column, so name the test that produced it.
                    method = test_result$test_method,
                    statistic = test_result$statistic,
                    p_value = test_result$p_value,
                    p_adjusted = adjusted_p,
                    effect_size = test_result$effect_size,
                    ci_lower = test_result$effect_ci_lower,  # Effect size CI, not test CI
                    ci_upper = test_result$effect_ci_upper   # Effect size CI, not test CI
                ))
            )
        },

        .generateTests = function(data) {
            tests_table <- self$results$tests

            # See .generateStatistics: addRow() accepts duplicate rowKeys, so the table has
            # to be emptied before it is refilled or it accumulates across re-runs.
            .deleteTableRows(tests_table)
            laid_out <- private$.layoutTests()
            # Footnotes documenting effect-size CI methods and random seed when used
            eff_type <- private$.option("effsize_type")
            tests_table$getColumn("effect_size")$setTitle(switch(eff_type,
                d = .("Cohen's d"), g = .("Hedges' g"),
                eta = .("Eta squared (Welch)"), omega = .("Omega squared (Welch)"),
                cliff_delta = .("Cliff's delta"), hodges_lehmann = .("Hodges-Lehmann shift"),
                .("Effect Size")))
            tests_table$setNote("seed", if (identical(eff_type, "cliff_delta"))
                .fmt(.("Cliff's delta 95% CI: stratified BCa bootstrap (R=1000; Newcombe 2006 Method 5 score bound on complete separation). Random seed: {seed}"),
                     seed = self$options$seed), init = FALSE)
            tests_table$setNote("effsize_method",
                if (eff_type %in% c("d", "g"))
                    .("Standardized mean difference uses unpooled SD (Welch-compatible; Delacre et al., 2021) with two-sided 95% non-central t CI.")
                else if (eff_type %in% c("eta", "omega"))
                    .("Variance-explained uses Welch unequal-variance one-way F (t_Welch^2, Welch df) with two-sided 95% non-central F CI (effectsize package; note that two-sided 95% CIs on non-negative F effect sizes can touch 0 when 0.025 < p < 0.05).")
                else if (identical(eff_type, "hodges_lehmann"))
                    .("Hodges-Lehmann shift is the median of all pairwise differences between the two groups, in the units of the measured variable (not standardized), with the Wilcoxon-based 95% CI.")
                else NULL,
                init = FALSE)

            # Reset the assumption-switch accumulator for this run
            private$.assumptionSwitches <- character(0)
            private$.assumptionNotes <- character(0)
            private$.testWarnings <- character(0)
            private$.nTests <- 0L
            private$.effectSizeWarnings <- character(0)

            # Build stratification variables (facet and fill if present).
            #
            # A stratifier that IS the Y variable makes every stratum contain exactly one
            # Y group, so `length(groups) > 1` is never TRUE and the visible Statistical
            # Tests table stays empty while the completion notice still claims tests ran.
            # Ignore such a stratifier (the unstratified pairwise comparison is what the
            # user meant) and say so.
            y_var <- self$options$y_var
            strata_vars <- c()
            redundant_strata <- character(0)
            if (!is.null(self$options$facet_var) && "facet" %in% names(data)) {
                if (identical(self$options$facet_var, y_var))
                    redundant_strata <- c(redundant_strata, "Facet")
                else
                    strata_vars <- c(strata_vars, "facet")
            }
            if (!is.null(self$options$fill_var) && "fill" %in% names(data)) {
                if (identical(self$options$fill_var, y_var))
                    redundant_strata <- c(redundant_strata, "Fill")
                else if (!identical(self$options$fill_var, self$options$facet_var))
                    strata_vars <- c(strata_vars, "fill")
            }
            if (length(redundant_strata) > 0) {
                reuse_msg <- if (length(redundant_strata) == 2L) {
                    .fmt(.("Facet and Fill is the same variable as the Y (grouping) variable '{yVar}', so there is no within-stratum comparison to make. The pairwise comparisons below ignore it and compare the Y groups directly."),
                         yVar = y_var)
                } else if (identical(redundant_strata, "Facet")) {
                    .fmt(.("Facet is the same variable as the Y (grouping) variable '{yVar}', so there is no within-stratum comparison to make. The pairwise comparisons below ignore it and compare the Y groups directly."),
                         yVar = y_var)
                } else {
                    .fmt(.("Fill is the same variable as the Y (grouping) variable '{yVar}', so there is no within-stratum comparison to make. The pairwise comparisons below ignore it and compare the Y groups directly."),
                         yVar = y_var)
                }
                private$.addNotice(
                    'WARNING', .("Grouping variable reused"),
                    reuse_msg
                )
            }

            # Track non-NA p-values so multiplicity warning only fires when >1 frequentist p-value exists
            observed_p_values <- numeric(0)
            reported_tests <- list()

            # If there are strata, perform comparisons within each stratum
            if (length(strata_vars) > 0) {
                # Get all unique combinations of strata in deterministic factor-level order
                strata_combinations <- data %>%
                    dplyr::select(all_of(strata_vars)) %>%
                    distinct() %>%
                    dplyr::arrange(across(all_of(strata_vars)))

                all_test_results <- list()
                all_p_values <- numeric()

                for (s in seq_len(nrow(strata_combinations))) {
                    # Filter data for this stratum
                    stratum_data <- data
                    stratum_label <- ""
                    for (sv in strata_vars) {
                        stratum_val <- strata_combinations[[sv]][s]
                        stratum_data <- stratum_data[stratum_data[[sv]] == stratum_val, ]
                        # module audit 2026-12-07 [LOW]: name the user's variable, not the
                        # internal column ("facet=Male" -> "Sex=Male").
                        sv_name <- if (identical(sv, "facet")) self$options$facet_var else self$options$fill_var
                        stratum_label <- paste0(stratum_label, if(stratum_label != "") " / " else "", sv_name, "=", stratum_val)
                    }

                    # Perform pairwise comparisons within this stratum in factor-level order
                    # (never row-appearance unique() order, so row permutations cannot flip signs)
                    groups <- levels(droplevels(stratum_data$y))
                    if (length(groups) > 1) {
                        comparisons <- combn(groups, 2, simplify = FALSE)

                        for (i in seq_along(comparisons)) {
                            private$.checkpoint(flush = FALSE)
                            group1 <- comparisons[[i]][1]
                            group2 <- comparisons[[i]][2]

                            data1 <- stratum_data$x[stratum_data$y == group1]
                            data2 <- stratum_data$x[stratum_data$y == group2]

                            # Perform test and store results with stratum label
                            test_result <- private$.performSingleTest(data1, data2, group1, group2, stratum_label)
                            all_test_results <- c(all_test_results, list(test_result))
                            all_p_values <- c(all_p_values, test_result$p_value)
                        }
                    }
                }

                observed_p_values <- all_p_values
                reported_tests <- all_test_results

                # Apply p-value adjustment across all tests
                adjusted_p <- private$.adjustPValues(all_p_values)

                # Add rows to table
                for (i in seq_along(all_test_results)) {
                    private$.addTestRow(tests_table, all_test_results[[i]], adjusted_p[i], i)
                }

            } else {
                # No strata: perform pairwise comparisons in deterministic factor-level order
                groups <- levels(droplevels(data$y))
                if (length(groups) > 1) {
                    comparisons <- combn(groups, 2, simplify = FALSE)
                    p_values <- numeric(length(comparisons))
                    test_results <- list()

                    for (i in seq_along(comparisons)) {
                        private$.checkpoint(flush = FALSE)
                        group1 <- comparisons[[i]][1]
                        group2 <- comparisons[[i]][2]

                        data1 <- data$x[data$y == group1]
                        data2 <- data$x[data$y == group2]

                        # Use helper method for single test
                        test_result <- private$.performSingleTest(data1, data2, group1, group2, "")
                        test_results[[i]] <- test_result
                        p_values[i] <- test_result$p_value
                    }

                    observed_p_values <- p_values
                    reported_tests <- test_results

                    # Apply p-value adjustment using helper method
                    adjusted_p <- private$.adjustPValues(p_values)

                    # Add rows to table using helper method
                    keys <- if (is.null(laid_out)) seq_along(comparisons) else match(comparisons, laid_out)
                    for (i in seq_along(test_results)) {
                        private$.addTestRow(tests_table, test_results[[i]], adjusted_p[i], keys[i])
                    }
                }
            }

            private$.nTests <- length(reported_tests)
            absent <- .("At least one of these two groups has no usable values.")
            for (i in which(vapply(laid_out, function(p) !all(p %in% data$y), logical(1))))
                .blankRow(tests_table, i, list(comparison = .safeCellText(
                    private$.comparisonLabel(laid_out[[i]][1], laid_out[[i]][2]))), "comparison", absent)

            # Explain every row that came back blank. These messages were previously built
            # and thrown away, leaving NA statistic/p-value cells with no reason given.
            if (length(private$.testWarnings) > 0) {
                private$.addNotice(
                    'WARNING', .("Some comparisons could not be computed"),
                    paste(unique(private$.testWarnings), collapse = " | ")
                )
            }
            if (length(private$.effectSizeWarnings) > 0) {
                # The entries mix "not computed" with "computed, but the CI method changed or the
                # CI is unbounded" (complete separation, Hodges-Lehmann), so the headline must not
                # claim non-computation (module audit 2026-12-07).
                private$.addNotice(
                    'WARNING', .("Effect size notes for some comparisons"),
                    paste(unique(private$.effectSizeWarnings), collapse = " | ")
                )
            }

            # A visible but empty Statistical Tests table with a cheerful completion notice
            # is worse than no table. Say why it is empty.
            if (private$.nTests == 0L) {
                private$.addNotice(
                    'WARNING', .("No comparisons available"),
                    .fmt(.("No pairwise comparison could be made: at least two groups of '{variable}' are needed within each stratum."),
                         variable = self$options$y_var)
                )
            }

            # Emit a SINGLE summarized notice for all assumption-based auto-switches
            # (rather than one notice per pairwise comparison).
            if (length(private$.assumptionSwitches) > 0) {
                n_switch <- length(private$.assumptionSwitches)
                private$.addNotice(
                    'WARNING',
                    .("Assumption Check Failed"),
                    .fmt(if (n_switch == 1L)
                        .("One comparison was flagged by normality diagnostics. The selected Welch t-test was retained; assess its assumptions and prespecify the estimand rather than selecting tests from diagnostic p-values: {details}")
                    else .("{count} comparisons were flagged by normality diagnostics. The selected Welch t-test was retained; assess its assumptions and prespecify the estimand rather than selecting tests from diagnostic p-values: {details}"),
                        count = n_switch, details = paste(private$.assumptionSwitches, collapse = " | "))
                )
            }

            # Report variance heterogeneity where it was found. It no longer switches the test
            # (Welch already handles it), but the user should still know.
            if (length(private$.assumptionNotes) > 0) {
                private$.addNotice(
                    'INFO', .("Unequal variances (handled by Welch)"),
                    .fmt(if (length(private$.assumptionNotes) == 1L)
                        .("Levene's test indicated unequal variances for one comparison. This still used Welch's t-test, which does not assume equal variances, so no change of method was needed: {details}")
                    else .("Levene's test indicated unequal variances for {count} comparisons. These still used Welch's t-test, which does not assume equal variances, so no change of method was needed: {details}"),
                        count = length(private$.assumptionNotes),
                        details = paste(private$.assumptionNotes, collapse = " | "))
                )
            }

            # Multiplicity warning: only applies when > 1 non-NA frequentist p-value is reported
            # (never for Bayesian t-tests where p_value is NA).
            n_valid_p <- sum(!is.na(observed_p_values))
            if (n_valid_p > 1 &&
                !identical(private$.option("test_type"), "bayes") &&
                identical(private$.option("p_adjust_method"), "none")) {
                private$.addNotice(
                    'WARNING',
                    .("Unadjusted p-values"),
                    .fmt(.("{count} pairwise comparisons are reported and no correction for multiple testing has been applied, so the P-adj column repeats the unadjusted p-value. Across {count} tests at the 0.05 level the chance of at least one false positive is up to about {percent}% (assuming independent tests) when every null is true. Choose Bonferroni, Holm or FDR under 'P-value adjustment' if these comparisons are being screened rather than pre-specified."),
                         count = n_valid_p, percent = round(100 * (1 - 0.95^n_valid_p)))
                )
            }

            is_bayesian <- identical(private$.option("test_type"), "bayes")
            any(vapply(reported_tests, function(result) {
                is.finite(result$statistic) && (is_bayesian || is.finite(result$p_value))
            }, logical(1)))
        },

        .generateInterpretation = function(data) {
            # Generate clinical summary first
            clinical_summary <- private$.generateClinicalSummary(data, private$.option("show_stats"))

            # Traditional interpretation
            n_groups <- length(unique(data$y))
            x_var_safe <- htmltools::htmlEscape(self$options$x_var)
            y_var_safe <- htmltools::htmlEscape(self$options$y_var)

            interpretation <- paste0(
                clinical_summary,
                "<h4>", .("Technical Interpretation"), "</h4>",
                "<p>", .fmt(.("The ridge plot displays the distribution of <strong>{xvar}</strong> across <strong>{n} groups</strong> defined by <strong>{yvar}</strong>."),
                            xvar = x_var_safe, n = n_groups, yvar = y_var_safe), "</p>",
                "<ul>",
                "<li><strong>", .("Each ridge:"), "</strong> ", .("Shows the probability density or frequency distribution for a group"), "</li>",
                "<li><strong>", .("Overlapping areas:"), "</strong> ", .("Indicate similar value ranges between groups"), "</li>",
                "<li><strong>", .("Ridge height and spread:"), "</strong> ", .("Indicate the concentration and variability of values"), "</li>",
                "<li><strong>", .("Peaks:"), "</strong> ", .("Show the most common values (modes) within each group"), "</li>",
                "</ul>"
            )
            
            # Add plot-specific interpretations
            if (private$.option("plot_type") == "density_ridges_gradient") {
                interpretation <- paste0(
                    interpretation,
                    "<div style='background-color: rgba(33, 152, 239, 0.13); padding:10px; margin:10px 0; border-radius:4px; color: inherit;'>",
                    "<strong> ", .("Gradient Coloring:"), "</strong> ",
                    .fmt(.("Colors represent the value of {xvar} along each ridge, helping visualize how values are distributed within groups."),
                         xvar = x_var_safe), "</div>"
                )
            }
            
            if (private$.option("add_boxplot")) {
                interpretation <- paste0(
                    interpretation,
                    "<div style='background-color: rgba(33, 159, 33, 0.1); padding:10px; margin:10px 0; border-radius:4px; color: inherit;'>",
                    "<strong> ", .("Boxplots:"), "</strong> ", .("Show median (center line) and quartiles (box boundaries) for each group (individual outlier points are omitted to keep ridges uncluttered; enable data points to inspect them)."), " ",
                    .("Compare medians and quartile ranges descriptively; clinical importance requires an appropriate clinical threshold."), "</div>"
                )
            }
            
            # Add statistical context if tests were run
            if (private$.option("show_stats")) {
                if (identical(private$.option("test_type"), "bayes")) {
                    interpretation <- paste0(
                        interpretation,
                        "<div>",
                        "<strong> ", .("Bayesian Comparisons:"), "</strong> ",
                        .("Pairwise Bayesian t-tests quantify relative evidence (Bayes Factor BF10) for versus against a group difference rather than frequentist statistical significance."), " ",
                        .("Consider effect sizes, prior sensitivity, and clinical relevance alongside Bayes factors."), "</div>"
                    )
                } else {
                    interpretation <- paste0(
                        interpretation,
                        "<div>",
                        "<strong> ", .("Statistical Tests:"), "</strong> ", .("Pairwise comparisons test whether group differences are statistically significant."), " ",
                        .("Consider effect sizes alongside p-values for clinical importance. Adjust for multiple comparisons when appropriate."), "</div>"
                    )
                }
            }
            
            self$results$interpretation$setContent(interpretation)
        },
        
        .plot = function(image, ggtheme, theme, ...) {
            # render-route: data - state holds ready flag and preset overrides only (no ggplot object or rows)
            if (is.null(self$options$x_var) || is.null(self$options$y_var))
                return()

            st <- image$state
            if (is.null(st))
                return(FALSE)

            if (inherits(st, "ggplot")) {
                # Backwards compatibility for legacy .omv files saved before 2026-11-26
                plot <- st
            } else if (is.list(st) && isTRUE(st$ready)) {
                if (is.null(self$data) || nrow(self$data) == 0L)
                    return(FALSE)
                old_overrides <- private$overrides
                old_suppress <- private$.suppressNotices
                on.exit({
                    private$overrides <- old_overrides
                    private$.suppressNotices <- old_suppress
                }, add = TRUE)
                private$.suppressNotices <- TRUE
                private$overrides <- if (is.list(st$overrides)) st$overrides else list()
                plot_data <- private$.prepareData(emit_notices = FALSE)
                if (is.null(plot_data) || nrow(plot_data) == 0L)
                    return(FALSE)
                plot <- private$.createPlot(plot_data, ggtheme)
            } else {
                return(FALSE)
            }

            # There is no per-analysis DPI knob to set here. The former code assigned
            # options(device.dpi = <n>) inside this renderer, which jamovi has already
            # read by the time it calls us - the device is open. Measured: the rendered
            # PNG was byte-identical and the same file size at 72 and at 600, while the
            # About panel told users to set 300 for journal submission. The option was
            # removed rather than left as a control that does nothing; resolution comes
            # from jamovi's own right-click "Save image as" dialog.
            #
            # ggridges emits "Picking joint bandwidth of <x>" from print(); jamovi routes
            # it to the Analysis Notes panel on EVERY render, where it reads as a problem.
            withCallingHandlers(
                print(plot),
                message = function(m) {
                    if (grepl("Picking joint bandwidth", conditionMessage(m), fixed = TRUE))
                        invokeRestart("muffleMessage")
                }
            )
            return(TRUE)
        },
        
        .calculateCliffsDelta = function(x, y) {
            # Exact vectorized rank-based computation of Cliff's Delta:
            # delta = P(X > Y) - P(X < Y) = 2 * U / (n1 * n2) - 1, where U is the
            # Mann-Whitney U statistic with average midranks for ties.
            x <- x[!is.na(x)]
            y <- y[!is.na(y)]
            n1 <- length(x)
            n2 <- length(y)
            if (n1 == 0L || n2 == 0L) return(NA_real_)

            r <- rank(c(x, y), ties.method = "average")
            u <- sum(r[seq_len(n1)]) - n1 * (n1 + 1) / 2
            (2 * u) / (n1 * n2) - 1
        },

        .cliffBoundaryCI = function(n1, n2, delta, conf = 0.95) {
            # Newcombe (2006, Stat Med 25:559-573, Method 5) score confidence bound for
            # theta = P(X > Y) = (1 + delta) / 2 on complete separation (|delta| == 1),
            # where non-parametric bootstrap variance collapses to zero.
            theta_hat <- (1 + delta) / 2
            z <- stats::qnorm(1 - (1 - conf) / 2)
            n_star <- (n1 + n2) / 2 - 1
            var_fn <- function(th) {
                (th * (1 - th) / (as.double(n1) * as.double(n2))) *
                    (1 + n_star * (1 - th) / (2 - th) + n_star * th / (1 + th))
            }
            score_eq <- function(th) (theta_hat - th)^2 - z^2 * var_fn(th)
            if (theta_hat >= 1) {
                lo_th <- tryCatch(
                    stats::uniroot(score_eq, c(1e-12, 1 - 1e-12), tol = 1e-10)$root,
                    error = function(e) NA_real_
                )
                return(c(lower = if (is.finite(lo_th)) 2 * lo_th - 1 else NA_real_, upper = 1))
            } else if (theta_hat <= 0) {
                hi_th <- tryCatch(
                    stats::uniroot(score_eq, c(1e-12, 1 - 1e-12), tol = 1e-10)$root,
                    error = function(e) NA_real_
                )
                return(c(lower = -1, upper = if (is.finite(hi_th)) 2 * hi_th - 1 else NA_real_))
            }
            c(lower = NA_real_, upper = NA_real_)
        },
        
        .calculateHodgesLehmann = function(x, y) {
            # Hodges-Lehmann shift: median of all pairwise differences (x - y).
            # Use exact outer() when n1 * n2 <= 1e5; for large cohorts use wilcox.test()
            # location estimate in C to avoid O(n1 * n2) memory blowup.
            x <- x[!is.na(x)]
            y <- y[!is.na(y)]
            n1 <- length(x)
            n2 <- length(y)
            if (n1 == 0L || n2 == 0L) return(NA_real_)

            if (as.double(n1) * as.double(n2) <= 1e5) {
                differences <- as.vector(outer(x, y, "-"))
                return(stats::median(differences))
            }
            wt <- suppressWarnings(stats::wilcox.test(x, y, conf.int = TRUE))
            as.numeric(wt$estimate)
        },

        .sourcifyOption = function(option) {
            declared <- setdiff(names(formals(jjridges)), "data")
            if (is.null(option$name) || !is.character(option$name) || length(option$name) != 1L ||
                !(option$name %in% declared))
                return('')

            value <- option$value
            if (is.list(value))
                return('')

            if (is.character(value)) {
                if (length(value) != 1L || is.na(value) || identical(value, option$default))
                    return('')
                return(paste0(option$name, ' = ', encodeString(value, quote = '"')))
            }

            if (is.numeric(value)) {
                if (length(value) != 1L || !is.finite(value))
                    return('')
                return(super$.sourcifyOption(option))
            }

            if (is.logical(value)) {
                if (length(value) != 1L || is.na(value))
                    return('')
                return(super$.sourcifyOption(option))
            }

            ''
        }
    ), # End of private list
    public = list(
        #' @description
        #' Generate R source code for Ridge Plot analysis
        #' @return Character string with R syntax for reproducible analysis
        asSource = function() {
            x_var <- self$options$x_var
            y_var <- self$options$y_var

            if (is.null(x_var) || is.null(y_var))
                return('')

            # Build the argument list in option-declaration order, filtered to
            # declared jjridges() formals and safely escaped via encodeString().
            declared <- setdiff(names(formals(jjridges)), 'data')
            args <- character(0)
            for (option in private$.options$options) {
                if (is.null(option$name) || !is.character(option$name) ||
                    length(option$name) != 1L || !(option$name %in% declared))
                    next
                if (inherits(option, 'OptionVariable') || inherits(option, 'OptionVariables')) {
                    val <- option$value
                    if (is.character(val) && length(val) > 0L && !any(is.na(val))) {
                        encoded <- encodeString(val, quote = '"')
                        rhs <- if (length(encoded) == 1L) encoded else paste0('c(', paste(encoded, collapse = ', '), ')')
                        args <- c(args, paste0(option$name, ' = ', rhs))
                    }
                } else {
                    as <- private$.sourcifyOption(option)
                    if (!identical(as, ''))
                        args <- c(args, as)
                }
            }

            # Get package name dynamically
            pkg_name <- utils::packageName()
            if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

            # Build complete function call
            paste0(pkg_name, '::jjridges(\n    data = data,\n    ',
                   paste(args, collapse = ',\n    '), ')')
        }
    ) # End of public list
)
