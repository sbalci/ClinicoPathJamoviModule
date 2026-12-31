#' @title Alluvial Plot
#' @return Alluvial Plot
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom ggplot2 aes after_stat coord_flip element_text facet_wrap geom_col
#' @importFrom ggplot2 geom_hline geom_text ggplot discrete_scale ggtitle labs
#' @importFrom ggplot2 scale_fill_manual scale_fill_viridis_d scale_x_discrete
#' @importFrom ggplot2 scale_x_reverse scale_y_reverse theme theme_bw theme_classic
#' @importFrom ggplot2 theme_grey theme_minimal
#' @importFrom easyalluvial alluvial_wide add_marginal_histograms
#' @importFrom ggalluvial geom_alluvium geom_stratum stat_alluvium stat_stratum StatStratum
#' @importFrom rlang .data sym
#'
#' @description
#' This tool creates Alluvial Diagrams (Alluvial Plots) to visualize the flow of
#' categorical data across multiple dimensions. Alluvial diagrams are particularly
#' useful for showing how categorical variables relate to each other and how
#' observations flow between different categories.
#'
#' Features:
#' - Multiple variable alluvial plots with configurable maximum variables
#' - Condensation plots for detailed variable analysis
#' - Marginal histograms for additional context
#' - Flexible orientation (horizontal/vertical)
#' - Fill options and an optional flow table (one row per path, commonest first)
#' - Multiple plot engines (easyalluvial and ggalluvial)
#' - Color palettes and theme styling
#' - Sankey diagram styling with curve types
#' - Comprehensive data validation for optimal results
#'

alluvialClass <- if (requireNamespace("jmvcore")) R6::R6Class(
    "alluvialClass",
    inherit = alluvialBase,
    public = list(
        #' @description Validate the R selection before loading columns.
        #' @param noThrow Whether initialization errors are stored in the results.
        init = function(noThrow = FALSE) {
            # jmvcore expands dataset weights before .run() in auto mode.
            # GG Alluvial sums its own weights over the original source rows.
            private$.weightsSupport <- if (private$.usesWeight()) "full" else "auto"
            if (identical(self$status, "none"))
                private$.data <- .descriptivesInput(private$.data, self$options)
            .descriptivesWithWeights(private, super$init(noThrow))
        },
        #' @description Expand dataset weights only for the current run.
        #' @param noThrow Whether execution errors are stored in the results.
        run = function(noThrow = FALSE) {
            private$.weightsSupport <- if (private$.usesWeight()) "full" else "auto"
            .descriptivesWithWeights(private, super$run(noThrow), self$options)
        }
    ),
    private = list(

        .usesWeight = function() {
            weight <- self$options$weight
            identical(self$options$engine, "ggalluvial") &&
                length(weight) == 1L && !is.na(weight) && nzchar(weight)
        },

        # Notice collection: every notice is a native jmvcore::Notice rendered by
        # .renderNativeNotices() (plain text, no HTML). ====
        .noticeList = list(),
        .checking = FALSE,   # TRUE while .run() validates: a refused run must not show its warnings

        # Label used to draw NA cells as their own stratum, and the rows
        # the main diagram was drawn from (both count and original row indices).
        # Set during .run and read back when composing the reading notice and
        # the condensation panel sample-comparison notice.
        .naLabel = "(Missing)",
        .mainPlotRows = NULL,
        .mainPlotRowIdx = NULL,
        # A numeric column with more distinct values than this is a measurement
        # (continuous) and is refused. One rule for the axis variables and the
        # condensation variable alike; they used to differ (20 vs 10), so a
        # numeric with 11-20 values was accepted as an axis but refused as the
        # condensation variable, and neither message mentioned the other rule.
        .maxNumericCategories = 20L,
        # One-row data frame (path, n, pct, w, wpct) for the top path and the
        # count of paths tied for first place, set by .prepareMainPlotState.
        .topFlow = NULL,
        .topFlowTies = 1L,

        # Syntax pane: drop undeclared option names and list values, and encode
        # character scalars/vectors (including variable names) as escaped R
        # string literals so crafted values cannot break out of quotes or inject
        # arguments into the generated R snippet.
        .sourcifyOption = function(option) {
            if (identical(option$name, "data"))
                return("data = data")
            if (!option$name %in% names(formals(alluvial)))
                return("")
            value <- option$value
            if (is.list(value))
                return("")
            def <- option$default
            if (identical(value, def) ||
                    (is.numeric(value) && is.numeric(def) && isTRUE(all.equal(value, def)))) {
                return("")
            }
            if (is.character(value)) {
                if (anyNA(value))
                    return("")
                if (length(value) == 1L)
                    return(paste0(option$name, " = ", encodeString(value, quote = '"')))
                if (identical(option$name, "vars") && length(value) > 1L) {
                    return(paste0(
                        option$name, " = c(",
                        paste(encodeString(value, quote = '"'), collapse = ", "),
                        ")"
                    ))
                }
                return("")
            }
            if ((is.logical(value) || is.numeric(value)) &&
                    length(value) == 1L && is.null(names(value))) {
                return(super$.sourcifyOption(option))
            }
            ""
        },

        # Scale-aware formatter for weighted totals (node labels and reading
        # notice): uses 1 decimal place for magnitudes >= 1 (or exact 0) and 3
        # significant digits for small positive weights (< 1), so probability
        # or prevalence weights < 0.05 never display as literal "0".
        .formatWeightValue = function(x) {
            vapply(x, function(v) {
                if (is.na(v) || !is.finite(v))
                    return(as.character(v))
                # formatC, not as.character(): a round total such as 100000 would print as "1e+05".
                if (v == 0 || abs(v) >= 1)
                    formatC(round(v, 1), format = "f", digits = 1, drop0trailing = TRUE)
                else
                    formatC(signif(v, 3), format = "fg", digits = 3)
            }, character(1))
        },

        .reject = function(title, content) {
            jmvcore::reject(paste0(title, ": ", content))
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
            if (!private$.checking) private$.renderNotices()
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        # Validate weight variable for weighted alluvial plots
        # Missing weights are not reported here: the reading notice counts them after
        # missing-value partitioning, so rows already excluded are never counted twice.
        .validateWeightVariable = function(data, weight_var) {
            if (is.null(weight_var) || weight_var == "")
                return(TRUE)
            if (!weight_var %in% names(data)) {
                private$.reject(
                    .("Weight Variable Not Found"),
                    .fmt(.("Weight variable '{weight}' does not exist in the data."),
                                    weight = weight_var)
                )
            }

            # A whole-number column typed Nominal/Ordinal in jamovi arrives as a factor
            # carrying its recorded values; toNumeric() returns those values (never level
            # codes) and leaves a plain factor or text column as it is, refused below.
            weight_col <- jmvcore::toNumeric(data[[weight_var]])

            # All weight-validation errors are native notices raised through .addNotice(),
            # whose text goes through .noticeText(), so user-supplied names stay plain text.

            # Validate weight type
            if (!is.numeric(weight_col)) {
                private$.reject(
                    .("Invalid Weight Variable"),
                    .fmt(
                        .("'{weight}' must be numeric (current type: {type}). Select a numeric variable containing counts, frequencies, or sampling weights."),
                        weight = weight_var, type = class(weight_col)[1])
                )
            }

            # Check NaN explicitly BEFORE !is.na(): in R, is.na(NaN) is TRUE, so
            # filtering by !is.na() first silently misclassifies arithmetic failures
            # (0/0) as ordinary missing data instead of non-finite weights.
            if (any(is.nan(weight_col))) {
                private$.reject(
                    .("Non-finite Weights"),
                    .("Weights must be finite numeric values or missing.")
                )
            }

            non_missing <- !is.na(weight_col)
            if (!any(non_missing)) {
                private$.reject(
                    .("No Valid Weights"),
                    .("The weight variable contains only missing values.")
                )
            }

            if (any(!is.finite(weight_col[non_missing]))) {
                private$.reject(
                    .("Non-finite Weights"),
                    .("Weights must be finite numeric values or missing.")
                )
            }

            # Check for negative weights
            n_negative <- sum(weight_col < 0, na.rm = TRUE)
            if (n_negative > 0) {
                private$.reject(
                    .("Negative Weights Detected"),
                    .fmt(
                        if (n_negative == 1L) {
                            .("Weight variable '{weight}' contains 1 negative value. Weights must be non-negative (>= 0).")
                        } else {
                            .("Weight variable '{weight}' contains {n} negative values. Weights must be non-negative (>= 0).")
                        },
                        weight = weight_var, n = n_negative)
                )
            }

            if (!any(weight_col > 0, na.rm = TRUE)) {
                private$.reject(
                    .("No Positive Weights"),
                    .("The weight variable must contain at least one positive value.")
                )
            }

            return(TRUE)
        },

        # Aggregate data for weighted ggalluvial plots
        .aggregateDataForGgalluvial = function(data, vars, weight_var) {
            if (is.null(weight_var) || weight_var == "" || !weight_var %in% names(data)) {
                return(data)  # No aggregation needed
            }

            # Remove rows with NA weights
            data <- data[!is.na(data[[weight_var]]), , drop = FALSE]
            if (nrow(data) == 0)
                return(data)

            # Aggregate weights by unique combinations of categorical variables.
            # constructFormula backtick-quotes names with spaces; asFormula allowlist-validates.
            agg_formula <- jmvcore::asFormula(
                jmvcore::constructFormula(terms = vars, dep = weight_var)
            )

            # Use aggregate to sum weights by category combinations
            data_agg <- stats::aggregate(
                agg_formula,
                data = data,
                FUN = sum,
                na.action = na.pass
            )

            return(data_agg)
        },

        # Explicit NA factor levels must become missing codes before filtering.
        .normalizeMissingFactors = function(data, vars) {
            for (var in vars) {
                values <- data[[var]]
                if (is.factor(values) && anyNA(levels(values))) {
                    old_levels <- levels(values)
                    levels(values) <- old_levels
                    data[[var]] <- values
                }
            }
            data
        },

        # Handle missing values according to the user-facing exclusion option.
        # What was dropped is reported once, by the "How to read this diagram"
        # notice (.addReadingNotice), not here.
        .handleMissingValues = function(data, vars, exclude) {
            if (!anyNA(data[, vars, drop = FALSE]))
                return(data)

            if (!exclude) {
                # A clinical export can legitimately hold a recorded category
                # literally named "(Missing)" (REDCap and registry files often do).
                # unique(c(old_levels, "(Missing)")) then collapses the two and the
                # NA rows are merged into that real group with no warning, inflating
                # it. Pick a label that collides with nothing observed.
                observed <- unique(unlist(lapply(vars, function(v) {
                    x <- data[[v]]
                    if (is.factor(x)) levels(x) else as.character(unique(x))
                })))
                na_label <- .("(Missing)")
                k <- 1L
                while (na_label %in% observed) {
                    k <- k + 1L
                    na_label <- .fmt(.("(Missing {k})"), k = k)
                }
                private$.naLabel <- na_label

                for (var in vars) {
                    values <- data[[var]]
                    if (!anyNA(values))
                        next

                    if (is.factor(values)) {
                        ordered_values <- is.ordered(values)
                        old_levels <- levels(values)
                        values <- as.character(values)
                        values[is.na(values)] <- na_label
                        data[[var]] <- factor(
                            values,
                            levels = unique(c(old_levels, na_label)),
                            ordered = ordered_values
                        )
                    } else {
                        # Mirror the factor branch above instead of dropping to a
                        # plain character vector. The drawing engine bins numeric
                        # columns but leaves character ones alone, so the old
                        # else-branch made the SAME variable render different
                        # strata depending only on whether it happened to contain
                        # a missing value. Keeping the original values as factor
                        # levels makes both branches produce identical nodes.
                        values <- factor(as.character(values))
                        levels(values) <- c(levels(values), na_label)
                        values[is.na(values)] <- na_label
                        data[[var]] <- values
                    }
                }
                return(data)
            }

            data_clean <- data[stats::complete.cases(data[, vars, drop = FALSE]), ]
            return(data_clean)
        },

        # Keep setup prompts nonfatal. Reject invalid configured analyses.
        .validateAlluvialInputs = function() {
            if (is.null(self$options$vars) || length(self$options$vars) == 0)
                return(FALSE)

            if (length(self$options$vars) < 2) {
                private$.addNotice(
                    "INFO",
                    .("Choose a second variable"),
                    .("Alluvial diagrams require at least 2 distinct variables. Select additional variables from the left panel.")
                )
                return(FALSE)
            }

            if (anyDuplicated(self$options$vars) > 0) {
                dups <- unique(self$options$vars[duplicated(self$options$vars)])
                private$.reject(
                    .("Duplicate Variables"),
                    .fmt(
                        .("Each variable can appear only once in an alluvial diagram. Remove the repeated selection of: {variables}."),
                        variables = paste(dups, collapse = ", "))
                )
            }

            if (nrow(self$data) == 0) {
                private$.reject(
                    .("No Data Available"),
                    .("Data contains no (complete) rows. Check your data for missing values or filtering.")
                )
            }

            # Defense-in-depth backstops for integer bounds and closed enums
            # (protects R callers invoking init(noThrow = TRUE) + run(noThrow = TRUE)).
            max_vars <- self$options$maxvars
            if (!is.numeric(max_vars) || length(max_vars) != 1L ||
                    is.na(max_vars) || !is.finite(max_vars) ||
                    max_vars < 2 || max_vars > 20) {
                return(FALSE)
            }
            valid_enums <- list(
                engine = c("easyalluvial", "ggalluvial"),
                fill = c("first_variable", "last_variable", "all_flows", "values"),
                orient = c("horr", "vert"),
                colorPalette = c("default", "jamovi", "viridis", "plasma", "set3", "pastel1", "dark2"),
                themeStyle = c("jamovi", "default", "minimal", "classic", "grey", "bw"),
                curveType = c("cubic", "linear", "quintic", "sine", "arctangent", "sigmoid"),
                flowDirection = c("left_right", "top_bottom", "right_left", "bottom_top")
            )
            for (opt_nm in names(valid_enums)) {
                opt_val <- self$options[[opt_nm]]
                if (!is.character(opt_val) || length(opt_val) != 1L ||
                        !(opt_val %in% valid_enums[[opt_nm]])) {
                    return(FALSE)
                }
            }

            # Validate only the variables that will actually be plotted (respecting
            # maxvars), so unplotted variables past the cap never block the plot or
            # emit warnings contradicting "Variables not shown".
            plot_vars <- utils::head(self$options$vars, max_vars)
            private$.validateVariableTypes(plot_vars)
        },

        # Data type validation and discretization helper
        .validateVariableTypes = function(vars) {
            for (var in vars) {
                if (!(var %in% names(self$data))) {
                    private$.reject(
                        .("Variable Not Found"),
                        .fmt(
                            .("Variable '{variable}' was not found in the data. Make sure every selected variable still exists in the dataset."),
                            variable = var)
                    )
                }

                var_data <- self$data[[var]]

                # HARD STOP for numeric variables containing NaN/Inf or looking
                # continuous (>20 distinct values). Checking NaN explicitly
                # prevents base R's factor(NaN) from turning 0/0 arithmetic
                # failures into a literal "NaN" category that bypasses excl.
                if (is.numeric(var_data)) {
                    if (any(is.nan(var_data)) ||
                            any(!is.finite(var_data[!is.na(var_data)]))) {
                        private$.reject(
                            .("Non-finite Variable Values"),
                            .fmt(
                                .("Variable '{variable}' contains non-finite numeric values (NaN or Inf). Select a categorical variable or clean the values before plotting."),
                                variable = var)
                        )
                    }
                    if (private$.countCategories(var_data) > private$.maxNumericCategories) {
                        private$.reject(
                            .("Continuous Variable Not Allowed"),
                            .fmt(
                                .("Variable '{variable}' has {n} unique values and appears continuous, so it has no meaningful strata. Alluvial diagrams need categorical data: group the values first with the categorize analysis or Data > Transform."),
                                variable = var, n = private$.countCategories(var_data))
                        )
                    }
                }

                # READABILITY warning, for EVERY type. Previously only numeric
                # variables were counted, so a factor with hundreds of levels (a
                # patient ID, an accession number, a free-text site) reached the
                # plot with no warning at all.
                private$.warnHighCardinality(var, var_data)
            }

            return(TRUE)
        },

        # One rule for "how many strata will this variable draw", used for axis
        # variables and for the condensation variable alike. Normalize explicit
        # NA factor levels first so an NA level (exclude = NULL) is never counted
        # as an observed category.
        .countCategories = function(values) {
            if (is.factor(values) && anyNA(levels(values))) {
                old_levels <- levels(values)
                levels(values) <- old_levels
            }
            length(unique(values[!is.na(values)]))
        },

        # easyalluvial re-bins every NUMERIC column before drawing (see the
        # notice raised in .prepareMainPlotState), so every numeric column that
        # reaches either engine is converted to a factor of its own values.
        .factorNumeric = function(data, vars) {
            for (v in vars) {
                if (is.numeric(data[[v]])) {
                    x <- data[[v]]
                    x[is.nan(x)] <- NA_real_
                    data[[v]] <- factor(x)
                }
            }
            data
        },

        .warnHighCardinality = function(var, values) {
            n_categories <- private$.countCategories(values)
            if (n_categories <= 10)
                return(invisible(NULL))

            # One complete sentence per .() and the line breaks added here, so
            # each sentence translates on its own.
            private$.addNotice("STRONG_WARNING", .("Too Many Categories"), paste(
                .fmt(
                    .("Variable '{variable}' has {n} distinct categories, so the diagram will be split into that many strata and the flows between them will be very thin."),
                    variable = var, n = n_categories),
                .("Why this matters: as a rule of thumb, with more than about 7 categories per variable the ribbons overlap and individual paths become hard to trace by eye."),
                .("What to do next: group the less frequent categories with Data > Transform, or plot fewer variables at a time."),
                sep = "\n"))
            invisible(NULL)
        },

        # Draw the finished object, muffling third-party warnings that describe
        # the STRUCTURE of an alluvial diagram rather than a problem with the
        # data. Left bare they land in the undifferentiated "Analysis Notes"
        # panel with nothing to attach them to and no way to act on them:
        #  - ggalluvial "Some strata appear at multiple axes" fires whenever the
        #    same category set is measured at more than one time point, which is
        #    the commonest legitimate use of an alluvial diagram;
        #  - RColorBrewer "n too large..." should no longer be reachable now that
        #    .brewerPalette interpolates instead of overflowing, and the palette
        #    stretch is reported by a notice raised during .run; kept as a guard.
        .drawQuietly = function(plot) {
            withCallingHandlers(
                if (inherits(plot, "gtable")) {
                    # add_marginal_histograms() returns a gtable; print() would
                    # dispatch to print.gtable, which dumps the grob layout as
                    # text and draws nothing.
                    grid::grid.newpage()
                    grid::grid.draw(plot)
                } else {
                    .quietly(print(plot))
                },
                warning = function(w) {
                    if (grepl("appear at multiple axes|n too large, allowed maximum for palette",
                              conditionMessage(w)))
                        invokeRestart("muffleWarning")
                }
            )
        },

        # Draw an explanatory message INTO the image. Render callbacks cannot
        # reliably write to results elements, so a failure reported through a
        # notice can vanish and leave the user with a blank panel; the plot
        # itself is the only channel that is certain to reach them.
        # Line-wrap a translated sentence for drawing inside an image.
        .wrapText = function(text, width = 62) {
            paste(strwrap(text, width = width), collapse = "\n")
        },

        .messagePlot = function(text) {
            ggplot2::ggplot() +
                ggplot2::geom_text(
                    ggplot2::aes(x = 0.5, y = 0.5, label = text),
                    size = 4
                ) +
                ggplot2::xlim(0, 1) +
                ggplot2::ylim(0, 1) +
                ggplot2::theme_void()
        },

        # Helper method to create ggalluvial plots
        .createGgalluvialPlot = function(data, vars, fill_var, weight_var = NULL, count_var = NULL) {
            # Check for required package. .prepareMainPlotState already raises a
            # notice for this during .run, so normally we never get here; this is
            # the render-phase fallback, where results elements cannot be set.
            if (!requireNamespace("ggalluvial", quietly = TRUE)) {
                return(private$.messagePlot(paste(
                    private$.wrapText(.("The GG Alluvial engine needs the R package 'ggalluvial', which is not installed, so this plot cannot be drawn.")),
                    "",
                    private$.wrapText(.("Switch the 'Plot engine' option to 'Easy Alluvial', or run install.packages(\"ggalluvial\") in R and restart jamovi.")),
                    sep = "\n")))
            }

            # Prepare data - convert to factors
            for (var in vars) {
                data[[var]] <- as.factor(data[[var]])
            }
            data[[fill_var]] <- as.factor(data[[fill_var]])

            # Get options
            sankey_style <- self$options$sankeyStyle
            curve_type <- self$options$curveType
            label_nodes <- self$options$labelNodes
            show_counts <- self$options$showCounts

            # Force sigmoid for Sankey style
            if (sankey_style) {
                curve_type <- "sigmoid"
            }

            # Create axis aesthetics dynamically
            n_vars <- length(vars)
            axis_names <- paste0("axis", seq_len(n_vars))

            # Build the aes call
            aes_args <- list()
            for (i in seq_len(n_vars)) {
                aes_args[[axis_names[i]]] <- rlang::sym(vars[i])
            }

            # Add weight (or pre-aggregated row count) if provided
            use_weight <- !is.null(weight_var) && weight_var %in% names(data)
            use_count <- !use_weight && !is.null(count_var) && count_var %in% names(data)
            if (use_weight) {
                aes_args$y <- rlang::sym(weight_var)
            } else if (use_count) {
                aes_args$y <- rlang::sym(count_var)
            }

            # Create base plot
            plot <- ggplot2::ggplot(data, do.call(ggplot2::aes, aes_args))
            if (use_count) {
                plot <- plot + ggplot2::labs(y = .("Count"))
            }

            # Set widths based on style
            if (sankey_style) {
                stratum_width <- 1 / 8
                alluvium_width <- 1 / 2
            } else {
                stratum_width <- 1 / 3
                alluvium_width <- 1 / 3
            }

            # Add alluvium (flows). Translucent flow shading (enhancedGradients)
            # lowers ribbon alpha and adds crisp white seam borders when using
            # the default palette.
            translucent <- isTRUE(self$options$enhancedGradients) &&
                identical(self$options$colorPalette, "default")
            alluvium_alpha <- if (translucent) 0.65 else 0.8
            alluvium_layer <- if (translucent) {
                ggalluvial::geom_alluvium(
                    ggplot2::aes(fill = !!rlang::sym(fill_var)),
                    alpha = alluvium_alpha,
                    color = "white",
                    linewidth = 0.15,
                    curve_type = curve_type,
                    width = alluvium_width
                )
            } else {
                ggalluvial::geom_alluvium(
                    ggplot2::aes(fill = !!rlang::sym(fill_var)),
                    alpha = alluvium_alpha,
                    curve_type = curve_type,
                    width = alluvium_width
                )
            }
            plot <- plot + alluvium_layer

            # Add stratum (nodes)
            plot <- plot +
                ggalluvial::geom_stratum(
                    width = stratum_width,
                    alpha = 0.8,
                    color = "white"
                )

            # Name the axes. The stat places axis i at x = i on a continuous
            # position scale, so without this the ticks read 1.0, 1.5, 2.0, ...
            # and the reader cannot tell which axis is which variable.
            plot <- plot +
                ggplot2::scale_x_discrete(limits = vars, expand = c(0.05, 0.05))

            # Add labels and/or counts if requested. When both are active, offset
            # vertically around the stratum midpoint so the category name sits
            # cleanly above the count/weight total without glyph overlap.
            label_vjust <- if (show_counts) -0.15 else 0.5
            count_vjust <- if (label_nodes) 1.35 else 0.5

            if (label_nodes) {
                plot <- plot +
                    ggplot2::geom_text(
                        stat = ggalluvial::StatStratum,
                        ggplot2::aes(label = ggplot2::after_stat(stratum)),
                        size = 3,
                        vjust = label_vjust
                    )
            }

            # Add counts if requested. StatStratum's `count` is the sum of the y
            # aesthetic within the stratum, so once a weight variable is mapped to y
            # it is a weight TOTAL, not a case count. Use scale-aware formatting so
            # weights >= 1 round to 1 decimal place while small positive weights
            # (< 1, e.g. probabilities) retain 3 significant figures instead of "0".
            if (show_counts) {
                fmt_weight <- private$.formatWeightValue
                count_label <- if (!is.null(weight_var) && weight_var %in% names(data)) {
                    ggplot2::aes(label = ggplot2::after_stat(fmt_weight(count)))
                } else {
                    ggplot2::aes(label = ggplot2::after_stat(count))
                }
                plot <- plot +
                    ggplot2::geom_text(
                        stat = ggalluvial::StatStratum,
                        count_label,
                        # 3 mm is 8.5 pt. At 2.5 mm (7.1 pt) the counts were not drawn
                        # at all on a standard-resolution display, where jamovi's
                        # image device draws no plain text under 8 px.
                        size = 3,
                        vjust = count_vjust
                    )
            }

            return(plot)
        },

        # Alias columns whose names collide with easyalluvial's hard-coded internal
        # column names (ID, n, x, value, fill, alluvial_id, fill_flow, fill_value).
        # Passing raw "ID" overwrote every category with 1..N; passing raw "fill"
        # dropped the axis from gather(); passing "n" or "alluvial_id" crashed.
        .safeEasyAlluvialColumns = function(data, vars) {
            reserved <- c("ID", "n", "x", "value", "fill", "alluvial_id",
                          "fill_flow", "fill_value", "var_num", "var_key")
            safe_vars <- vars
            used <- c(vars, reserved)
            for (i in seq_along(vars)) {
                if (vars[i] %in% reserved) {
                    cand <- paste0(".__ea_col_", i, "__")
                    while (cand %in% used) {
                        cand <- paste0(cand, "_")
                    }
                    safe_vars[i] <- cand
                    used <- c(used, cand)
                }
            }
            safe_data <- data[, vars, drop = FALSE]
            names(safe_data) <- safe_vars
            list(
                data = safe_data,
                safe_vars = safe_vars,
                label_map = stats::setNames(vars, safe_vars),
                aliased = any(safe_vars != vars)
            )
        },

        # ColorBrewer qualitative palettes have a hard colour count.
        .paletteCapacity = list(set3 = 12L, pastel1 = 9L, dark2 = 8L),
        .paletteLabel = list(set3 = "Set3", pastel1 = "Pastel1", dark2 = "Dark2"),

        # scale_fill_brewer answers with NA once ggplot2 asks for more colours
        # than the palette holds, so those flows are drawn with no fill and
        # VANISH from the diagram - with only a bare RColorBrewer warning
        # ("n too large, allowed maximum for palette Dark2 is 8") to show for it.
        # Hand ggplot2 a palette that interpolates past the cap instead: the
        # brewer hues are used exactly as published up to the cap, and blended
        # shades fill in beyond it, so nothing is ever dropped.
        .brewerPalette = function(name, cap) {
            force(name)
            force(cap)
            function(n) {
                base <- RColorBrewer::brewer.pal(cap, name)
                if (n <= cap)
                    base[seq_len(n)]
                else
                    grDevices::colorRampPalette(base)(n)
            }
        },

        # Generate a discrete color vector for easyalluvial::alluvial_wide's
        # `col_vector_flow` so both ribbon fills and ribbon borders adopt the
        # selected palette while non-fill strata stay neutral greyscale.
        .resolvePaletteColors = function(palette, n, theme = list(),
                                         enhanced_gradients = FALSE) {
            n <- max(1L, as.integer(n))
            if (identical(palette, "default") && isTRUE(enhanced_gradients)) {
                return(viridis::mako(n, begin = 0.15, end = 0.85))
            }
            switch(palette,
                "jamovi"  = jmvcore::colorPalette(n = n, pal = theme$palette %||% "jmv"),
                "viridis" = viridis::viridis(n),
                "plasma"  = viridis::plasma(n),
                "set3"    = private$.brewerPalette("Set3", 12L)(n),
                "pastel1" = private$.brewerPalette("Pastel1", 9L)(n),
                "dark2"   = private$.brewerPalette("Dark2", 8L)(n),
                NULL
            )
        },

        # Helper to apply color palette (ggalluvial and condensation plot)
        .applyColorPalette = function(plot, palette, theme = list()) {
            if (identical(palette, "default")) {
                return(plot)
            }

            pal_name <- theme$palette %||% "jmv"
            colors <- switch(palette,
                "jamovi" = ggplot2::discrete_scale(
                    "fill",
                    palette = function(n) jmvcore::colorPalette(n = n, pal = pal_name)),
                "viridis" = ggplot2::scale_fill_viridis_d(),
                "plasma" = ggplot2::scale_fill_viridis_d(option = "plasma"),
                "set3" = ggplot2::discrete_scale(
                    "fill", palette = private$.brewerPalette("Set3", 12L)),
                "pastel1" = ggplot2::discrete_scale(
                    "fill", palette = private$.brewerPalette("Pastel1", 9L)),
                "dark2" = ggplot2::discrete_scale(
                    "fill", palette = private$.brewerPalette("Dark2", 8L)),
                NULL
            )

            if (!is.null(colors)) {
                plot <- plot + colors
            }

            return(plot)
        },

        # Extract only ggplot2::theme elements from jamovi's ggtheme object.
        # jmvcore::theme_default(scale != "none") bundles discrete fill/colour
        # scales alongside the theme; adding the whole list after custom scales
        # or easyalluvial's manual flow/stratum scales would overwrite them.
        .extractThemeOnly = function(ggtheme) {
            if (is.null(ggtheme)) {
                return(NULL)
            }
            if (inherits(ggtheme, "theme")) {
                return(ggtheme)
            }
            if (is.list(ggtheme)) {
                only_themes <- Filter(function(el) inherits(el, "theme"), ggtheme)
                if (length(only_themes) > 0) {
                    return(only_themes)
                }
            }
            NULL
        },

        # Helper to apply theme style (including jamovi's global ggtheme).
        # Under easyalluvial, preserve legend suppression and rotated axis text
        # so theme replacements do not re-expose raw hex legend entries.
        .applyThemeStyle = function(plot, theme_style, ggtheme = NULL,
                                    is_easyalluvial = FALSE,
                                    rotate_xlabs = FALSE) {
            theme_func <- switch(theme_style,
                "jamovi"  = private$.extractThemeOnly(ggtheme),
                "minimal" = ggplot2::theme_minimal(),
                "classic" = ggplot2::theme_classic(),
                "grey"    = ggplot2::theme_grey(),
                "bw"      = ggplot2::theme_bw(),
                NULL
            )

            if (!is.null(theme_func)) {
                plot <- plot + theme_func
                if (isTRUE(is_easyalluvial)) {
                    plot <- plot + ggplot2::theme(legend.position = "none")
                    if (isTRUE(rotate_xlabs)) {
                        plot <- plot + ggplot2::theme(
                            axis.text.x = ggplot2::element_text(angle = 90)
                        )
                    }
                }
            }

            return(plot)
        },

        # Resolve the orientation and flow-direction options into whether the
        # axis order is reversed and whether the axes are flipped. right_left =
        # reversed x; top_bottom = reversed x + coord_flip; bottom_top = coord_flip.
        .resolveFlowDirection = function(orient, flow_direction) {
            # Preserve the legacy orientation shortcut only when the newer,
            # explicit flow-direction option remains at its default.
            if (identical(flow_direction, "left_right") &&
                    identical(orient, "horr")) {
                flow_direction <- "top_bottom"
            }
            list(
                reverse = flow_direction %in% c("right_left", "top_bottom"),
                flip = flow_direction %in% c("top_bottom", "bottom_top")
            )
        },

        .applyFlowDirection = function(plot, direction, engine, label_map = NULL) {
            # Easy Alluvial draws a long frame whose x is a factor of variable
            # names, so reversing its discrete limits reverses the axes. Combine
            # limits and aliased labels in a single scale_x_discrete() call so a
            # second discrete x scale never wipes out restored variable labels.
            # GG Alluvial fixes axis i at position x = i, so its axes are laid
            # out in reversed order at creation (.plot passes rev(vars)).
            if (!identical(engine, "ggalluvial")) {
                if (direction$reverse && !is.null(label_map)) {
                    plot <- .quietly(plot + ggplot2::scale_x_discrete(
                        limits = function(values) rev(values),
                        labels = label_map
                    ))
                } else if (direction$reverse) {
                    plot <- .quietly(plot + ggplot2::scale_x_discrete(
                        limits = function(values) rev(values)
                    ))
                } else if (!is.null(label_map)) {
                    plot <- .quietly(plot + ggplot2::scale_x_discrete(
                        labels = label_map
                    ))
                }
            }
            if (direction$flip)
                plot <- plot + ggplot2::coord_flip()
            plot
        },

        # Say which selected variables and settings do not reach the main diagram.
        # Returns TRUE when marginal histograms leave the styling options out.
        .noteMainPlotOptions = function(vars_name, plot_vars, max_vars, engine) {
            # head() silently discards everything past `maxvars`. A user who
            # selects twelve time points and sees a diagram of eight has no way to
            # tell which stages are missing - the only hint was the flow-count
            # notice, which quietly counts paths through eight. Name the dropped
            # variables and the setting that dropped them.
            if (length(vars_name) > length(plot_vars)) {
                dropped <- setdiff(vars_name, plot_vars)
                private$.addNotice(
                    "WARNING",
                    .("Variables not shown"),
                    paste(
                        .fmt(
                            .("Only the first {shown} of {selected} selected variables are plotted, because 'Maximum variables' is set to {max}."),
                            shown = length(plot_vars), selected = length(vars_name), max = max_vars),
                        .fmt(.("Not shown: {variables}"), variables = paste(dropped, collapse = ", ")),
                        .("Raise 'Maximum variables' to include them, or deselect the ones you do not need."),
                        sep = "\n"))
            }

            # ggalluvial is an optional dependency. Detect it here, during .run,
            # so the user gets an actionable notice instead of a raw package
            # error raised from the render callback (which cannot populate
            # results elements).
            if (engine == "ggalluvial" && !requireNamespace("ggalluvial", quietly = TRUE)) {
                private$.reject(
                    .("GG Alluvial Engine Not Available"),
                    .("The 'GG Alluvial' plot engine needs the R package 'ggalluvial', which is not installed on this computer, so no alluvial plot can be drawn. What to do next: switch the 'Plot engine' option to 'Easy Alluvial' - it is already installed and shows the same category flows (weighted flows and a separate fill variable are only available in GG Alluvial); or install the package by running install.packages(\"ggalluvial\") in R, then restart jamovi and run the analysis again.")
                )
            }

            # Marginal histograms are drawn by assembling the diagram and the
            # histograms into a fixed grid (a gtable), which is no longer an
            # editable ggplot - so every styling layer this analysis would
            # otherwise add is silently dropped. Say so rather than suppressing
            # the whole diagram: it is a cosmetic limitation, not a data error.
            marg_suppresses_styling <- isTRUE(self$options$marg) &&
                engine == "easyalluvial"
            if (marg_suppresses_styling) {
                private$.addNotice(
                    "WARNING",
                    .("Styling options not applied"),
                    paste(
                        .("Marginal plots are switched on, so the diagram and its histograms are assembled into a fixed grid that cannot take further styling. These settings were left out of this plot: color palette, theme style, translucent flow shading, plot orientation, flow direction, plot subtitle and custom title."),
                        .("Why this matters: changing any of them will not alter the picture on screen while marginal plots are on."),
                        .("What to do next: switch 'Marginal plots' off if you need any of those settings."),
                        sep = "\n")
                )
            }

            # .resolveFlowDirection(): the superseded 'Plot orientation' = Horizontal turns a
            # Left to Right flow into Top to Bottom, which the Flow direction control does not show.
            if (!marg_suppresses_styling &&
                    identical(self$options$flowDirection, "left_right") &&
                    identical(self$options$orient, "horr")) {
                private$.addNotice(
                    "INFO",
                    .("Plot orientation overrides Flow direction"),
                    .("'Plot orientation' is set to Horizontal, so the diagram is drawn from top to bottom although 'Flow direction' shows Left to Right. Set 'Plot orientation' to Vertical and choose the direction under 'Flow direction'."))
            }
            marg_suppresses_styling
        },

        # The variable that colors the flows, checked before anything is drawn.
        .resolveFillVariable = function(plot_vars, engine) {
            fill_var <- plot_vars[1]
            requested_fill <- self$options$fillGgalluvial
            if (engine == "ggalluvial" && !is.null(requested_fill) &&
                    length(requested_fill) > 0 && nzchar(requested_fill)) {
                if (!requested_fill %in% names(self$data)) {
                    private$.reject(
                        .("Fill Variable Not Found"),
                        .fmt(.("Fill variable '{variable}' does not exist in the data."),
                                        variable = requested_fill)
                    )
                }
                fill_col <- self$data[[requested_fill]]
                if (is.numeric(fill_col)) {
                    if (any(is.nan(fill_col)) || any(!is.finite(fill_col[!is.na(fill_col)]))) {
                        private$.reject(
                            .("Non-finite Fill Values"),
                            .fmt(
                                .("Fill variable '{variable}' contains non-finite numeric values (NaN or Inf). Select a categorical variable or clean the values before plotting."),
                                variable = requested_fill)
                        )
                    }
                    n_fill_num <- private$.countCategories(fill_col)
                    if (n_fill_num > private$.maxNumericCategories) {
                        private$.reject(
                            .("Continuous Fill Variable Not Allowed"),
                            .fmt(
                                .("Fill variable '{variable}' has {n} unique numeric values and appears continuous. Choose a categorical variable or group the values first with the categorize analysis or Data > Transform."),
                                variable = requested_fill, n = n_fill_num)
                        )
                    }
                }
                fill_var <- requested_fill
            }
            fill_var
        },

        # Numeric columns drawn with their own recorded values as categories.
        .numericAsCategories = function(mydata, missing_vars, engine) {
            # easyalluvial re-bins every NUMERIC column before drawing; convert
            # categorical numeric columns (<= 20 distinct values) so their own
            # recorded values become the strata in both engines.
            coerced_numeric <- missing_vars[vapply(missing_vars, function(v) {
                is.numeric(mydata[[v]])
            }, logical(1))]
            mydata <- private$.factorNumeric(mydata, missing_vars)
            if (length(coerced_numeric) > 0) {
                private$.addNotice(
                    "INFO",
                    .("Numeric variables plotted as categories"),
                    paste(
                        .fmt(
                            .("These variables hold numbers and are drawn with their own recorded values as categories: {variables}."),
                            variables = paste(coerced_numeric, collapse = ", ")),
                        # Only Easy Alluvial bins numeric columns; GG Alluvial draws them as factors anyway.
                        if (engine == "easyalluvial")
                            .("Why this matters: the drawing engine would otherwise rescale each numeric variable and cut it into equal-width bins, so values coded 1/2/3 would appear on the diagram as bin labels such as LL/M/HH."),
                        .("What to do next: nothing is needed. To combine values into wider groups, recode the variable with Data > Transform before plotting."),
                        sep = "\n")
                )
            }
            mydata
        },

        # Leave out the rows a weighted diagram cannot draw: weight missing, or weight 0.
        # `complete_axes`: rows with a missing axis value are gone already (named in the notice).
        .dropUnweightedRows = function(mydata, row_idx, weight_var, complete_axes) {
            keep_w <- !is.na(mydata[[weight_var]])
            n_weight_dropped <- sum(!keep_w)
            if (n_weight_dropped > 0) {
                pct_na <- round(100 * n_weight_dropped / nrow(mydata), 1)
                private$.addNotice("STRONG_WARNING", .("Missing Weights"), .fmt(
                    if (n_weight_dropped == 1L && complete_axes) {
                        .("1 of {total} rows complete on all plotted axes ({pct}%) has a missing weight and is excluded.")
                    } else if (n_weight_dropped == 1L) {
                        .("1 of {total} input rows ({pct}%) has a missing weight and is excluded.")
                    } else if (complete_axes) {
                        .("{n} of {total} rows complete on all plotted axes ({pct}%) have missing weights and are excluded.")
                    } else {
                        .("{n} of {total} input rows ({pct}%) have missing weights and are excluded.")
                    },
                    n = n_weight_dropped, total = nrow(mydata), pct = pct_na))
            }
            mydata <- mydata[keep_w, , drop = FALSE]
            row_idx <- row_idx[keep_w]
            if (nrow(mydata) == 0) {
                private$.reject(
                    .("No Valid Weights"),
                    .("No observations with non-missing weights remain.")
                )
            }
            if (!any(mydata[[weight_var]] > 0, na.rm = TRUE)) {
                private$.reject(
                    .("No Positive Weights"),
                    .("The weight variable must contain at least one positive value among the remaining observations.")
                )
            }
            pos_w <- mydata[[weight_var]] > 0
            n_weight_zero <- sum(!pos_w)
            if (n_weight_zero > 0) {
                private$.addNotice(
                    "INFO",
                    .("Zero-weight rows excluded"),
                    .fmt(
                        .("Rows excluded for a weight of 0 in '{weight}': {n}. A zero-weight flow has zero width and is not drawn."),
                        n = n_weight_zero, weight = weight_var)
                )
                mydata <- mydata[pos_w, , drop = FALSE]
                row_idx <- row_idx[pos_w]
            }
            list(data = mydata, row_idx = row_idx, n_weight_zero = n_weight_zero)
        },

        # The rows the main diagram draws, and how many were left out for which reason.
        .excludeMainPlotRows = function(mydata, plot_vars, missing_vars, weight_var, weighted, excl) {
            row_idx <- seq_len(nrow(mydata))
            # Partition missingness across plotted variables, missing weights, and
            # zero weights into mutually exclusive counts BEFORE filtering so
            # notices never claim a "(Missing)" stratum that was dropped for
            # missing or zero weight and never double-count overlapping exclusions.
            n_rows_before <- nrow(mydata)
            var_incomplete <- !stats::complete.cases(mydata[, missing_vars, drop = FALSE])
            w_missing <- if (weighted) is.na(mydata[[weight_var]]) else rep(FALSE, n_rows_before)
            w_zero <- if (weighted) (!w_missing & mydata[[weight_var]] <= 0) else rep(FALSE, n_rows_before)

            n_incomplete <- sum(var_incomplete)
            n_var_only <- sum(var_incomplete & !w_missing & !w_zero)
            n_weight_only <- sum(!var_incomplete & w_missing)
            n_both_na <- sum(var_incomplete & w_missing)
            n_var_zero <- sum(var_incomplete & w_zero)
            n_weight_zero <- 0L
            has_axis_missing_drawn <- FALSE

            if (excl) {
                keep_cc <- !var_incomplete
                mydata <- mydata[keep_cc, , drop = FALSE]
                row_idx <- row_idx[keep_cc]
                if (nrow(mydata) == 0) {
                    private$.reject(
                        .("No Complete Data"),
                        .("All observations have missing values in one or more selected variables. Cannot generate plot.")
                    )
                }
                if (weighted) {
                    kept <- private$.dropUnweightedRows(mydata, row_idx, weight_var, complete_axes = TRUE)
                    mydata <- kept$data
                    row_idx <- kept$row_idx
                    n_weight_zero <- kept$n_weight_zero
                }
            } else {
                # Under weighted ggalluvial, remove NA-weight and zero-weight rows
                # BEFORE relabelling missing plotted variables so dropped rows
                # never fabricate an empty "(Missing)" category or footnote.
                if (weighted) {
                    kept <- private$.dropUnweightedRows(mydata, row_idx, weight_var, complete_axes = FALSE)
                    mydata <- kept$data
                    row_idx <- kept$row_idx
                    n_weight_zero <- kept$n_weight_zero
                }
                # Track whether any DRAWN row actually has a missing value in an
                # axis variable (plot_vars) rather than only in a separate fill var.
                has_axis_missing_drawn <- any(!stats::complete.cases(mydata[, plot_vars, drop = FALSE]))
                mydata <- private$.handleMissingValues(
                    mydata,
                    missing_vars,
                    exclude = FALSE
                )
            }

            list(
                data = mydata,
                row_idx = row_idx,
                has_axis_missing_drawn = has_axis_missing_drawn,
                counts = list(
                    n_rows_before = n_rows_before,
                    n_incomplete = n_incomplete,
                    n_var_only = n_var_only,
                    n_weight_only = n_weight_only,
                    n_both_na = n_both_na,
                    n_var_zero = n_var_zero,
                    n_weight_zero = n_weight_zero
                )
            )
        },

        # One row per distinct path through the drawn rows, commonest (or heaviest) first.
        .tabulateFlows = function(flow_rows, plot_vars, weight_var, weighted) {
            # Integer category codes form an unambiguous tuple key. Display text
            # may itself contain the arrow separator and must not identify a group.
            path_key <- do.call(paste, c(lapply(plot_vars, function(v) {
                match(flow_rows[[v]], unique(flow_rows[[v]]))
            }), sep = ":"))
            group_id <- match(path_key, unique(path_key))
            first_rows <- which(!duplicated(group_id))
            path_labels <- do.call(paste, c(lapply(plot_vars, function(v) {
                values <- as.character(flow_rows[[v]][first_rows])
                if (any(grepl(" \u{2192} ", values, fixed = TRUE)))
                    values <- encodeString(values, quote = '"')
                values
            }), sep = " \u{2192} "))
            flows <- data.frame(path = path_labels, n = tabulate(group_id),
                                stringsAsFactors = FALSE)
            if (weighted) {
                w_sum <- tapply(flow_rows[[weight_var]], group_id, sum)
                flows$w <- as.numeric(w_sum[as.character(seq_len(nrow(flows)))])
                total_weight <- sum(flows$w)
                if (!is.finite(total_weight))
                    private$.reject(.("Non-finite Weights"),
                        .("The total weight is too large. Rescale all weights by the same factor and try again."))
                flows$wpct <- flows$w / total_weight
                flows <- flows[order(-flows$w, -flows$n, flows$path), , drop = FALSE]
                # Purely relative tolerance (flows$w[1] > 0 is guaranteed) so
                # tie detection remains invariant under tiny positive weight scales.
                private$.topFlowTies <- sum(abs(flows$w - flows$w[1]) <= 1e-12 * abs(flows$w[1]))
            } else {
                flows$w <- NA_real_
                flows$wpct <- NA_real_
                flows <- flows[order(-flows$n, flows$path), , drop = FALSE]
                private$.topFlowTies <- sum(flows$n == flows$n[1])
            }
            flows$pct <- flows$n / sum(flows$n)
            private$.topFlow <- flows[1, , drop = FALSE]
            list(flows = flows, group_id = group_id, first_rows = first_rows)
        },

        .fillFlowTable = function(flows, weighted, missing_drawn) {
            tbl <- self$results$flowTable
            # Weight columns belong to the engine that uses the weight,
            # not to the mere presence of a weight selection. Under weights
            # (including aggregated frequency tables), label row counts as
            # "Rows" rather than "Cases" so cell rows are not conflated with
            # patient counts.
            tbl$getColumn("n")$setTitle(if (weighted) .("Rows") else .("Cases"))
            tbl$getColumn("pct")$setTitle(if (weighted) .("Percent of rows") else .("Percent of cases"))
            tbl$getColumn("w")$setVisible(weighted)
            tbl$getColumn("wpct")$setVisible(weighted)
            # Data-shaped rows: not an .init() row set, so clear before adding
            # (addRow() never checks for an existing rowKey).
            .deleteTableRows(tbl)
            for (i in seq_len(nrow(flows))) {
                if (i %% 100L == 0L)
                    private$.checkpoint()
                tbl$addRow(rowKey = i, values = list(
                    path = .descriptivesCellText(flows$path[i]), n = flows$n[i],
                    pct = flows$pct[i], w = flows$w[i], wpct = flows$wpct[i]))
            }
            base_note <- if (weighted) {
                .("One row per drawn path through the plotted variables, largest weight first. Rows and Percent of rows count positive-weight rows; Weight total and Percent of weight summarize the weight variable, which sets ribbon width.")
            } else {
                .("One row per path through the plotted variables, commonest first. Percentages are of all plotted rows.")
            }
            if (missing_drawn) {
                base_note <- paste(
                    base_note,
                    .fmt(.("Paths containing '{label}' are included in the percentage denominator."),
                         label = private$.naLabel)
                )
            }
            tbl$setNote("base", base_note, init = FALSE)
        },

        # How many groups the fill scale has to colour. Counted here, from the
        # drawn rows, rather than guessed at render time.
        .countFillGroups = function(mydata, flows, plot_vars, fill_var, engine) {
            if (engine == "ggalluvial") {
                private$.countCategories(mydata[[fill_var]])
            } else {
                switch(self$options$fill,
                    last_variable = private$.countCategories(
                        mydata[[plot_vars[length(plot_vars)]]]),
                    values = length(unique(unlist(lapply(plot_vars, function(v) {
                        as.character(mydata[[v]])
                    })))),
                    all_flows = nrow(flows),
                    private$.countCategories(mydata[[plot_vars[1]]]))
            }
        },

        .noteFillGroups = function(n_fill_groups, fill_var, plot_vars, engine, marg_suppresses_styling) {
            # A separate fill variable with many levels (a patient ID, a site)
            # colours the flows in that many shades and gives an unreadable
            # legend. The axis variables are already checked by
            # .validateVariableTypes; the fill variable was not.
            if (engine == "ggalluvial" && !fill_var %in% plot_vars &&
                    n_fill_groups > 10) {
                private$.addNotice("STRONG_WARNING", .("Too Many Fill Categories"), paste(
                    .fmt(
                        .("Fill variable '{variable}' has {n} distinct categories, so the flows are colored in that many shades and the legend will be hard to read."),
                        variable = fill_var, n = n_fill_groups),
                    .("What to do next: choose a fill variable with fewer categories, or group the less frequent categories with Data > Transform."),
                    sep = "\n"))
            }

            colorPalette <- self$options$colorPalette
            palette_cap <- private$.paletteCapacity[[colorPalette]]
            if (!marg_suppresses_styling && !is.null(palette_cap) &&
                    n_fill_groups > palette_cap) {
                private$.addNotice(
                    "WARNING",
                    .("Color palette stretched"),
                    paste(
                        .fmt(
                            .("The {palette} palette publishes {cap} distinguishable colors, and this diagram has at least {groups} groups to color."),
                            palette = private$.paletteLabel[[colorPalette]], cap = palette_cap, groups = n_fill_groups),
                        .("Why this matters: the extra groups are drawn in shades blended between the published colors, so neighbouring groups can look alike and are hard to tell apart in the legend."),
                        .("What to do next: choose Viridis or Plasma, which stay distinguishable over many groups, or group categories with Data > Transform until the palette fits."),
                        sep = "\n")
                )
            }
        },

        # The small frame plot$state keeps: one row per path, with its weight or row count.
        .compactPlotData = function(mydata, plot_vars, fill_var, weight_var, weighted, engine, first_rows, group_id) {
            count_var <- NULL
            if (engine == "ggalluvial") {
                private$.checkpoint()
                grouping_vars <- unique(c(plot_vars, fill_var))
                if (weighted) {
                    mydata <- private$.aggregateDataForGgalluvial(
                        data = mydata,
                        vars = grouping_vars,
                        weight_var = weight_var
                    )
                } else {
                    # Pre-aggregate unweighted ggalluvial rows so plot$state
                    # stores O(paths) tuples instead of O(N) raw rows.
                    count_var <- ".__alluvial_n__"
                    while (count_var %in% names(mydata)) {
                        count_var <- paste0(count_var, "_")
                    }
                    mydata[[count_var]] <- 1L
                    mydata <- private$.aggregateDataForGgalluvial(
                        data = mydata,
                        vars = grouping_vars,
                        weight_var = count_var
                    )
                }
            } else {
                # Easy Alluvial draws one row per case. Keep one row per path with its
                # row count in plot$state (it is saved in the .omv); .plot() expands it.
                count_var <- ".__alluvial_rows__"
                while (count_var %in% names(mydata)) {
                    count_var <- paste0(count_var, "_")
                }
                mydata <- mydata[first_rows, plot_vars, drop = FALSE]
                mydata[[count_var]] <- tabulate(group_id)
            }
            list(data = mydata, count_var = count_var)
        },

        .prepareMainPlotState = function() {
            # library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): this method only orders the phases;
            #   each one is a method of its own, with what it needs as arguments.
            vars_name <- self$options$vars
            max_vars <- self$options$maxvars
            plot_vars <- utils::head(vars_name, max_vars)
            engine <- self$options$engine
            weight_var <- self$options$weight
            marg_suppresses_styling <- private$.noteMainPlotOptions(vars_name, plot_vars, max_vars, engine)

            has_weight <- !is.null(weight_var) && length(weight_var) > 0 &&
                nzchar(weight_var)
            weighted <- engine == "ggalluvial" && has_weight
            # Validate weight type / NaN / Inf / negative / positive on self$data
            # first, deferring the partial missing-weight warning until after
            # missing-value partitioning so excluded rows are never overcounted.
            if (weighted &&
                    !private$.validateWeightVariable(self$data, weight_var)) {
                return(NULL)
            }

            fill_var <- private$.resolveFillVariable(plot_vars, engine)

            if (weighted &&
                    weight_var %in% unique(c(plot_vars, fill_var))) {
                private$.reject(
                    .("Weight Variable Reused"),
                    .fmt(.("Weight variable '{weight}' must be different from the axis and fill variables."),
                                    weight = weight_var)
                )
            }

            vars_to_select <- plot_vars
            if (engine == "ggalluvial") {
                vars_to_select <- unique(c(vars_to_select, fill_var))
                if (has_weight)
                    vars_to_select <- unique(c(vars_to_select, weight_var))
            } else if (has_weight) {
                private$.addNotice(
                    "STRONG_WARNING",
                    .("Weight Variable Ignored"),
                    paste(
                        .("The weight variable is only supported by the GG Alluvial engine."),
                        .("Switch to the GG Alluvial engine to use weighted flows."),
                        sep = "\n")
                )
            }

            mydata <- jmvcore::select(self$data, vars_to_select)
            if (weighted)
                mydata[[weight_var]] <- jmvcore::toNumeric(mydata[[weight_var]])
            missing_vars <- plot_vars
            if (engine == "ggalluvial")
                missing_vars <- unique(c(missing_vars, fill_var))

            mydata <- private$.normalizeMissingFactors(mydata, missing_vars)

            mydata <- private$.numericAsCategories(mydata, missing_vars, engine)

            excl <- isTRUE(self$options$excl)
            drawn <- private$.excludeMainPlotRows(mydata, plot_vars, missing_vars, weight_var, weighted, excl)
            mydata <- drawn$data

            private$.mainPlotRows <- nrow(mydata)
            private$.mainPlotRowIdx <- drawn$row_idx

            # Flow table and the top path, built from the exact drawn rows before
            # weight aggregation so `n` counts drawn rows and `w` sums weights.
            paths <- private$.tabulateFlows(mydata, plot_vars, weight_var, weighted)
            flows <- paths$flows
            private$.startRun()

            # Count the distinct observed paths that will actually be drawn
            # (after dropping NA-weight and zero-weight rows).
            n_distinct_paths <- nrow(flows)
            if (n_distinct_paths > 100) {
                private$.addNotice(
                    "STRONG_WARNING",
                    .("Complex Visualization"),
                    paste(
                        .fmt(
                            .("The data contain {n} distinct paths through the selected variables. This may produce an overcrowded plot."),
                            n = n_distinct_paths),
                        .("Reduce the number of variables or group infrequent categories."),
                        sep = "\n")
                )
            }

            if (isTRUE(self$options$showFlowTable))
                private$.fillFlowTable(flows, weighted, missing_drawn = !excl && drawn$has_axis_missing_drawn)

            n_fill_groups <- private$.countFillGroups(mydata, flows, plot_vars, fill_var, engine)
            private$.noteFillGroups(n_fill_groups, fill_var, plot_vars, engine, marg_suppresses_styling)

            compact <- private$.compactPlotData(mydata, plot_vars, fill_var, weight_var, weighted, engine,
                                                paths$first_rows, paths$group_id)

            do.call(private$.addReadingNotice, c(
                list(engine = engine, has_weight = weighted, weight_var = weight_var, excl = excl),
                drawn$counts))

            list(
                data = compact$data,
                vars = plot_vars,
                engine = engine,
                fill_var = fill_var,
                n_fill_groups = n_fill_groups,
                weight_var = if (weighted) weight_var else NULL,
                count_var = compact$count_var
            )
        },

        # Everything a reader needs in order to know what the picture represents:
        # what a ribbon's width counts, what happened to missing and zero-weight
        # rows, and which of the options they set the chosen engine does not use.
        .addReadingNotice = function(engine, has_weight, weight_var, excl,
                                     n_rows_before, n_incomplete,
                                     n_var_only = n_incomplete,
                                     n_weight_only = 0L,
                                     n_both_na = 0L,
                                     n_var_zero = 0L,
                                     n_weight_zero = 0L) {
            n_rows_after <- private$.mainPlotRows
            n_weight_na_total <- n_weight_only + n_both_na
            n_total_removed <- n_rows_before - n_rows_after

            width_text <- if (has_weight) {
                .fmt(.("Ribbon width: the total of the weight variable '{weight}' over the rows following that path (each row contributes its weight once; patient-level counts require one row per patient or per-patient weights)."),
                                weight = weight_var)
            } else if (!is.null(attr(self$data, "jmv-weights", exact = TRUE))) {
                .("Dataset weights are active. Ribbon widths, flow table counts and condensation ratios use rows after jamovi expands the dataset frequencies.")
            } else {
                .("Ribbon width: the number of rows following that path (each row counts once; patient-level counts require one row per patient).")
            }

            if (excl) {
                missing_text <- if (n_incomplete == 0) {
                    .("Missing values: no row had a missing value in any plotted variable.")
                } else {
                    .fmt(.("Missing values: {n} of {total} rows had a missing value in a plotted variable and were removed."),
                         n = n_incomplete, total = n_rows_before)
                }
                if (n_weight_only > 0) {
                    missing_text <- paste(missing_text, if (n_incomplete > 0) {
                        .fmt(.("Further rows removed for having no value for the weight variable '{weight}': {n}."),
                             n = n_weight_only, weight = weight_var)
                    } else {
                        .fmt(.("Rows removed for having no value for the weight variable '{weight}': {n}."),
                             n = n_weight_only, weight = weight_var)
                    })
                }
            } else {
                if (n_incomplete == 0) {
                    missing_text <- .("Missing values: no row had a missing value in any plotted variable.")
                    if (n_weight_only > 0) {
                        missing_text <- paste(missing_text,
                            .fmt(.("Rows removed for having no value for the weight variable '{weight}': {n}."),
                                 n = n_weight_only, weight = weight_var))
                    }
                } else if (n_var_only > 0) {
                    missing_text <- .fmt(
                        .("Missing values: {n} of {total} rows had a missing value in a plotted variable with a positive weight and are shown as a '{label}' category, which is drawn like any other category but is not an observed group. Switch on 'Missing-value exclusion (NA)' to drop those rows instead."),
                        n = n_var_only, total = n_rows_before, label = private$.naLabel)
                    if (!has_weight) {
                        missing_text <- .fmt(
                            .("Missing values: {n} of {total} rows had a missing value in a plotted variable. Those cells are shown as a '{label}' category, which is drawn like any other category but is not an observed group. Switch on 'Missing-value exclusion (NA)' to drop those rows instead."),
                            n = n_var_only, total = n_rows_before, label = private$.naLabel)
                    } else if (n_weight_na_total > 0) {
                        if (n_both_na > 0) {
                            missing_text <- paste(missing_text,
                                .fmt(.("Rows removed for having no value for the weight variable '{weight}': {total_w} (also missing a plotted variable: {both})."),
                                     total_w = n_weight_na_total, weight = weight_var, both = n_both_na))
                        } else {
                            missing_text <- paste(missing_text,
                                .fmt(.("Further rows removed for having no value for the weight variable '{weight}': {n}."),
                                     n = n_weight_only, weight = weight_var))
                        }
                    }
                } else {
                    # Every row missing a plotted variable also had a missing or
                    # zero weight, so all were removed and no '(Missing)' category is drawn.
                    if (n_both_na > 0 && n_var_zero == 0) {
                        missing_text <- .fmt(
                            .("Missing values: {both} of {total} rows had missing values in both a plotted variable and the weight variable '{weight}' and were removed, so no '{label}' category is drawn."),
                            both = n_both_na, total = n_rows_before, weight = weight_var, label = private$.naLabel)
                    } else if (n_both_na == 0 && n_var_zero > 0) {
                        missing_text <- .fmt(
                            .("Missing values: {n} of {total} rows had a missing value in a plotted variable with weight 0 in '{weight}' and were removed, so no '{label}' category is drawn."),
                            n = n_var_zero, total = n_rows_before, weight = weight_var, label = private$.naLabel)
                    } else {
                        missing_text <- .fmt(
                            .("Missing values: all {n} of {total} rows with a missing plotted variable also had missing or zero weight in '{weight}' and were removed, so no '{label}' category is drawn."),
                            n = n_incomplete, total = n_rows_before, weight = weight_var, label = private$.naLabel)
                    }
                    if (n_weight_only > 0) {
                        missing_text <- paste(missing_text,
                            .fmt(.("Further rows removed for having no value for '{weight}': {n}."),
                                 n = n_weight_only, weight = weight_var))
                    }
                }
            }

            if (n_weight_zero > 0) {
                n_extra_zero <- if (!excl && n_var_only == 0) n_weight_zero - n_var_zero else n_weight_zero
                if (n_extra_zero > 0) {
                    missing_text <- paste(missing_text,
                        .fmt(.("Rows excluded from the diagram for a weight of 0 in '{weight}': {n}."),
                             n = n_extra_zero, weight = weight_var))
                }
            }
            if (n_total_removed > 0) {
                missing_text <- paste(missing_text,
                    .fmt(.("The diagram is based on the remaining {n} rows."), n = n_rows_after))
            }

            # The option names here are the labels the panel shows: the .a.yaml titles,
            # except the two variable boxes, whose .u.yaml labels differ from them.
            # Only options the user moved away from their default are "ignored";
            # an empty variable box or an unticked checkbox is not.
            if (engine == "ggalluvial") {
                ignored <- c(
                    if (!identical(self$options$fill, "first_variable")) .("Fill by"),
                    if (isTRUE(self$options$marg)) .("Marginal plots"),
                    if (isTRUE(self$options$sankeyStyle) &&
                            !identical(self$options$curveType, "sigmoid"))
                        .("Curve type (overridden to Sigmoid by Sankey styling)"))
                engine_text <- if (length(ignored)) .fmt(
                    .("Ignored by the GG Alluvial engine: {options}."),
                    options = paste(ignored, collapse = ", "))
            } else {
                ignored <- c(
                    if (!is.null(self$options$fillGgalluvial)) .("Fill Variable (GG Alluvial)"),
                    if (!is.null(self$options$weight)) .("Weight Variable (Optional)"),
                    if (isTRUE(self$options$labelNodes)) .("Node labels"),
                    if (isTRUE(self$options$showCounts)) .("Counts on nodes"),
                    if (isTRUE(self$options$sankeyStyle)) .("Sankey styling"),
                    if (!identical(self$options$curveType, "cubic")) .("Curve type"))
                engine_text <- if (length(ignored)) .fmt(
                    .("Ignored by the Easy Alluvial engine: {options}."),
                    options = paste(ignored, collapse = ", "))
            }

            lines <- c(width_text, missing_text, engine_text)

            # A quotable sentence: the top path, its share of rows (and weight
            # total + share of weight when weighted), disclosing ties if any.
            top <- private$.topFlow
            if (!is.null(top) && nrow(top) == 1) {
                n_cases <- private$.mainPlotRows
                n_other_ties <- max(0L, as.integer(private$.topFlowTies) - 1L)
                show_ft <- isTRUE(self$options$showFlowTable)
                top_text <- if (has_weight && !is.na(top$w)) {
                    w_str <- private$.formatWeightValue(top$w)
                    wpct_str <- round(100 * top$wpct, 1)
                    if (n_other_ties > 0L) {
                        .fmt(
                            if (n_other_ties == 1L) {
                                .("Largest weighted path: {path} (weight total {weight}, {wpct}% of weight; {n} of {total} rows, {pct}%; tied with 1 other path).")
                            } else {
                                .("Largest weighted path: {path} (weight total {weight}, {wpct}% of weight; {n} of {total} rows, {pct}%; tied with {others} other paths).")
                            },
                            path = top$path, n = top$n, total = n_cases, pct = round(100 * top$pct, 1),
                            weight = w_str, wpct = wpct_str, others = n_other_ties)
                    } else {
                        .fmt(
                            .("Largest weighted path: {path} (weight total {weight}, {wpct}% of weight; {n} of {total} rows, {pct}%)."),
                            path = top$path, n = top$n, total = n_cases, pct = round(100 * top$pct, 1),
                            weight = w_str, wpct = wpct_str)
                    }
                } else {
                    if (n_other_ties > 0L) {
                        .fmt(
                            if (n_other_ties == 1L) {
                                .("Commonest path: {path} ({n} of {total} cases, {pct}%; tied with 1 other path).")
                            } else {
                                .("Commonest path: {path} ({n} of {total} cases, {pct}%; tied with {others} other paths).")
                            },
                            path = top$path, n = top$n, total = n_cases, pct = round(100 * top$pct, 1),
                            others = n_other_ties)
                    } else {
                        .fmt(
                            .("Commonest path: {path} ({n} of {total} cases, {pct}%)."),
                            path = top$path, n = top$n, total = n_cases, pct = round(100 * top$pct, 1))
                    }
                }
                if (!show_ft) {
                    top_text <- paste(top_text, .("Switch on 'Flow table' to list every path."))
                }
                lines <- c(lines, top_text)
            }

            # The numbers 'Counts on nodes' draws come from the same y aesthetic as
            # the ribbon widths, so under a weight variable they are weight totals.
            if (has_weight && isTRUE(self$options$showCounts)) {
                lines <- c(lines, .("Node numbers: the total of the weight variable in that group (rounded to 1 decimal place for values >= 1, or 3 significant digits below 1) - not a case count."))
            }

            private$.addNotice("INFO", .("How to read this diagram"),
                               paste(lines, collapse = "\n"))
        },

        # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): `visible: (condensationvar)` alone shows the
        #   panel. Data that cannot be condensed leave it without an image, with a notice that says why.
        .prepareCondensationState = function() {
            cond_var <- self$options$condensationvar
            if (is.null(cond_var) || length(cond_var) == 0 || !nzchar(cond_var)) {
                return(NULL)
            }

            if (!cond_var %in% names(self$data)) {
                private$.addNotice("STRONG_WARNING", .("Variable Not Found"), .fmt(
                    .("Condensation variable '{variable}' does not exist in the data. Select a valid variable from the available list."),
                    variable = cond_var))
                return(NULL)
            }

            # The axis variables the main diagram actually draws.
            plot_vars <- utils::head(self$options$vars, self$options$maxvars)
            vars_name <- unique(c(cond_var, plot_vars))
            mydata <- jmvcore::select(self$data, vars_name)
            row_idx <- seq_len(nrow(mydata))
            mydata <- private$.normalizeMissingFactors(mydata, vars_name)
            cond_data <- mydata[[cond_var]]

            # Reject non-finite numeric values (NaN/Inf) before counting levels
            # or factoring, matching axis and fill variable validation.
            if (is.numeric(cond_data) &&
                    (any(is.nan(cond_data)) ||
                     any(!is.finite(cond_data[!is.na(cond_data)])))) {
                private$.addNotice("STRONG_WARNING", .("Non-finite Condensation Variable"), paste(
                    .fmt(
                        .("Condensation variable '{variable}' contains non-finite numeric values (NaN or Inf), so no condensation plot was drawn."),
                        variable = cond_var),
                    .("Select a categorical variable, or clean the values before plotting.")))
                return(NULL)
            }

            # Distinct non-missing values, counted the same way for every storage
            # type (.countCategories). The numeric case hard-stops at the same
            # cutoff as the axis variables.
            unique_values <- private$.countCategories(cond_data)
            if (is.numeric(cond_data) && unique_values > private$.maxNumericCategories) {
                private$.addNotice("STRONG_WARNING", .("Continuous Condensation Variable"), paste(
                    .fmt(
                        .("Condensation variable '{variable}' has {n} distinct numeric values and appears continuous, so no condensation plot was drawn."),
                        variable = cond_var, n = unique_values),
                    .("Select a categorical variable, or group the values with Data > Transform first.")))
                return(NULL)
            }
            private$.warnHighCardinality(cond_var, cond_data)

            # Draw recorded values rather than easyalluvial's 5-bin numeric cut.
            mydata <- private$.factorNumeric(mydata, vars_name)

            if (isTRUE(self$options$excl)) {
                keep_cc <- stats::complete.cases(mydata[, vars_name, drop = FALSE])
                mydata <- mydata[keep_cc, , drop = FALSE]
                row_idx <- row_idx[keep_cc]
            } else {
                mydata <- private$.handleMissingValues(
                    mydata,
                    vars_name,
                    exclude = FALSE
                )
            }
            if (nrow(mydata) == 0) {
                private$.addNotice("STRONG_WARNING", "",
                                   .("No complete observations remain for the condensation plot."))
                return(NULL)
            }

            # Disclose both row-count differences AND equal-size distinct patient
            # subsets between the condensation panel and the main diagram.
            if (!is.null(private$.mainPlotRowIdx) &&
                    !identical(row_idx, private$.mainPlotRowIdx)) {
                if (length(row_idx) != length(private$.mainPlotRowIdx)) {
                    private$.addNotice(
                        "INFO",
                        .("Condensation panel sample"),
                        .fmt(
                            .("The condensation panel is based on {panel} rows; the diagram above uses {diagram}. The two panels require different variables to be recorded, so they drop different rows."),
                            panel = length(row_idx), diagram = length(private$.mainPlotRowIdx)))
                } else {
                    private$.addNotice(
                        "INFO",
                        .("Condensation panel sample"),
                        .fmt(
                            .("Both panels use {panel} rows, but on different subsets of observations because the main diagram and condensation panel require different variables to be recorded."),
                            panel = length(row_idx)))
                }
            }

            # Under weighted ggalluvial, explicitly disclose that plot_condensation
            # always counts unweighted rows and ignores the weight variable.
            weight_var <- self$options$weight
            has_weight <- !is.null(weight_var) && length(weight_var) > 0 && nzchar(weight_var)
            if (identical(self$options$engine, "ggalluvial") && has_weight) {
                private$.addNotice(
                    "INFO",
                    .("Condensation panel unweighted"),
                    .fmt(
                        .("The condensation panel counts unweighted rows and does not use the weight variable '{weight}'."),
                        weight = weight_var))
            }

            cond_data <- private$.computeCondensationData(mydata, cond_var)
            list(
                cond_data = cond_data,
                condensation_var = cond_var,
                n_rows = nrow(mydata),
                var_levels = lapply(mydata, levels),
                var_ordered = vapply(mydata, is.ordered, logical(1))
            )
        },

        # Show the collected notices and clear the previous results, once a run is
        # accepted or when fewer than two variables are chosen.
        .startRun = function() {
            private$.checking <- FALSE
            private$.renderNotices()
            .deleteTableRows(self$results$flowTable)
            self$results$flowTable$setNote("base", NULL)
            self$results$plot$setState(NULL)
            self$results$plot2$setState(NULL)
        },

        .run = function() {

            private$.noticeList <- list()
            private$.naLabel <- .("(Missing)")
            private$.mainPlotRows <- NULL
            private$.mainPlotRowIdx <- NULL
            private$.topFlow <- NULL
            private$.topFlowTies <- 1L

            # Every user-visible string is wrapped in .(); HTML structure stays
            # outside the wrappers and translated text is escaped on the way in.
            # Plot callbacks do not expose a render-safe cancellation point;
            # data preparation is interrupted between its expensive phases.

            # Input Validation ----

            if (is.null(self$options$vars) || length(self$options$vars) == 0) {
                private$.startRun()
                # ToDo Message ----
                esc <- htmltools::htmlEscape
                li <- function(head, body = NULL) {
                    if (is.null(body)) return(paste0("<li>", esc(head), "</li>"))
                    paste0("<li><strong>", esc(head), "</strong> ", esc(body), "</li>")
                }
                box <- function(style, heading, items) {
                    paste0("<div style='", style, "'><h3 style='margin-top: 0;'>", esc(heading), "</h3>",
                           "<ul style='margin-bottom: 0;'>", paste(items, collapse = ""), "</ul></div>")
                }
                todo <- paste0(
                    "<div style='font-family: Arial, sans-serif; color: inherit; padding: 10px;'>",
                    "<h2>", esc(.("Alluvial Diagrams")), "</h2>",
                    "<p>", esc(.("Visualize the flow of categorical data across multiple dimensions.")), "</p>",
                    box("background-color: rgba(33, 144, 255, 0.11); border-left: 4px solid #2196F3; padding: 10px; margin: 10px 0; color: inherit;",
                        .("Quick Start"), c(
                        li(.("Select 2-5 categorical variables (typically 3-4 for clearest layout)")),
                        li(.("Each variable works best with about 3-7 categories for readability")),
                        li(.("For continuous variables, use the categorize function to create groups first")))),
                    box("background-color: rgba(33, 152, 33, 0.07); border-left: 4px solid #4caf50; padding: 10px; margin: 10px 0; color: inherit;",
                        .("Clinical Use Cases"), c(
                        li(.("Patient flow:"), .("Track progression through treatment stages")),
                        li(.("Tumor progression:"), .("Visualize grade/stage transitions")),
                        li(.("Diagnostic pathways:"), .("Show relationships between symptoms, diagnosis and outcomes")),
                        li(.("Demographics:"), .("Explore patterns across age/sex/location categories")))),
                    box("background-color: rgba(255, 203, 33, 0.14); border-left: 4px solid #ffc107; padding: 10px; margin: 10px 0; color: inherit;",
                        .("Tips"), c(
                        li(.("Arrange variables in logical order (e.g., temporal sequence: Grade, Stage, Response)")),
                        li(.("Start with fewer variables and add more once you understand the patterns")),
                        li(.("Use weighted flows (GG Alluvial engine) for aggregated data with frequency counts")),
                        li(.("Switch on marginal histograms to see individual variable distributions")),
                        li(.("Switch on the flow table to list every path with its number of cases")))),
                    "<hr style='margin-top: 15px;'>",
                    "<p style='font-size: 0.9em; text-align: center;'>",
                    esc(.("Ready to begin? Select at least 2 categorical variables from the left panel.")),
                    "</p></div>")

                html <- self$results$todo
                html$setContent(todo)
                html$setVisible(TRUE)

            } else {
                # Hide onboarding message once variables are selected (option state)
                html <- self$results$todo
                html$setContent(" ")
                html$setVisible(FALSE)

                # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
                #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
                private$.checking <- TRUE
                if (!private$.validateAlluvialInputs()) {
                    private$.startRun()
                    return()
                }

                if (private$.usesWeight() && !is.null(attr(self$data, "jmv-weights", exact = TRUE))) {
                    if (!.descriptivesSameWeights(self$data, self$options$weight)) {
                        private$.reject(.("Conflicting Weights"),
                            .("The dataset weights and GG Alluvial weight variable differ. Turn off dataset weighting or select the same frequency column in both places."))
                    }
                    private$.addNotice("INFO", .("Weight Applied Once"),
                        .("The same frequency column is selected for the dataset and GG Alluvial. Each row contributes its weight once. The row counts and condensation panel use the original rows."))
                }

                main_state <- private$.prepareMainPlotState()
                if (is.null(main_state)) {
                    private$.startRun()
                    return()
                }
                self$results$plot$setState(main_state)

                if (!is.null(self$options$condensationvar) &&
                        length(self$options$condensationvar) > 0 &&
                        nzchar(self$options$condensationvar)) {
                    private$.checkpoint()
                }
                condensation_state <- private$.prepareCondensationState()
                if (!is.null(condensation_state))
                    self$results$plot2$setState(condensation_state)
            }

        }

        ,

        .plot = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$data))
                return(FALSE)

            tryCatch({
                varsName <- state$vars
                weight_var <- state$weight_var
                mydata <- state$data
                engine <- state$engine
                if (engine == "easyalluvial" && !is.null(state$count_var) &&
                        state$count_var %in% names(mydata)) {
                    counts <- mydata[[state$count_var]]
                    mydata <- mydata[rep(seq_len(nrow(mydata)), counts),
                                     setdiff(names(mydata), state$count_var), drop = FALSE]
                    rownames(mydata) <- NULL
                }

                fill <- self$options$fill
                maxvars <- self$options$maxvars
                marg <- self$options$marg
                is_marg_easy <- isTRUE(marg) && engine == "easyalluvial"
                colorPalette <- self$options$colorPalette
                enhanced_grad <- isTRUE(self$options$enhancedGradients) &&
                    identical(colorPalette, "default")

                direction <- private$.resolveFlowDirection(
                    orient = self$options$orient,
                    flow_direction = self$options$flowDirection
                )

                ea_safe <- NULL
                rotate_xlabs <- FALSE

                # Generate plot based on selected engine ----
                if (engine == "ggalluvial") {
                    # Axis order is fixed at creation (see .applyFlowDirection).
                    plot <- private$.createGgalluvialPlot(
                        data = mydata,
                        vars = if (direction$reverse) rev(varsName) else varsName,
                        fill_var = state$fill_var,
                        weight_var = weight_var,
                        count_var = state$count_var
                    )
                } else {
                    # Alias reserved internal names (ID, fill, n, alluvial_id, ...)
                    # before calling easyalluvial::alluvial_wide() and restore the
                    # true names via scale_x_discrete(labels = ...). Pass custom
                    # palettes via col_vector_flow so both fills and borders match
                    # while non-fill strata stay neutral greyscale.
                    ea_safe <- private$.safeEasyAlluvialColumns(mydata, varsName)
                    rotate_xlabs <- max(nchar(varsName)) > 5
                    ea_args <- list(
                        data = ea_safe$data,
                        max_variables = maxvars,
                        fill_by = fill,
                        auto_rotate_xlabs = rotate_xlabs,
                        verbose = FALSE
                    )
                    if (!is_marg_easy && (!identical(colorPalette, "default") || enhanced_grad)) {
                        n_cols <- state$n_fill_groups %||% length(unique(mydata[[varsName[1]]]))
                        flow_cols <- private$.resolvePaletteColors(
                            palette = colorPalette,
                            n = n_cols,
                            theme = theme,
                            enhanced_gradients = enhanced_grad
                        )
                        if (!is.null(flow_cols)) {
                            ea_args$col_vector_flow <- flow_cols
                        }
                        # easyalluvial 0.4.0, the version in jamovi's package snapshot,
                        # has no flow_border_size: passing it there aborts the plot
                        # with "unused argument".
                        if (enhanced_grad && "flow_border_size" %in%
                                names(formals(easyalluvial::alluvial_wide))) {
                            ea_args$flow_border_size <- 0.15
                        }
                    }
                    plot <- .quietly(do.call(easyalluvial::alluvial_wide, ea_args))
                }

                # Add marginal histograms if requested (easyalluvial only) ----
                if (is_marg_easy) {
                    if (!is.null(ea_safe) && isTRUE(ea_safe$aliased)) {
                        plot <- .quietly(plot + ggplot2::scale_x_discrete(
                            labels = ea_safe$label_map
                        ))
                    }
                    plot <- .quietly(easyalluvial::add_marginal_histograms(
                        p = plot,
                        data_input = ea_safe$data,
                        keep_labels = TRUE,
                        top = TRUE,
                        plot = FALSE
                    ))
                    # add_marginal_histograms() builds top = paste(title, "-", subtitle),
                    # which renders a stray "-" when title and subtitle are both NULL.
                    if (inherits(plot, "gtable") && length(plot$grobs) > 0) {
                        for (i in seq_along(plot$grobs)) {
                            g <- plot$grobs[[i]]
                            if (inherits(g, "text") && !is.null(g$label) &&
                                    identical(trimws(as.character(g$label)), "-")) {
                                plot$grobs[[i]]$label <- ""
                            }
                        }
                    }
                }

                if (!is_marg_easy) {
                    # Apply color palette / translucent shading on ggalluvial
                    # (easyalluvial already received col_vector_flow above).
                    if (engine == "ggalluvial") {
                        plot <- .quietly(private$.applyColorPalette(plot, colorPalette, theme = theme))
                        if (enhanced_grad) {
                            plot <- .quietly(plot + ggplot2::discrete_scale(
                                "fill",
                                palette = function(n) viridis::mako(n, begin = 0.15, end = 0.85)
                            ))
                        }
                    }

                    # Apply theme style (scales applied first per jamovi guide section 23) ----
                    themeStyle <- self$options$themeStyle
                    plot <- private$.applyThemeStyle(
                        plot,
                        themeStyle,
                        ggtheme = ggtheme,
                        is_easyalluvial = identical(engine, "easyalluvial"),
                        rotate_xlabs = rotate_xlabs
                    )

                    # Configure plot orientation / flow direction + aliased labels ----
                    label_map <- if (!is.null(ea_safe) && isTRUE(ea_safe$aliased)) {
                        ea_safe$label_map
                    } else {
                        NULL
                    }
                    plot <- private$.applyFlowDirection(plot, direction, engine, label_map = label_map)

                    # Apply custom title and subtitle ----
                    usetitle <- self$options$usetitle
                    plotSubtitle <- self$options$plotSubtitle

                    if (usetitle) {
                        mytitle <- self$options$mytitle
                        if (!is.null(plotSubtitle) && plotSubtitle != "") {
                            plot <- plot + ggplot2::labs(title = mytitle, subtitle = plotSubtitle)
                        } else {
                            plot <- plot + ggplot2::ggtitle(mytitle)
                        }
                    } else if (!is.null(plotSubtitle) && plotSubtitle != "") {
                        plot <- plot + ggplot2::labs(subtitle = plotSubtitle)
                    }
                }

                # Render the final plot.
                private$.drawQuietly(plot)
                TRUE

            }, error = function(e) {
                next_step <- if (identical(state$engine, "ggalluvial")) {
                    .("What to try next: switch 'Plot engine' to Easy Alluvial; plot fewer variables; group categories with few cases (Data > Transform); check that every selected variable is still in the data.")
                } else {
                    .("What to try next: switch 'Plot engine' to GG Alluvial; plot fewer variables; group categories with few cases (Data > Transform); check that every selected variable is still in the data.")
                }
                print(private$.messagePlot(paste(
                    private$.wrapText(.("The alluvial diagram could not be drawn.")),
                    "",
                    private$.wrapText(.fmt(.("Reported by R: {message}"), message = conditionMessage(e))),
                    "",
                    private$.wrapText(next_step),
                    sep = "\n")))
                TRUE
            })
        }

        ,

        # Compute greedy sequential condensation steps anchored at `first_var`.
        # Handles all ncol(df) >= 2 uniformly on a 0-100% scale (hline = 50),
        # avoids tidy-eval symbol issues on special variable names, and advances
        # monotonically when redundant/tied variables leave flow counts unchanged.
        .computeCondensationData = function(df, first_var) {
            n_rows <- nrow(df)
            group <- first_var
            remaining <- setdiff(names(df), group)

            # Pre-encode every column once into integer codes 1..K and update
            # the active group equivalence class incrementally per step
            # (O(p * N) upfront + O(p^2 * N) 2-integer pairing instead of
            # O(p^3 * N) repeated match() and multi-column string paste()).
            all_cols <- c(group, remaining)
            col_codes <- stats::setNames(lapply(all_cols, function(v) {
                x <- df[[v]]
                match(x, unique(x))
            }), all_cols)
            col_nlev <- vapply(col_codes, max, integer(1))

            pair_key <- function(gid, max_gid, cand_codes, cand_nlev) {
                if (as.double(max_gid) * as.double(cand_nlev) < 2e9) {
                    (gid - 1L) * cand_nlev + cand_codes
                } else {
                    paste(gid, cand_codes, sep = ":")
                }
            }

            group_id <- col_codes[[group]]
            max_group_id <- col_nlev[[group]]
            n_steps <- length(remaining)
            comb_labels <- character(n_steps)
            flow_counts <- numeric(n_steps)
            pct_values <- numeric(n_steps)

            for (step in seq_len(n_steps)) {
                cand_flows <- vapply(remaining, function(cand) {
                    pk <- pair_key(group_id, max_group_id, col_codes[[cand]], col_nlev[[cand]])
                    length(unique(pk))
                }, integer(1))
                best_idx <- which.min(cand_flows)
                best_var <- remaining[best_idx]
                n_f <- cand_flows[best_idx]
                if (step < n_steps) {
                    best_pk <- pair_key(group_id, max_group_id, col_codes[[best_var]], col_nlev[[best_var]])
                    group_id <- match(best_pk, unique(best_pk))
                    max_group_id <- as.integer(n_f)
                }
                group <- c(group, best_var)
                remaining <- remaining[-best_idx]

                comb_labels[step] <- paste(group, collapse = "\n")
                flow_counts[step] <- as.numeric(n_f)
                pct_values[step] <- 100 * as.numeric(n_f) / n_rows
            }

            max_flows <- max(flow_counts)
            keys <- c(.("Number of distinct paths"), .("Distinct paths per 100 rows"))
            data.frame(
                comb_str = rep(comb_labels, 2L),
                max_flows = rep(max_flows, 2L * n_steps),
                key = factor(rep(keys, each = n_steps), levels = keys),
                value = c(flow_counts, pct_values),
                hline = c(
                    rep(if (max_flows >= 1500) 1500 else NA_real_, n_steps),
                    rep(50, n_steps)
                ),
                stringsAsFactors = FALSE
            )
        }

        ,

        .plot2 = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state))
                return(FALSE)

            tryCatch({
                cond_data <- if (!is.null(state$cond_data)) {
                    state$cond_data
                } else if (!is.null(state$data)) {
                    private$.computeCondensationData(state$data, state$condensation_var)
                } else {
                    return(FALSE)
                }

                plot <- ggplot2::ggplot(
                    cond_data,
                    ggplot2::aes(
                        x = .data$comb_str,
                        y = .data$value,
                        fill = .data$key
                    )
                ) +
                    ggplot2::geom_col(width = 0.5, show.legend = FALSE) +
                    ggplot2::scale_x_discrete(limits = unique(cond_data$comb_str)) +
                    ggplot2::geom_hline(
                        ggplot2::aes(yintercept = .data$hline),
                        linetype = 2,
                        na.rm = TRUE
                    ) +
                    ggplot2::facet_wrap(~key, ncol = 1, scales = "free_y") +
                    ggplot2::scale_fill_manual(
                        values = RColorBrewer::brewer.pal(8, "Blues")[c(4, 7)]
                    ) +
                    ggplot2::theme_minimal() +
                    ggplot2::labs(
                        x = "", y = "",
                        # Say what the dashed lines are, so 50 is not read as a recommended cut-off.
                        caption = if (1500 %in% cond_data$hline)
                            .("Dashed lines are reading guides, not statistical cut-offs: at 50 distinct paths per 100 rows a path holds two rows on average, and above 1500 paths a diagram is hard to read.")
                        else
                            .("The dashed line is a reading guide, not a statistical cut-off: at 50 distinct paths per 100 rows a path holds two rows on average."))

                plot <- .quietly(private$.applyColorPalette(
                    plot, self$options$colorPalette, theme = theme))
                plot <- private$.applyThemeStyle(
                    plot, self$options$themeStyle, ggtheme = ggtheme)
                attr(plot, "data") <- cond_data
                private$.drawQuietly(plot)
                TRUE
            }, error = function(e) {
                print(private$.messagePlot(paste(
                    private$.wrapText(.("The condensation plot could not be drawn.")),
                    "",
                    private$.wrapText(.fmt(.("Reported by R: {message}"), message = conditionMessage(e))),
                    "",
                    private$.wrapText(.("What to try next: choose a categorical condensation variable; group categories with very few cases (Data > Transform).")),
                    sep = "\n")))
                TRUE
            })
        }
    )
)
