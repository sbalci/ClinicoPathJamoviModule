#' @title Automatic Plot Selection
#' @importFrom R6 R6Class
#' @importFrom magrittr %>%
#' @return An \code{R6} class generator object for the \code{statsplot2Class} backend; used internally by the jamovi analysis wrapper and not called directly.



statsplot2Class <- if (requireNamespace('jmvcore'))
    R6::R6Class(
        "statsplot2Class",
        inherit = statsplot2Base,
        private = list(
            # Cache for analysis results to avoid redundant calculations
            .cached_analysis = NULL,
            .cached_plot = NULL,
            # The prepared data the cached plot was built from, so the renderer does not
            # prepare (sample, reshape) the data again.
            .cached_prepared = NULL,
            # TRUE while the renderer prepares data itself: notices belong to .run()
            # (the jwaffle 1.2.1 pattern).
            .suppress_notices = FALSE,
            .plot_used_fallback = FALSE,
            # TRUE when .checkAssumptions() found a sparse 2x2 (the plot then reports Fisher's exact test)
            .sparseFisher = FALSE,
            # module audit 2026-12-07 [LOW]: under Split By each panel picks its own test.
            # Split panels whose sparse 2x2 reports Fisher (NULL when not split), and the
            # levels the odds ratio compares (fisherExactSubtitle()$levels; NULL if they differ).
            .fisherPanels = NULL,
            .fisherLevels = NULL,
            .fisherOmitted = character(0),

            # Plot dimension constants
            .PLOT_DIMENSIONS = list(
                default = list(width = 800, height = 600),
                grouped_native = list(width_per_level = 400, height_per_level = 300, max_width = 1600, max_height = 1200),
                grouped_manual = list(width = 1200, height_per_row = 450, max_height = 1400)
            ),

            # Emit notices via shared native jmvcore::Notice helper
            .noticeList = list(),
            .checking = FALSE,   # TRUE while .run() validates: a refused run must not show its warnings

            .addNotice = function(type, title, content) {
                if (isTRUE(private$.suppress_notices)) return(invisible(NULL))
                # Escape once here, before .noticeText() strips tags: a column named like a
                # tag ("<b>") would otherwise be deleted from the banner. Lossless, since
                # .noticeText() decodes the entities again and no notice carries markup.
                content <- htmltools::htmlEscape(as.character(content))
                # De-duplicate: the same validation runs in both .run and the render path,
                # so skip appending an identical (type+title+content) notice to avoid showing
                # it twice within a single run cycle.
                content_chr <- as.character(content)
                for (existing in private$.noticeList) {
                    if (identical(existing$type, type) &&
                        identical(as.character(existing$title), as.character(title)) &&
                        identical(as.character(existing$content), content_chr)) {
                        return(invisible(NULL))
                    }
                }
                private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                    type = type,
                    title = title,
                    content = content
                )
                if (!private$.checking) private$.renderNotices()   # render-state: .checking (FALSE on a fresh object)
            },

            .renderNotices = function() {
                .renderNativeNotices(self, private$.noticeList)
            },

            # HTML sanitization for security
            .safeHtmlOutput = function(text) {
                if (is.null(text) || length(text) == 0) return("")
                htmltools::htmlEscape(as.character(text), attribute = TRUE)
            },
            
            # Method to invalidate cache when options change
            .invalidateCache = function() {
                private$.cached_analysis <- NULL
                private$.cached_plot <- NULL
                private$.cached_prepared <- NULL
            },

            # Human-readable label for a detected plot type. Kept in sync with the labels
            # passed to .validatePlotData inside each .plot*Stats function so the ERROR
            # notice generated from .run matches the render path and de-duplicates cleanly.
            .plotTypeLabel = function(plot_type) {
                switch(plot_type,
                    "independent_factor_continuous"     = .("violin plot"),
                    "independent_continuous_continuous" = .("scatter plot"),
                    "independent_factor_factor"         = .("bar chart"),
                    "independent_continuous_factor"     = .("horizontal group-comparison plot"),
                    "repeated_factor_continuous"        = .("within-subjects violin plot"),
                    "repeated_factor_factor"            = .("alluvial diagram"),
                    # a variable with no usable values has no detectable type, hence no plot
                    if (grepl("unknown", plot_type, fixed = TRUE)) .("this analysis") else plot_type
                )
            },

            # module audit 2026-12-07 [LOW] (C6): which odds the Fisher odds ratio compares
            # (rows = outcome levels, columns = group levels of table(dep, group)), or "".
            .fisherDirectionText = function() {
                lv <- private$.fisherLevels
                if (is.null(lv)) return("")
                esc <- private$.safeHtmlOutput
                .fmt(.("The odds ratio (conditional maximum-likelihood estimate from Fisher's exact test) is the odds of '{row1}' (rather than '{row2}') in '{col1}' relative to '{col2}'. Above 1, '{row1}' is more frequent in '{col1}'; below 1, it is less frequent."),
                     row1 = esc(lv$row[1]), row2 = esc(lv$row[2]),
                     col1 = esc(lv$col[1]), col2 = esc(lv$col[2]))
            },

            # TRUE when some, but not all, split panels report Fisher's exact test.
            .fisherMixed = function() {
                length(private$.fisherPanels) > 0 && !isTRUE(private$.sparseFisher)
            },

            .fisherOmission = function() {
                if (!length(private$.fisherOmitted)) return("")
                if (is.null(private$.fisherPanels))
                    return(.("The conditional odds ratio is omitted because the estimate or its interval reaches a boundary."))
                .fmt(.("The conditional odds ratio is omitted in {panels} because the estimate or its interval reaches a boundary."),
                     panels = private$.safeHtmlOutput(paste(sQuote(private$.fisherOmitted, FALSE), collapse = ", ")))
            },

            # Optional packages that enable the full range of plot types. Returns the subset
            # that is not installed.
            .getMissingPackages = function() {
                required_packages <- c("ggstatsplot", "ggalluvial", "dplyr", "easyalluvial", "patchwork", "cowplot")
                required_packages[!vapply(required_packages, function(pkg) requireNamespace(pkg, quietly = TRUE), logical(1))]
            },

            # Standardized validation method for plot data
            .validatePlotData = function(prepared_data, plot_type) {
                data <- prepared_data$data
                x_var <- prepared_data$group
                y_var <- prepared_data$dep

                # Basic data validation
                if (nrow(data) < 2) {
                    jmvcore::reject(paste(
                        .fmt(.("Insufficient data for {plotType}."), plotType = plot_type),
                        paste0(" - ", .fmt(.("Variables: {yVar} by {xVar}"), yVar = y_var, xVar = x_var)),
                        paste0(" - ", .fmt(.("Found: {n} observation(s)"), n = nrow(data))),
                        paste0(" - ", .("Required: >=2 observations")),
                        paste0(" - ", .("Check your data filtering.")),
                        sep = "\n"
                    ))
                    return(FALSE)
                }

                # Variable-specific validation based on expected types
                y_data_clean <- data[[y_var]][!is.na(data[[y_var]])]
                x_data_clean <- data[[x_var]][!is.na(data[[x_var]])]

                # Check for sufficient non-missing values
                if (length(y_data_clean) < 2) {
                    jmvcore::reject(paste(
                        .fmt(.("Dependent variable '{yVar}' has insufficient non-missing values for {plotType}."), yVar = y_var, plotType = plot_type),
                        paste0(" - ", .fmt(.("Found: {n} valid value(s)"), n = length(y_data_clean))),
                        paste0(" - ", .("Required: >=2 valid values")),
                        paste0(" - ", .fmt(.("Check for missing data in '{yVar}'."), yVar = y_var)),
                        sep = "\n"
                    ))
                    return(FALSE)
                }

                if (length(x_data_clean) < 2) {
                    jmvcore::reject(paste(
                        .fmt(.("Grouping variable '{xVar}' has insufficient non-missing values for {plotType}."), xVar = x_var, plotType = plot_type),
                        paste0(" - ", .fmt(.("Found: {n} valid value(s)"), n = length(x_data_clean))),
                        paste0(" - ", .("Required: >=2 valid values")),
                        paste0(" - ", .fmt(.("Check for missing data in '{xVar}'."), xVar = x_var)),
                        sep = "\n"
                    ))
                    return(FALSE)
                }

                # Factor-specific validation
                if (is.factor(data[[y_var]])) {
                    y_levels <- length(unique(y_data_clean))
                    if (y_levels < 1) {
                        jmvcore::reject(paste(
                            .fmt(.("Factor variable '{yVar}' has no valid levels for {plotType}."), yVar = y_var, plotType = plot_type),
                            paste0(" - ", .("All values are missing after data cleaning")),
                            paste0(" - ", .fmt(.("Check data for: {vals}"), vals = paste(unique(data[[y_var]]), collapse = ', '))),
                            sep = "\n"
                        ))
                        return(FALSE)
                    }
                }

                if (is.factor(data[[x_var]])) {
                    x_levels <- length(unique(x_data_clean))
                    if (x_levels < 1) {
                        jmvcore::reject(paste(
                            .fmt(.("Factor variable '{xVar}' has no valid levels for {plotType}."), xVar = x_var, plotType = plot_type),
                            paste0(" - ", .("All values are missing after data cleaning")),
                            paste0(" - ", .fmt(.("Check data for: {vals}"), vals = paste(unique(data[[x_var]]), collapse = ', '))),
                            sep = "\n"
                        ))
                        return(FALSE)
                    }
                }

                return(TRUE)
            },
            
            # Private function to detect variable types and analysis parameters
            .detectAnalysisType = function(force_refresh = FALSE) {
                # Return cached result if available and no refresh requested
                if (!is.null(private$.cached_analysis) && !force_refresh) {
                    return(private$.cached_analysis)
                }
                # Return early if no variables selected
                if (is.null(self$options$dep) || is.null(self$options$group)) {
                    return(NULL)
                }
                
                # Get variable data
                mydep <- self$data[[self$options$dep]]
                mygroup <- self$data[[self$options$group]]

                # Helper: treat integer-coded small-cardinality variables as categorical
                .infer_type <- function(v, label) {
                    contin <- c("integer", "numeric", "double")

                    if (inherits(v, "factor") || inherits(v, "ordered")) return("factor")

                    # Handle character and logical variables (common in clinical data;
                    # high-cardinality / identifier checks run uniformly in .run())
                    if (is.character(v) || is.logical(v)) {
                        unique_vals <- length(unique(v[!is.na(v)]))
                        if (unique_vals > 0) return("factor")
                        return("unknown")
                    }

                    # Handle numeric variables
                    #
                    # release review 2026-12-21 [MEDIUM]: a numeric column is continuous. jamovi
                    # already delivers Nominal/Ordinal columns (integer-coded ones included) as
                    # factors, so a numeric column here is one the user declared Continuous; an R
                    # caller converts with factor(). Re-guessing from the number of distinct whole
                    # numbers turned 12 patients' integer ages into a 12 x 2 chi-square table.
                    # A few distinct whole numbers still get a hint, never a different test.
                    if (inherits(v, contin)) {
                        v_fin <- v[is.finite(v)]
                        unique_vals <- length(unique(v_fin))
                        if (unique_vals > 0 && unique_vals <= 5 &&
                            all(abs(v_fin - round(v_fin)) < .Machine$double.eps^0.5)) {
                            private$.addNotice(
                                'INFO',
                                .("Continuous variable with few values"),
                                .fmt(
                                    .("'{label}' is a continuous variable with only {uniqueVals} distinct whole-number values, so it is analyzed as a measurement. If the values are category codes (for example 1, 2 and 3 for three grades), set its measure type to Nominal or Ordinal in jamovi (in R, convert it with factor())."),
                                    label = label,
                                    uniqueVals = unique_vals
                                )
                            )
                        }
                        return("continuous")
                    }

                    return("unknown")
                }
                
                dep_type <- .infer_type(mydep, self$options$dep)
                group_type <- .infer_type(mygroup, self$options$group)
                
                # Get other options (with allowlist backstops against out-of-band mutation)
                direction <- if (isTRUE(self$options$direction %in% c("independent", "repeated"))) self$options$direction else "independent"
                distribution <- if (isTRUE(self$options$distribution %in% c("p", "np", "r", "bf"))) self$options$distribution else "p"
                alluvsty <- if (isTRUE(self$options$alluvsty %in% c("t1", "t2"))) self$options$alluvsty else "t1"
                
                # Create analysis type identifier
                plot_type <- paste(direction, group_type, dep_type, sep = "_")
                
                # Create and cache analysis information
                analysis_info <- list(
                    dep_type = dep_type,
                    group_type = group_type,
                    direction = direction,
                    distribution = distribution,
                    alluvsty = alluvsty,
                    plot_type = plot_type,
                    dep_var = self$options$dep,
                    group_var = self$options$group,
                    grvar = self$options$grvar
                )
                
                # Add warnings for unexpected variable types - surfaced via the notices output
                # (base warning() is not reliably shown in the jamovi UI).
                if (dep_type == "unknown" || group_type == "unknown") {
                    private$.addNotice(
                        'WARNING',
                        .("Unexpected Variable Types"),
                        paste(
                            .("Unexpected variable types detected."),
                            paste0(" - ", analysis_info$dep_var, ": ", class(mydep)[1]),
                            paste0(" - ", analysis_info$group_var, ": ", class(mygroup)[1]),
                            paste0(" - ", .("Analysis may not work as expected.")),
                            sep = "\n"
                        )
                    )
                }
                
                # Cache the result
                private$.cached_analysis <- analysis_info
                
                return(analysis_info)
            },

            .generateExplanationMessage = function(analysis_info) {
                # Format variable descriptions with their types
                dep_var_safe <- private$.safeHtmlOutput(analysis_info$dep_var)
                group_var_safe <- private$.safeHtmlOutput(analysis_info$group_var)
                dep_type_safe <- private$.safeHtmlOutput(analysis_info$dep_type)
                group_type_safe <- private$.safeHtmlOutput(analysis_info$group_type)

                # Generate HTML explanation message based on plot type
                html <- "<div style='background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #2196f3; padding: 15px; margin: 10px 0; border-radius: 4px; color: inherit;'>"
                html <- paste0(html, "<h4 style='margin-top: 0; color: #1976d2;'>", .("Plot Selection Summary"), "</h4>")

                # Main message based on plot type
                base_message <- switch(analysis_info$plot_type,
                    "independent_factor_continuous" = paste0(
                        "<p>",
                        .fmt(
                            .("<strong>Violin plot</strong> will be used to compare <code>{depVar}</code> <em>({depType})</em> between independent groups defined by <code>{groupVar}</code> <em>({groupType})</em>."),
                            depVar = dep_var_safe, depType = dep_type_safe, groupVar = group_var_safe, groupType = group_type_safe
                        ),
                        "</p>"
                    ),
                    "independent_continuous_continuous" = paste0(
                        "<p>",
                        .fmt(
                            .("<strong>Scatter plot</strong> will examine the relationship between <code>{groupVar}</code> <em>({groupType})</em> and <code>{depVar}</code> <em>({depType})</em>."),
                            groupVar = group_var_safe, groupType = group_type_safe, depVar = dep_var_safe, depType = dep_type_safe
                        ),
                        "</p>"
                    ),
                    "independent_factor_factor" = paste0(
                        "<p>",
                        .fmt(
                            .("<strong>Bar chart</strong> will compare <code>{depVar}</code> <em>({depType})</em> across categories of <code>{groupVar}</code> <em>({groupType})</em>."),
                            depVar = dep_var_safe, depType = dep_type_safe, groupVar = group_var_safe, groupType = group_type_safe
                        ),
                        "</p>"
                    ),
                    "independent_continuous_factor" = paste0(
                        "<p>",
                        .fmt(
                            .("<strong>Horizontal group-comparison plot</strong> will compare <code>{depVar}</code> <em>({depType})</em> with <code>{groupVar}</code> <em>({groupType})</em>."),
                            depVar = dep_var_safe, depType = dep_type_safe, groupVar = group_var_safe, groupType = group_type_safe
                        ),
                        "</p>",
                        "<p>",
                        .("<strong>Tip:</strong> Consider switching variables for a more conventional visualization."),
                        "</p>"
                    ),
                    "repeated_factor_continuous" = paste0(
                        "<p>",
                        .fmt(
                            .("<strong>Paired violin plot</strong> will compare <code>{depVar}</code> <em>({depType})</em> between repeated measurements defined by <code>{groupVar}</code> <em>({groupType})</em>."),
                            depVar = dep_var_safe, depType = dep_type_safe, groupVar = group_var_safe, groupType = group_type_safe
                        ),
                        "</p>",
                        "<p style='font-size: 0.9em;'>",
                        .("<strong>Advanced options:</strong> For more customization, use <code>jjstatsplot::jjwithinstats</code>. To verify results, use a paired samples t-test (<code>jmv::ttestPS</code>) for two conditions or a repeated measures ANOVA (<code>jmv::anovaRM</code>) for three or more."),
                        "</p>"
                    ),
                    "repeated_continuous_continuous" = paste0(
                        "<p>",
                        .fmt(
                            .("<strong>Basic scatter plot</strong> will be generated for repeated measurements of <code>{groupVar}</code> and <code>{depVar}</code>."),
                            groupVar = group_var_safe, depVar = dep_var_safe
                        ),
                        "</p>",
                        "<div>",
                        .("<strong>Limited Support:</strong> Specialized functions don't support this combination. Consider:"),
                        "<br><ul style='margin: 5px 0; padding-left: 20px;'>",
                        "<li>", .("Using 'independent' design instead"), "</li>",
                        "<li>", .("Creating difference scores"), "</li>",
                        "<li>", .("Using correlation analysis"), "</li>",
                        "</ul></div>"
                    ),
                    "repeated_factor_factor" = paste0(
                        "<p>",
                        .fmt(
                            .("<strong>Alluvial diagram</strong> will show repeated measurements of <code>{depVar}</code> <em>({depType})</em> and <code>{groupVar}</code> <em>({groupType})</em>."),
                            depVar = dep_var_safe, depType = dep_type_safe, groupVar = group_var_safe, groupType = group_type_safe
                        ),
                        "</p>"
                    ),
                    "repeated_continuous_factor" = paste0(
                        "<p>",
                        .fmt(
                            .("<strong>Basic visualization</strong> will be generated for <code>{depVar}</code> vs <code>{groupVar}</code> in repeated measures."),
                            depVar = dep_var_safe, groupVar = group_var_safe
                        ),
                        "</p>",
                        "<div>",
                        .("<strong>Limited Support:</strong> Consider alternatives:"),
                        "<br><ul style='margin: 5px 0; padding-left: 20px;'>",
                        "<li>", .fmt(.("Switching variables (<code>{groupVar}</code> as dependent)"), groupVar = group_var_safe), "</li>",
                        "<li>", .("Using 'independent' design"), "</li>",
                        "<li>", .("Creating summary scores"), "</li>",
                        "</ul></div>"
                    ),
                    # Default case
                    paste0(
                        "<p>",
                        .fmt(
                            .("<strong>Basic ggplot2 visualization</strong> will be used for <code>{depVar}</code> vs <code>{groupVar}</code> with {direction} design."),
                            depVar = dep_var_safe, groupVar = group_var_safe, direction = private$.safeHtmlOutput(analysis_info$direction)
                        ),
                        "</p>",
                        "<p style='color: inherit;'><em>",
                        .("Specialized statistical plots are not available for this combination."),
                        "</em></p>"
                    )
                )

                html <- paste0(html, base_message)

                # Add notes about option applicability
                notes_html <- ""

                # Wrap explanation notes in .() and spell Cramér's V with \u00e9
                # Note about statistical approach
                if (identical(analysis_info$plot_type, "repeated_factor_factor")) {
                    notes_html <- paste0(notes_html,
                        "<p style='background-color: rgba(33, 152, 239, 0.13); padding: 8px; border-radius: 4px; font-size: 0.9em; color: inherit;'>",
                        .("<strong>Note:</strong> Statistical approach option does not apply to descriptive alluvial diagrams."),
                        "</p>"
                    )
                } else if (identical(analysis_info$plot_type, "independent_factor_factor")) {
                    if (identical(analysis_info$distribution, "bf")) {
                        notes_html <- paste0(notes_html,
                            "<p style='background-color: rgba(33, 152, 239, 0.13); padding: 8px; border-radius: 4px; font-size: 0.9em; color: inherit;'>",
                            .("<strong>Note:</strong> Bayesian statistical approach computes a Gunel-Dickey contingency-table Bayes factor and posterior Cram\u00e9r's V."),
                            "</p>"
                        )
                    } else if (isTRUE(private$.sparseFisher)) {
                        # Sparse 2 x 2: the plot, sentence and summary report Fisher's exact test
                        # with an odds ratio; say the same here (module audit 2026-12-07).
                        notes_html <- paste0(notes_html,
                            "<p style='background-color: rgba(33, 152, 239, 0.13); padding: 8px; border-radius: 4px; font-size: 0.9em; color: inherit;'>",
                            .("Expected counts below 5 in the 2 \u00d7 2 table led to the use of Fisher's exact test."),
                            " ", private$.fisherDirectionText(), " ", private$.fisherOmission(),
                            "</p>"
                        )
                    } else if (private$.fisherMixed()) {
                        notes_html <- paste0(notes_html,
                            "<p style='background-color: rgba(33, 152, 239, 0.13); padding: 8px; border-radius: 4px; font-size: 0.9em; color: inherit;'>",
                            .fmt(.("Fisher's exact test is reported in {panels} because some expected counts are below 5. Other tested panels use Pearson's chi-square test and bias-corrected Cram\u00e9r's V."),
                                 panels = private$.safeHtmlOutput(paste(sQuote(private$.fisherPanels, FALSE), collapse = ", "))),
                            " ", private$.fisherDirectionText(), " ", private$.fisherOmission(),
                            "</p>"
                        )
                    } else {
                        notes_html <- paste0(notes_html,
                            "<p style='background-color: rgba(33, 152, 239, 0.13); padding: 8px; border-radius: 4px; font-size: 0.9em; color: inherit;'>",
                            .("<strong>Note:</strong> Frequentist and robust approaches use Pearson's Chi-square test and bias-corrected Cram\u00e9r's V for categorical comparisons (select Bayesian for a contingency-table Bayes factor)."),
                            "</p>"
                        )
                    }
                }

                # Note about alluvial style
                if (analysis_info$plot_type == "repeated_factor_factor") {
                    notes_html <- paste0(notes_html,
                        "<p style='background-color: rgba(33, 159, 43, 0.1); padding: 8px; border-radius: 4px; font-size: 0.9em; color: inherit;'>",
                        .("<strong>Alluvial style option is available</strong> for this repeated categorical comparison."),
                        "</p>"
                    )
                } else if (analysis_info$direction == "repeated") {
                    notes_html <- paste0(notes_html,
                        "<p style='background-color: rgba(33, 152, 239, 0.13); padding: 8px; border-radius: 4px; font-size: 0.9em; color: inherit;'>",
                        .("<strong>Note:</strong> Alluvial style option only applies to repeated factor vs factor comparisons."),
                        "</p>"
                    )
                }

                # Plot type information
                plot_type_safe <- private$.safeHtmlOutput(analysis_info$plot_type)
                notes_html <- paste0(
                    notes_html,
                    "<p style='color: inherit; font-size: 0.85em; margin-top: 10px;'>",
                    .fmt(
                        .("<strong>Technical details:</strong> Plot type: <code>{plotType}</code> | Variables: <code>{depVar}</code> ({depType}) vs <code>{groupVar}</code> ({groupType})"),
                        plotType = plot_type_safe, depVar = dep_var_safe, depType = dep_type_safe,
                        groupVar = group_var_safe, groupType = group_type_safe
                    ),
                    "</p>"
                )

                html <- paste0(html, notes_html, "</div>")

                return(html)
            },
            
            # Generate clinical interpretation for results
            .generateClinicalInterpretation = function(analysis_info) {
                dep_var_safe <- private$.safeHtmlOutput(analysis_info$dep_var)
                group_var_safe <- private$.safeHtmlOutput(analysis_info$group_var)

                # Start HTML container
                html <- "<div style='background-color: rgba(114, 184, 33, 0.1); border-left: 4px solid #689f38; padding: 15px; margin: 10px 0; border-radius: 4px; color: inherit;'>"
                html <- paste0(html, "<h4 style='margin-top: 0; color: #558b2f;'>", .("Clinical Interpretation"), "</h4>")

                # Main interpretation based on plot type
                interpretation <- switch(analysis_info$plot_type,
                    "independent_factor_continuous" = paste0(
                        "<p>",
                        .fmt(
                            .("This <strong>violin plot</strong> compares the distribution of <code>{depVar}</code> between different <code>{groupVar}</code> groups."),
                            depVar = dep_var_safe, groupVar = group_var_safe
                        ),
                        "</p>",
                        "<ul style='margin: 10px 0; padding-left: 20px;'>",
                        "<li>", .("<strong>Medians:</strong> Center lines show typical values in each group"), "</li>",
                        "<li>", .("<strong>Spread:</strong> Taller violins and wider interquartile boxes indicate greater variability"), "</li>",
                        "<li>", .("<strong>Distribution shape:</strong> Violin width reveals data density (concentration of observations) at different values"), "</li>",
                        "<li>", .("<strong>Statistical testing:</strong> Included when applicable to assess group differences"), "</li>",
                        "</ul>"
                    ),
                    "independent_continuous_continuous" = paste0(
                        "<p>",
                        if (identical(analysis_info$distribution, "np"))
                            .fmt(
                                .("This <strong>scatter plot</strong> examines the monotonic relationship (Spearman's rank correlation) between <code>{groupVar}</code> and <code>{depVar}</code>. Perfect rank alignments use an exact two-sided permutation probability conditional on the observed ties. The Bonett-Wright interval is unavailable at perfect alignment or with fewer than four pairs."),
                                groupVar = group_var_safe, depVar = dep_var_safe
                            )
                        else if (identical(analysis_info$distribution, "r"))
                            .fmt(
                                .("This <strong>scatter plot</strong> uses a 20% Winsorized Pearson correlation between <code>{groupVar}</code> and <code>{depVar}</code>. With g = floor(0.20 \u00d7 n) observations clamped in each tail, the test uses n - 2g - 2 degrees of freedom. The percentile bootstrap interval uses 599 paired resamples."),
                                groupVar = group_var_safe, depVar = dep_var_safe
                            )
                        else
                            .fmt(
                                .("This <strong>scatter plot</strong> examines the linear relationship between <code>{groupVar}</code> and <code>{depVar}</code>."),
                                groupVar = group_var_safe, depVar = dep_var_safe
                            ),
                        "</p>",
                        "<ul style='margin: 10px 0; padding-left: 20px;'>",
                        "<li>", .("<strong>Trend line:</strong> The line fits ordinary linear regression to the original measurements, even when the correlation uses ranks or Winsorized values."), "</li>",
                        "<li>", .("<strong>Confidence bands:</strong> The shaded area describes uncertainty in the fitted mean. The correlation interval appears separately when available."), "</li>",
                        "<li>", .fmt(.("<strong>Positive slope:</strong> Higher {groupVar} values \u2192 higher {depVar} values"), groupVar = group_var_safe, depVar = dep_var_safe), "</li>",
                        "<li>", .("<strong>Correlation:</strong> Tighter scatter around line indicates stronger association"), "</li>",
                        "</ul>"
                    ),
                    "independent_factor_factor" = paste0(
                        "<p>",
                        .fmt(
                            .("This <strong>bar chart</strong> compares the frequency distribution of <code>{depVar}</code> categories across <code>{groupVar}</code> groups."),
                            depVar = dep_var_safe, groupVar = group_var_safe
                        ),
                        "</p>",
                        "<ul style='margin: 10px 0; padding-left: 20px;'>",
                        "<li>", .("<strong>Bar height:</strong> Represents count or proportion in each category"), "</li>",
                        "<li>", .("<strong>Height differences:</strong> Indicate varying proportions between groups"), "</li>",
                        "<li>", if (isTRUE(private$.sparseFisher) && !identical(analysis_info$distribution, "bf"))
                            .("<strong>Statistical test:</strong> Fisher's exact test evaluates independence between variables (used because this 2 \u00d7 2 table has expected counts below 5)")
                        else if (private$.fisherMixed() && !identical(analysis_info$distribution, "bf"))
                            .("<strong>Statistical test:</strong> Fisher's exact test in the split panels whose 2 \u00d7 2 table has expected counts below 5, and the Chi-square test in the others, evaluates independence between variables")
                        else
                            .("<strong>Statistical test:</strong> Chi-square test (or Bayesian contingency-table test when Bayesian approach is selected) evaluates independence between variables"), "</li>",
                        "<li>", .("<strong>Patterns:</strong> Look for systematic differences across groups"), "</li>",
                        "</ul>"
                    ),
                    "repeated_factor_continuous" = paste0(
                        "<p>",
                        .fmt(
                            # module audit 2026-12-07 [LOW]: not only two conditions, and not only a mean change.
                            .("This <strong>paired violin plot</strong> compares <code>{depVar}</code> across the repeated time points or conditions (<code>{groupVar}</code>)."),
                            depVar = dep_var_safe, groupVar = group_var_safe
                        ),
                        "</p>",
                        "<ul style='margin: 10px 0; padding-left: 20px;'>",
                        "<li>", .("<strong>Connected points:</strong> Show individual subject changes over time"), "</li>",
                        "<li>", .("<strong>Distribution shift:</strong> Shows the overall change across the time points or conditions"), "</li>",
                        "<li>", .("<strong>Statistical test:</strong> A paired comparison of the conditions; the test and its effect size follow the selected statistical approach and are named in the plot subtitle"), "</li>",
                        "<li>", .("<strong>Individual variability:</strong> Lines show subject-specific responses"), "</li>",
                        "</ul>"
                    ),
                    "repeated_factor_factor" = paste0(
                        "<p>",
                        .fmt(
                            .("This <strong>alluvial diagram</strong> shows how subjects transition between <code>{depVar}</code> categories from <code>{groupVar}</code>."),
                            depVar = dep_var_safe, groupVar = group_var_safe
                        ),
                        "</p>",
                        "<ul style='margin: 10px 0; padding-left: 20px;'>",
                        "<li>", .("<strong>Flow thickness:</strong> Represents the number of subjects in each transition"), "</li>",
                        "<li>", .("<strong>Pathways:</strong> Show movement between categories over time"), "</li>",
                        "<li>", .("<strong>Applications:</strong> Tracking disease stages, treatment responses, or classifications"), "</li>",
                        "<li>", .("<strong>Stability:</strong> Straight flows = stable categories; crossed flows = changes"), "</li>",
                        "</ul>"
                    ),
                    "independent_continuous_factor" = paste0(
                        "<p>",
                        .fmt(
                            .("This <strong>horizontal group-comparison plot</strong> shows the distribution of <code>{groupVar}</code> values within each <code>{depVar}</code> category."),
                            groupVar = group_var_safe, depVar = dep_var_safe
                        ),
                        "</p>",
                        "<ul style='margin: 10px 0; padding-left: 20px;'>",
                        "<li>", .("<strong>Individual dots:</strong> Each represents a single observation"), "</li>",
                        "<li>", .("<strong>Central tendency:</strong> Compare typical values between categories"), "</li>",
                        "<li>", .("<strong>Spread:</strong> Horizontal spread shows variability within categories"), "</li>",
                        "<li>", .("<strong>Outliers:</strong> Isolated dots may represent unusual cases"), "</li>",
                        "</ul>"
                    ),
                    # Default for unsupported combinations
                    paste0(
                        "<p>",
                        .fmt(
                            .("This <strong>basic plot</strong> shows the relationship between <code>{depVar}</code> and <code>{groupVar}</code>."),
                            depVar = dep_var_safe, groupVar = group_var_safe
                        ),
                        "</p>",
                        "<p style='color: inherit;'><em>",
                        .("While specialized statistical tests aren't available for this combination, the visualization can still provide valuable insights about patterns in your data."),
                        "</em></p>"
                    )
                )

                html <- paste0(html, interpretation)

                # Add assumption notes based on statistical approach
                if (analysis_info$dep_type == "continuous" || analysis_info$group_type == "continuous" ||
                    (identical(analysis_info$plot_type, "independent_factor_factor") && identical(analysis_info$distribution, "bf"))) {
                    assumption_html <- "<div style='background-color: rgba(255, 255, 255, 0.06); padding: 10px; margin-top: 10px; border-radius: 4px; border: 1px solid #ddd; color: inherit;'>"
                    assumption_html <- paste0(assumption_html, "<h5 style='margin-top: 0; color: inherit;'>", .("Statistical Approach"), "</h5>")

                    if (analysis_info$distribution == "p") {
                        assumption_html <- paste0(
                            assumption_html,
                            "<p style='margin: 5px 0;'>",
                            .("<strong>Parametric:</strong> Assumes normally distributed data. Best for continuous variables with bell-shaped distributions."),
                            "</p>",
                            "<p style='font-size: 0.85em; color: inherit;'>",
                            .("<strong>When to use:</strong> Data appears symmetric, no extreme outliers, n\u226530 per group"),
                            "</p>"
                        )
                    } else if (analysis_info$distribution == "np") {
                        assumption_html <- paste0(
                            assumption_html,
                            "<p style='margin: 5px 0;'>",
                            .("<strong>Nonparametric:</strong> Distribution-free method. Suitable for skewed data, ordinal scales, or when normality assumptions are violated."),
                            "</p>",
                            "<p style='font-size: 0.85em; color: inherit;'>",
                            .("<strong>When to use:</strong> Skewed data, outliers present, ordinal scales, small samples"),
                            "</p>"
                        )
                    } else if (analysis_info$distribution == "r") {
                        assumption_html <- paste0(
                            assumption_html,
                            "<p style='margin: 5px 0;'>",
                            .("<strong>Robust:</strong> Less sensitive to outliers. Good choice when data contains extreme values that might affect standard tests."),
                            "</p>",
                            "<p style='font-size: 0.85em; color: inherit;'>",
                            .("<strong>When to use:</strong> Outliers present but meaningful, heavy-tailed distributions"),
                            "</p>"
                        )
                    } else if (analysis_info$distribution == "bf") {
                        assumption_html <- paste0(
                            assumption_html,
                            "<p style='margin: 5px 0;'>",
                            .("<strong>Bayesian:</strong> Quantifies relative evidence for the alternative vs. null hypothesis (Jeffreys, 1961; Lee &amp; Wagenmakers, 2013)."),
                            "</p>",
                            "<ul style='margin: 5px 0; padding-left: 20px; font-size: 0.9em;'>",
                            "<li>", .("BF10 &gt; 3: Moderate evidence for the alternative"), "</li>",
                            "<li>", .("BF10 &gt; 10: Strong evidence for the alternative"), "</li>",
                            "<li>", .("BF10 &gt; 30: Very strong evidence for the alternative"), "</li>",
                            "<li>", .("1/3 \u2264 BF10 \u2264 3: Inconclusive / anecdotal evidence"), "</li>",
                            "<li>", .("BF10 &lt; 1/3: Moderate or stronger evidence for the null hypothesis"), "</li>",
                            "</ul>",
                            "<p style='margin: 5px 0;'>",
                            .("Bayes factors depend on the prior. The ggstatsplot default prior is used (Cauchy, scale 0.707, for mean comparisons; Gunel-Dickey a = 1 for contingency tables); the result sentence states the prior actually applied."),
                            "</p>",
                            "<p style='font-size: 0.85em; color: inherit;'>",
                            .("<strong>When to use:</strong> Want to quantify evidence, need to support null hypothesis"),
                            "</p>"
                        )
                    }

                    assumption_html <- paste0(assumption_html, "</div>")
                    html <- paste0(html, assumption_html)
                }

                html <- paste0(html, "</div>")

                return(html)
            },
            
            # Check statistical assumptions and provide warnings
            .checkAssumptions = function(analysis_info, data, subject_id = NULL) {
                private$.sparseFisher <- FALSE
                private$.fisherPanels <- NULL
                private$.fisherLevels <- NULL
                private$.fisherOmitted <- character(0)

                dep_data <- data[[analysis_info$dep_var]]
                group_data <- data[[analysis_info$group_var]]

                valid_dep <- !is.na(dep_data) & (!is.numeric(dep_data) | is.finite(dep_data))
                valid_grp <- !is.na(group_data) & (!is.numeric(group_data) | is.finite(group_data))
                complete_mask <- valid_dep & valid_grp

                # Sample size checks (use independent subject count for repeated continuous designs)
                total_n <- if (identical(analysis_info$plot_type, "repeated_factor_continuous") &&
                               !is.null(subject_id) && subject_id %in% names(data)) {
                    length(unique(data[[subject_id]][complete_mask & !is.na(data[[subject_id]])]))
                } else {
                    sum(complete_mask)
                }
                if (total_n < 10) {
                    private$.addNotice(
                        'STRONG_WARNING',
                        .("Very Small Sample"),
                        paste(
                            .fmt(.("Only {n} complete observations."), n = total_n),
                            paste0(" - ", .("Power is very low and asymptotic p-values can be inaccurate at this size")),
                            paste0(" - ", .("Report the effect size with its confidence interval; both will be very imprecise")),
                            paste0(" - ", .("State the sample-size limitation in any report")),
                            sep = "\n"
                        )
                    )
                } else if (total_n < 30) {
                    private$.addNotice(
                        'STRONG_WARNING',
                        .("Small Sample Size"),
                        paste(
                            .fmt(.("Small sample size detected (n={n})."), n = total_n),
                            paste0(" - ", .("Sample size alone does not determine the appropriate test")),
                            paste0(" - ", .("Consider robust statistical methods")),
                            paste0(" - ", .("Results may have reduced statistical power")),
                            sep = "\n"
                        )
                    )
                }

                # Identify continuous and categorical variables symmetrically (handles
                # independent_continuous_factor where dep and group roles are reversed)
                has_continuous <- analysis_info$dep_type == "continuous" ||
                    identical(analysis_info$plot_type, "independent_continuous_factor")
                cont_var <- if (analysis_info$dep_type == "continuous") analysis_info$dep_var else analysis_info$group_var
                cont_data <- if (analysis_info$dep_type == "continuous") dep_data[complete_mask] else group_data[complete_mask]
                cat_data <- if (analysis_info$group_type == "factor") {
                    group_data[complete_mask]
                } else if (identical(analysis_info$plot_type, "independent_continuous_factor")) {
                    dep_data[complete_mask]
                } else {
                    NULL
                }

                # Parametric assumption checks
                if (analysis_info$distribution == "p" && has_continuous && length(cont_data) > 0) {
                    # Check for extreme outliers (beyond 3.5 IQR) WITHIN each group: a
                    # real group difference widens the pooled IQR and hides them.
                    grp <- if (!is.null(cat_data)) droplevels(as.factor(cat_data)) else rep(1L, length(cont_data))
                    extreme_outliers <- sum(unlist(tapply(cont_data, grp, function(v) {
                        v <- v[is.finite(v)]
                        if (length(v) < 5) return(0L)
                        q <- stats::quantile(v, c(0.25, 0.75))
                        iqr <- q[[2]] - q[[1]]
                        sum(v < q[[1]] - 3.5 * iqr | v > q[[2]] + 3.5 * iqr)
                    })), na.rm = TRUE)
                    if (extreme_outliers > 0) {
                        private$.addNotice(
                            'STRONG_WARNING',
                            .("Extreme Outliers Detected"),
                            paste(
                                .fmt(.("Extreme outliers detected in {var}."), var = cont_var),
                                paste0(" - ", .fmt(.("Found: {n} extreme outlier(s) (>3.5 IQR within its group)"), n = extreme_outliers)),
                                paste0(" - ", .("Consider robust statistical approach (distribution='r')")),
                                paste0(" - ", .("Outliers may unduly influence parametric results")),
                                sep = "\n"
                            )
                        )
                    }

                    # Reminder, not a finding: it depends on n alone, so INFO
                    # release review 2026-12-06 [LOW]: it speaks of groups and violin shape, so a
                    #   scatter plot (continuous by continuous, no grouping) does not get it.
                    if (total_n < 100 && !is.null(cat_data)) {
                        private$.addNotice(
                            'INFO',
                            .("Normality Check"),
                            paste(
                                .fmt(.("Consider checking distribution visually (n={n})."), n = total_n),
                                paste0(" - ", .("Inspect distributions and outliers within each group")),
                                paste0(" - ", .("Consider nonparametric approach if data appears skewed")),
                                paste0(" - ", .("Inspect violin plot shape for distributional form")),
                                sep = "\n"
                            )
                        )
                    }
                }

                # Zero within-group variance check for continuous-by-group comparisons
                if (has_continuous && !is.null(cat_data) && is.numeric(cont_data) && length(cont_data) >= 2) {
                    grp_fac <- droplevels(as.factor(cat_data))
                    if (nlevels(grp_fac) >= 2) {
                        grp_vars <- tapply(cont_data, grp_fac, function(v) {
                            v <- v[is.finite(v)]
                            if (length(v) >= 2) stats::var(v) else NA_real_
                        })
                        zero_var_grps <- names(grp_vars)[!is.na(grp_vars) & grp_vars == 0]
                        if (length(zero_var_grps) > 0) {
                            private$.addNotice(
                                'STRONG_WARNING',
                                .("Zero Within-Group Variance"),
                                paste(
                                    .fmt(
                                        .("Group(s) {groups} have zero variance in '{var}' (all observations are identical)."),
                                        groups = paste(sQuote(zero_var_grps, FALSE), collapse = ', '),
                                        var = cont_var
                                    ),
                                    paste0(" - ", .("Heteroscedastic parametric tests (Welch's t-test / Welch's ANOVA) and trimmed-means tests divide by within-group variance and may be undefined")),
                                    paste0(" - ", .("Consider using the Nonparametric approach (distribution='np')")),
                                    sep = "\n"
                                )
                            )
                        }
                    }
                }

                # Group size balance check for between-subjects designs (both orientations)
                if (analysis_info$direction == "independent" && !is.null(cat_data) && length(cat_data) > 0) {
                    group_sizes <- table(droplevels(as.factor(cat_data)))
                    if (length(group_sizes) >= 2) {
                        min_group <- min(group_sizes)
                        max_group <- max(group_sizes)
                        if (min_group > 0 && max_group / min_group > 4) {
                            private$.addNotice(
                                'WARNING',
                                .("Unbalanced Group Sizes"),
                                paste(
                                    .("Unbalanced group sizes detected."),
                                    paste0(" - ", .fmt(.("Smallest group: {n}"), n = min_group)),
                                    paste0(" - ", .fmt(.("Largest group: {n}"), n = max_group)),
                                    paste0(" - ", .fmt(.("Ratio: {ratio}:1"), ratio = round(max_group / min_group, 1))),
                                    paste0(" - ", .("Results may be less reliable with imbalanced designs")),
                                    sep = "\n"
                                )
                            )
                        }

                        # Very small group sizes
                        if (min_group < 5) {
                            private$.addNotice(
                                'STRONG_WARNING',
                                .("Very Small Group Sizes"),
                                paste(
                                    .("Very small group size(s) detected."),
                                    paste0(" - ", .fmt(.("Minimum group size: {n}"), n = min_group)),
                                    paste0(" - ", .("Consider combining groups if scientifically appropriate")),
                                    paste0(" - ", .("Consider exact statistical methods for small samples")),
                                    paste0(" - ", .("Statistical power may be severely limited")),
                                    sep = "\n"
                                )
                            )
                        }
                    }
                }

                # Expected cell count check for frequentist contingency tables
                if (identical(analysis_info$plot_type, "independent_factor_factor") &&
                    !identical(analysis_info$distribution, "bf") && total_n >= 2) {
                    # module audit 2026-12-07 [LOW]: under Split By only the panels are tested
                    # (.plotBarStats per panel), so decide Fisher vs chi-square per panel below.
                    is_split <- !is.null(analysis_info$grvar) && analysis_info$grvar %in% names(data)
                    tbl <- table(droplevels(as.factor(dep_data[complete_mask])),
                                 droplevels(as.factor(group_data[complete_mask])))
                    if (!is_split && nrow(tbl) >= 2 && ncol(tbl) >= 2) {
                        exp_cells <- tryCatch(suppressWarnings(stats::chisq.test(tbl)$expected),
                                              error = function(e) NULL)
                        if (!is.null(exp_cells) && any(exp_cells < 5)) {
                            private$.sparseFisher <- identical(dim(tbl), c(2L, 2L))
                            if (private$.sparseFisher)
                                private$.fisherLevels <- tryCatch(fisherExactSubtitle(tbl)$levels,
                                                                  error = function(e) NULL)
                            if (private$.sparseFisher && is.null(private$.fisherLevels))
                                private$.fisherOmitted <- "All"
                            advice <- if (private$.sparseFisher)
                                .("The plot and the result sentence report Fisher's exact test instead of the chi-squared test")
                            else
                                .("Consider merging sparse categories or a Bayesian contingency analysis (distribution='bf')")
                            private$.addNotice(
                                'WARNING',
                                .("Small Expected Cell Counts"),
                                paste(
                                    .fmt(.("One or more contingency table cells have expected counts < 5 (minimum expected = {minExp})."), minExp = round(min(exp_cells), 1)),
                                    paste0(" - ", .("Asymptotic Pearson Chi-square p-values may be inaccurate in sparse tables")),
                                    paste0(" - ", advice),
                                    sep = "\n"
                                )
                            )
                        }
                    }
                    if (is_split) {
                        gv_col <- data[[analysis_info$grvar]]
                        sparse_strata <- character(0)
                        fisher_strata <- character(0)
                        tested_strata <- character(0)
                        fisher_levels <- list()
                        for (lv in levels(droplevels(as.factor(gv_col)))) {
                            m_lv <- complete_mask & !is.na(gv_col) & (as.character(gv_col) == lv)
                            if (sum(m_lv) < 2) next
                            tb_lv <- table(droplevels(as.factor(dep_data[m_lv])),
                                           droplevels(as.factor(group_data[m_lv])))
                            if (nrow(tb_lv) >= 2 && ncol(tb_lv) >= 2) {
                                tested_strata <- c(tested_strata, lv)
                                exp_lv <- tryCatch(suppressWarnings(stats::chisq.test(tb_lv)$expected),
                                                   error = function(e) NULL)
                                if (!is.null(exp_lv) && any(exp_lv < 5)) {
                                    sparse_strata <- c(sparse_strata, lv)
                                    if (identical(dim(tb_lv), c(2L, 2L))) {
                                        fisher_strata <- c(fisher_strata, lv)
                                        lvls <- tryCatch(fisherExactSubtitle(tb_lv)$levels, error = function(e) NULL)
                                        if (is.null(lvls))
                                            private$.fisherOmitted <- c(private$.fisherOmitted, lv)
                                        else
                                            fisher_levels[[length(fisher_levels) + 1L]] <- lvls
                                    }
                                }
                            }
                        }
                        private$.fisherPanels <- fisher_strata
                        private$.sparseFisher <- length(fisher_strata) > 0 &&
                            setequal(fisher_strata, tested_strata)
                        if (length(fisher_levels) > 0 &&
                            all(vapply(fisher_levels, identical, logical(1), fisher_levels[[1]])))
                            private$.fisherLevels <- fisher_levels[[1]]
                        if (length(sparse_strata) > 0) {
                            q <- function(x) paste(sQuote(x, FALSE), collapse = ', ')
                            other_sparse <- setdiff(sparse_strata, fisher_strata)
                            private$.addNotice(
                                'WARNING',
                                .("Small Expected Cell Counts in Split Panels"),
                                paste(c(
                                    .fmt(.("Expected contingency cell counts are below 5 in split panel(s): {strata}."), strata = q(sparse_strata)),
                                    if (length(fisher_strata) > 0)
                                        paste0(" - ", .fmt(.("Panel(s) {strata}: the plot and the result sentence report Fisher's exact test instead of the chi-squared test."),
                                                           strata = q(fisher_strata))),
                                    if (length(other_sparse) > 0)
                                        paste0(" - ", .fmt(.("Panel(s) {strata}: asymptotic Pearson Chi-square p-values may be inaccurate; consider merging sparse categories or a Bayesian contingency analysis (distribution='bf')."),
                                                           strata = q(other_sparse)))),
                                    collapse = "\n"
                                )
                            )
                        }
                    }
                }

                invisible(NULL)
            },

            # Per-panel one-row statistics from a ggstatsplot figure (or a
            # patchwork of them). Empty when the figure carries no test or when
            # the test statistic / Bayes factor is non-finite (NaN / NA).
            .extractStats = function(plot) {
                if (is.null(plot)) return(list())
                st <- tryCatch(suppressWarnings(ggstatsplot::extract_stats(plot)), error = function(e) NULL)
                if (is.null(st)) return(list())
                has_valid_stat <- function(df) {
                    if (is.null(df) || nrow(df) == 0) return(FALSE)
                    has_stat <- !is.null(df[["statistic"]]) && length(df[["statistic"]]) > 0 && is.finite(df[["statistic"]][1])
                    has_bf   <- !is.null(df[["bf10"]])      && length(df[["bf10"]]) > 0      && is.finite(df[["bf10"]][1])
                    # an exact test (Fisher) has a p-value and no test statistic
                    has_exact <- !is.null(df[["p.value"]]) && length(df[["p.value"]]) > 0 &&
                        is.finite(df[["p.value"]][1]) && !is.null(df[["statistic"]]) && is.na(df[["statistic"]][1])
                    # An exactly linear Winsorized pair has an infinite t statistic.
                    has_correlation <- !is.null(df[["correlation.report"]]) &&
                        is.finite(df[["p.value"]][1])
                    has_stat || has_bf || has_exact || has_correlation
                }
                if ("subtitle_data" %in% names(st)) {
                    sd_single <- st[["subtitle_data"]]
                    if (!has_valid_stat(sd_single)) return(list())
                    return(list(list(label = NULL, sd = as.data.frame(sd_single))))
                }
                out <- list()
                for (i in seq_along(st)) {
                    sd <- if (is.list(st[[i]])) st[[i]][["subtitle_data"]] else NULL
                    if (!has_valid_stat(sd)) next
                    title <- tryCatch(plot[[i]]$labels$title, error = function(e) NULL)
                    out[[length(out) + 1]] <- list(label = if (is.null(title)) NULL else as.character(title), sd = as.data.frame(sd))
                }
                out
            },

            # Retain the side of the 5% threshold for raw and adjusted probabilities.
            .pText = function(p) {
                if (p < 0.001) return("< 0.001")
                near <- .jjPValueNearCutoff(p, 0.05, 3L)
                paste0("= ", if (is.null(near)) sprintf("%.3f", p) else near)
            },

            # One copy-ready sentence from a one-row statsExpressions result.
            .sentence = function(sd, dep, group, label = NULL, subjects = FALSE) {
                esc <- private$.safeHtmlOutput
                if (!is.null(sd[["correlation.report"]])) {
                    result <- esc(sd[["correlation.report"]][1L])
                    if (is.null(label))
                        return(.fmt(.("{dep} by {group} yielded {result}."),
                                    dep = esc(dep), group = esc(group), result = result))
                    return(.fmt(.("{dep} by {group} in {panel} yielded {result}."),
                                dep = esc(dep), group = esc(group), panel = esc(label), result = result))
                }
                fmt <- function(x) {
                    if (is.null(x) || length(x) == 0 || is.na(x[1])) return("NA")
                    x <- x[1]
                    if (abs(x) >= 1e6 || (x != 0 && abs(x) < 1e-3)) return(formatC(x, digits = 3, format = "g"))
                    base::format(signif(x, 3), scientific = FALSE, trim = TRUE, big.mark = ",")
                }
                p_text <- function(p) {
                    if (is.null(p) || is.na(p[1])) return(.("p not available"))
                    paste("p", private$.pText(p[1]))
                }
                n <- if (!is.null(sd[["n.obs"]])) sd[["n.obs"]][1] else NA
                effect <- ""
                if (!is.null(sd[["estimate"]]) && !is.na(sd[["estimate"]][1])) {
                    ci <- ""
                    if (!is.null(sd[["conf.low"]]) && !is.na(sd[["conf.low"]][1])) {
                        level <- if (!is.null(sd[["conf.level"]])) round(100 * sd[["conf.level"]][1]) else 95
                        ci <- paste0(" ", .fmt(
                            if (!is.null(sd[["bf10"]])) .("({level}% credible interval {lo} to {hi})")
                            else .("({level}% CI {lo} to {hi})"),
                            level = as.integer(level), lo = fmt(sd[["conf.low"]]), hi = fmt(sd[["conf.high"]])))
                    }
                    raw_es <- if (!is.null(sd[["effectsize"]])) as.character(sd[["effectsize"]][1]) else .("effect size")
                    if (grepl("^Bayesian t-test$", raw_es, ignore.case = TRUE)) {
                        raw_es <- .("posterior difference")
                    }
                    es_name <- esc(raw_es)
                    effect <- sprintf("; %s = %s%s", es_name, fmt(sd[["estimate"]]), ci)
                }
                core <- if (!is.null(sd[["bf10"]])) {
                    prior <- if (!is.null(sd[["prior.distribution"]]))
                        paste0(" ", .fmt(.("(prior: {dist}, scale {scale})"),
                                         dist = esc(sd[["prior.distribution"]][1]), scale = fmt(sd[["prior.scale"]]))) else ""
                    sprintf("BF10 = %s%s", fmt(sd[["bf10"]]), prior)
                } else if (!is.null(sd[["statistic"]]) && is.na(sd[["statistic"]][1])) {
                    p_text(sd[["p.value"]])
                } else {
                    df <- c(if (!is.null(sd[["df"]])) sd[["df"]][1], if (!is.null(sd[["df.error"]])) sd[["df.error"]][1])
                    df <- df[!is.na(df)]
                    .fmt(.("test statistic = {stat}{df}, {p}"), stat = fmt(sd[["statistic"]]),
                         df = if (length(df)) paste0(" (df = ", paste(vapply(df, fmt, ""), collapse = ", "), ")") else "",
                         p = p_text(sd[["p.value"]]))
                }
                n_text <- if (isTRUE(subjects)) .fmt(.("n = {n} subjects"), n = n) else paste0("n = ", n)
                if (is.null(label))
                    .fmt(.("{dep} by {group}: {method}; {core}{effect}; {nText}."),
                         dep = esc(dep), group = esc(group), method = esc(sd[["method"]][1]),
                         core = core, effect = effect, nText = n_text)
                else
                    .fmt(.("{dep} by {group}, {panel}: {method}; {core}{effect}; {nText}."),
                         dep = esc(dep), group = esc(group), panel = esc(label), method = esc(sd[["method"]][1]),
                         core = core, effect = effect, nText = n_text)
            },

            .buildSummary = function(stats, has_test, approach, analysis_info, omitted_panels = character(0),
                                     contrast = NULL, boundary_note = "") {
                box <- function(body) {
                    paste0(
                        "<div style='padding: 12px; border-left: 4px solid #1976d2; background-color: rgba(33, 152, 239, 0.08); color: inherit;'>",
                        "<p style='margin-top: 0;'><strong>", .("Result sentence"), "</strong></p>", body, "</div>")
                }
                if (!has_test) {
                    return(box(paste0("<p>", .("This figure is descriptive; no statistical test applies to this combination of variables."), "</p>")))
                }
                boundary_html <- if (nzchar(boundary_note))
                    paste0("<p>", private$.safeHtmlOutput(boundary_note), "</p>") else ""
                if (length(stats) == 0) {
                    if (nzchar(boundary_html) && !length(omitted_panels)) return(box(boundary_html))
                    return(box(paste0(
                        "<p>",
                        .fmt(
                            .("The {approach} test could not be computed for this comparison; the figure is shown without a test result (see the warning above)."),
                            approach = private$.safeHtmlOutput(approach)
                        ),
                        "</p>", boundary_html
                    )))
                }
                subjects <- identical(analysis_info$plot_type, "repeated_factor_continuous")
                sent_dep <- if (identical(analysis_info$plot_type, "independent_continuous_factor"))
                    analysis_info$group_var else analysis_info$dep_var
                sent_grp <- if (identical(analysis_info$plot_type, "independent_continuous_factor"))
                    analysis_info$dep_var else analysis_info$group_var
                sentences_html <- paste(vapply(stats, function(st) {
                    paste0("<p>", private$.sentence(st$sd, sent_dep, sent_grp, st$label, subjects = subjects), "</p>")
                }, ""), collapse = "")
                mult_html <- ""
                if (length(stats) >= 2L) {
                    raw_p <- vapply(stats, function(st) {
                        if (!is.null(st$sd[["bf10"]]) && any(is.finite(suppressWarnings(as.numeric(st$sd[["bf10"]]))))) {
                            return(NA_real_)
                        }
                        pv <- suppressWarnings(as.numeric(st$sd[["p.value"]][1]))
                        if (length(pv) == 1L && is.finite(pv)) pv else NA_real_
                    }, numeric(1))
                    valid_idx <- which(is.finite(raw_p))
                    if (length(valid_idx) >= 2L) {
                        p_holm <- stats::p.adjust(raw_p[valid_idx], method = "holm")
                        p_bh   <- stats::p.adjust(raw_p[valid_idx], method = "BH")
                        fmt_p <- private$.pText
                        parts  <- vapply(seq_along(valid_idx), function(j) {
                            idx <- valid_idx[j]
                            lbl <- if (!is.null(stats[[idx]]$label) && nzchar(stats[[idx]]$label))
                                private$.safeHtmlOutput(stats[[idx]]$label)
                            else
                                .fmt(.("Panel {idx}"), idx = idx)
                            sprintf("%s (p_Holm %s, p_FDR %s)", lbl, fmt_p(p_holm[j]), fmt_p(p_bh[j]))
                        }, character(1))
                        mult_html <- paste0(
                            "<p><em>",
                            .fmt(
                                .("Multiple-testing adjustment across {n} split panels (Holm-Bonferroni / BH-FDR): {details}."),
                                n = length(valid_idx),
                                details = paste(parts, collapse = "; ")
                            ),
                            "</em></p>"
                        )
                    }
                }
                omitted_html <- if (length(omitted_panels) > 0) {
                    paste0(
                        "<p><em>",
                        .fmt(
                            if (identical(analysis_info$plot_type, "independent_continuous_continuous"))
                                .("A correlation could not be estimated for split panel(s) {panels}.")
                            else
                                .("Note: Statistics could not be computed for split panel(s) {panels} (fewer than 2 groups or zero variation within the panel)."),
                            panels = paste(sQuote(vapply(omitted_panels, private$.safeHtmlOutput, ""), FALSE), collapse = ", ")
                        ),
                        "</em></p>"
                    )
                } else ""
                # module audit 2026-12-07 [LOW] (C6): say which odds a Fisher odds ratio compares.
                has_cmle <- any(vapply(stats, function(st) {
                    es <- st$sd[["effectsize"]]
                    !is.null(es) && identical(as.character(es[1]), "odds ratio (conditional MLE)")
                }, logical(1)))
                dir_text <- trimws(paste(if (has_cmle) private$.fisherDirectionText() else "",
                                         private$.fisherOmission()))
                dir_html <- if (nzchar(dir_text)) paste0("<p><em>", dir_text, "</em></p>") else ""
                # release review 2026-12-21 [LOW]: a signed two-group effect size needs its contrast.
                # ggstatsplot/statsExpressions estimate first level minus second level for every
                # approach (Hedges' g, rank-biserial r, AKP, Bayesian difference), between and within.
                has_est <- any(vapply(stats, function(st) {
                    est <- st$sd[["estimate"]]
                    !is.null(est) && length(est) > 0 && !is.na(est[1])
                }, logical(1)))
                contrast_html <- if (!is.null(contrast) && has_est) {
                    paste0("<p><em>", .fmt(
                        .("Each effect size compares '{lv1}' with '{lv2}': a negative value means lower {y} in '{lv1}' than in '{lv2}'."),
                        lv1 = private$.safeHtmlOutput(contrast$lv[1]), lv2 = private$.safeHtmlOutput(contrast$lv[2]),
                        y = private$.safeHtmlOutput(contrast$y)
                    ), "</em></p>")
                } else ""
                box(paste0(sentences_html, contrast_html, dir_html, mult_html, omitted_html, boundary_html))
            },

            .init = function() {
                dims <- private$.PLOT_DIMENSIONS
                grvar <- self$options$grvar
                if (!is.null(grvar) && nzchar(grvar) && !is.null(self$data) && grvar %in% names(self$data)) {
                    # .init() gets factor levels but no rows (module audit 2026-12-21).
                    n_lvl <- .jjPanelCount(self$data[[grvar]])
                    if (n_lvl > 0L) {
                        rows <- ceiling(n_lvl / 2)
                        new_width <- dims$grouped_manual$width
                        new_height <- max(dims$default$height, min(rows * dims$grouped_manual$height_per_row, dims$grouped_manual$max_height))
                        self$results$plot$setSize(new_width, new_height)
                        return(invisible(NULL))
                    }
                }
                self$results$plot$setSize(dims$default$width, dims$default$height)
            },

            # Show the held notices and clear the previous run's panels.
            .startRun = function() {
                private$.checking <- FALSE
                private$.renderNotices()
                # module audit 2026-12-07 [LOW] (C2): the client skips an "" Html update, so a
                # ticked panel kept its old text when the run ended early.
                self$results$summary$setContent("<div></div>")
                self$results$ExplanationMessage$setContent("<div></div>")
            },

            # Shown until both variables are chosen.
            .showWelcome = function() {
                todo <- paste0(
                    "<div style='padding: 20px; background-color: rgba(88, 88, 88, 0.06); border-radius: 8px; color: inherit;'>",
                    "<h3 style='color: #1976d2; margin-top: 0;'>", .("Welcome to Automatic Plot Selection"), "</h3>",
                    "<p style='font-size: 14px;'>", .("This tool automatically selects the most appropriate statistical visualization based on your variable types."), "</p>",
                    "<h4 style='color: inherit;'>", .("Getting Started:"), "</h4>",
                    "<ol style='font-size: 13px;'>",
                    "<li>", .("Select a <strong>Dependent Variable</strong> (y-axis, outcome)"), "</li>",
                    "<li>", .("Select a <strong>Grouping Variable</strong> (x-axis, comparison groups)"), "</li>",
                    "<li>", .("Configure <strong>Study Design</strong> and <strong>Statistical Approach</strong>"), "</li>",
                    "</ol>",
                    "<p style='font-size: 12px; color: inherit;'><em>", .("Powered by ggstatsplot and ggalluvial packages. Please cite jamovi and these packages."), "</em></p>",
                    "</div>"
                )

                self$results$todo$setVisible(TRUE)
                self$results$todo$setContent(todo)
            },

            # Surface any missing optional packages through the notices output (the panels are
            # rewritten by every run, the notice list is not).
            .noticeMissingPackages = function() {
                missing_packages <- private$.getMissingPackages()
                if (length(missing_packages) > 0) {
                    install_cmd <- paste0("install.packages(c('", paste(missing_packages, collapse = "', '"), "'))")
                    private$.addNotice(
                        'WARNING',
                        .("Optional Packages Missing"),
                        paste(
                            .fmt(.("Optional packages are not installed: {pkgs}."), pkgs = paste(missing_packages, collapse = ', ')),
                            paste0(" - ", .fmt(.("Install with: {cmd}"), cmd = install_cmd)),
                            paste0(" - ", .("Basic functionality still works; some plot types may fall back to simpler visualizations.")),
                            sep = "\n"
                        )
                    )
                }
            },

            # n_used must count rows the STATISTICS can use, not rows in the
            # frame. With `Exclude missing values` off (the default) missing
            # values are left in place and ggstatsplot drops them itself, so
            # nrow() over-reported N: 180 rows with 155 usable outcomes was
            # announced as "Observations used: 180 of 180".
            .countUsedRows = function(analysis_info, prepared_data) {
                data <- prepared_data$data
                n_total <- nrow(self$data)
                .an_vars <- Filter(Negate(is.null), list(
                    analysis_info$dep_var, analysis_info$group_var, analysis_info$grvar))
                .an_vars <- intersect(unlist(.an_vars), names(data))
                n_used <- if (length(.an_vars))
                    sum(stats::complete.cases(data[, .an_vars, drop = FALSE]))
                else nrow(data)
                n_dropped_na <- if (isTRUE(prepared_data$sampled) || isTRUE(prepared_data$reshaped_wide))
                    (nrow(data) - n_used) + (if (!is.null(prepared_data$dropped)) prepared_data$dropped else 0L)
                else
                    max(0L, n_total - n_used)
                .dv <- analysis_info$dep_var
                .gv <- analysis_info$group_var
                .dg_vars <- intersect(c(.dv, .gv), names(data))
                .cc_dg <- if (length(.dg_vars))
                    stats::complete.cases(data[, .dg_vars, drop = FALSE])
                else rep(TRUE, nrow(data))
                list(total = n_total, used = n_used, dropped = n_dropped_na, complete = .cc_dg)
            },

            # Refuse a comparison that has nothing to compare: one category or group, an identifier
            # used as a grouping variable, or a constant outcome. `complete` marks the rows with both variables.
            .requireVariation = function(analysis_info, prepared_data, complete) {
                .dv <- analysis_info$dep_var
                .gv <- analysis_info$group_var
                # A comparison needs at least two groups. With one, every
                # "difference" is vacuous, yet the run reported success.
                if (identical(analysis_info$plot_type, "repeated_factor_factor")) {
                    time_columns <- if (isTRUE(prepared_data$reshaped_wide)) {
                        prepared_data$tp_cols
                    } else {
                        intersect(c(.dv, .gv), names(prepared_data$data))
                    }
                    .all_tp_vals <- unlist(lapply(time_columns, function(col) {
                        as.character(prepared_data$data[[col]][complete])
                    }), use.names = FALSE)
                    .all_tp_vals <- .all_tp_vals[!is.na(.all_tp_vals)]
                    if (length(unique(.all_tp_vals)) < 2) {
                        jmvcore::reject(.fmt(
                            .("'{var}' takes a single category across all timepoints, so no transitions exist to display. Choose an outcome with at least two categories."),
                            var = .dv
                        ))
                    }
                } else if (!is.null(.gv) && .gv %in% names(prepared_data$data)) {
                    .n_grp <- length(unique(prepared_data$data[[.gv]][complete]))
                    if (.n_grp < 2) {
                        jmvcore::reject(.fmt(
                            .("'{var}' has a single level with complete observations, so there is nothing to compare against. Choose a grouping variable with at least two levels."),
                            var = .gv
                        ))
                    }
                }

                # A grouping variable with (almost) one level per row is an
                # identifier, not a grouping. ggstatsplot would still run its
                # k(k-1)/2 pairwise tests (25 s for 200 levels here) and then die
                # with "not enough observations", so stop before drawing.
                .cat_var <- if (isTRUE(prepared_data$reshaped_wide)) {
                    NULL
                } else if (analysis_info$group_type == "factor") {
                    .gv
                } else if (identical(analysis_info$plot_type, "independent_continuous_factor")) {
                    .dv
                } else {
                    NULL
                }
                if (!is.null(.cat_var) && .cat_var %in% names(prepared_data$data)) {
                    .lv <- length(unique(stats::na.omit(prepared_data$data[[.cat_var]])))
                    .nn <- sum(!is.na(prepared_data$data[[.cat_var]]))
                    if (.lv > 20 && .lv > .nn / 2) {
                        jmvcore::reject(.fmt(
                            .("'{var}' has {nLevels} levels for {nObs} observations - about one level per row - so it looks like an identifier, not a grouping variable. Choose a variable with a few groups."),
                            var = .cat_var, nLevels = .lv, nObs = .nn
                        ))
                    } else if (.lv > 20) {
                        # module audit 2026-12-07 [LOW]: the bar chart and the alluvial diagram
                        # run no pairwise tests; only the group-comparison plots do.
                        .many_msg <- if (analysis_info$plot_type %in% c("independent_factor_factor", "repeated_factor_factor"))
                            .fmt(.("'{var}' has {nLevels} levels, which spreads the counts thinly across the table and crowds the figure; consider collapsing levels."),
                                 var = .cat_var, nLevels = .lv)
                        else
                            .fmt(.("'{var}' has {nLevels} levels. The comparison runs {nTests} pairwise tests, which is slow and crowds the figure; consider collapsing levels."),
                                 var = .cat_var, nLevels = .lv, nTests = .lv * (.lv - 1) / 2)
                        private$.addNotice('STRONG_WARNING', .("Many groups"), .many_msg)
                    }
                }

                # Plot selection infers the variable TYPE from the data, so a
                # constant numeric outcome (one unique value) is read as a
                # factor and the whole analysis silently switches from a
                # continuous comparison to a categorical one.
                if (!identical(analysis_info$plot_type, "repeated_factor_factor") &&
                    !is.null(.dv) && .dv %in% names(prepared_data$data)) {
                    .vals <- prepared_data$data[[.dv]][complete]
                    if (length(.vals) > 0 && length(unique(.vals)) < 2) {
                        jmvcore::reject(.fmt(
                            .("'{var}' takes a single value, so it cannot be compared across groups. Choose an outcome that varies."),
                            var = .dv
                        ))
                    }
                }
            },

            # Split panels are drawn one level at a time; a level with fewer
            # than two complete rows cannot be plotted and would otherwise
            # vanish from the panel grid without a word (the render path
            # cannot post notices).
            # Returns the levels with a panel, those whose test cannot be computed, and the counts
            # over the eligible panels.
            .checkSplitPanels = function(analysis_info, prepared_data, complete) {
                .dv <- analysis_info$dep_var
                .gv <- analysis_info$group_var
                .sv <- analysis_info$grvar
                .is_split <- !is.null(.sv) && .sv %in% names(prepared_data$data)
                .viable_panels <- character(0)
                .degenerate_panels <- character(0)
                split_subjects <- NULL
                n_used <- NULL
                if (.is_split) {
                    .per_level <- prepared_data$split_panel_counts
                    .thin <- names(.per_level)[.per_level < 2L]
                    .viable_panels <- names(.per_level)[.per_level >= 2L]
                    n_used <- sum(.per_level[.viable_panels])
                    if (length(.viable_panels) == 0) {
                        jmvcore::reject(.fmt(
                            .("Every level of '{var}' has fewer than 2 complete observations, so a split analysis cannot be computed. Choose a categorical split variable with at least 2 observations per level, or clear 'Split By'."),
                            var = .sv
                        ))
                    } else if (length(.thin) > 0) {
                        private$.addNotice(
                            'STRONG_WARNING',
                            .("Split panel(s) omitted"),
                            .fmt(
                                .("Level(s) {levels} of '{var}' have fewer than 2 complete observations, so no panel is drawn for them. The remaining panels are shown."),
                                levels = paste(sQuote(.thin, FALSE), collapse = ', '),
                                var = .sv
                            )
                        )
                    }
                    if (!is.null(prepared_data$subject_id) &&
                        prepared_data$subject_id %in% names(prepared_data$data)) {
                        in_eligible_panel <- prepared_data$data[[.sv]] %in% .viable_panels
                        split_subjects <- length(unique(prepared_data$data[[prepared_data$subject_id]][in_eligible_panel]))
                    }
                    for (.vp in .viable_panels) {
                        .vp_mask <- complete & (as.character(prepared_data$data[[.sv]]) %in% .vp)
                        if (identical(analysis_info$plot_type, "repeated_factor_continuous") &&
                            !is.null(prepared_data$subject_id) &&
                            prepared_data$subject_id %in% names(prepared_data$data)) {
                            .n_subj_vp <- length(unique(prepared_data$data[[prepared_data$subject_id]][.vp_mask]))
                            if (.n_subj_vp < 3L ||
                                length(unique(prepared_data$data[[.gv]][.vp_mask])) < 2 ||
                                length(unique(prepared_data$data[[.dv]][.vp_mask])) < 2) {
                                .degenerate_panels <- c(.degenerate_panels, .vp)
                            }
                        } else if (length(unique(prepared_data$data[[.gv]][.vp_mask])) < 2 ||
                            length(unique(prepared_data$data[[.dv]][.vp_mask])) < 2) {
                            .degenerate_panels <- c(.degenerate_panels, .vp)
                        }
                    }
                }
                list(is_split = .is_split, viable = .viable_panels, degenerate = .degenerate_panels,
                     used = n_used, subjects = split_subjects)
            },

            # Random subsampling changes the statistics, not just the
            # picture. "Observations used: 5,000 of 30,000" reads like
            # missing-data exclusion; the explanation that the reduction was
            # a deliberate random draw went to message(), i.e. the R
            # console, which a jamovi user never sees.
            #
            # It matters because every p-value below is computed on the
            # subsample. Measured over 300 replicates at d = 0.05 with
            # n = 30,000: full-data power 99.7% (median p ~ 0.0000) against
            # 45.3% on the 5,000-row draw (median p = 0.0716). The same
            # data goes from a near-certain detection to a coin flip.
            .noticeSubsample = function(prepared_data, is_split, n_used, n_total) {
                if (isTRUE(prepared_data$sampled)) {
                    private$.addNotice(
                        'STRONG_WARNING',
                        .("Statistics computed on a random subsample"),
                        paste(
                            if (is_split) .fmt(
                                .("Random subsampling retained {nDrawn} prepared records for plotting speed. The split panels and any tests use this draw."),
                                nDrawn = base::format(nrow(prepared_data$data), big.mark = ',')
                            ) else .fmt(
                                .("Only {nUsed} of {nTotal} rows were analyzed. The rows were drawn at RANDOM for plotting speed - they were not excluded for missing data."),
                                nUsed = base::format(n_used, big.mark = ','),
                                nTotal = base::format(n_total, big.mark = ',')
                            ),
                            paste0(" - ", .("Every p-value, effect size and confidence interval below describes this subsample, not your full dataset.")),
                            paste0(" - ", .("Discarding rows lowers power, so a real effect is more likely to be missed.")),
                            paste0(" - ", .fmt(.("Turn off 'Sample large datasets' to analyze all {nTotal} rows before reporting any result."), nTotal = base::format(n_total, big.mark = ','))),
                            paste0(" - ", .fmt(.("Seed {seed} was used, so the same draw repeats until you change it."), seed = self$options$seed)),
                            sep = "\n"
                        )
                    )
                }
            },

            # Say which tests are missing from the figure and why. Returns the panels the result
            # sentence leaves out and the sentence about perfect alignment ("" when there is none).
            .noticeMissingStats = function(stats, analysis_info, prepared_data, panels, has_test, approach) {
                .sv <- analysis_info$grvar
                .degenerate_panels <- panels$degenerate
                scatter <- identical(analysis_info$plot_type, "independent_continuous_continuous")
                boundary <- prepared_data$pearson$boundary
                boundary_note <- ""
                if (length(boundary)) {
                    boundary_note <- if (panels$is_split)
                        .fmt(.("The variables are perfectly or nearly perfectly aligned in {panels}. The correlation test and its interval are unavailable there. Check for duplicate measurements or a change of units."),
                             panels = paste(sQuote(boundary, FALSE), collapse = ", "))
                    else
                        .("The variables are perfectly or nearly perfectly aligned. The correlation test and its interval are unavailable. Check for duplicate measurements or a change of units.")
                    private$.addNotice("STRONG_WARNING", .("Perfect linear alignment"), boundary_note)
                }
                robust_scatter <- scatter && identical(analysis_info$distribution, "r")
                if (robust_scatter && any(vapply(stats, function(st) {
                    isTRUE(abs(st$sd$estimate[1L]) >= 1 - 1e-15)
                }, logical(1L)))) {
                    private$.addNotice("STRONG_WARNING", .("Perfect Winsorized alignment"),
                        .("The approximate t-test p-value can be unreliable when the Winsorized values align perfectly, especially with small samples or many ties. Inspect the original pairs before drawing conclusions."))
                }
                if (scatter && (!length(stats) || length(stats) < length(panels$viable))) {
                    if (length(panels$viable)) {
                        reported <- vapply(stats, function(st) {
                            as.character(st$sd$panel.level[1L] %||% st$label %||% "")
                        }, character(1L))
                        if (all(reported %in% panels$viable))
                            .degenerate_panels <- setdiff(panels$viable, reported)
                        .degenerate_panels <- setdiff(.degenerate_panels, boundary)
                    }
                    detail <- if (length(.degenerate_panels))
                        .fmt(.("A correlation could not be estimated for split panel(s) {panels}."),
                             panels = paste(sQuote(.degenerate_panels, FALSE), collapse = ", "))
                    else .("A correlation could not be estimated for the selected data.")
                    guidance <- if (robust_scatter)
                        .("Check for at least three complete pairs and make sure both variables retain variation after Winsorization.")
                    else
                        .("Check for at least three complete pairs and variation in both variables.")
                    if (!length(boundary) || length(.degenerate_panels))
                        private$.addNotice("STRONG_WARNING",
                            if (length(stats)) .("Split panel statistics incomplete")
                            else .("Statistics could not be computed"), paste(detail, guidance))
                } else if (has_test && length(stats) == 0) {
                    private$.addNotice(
                        'STRONG_WARNING',
                        .("Statistics could not be computed"),
                        .fmt(
                            .("The {approach} test failed for this comparison, so the figure is shown without a test result. Choose another statistical approach or check the data."),
                            approach = approach
                        )
                    )
                } else if (has_test && !is.null(.sv) &&
                           (length(stats) < length(panels$viable) || length(.degenerate_panels) > 0)) {
                    .split_msg <- if (length(.degenerate_panels) > 0) {
                        .fmt(
                            .("Statistics could not be computed for level(s) {panels} of '{var}': the {approach} test requires at least 2 groups and non-zero variation within each panel, so those panel(s) are omitted from the result sentence."),
                            panels = paste(sQuote(.degenerate_panels, FALSE), collapse = ", "),
                            var = .sv,
                            approach = approach
                        )
                    } else {
                        .fmt(
                            .("Statistics could not be computed for level(s) one or more split panels of '{var}': the {approach} test requires at least 2 groups and non-zero variation within each panel, so those panel(s) are omitted from the result sentence."),
                            var = .sv,
                            approach = approach
                        )
                    }
                    private$.addNotice(
                        'STRONG_WARNING',
                        .("Split panel statistics incomplete"),
                        .split_msg
                    )
                }
                list(degenerate = .degenerate_panels, boundary_note = boundary_note)
            },

            # The two groups a signed effect size compares, in order; NULL for any other comparison.
            .effectContrast = function(analysis_info, prepared_data, complete) {
                if (!analysis_info$plot_type %in% c("independent_factor_continuous",
                                                    "independent_continuous_factor",
                                                    "repeated_factor_continuous"))
                    return(NULL)
                rev_roles <- identical(analysis_info$plot_type, "independent_continuous_factor")
                cat_col <- if (rev_roles) analysis_info$dep_var else analysis_info$group_var
                num_col <- if (rev_roles) analysis_info$group_var else analysis_info$dep_var
                if (is.null(cat_col) || !cat_col %in% names(prepared_data$data))
                    return(NULL)
                lv <- levels(droplevels(factor(prepared_data$data[[cat_col]][complete])))
                if (length(lv) == 2L) list(lv = lv, y = num_col)
            },

            # Holm and Benjamini-Hochberg p-values across the split panels that report a p-value.
            .noticeMultiplicity = function(stats) {
                .raw_p <- vapply(stats, function(st) {
                    if (!is.null(st$sd[["bf10"]]) && any(is.finite(suppressWarnings(as.numeric(st$sd[["bf10"]]))))) {
                        return(NA_real_)
                    }
                    pv <- suppressWarnings(as.numeric(st$sd[["p.value"]][1]))
                    if (length(pv) == 1L && is.finite(pv)) pv else NA_real_
                }, numeric(1))
                .valid_idx <- which(is.finite(.raw_p))
                if (length(.valid_idx) >= 2L) {
                    .p_holm <- stats::p.adjust(.raw_p[.valid_idx], method = "holm")
                    .p_bh   <- stats::p.adjust(.raw_p[.valid_idx], method = "BH")
                    .fmt_p <- private$.pText
                    .parts  <- vapply(seq_along(.valid_idx), function(j) {
                        idx <- .valid_idx[j]
                        lbl <- if (!is.null(stats[[idx]]$label) && nzchar(stats[[idx]]$label)) stats[[idx]]$label else .fmt(.("Panel {idx}"), idx = idx)
                        sprintf("%s (p_Holm %s, p_FDR %s)", lbl, .fmt_p(.p_holm[j]), .fmt_p(.p_bh[j]))
                    }, character(1))
                    .adj_summary <- paste(.parts, collapse = "; ")
                    private$.addNotice(
                        'INFO',
                        .("Multi-panel multiplicity adjustment"),
                        .fmt(
                            .("Across {n} split panels, Holm-Bonferroni and Benjamini-Hochberg FDR adjusted p-values are: {summary}."),
                            n = length(.valid_idx),
                            summary = .adj_summary
                        )
                    )
                }
            },

            # "Observations used" line of the closing summary, in the unit that was analysed.
            .observationsText = function(prepared_data, counts, panels) {
                n_used <- counts$used
                n_used_fmt <- base::format(n_used, big.mark = ',')
                n_total_fmt <- base::format(counts$total, big.mark = ',')
                has_subj <- !is.null(prepared_data$n_subjects) && is.finite(prepared_data$n_subjects)
                is_sampled <- isTRUE(prepared_data$sampled)
                if (isTRUE(prepared_data$reshaped_wide)) {
                    # module audit 2026-12-07 [LOW]: n_used counts subjects (wide rows) while
                    # nrow(self$data) counts long-format rows; compare subjects with subjects.
                    n_subj_total <- prepared_data$n_subjects_total %||% (n_used + counts$dropped)
                    .fmt(
                        if (panels$is_split)
                            .("Subjects with complete histories in eligible split panels: {nUsed} of {nSubj} (long-format data, {nRows} rows)")
                        else if (is_sampled)
                            .("Subjects used: {nUsed} of {nSubj} (long-format data, {nRows} rows, reshaped to one row per subject) (RANDOM SUBSAMPLE - see warning above)")
                        else
                            .("Subjects used: {nUsed} of {nSubj} (long-format data, {nRows} rows, reshaped to one row per subject)"),
                        nUsed = n_used_fmt, nSubj = base::format(n_subj_total, big.mark = ','),
                        nRows = n_total_fmt
                    )
                } else if (!is.null(panels$subjects)) {
                    .fmt(
                        .("Complete observations in eligible split panels: {nUsed} of {nTotal} ({nSubj} subjects)"),
                        nUsed = n_used_fmt, nTotal = n_total_fmt, nSubj = panels$subjects
                    )
                } else if (panels$is_split) {
                    .fmt(
                        .("Complete observations in eligible split panels: {nUsed} of {nTotal}"),
                        nUsed = n_used_fmt, nTotal = n_total_fmt
                    )
                } else if (has_subj && is_sampled) {
                    .fmt(
                        .("Observations used: {nUsed} of {nTotal} ({nSubj} subjects) (RANDOM SUBSAMPLE - see warning above)"),
                        nUsed = n_used_fmt, nTotal = n_total_fmt, nSubj = as.integer(prepared_data$n_subjects)
                    )
                } else if (has_subj) {
                    .fmt(
                        .("Observations used: {nUsed} of {nTotal} ({nSubj} subjects)"),
                        nUsed = n_used_fmt, nTotal = n_total_fmt, nSubj = as.integer(prepared_data$n_subjects)
                    )
                } else if (is_sampled) {
                    .fmt(
                        .("Observations used: {nUsed} of {nTotal} (RANDOM SUBSAMPLE - see warning above)"),
                        nUsed = n_used_fmt, nTotal = n_total_fmt
                    )
                } else {
                    .fmt(
                        .("Observations used: {nUsed} of {nTotal}"),
                        nUsed = n_used_fmt, nTotal = n_total_fmt
                    )
                }
            },

            # Lines on the rows left out; empty when every row was used.
            # The alluvial diagrams DRAW missing values as an 'NA' stratum;
            # every other plot type drops them.
            .exclusionLines = function(analysis_info, prepared_data, n_dropped_na, is_split) {
                n_incomplete_rows <- if (is.null(prepared_data$n_incomplete_rows)) 0L else prepared_data$n_incomplete_rows
                incomplete_line <- if (n_incomplete_rows > 0) {
                    paste0(" - ", .fmt(
                        .("{nRows} complete row(s) from {nSubj} subject(s) without an observation at every condition were excluded from the paired comparison."),
                        nRows = base::format(n_incomplete_rows, big.mark = ','),
                        nSubj = base::format(prepared_data$n_incomplete_subjects, big.mark = ',')
                    ))
                } else NULL
                n_dropped_na <- max(0L, n_dropped_na - n_incomplete_rows)
                na_line <- if (n_dropped_na > 0) {
                    n_drop_fmt <- base::format(n_dropped_na, big.mark = ',')
                    if (isTRUE(prepared_data$reshaped_wide)) {
                        # release review 2026-12-06 [LOW]: long-format (Subject ID) data is reshaped
                        #   to one row per complete subject, so no 'NA' stratum is drawn and 'Exclude
                        #   missing values' changes nothing; the count here is of subjects left out.
                        paste0(" - ", .fmt(
                            .("{nDropped} subject(s) without a complete record at every timepoint are left out of the diagram."),
                            nDropped = n_drop_fmt
                        ))
                    } else if (identical(analysis_info$plot_type, "repeated_factor_factor") && !isTRUE(self$options$excl)) {
                        paste0(" - ", .fmt(
                            if (is_split)
                                .("{nDropped} row(s) carried a missing value. Eligible split panels can show missing outcomes as an 'NA' stratum (enable 'Exclude missing values' to drop them).")
                            else
                                .("{nDropped} row(s) carried a missing value in the analyzed variables and appear as an 'NA' stratum in the diagram (enable 'Exclude missing values' to drop them)."),
                            nDropped = n_drop_fmt
                        ))
                    } else {
                        paste0(" - ", .fmt(
                            .("{nDropped} row(s) carried a missing value in the analyzed variables and are omitted from the statistics."),
                            nDropped = n_drop_fmt
                        ))
                    }
                } else {
                    NULL
                }
                c(na_line, incomplete_line)
            },

            .approachLine = function(analysis_info) {
                # release review 2026-12-06 [LOW]: the summary printed option codes
                #   ("Statistical approach: np", "Study design: independent"); show the labels.
                approach_lbl <- switch(analysis_info$distribution,
                    p = .("Parametric"), np = .("Nonparametric"), r = .("Robust"), bf = .("Bayesian"),
                    analysis_info$distribution)
                paste0(" - ", if (identical(analysis_info$plot_type, "repeated_factor_factor")) {
                    .("Statistical approach: not applicable (categorical comparison)")
                } else if (analysis_info$dep_type == "factor" && analysis_info$group_type == "factor") {
                    if (identical(analysis_info$distribution, "bf")) {
                        .("Statistical approach: Bayesian contingency table")
                    } else if (isTRUE(private$.sparseFisher)) {
                        # release review 2026-12-06 [LOW]: a sparse 2x2 chart reports Fisher's exact
                        #   test (.plotBarStats), so the summary must not name the chi-squared test
                        .("Statistical approach: Fisher's exact test (sparse 2 \u00d7 2 table)")
                    } else if (private$.fisherMixed()) {
                        .fmt(.("Statistical approach: Fisher's exact test in split panel(s) {panels} (sparse 2 \u00d7 2 table); Pearson Chi-square in the others"),
                             panels = paste(sQuote(private$.fisherPanels, FALSE), collapse = ", "))
                    } else {
                        .("Statistical approach: not applicable (Pearson Chi-square)")
                    }
                } else {
                    .fmt(.("Statistical approach: {approach}"), approach = approach_lbl)
                })
            },

            # Closing INFO notice: what was drawn, on how many observations, with which test.
            .noticeRunSummary = function(analysis_info, prepared_data, stats, counts, panels) {
                # module audit 2026-12-07 [LOW]: every former `blocking` site calls reject(),
                # which throws, so the "see the error(s) above" status was unreachable.
                status_line <- if (length(prepared_data$pearson$boundary) && !length(stats))
                    .("Only the descriptive scatter plot is available.")
                else
                    .("Analysis completed successfully.")
                plot_type_line <- paste0(" - ", .fmt(.("Plot type: {plotType}"), plotType = private$.plotTypeLabel(analysis_info$plot_type)))
                obs_line <- paste0(" - ", private$.observationsText(prepared_data, counts, panels))
                direction_lbl <- switch(analysis_info$direction,
                    independent = .("Independent (Between-Subjects)"),
                    repeated = .("Repeated Measures (Within-Subjects)"),
                    analysis_info$direction)
                design_line <- paste0(" - ", .fmt(.("Study design: {direction}"), direction = direction_lbl))
                summary_lines <- c(status_line, plot_type_line, obs_line,
                                   private$.exclusionLines(analysis_info, prepared_data, counts$dropped, panels$is_split),
                                   private$.approachLine(analysis_info), design_line)
                private$.addNotice('INFO', .("Analysis Summary"), paste(summary_lines, collapse = "\n"))
            },

            # .run() only orders the steps. The checks that can refuse the run come before .startRun(),
            # everything that writes a result after it.
            .run = function() {

                # Every reject() comes before the first write, so a refused run leaves the previous results for
                # jamovi to grey.
                private$.noticeList <- list()
                private$.checking <- TRUE

                analysis_info <- NULL

                # Invalidate cache to ensure fresh analysis with current options
                private$.invalidateCache()
                
                # Get analysis type information
                analysis_info <- private$.detectAnalysisType()
                
                # If no variables selected, show initial message
                if (is.null(analysis_info)) {
                    private$.startRun()
                    private$.showWelcome()
                    return()
                }
                
                private$.noticeMissingPackages()

                # Enhanced data validation with context
                if (nrow(self$data) == 0) {
                    jmvcore::reject(.("The dataset has no rows. Check data loading, filters and variable selection."))
                    return()
                }

                # Prepare data for plotting and counts
                prepared_data <- private$.prepareDataForPlot(analysis_info)

                # Check assumptions (adds STRONG_WARNING / WARNING notices to the
                # plain-text notices output item via private$.addNotice)
                private$.checkAssumptions(analysis_info, prepared_data$data, prepared_data$subject_id)

                # Explanation and interpretation are opt-in (jamovi convention:
                # educational panels render only when the user enables them).
                explanation <- if (self$options$showExplanations) {
                    paste0(
                        "<div style='font-family: -apple-system, BlinkMacSystemFont, \"Segoe UI\", Roboto, sans-serif;'>",
                        private$.generateExplanationMessage(analysis_info),
                        private$.generateClinicalInterpretation(analysis_info),
                        "</div>")
                }

                # Validate the prepared data before reporting success. .validatePlotData adds
                # the appropriate ERROR notice (Insufficient Data / No Valid Levels) when the
                # data cannot support the selected plot; only report success when it passes.
                # The same validation runs again in the render path, but .addNotice
                # de-duplicates identical notices so any ERROR is shown once.
                validation_ok <- private$.validatePlotData(
                    prepared_data,
                    private$.plotTypeLabel(analysis_info$plot_type)
                )

                if (!validation_ok)
                    return(invisible(NULL))

                counts <- private$.countUsedRows(analysis_info, prepared_data)
                private$.requireVariation(analysis_info, prepared_data, counts$complete)
                panels <- private$.checkSplitPanels(analysis_info, prepared_data, counts$complete)
                if (panels$is_split)
                    counts$used <- panels$used
                private$.noticeSubsample(prepared_data, panels$is_split, counts$used, counts$total)

                # Build the figure here, once: its statistics are quoted in the
                # result sentence and checked for silent failure; the renderer
                # reuses it.
                private$.checkpoint()
                plot <- private$.generatePlot(analysis_info, prepared_data)
                private$.cached_plot <- plot
                private$.cached_prepared <- prepared_data
                stats <- private$.extractStats(plot)

                private$.startRun()
                self$results$todo$setVisible(FALSE)
                if (!is.null(explanation))
                    self$results$ExplanationMessage$setContent(explanation)

                has_test <- analysis_info$plot_type %in% c(
                    "independent_factor_continuous", "independent_continuous_continuous",
                    "independent_factor_factor", "independent_continuous_factor",
                    "repeated_factor_continuous")
                approach <- switch(analysis_info$distribution,
                    p = "parametric", np = "nonparametric", r = "robust", bf = "Bayesian",
                    analysis_info$distribution)
                gaps <- private$.noticeMissingStats(stats, analysis_info, prepared_data, panels, has_test, approach)
                if (self$options$showSummary)
                    self$results$summary$setContent(
                        private$.buildSummary(stats, has_test, approach, analysis_info,
                                              omitted_panels = gaps$degenerate,
                                              contrast = private$.effectContrast(analysis_info, prepared_data, counts$complete),
                                              boundary_note = gaps$boundary_note))
                if (has_test && length(stats) >= 2L)
                    private$.noticeMultiplicity(stats)
                private$.noticeRunSummary(analysis_info, prepared_data, stats, counts, panels)
            },
            
            # Fallback plot using basic ggplot2 when all else fails
            .plotFallback = function(prepared_data, analysis_info, failed = FALSE) {
                # module audit 2026-12-07 [LOW]: when the specialised call errored, the test
                # exists but failed; "no test is available" contradicted the run's notice.
                no_test_subtitle <- if (isTRUE(failed))
                    .("The statistical test could not be computed for these data; a descriptive plot is shown instead")
                else
                    .("No statistical test is available for this combination")
                # Create a basic ggplot based on variable types
                data <- prepared_data$data
                x_var <- prepared_data$group
                y_var <- prepared_data$dep
                if (is.null(data) || nrow(data) < 2 ||
                    is.null(x_var) || is.null(y_var) ||
                    !(x_var %in% names(data)) || !(y_var %in% names(data))) {
                    return(NULL)
                }
                
                # Determine the most appropriate basic plot
                if (analysis_info$dep_type == "continuous" && analysis_info$group_type == "continuous") {
                    # Scatter plot for continuous vs continuous
                    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!rlang::sym(x_var), y = !!rlang::sym(y_var))) +
                        ggplot2::geom_point(alpha = 0.6) +
                        # Repeated rows are correlated, so an ordinary lm confidence band would
                        # be too narrow; draw the descriptive line only (release review 2026-12-21).
                        ggplot2::geom_smooth(method = "lm",
                                             se = !identical(analysis_info$direction, "repeated")) +
                        ggplot2::labs(
                            title = .fmt(.("Basic Scatter Plot: {yVar} vs {xVar}"), yVar = y_var, xVar = x_var),
                            subtitle = no_test_subtitle,
                            x = x_var,
                            y = y_var
                        )
                } else if (analysis_info$dep_type == "continuous" && analysis_info$group_type == "factor") {
                    # Box plot for continuous vs factor
                    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!rlang::sym(x_var), y = !!rlang::sym(y_var))) +
                        ggplot2::geom_boxplot(alpha = 0.7) +
                        ggplot2::geom_jitter(width = 0.2, alpha = 0.4) +
                        ggplot2::labs(
                            title = .fmt(.("Basic Box Plot: {yVar} by {xVar}"), yVar = y_var, xVar = x_var),
                            subtitle = no_test_subtitle,
                            x = x_var,
                            y = y_var
                        )
                } else if (analysis_info$dep_type == "factor" && analysis_info$group_type == "continuous") {
                    # Histogram with faceting for factor vs continuous
                    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!rlang::sym(x_var))) +
                        ggplot2::geom_histogram(bins = 20, alpha = 0.7, fill = "steelblue") +
                        ggplot2::facet_wrap(ggplot2::vars(!!rlang::sym(y_var)), scales = "free") +
                        ggplot2::labs(
                            title = .fmt(.("Basic Histogram: {xVar} split by {yVar}"), xVar = x_var, yVar = y_var),
                            subtitle = no_test_subtitle,
                            x = x_var,
                            y = .("Count")
                        )
                } else if (analysis_info$dep_type == "factor" && analysis_info$group_type == "factor") {
                    # Bar plot for factor vs factor
                    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!rlang::sym(x_var), fill = !!rlang::sym(y_var))) +
                        ggplot2::geom_bar(position = "dodge", alpha = 0.8) +
                        ggplot2::labs(
                            title = .fmt(.("Basic Bar Plot: {yVar} by {xVar}"), yVar = y_var, xVar = x_var),
                            subtitle = no_test_subtitle,
                            x = x_var,
                            y = .("Count"),
                            fill = y_var
                        )
                } else {
                    # Generic scatter plot for unknown types
                    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!rlang::sym(x_var), y = !!rlang::sym(y_var))) +
                        ggplot2::geom_point(alpha = 0.6) +
                        ggplot2::labs(
                            title = .fmt(.("Basic Plot: {yVar} vs {xVar}"), yVar = y_var, xVar = x_var),
                            subtitle = no_test_subtitle,
                            x = x_var,
                            y = y_var
                        )
                }
                
                # Add grouping if present
                if (!is.null(prepared_data$grvar)) {
                    plot <- plot + 
                        ggplot2::facet_wrap(
                            ggplot2::vars(!!rlang::sym(prepared_data$grvar)),
                            scales = "free"
                        )
                }
                
                # Add theme
                plot <- plot + 
                    ggplot2::theme_minimal() +
                    ggplot2::theme(
                        plot.subtitle = ggplot2::element_text(color = "orange", size = 10),
                        plot.title = ggplot2::element_text(size = 12, face = "bold")
                    )
                
                private$.plot_used_fallback <- TRUE
                return(plot)
            },
            
            # Normalize true NA factor codes on a local copy; literal "NA" remains observed.
            # Keep ordered levels, labels and level-aligned jamovi values metadata intact.
            .normalizeFactorNA = function(x, drop = FALSE) {
                if (!is.factor(x)) return(x)
                old_levels <- levels(x)
                metadata <- attributes(x)
                if (drop) x <- droplevels(x)
                levels(x) <- levels(x)
                class(x) <- metadata$class
                for (name in setdiff(names(metadata), c("levels", "class", "values", "names")))
                    attr(x, name) <- metadata[[name]]
                if (!is.null(metadata$values)) {
                    attr(x, "values") <- if (length(metadata$values) == length(old_levels))
                        metadata$values[match(levels(x), old_levels)] else metadata$values
                }
                x
            },

            .reshapeRepeatedCategorical = function(data, analysis_info, subject_id) {
                time <- analysis_info$group_var
                outcome <- analysis_info$dep_var
                split <- analysis_info$grvar

                # An observed timepoint still belongs to the design if every outcome at it is missing.
                labels <- levels(droplevels(data[[time]]))
                if (length(labels) < 2L) {
                    jmvcore::reject(.fmt(
                        .("Repeated categorical analysis requires at least 2 timepoints in '{var}' (found {n})."),
                        var = time, n = length(labels)
                    ))
                }

                ids <- as.character(data[[subject_id]])
                total_subjects <- length(unique(ids[!is.na(ids)]))
                n_missing_ids <- sum(is.na(ids))
                if (n_missing_ids > 0L) {
                    private$.addNotice(
                        "WARNING", .("Missing Subject ID"),
                        .fmt(.("{n} row(s) with missing Subject ID were excluded from the alluvial diagram."),
                             n = n_missing_ids)
                    )
                }
                complete <- data[stats::complete.cases(data), , drop = FALSE]
                if (anyDuplicated(complete[c(subject_id, time)]) > 0L) {
                    jmvcore::reject(.("Repeated categorical analysis in long format requires at most one observation per subject and timepoint."))
                }
                if (!is.null(split)) {
                    n_panels <- tapply(as.character(complete[[split]]), complete[[subject_id]],
                                       function(x) length(unique(x)))
                    if (any(n_panels > 1L, na.rm = TRUE)) {
                        jmvcore::reject(.("Each subject must belong to one split panel."))
                    }
                }

                by_time <- lapply(labels, function(label) complete[complete[[time]] == label, , drop = FALSE])
                ids_by_time <- lapply(by_time, function(rows) as.character(rows[[subject_id]]))
                common_ids <- Reduce(intersect, ids_by_time)
                n_complete <- length(common_ids)
                if (n_complete < 2L) {
                    jmvcore::reject(.fmt(
                        .("Repeated categorical analysis requires at least two complete subjects observed across all timepoints. Found {nComplete} of {nTotal} subjects with complete records."),
                        nComplete = n_complete, nTotal = total_subjects
                    ))
                }

                outcomes <- levels(droplevels(complete[[outcome]]))
                wide <- data.frame(row.names = seq_along(common_ids))
                # Reserve every selected name, including ones already using a generated suffix.
                tp_cols <- utils::tail(make.unique(c(names(data), paste0(".tp_", seq_along(labels)))),
                                       length(labels))
                for (i in seq_along(labels)) {
                    index <- match(common_ids, ids_by_time[[i]])
                    wide[[tp_cols[i]]] <- factor(as.character(by_time[[i]][[outcome]][index]),
                                                 levels = outcomes)
                }
                wide[[time]] <- wide[[tp_cols[1L]]]
                wide[[outcome]] <- wide[[tp_cols[length(labels)]]]
                if (!is.null(split)) {
                    wide[[split]] <- droplevels(by_time[[1L]][[split]][match(common_ids, ids_by_time[[1L]])])
                }

                private$.addNotice(
                    "INFO", .("Long-format repeated categorical data reshaped"),
                    .fmt(.("Detected repeated Subject ID records across {nTime} timepoints ({timepoints}). Reshaped {n} complete subjects into wide format across all {nTime} timepoints for the alluvial transition diagram."),
                         n = n_complete, nTime = length(labels),
                         timepoints = paste(sQuote(labels, FALSE), collapse = " -> "))
                )
                list(data = wide, tp_cols = tp_cols, tp_labels = labels, total_subjects = total_subjects)
            },

            # Inspect only the rows that reach the scatter plot. At perfect alignment
            # ggstatsplot can show a numerical p floor and a collapsed posterior.
            .pearsonDisplay = function(data, info) {
                if (!identical(info$plot_type, "independent_continuous_continuous") ||
                    !info$distribution %in% c("p", "bf"))
                    return(list(boundary = character(), digits = 2L))
                x <- data[[info$group_var]]
                y <- data[[info$dep_var]]
                rows <- which(is.finite(x) & is.finite(y))
                panels <- if (is.null(info$grvar)) list(All = rows) else
                    split(rows, data[[info$grvar]][rows], drop = TRUE)
                bayes <- identical(info$distribution, "bf")
                digits <- vapply(panels, function(i) {
                    n <- length(i)
                    if (n < 3L || length(unique(x[i])) < 2L || length(unique(y[i])) < 2L)
                        return(2L)
                    r <- stats::cor(x[i], y[i])
                    if (!is.finite(r)) return(2L)
                    tolerance <- if (bayes) 1e-12 else 1e-15
                    if (abs(r) >= 1 - tolerance) return(NA_integer_)
                    if (bayes) return(2L)
                    # Preserve ggstatsplot's native statistic and formatting, adding
                    # decimal places only if rounding would obscure the side of .05.
                    t <- r * sqrt((n - 2) / (1 - r^2))
                    near <- .jjPValueNearCutoff(2 * stats::pt(-abs(t), n - 2), 0.05, 2L)
                    if (is.null(near)) 2L else max(3L, nchar(near) - 2L)
                }, integer(1))
                list(boundary = names(digits)[is.na(digits)], digits = max(2L, digits, na.rm = TRUE))
            },

            # Prepare data for plotting (handle NA exclusion, term composition)
            .prepareDataForPlot = function(analysis_info) {
                if (identical(analysis_info$dep_var, analysis_info$group_var)) {
                    jmvcore::reject(
                        .("Outcome (dep) and grouping/predictor (group) must be different variables.")
                    )
                }
                if (!is.null(analysis_info$grvar) &&
                    analysis_info$grvar %in% c(analysis_info$dep_var, analysis_info$group_var)) {
                    jmvcore::reject(
                        .("Split variable (grvar) must differ from the outcome (dep) and grouping/predictor (group) variables.")
                    )
                }

                # Get base data
                repeated_continuous <- identical(analysis_info$plot_type, "repeated_factor_continuous")
                repeated_factor <- identical(analysis_info$plot_type, "repeated_factor_factor")
                raw_subject_id <- self$options$subjectID
                has_subject_id <- !is.null(raw_subject_id) && nzchar(raw_subject_id)
                long_categorical <- repeated_factor && has_subject_id
                subject_id <- if (repeated_continuous || long_categorical) raw_subject_id else NULL
                if (repeated_continuous && !has_subject_id)
                    jmvcore::reject(.("Select a Subject ID for repeated continuous outcomes, or use Repeated Measurements (jjwithinstats) for wide-format data."))
                if (!is.null(subject_id) &&
                    subject_id %in% c(analysis_info$dep_var, analysis_info$group_var, analysis_info$grvar)) {
                    jmvcore::reject(.("Subject ID must differ from the outcome, condition and split variables."))
                }
                selected <- unique(c(analysis_info$dep_var, analysis_info$group_var, analysis_info$grvar, subject_id))
                mydata <- self$data[, selected, drop = FALSE]
                for (.vname in selected)
                    mydata[[.vname]] <- private$.normalizeFactorNA(mydata[[.vname]])

                # A Subject ID that repeats under the (default) Independent design means the
                # rows are repeated measurements, yet every independent test treats them as
                # separate subjects (pseudo-replication: wrong N, too-small p). Stop instead.
                if (identical(analysis_info$direction, "independent") && has_subject_id &&
                    raw_subject_id %in% names(self$data)) {
                    .id_rows <- self$data[, unique(c(analysis_info$dep_var, analysis_info$group_var,
                                                     raw_subject_id)), drop = FALSE]
                    .ids <- .id_rows[[raw_subject_id]][stats::complete.cases(.id_rows)]
                    if (anyDuplicated(as.character(.ids)) > 0L)
                        jmvcore::reject(.fmt(
                            .("Subject ID '{subjectId}' repeats across rows, so the observations are not independent. Set Study Design to 'Repeated Measures', or clear Subject ID if each row really is a different subject."),
                            subjectId = raw_subject_id
                        ))
                }

                # Exclude non-finite numeric values (Inf / -Inf / NaN) in dep or group
                for (.vname in intersect(c(analysis_info$dep_var, analysis_info$group_var), names(mydata))) {
                    if (is.numeric(mydata[[.vname]])) {
                        .bad_inf <- !is.na(mydata[[.vname]]) & !is.finite(mydata[[.vname]])
                        if (any(.bad_inf)) {
                            mydata[[.vname]][.bad_inf] <- NA_real_
                            private$.addNotice(
                                'WARNING',
                                .("Non-finite values excluded"),
                                .fmt(
                                    .("'{var}' contains {n} non-finite value(s) (Inf/-Inf/NaN), which were treated as missing."),
                                    var = .vname, n = sum(.bad_inf)
                                )
                            )
                        }
                    }
                }

                # Coerce variables classified as categorical (including integer-coded
                # numerics with <= 15 unique values) to factor so downstream plotting
                # functions (e.g. easyalluvial) treat them as discrete categories.
                if (identical(analysis_info$dep_type, "factor") &&
                    !is.null(analysis_info$dep_var) &&
                    analysis_info$dep_var %in% names(mydata) &&
                    !is.factor(mydata[[analysis_info$dep_var]])) {
                    mydata[[analysis_info$dep_var]] <- as.factor(mydata[[analysis_info$dep_var]])
                }
                if (identical(analysis_info$group_type, "factor") &&
                    !is.null(analysis_info$group_var) &&
                    analysis_info$group_var %in% names(mydata) &&
                    !is.factor(mydata[[analysis_info$group_var]])) {
                    mydata[[analysis_info$group_var]] <- as.factor(mydata[[analysis_info$group_var]])
                }
                if (!is.null(analysis_info$grvar) &&
                    analysis_info$grvar %in% names(mydata) &&
                    !is.factor(mydata[[analysis_info$grvar]])) {
                    mydata[[analysis_info$grvar]] <- as.factor(mydata[[analysis_info$grvar]])
                }
                
                # Long categorical data always needs complete histories. Process it before
                # optional row-wise exclusion so missing records count toward the exclusions.
                before_n <- nrow(mydata)
                tp_cols <- NULL
                tp_labels <- NULL
                if (long_categorical) {
                    wide <- private$.reshapeRepeatedCategorical(mydata, analysis_info, subject_id)
                    mydata <- wide$data
                    tp_cols <- wide$tp_cols
                    tp_labels <- wide$tp_labels
                    before_n <- wide$total_subjects
                } else if (!repeated_continuous && self$options$excl) {
                    mydata <- jmvcore::naOmit(mydata)
                }
                after_n <- nrow(mydata)
                n_incomplete_rows <- 0L
                n_incomplete_subjects <- 0L

                if (repeated_continuous) {
                    # Define the design before any exclusion, ignoring unused factor levels.
                    # A whole missing visit must not turn a repeated ANOVA into a paired test.
                    visit <- as.character(mydata[[analysis_info$group_var]])
                    conditions <- unique(visit[!is.na(visit)])
                    keep <- stats::complete.cases(mydata) &
                        is.finite(mydata[[analysis_info$dep_var]])
                    lost <- setdiff(conditions, visit[keep])
                    if (length(lost)) {
                        jmvcore::reject(.fmt(
                            .("No complete observations remain for condition(s) {conditions}. Check the missing values before comparing visits."),
                            conditions = paste(lost, collapse = ", ")
                        ))
                    }
                    if (!is.null(analysis_info$grvar) && any(!keep)) {
                        panels <- split(seq_along(visit), mydata[[analysis_info$grvar]], drop = TRUE)
                        for (i in seq_along(panels)) {
                            rows <- panels[[i]]
                            observed <- rows[!is.na(visit[rows])]
                            lost <- setdiff(visit[observed], visit[rows[keep[rows]]])
                            if (length(lost)) {
                                jmvcore::reject(.fmt(
                                    .("No complete observations remain for condition(s) {conditions} in split panel '{panel}'. Check the missing values before comparing visits."),
                                    conditions = paste(lost, collapse = ", "), panel = names(panels)[i]
                                ))
                            }
                        }
                    }
                    mydata <- mydata[keep, , drop = FALSE]
                    if (anyDuplicated(mydata[c(subject_id, analysis_info$group_var)]) > 0)
                        jmvcore::reject(.("Repeated analysis requires one observation per subject and condition. Resolve duplicate records."))
                    if (!is.null(analysis_info$grvar)) {
                        n_panels <- tapply(as.character(mydata[[analysis_info$grvar]]),
                            mydata[[subject_id]], function(x) length(unique(x)))
                        if (any(n_panels > 1L, na.rm = TRUE))
                            jmvcore::reject(.("Each subject must belong to one split panel."))
                    }
                    n_by_id <- table(mydata[[subject_id]])
                    complete_ids <- names(n_by_id)[n_by_id == length(conditions)]
                    # Complete rows of subjects missing a condition are dropped too; count them
                    # apart from rows with a missing value (release review 2026-12-21).
                    n_incomplete_rows <- sum(!(as.character(mydata[[subject_id]]) %in% complete_ids))
                    n_incomplete_subjects <- sum(n_by_id > 0) - length(complete_ids)
                    mydata <- mydata[mydata[[subject_id]] %in% complete_ids, , drop = FALSE]
                    mydata <- droplevels(mydata)
                    if (length(conditions) < 2 || length(complete_ids) < 3)
                        jmvcore::reject(.("Repeated analysis requires at least three complete subjects and two conditions."))
                    after_n <- nrow(mydata)
                }

                # Handle large dataset sampling if requested
                original_nrow <- nrow(mydata)
                # Threshold and retained size are user-configurable; the defaults
                # (10,000 / 5,000) reproduce the previous hard-coded behaviour.
                raw_thr <- suppressWarnings(as.integer(self$options$sampleThreshold))
                thr <- if (length(raw_thr) == 1L && !is.na(raw_thr)) max(1000L, min(1000000L, raw_thr)) else 10000L
                raw_keep <- suppressWarnings(as.integer(self$options$sampleSize))
                keep <- if (length(raw_keep) == 1L && !is.na(raw_keep)) max(100L, min(1000000L, raw_keep)) else 5000L

                if (self$options$sampleLarge && original_nrow > thr) {
                    # User-configurable seed for reproducible sampling (default 42).
                    seed_val <- self$options$seed
                    if (is.null(seed_val)) seed_val <- 42
                    withr::local_preserve_seed()
                    set.seed(seed_val)
                    # Never "sample" more rows than exist.
                    sample_size <- min(keep, original_nrow)
                    if (repeated_continuous) {
                        ids <- unique(mydata[[subject_id]])
                        n_conditions <- length(unique(mydata[[analysis_info$group_var]]))
                        n_keep <- min(length(ids), max(3L, floor(sample_size / n_conditions)))
                        chosen <- ids[sample.int(length(ids), n_keep)]
                        mydata <- mydata[mydata[[subject_id]] %in% chosen, , drop = FALSE]
                        sample_size <- nrow(mydata)
                    } else {
                        mydata <- mydata[sample.int(nrow(mydata), sample_size), , drop = FALSE]
                    }
                    message(.fmt(
                        .("Large dataset detected ({nTotal} rows). Sampled {nSample} rows for visualization performance. Disable 'Sample Large Datasets' option to use full dataset."),
                        nTotal = base::format(original_nrow, big.mark = ','),
                        nSample = base::format(sample_size, big.mark = ',')
                    ))
                    sampled_flag <- sample_size < original_nrow
                } else {
                    sampled_flag <- FALSE
                }
                
                # Prepare composed terms for use with ggstatsplot
                # Note: We use simple strings instead of composed terms to avoid NSE issues
                dep_var <- analysis_info$dep_var
                group_var <- analysis_info$group_var
                grvar <- analysis_info$grvar
                
                n_subjects <- if (repeated_continuous && !is.null(subject_id) && subject_id %in% names(mydata)) {
                    length(unique(mydata[[subject_id]]))
                } else if (long_categorical) {
                    nrow(mydata)
                } else {
                    NULL
                }

                split_panel_counts <- if (!is.null(grvar)) {
                    split <- droplevels(mydata[[grvar]])
                    complete <- stats::complete.cases(mydata[, c(dep_var, group_var), drop = FALSE])
                    table(split[complete])
                }

                # Return prepared data and variable names
                list(
                    data = mydata,
                    dep = dep_var,
                    subject_id = subject_id,
                    group = group_var,
                    grvar = grvar,
                    split_panel_counts = split_panel_counts,
                    pearson = private$.pearsonDisplay(mydata, analysis_info),
                    distribution = analysis_info$distribution,
                    alluvsty = analysis_info$alluvsty,
                    dropped = before_n - after_n,
                    n_incomplete_rows = n_incomplete_rows,
                    n_incomplete_subjects = n_incomplete_subjects,
                    sampled = sampled_flag,
                    reshaped_wide = long_categorical,
                    n_subjects = n_subjects,
                    # Subjects with a recorded ID, including incomplete histories, before reshaping.
                    n_subjects_total = if (long_categorical) before_n else NULL,
                    tp_cols = tp_cols,
                    tp_labels = tp_labels
                )
            },
            
            # Main dispatcher for plot generation
            .generatePlot = function(analysis_info, prepared_data) {
                # Validate outside third-party fallback handlers so reject() propagates.
                private$.validatePlotData(prepared_data, private$.plotTypeLabel(analysis_info$plot_type))
                private$.plot_used_fallback <- FALSE
                withr::local_seed(self$options$seed)
                # Check if grouped plot is needed
                if (!is.null(prepared_data$grvar)) {
                    result <- private$.plotGrouped(analysis_info, prepared_data)
                    if (!is.null(result)) {
                        return(result)
                    }
                    # If grouped plot fails across all panels, use faceted fallback rather than unsplit plot
                    message(.("Using faceted fallback ggplot2 visualization for grouped plot"))
                    return(private$.plotFallback(prepared_data, analysis_info, failed = TRUE))
                }
                
                # Try specialized plot functions first
                spec_failed <- FALSE
                plot <- tryCatch({
                    switch(analysis_info$plot_type,
                        "independent_factor_continuous" = private$.plotBetweenStats(prepared_data),
                        "independent_continuous_continuous" = private$.plotScatterStats(prepared_data),
                        "independent_factor_factor" = private$.plotBarStats(prepared_data),
                        "independent_continuous_factor" = private$.plotDotplotStats(prepared_data),
                        "repeated_factor_continuous" = private$.plotWithinStats(prepared_data),
                        "repeated_factor_factor" = private$.plotAlluvial(prepared_data),
                        "repeated_continuous_continuous" = NULL,  # Will trigger fallback
                        "repeated_continuous_factor" = NULL,      # Will trigger fallback
                        NULL  # Will trigger fallback
                    )
                }, error = function(e) {
                    # A .checkpoint() restart is an error with code "restart": let it through,
                    # or the user's option change becomes a fallback plot of the old options.
                    if (identical(e$code, "restart")) stop(e)
                    # If specialized function fails, return NULL to trigger fallback
                    message(.fmt(.("Specialized plot function failed: {msg}"), msg = conditionMessage(e)))
                    spec_failed <<- TRUE
                    return(NULL)
                })
                
                # If specialized plot failed or returned NULL, use fallback
                if (is.null(plot)) {
                    message(.("Using fallback ggplot2 visualization"))
                    plot <- private$.plotFallback(prepared_data, analysis_info, failed = spec_failed)
                }
                
                return(plot)
            },
            
            # Plot function for between-subjects comparisons (factor vs continuous)
            .plotBetweenStats = function(prepared_data) {
                # Validate data and return NULL if validation fails
                if (!private$.validatePlotData(prepared_data, private$.plotTypeLabel("independent_factor_continuous"))) {
                    return(NULL)
                }

                # Checkpoint before expensive plot generation
                private$.checkpoint()

                # Avoid BayesFactor::anovaBF 'g_g' parameter collision in performance::r2_bayes
                # when the user's grouping column is named 'g'
                plot_data <- prepared_data$data
                x_col <- prepared_data$group
                if (identical(x_col, "g") && !(".grp_" %in% names(plot_data))) {
                    plot_data[[".grp_"]] <- plot_data[["g"]]
                    x_col <- ".grp_"
                }

                # formula.tools (pulled in by logistf) overrides as.character.formula,
                # which breaks stats::oneway.test. ggstatsplot swallows that and returns
                # a plot with no subtitle at all, so a three-or-more-group comparison
                # rendered a figure with no statistics on it and no warning.
                plot <- withBaseFormulaChar(ggstatsplot::ggbetweenstats(
                    data = plot_data,
                    x = !!rlang::sym(x_col),
                    y = !!rlang::sym(prepared_data$dep),
                    type = prepared_data$distribution,
                    p.adjust.method = if (identical(prepared_data$distribution, "p")) "none" else "holm",
                    xlab = prepared_data$group
                ))
                return(private$.pooledAKP(plot, prepared_data, x_col, prepared_data$dep))
            },

            # Robust, two groups: pooled-SD AKP (order-invariant up to sign).
            # Robust, 3+ groups: clamp Wilcox-Tian xi and its CI to [0, 1].
            # Parametric: relabel Games-Howell brackets [unadj.] -> ["GH-adj."].
            .pooledAKP = function(plot, prepared_data, x, y) {
                if (identical(prepared_data$distribution, "p"))
                    return(.jjRelabelGamesHowellPlot(plot))
                if (!identical(prepared_data$distribution, "r")) return(plot)
                seed <- suppressWarnings(as.integer(self$options$seed))
                if (length(seed) != 1L || is.na(seed)) seed <- 42L
                if (inherits(plot, "patchwork")) {
                    for (i in seq_len(length(plot$patches$plots) + 1L))
                        plot[[i]] <- .jjPooledAKPPlot(plot[[i]], x, y, seed)
                    return(.jjClampXiPlot(plot))
                }
                .jjClampXiPlot(.jjPooledAKPPlot(plot, x, y, seed))
            },
            
            # Build the subtitle and its extract_stats() row from one calculation.
            # The same row feeds the copy-ready sentence and split-panel adjustments.
            .scatterInference = function(plot, prepared_data, panel_label = NULL) {
                robust <- identical(prepared_data$distribution, "r")
                type <- if (robust) "robust" else "nonparametric"
                x <- prepared_data$group
                y <- prepared_data$dep
                seed <- self$options$seed
                if (!is.null(panel_label))
                    seed <- .jjCorrelationPanelSeed(seed, panel_label)
                st <- withr::with_seed(seed, .jjPairCorrelation(self, plot$data[[x]], plot$data[[y]], type))
                if (!isTRUE(st$valid)) return(plot)

                fmt <- function(x) base::format(signif(x, 4L), trim = TRUE)
                p <- st$p.value
                p_text <- paste("p", private$.pText(p))
                ci_method <- if (robust) .("percentile bootstrap") else .("Bonett-Wright")
                has_ci <- is.finite(st$conf.low) && is.finite(st$conf.high)
                ci <- if (has_ci) {
                    .fmt(.("95% {method} CI {lo} to {hi}"), method = ci_method,
                         lo = fmt(st$conf.low), hi = fmt(st$conf.high))
                } else .("Confidence interval unavailable")
                estimate <- if (robust)
                    .fmt(.("20% Winsorized Pearson r = {est}"), est = fmt(st$estimate))
                else
                    .fmt(.("Spearman rho = {est}"), est = fmt(st$estimate))
                test <- if (robust)
                    .fmt(.("t = {t}, df = {df}"), t = fmt(st$statistic), df = st$df)
                else
                    paste("S =", fmt(st$statistic))
                subtitle <- paste0(estimate, ", n = ", st$n, "\n", test, ", ", p_text, "\n", ci)
                if (robust && abs(st$estimate) >= 1 - 1e-15)
                    subtitle <- paste(subtitle, .("Approximate p-value may be unreliable"), sep = "\n")
                row <- data.frame(
                    parameter1 = x, parameter2 = y, method = st$method, effectsize = st$method,
                    estimate = st$estimate, conf.level = st$conf_level, conf.method = ci_method,
                    conf.low = st$conf.low, conf.high = st$conf.high, n.obs = st$n,
                    statistic = st$statistic, p.value = p, stringsAsFactors = FALSE
                )
                if (robust) row$df.error <- st$df
                if (!is.null(panel_label)) row$panel.level <- panel_label
                row$expression <- list(subtitle)
                row$correlation.report <- gsub("\n", ", ", subtitle, fixed = TRUE)
                if (robust && has_ci && ((st$conf.low > 0 || st$conf.high < 0) != (p < 0.05))) {
                    row$correlation.report <- paste0(row$correlation.report, ". ",
                        .("The bootstrap interval and the test disagree at the 5% threshold"))
                }
                .jjSetPlotStat(plot, "subtitle_df", row)
                plot + ggplot2::labs(subtitle = subtitle)
            },

            # Plot function for scatter plots (continuous vs continuous)
            .plotScatterStats = function(prepared_data, panel_label = NULL) {
                if (!private$.validatePlotData(prepared_data, private$.plotTypeLabel("independent_continuous_continuous"))) {
                    return(NULL)
                }
                private$.checkpoint()
                custom <- prepared_data$distribution %in% c("np", "r")
                boundary <- if (is.null(panel_label)) length(prepared_data$pearson$boundary) > 0L
                            else panel_label %in% prepared_data$pearson$boundary
                plot <- ggstatsplot::ggscatterstats(
                    data = prepared_data$data,
                    x = !!rlang::sym(prepared_data$group),
                    y = !!rlang::sym(prepared_data$dep),
                    type = prepared_data$distribution,
                    digits = prepared_data$pearson$digits,
                    results.subtitle = !custom && !boundary,
                    bf.message = !boundary
                )
                if (boundary)
                    return(plot + ggplot2::labs(subtitle = .("Perfect linear alignment. No correlation test is shown.")))
                if (!custom && !is.null(panel_label)) {
                    sub_df <- .jjGetPlotStat(plot, "subtitle_df")
                    if (!is.null(sub_df)) {
                        sub_df$panel.level <- panel_label
                        .jjSetPlotStat(plot, "subtitle_df", sub_df)
                    }
                }
                if (custom) private$.scatterInference(plot, prepared_data, panel_label) else plot
            },

            # Plot function for bar charts (factor vs factor)
            .plotBarStats = function(prepared_data) {
                # Validate data and return NULL if validation fails
                if (!private$.validatePlotData(prepared_data, private$.plotTypeLabel("independent_factor_factor"))) {
                    return(NULL)
                }

                # Checkpoint before expensive plot generation
                private$.checkpoint()

                # Alias columns colliding with ggstatsplot internal summary names ("perc", "counts", etc.)
                al <- .aliasReservedCols(prepared_data$data, c(prepared_data$dep, prepared_data$group))
                bar_data <- al$data
                x_col <- al$map[[prepared_data$dep]]
                y_col <- al$map[[prepared_data$group]]

                plot <- ggstatsplot::ggbarstats(
                    data = bar_data,
                    x = !!rlang::sym(x_col),
                    y = !!rlang::sym(y_col),
                    xlab = prepared_data$group,
                    legend.title = prepared_data$dep,
                    type = prepared_data$distribution
                )
                # release review 2026-12-06 [MEDIUM]: a sparse 2x2 showed Pearson chi-squared
                #   (p = 0.005 where Fisher gives 0.013). Swap in Fisher's exact test, on the plot
                #   and in the table extract_stats() hands the result sentence (as jjbarstats does).
                if (!identical(prepared_data$distribution, "bf")) {
                    d <- prepared_data$data
                    tb <- table(droplevels(as.factor(d[[prepared_data$dep]])),
                                droplevels(as.factor(d[[prepared_data$group]])))
                    fx <- tryCatch(fisherExactSubtitle(tb), error = function(e) NULL)
                    if (!is.null(fx)) {
                        .jjSetPlotStat(plot, "subtitle_df", fx$data)
                        plot <- plot + ggplot2::labs(subtitle = fx$expression)
                    }
                }
                return(plot)
            },

            # Plot function for dot plots (continuous vs factor)
            .plotDotplotStats = function(prepared_data) {
                # The selector roles are reversed: group is continuous and dep
                # is categorical. Compare observations between categories.

                # Validate data and return NULL if validation fails
                if (!private$.validatePlotData(prepared_data, private$.plotTypeLabel("independent_continuous_factor"))) {
                    return(NULL)
                }

                # Checkpoint before expensive plot generation
                private$.checkpoint()

                x_var <- prepared_data$group  # continuous variable
                y_var <- prepared_data$dep    # factor variable
                plot_data <- prepared_data$data
                cat_col <- y_var
                if (identical(cat_col, "g") && !(".grp_" %in% names(plot_data))) {
                    plot_data[[".grp_"]] <- plot_data[["g"]]
                    cat_col <- ".grp_"
                }

                # Compare observations between categories, preserving the estimand
                # when the two selected variables are exchanged.
                plot <- withBaseFormulaChar(ggstatsplot::ggbetweenstats(
                    data = plot_data,
                    x = !!rlang::sym(cat_col),
                    y = !!rlang::sym(x_var),
                    type = prepared_data$distribution,
                    p.adjust.method = if (identical(prepared_data$distribution, "p")) "none" else "holm",
                    xlab = y_var
                ))
                plot <- private$.pooledAKP(plot, prepared_data, cat_col, x_var)
                return(plot + ggplot2::coord_flip())
            },

            # Plot function for within-subjects comparisons (repeated measures)
            .plotWithinStats = function(prepared_data) {
                # Validate data and return NULL if validation fails
                if (!private$.validatePlotData(prepared_data, private$.plotTypeLabel("repeated_factor_continuous"))) {
                    return(NULL)
                }

                # Checkpoint before expensive plot generation
                private$.checkpoint()

                plot_data <- droplevels(prepared_data$data)
                x_col <- prepared_data$group
                if (identical(x_col, "g") && !(".grp_" %in% names(plot_data))) {
                    plot_data[[".grp_"]] <- plot_data[["g"]]
                    x_col <- ".grp_"
                }

                # Inspect complete-case subjects x conditions matrix to prevent
                # effectsize::rank_biserial() sign flip on constant negative differences
                # and recover Friedman when Kendall's W == 1 crashes boot.ci().
                within_const <- FALSE
                friedman_w1 <- NULL
                subj_col <- prepared_data$subject_id
                y_col <- prepared_data$dep
                if (!is.null(subj_col) && subj_col %in% names(plot_data) &&
                    x_col %in% names(plot_data) && y_col %in% names(plot_data)) {
                    g_fac <- droplevels(as.factor(plot_data[[x_col]]))
                    id_fac <- droplevels(as.factor(plot_data[[subj_col]]))
                    y_num <- plot_data[[y_col]]
                    k <- nlevels(g_fac)
                    if (k >= 2L && is.numeric(y_num)) {
                        mat <- tapply(y_num, list(id_fac, g_fac), function(v) v[1L])
                        mat <- mat[stats::complete.cases(mat), , drop = FALSE]
                        if (nrow(mat) >= 2L && ncol(mat) == k) {
                            rank_test <- identical(prepared_data$distribution, "np")
                            contrasts <- utils::combn(k, 2L, function(pair) {
                                d <- mat[, pair[1]] - mat[, pair[2]]
                                if (rank_test && k > 2L) return(all(sign(d) == sign(d[1])))
                                scale <- max(10 * abs(mean(d)), abs(mat[, pair]))
                                diff(range(d)) <= .Machine$double.eps * scale
                            })
                            unchanged <- all(mat == mat[, 1L])
                            if (rank_test && k > 2L) {
                                if (unchanged) {
                                    within_const <- TRUE
                                } else if (all(contrasts)) {
                                    friedman_w1 <- list(fit = stats::friedman.test(mat), n = nrow(mat), k = k)
                                }
                            } else if (unchanged || all(contrasts)) {
                                within_const <- TRUE
                            }
                        }
                    }
                }

                suppress_sub <- within_const || !is.null(friedman_w1)
                plot <- ggstatsplot::ggwithinstats(
                    data = plot_data,
                    x = !!rlang::sym(x_col),
                    y = !!rlang::sym(y_col),
                    type = prepared_data$distribution,
                    subject.id = !!rlang::sym(subj_col),
                    xlab = prepared_data$group,
                    results.subtitle = !suppress_sub
                )
                if (within_const) {
                    .jjSetPlotStat(plot, "subtitle_df", NULL)
                    private$.addNotice(
                        "WARNING",
                        .("Paired differences are constant"),
                        .("Every subject has essentially the same difference across conditions, so test statistics and effect sizes (including rank-biserial correlation) are withheld.")
                    )
                    return(plot)
                }
                if (!is.null(friedman_w1)) {
                    ft <- friedman_w1$fit
                    sub_df <- data.frame(
                        statistic = unname(ft$statistic),
                        df.error = unname(ft$parameter),
                        p.value = ft$p.value,
                        estimate = 1,
                        conf.low = NA_real_,
                        conf.high = NA_real_,
                        n.obs = friedman_w1$n,
                        method = "Friedman rank sum test",
                        effectsize = "Kendall's W",
                        stringsAsFactors = FALSE
                    )
                    sub_expr <- bquote(list(
                        chi["Friedman"]^2 * "(" * .(friedman_w1$k - 1L) * ")" ==
                            .(formatC(unname(ft$statistic), digits = 2L, format = "f")),
                        italic(p) == .(format.pval(ft$p.value, digits = 3L, eps = 0)),
                        widehat(italic("W"))["Kendall"] == 1,
                        .(.("Bootstrap interval unavailable")), italic(n)["pairs"] == .(friedman_w1$n)))
                    sub_df$expression <- list(sub_expr)
                    .jjSetPlotStat(plot, "subtitle_df", sub_df)
                    plot <- plot + ggplot2::labs(subtitle = sub_expr)
                    return(plot)
                }
                # Robust, 3+ conditions: statsExpressions 2.1.1 computes the AKP average on one
                # value per condition (see fixRobustPairedAKP). Correct the table that
                # extract_stats() and the result sentence read, then the subtitle drawn from it.
                sub_df <- .jjGetPlotStat(plot, "subtitle_df")
                if (identical(prepared_data$distribution, "r") && !is.null(sub_df) &&
                    nrow(sub_df) == 1L && "estimate" %in% names(sub_df)) {
                    fixed <- fixRobustPairedAKP(sub_df, plot_data, x_col, y_col, subj_col)
                    if (!identical(fixed$estimate, sub_df$estimate)) {
                        .jjSetPlotStat(plot, "subtitle_df", fixed)
                        plot <- plot + ggplot2::labs(subtitle = fixed$expression[[1]])
                    }
                }
                return(plot)
            },

            # Plot function for alluvial diagrams (factor vs factor, repeated)
            .plotAlluvial = function(prepared_data) {
                # Validate data and return NULL if validation fails
                if (!private$.validatePlotData(prepared_data, private$.plotTypeLabel("repeated_factor_factor"))) {
                    return(NULL)
                }
                
                if (prepared_data$alluvsty == "t1") {
                    # Use ggalluvial
                    plot <- private$.plotAlluvialGG(prepared_data)
                } else {
                    # Use easyalluvial
                    plot <- private$.plotAlluvialEasy(prepared_data)
                }
                return(plot)
            },
            
            # ggalluvial implementation
            .plotAlluvialGG = function(prepared_data) {
                # ggalluvial and dplyr are Imports (jamovi always installs them), and .run()
                # reports a missing package up front, so this method no longer reject()s for
                # one: inside .generatePlot()'s fallback handler that rejection was swallowed
                # (gate reject_swallowed; check-module 2026-11-27).
                # Checkpoint before expensive data aggregation
                private$.checkpoint(flush = FALSE)

                if (!is.null(prepared_data$tp_cols) &&
                    length(prepared_data$tp_cols) >= 2L &&
                    all(prepared_data$tp_cols %in% names(prepared_data$data))) {
                    n_subj <- nrow(prepared_data$data)
                    n_tp   <- length(prepared_data$tp_cols)
                    tp_lbl <- prepared_data$tp_labels
                    init_cat <- prepared_data$data[[prepared_data$tp_cols[1]]]
                    lodes_list <- lapply(seq_len(n_tp), function(ti) {
                        data.frame(
                            subject          = factor(seq_len(n_subj)),
                            timepoint        = factor(rep(tp_lbl[ti], n_subj), levels = tp_lbl),
                            category         = prepared_data$data[[prepared_data$tp_cols[ti]]],
                            initial_category = init_cat,
                            stringsAsFactors = FALSE
                        )
                    })
                    lodes_df <- do.call(rbind, lodes_list)
                    plot <- ggplot2::ggplot(
                        data = lodes_df,
                        ggplot2::aes(
                            x        = .data$timepoint,
                            stratum  = .data$category,
                            alluvium = .data$subject,
                            fill     = .data$initial_category,
                            colour   = .data$initial_category
                        )
                    ) +
                        ggalluvial::geom_flow(stat = "alluvium", lode.guidance = "frontback", alpha = 0.7) +
                        ggalluvial::geom_stratum() +
                        ggplot2::geom_label(
                            stat = ggalluvial::StatStratum,
                            ggplot2::aes(label = ggplot2::after_stat(stratum))
                        ) +
                        ggplot2::xlab(prepared_data$group) +
                        ggplot2::ylab(.("Count")) +
                        ggplot2::labs(fill = prepared_data$dep, colour = prepared_data$dep) +
                        ggplot2::theme_minimal()
                    return(plot)
                }

                # Create plot data (2-axis wide alluvial)
                plotData <- data.frame(
                    gr = prepared_data$data[[prepared_data$group]],
                    dp = prepared_data$data[[prepared_data$dep]]
                )
                
                # Tally the combinations
                mydata_changes <- dplyr::count(plotData, .data$gr, .data$dp, name = "n")
                
                # Create alluvial plot
                plot <- ggplot2::ggplot(
                    data = mydata_changes,
                    ggplot2::aes(axis1 = .data$gr, axis2 = .data$dp, y = .data$n)
                ) +
                    ggplot2::scale_x_discrete(
                        limits = c(prepared_data$group, prepared_data$dep),
                        expand = c(.1, .05)
                    ) +
                    ggplot2::xlab(prepared_data$group) +
                    ggplot2::ylab(.("Count")) +
                    ggplot2::labs(fill = prepared_data$group, colour = prepared_data$group) +
                    ggalluvial::geom_alluvium(ggplot2::aes(fill = .data$gr, colour = .data$gr)) +
                    ggalluvial::geom_stratum() +
                    ggplot2::geom_label(stat = ggalluvial::StatStratum,
                        ggplot2::aes(label = ggplot2::after_stat(stratum))) +
                    ggplot2::theme_minimal()
                
                return(plot)
            },
            
            # easyalluvial implementation
            .plotAlluvialEasy = function(prepared_data) {
                # easyalluvial is an Import; see .plotAlluvialGG() for why there is no reject() here.
                if (!is.null(prepared_data$tp_cols) &&
                    length(prepared_data$tp_cols) >= 2L &&
                    all(prepared_data$tp_cols %in% names(prepared_data$data))) {
                    alluvial_data <- prepared_data$data[, prepared_data$tp_cols, drop = FALSE]
                    names(alluvial_data) <- make.unique(as.character(prepared_data$tp_labels))
                    plot <- .quietly(easyalluvial::alluvial_wide(
                        data = alluvial_data,
                        max_variables = length(prepared_data$tp_cols),
                        fill_by = 'first_variable'
                    ))
                    return(plot)
                }

                # Subset to the user-selected group/dep columns (group first, matching the
                # ggalluvial axis1=group, axis2=dep layout) so the diagram reflects the chosen
                # variables instead of every column in the data frame.
                alluvial_data <- prepared_data$data[, c(prepared_data$group, prepared_data$dep), drop = FALSE]

                plot <- .quietly(easyalluvial::alluvial_wide(
                    data = alluvial_data,
                    max_variables = 2,
                    fill_by = 'first_variable'
                ))
                return(plot)
            },
            
            # Grouped plots for when grvar is specified
            .plotGrouped = function(analysis_info, prepared_data) {
                # Check if native grouped function exists for this plot type
                grouped_func_available <- FALSE

                # Pre-filter out thin split levels (< 2 complete observations in dep/group),
                # which are already reported by .run() via 'Split panel(s) omitted'
                grvar_col_all <- prepared_data$data[[prepared_data$grvar]]
                per_level_n <- prepared_data$split_panel_counts
                viable_levels <- names(per_level_n)[per_level_n >= 2L]
                if (length(viable_levels) == 0) {
                    return(NULL)
                }
                grouped_data <- prepared_data$data[
                    !is.na(grvar_col_all) & (as.character(grvar_col_all) %in% viable_levels), , drop = FALSE
                ]
                grouped_data <- droplevels(grouped_data)
                
                # Handle specific grouped plot types with native support
                if (analysis_info$plot_type == "independent_factor_continuous") {
                    # Use grouped_ggbetweenstats for factor vs continuous. Capture success via
                    # the tryCatch return value so a failure falls through to the manual
                    # multi-panel fallback instead of propagating uncaught through .generatePlot.
                    grouped_func_available <- tryCatch({
                        grp_plot_data <- grouped_data
                        x_col <- prepared_data$group
                        if (identical(x_col, "g") && !(".grp_" %in% names(grp_plot_data))) {
                            grp_plot_data[[".grp_"]] <- grp_plot_data[["g"]]
                            x_col <- ".grp_"
                        }
                        plot <- withBaseFormulaChar(ggstatsplot::grouped_ggbetweenstats(
                            data = grp_plot_data, x = !!rlang::sym(x_col),
                            y = !!rlang::sym(prepared_data$dep),
                            grouping.var = !!rlang::sym(prepared_data$grvar),
                            type = prepared_data$distribution,
                            p.adjust.method = if (identical(prepared_data$distribution, "p")) "none" else "holm",
                            xlab = prepared_data$group
                        ))
                        plot <- private$.pooledAKP(plot, prepared_data, x_col, prepared_data$dep)
                        TRUE
                    }, error = function(e) {
                        message("grouped_ggbetweenstats failed: ", conditionMessage(e))
                        FALSE
                    })
                } else if (analysis_info$plot_type == "independent_continuous_continuous" &&
                           !length(prepared_data$pearson$boundary)) {
                    # A perfect panel requires its own results.subtitle setting.
                    # In that case the per-panel renderer below handles the entire grid.
                    # Try grouped_ggscatterstats if available. Capture the tryCatch return value
                    # so a failure correctly resets the flag and falls through to the manual
                    # multi-panel fallback (the previous handler assigned the flag in its own
                    # local scope with no <<-, discarding the reset).
                    grouped_func_available <- tryCatch({
                        custom <- prepared_data$distribution %in% c("np", "r")
                        plot <- ggstatsplot::grouped_ggscatterstats(
                            data = grouped_data,
                            x = !!rlang::sym(prepared_data$group),
                            y = !!rlang::sym(prepared_data$dep),
                            grouping.var = !!rlang::sym(prepared_data$grvar),
                            type = prepared_data$distribution,
                            digits = prepared_data$pearson$digits,
                            results.subtitle = !custom
                        )
                        if (custom) {
                            for (i in seq_len(length(plot$patches$plots) + 1L)) {
                                private$.checkpoint(flush = FALSE)
                                panel <- plot[[i]]
                                label <- as.character(panel$labels$title)
                                plot[[i]] <- private$.scatterInference(panel, prepared_data, label)
                            }
                        }
                        TRUE
                    }, error = function(e) {
                        if (identical(e$code, "restart")) stop(e)
                        message("grouped_ggscatterstats failed: ", conditionMessage(e))
                        FALSE
                    })
                }
                
                # If no native grouped function, create multiple plots
                if (!grouped_func_available) {
                    # Get unique viable levels of grouping variable in factor order
                    grvar_col <- grouped_data[[prepared_data$grvar]]
                    # NA is not a level: `NA == level` selects phantom all-NA rows into
                    # every panel and drew an 'NA' stratum in split alluvial diagrams.
                    grvar_levels <- levels(droplevels(as.factor(grvar_col)))
                    
                    # Create a list to store individual plots
                    plot_list <- list()
                    any_specialized <- FALSE
                    
                    # Generate plot for each level of grouping variable
                    for (i in seq_along(grvar_levels)) {
                        # Checkpoint before expensive grouped plot generation
                        private$.checkpoint(flush = FALSE)
                        level <- grvar_levels[i]
                        
                        # Filter data for this level
                        level_data <- prepared_data
                        level_data$data <- droplevels(grouped_data[which(as.character(grvar_col) == level), , drop = FALSE])
                        level_data$grvar <- NULL  # Remove grvar to avoid recursion

                        # Skip thin panels (< 2 complete observations) without posting
                        # a global ERROR notice
                        if (nrow(level_data$data) < 2) next

                        private$.plot_used_fallback <- FALSE

                        # Generate plot for this subset with error handling
                        subplot <- tryCatch({
                            if (identical(analysis_info$plot_type, "repeated_factor_continuous") &&
                                !is.null(level_data$subject_id) &&
                                level_data$subject_id %in% names(level_data$data) &&
                                length(unique(level_data$data[[level_data$subject_id]])) < 3L) {
                                private$.plotFallback(level_data, analysis_info)
                            } else {
                                switch(analysis_info$plot_type,
                                    "independent_factor_continuous" = private$.plotBetweenStats(level_data),
                                    "independent_continuous_continuous" = private$.plotScatterStats(level_data, level),
                                    "independent_factor_factor" = private$.plotBarStats(level_data),
                                    "independent_continuous_factor" = private$.plotDotplotStats(level_data),
                                    "repeated_factor_continuous" = private$.plotWithinStats(level_data),
                                    "repeated_factor_factor" = private$.plotAlluvial(level_data),
                                    # Default (e.g., repeated_continuous_continuous / repeated_continuous_factor)
                                    private$.plotFallback(level_data, analysis_info)
                                )
                            }
                        }, error = function(e) {
                            if (identical(e$code, "restart")) stop(e)  # see .generatePlot()
                            # If specialized function fails, use fallback for this subset
                            message(.fmt(.("Specialized grouped plot failed for level {level}: {msg}"), level = level, msg = conditionMessage(e)))
                            private$.plotFallback(level_data, analysis_info, failed = TRUE)
                        })
                        if (!is.null(subplot) && !isTRUE(private$.plot_used_fallback)) {
                            any_specialized <- TRUE
                        }
                        
                        # Add title to identify the group (append compactly so plot_list has no NULL gaps)
                        if (!is.null(subplot)) {
                            subplot <- subplot + 
                                ggplot2::ggtitle(paste(prepared_data$grvar, "=", level))
                            plot_list[[length(plot_list) + 1L]] <- subplot
                        }
                    }
                    private$.plot_used_fallback <- !any_specialized
                    
                    plot_list <- Filter(Negate(is.null), plot_list)

                    # Combine plots using patchwork if available, otherwise return first plot
                    if (length(plot_list) > 0) {
                        if (requireNamespace("patchwork", quietly = TRUE)) {
                            # Use patchwork to combine plots
                            plot <- patchwork::wrap_plots(plot_list, ncol = 2)
                        } else if (requireNamespace("cowplot", quietly = TRUE)) {
                            # Use cowplot as fallback
                            plot <- cowplot::plot_grid(plotlist = plot_list, ncol = 2)
                        } else {
                            # Return just the first plot with a message
                            plot <- plot_list[[1]]
                            message(.("Install 'patchwork' or 'cowplot' package to see all grouped plots"))
                        }
                    } else {
                        plot <- NULL
                    }
                }
                
                return(plot)
            },

            .plot = function(image, ggtheme, theme, ...) {
                # the plot function ----
                
                # Get analysis type information
                analysis_info <- private$.detectAnalysisType()
                
                # Return early if no variables selected
                if (is.null(analysis_info)) {
                    return()
                }

                # Enhanced data validation with context
                if (nrow(self$data) == 0) {
                    # No data available for plotting; the empty-dataset condition is
                    # reported to the user via the notices/explanation outputs from .run.
                    return()
                }
                
                # For repeated_continuous_continuous / repeated_continuous_factor there is no
                # specialized ggstatsplot function; .generatePlot returns NULL for these and
                # falls through to .plotFallback (basic ggplot2), matching the explanation
                # message which promises a basic visualization. Do NOT early-return here or the
                # promised plot would never render.

                # Checkpoint before data preparation
                private$.checkpoint()
                
                # Reuse the data .run() prepared for the cached plot. Without a run behind
                # this render (a resize after reload), prepare again but raise no notices:
                # notices written from the renderer belong to .run().
                prepared_data <- if (!is.null(private$.cached_plot) && !is.null(private$.cached_prepared)) {
                    private$.cached_prepared
                } else {
                    old_suppress <- private$.suppress_notices
                    private$.suppress_notices <- TRUE
                    on.exit(private$.suppress_notices <- old_suppress, add = TRUE)
                    private$.prepareDataForPlot(analysis_info)
                }

                # Adjust plot size if grouping variable is used
                if (!is.null(prepared_data$grvar)) {
                    # Get number of levels in grouping variable
                    grvar_col <- prepared_data$data[[prepared_data$grvar]]
                    num_levels <- length(unique(stats::na.omit(grvar_col)))
                    
                    # Check if this plot type uses native grouped functions
                    uses_native_grouped <- (analysis_info$plot_type == "independent_factor_continuous") ||
                                         (analysis_info$plot_type == "independent_continuous_continuous" && 
                                          exists("grouped_ggscatterstats", where = asNamespace("ggstatsplot")))
                    
                    # Set dynamic width based on number of groups using constants
                    dims <- private$.PLOT_DIMENSIONS
                    if (uses_native_grouped) {
                        # Native grouped functions typically arrange plots automatically
                        # Use moderate width increase
                        new_width <- max(dims$default$width, min(num_levels * dims$grouped_native$width_per_level, dims$grouped_native$max_width))
                        new_height <- max(dims$default$height, min(num_levels * dims$grouped_native$height_per_level, dims$grouped_native$max_height))
                    } else {
                        # Manual grouped plots (using patchwork/cowplot) need more space
                        # Calculate width for 2-column layout
                        rows <- ceiling(num_levels / 2)
                        new_width <- dims$grouped_manual$width  # Fixed wider width
                        new_height <- max(dims$default$height, min(rows * dims$grouped_manual$height_per_row, dims$grouped_manual$max_height))  # Height based on rows
                    }
                    
                    # Apply the new size
                    image$setSize(new_width, new_height)
                } else {
                    # Default size for non-grouped plots
                    dims <- private$.PLOT_DIMENSIONS
                    image$setSize(dims$default$width, dims$default$height)
                }
                
                # Checkpoint before main plot generation
                private$.checkpoint()
                
                # .run() already built the figure (and quoted its statistics);
                # rebuild only when this render has no run behind it (a resize
                # after reload, or a run that returned early).
                plot <- if (is.null(private$.cached_plot))
                            private$.generatePlot(analysis_info, prepared_data)
                        else
                            private$.cached_plot
                
                # Apply the host theme jamovi hands the renderer. This dispatcher
                # builds the plot in ~8 different branches, so it is applied once
                # here at the single print point rather than in each branch.
                # `grouped_*` branches return a patchwork, which composes themes
                # with `&`, not `+`; anything that is not a ggplot at all (a
                # gtable, a grob) is left untouched.
                if (!is.null(plot) && !isTRUE(self$options$originaltheme)) {
                    plot_th <- .extractThemeOnly(ggtheme)
                    plot <- tryCatch({
                        if (inherits(plot, "patchwork")) plot & plot_th
                        else if (inherits(plot, "ggplot")) plot + plot_th
                        else plot
                    }, error = function(e) plot)
                }

                # Statistics drawn by resampling or posterior sampling name the seed they came from.
                # Do not stamp a seed on descriptive fallback plots.
                if (!isTRUE(private$.plot_used_fallback) &&
                    (inherits(plot, "ggplot") || inherits(plot, "patchwork"))) {
                    design <- switch(analysis_info$plot_type,
                        independent_factor_continuous = "between", independent_continuous_factor = "between",
                        repeated_factor_continuous = "within", independent_continuous_continuous = "correlation",
                        independent_factor_factor = "contingency", "none")
                    type <- switch(analysis_info$distribution,
                        np = "nonparametric", r = "robust", bf = "bayes", "parametric")
                    factor_var <- if (identical(analysis_info$plot_type, "independent_continuous_factor"))
                        prepared_data$dep else prepared_data$group
                    k <- if (isTRUE(factor_var %in% names(prepared_data$data)))
                        nlevels(droplevels(factor(prepared_data$data[[factor_var]]))) else 2L
                    no_scatter_inference <- length(prepared_data$pearson$boundary) > 0L &&
                        !length(private$.extractStats(plot))
                    if (!no_scatter_inference && (statsSeedMatters(type, design, k) ||
                        captionSeedMatters(type, design, k, bfmessage = TRUE)))
                        plot <- addSeedCaption(plot, self, self$options$seed)
                }

                # Return the plot
                if (!is.null(plot)) {
                    # ggalluvial warns "Some strata appear at multiple axes" whenever the
                    # same categories exist at both time points - the normal
                    # repeated-measures case - and jamovi would show it in Analysis Notes.
                    .quietly(print(plot), deprecation_pattern = "strata appear at multiple axes")
                    return(TRUE)
                } else {
                    return()
                }
            },

            .sourcifyOption = function(option) {
                defaults <- list(
                    dep = NULL, group = NULL, grvar = NULL, subjectID = NULL,
                    direction = "independent", distribution = "p",
                    alluvsty = "t1",
                    showSummary = FALSE, showExplanations = FALSE,
                    excl = FALSE, sampleLarge = FALSE,
                    sampleThreshold = 10000, sampleSize = 5000,
                    seed = 42, originaltheme = FALSE
                )
                nm <- option$name
                if (is.null(nm) || !(nm %in% names(defaults))) return('')
                val <- option$value
                if (is.null(val) || !is.atomic(val)) return('')
                def <- defaults[[nm]]
                if (identical(val, def) ||
                    (is.numeric(val) && is.numeric(def) && length(val) == 1L && !is.na(val) && val == def)) {
                    return('')
                }
                paste0(nm, ' = ', paste(deparse(val, backtick = TRUE, control = 'keepNA'), collapse = ''))
            }

        ), # End of private list
        public = list(
            #' @description
            #' Generate R source code for Statistical Plot analysis
            #' @return Character string with R syntax for reproducible analysis
            asSource = function() {
                dep <- self$options$dep

                if (is.null(dep))
                    return('')

                # Get package name dynamically
                pkg_name <- utils::packageName()
                if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

                defaults <- list(
                    dep = NULL, group = NULL, grvar = NULL, subjectID = NULL,
                    direction = "independent", distribution = "p",
                    alluvsty = "t1",
                    showSummary = FALSE, showExplanations = FALSE,
                    excl = FALSE, sampleLarge = FALSE,
                    sampleThreshold = 10000, sampleSize = 5000,
                    seed = 42, originaltheme = FALSE
                )
                kv <- character(0)
                for (nm in names(defaults)) {
                    val <- self$options[[nm]]
                    def <- defaults[[nm]]
                    is_def <- identical(val, def) ||
                        (is.numeric(val) && is.numeric(def) && length(val) == 1L && !is.na(val) && val == def)
                    if (!is_def && !is.null(val) && is.atomic(val)) {
                        kv <- c(kv, paste0(nm, " = ", paste(deparse(val, backtick = TRUE, control = "keepNA"), collapse = "")))
                    }
                }
                args_safe <- if (length(kv) > 0) paste0(",\n    ", paste(kv, collapse = ",\n    ")) else ""
                paste0(pkg_name, "::statsplot2(\n    data = data", args_safe, ")")
            }
        ) # End of public list
    )
