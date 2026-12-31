#' @title Waffle Charts for Categorical Data Visualization
#'
#' @description
#' Creates professional waffle charts (square pie charts) to visualize categorical
#' distributions using a grid of colored squares. Each square represents a fixed
#' proportion of the total, making it ideal for showing parts-of-whole relationships
#' in clinical and pathological data.
#'
#' @param data Data frame containing categorical variables
#' @param groups Categorical grouping variable (required). Each category will be
#'   displayed as proportional colored squares in the waffle grid. Examples: Tumor
#'   grade (G1/G2/G3), Treatment outcome (Complete/Partial/No response), Risk
#'   categories (Low/Medium/High).
#' @param counts Optional numeric weight variable for pre-aggregated data. If not
#'   provided, each row counts equally (recommended for most clinical data). Only
#'   needed if your data is pre-aggregated or weighted.
#' @param facet Optional categorical variable to create separate waffle charts by
#'   subgroups (e.g., treatment arm, patient cohort, time period). Creates separate
#'   waffle charts for each level to compare distributions across subgroups.
#' @param rows Number of rows in the 100-square waffle chart grid (default: 10 for
#'   a 10x10 grid). With 10 columns, this creates 100 squares where each represents
#'   approximately 1% of the sample.
#' @param flip Logical, whether to flip the orientation of the waffle chart
#'   (default: FALSE). When TRUE, flips rows and columns.
#' @param color_palette Color scheme for the waffle squares. Options: "default",
#'   "colorblind" (Okabe-Ito, recommended for accessibility), "professional",
#'   "presentation", "journal", "pastel", or "dark". Default uses blue-orange gradient.
#' @param show_legend Logical, whether to display the legend (default: TRUE).
#'   Enabled by default so category labels and colors are identifiable.
#' @param mytitle Custom title for the plot (default: empty). If provided, appears
#'   at top of the chart.
#' @param legendtitle Custom title for the legend (default: empty). If not provided,
#'   uses the grouping variable name.
#' @param showSummaries Logical, generate natural language summary of waffle chart
#'   results including proportions, dominant categories, and clinical interpretation
#'   (default: FALSE).
#' @param showExplanations Logical, show detailed methodology explanations about
#'   waffle charts, when to use them, and how to interpret the results in clinical
#'   contexts (default: FALSE).
#'
#' @return A jamovi analysis object with waffle chart visualization, optional summary,
#'   and optional methodology explanation
#'
#' @details
#' **Data Requirements:**
#' - Categorical grouping variable (factor, character, or logical)
#' - Minimum 30 cases is a common rule of thumb for stable proportions
#' - 2-5 categories optimal for visual clarity (>10 categories may be cluttered)
#' - In jamovi / `jwaffleClass`, `haven_labelled` vectors are automatically converted
#'   to factors; R wrapper callers should pre-convert with `haven::as_factor()` so
#'   value labels are preserved before `jmvcore` factor coercion
#'
#' **How Waffle Charts Work:**
#' A waffle chart uses a grid of colored squares (default 10x10 = 100 squares)
#' where each square represents 1% of the total sample (apportioned via the
#' Hamilton largest-remainder method so squares always sum to 100 per panel).
#'
#' **Clinical Applications:**
#' - **Disease Classification:** Show distribution of tumor grades, cancer stages,
#'   or pathological subtypes
#' - **Treatment Outcomes:** Display response rates (complete/partial/no response)
#'   across patient cohorts
#' - **Demographic Analysis:** Present patient characteristics, risk factors, or
#'   comorbidity patterns
#' - **Quality Metrics:** Visualize compliance rates, diagnostic accuracy, or
#'   safety outcomes
#'
#' **Advantages over Other Charts:**
#' - More intuitive than pie charts for showing proportions
#' - Each square = 1% makes percentages immediately clear
#' - Works best with 2-5 categories; prefer a horizontal bar chart when there are
#'   many categories or precise comparison is required
#' - Effective for presentations and publications
#' - Faceting enables subgroup comparisons
#'
#' **Statistical Considerations:**
#' - Rule of thumb: most effective with n>=30; smaller samples show unstable
#'   proportions, and at n<100 each case spans multiple squares
#' - Works best when no single category overwhelms the display (>80%)
#' - Each square represents 1% of the panel total (exact Hamilton apportionment)
#' - Categories with <5 cases may be statistically unreliable
#' - Chi-square or Fisher exact tests can evaluate proportion differences between groups
#'
#' @section Performance Optimization:
#' The function implements sophisticated caching:
#' - Data aggregation cached based on variable selection and data content
#' - Color palettes cached separately to minimize recomputation
#' - Plot state management prevents unnecessary regeneration
#' - Automatic width scaling for faceted plots
#'
#' @section Clinical Validation:
#' The function performs comprehensive data quality checks:
#' - Validates categorical data types (with automatic labelled data conversion)
#' - Detects single-category data (requires multiple categories)
#' - Warns about many categories (>10 may need grouping)
#' - Alerts to small samples (<30 cases)
#' - Identifies rare categories (<5 cases)
#' - Checks for negative count values (must be non-negative)
#'
#' @examples
#' \dontrun{
#' # Basic tumor grade distribution
#' jwaffle(
#'     data = pathology_data,
#'     groups = "TumorGrade",
#'     color_palette = "colorblind",
#'     show_legend = TRUE,
#'     showSummaries = TRUE
#' )
#'
#' # Treatment response by cohort with faceting
#' jwaffle(
#'     data = clinical_data,
#'     groups = "Response",
#'     facet = "TreatmentArm",
#'     color_palette = "professional",
#'     mytitle = "Treatment Response Rates by Arm",
#'     showSummaries = TRUE
#' )
#'
#' # Weighted risk distribution
#' jwaffle(
#'     data = aggregated_data,
#'     groups = "RiskCategory",
#'     counts = "PatientCount",
#'     color_palette = "presentation",
#'     legendtitle = "Risk Level"
#' )
#' }
#'
#' @references
#' Rudis, B., & Gandy, D. (2023). waffle: Create Waffle Chart Visualizations.
#'   R package version 1.0.2. https://doi.org/10.32614/CRAN.package.waffle
#'
#' @seealso
#' \code{\link[waffle]{geom_waffle}} for the underlying waffle geom
#'
#' @family JJStatsPlot visualization functions
#' @keywords hplot distribution categorical
#'
#' @importFrom R6 R6Class
#' @importFrom magrittr %>%
#' @importFrom rlang sym
#' @importFrom digest digest
jwaffleClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "jwaffleClass",
    inherit = jwaffleBase,
    private = list(
        # Performance optimization: cache variables
        .prepared_data = NULL,
        .aggregate_cache = NULL,
        .aggregate_key = NULL,
        .prepared_options = NULL,
        .data_hash = NULL,
        .options_hash = NULL,
        .cached_plot = NULL,
        .cached_palette = NULL,
        # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: emit notices via shared native jmvcore::Notice helper (guide §13)
        .noticeList = list(),
        .checking = FALSE,   # TRUE while .run() validates: a refused run must not show its warnings

        .addNotice = function(type, title, content) {
            private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                type = type, title = title, content = content
            )
            if (!private$.checking) private$.renderNotices()   # render-state: .checking (FALSE on a fresh object)
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        .optVar = function(name) {
            val <- self$options[[name]]
            if (is.null(val) || length(val) == 0L || is.na(val[1]) || !nzchar(as.character(val[1]))) {
                return(NULL)
            }
            as.character(val[1])
        },

        .init = function() {
            # Reset messages for new analysis
            private$.resetMessages()
            
            base_width <- 600
            base_height <- 500
            facet_var <- private$.optVar("facet")
            
            if (!is.null(facet_var) && !is.null(self$data)) {
                if (facet_var %in% names(self$data)) {
                    num_levels <- .jjPanelCount(self$data[[facet_var]])
                    n_cols <- min(num_levels, 4L)
                    n_rows_grid <- ceiling(num_levels / n_cols)
                    width <- min(max(base_width, n_cols * base_width), 2400L)
                    height <- min(max(base_height, n_rows_grid * base_height), 2500L)
                    self$results$plot$setSize(width, height)
                } else {
                    self$results$plot$setSize(base_width, base_height)
                }
            } else {
                self$results$plot$setSize(base_width, base_height)
            }
        },

        # Each data-quality message becomes its own native Notice (one per message, each keeping
        # its own severity). module audit 2026-12-07 [LOW]: the .messages / .max_severity fields
        # were written and never read after the native-notice migration, and a failing addNotice
        # was swallowed, so a STRONG_WARNING could vanish without trace; it now raises.
        .suppress_notices = FALSE,
        .accumulateMessage = function(message, notice_type = "WARNING") {
            if (isTRUE(private$.suppress_notices)) return(invisible(NULL))
            private$.addNotice(notice_type, "", message)
        },

        # Reset messages for new analysis run
        .resetMessages = function() {
            private$.noticeList <- list()
            private$.renderNotices()
        },

        # Consolidated empty-data guard shared by .run (early + post-prep) and .plot,
        # so every entry point rejects with a single consistent message.
        .requireData = function(data) {
            if (is.null(data) || nrow(data) == 0)
                jmvcore::reject(.("Data contains no (complete) rows"))
            invisible(data)
        },

        # Normalize factors carrying an explicit NA level (e.g. addNA() or
        # factor(..., exclude = NULL)) back to genuine missing values so
        # complete.cases() excludes them rather than counting "NA" as a category.
        .normalizeFactorNA = function(x) {
            if (is.factor(x) && anyNA(levels(x))) {
                keep_lvls <- levels(x)[!is.na(levels(x))]
                if (is.ordered(x)) {
                    return(ordered(as.character(x), levels = keep_lvls))
                }
                return(factor(as.character(x), levels = keep_lvls))
            }
            x
        },

        # Exact integer Hamilton (largest-remainder) apportionment to total_squares.
        # Shared by .validateInputs() and .plot() so vanishing-category diagnostics
        # and rendered tiles are guaranteed identical and immune to the IEEE 754
        # `as.integer(values * 100)` truncation bug in waffle:::StatWaffle (which
        # truncates 29%, 57%, and 58% to 28, 56, and 57 squares).
        .apportionSquares = function(counts, total_squares = 100L) {
            counts <- as.numeric(counts)
            total <- sum(counts)
            if (length(counts) == 0L || !is.finite(total) || total <= 0) {
                return(rep(0L, length(counts)))
            }
            raw <- (counts / total) * total_squares
            fl <- floor(raw)
            rem <- raw - fl
            need <- as.integer(round(total_squares - sum(fl)))
            if (need > 0L) {
                idx <- utils::tail(order(rem), need)
                fl[idx] <- fl[idx] + 1L
            }
            as.integer(round(fl))
        },

        # Performance optimization methods
        .calculateDataHash = function() {
            if (is.null(self$data) || nrow(self$data) == 0) {
                return(NULL)
            }

            # Determine relevant variables
            relevant_vars <- c()
            if (!is.null(self$options$groups)) relevant_vars <- c(relevant_vars, self$options$groups)
            if (!is.null(self$options$counts)) relevant_vars <- c(relevant_vars, self$options$counts)
            if (!is.null(self$options$facet)) relevant_vars <- c(relevant_vars, self$options$facet)

            # Remove NULLs and ensure variables exist
            relevant_vars <- relevant_vars[!sapply(relevant_vars, is.null)]
            relevant_vars <- relevant_vars[relevant_vars %in% names(self$data)]

            if (length(relevant_vars) == 0) {
                return(NULL)
            }

            # Extract only relevant columns for hashing
            relevant_data <- self$data[, relevant_vars, drop = FALSE]

            # Use digest to hash actual data values, not just metadata
            # This ensures cache invalidation when data values change
            if (requireNamespace("digest", quietly = TRUE)) {
                return(digest::digest(relevant_data, algo = "md5"))
            }

            # Fallback: create hash from serialized data
            return(paste(serialize(relevant_data, NULL), collapse = ""))
        },
        
        .calculateOptionsHash = function() {
            # Create hash of all relevant options for waffle chart
            options_list <- list(
                groups = self$options$groups,
                counts = self$options$counts,
                facet = self$options$facet,
                rows = self$options$rows,
                flip = self$options$flip,
                color_palette = self$options$color_palette,
                legendtitle = self$options$legendtitle,
                show_legend = self$options$show_legend,
                mytitle = self$options$mytitle,
                showSummaries = self$options$showSummaries,
                showExplanations = self$options$showExplanations
            )

            # Use digest (matching .calculateDataHash) so NULL vs empty-string options
            # produce distinct hashes. paste(list, collapse) coerces NULL away and can
            # collide two option sets onto one cache key (worst case: a stale plot).
            if (requireNamespace("digest", quietly = TRUE)) {
                return(digest::digest(options_list, algo = "md5"))
            }
            return(paste(options_list, collapse = "_"))
        },
        
        .canUseCache = function() {
            current_data_hash <- private$.calculateDataHash()
            current_options_hash <- private$.calculateOptionsHash()
            
            return(!is.null(private$.cached_plot) &&
                   !is.null(private$.data_hash) &&
                   !is.null(private$.options_hash) &&
                   !is.null(current_data_hash) &&
                   !is.null(current_options_hash) &&
                   current_data_hash == private$.data_hash &&
                   current_options_hash == private$.options_hash)
        },
        
        .prepareData = function() {
            current_hash <- private$.calculateDataHash()

            if (!identical(private$.data_hash, current_hash)) {
                # Data has changed, prepare new data
                mydata <- self$data

                if (is.null(mydata) || nrow(mydata) == 0) {
                    private$.prepared_data <- NULL
                    private$.data_hash <- current_hash
                    return(NULL)
                }

                # Clean data - only remove NA in relevant columns
                # Determine relevant variables
                relevant_vars <- c()
                if (!is.null(self$options$groups) && self$options$groups != "") {
                    relevant_vars <- c(relevant_vars, self$options$groups)
                }
                if (!is.null(self$options$counts) && self$options$counts != "") {
                    relevant_vars <- c(relevant_vars, self$options$counts)
                }
                if (!is.null(self$options$facet) && self$options$facet != "") {
                    relevant_vars <- c(relevant_vars, self$options$facet)
                }

                # Labelled-logic parity and explicit-NA factor normalization BEFORE
                # complete.cases(), so addNA() factors and haven_labelled vectors are
                # handled consistently across validation, summaries, and plotting.
                cat_vars <- character(0)
                if (!is.null(self$options$groups) && self$options$groups != "")
                    cat_vars <- c(cat_vars, self$options$groups)
                if (!is.null(self$options$facet) && self$options$facet != "")
                    cat_vars <- c(cat_vars, self$options$facet)
                for (v in cat_vars) {
                    if (v %in% names(mydata)) {
                        if (inherits(mydata[[v]], "haven_labelled")) {
                            mydata[[v]] <- haven::as_factor(mydata[[v]], levels = "both")
                        }
                        mydata[[v]] <- private$.normalizeFactorNA(mydata[[v]])
                    }
                }

                # Only remove rows with NA in relevant columns, not all columns
                # (.validateInputs() surfaces the excluded-row count to the user in notices/warnings)
                if (length(relevant_vars) > 0) {
                    complete_rows <- complete.cases(mydata[, relevant_vars, drop = FALSE])
                    mydata <- mydata[complete_rows, , drop = FALSE]
                }

                private$.prepared_data <- mydata
                private$.data_hash <- current_hash
            }

            return(private$.prepared_data)
        },
        
        .prepareOptions = function() {
            current_hash <- private$.calculateOptionsHash()
            
            if (!identical(private$.options_hash, current_hash)) {
                private$.prepared_options <- self$options
                private$.options_hash <- current_hash
                
                # Clear cached results when options change
                private$.cached_plot <- NULL
                private$.cached_palette <- NULL
            }
            
            return(private$.prepared_options)
        },
        
        .generateColorPalette = function(n_groups) {
            # Early return for common cases
            if (n_groups == 2 && self$options$color_palette == "default") {
                return(c("#4DA6FF", "#FFB84D"))
            }
            if (n_groups == 3 && self$options$color_palette == "default") {
                return(c("#4DA6FF", "#FF9966", "#FFB84D"))
            }

            current_hash <- paste(private$.calculateOptionsHash(), n_groups, sep = "_")

            if (is.null(private$.cached_palette) || !identical(attr(private$.cached_palette, "hash"), current_hash)) {
                # Discrete palettes subset their validated anchor colors when
                # n_groups <= length(anchors) (preserving Okabe-Ito colorblind safety
                # and avoiding endpoint collisions), interpolating only when more
                # categories than anchors are requested.
                pick_discrete <- function(anchors, n) {
                    if (n <= length(anchors)) {
                        return(anchors[seq_len(n)])
                    }
                    grDevices::colorRampPalette(anchors)(n)
                }

                pal_name <- self$options$color_palette
                selected_palette <- switch(
                    pal_name,
                    # 4+ categories: a two-colour blue->orange ramp is a sequential scale on
                    # nominal categories, so use the qualitative Okabe-Ito set (blue first).
                    default      = pick_discrete(c("#56B4E9", "#E69F00", "#009E73", "#F0E442",
                                                   "#0072B2", "#D55E00", "#CC79A7", "#999999"), n_groups),
                    colorblind   = pick_discrete(c("#999999", "#E69F00", "#56B4E9", "#009E73",
                                                   "#F0E442", "#0072B2", "#D55E00", "#CC79A7"), n_groups),
                    professional = pick_discrete(c("#2C3E50", "#E74C3C", "#3498DB", "#2ECC71",
                                                   "#F39C12", "#9B59B6", "#1ABC9C", "#34495E"), n_groups),
                    presentation = pick_discrete(c("#003f5c", "#bc5090", "#ffa600", "#58508d",
                                                   "#ff6361"), n_groups),
                    journal      = pick_discrete(c("#334455", "#778899", "#99AABB", "#BBCCDD",
                                                   "#556677", "#667788"), n_groups),
                    pastel       = pick_discrete(c("#69b3a2", "#404080", "#FFA07A", "#98D8E8",
                                                   "#F7DC6F", "#BB8FCE"), n_groups),
                    dark         = pick_discrete(c("#1B9E77", "#D95F02", "#7570B3", "#E7298A",
                                                   "#66A61E", "#E6AB02"), n_groups),
                    grDevices::colorRampPalette(c("#4DA6FF", "#FFB84D"))(n_groups)
                )

                attr(selected_palette, "hash") <- current_hash
                private$.cached_palette <- selected_palette
            }

            return(private$.cached_palette)
        },
        
        .generateCaption = function(plotdata, total_cases, is_weighted = FALSE, facet_var = NULL, facet_level = NULL) {
            # Handle edge case where there's no data
            if (total_cases == 0 || is.na(total_cases) || is.null(total_cases)) {
                return(.("No data available for waffle chart"))
            }

            # Calculate waffle chart statistics for caption
            n_squares <- 100  # Total number of squares in waffle chart
            units_per_square <- total_cases / n_squares
            # Percentage of the total that ONE SQUARE represents. The chart is
            # always drawn with n_squares squares, so this is 100/n_squares = 1%
            # by construction, whatever n is.
            #
            # This used to be `100 / total_cases`, which is the percentage per
            # CASE, not per square - so every caption reported the reciprocal:
            # "approximately 2.0%" at n = 50, "0.5%" at n = 200, "0.2%" at
            # n = 437. It happened to be right only at n = 100.
            pct_per_square <- 100 / n_squares

            # Choose adaptive precision so small totals (e.g. n = 2..4 or
            # normalized weights summing to 1) never print "0.0 cases".
            units_str <- if (units_per_square >= 0.1) {
                sprintf("%.1f", units_per_square)
            } else {
                sprintf("%.2g", units_per_square)
            }
            pct_str <- sprintf("%.1f", pct_per_square)
            total_str <- private$.fmtCount(total_cases)

            # Generate base caption
            if (!is.null(facet_var) && !is.null(facet_level)) {
                # Facet-specific caption
                caption_text <- if (is_weighted) {
                    .fmt(
                        .("{facetVar} = {facetLevel}: Each square ~ {units} weighted units ({pct}%) (total = {total})"),
                        facetVar = facet_var,
                        facetLevel = facet_level,
                        units = units_str,
                        pct = pct_str,
                        total = total_str
                    )
                } else {
                    .fmt(
                        .("{facetVar} = {facetLevel}: Each square ~ {units} cases ({pct}%) (total = {total})"),
                        facetVar = facet_var,
                        facetLevel = facet_level,
                        units = units_str,
                        pct = pct_str,
                        total = total_str
                    )
                }
            } else if (!is.null(facet_var)) {
                # General faceted caption (when not specific to a level).
                # Exact per-panel Hamilton apportionment scales EACH panel to 100 squares,
                # so a grand-total cases-per-square figure is wrong per panel. Report the
                # honest per-panel proportion plus grand total; per-panel n rides on strips.
                caption_text <- .fmt(
                    .("Each panel is scaled independently; each square ~ 1% within that {facetVar} group (total n={total} across all panels)"),
                    facetVar = facet_var,
                    total = total_str
                )
            } else {
                # Simple caption
                caption_text <- if (is_weighted) {
                    .fmt(
                        .("Each square represents {units} weighted units (approximately {pct}%) (total n={total})"),
                        units = units_str,
                        pct = pct_str,
                        total = total_str
                    )
                } else {
                    .fmt(
                        .("Each square represents {units} cases (approximately {pct}%) (total n={total})"),
                        units = units_str,
                        pct = pct_str,
                        total = total_str
                    )
                }
            }

            if (!is.null(facet_var)) {
                caption_text <- paste0(
                    caption_text,
                    "\n",
                    .("Note: Squares represent proportions within the specified group.")
                )
            }

            return(caption_text)
        },
        
        # The chosen options are usable and name columns of the data.
        .validateSelection = function() {
            groups_opt <- private$.optVar("groups")
            counts_opt <- private$.optVar("counts")
            facet_opt  <- private$.optVar("facet")

            # Check if required groups variable exists
            if (is.null(groups_opt)) {
                jmvcore::reject(.("Please specify a grouping variable for the waffle chart."))
            }

            # Defense-in-depth backstop for rows (covers R callers using run(noThrow = TRUE))
            rows_val <- self$options$rows
            if (!is.numeric(rows_val) || length(rows_val) != 1L || !is.finite(rows_val) || rows_val < 1 || rows_val > 50) {
                jmvcore::reject(.("Number of rows must be a positive integer between 1 and 50."))
            }

            if (!groups_opt %in% names(self$data)) {
                jmvcore::reject(
                    code = NULL,
                    .("Grouping variable '{}' not found in data. Available variables: {}"),
                    groups_opt, paste(names(self$data), collapse = ", "))
            }

            # Check optional counts variable
            if (!is.null(counts_opt) && !counts_opt %in% names(self$data)) {
                jmvcore::reject(
                    code = NULL,
                    .("Counts variable '{}' not found in data. Available variables: {}"),
                    counts_opt, paste(names(self$data), collapse = ", "))
            }

            # Check optional facet variable
            if (!is.null(facet_opt) && !facet_opt %in% names(self$data)) {
                jmvcore::reject(
                    code = NULL,
                    .("Facet variable '{}' not found in data. Available variables: {}"),
                    facet_opt, paste(names(self$data), collapse = ", "))
            }

            if (!is.null(facet_opt) && identical(groups_opt, facet_opt)) {
                jmvcore::reject(
                    code = NULL,
                    .("Grouping variable and Facet variable cannot be the same ('{}'). Please select two different variables."),
                    groups_opt)
            }
        },

        # The grouping column as a factor with genuine missing values.
        .validateGroups = function() {
            # Validate data types and normalize labelled / explicit-NA factors
            groups_data <- self$data[[self$options$groups]]

            # Handle labelled data (preserve labels for display)
            if (inherits(groups_data, "haven_labelled")) {
                groups_data <- haven::as_factor(groups_data, levels = "both")
            }

            # Convert to factor if character/logical
            if (is.character(groups_data) || is.logical(groups_data)) {
                groups_data <- as.factor(groups_data)
            }

            if (!is.factor(groups_data)) {
                jmvcore::reject(
                    code = NULL,
                    .("Grouping variable '{}' must be categorical (factor, character, or logical), not {}"),
                    self$options$groups, class(groups_data)[1])
            }
            private$.normalizeFactorNA(groups_data)
        },

        # Type and domain (negative / Inf) of the counts column, before missing rows are dropped.
        .validateCounts = function() {
            counts_data <- self$data[[self$options$counts]]
            if (!is.numeric(counts_data)) {
                jmvcore::reject(
                    code = NULL,
                    .("Counts variable '{}' must be numeric, not {}"),
                    self$options$counts, class(counts_data)[1])
            }
            if (any(counts_data < 0, na.rm = TRUE)) {
                n_negative <- sum(counts_data < 0, na.rm = TRUE)
                jmvcore::reject(
                    code = NULL,
                    .("Counts variable '{}' contains {} negative value(s). All counts must be non-negative for waffle charts. Please check your data."),
                    self$options$counts, n_negative)
            }
            n_nonfinite <- sum(!is.finite(counts_data) & !is.na(counts_data))
            if (n_nonfinite > 0) {
                jmvcore::reject(
                    code = NULL,
                    .("Counts variable '{}' contains {} non-finite value(s) (Inf or -Inf). All counts must be finite numbers. Please check your data."),
                    self$options$counts, n_nonfinite)
            }
            if (all(is.na(counts_data))) {
                jmvcore::reject(
                    code = NULL,
                    .("Counts variable '{}' has no observed values. Check missing values and active row filters."),
                    self$options$counts)
            }
            if (sum(counts_data, na.rm = TRUE) <= 0) {
                jmvcore::reject(
                    code = NULL,
                    .("Counts variable '{}' sums to zero, so there is nothing to draw. Please check your data."),
                    self$options$counts)
            }
        },

        # Normalized working frame of the active analysis variables, so every
        # structural refusal and data-quality notice evaluates the EXACT
        # complete-case sample that .prepareData(), .generateSummary(), and .plot()
        # actually analyse (never raw unfiltered self$data). Reports the rows left out.
        .completeCases = function(groups_data, has_counts, has_facet) {
            miss_vars <- self$options$groups
            clean_df <- data.frame(groups_col = groups_data)
            if (has_counts) {
                miss_vars <- c(miss_vars, self$options$counts)
                clean_df$counts_col <- self$data[[self$options$counts]]
            }
            if (has_facet) {
                miss_vars <- c(miss_vars, self$options$facet)
                facet_data <- self$data[[self$options$facet]]
                if (inherits(facet_data, "haven_labelled")) {
                    facet_data <- haven::as_factor(facet_data, levels = "both")
                }
                if (is.character(facet_data) || is.logical(facet_data)) {
                    facet_data <- as.factor(facet_data)
                }
                facet_data <- private$.normalizeFactorNA(facet_data)
                clean_df$facet_col <- facet_data
            }

            n_rows <- nrow(self$data)
            complete_mask <- stats::complete.cases(clean_df)
            n_dropped <- sum(!complete_mask)
            clean_df <- clean_df[complete_mask, , drop = FALSE]

            # Report excluded rows before downstream diagnostics
            if (n_dropped > 0) {
                private$.accumulateMessage(paste0(
                    "<br> <strong>", .("Missing Data:"), "</strong> ",
                    .fmt(
                        .("{nDropped} of {nRows} row(s) excluded because of missing values in the analysis variables ({vars}). The chart and the summary are based on {nClean} row(s)."),
                        nDropped = n_dropped,
                        nRows = n_rows,
                        vars = paste(htmltools::htmlEscape(miss_vars), collapse = ", "),
                        nClean = nrow(clean_df)
                    ),
                    "<br>"
                ))
            }
            clean_df
        },

        # There is something to compare: rows, at least two categories, and positive totals.
        # Returns the grouping factor, its number of categories, their counts and the total.
        .validateCategories = function(groups_data, clean_df, has_counts, has_facet) {
            if (all(is.na(groups_data))) {
                jmvcore::reject(
                    code = NULL,
                    .("Grouping variable '{}' has no non-missing values, so there is nothing to chart."),
                    self$options$groups)
            }
            if (nrow(clean_df) == 0) {
                jmvcore::reject(.("Data contains no (complete) rows"))
            }

            clean_groups <- droplevels(clean_df$groups_col)
            n_categories <- length(unique(clean_groups))

            if (n_categories == 0) {
                jmvcore::reject(
                    code = NULL,
                    .("Grouping variable '{}' has no non-missing values, so there is nothing to chart."),
                    self$options$groups)
            }

            if (n_categories == 1) {
                jmvcore::reject(
                    code = NULL,
                    .("Only one category found in '{}'. Waffle charts require multiple categories to show proportions. Consider using a different visualization for single-category data."),
                    self$options$groups)
            }

            # Complete-case weighted count checks (overall and per-facet panel)
            if (has_counts) {
                n_total <- sum(clean_df$counts_col)
                if (!is.finite(n_total)) {
                    jmvcore::reject(
                        code = NULL,
                        .("Counts variable '{}' sum overflows to a non-finite value. Please rescale your weights and try again."),
                        self$options$counts)
                }
                if (n_total <= 0) {
                    jmvcore::reject(
                        code = NULL,
                        .("Counts variable '{}' sums to zero across complete cases, so there is nothing to draw. Please check your data."),
                        self$options$counts)
                }
                if (has_facet) {
                    clean_facet <- droplevels(as.factor(clean_df$facet_col))
                    panel_totals <- tapply(clean_df$counts_col, clean_facet, sum)
                    ovf_panels <- names(panel_totals)[!is.finite(panel_totals) & !is.na(panel_totals)]
                    if (length(ovf_panels) > 0) {
                        jmvcore::reject(
                            code = NULL,
                            .("Counts variable '{}' sum overflows to a non-finite value in facet level(s): {}. Please rescale your weights."),
                            self$options$counts, paste(ovf_panels, collapse = ", "))
                    }
                    zero_panels <- names(panel_totals)[is.na(panel_totals) | panel_totals <= 0]
                    if (length(zero_panels) > 0) {
                        jmvcore::reject(
                            code = NULL,
                            .("Counts variable '{}' sums to zero in facet level(s): {}. Each facet panel must have positive total counts."),
                            self$options$counts, paste(zero_panels, collapse = ", "))
                    }
                }
                category_counts <- tapply(clean_df$counts_col, clean_groups, sum)
            } else {
                n_total <- nrow(clean_df)
                category_counts <- table(clean_groups, useNA = "no")
            }
            category_counts <- category_counts[!is.na(category_counts)]
            n_positive_cats <- sum(as.numeric(category_counts) > 0)
            if (n_positive_cats < 2L) {
                jmvcore::reject(
                    code = NULL,
                    .("Only one category with positive counts found in '{}'. Waffle charts require at least two categories with positive counts to show proportions."),
                    self$options$groups)
            }
            list(groups = clean_groups, n = n_categories, counts = category_counts, total = n_total)
        },

        # Large-scale discretization notice evaluated on actual complete-case total
        # (or largest panel total when faceted) so weighted data and NA exclusions are accurate.
        .noteLargeDataset = function(clean_df, has_counts, has_facet, n_total) {
            effective_large_n <- if (has_facet) {
                clean_facet_l <- droplevels(as.factor(clean_df$facet_col))
                p_tots <- if (has_counts) tapply(clean_df$counts_col, clean_facet_l, sum) else table(clean_facet_l)
                max(as.numeric(p_tots), na.rm = TRUE)
            } else {
                n_total
            }
            if (is.finite(effective_large_n) && effective_large_n > 100000) {
                n_large_str <- base::format(round(effective_large_n), big.mark = ",",
                                            scientific = FALSE, trim = TRUE)
                per_square <- base::format(round(effective_large_n / 100), big.mark = ",",
                                           scientific = FALSE, trim = TRUE)
                large_msg <- if (has_counts && has_facet) {
                    .fmt(
                        .("{nLarge} weighted units in the largest facet panel. The waffle grid always holds 100 squares, so one square stands for about {perSquare} weighted units here. Small but clinically important categories can be invisible at this scale - read the proportions from the summary text, not from the square count."),
                        nLarge = n_large_str,
                        perSquare = per_square
                    )
                } else if (has_counts) {
                    .fmt(
                        .("{nLarge} weighted units overall. The waffle grid always holds 100 squares, so one square stands for about {perSquare} weighted units here. Small but clinically important categories can be invisible at this scale - read the proportions from the summary text, not from the square count."),
                        nLarge = n_large_str,
                        perSquare = per_square
                    )
                } else if (has_facet) {
                    .fmt(
                        .("{nLarge} cases in the largest facet panel. The waffle grid always holds 100 squares, so one square stands for about {perSquare} cases here. Small but clinically important categories can be invisible at this scale - read the proportions from the summary text, not from the square count."),
                        nLarge = n_large_str,
                        perSquare = per_square
                    )
                } else {
                    .fmt(
                        .("{nLarge} cases overall. The waffle grid always holds 100 squares, so one square stands for about {perSquare} cases here. Small but clinically important categories can be invisible at this scale - read the proportions from the summary text, not from the square count."),
                        nLarge = n_large_str,
                        perSquare = per_square
                    )
                }
                private$.accumulateMessage(
                    paste0("<br> <strong>", .("Large Dataset:"), "</strong> ", large_msg, "<br>"),
                    notice_type = "WARNING"
                )
            }
        },

        .noteManyCategories = function(n_categories) {
            # User-controlled identifiers (column names, factor labels) must be HTML-escaped
            # before flowing into setContent on Html outputs.
            groups_name_safe <- htmltools::htmlEscape(self$options$groups)

            # Beyond 8 categories the Okabe-Ito set is interpolated so every category keeps
            # its own colour (recycling would give two categories one colour), but the
            # extra colours are no longer colour-blind safe: say so.
            if (n_categories > 8 && self$options$color_palette %in% c("default", "colorblind")) {
                private$.accumulateMessage(.fmt(
                    .("{n} categories exceed the 8 colors of the color-blind-safe palette, so the extra colors were interpolated and some neighboring categories may be hard to tell apart for readers with color-vision deficiency. Consider grouping rare categories."),
                    n = n_categories), notice_type = "INFO")
            }

            if (n_categories > 10) {
                private$.accumulateMessage(paste0(
                    "<br> <strong>", .("Many Categories:"), "</strong> ",
                    .fmt(
                        .("{n} categories detected in '{var}'. Consider grouping rare categories as 'Other' for clearer clinical presentation."),
                        n = n_categories,
                        var = groups_name_safe
                    ),
                    "<br>"
                ))
            }
        },

        # Panels with fewer than 30 cases, and categories with fewer than 5 cases in a larger panel.
        .noteSmallPanels = function(clean_df, clean_groups, has_counts) {
            clean_facet_chk <- droplevels(as.factor(clean_df$facet_col))
            small_panels <- character(0)
            rare_panel_items <- character(0)
            for (flv in levels(clean_facet_chk)) {
                sub_idx <- clean_facet_chk == flv
                sub_g <- droplevels(clean_groups[sub_idx])
                sub_cnt <- if (has_counts) {
                    tapply(clean_df$counts_col[sub_idx], sub_g, sum)
                } else {
                    table(sub_g, useNA = "no")
                }
                sub_cnt <- sub_cnt[!is.na(sub_cnt) & as.numeric(sub_cnt) > 0]
                sub_tot <- sum(as.numeric(sub_cnt))
                if (sub_tot < 30) {
                    small_panels <- c(small_panels, sprintf("%s (n=%s)", htmltools::htmlEscape(flv), private$.fmtCount(sub_tot)))
                } else if (length(sub_cnt) > 0 && min(as.numeric(sub_cnt)) < 5) {
                    rc <- names(sub_cnt)[as.numeric(sub_cnt) < 5]
                    rare_panel_items <- c(
                        rare_panel_items,
                        .fmt(
                            .("{cats} in {panel}"),
                            cats = paste(htmltools::htmlEscape(rc), collapse = ", "),
                            panel = htmltools::htmlEscape(flv)
                        )
                    )
                }
            }
            if (length(small_panels) > 0) {
                small_panel_msg <- if (has_counts) {
                    .fmt(
                        .("If the weights are case frequencies, these panels have fewer than 30 cases and their proportions may be unstable: {panels}."),
                        panels = paste(small_panels, collapse = ", ")
                    )
                } else {
                    .fmt(
                        .("Facet panel(s) with n < 30 cases: {panels}. Proportions in small panels may be unstable."),
                        panels = paste(small_panels, collapse = ", ")
                    )
                }
                private$.accumulateMessage(paste0(
                    "<br> <strong>", .("Small Sample:"), "</strong> ", small_panel_msg, "<br>"
                ))
            }
            if (length(rare_panel_items) > 0) {
                n_rp <- length(rare_panel_items)
                show_rp <- min(n_rp, 8L)
                rp_joined <- paste(rare_panel_items[seq_len(show_rp)], collapse = "; ")
                rp_txt <- if (n_rp > show_rp) {
                    .fmt(.("{items} and {n} more"), items = rp_joined, n = n_rp - show_rp)
                } else {
                    rp_joined
                }
                rare_panel_msg <- if (has_counts) {
                    .fmt(
                        .("If the weights are case frequencies, these panel categories have fewer than 5 cases and their estimated proportions may be unstable: {items}."),
                        items = rp_txt
                    )
                } else {
                    .fmt(
                        .("Some panel categories hold fewer than 5 cases: {items}. Estimates for these are unreliable - consider combining them into an 'Other' group. (A separate notice reports any category too small to be DRAWN at all.)"),
                        items = rp_txt
                    )
                }
                private$.accumulateMessage(paste0(
                    "<br> <strong>", .("Rare Categories:"), "</strong> ", rare_panel_msg, "<br>"
                ))
            }
        },

        # The same two warnings for a chart without panels.
        .noteSmallSample = function(category_counts, n_total, has_counts) {
            if (n_total < 30) {
                small_msg <- if (has_counts) {
                    .fmt(
                        .("If the weights are case frequencies, n={n} weighted cases. Proportions in a sample this small may be unstable."),
                        n = n_total
                    )
                } else {
                    .fmt(
                        .("Total n={n} cases. Proportions may be unstable. Consider combining categories or collecting more data."),
                        n = n_total
                    )
                }
                private$.accumulateMessage(paste0(
                    "<br> <strong>", .("Small Sample:"), "</strong> ", small_msg, "<br>"
                ))
            }

            # Check for very small category sizes on complete cases
            pos_counts <- category_counts[as.numeric(category_counts) > 0]
            min_count <- min(pos_counts)
            if (min_count < 5 && n_total >= 30) {
                small_cats <- names(pos_counts)[as.numeric(pos_counts) < 5]
                n_small <- length(small_cats)
                show_small <- min(n_small, 8L)
                small_joined <- paste(htmltools::htmlEscape(small_cats[seq_len(show_small)]), collapse = ", ")
                small_cats_safe <- if (n_small > show_small) {
                    .fmt(.("{items} and {n} more"), items = small_joined, n = n_small - show_small)
                } else {
                    small_joined
                }
                rare_msg <- if (has_counts) {
                    .fmt(
                        .("If the weights are case frequencies, these categories have fewer than 5 cases and their estimated proportions may be unstable: {items}."),
                        items = small_cats_safe
                    )
                } else {
                    .fmt(
                        .("Some categories hold fewer than 5 cases: {items}. Estimates for these are unreliable - consider combining them into an 'Other' group. (A separate notice reports any category too small to be DRAWN at all.)"),
                        items = small_cats_safe
                    )
                }
                private$.accumulateMessage(paste0(
                    "<br> <strong>", .("Rare Categories:"), "</strong> ", rare_msg, "<br>"
                ))
            }
        },

        # EXACT VANISHING-CATEGORY CHECK (overall or per-panel when faceted).
        # Uses the exact same .apportionSquares() Hamilton apportionment that
        # .plot() draws, so a category is returned if and only if it is present
        # in a panel and receives 0 drawn squares in that panel (0% FN, 0% FP).
        .vanishedCategories = function(clean_df, clean_groups, category_counts, has_counts, has_facet) {
            vanished_items <- character(0)
            if (has_facet) {
                clean_facet <- droplevels(as.factor(clean_df$facet_col))
                for (flv in levels(clean_facet)) {
                    sub_idx <- clean_facet == flv
                    sub_g <- droplevels(clean_groups[sub_idx])
                    if (has_counts) {
                        sub_cnt <- tapply(clean_df$counts_col[sub_idx], sub_g, sum)
                    } else {
                        sub_cnt <- table(sub_g, useNA = "no")
                    }
                    sub_cnt <- sub_cnt[!is.na(sub_cnt)]
                    sub_tot <- sum(sub_cnt)
                    if (length(sub_cnt) > 0 && is.finite(sub_tot) && sub_tot > 0) {
                        sq <- private$.apportionSquares(sub_cnt, 100L)
                        van_idx <- which(as.numeric(sub_cnt) > 0 & sq == 0L)
                        if (length(van_idx) > 0) {
                            sub_shares <- as.numeric(sub_cnt[van_idx]) / sub_tot
                            for (j in seq_along(van_idx)) {
                                cat_nm <- htmltools::htmlEscape(names(sub_cnt)[van_idx[j]])
                                fac_nm <- htmltools::htmlEscape(flv)
                                pct_s  <- paste0(private$.fmtShare(100 * sub_shares[j], digits = 2L), "%")
                                vanished_items <- c(
                                    vanished_items,
                                    .fmt(.("{cat} ({pct} in {panel})"), cat = cat_nm, pct = pct_s, panel = fac_nm)
                                )
                            }
                        }
                    }
                }
            } else {
                share_total <- sum(category_counts, na.rm = TRUE)
                if (length(category_counts) > 0 && is.finite(share_total) && share_total > 0) {
                    sq <- private$.apportionSquares(category_counts, 100L)
                    van_idx <- which(as.numeric(category_counts) > 0 & sq == 0L)
                    if (length(van_idx) > 0) {
                        sub_shares <- as.numeric(category_counts[van_idx]) / share_total
                        for (j in seq_along(van_idx)) {
                            cat_nm <- htmltools::htmlEscape(names(category_counts)[van_idx[j]])
                            pct_s  <- paste0(private$.fmtShare(100 * sub_shares[j], digits = 2L), "%")
                            vanished_items <- c(vanished_items, sprintf("%s (%s)", cat_nm, pct_s))
                        }
                    }
                }
            }
            vanished_items
        },

        .noteVanishedCategories = function(vanished_items, has_facet) {
            if (length(vanished_items) == 0)
                return(invisible(NULL))
            n_vanished <- length(vanished_items)
            show_n <- min(n_vanished, 8L)
            vanished_joined <- paste(vanished_items[seq_len(show_n)], collapse = ", ")
            vanished_safe <- if (n_vanished > show_n) {
                .fmt(.("{items} and {n} more"), items = vanished_joined, n = n_vanished - show_n)
            } else {
                vanished_joined
            }
            vanished_msg <- if (has_facet) {
                .fmt(
                    .("{items}. Each waffle grid holds 100 squares (one per percentage point via largest-remainder rounding), so categories with very small shares in that panel round to zero squares and are not drawn - even though they still appear in the summary text and in your data. Report those categories in the text, or combine them into an 'Other' group so the figure and the numbers agree."),
                    items = vanished_safe
                )
            } else {
                .fmt(
                    .("{items}. Each waffle grid holds 100 squares (one per percentage point via largest-remainder rounding), so categories with very small shares of the total round to zero squares and are not drawn - even though they still appear in the summary text and in your data. Report those categories in the text, or combine them into an 'Other' group so the figure and the numbers agree."),
                    items = vanished_safe
                )
            }
            private$.accumulateMessage(
                paste0("<br> <strong>", .("Categories missing from the chart:"), "</strong> ", vanished_msg, "<br>"),
                notice_type = "STRONG_WARNING"
            )
        },

        # library-audit 2026-12-29 jjstatsplot [LOW] DONE: one helper per thing validated. Helpers refuse with
        #   reject() or add to the notice list; neither may write a result (.plot() runs them too).
        .validateInputs = function() {
            private$.validateSelection()
            groups_data <- private$.validateGroups()

            has_counts <- !is.null(self$options$counts) && self$options$counts != ""
            has_facet  <- !is.null(self$options$facet) && self$options$facet != ""
            if (has_counts)
                private$.validateCounts()

            clean_df <- private$.completeCases(groups_data, has_counts, has_facet)
            cats <- private$.validateCategories(groups_data, clean_df, has_counts, has_facet)

            private$.noteLargeDataset(clean_df, has_counts, has_facet, cats$total)
            private$.noteManyCategories(cats$n)

            # Check sample size adequacy and rare categories (per panel when faceted, overall otherwise)
            # A weight sum counts observations only for case frequencies. The
            # same shares can be supplied on any scale, including fractions.
            if (has_counts) {
                private$.accumulateMessage(.fmt(
                    .("{rows} rows contribute {total} weighted units. Only case frequencies determine a sample size from this total. With normalized or other weights, use the sampling design to assess precision."),
                    rows = private$.fmtCount(nrow(clean_df)), total = private$.fmtCount(cats$total)),
                    notice_type = "INFO")
            }
            # Integer weights can represent case frequencies. Keep the conditional
            # guidance for tabulated studies without assuming this interpretation.
            possible_frequency <- !has_counts || all(clean_df$counts_col == trunc(clean_df$counts_col))
            if (possible_frequency && has_facet)
                private$.noteSmallPanels(clean_df, cats$groups, has_counts)
            else if (possible_frequency)
                private$.noteSmallSample(cats$counts, cats$total, has_counts)

            private$.noteVanishedCategories(
                private$.vanishedCategories(clean_df, cats$groups, cats$counts, has_counts, has_facet),
                has_facet)
        },
        
        .countColumn = function(groups_var = self$options$groups, facet_var = self$options$facet) {
            name <- "count"
            while (name %in% c(groups_var, facet_var)) name <- paste0(".", name)
            name
        },

        .countVec = function(data) {
            data[[private$.countColumn()]]
        },

        .aggregateData = function(data, groups_var, facet_var = NULL, counts_var = NULL) {
            count_col <- private$.countColumn(groups_var, facet_var)
            # Pre-check for empty data
            if (is.null(data) || nrow(data) == 0) {
                jmvcore::reject(.("Cannot aggregate empty dataset. Please ensure your data contains valid rows."))
            }
            
            # Build grouping variables
            group_vars <- c(groups_var)
            if (!is.null(facet_var) && facet_var != "") {
                group_vars <- c(group_vars, facet_var)
            }
            
            # Build count expression
            if (!is.null(counts_var) && counts_var != "") {
                count_expr <- rlang::expr(sum(!!rlang::sym(counts_var), na.rm = TRUE))
            } else {
                count_expr <- rlang::expr(dplyr::n())
            }
            
            # Aggregate data with error handling
            tryCatch({
                result <- data %>%
                    dplyr::group_by(!!!rlang::syms(group_vars)) %>%
                    dplyr::summarise(!!count_col := !!count_expr, .groups = 'drop') %>%
                    dplyr::ungroup()

                # Drop unused factor levels so the palette length (keyed to the observed
                # groups via length(unique(...))) matches the number of levels ggplot
                # maps in scale_fill_manual. Levels left empty by complete.cases /
                # filtering would otherwise trigger 'Insufficient values in manual scale'.
                for (gv in group_vars) {
                    if (gv %in% names(result) && is.factor(result[[gv]]))
                        result[[gv]] <- droplevels(result[[gv]])
                }

                return(result)
            }, error = function(e) {
                jmvcore::reject(
                    code = NULL,
                    .("Error aggregating data: {}. Please check that your variables are properly formatted."),
                    e$message)
            })
        },
        
        # .run() (for the summary) and .plot() (for the chart) both need the same
        # aggregate; without this they grouped and summarised the data twice per cycle.
        .getAggregate = function(data, groups_var, facet_var = NULL, counts_var = NULL) {
            blank <- function(x) if (is.null(x)) "" else as.character(x)
            key <- paste(blank(private$.data_hash), blank(groups_var),
                         blank(facet_var), blank(counts_var), sep = "\r")
            if (is.null(private$.aggregate_cache) ||
                !identical(key, private$.aggregate_key)) {
                private$.aggregate_cache <- private$.aggregateData(
                    data, groups_var, facet_var, counts_var)
                private$.aggregate_key <- key
            }
            private$.aggregate_cache
        },

        # which.max() silently picks the first of a tie, so a three-way split was
        # reported as "A represents the largest proportion (33.3%)" with no hint that
        # B and C were level with it. Name the ties.
        .dominantPhrase = function(labels, proportions) {
            idx <- which.max(proportions)
            tied <- which(abs(proportions - proportions[idx]) < 1e-9)
            if (length(tied) > 1) {
                lab <- as.character(labels[tied])
                lab <- if (length(lab) == 2) paste(lab, collapse = " and ")
                       else paste0(paste(lab[-length(lab)], collapse = ", "),
                                   " and ", lab[length(lab)])
                return(list(label = lab, value = proportions[idx], tied = TRUE))
            }
            list(label = labels[idx], value = proportions[idx], tied = FALSE)
        },

        # module audit 2026-12-07 [LOW]: counts and totals were printed with sprintf("%g"), which
        # switches to scientific notation at 1e6 ("n=1.52346e+06", reachable with a Counts
        # variable), and a raw total passed to .fmt() printed "3e+05". Plain digits with a
        # thousands separator. Keep sub-unit weights visible even when normalized
        # weights sum to one. Larger totals retain the two-decimal convention.
        .fmtCount = function(x) {
            vapply(as.numeric(x), function(v) {
                if (is.finite(v) && v > 0 && v < 1)
                    return(base::format(v, digits = 4L, trim = TRUE, scientific = FALSE))
                base::format(round(v, 2), big.mark = ",", scientific = FALSE,
                             trim = TRUE, digits = 15)
            }, character(1), USE.NAMES = FALSE)
        },

        .fmtShare = function(x, digits = 1L) {
            vapply(x, function(v) {
                if (v > 0 && round(v, digits) == 0)
                    return(base::format(v, digits = 2L, trim = TRUE))
                if (v < 100 && round(v, digits) == 100)
                    return(.jjPValueNearCutoff(v, 100, digits))
                sprintf("%.*f", digits, v)
            }, character(1L), USE.NAMES = FALSE)
        },

        .generateSummary = function(plotdata, groups_var, facet_var = NULL, total_cases, is_weighted = FALSE) {
            # Generate natural language summary of waffle chart results
            if (is.null(plotdata) || nrow(plotdata) == 0 || total_cases == 0) {
                return(paste0("<b>", .("No data available for analysis summary."), "</b>"))
            }

            # HTML-escape every user-controlled identifier (column names + factor labels)
            # before interpolating into the HTML summary. Column names and factor labels
            # are arbitrary strings from the user's dataset - escape once at the boundary
            # so the rest of the function can stay readable.
            groups_var_safe <- htmltools::htmlEscape(groups_var)
            plotdata[[groups_var]] <- htmltools::htmlEscape(as.character(plotdata[[groups_var]]))
            facet_var_safe <- NULL
            facet_levels_order <- NULL
            if (!is.null(facet_var) && facet_var != "" && facet_var %in% names(plotdata)) {
                facet_var_safe <- htmltools::htmlEscape(facet_var)
                raw_fac_lvls <- if (is.factor(plotdata[[facet_var]])) {
                    levels(droplevels(plotdata[[facet_var]]))
                } else {
                    unique(as.character(plotdata[[facet_var]]))
                }
                facet_levels_order <- htmltools::htmlEscape(raw_fac_lvls)
                plotdata[[facet_var]] <- htmltools::htmlEscape(as.character(plotdata[[facet_var]]))
            }

            if (!is.null(facet_var) && facet_var != "" && facet_var %in% names(plotdata)) {
                # Faceted summary in factor-level order
                summary_parts <- list()

                for (facet_level in facet_levels_order) {
                    facet_data <- plotdata[plotdata[[facet_var]] == facet_level, ]
                    facet_total <- sum(private$.countVec(facet_data))
                    if (!is.finite(facet_total) || facet_total <= 0) {
                        summary_parts[[facet_level]] <- .pasteT(
                            .("<b>Among {facetVar} {facetLevel}</b> (n=0): No positive counts available."),
                            facetVar = facet_var_safe,
                            facetLevel = facet_level
                        )
                        next
                    }
                    # NO order() here. The escaping above turned the group column
                    # into character, so order() sorted it ALPHABETICALLY and the
                    # text listed ordinal categories out of order relative to the
                    # figure ("G1; G10; G2" for levels G1/G2/G10). .aggregateData()
                    # already returns rows sorted by factor level (dplyr group_by
                    # sorts on the grouping keys), and subsetting preserves that, so
                    # the natural row order is the chart's legend order.
                    proportions <- (private$.countVec(facet_data) / facet_total) * 100

                    # Create breakdown showing all categories within this facet.
                    # Aggregated counts are doubles when a numeric weight
                    # variable is used, so format with .fmtCount() rather than %d (sprintf
                    # "%d" errors on non-integer doubles).
                    category_breakdown <- paste(
                        sprintf("%s %s: %s%% (n=%s)",
                               groups_var_safe,
                               facet_data[[groups_var]],
                               private$.fmtShare(proportions),
                               private$.fmtCount(private$.countVec(facet_data))),
                        collapse = "; "
                    )

                    # Find the dominant category within this facet
                    dom <- private$.dominantPhrase(facet_data[[groups_var]], proportions)

                    summary_parts[[facet_level]] <- if (dom$tied) {
                        .pasteT(
                            .("<b>Among {facetVar} {facetLevel}</b> (n={n}): {breakdown} \u2192 <i>{groupsVar} {domLabel} are tied for the largest share ({pct}%)</i>"),
                            facetVar = facet_var_safe,
                            facetLevel = facet_level,
                            n = private$.fmtCount(facet_total),
                            breakdown = category_breakdown,
                            groupsVar = groups_var_safe,
                            domLabel = dom$label,
                            pct = private$.fmtShare(dom$value)
                        )
                    } else {
                        # module audit 2026-12-07 [LOW]: "predominates" was written for any untied
                        # largest category (34% of a three-way split), against the panel's own
                        # ">60% suggests predominance"; neutral wording as in the unfaceted branch.
                        .pasteT(
                            .("<b>Among {facetVar} {facetLevel}</b> (n={n}): {breakdown} \u2192 <i>{groupsVar} {domLabel} is the largest share ({pct}%)</i>"),
                            facetVar = facet_var_safe,
                            facetLevel = facet_level,
                            n = private$.fmtCount(facet_total),
                            breakdown = category_breakdown,
                            groupsVar = groups_var_safe,
                            domLabel = dom$label,
                            pct = private$.fmtShare(dom$value)
                        )
                    }
                }

                n_facet_groups <- length(unique(plotdata[[facet_var]]))
                overall_sample_txt <- if (is_weighted) {
                    .pasteT(
                        .("{total} weighted units showing {groupsVar} distribution across {nFacets} {facetVar} groups."),
                        total = private$.fmtCount(total_cases),
                        groupsVar = groups_var_safe,
                        nFacets = n_facet_groups,
                        facetVar = facet_var_safe
                    )
                } else {
                    .pasteT(
                        .("{total} cases showing {groupsVar} distribution across {nFacets} {facetVar} groups."),
                        total = private$.fmtCount(total_cases),
                        groupsVar = groups_var_safe,
                        nFacets = n_facet_groups,
                        facetVar = facet_var_safe
                    )
                }
                clinical_note_txt <- if (is_weighted) {
                    .pasteT(
                        .("Compare how {groupsVar} patterns differ between {facetVar} groups. Each square represents a fixed proportion of weighted units."),
                        groupsVar = groups_var_safe,
                        facetVar = facet_var_safe
                    )
                } else {
                    .pasteT(
                        .("Compare how {groupsVar} patterns differ between {facetVar} groups. Each square represents a fixed proportion of cases."),
                        groupsVar = groups_var_safe,
                        facetVar = facet_var_safe
                    )
                }

                summary_text <- paste0(
                    "<b> ", .pasteT(.("Waffle Chart Summary by {facetVar}:"), facetVar = facet_var_safe), "</b><br><br>",
                    paste(summary_parts, collapse = "<br><br>"),
                    "<br><br><b> ", .("Overall Sample:"), "</b> ", overall_sample_txt,
                    "<br><br><b> ", .("Clinical Note:"), "</b> ", clinical_note_txt
                )

            } else {
                # Simple summary
                proportions <- (private$.countVec(plotdata) / total_cases) * 100
                dom <- private$.dominantPhrase(plotdata[[groups_var]], proportions)
                max_prop_idx <- which.max(proportions)
                dominant_category <- dom$label
                max_proportion <- dom$value

                # Create simple breakdown (counts are doubles for weighted data, so
                # format with .fmtCount() rather than %d to avoid a sprintf crash).
                breakdown_list <- paste(
                    sprintf("%s: %s%% (n=%s)",
                           plotdata[[groups_var]],
                           private$.fmtShare(proportions),
                           private$.fmtCount(private$.countVec(plotdata))),
                    collapse = ", "
                )

                total_str <- private$.fmtCount(total_cases)
                max_prop_str <- private$.fmtShare(max_proportion)
                max_n_str <- private$.fmtCount(private$.countVec(plotdata)[max_prop_idx])

                sample_line <- if (is_weighted) {
                    .pasteT(
                        .("The sample contains {total} weighted units distributed as: {breakdown}."),
                        total = total_str,
                        breakdown = breakdown_list
                    )
                } else {
                    .pasteT(
                        .("The sample contains {total} cases distributed as: {breakdown}."),
                        total = total_str,
                        breakdown = breakdown_list
                    )
                }

                key_finding_line <- if (dom$tied && is_weighted) {
                    .pasteT(
                        .("{cat} are tied for the largest proportion ({pct}% of weighted units)."),
                        cat = dominant_category,
                        pct = max_prop_str
                    )
                } else if (dom$tied) {
                    .pasteT(
                        .("{cat} are tied for the largest proportion ({pct}% of cases)."),
                        cat = dominant_category,
                        pct = max_prop_str
                    )
                } else if (is_weighted) {
                    .pasteT(
                        .("{cat} represents the largest proportion ({pct}% of weighted units)."),
                        cat = dominant_category,
                        pct = max_prop_str
                    )
                } else {
                    .pasteT(
                        .("{cat} represents the largest proportion ({pct}% of cases)."),
                        cat = dominant_category,
                        pct = max_prop_str
                    )
                }

                report_sentence <- if (dom$tied && is_weighted) {
                    .pasteT(
                        .("Distribution analysis revealed {cat} as the most frequent categories, tied ({pct}%, n={n} each) in our sample of {total} weighted units."),
                        cat = dominant_category,
                        pct = max_prop_str,
                        n = max_n_str,
                        total = total_str
                    )
                } else if (dom$tied) {
                    .pasteT(
                        .("Distribution analysis revealed {cat} as the most frequent categories, tied ({pct}%, n={n} each) in our sample of {total} cases."),
                        cat = dominant_category,
                        pct = max_prop_str,
                        n = max_n_str,
                        total = total_str
                    )
                } else if (is_weighted) {
                    .pasteT(
                        .("Distribution analysis revealed {cat} as the most frequent category ({pct}%, n={n}) in our sample of {total} weighted units."),
                        cat = dominant_category,
                        pct = max_prop_str,
                        n = max_n_str,
                        total = total_str
                    )
                } else {
                    .pasteT(
                        .("Distribution analysis revealed {cat} as the most frequent category ({pct}%, n={n}) in our sample of {total} cases."),
                        cat = dominant_category,
                        pct = max_prop_str,
                        n = max_n_str,
                        total = total_str
                    )
                }

                summary_text <- paste0(
                    "<b> ", .("Waffle Chart Summary:"), "</b><br><br>\n",
                    sample_line, "<br><br>\n",
                    "<b>", .("Key Finding:"), "</b> ", key_finding_line, "<br><br>\n",
                    "<b> ", .("Report Template:"), "</b><br>\n",
                    "<i>\"", report_sentence, "\"</i>"
                )
            }

            return(summary_text)
        },
        
        .generateExplanation = function() {
            # Generate detailed methodology explanation for waffle charts
            explanation <- paste0(
                "<b>", .("Waffle Chart Methodology"), "</b><br><br>",

                "<b>", .("What is a Waffle Chart?"), "</b><br>",
                .("A waffle chart is a visual representation of categorical data using a grid of colored squares, where each square represents a fixed proportion of the total sample. The chart typically uses a 10\u00d710 grid (100 squares) to represent percentages intuitively."),
                "<br><br>",

                "<b>", .("Clinical Applications:"), "</b><br>",
                "\u2022 <b>", .("Disease Classification:"), "</b> ", .("Show distribution of tumor grades, cancer stages, or pathological subtypes"), "<br>",
                "\u2022 <b>", .("Treatment Outcomes:"), "</b> ", .("Display response rates (complete/partial/no response) across patient cohorts"), "<br>",
                "\u2022 <b>", .("Demographic Analysis:"), "</b> ", .("Present patient characteristics, risk factors, or comorbidity patterns"), "<br>",
                "\u2022 <b>", .("Quality Metrics:"), "</b> ", .("Visualize compliance rates, diagnostic accuracy, or safety outcomes"), "<br><br>",

                "<b>", .("Advantages and Trade-offs vs. Other Charts:"), "</b><br>",
                "\u2022 <b>", .("Intuitive Interpretation:"), "</b> ", .("Each square = 1% (exact Hamilton largest-remainder apportionment to 100 squares per panel) makes proportions easy to count"), "<br>",
                "\u2022 <b>", .("Part-to-Whole Clarity:"), "</b> ", .("Often easier to read than circular pie charts for estimating percentages"), "<br>",
                "\u2022 <b>", .("Category Count Trade-off:"), "</b> ", .("Best suited to 2\u20135 categories; prefer a horizontal bar chart when there are many categories or when fine quantitative comparisons are required"), "<br>",
                "\u2022 <b>", .("Visual Impact:"), "</b> ", .("Effective for presentations and publications"), "<br><br>",

                "<b>", .("Statistical Considerations:"), "</b><br>",
                "\u2022 <b>", .("Sample Size (rule of thumb):"), "</b> ", .("For independent case frequencies, proportions are generally more stable at n\u226530; when n<100 each case spans multiple squares, so always report exact counts alongside the 100-square grid. Sample-size guidance applies to case frequencies only. Normalized weights do not determine the number of patients."), "<br>",
                "\u2022 <b>", .("Category Balance (convention):"), "</b> ", .("Visual separation is clearest when no single category exceeds ~80%"), "<br>",
                "\u2022 <b>", .("Precision:"), "</b> ", .("Each square represents 1% of its panel (rounded via largest-remainder apportionment so every panel totals exactly 100 squares)"), "<br>",
                "\u2022 <b>", .("Statistical Testing:"), "</b> ", .("Chi-square or Fisher's exact tests (outside this chart) can formally evaluate proportion differences"), "<br><br>",

                "<b>", .("Interpretation Conventions (informal rules of thumb):"), "</b><br>",
                "\u2022 <b>", .("Dominant Patterns:"), "</b> ", .("As a descriptive convention, a category >60% suggests predominance"), "<br>",
                "\u2022 <b>", .("Balanced Distributions:"), "</b> ", .("For 3 or more categories (k\u22653), no category >40% indicates a relatively spread distribution (not applicable to binary variables, where the larger category is always \u226550%)"), "<br>",
                "\u2022 <b>", .("Rare Categories:"), "</b> ", .("Three distinct floors apply \u2014 a category whose share within its panel rounds to zero squares under Hamilton largest-remainder apportionment (typically <0.5%, and occasionally up to ~0.9% when several other categories have larger remainders) is NOT DRAWN in that panel; a category with fewer than 5 cases has high sampling uncertainty; and a category under 5% is drawn but may still represent a clinically important subgroup worth reporting explicitly in text"), "<br>",
                "\u2022 <b>", .("Comparative Analysis:"), "</b> ", .("Use faceting to compare across patient groups or time periods (each panel is scaled independently to 100 squares, with per-panel n shown on each strip)"), "<br><br>",

                "<b>", .("Best Practices for Clinical Research:"), "</b><br>",
                "\u2022 ", .("Use clear, standardized category labels (e.g., 'Grade 1', 'Grade 2', 'Grade 3')"), "<br>",
                "\u2022 ", .("Choose colorblind-friendly palettes for accessibility"), "<br>",
                "\u2022 ", .("Include sample sizes and confidence intervals when reporting"), "<br>",
                "\u2022 ", .("Consider combining rare categories (<5 cases) for statistical stability"), "<br>",
                "\u2022 ", .("Always report exact percentages and counts alongside visual representation")
            )

            return(explanation)
        },
        
        
        # Show the held notices and clear the previous run's panels.
        .startRun = function() {
            private$.checking <- FALSE
            private$.renderNotices()
            for (id in c("todo", "analysisSummary", "methodExplanation"))
                self$results[[id]]$setContent("<div></div>")
        },

        .run = function() {
            private$.noticeList <- list()
            if (is.null(self$options$groups)) {
                private$.startRun()
                todo <- paste0(
                    "<div style='background: rgba(138, 155, 172, 0.06); color: inherit; ",
                    "padding: 30px; border-radius: 8px; border: 1px solid rgba(138, 155, 172, 0.35); ",
                    "margin: 20px 0; '>",

                    "<h2 style='margin-top: 0; font-size: 24px; font-weight: bold; color: inherit;'> ",
                    .("Welcome to Waffle Charts"), "</h2>",

                    "<p style='font-size: 15px; line-height: 1.6; margin: 15px 0; color: inherit;'>",
                    .("Create professional waffle charts to visualize categorical distributions using colored squares in a grid format."),
                    "</p>",

                    "<h3 style='font-size: 18px; margin-top: 20px; margin-bottom: 10px; color: inherit;'> ",
                    .("Getting Started:"), "</h3>",
                    "<ol style='font-size: 14px; line-height: 1.8; margin-left: 20px; color: inherit;'>",
                    "<li><strong>", .("Required:"), "</strong> ", .("Select a <strong>Groups</strong> variable (categorical)"), "</li>",
                    "<li><strong>", .("Optional:"), "</strong> ", .("Add <strong>Counts</strong> variable for weighted data"), "</li>",
                    "<li><strong>", .("Optional:"), "</strong> ", .("Use <strong>Facet By</strong> to compare across subgroups"), "</li>",
                    "</ol>",

                    "<h3 style='font-size: 18px; margin-top: 20px; margin-bottom: 10px; color: inherit;'> ",
                    .("Clinical Examples:"), "</h3>",
                    "<ul style='font-size: 14px; line-height: 1.8; margin-left: 20px; color: inherit;'>",
                    "<li>", .("Tumor grade distribution (G1/G2/G3)"), "</li>",
                    "<li>", .("Treatment response rates (Complete/Partial/None)"), "</li>",
                    "<li>", .("Risk category proportions (Low/Medium/High)"), "</li>",
                    "</ul>",

                    "<p style='font-size: 14px; margin-top: 20px; padding: 10px; ",
                    "background: rgba(33, 144, 255, 0.11); color: inherit; border-left: 3px solid #0066cc; '>",
                    "<strong> ", .("Tip:"), "</strong> ",
                    .("Each square represents 1% of your sample, making percentages immediately clear."),
                    "</p>",
                    "</div>"
                )
                self$results$todo$setContent(todo)
                private$.cached_plot <- NULL
                return()
            }

            # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
            #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
            private$.checking <- TRUE
            private$.requireData(self$data)

            # Validate inputs before processing. The rejection itself carries the message:
            # jamovi shows it as the analysis's error state, so it is not also written into
            # the todo panel (that showed the user the same message twice; check-module
            # 2026-11-27, notices guide section 13.6). The handler only drops the cached plot,
            # then re-raises the original condition.
            tryCatch({
                private$.validateInputs()
            }, error = function(e) {
                private$.cached_plot <- NULL
                stop(e)
            })

            # Performance optimization: prepare data and options with caching
            mydata <- private$.prepareData()
            # Side effect only: refreshes the option hash and clears the plot/palette
            # caches when an option changed. The returned value is unused, and binding
            # it to `options` shadowed base::options() for the rest of .run().
            invisible(private$.prepareOptions())

            private$.requireData(mydata)
            if (self$options$showSummaries || self$options$showExplanations)   # may refuse; cached for below
                private$.getAggregate(mydata, private$.optVar("groups"), private$.optVar("facet"), private$.optVar("counts"))
            private$.startRun()

            # Generate analysis summary and explanations if requested
            if (self$options$showSummaries || self$options$showExplanations) {
                groups_var <- private$.optVar("groups")
                facet_var <- private$.optVar("facet")
                counts_var <- private$.optVar("counts")
                
                plotdata <- private$.getAggregate(mydata, groups_var, facet_var, counts_var)
                total_cases <- sum(private$.countVec(plotdata))
                is_weighted <- !is.null(counts_var)

                # Generate summary if requested
                if (self$options$showSummaries) {
                    summary_content <- private$.generateSummary(plotdata, groups_var, facet_var, total_cases, is_weighted)
                    if (is_weighted) {
                        weight_note <- .fmt(
                            .("{rows} rows contributed {units} weighted units. In this summary, n denotes the sum of weights. It counts observations only for frequency data."),
                            rows = private$.fmtCount(nrow(mydata)),
                            units = private$.fmtCount(total_cases))
                        summary_content <- paste0("<p>", weight_note, "</p>", summary_content)
                    }
                    self$results$analysisSummary$setContent(summary_content)
                }
                
                # Generate explanation if requested
                if (self$options$showExplanations) {
                    explanation_content <- private$.generateExplanation()
                    self$results$methodExplanation$setContent(explanation_content)
                }
            }
            
            todo <- paste0(
                "<br> ",
                .("Waffle chart created successfully. Enable 'Analysis summary' or 'Explanations' in Output Options for detailed interpretations."),
                "<br><hr>"
            )
            self$results$todo$setContent(todo)
        },

        .plot = function(image, ...) {
            if (is.null(self$options$groups))
                return(FALSE)

            # Performance optimization: use prepared data and check cache
            if (private$.canUseCache()) {
                if (!is.null(private$.cached_plot)) {
                    print(private$.cached_plot)
                    return(TRUE)
                }
            }

            # Re-validate without mutating notices or results during rendering.
            old_suppress <- private$.suppress_notices
            private$.suppress_notices <- TRUE
            on.exit(private$.suppress_notices <- old_suppress, add = TRUE)
            private$.validateInputs()
            mydata <- private$.prepareData()

            private$.requireData(mydata)

            groups_var <- private$.optVar("groups")
            facet_var <- private$.optVar("facet")
            counts_var <- private$.optVar("counts")
            if (is.null(groups_var)) return(FALSE)

            # Use consolidated data aggregation helper (memoized: .run() already
            # built this aggregate when the summary panel is on)
            private$.checkpoint(flush = FALSE)
            plotdata <- private$.getAggregate(mydata, groups_var, facet_var, counts_var)

            # Calculate values for caption using helper method
            total_cases <- sum(private$.countVec(plotdata))
            is_weighted <- !is.null(counts_var)
            caption_text <- private$.generateCaption(plotdata, total_cases, is_weighted, facet_var)

            # Compute exact integer 100-square Hamilton apportionment per panel (or
            # overall when unfaceted) so every panel draws exactly 100 squares and is
            # immune to waffle:::StatWaffle's IEEE 754 as.integer(values * 100)
            # truncation bug (which turned 29%, 57%, 58% into 28, 56, 57 squares).
            plot_df <- as.data.frame(plotdata)
            square_col <- "squares"
            while (square_col %in% names(plot_df)) square_col <- paste0(".", square_col)
            if (!is.null(facet_var) && facet_var != "" && facet_var %in% names(plot_df)) {
                plot_df[[square_col]] <- integer(nrow(plot_df))
                for (flv in unique(plot_df[[facet_var]])) {
                    idx <- which(plot_df[[facet_var]] == flv)
                    plot_df[[square_col]][idx] <- private$.apportionSquares(private$.countVec(plot_df)[idx], 100L)
                }
            } else {
                plot_df[[square_col]] <- private$.apportionSquares(private$.countVec(plot_df), 100L)
            }

            # Get group levels and map palette explicitly by level name so colors
            # remain consistent across panels even if a category rounds to 0 squares.
            group_levels <- if (is.factor(plot_df[[groups_var]])) {
                levels(plot_df[[groups_var]])
            } else {
                as.character(unique(plot_df[[groups_var]]))
            }
            n_groups <- length(group_levels)

            # Generate color palette using cached method
            sel_palette <- private$.generateColorPalette(n_groups)
            named_palette <- stats::setNames(sel_palette, group_levels)

            # Create base plot (values = exact integer squares summing to 100 per panel)
            p <- ggplot2::ggplot(
                plot_df,
                ggplot2::aes(
                    fill = !!rlang::sym(groups_var),
                    values = .data[[square_col]]
                )
            ) +
                waffle::geom_waffle(
                    n_rows = self$options$rows,
                    size = 0.5,
                    color = "white",
                    flip = self$options$flip,
                    make_proportional = FALSE
                ) +
                ggplot2::scale_fill_manual(
                    values = named_palette,
                    drop = FALSE,
                    name = if (self$options$legendtitle != '')
                        self$options$legendtitle
                    else
                        groups_var
                ) +
                ggplot2::coord_equal() +
                ggplot2::theme_minimal()

            # Add labels in specific order
            if (!is.null(facet_var) && facet_var %in% names(plotdata)) {
                # Exact per-panel Hamilton apportionment normalises EACH panel to 100
                # squares, so put the per-panel n on each strip label.
                panel_n <- tapply(private$.countVec(plotdata), plotdata[[facet_var]], sum,
                                  na.rm = TRUE)
                panel_n <- panel_n[!is.na(panel_n)]
                panel_labels <- stats::setNames(
                    sprintf("%s (n=%s)", names(panel_n), private$.fmtCount(panel_n)),
                    names(panel_n))

                p <- p +
                    ggplot2::labs(
                        tag = facet_var,  # Facet variable name
                        caption = caption_text
                    ) +
                    ggplot2::facet_wrap(
                        ggplot2::vars(!!rlang::sym(facet_var)),
                        ncol = min(length(panel_n), 4L),
                        strip.position = "bottom",
                        labeller = ggplot2::as_labeller(panel_labels)
                    )
            } else {
                p <- p + ggplot2::labs(caption = caption_text)
            }

            # "Chart Title" goes where the UI label and the roxygen say it goes: the top.
            # It used to be pasted onto the front of the caption, so it rendered at the
            # BOTTOM in bold caption styling, glued to the statistics line, while the
            # plot.title theme block below was dead code.
            if (!is.null(self$options$mytitle) && nzchar(self$options$mytitle))
                p <- p + ggplot2::labs(title = self$options$mytitle)

            # Handle legend
            if (!self$options$show_legend) {
                p <- p + ggplot2::theme(legend.position = "none")
            }

            # Apply final theme adjustments with enhanced professional styling
            p <- p + ggplot2::theme(
                plot.title = ggplot2::element_text(
                    hjust = 0.5,
                    size = 16,
                    face = "bold",
                    margin = ggplot2::margin(b = 20)
                ),
                plot.caption = ggplot2::element_text(
                    size = 11,
                    hjust = 0.5,
                    face = "bold",
                    margin = ggplot2::margin(t = 25)
                ),
                plot.tag = ggplot2::element_text(
                    size = 14,
                    face = "bold",
                    hjust = 0.5
                ),
                plot.tag.position = "top",
                legend.position = if(self$options$show_legend) "right" else "none",
                legend.title = ggplot2::element_text(
                    size = 12,
                    face = "bold"
                ),
                legend.text = ggplot2::element_text(
                    size = 10
                ),
                legend.margin = ggplot2::margin(l = 20),
                strip.background = ggplot2::element_rect(
                    fill = "grey95",
                    color = "grey85",
                    linewidth = 0.5
                ),
                strip.text = ggplot2::element_text(
                    size = 12,
                    face = "bold",
                    margin = ggplot2::margin(b = 10, t = 10)
                ),
                panel.grid = ggplot2::element_blank(),
                axis.text = ggplot2::element_blank(),
                axis.title = ggplot2::element_blank(),
                panel.background = ggplot2::element_rect(
                    fill = "white",
                    color = NA
                ),
                plot.background = ggplot2::element_rect(
                    fill = "white",
                    color = NA
                )
            )

            # Cache the plot and return
            private$.cached_plot <- p
            print(p)
            TRUE
        },

        # Hardened syntax-pane option serializer: drops undeclared option names
        # (from saved .omv/.omt files) and list values, and escapes all character
        # scalars via encodeString() so no option value can break out of quotes.
        .sourcifyOption = function(option) {
            if (identical(option$name, "data"))
                return("data = data")
            if (!option$name %in% names(formals(jwaffle)))
                return("")
            value <- option$value
            if (is.list(value))
                return("")
            if (is.character(value)) {
                if (length(value) != 1L || is.na(value) || !nzchar(value) ||
                    identical(value, option$default))
                    return("")
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            super$.sourcifyOption(option)
        }
    ), # End of private list
    public = list(
        #' @description
        #' Generate R source code for jwaffle analysis
        #' @return Character string with R syntax for reproducible analysis
        asSource = function() {
            groups <- self$options$groups

            if (is.null(groups) || !is.character(groups) ||
                length(groups) != 1L || is.na(groups) || !nzchar(groups))
                return('')

            # Route every option through the hardened private$.sourcifyOption()
            # so undeclared option names and list values are dropped and every
            # character scalar (variable names, free-text titles, or coerced
            # strings from a saved .omv/.omt) is properly escaped.
            args <- character(0)
            for (option in private$.options$options) {
                if (identical(option$name, 'data'))
                    next
                as <- private$.sourcifyOption(option)
                if (!identical(as, ''))
                    args <- c(args, as)
            }

            # Get package name dynamically
            pkg_name <- utils::packageName()
            if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

            # Build complete function call
            paste0(pkg_name, '::jwaffle(\n    data = data,\n    ',
                   paste(args, collapse = ',\n    '), ')')
        }
    ) # End of public list
)
