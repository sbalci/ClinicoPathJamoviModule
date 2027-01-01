#' @title Outlier Detection with easystats
#' 
#' @description
#' Advanced outlier detection using multiple statistical methods from the easystats performance package.
#' This function screens data using univariate methods (Z-scores, IQR, empirical intervals),
#' multivariate methods (Mahalanobis distance, MCD, ICS, OPTICS, LOF), and composite scoring across multiple algorithms.
#' Use flags to guide review of source records and the study context before any exclusion.
#'
#' @details
#' The outlier detection module supports four main categories of methods:
#' 
#' **Univariate Methods:**
#' - **Robust Z-Score (MAD-based):** Uses median absolute deviation for robust standardization
#' - **Standard Z-Score:** Classical z-score based on mean and standard deviation
#' - **Interquartile Range (IQR):** Tukey's method using quartiles and IQR multiplier
#' - **Equal-Tailed Interval (ETI):** Empirical quantiles with equal tail probabilities
#' - **Highest Density Interval (HDI):** Short interval covering the requested share of the data
#' 
#' **Multivariate Methods:**
#' - **Mahalanobis Distance:** Classical multivariate distance accounting for covariance
#' - **Robust Mahalanobis Distance:** Orthogonalized Gnanadesikan-Kettenring (OGK) robust distance (Maronna & Zamar, 2002)
#' - **Minimum Covariance Determinant (MCD):** Robust covariance estimation via MASS::cov.mcd (75 percent central subset; resists up to ~25 percent contamination)
#' - **OPTICS Clustering:** Density-based clustering approach
#' - **Local Outlier Factor (LOF):** Local density deviation method
#' 
#' \strong{Composite Methods:} Combine multiple algorithms for robust detection with adjustable thresholds
#' 
#' \strong{All Methods:} Comprehensive analysis using all available techniques
#'
#' @section Method Selection Guidelines:
#' - **Univariate:** When analyzing variables independently, simple interpretation needed
#' - **Multivariate:** When variable relationships matter, detecting complex outlier patterns
#' - **Composite:** When robust detection across different data patterns is needed
#' - **All:** For comprehensive analysis and method comparison
#'
#' @section Default screening settings:
#' - **Z-Score:** 3.29 (about 0.1 percent in both tails combined for a standard normal variable)
#' - **IQR Multiplier:** 1.7 (more conservative than Tukey's 1.5)
#' - **Interval Level:** 0.999 (target coverage of 99.9 percent for interval methods)
#' - **Composite Threshold:** 0.5 (outliers detected by 50 percent or more of methods)
#'
#' @section Clinical Applications:
#' - **Laboratory Data:** CBC, chemistry panels, liver function tests
#' - **Anthropometric Data:** Height, weight, BMI measurements
#' - **Physiological Data:** Blood pressure, heart rate, temperature
#' - **Biomarker Data:** Protein levels, genetic markers, metabolites
#' - **Quality Control:** Data entry errors, instrument malfunctions
#'
#' @section Output Components:
#' - **Outlier Table:** Detailed results with outlier scores and classifications
#' - **Method Comparison:** Performance across different detection algorithms
#' - **Exclusion Summary:** Recommendations for data cleaning procedures
#' - **Visualization:** Plots showing outlier patterns and distributions
#' - **Interpretation:** Detailed guidance on results and methodology
#'
#' @section Statistical Considerations:
#' - **Sample Size:** Small samples can limit or prevent detection.
#' - **Distribution:** Skewness and ties can change the rate of flags even for robust methods.
#' - **Missing Data:** Complete cases analysis performed automatically
#' - **Correlations:** Multivariate methods account for variable relationships
#' - **Sampling:** Fitting the rules on all complete cases may flag more or fewer rows than a subsample.
#'
#' @section References:
#' - Ludecke, D., Ben-Shachar, M., Patil, I., Waggoner, P., & Makowski, D. (2021). 
#'   performance: An R Package for Assessment, Comparison and Testing of Statistical Models. 
#'   Journal of Open Source Software, 6(60), 3139. https://doi.org/10.21105/joss.03139
#' - Rousseeuw, P. J., & Hubert, M. (2018). Anomaly detection by robust statistics. 
#'   Wiley Interdisciplinary Reviews: Data Mining and Knowledge Discovery, 8(2), e1236.
#' - Breunig, M. M., Kriegel, H. P., Ng, R. T., & Sander, J. (2000). LOF: identifying 
#'   density-based local outliers. ACM sigmod record, 29(2), 93-104.
#' - Maronna, R. A., & Zamar, R. H. (2002). Robust estimates of location and dispersion
#'   for high-dimensional datasets. Technometrics, 44(4), 307-317.
#' - Rousseeuw, P. J., & Van Zomeren, B. C. (1990). Unmasking multivariate outliers and
#'   leverage points. Journal of the American Statistical Association, 85(411), 633-639.
#'
#' @examples
#' \dontrun{
#' # All examples use the 250-row `histopathology` dataset bundled with the module.
#' data(histopathology)
#'
#' # Example 1: univariate outlier detection on a single lab-style measurement
#' outlierdetection(
#'   data = histopathology,
#'   vars = c("Age", "MeasurementA", "MeasurementB"),
#'   method_category = "univariate",
#'   univariate_methods = "zscore_robust",
#'   zscore_threshold = 3.29,
#'   show_outlier_table = TRUE
#' )
#'
#' # Example 2: multivariate detection across correlated measurements.
#' # NOTE: multivariate_methods = "mahalanobis_robust" computes Orthogonalized
#' # Gnanadesikan-Kettenring (OGK) robust distances (Maronna & Zamar, 2002) in
#' # base R. "mcd" is routed through MASS::cov.mcd (a recommended package).
#' outlierdetection(
#'   data = histopathology,
#'   vars = c("MeasurementA", "MeasurementB", "OverallTime"),
#'   method_category = "multivariate",
#'   multivariate_methods = "mahalanobis",
#'   show_method_comparison = TRUE,
#'   show_exclusion_summary = TRUE
#' )
#'
#' # Example 3: composite detection (the default category).
#' # In this category the Z-score threshold and IQR multiplier below are passed
#' # through to the individual methods.
#' outlierdetection(
#'   data = histopathology,
#'   vars = c("Age", "OverallTime", "MeasurementA"),
#'   method_category = "composite",
#'   composite_threshold = 0.6,
#'   zscore_threshold = 3.0,
#'   iqr_multiplier = 1.5,
#'   show_outlier_table = TRUE,
#'   show_interpretation = TRUE
#' )
#'
#' # Example 4: every method that is available in this installation.
#' # Techniques whose optional packages are absent are reported in Analysis
#' # Messages and left out of the composite rather than failing the run.
#' outlierdetection(
#'   data = histopathology,
#'   vars = c("Age", "MeasurementA", "MeasurementB"),
#'   method_category = "all",
#'   show_method_comparison = TRUE,
#'   show_exclusion_summary = TRUE
#' )
#' }
#'
#' @seealso
#' \code{\link[performance]{check_outliers}} for the underlying outlier detection functions
#' 
#' @keywords outlier detection, data quality, clinical research, statistical analysis
#' @concept data preprocessing
#' @concept quality control
#' @concept robust statistics
#' @concept multivariate analysis
#' 
#' @return A jamovi analysis object containing outlier detection results with tables, 
#'         plots, and interpretation based on selected options
#'
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom ggplot2 ggplot aes labs theme_minimal theme element_text
#' @importFrom ggplot2 geom_point geom_hline position_jitter
#' @importFrom performance check_outliers
#' @importFrom dbscan optics lof
#
# Every other call in this file is fully namespaced (htmltools::, stats::,
# base::), so no further @importFrom tags: the ones that used to sit here
# (magrittr %>%, dplyr mutate/row_number, htmltools HTML, stringr str_to_title)
# named symbols the file never uses and only fed the module-wide
# import-collision warnings.
outlierdetectionClass <- if (requireNamespace("jmvcore")) R6::R6Class("outlierdetectionClass",
    inherit = outlierdetectionBase,
    public = list(
        #' @description Validate the R selection before loading columns.
        #' @param noThrow Whether initialization errors are stored in the results.
        init = function(noThrow = FALSE) {
            if (identical(self$status, "none"))
                private$.data <- .descriptivesInput(private$.data, self$options)
            super$init(noThrow = noThrow)
        }
    ),
    private = list(
        
        .messages = list(),
        .warningsBlocks = list(),

        # Syntax pane: jmvcore's default .sourcifyOption() interpolates OptionVariables
        # unescaped and quotes strings without escaping, and options from .omv/.omt
        # files reach asSource() unchecked. Allow-list declared options, drop lists
        # and unexpected types, and encode vars/character scalars with encodeString().
        .sourcifyOption = function(option) {
            if (!option$name %in% c("data", names(formals(outlierdetection))))
                return("")
            if (option$name == "data")
                return("data = data")
            value <- option$value
            if (is.list(value))
                return("")
            if (option$name == "vars") {
                if (!is.character(value) || length(value) == 0L || anyNA(value))
                    return("")
                vals <- vapply(value, encodeString, character(1), quote = '"')
                if (length(vals) == 1L)
                    return(paste0("vars = ", vals))
                return(paste0("vars = c(", paste(vals, collapse = ", "), ")"))
            }
            if (is.character(value)) {
                if (length(value) != 1L || is.na(value) || identical(value, option$default))
                    return("")
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            if ((is.numeric(value) || is.logical(value)) && length(value) == 1L && !is.na(value))
                return(super$.sourcifyOption(option))
            ""
        },

        # Read an option that may not be present in the compiled .h.R yet.
        # jmvcore's `$` ERRORS on an undeclared option rather than returning NULL,
        # so a newly added option would crash every run until jmvtools::prepare()
        # regenerates the header. Fall back to the documented default instead.
        .optionOr = function(name, fallback) {
            val <- tryCatch(self$options[[name]], error = function(e) NULL)
            if (is.null(val) || (length(val) == 1 && is.na(val))) fallback else val
        },

        # Return a validated 32-bit integer seed (default 123L when unset).
        # Guards both subsampling and randomized detectors against NA or
        # values exceeding .Machine$integer.max (2147483647).
        .validSeed = function() {
            seed_val <- self$options$seed
            if (is.null(seed_val))
                return(123L)
            if (!is.numeric(seed_val) || length(seed_val) != 1L ||
                !is.finite(seed_val) || seed_val < 1 || seed_val > .Machine$integer.max) {
                jmvcore::reject(
                    .("Random seed must be a finite integer between 1 and 2147483647."),
                    code = "invalid_seed"
                )
            }
            as.integer(seed_val)
        },

        # Share of the non-missing values held by the most frequent value.
        .tiedShare = function(x) {
            x <- x[!is.na(x)]
            if (length(x) == 0L) return(0)
            max(tabulate(match(x, unique(x)))) / length(x)
        },

        # A percentage rounded to two decimals, never "0" for a non-zero count
        # (1 of 20001 rows used to print as "0% of observations").
        .fmtRate = function(k, n) {
            r <- round(100 * k / n, 2)
            if (k > 0 && r == 0) "&lt;0.01" else r
        },

        .accumulateMessage = function(msg, type = "WARNING") {
            private$.messages[[length(private$.messages) + 1L]] <- list(
                type = type,
                content = msg
            )
        },

        # Accumulate a structured notice (validation finding, sampling notice,
        # error) for native jmvcore::Notice rendering.
        .addNotice = function(type, title = "", content = "") {
            private$.warningsBlocks[[length(private$.warningsBlocks) + 1L]] <- list(
                type = type,
                title = title,
                content = content
            )
        },

        .resetMessages = function() {
            private$.messages <- list()
            private$.warningsBlocks <- list()
        },

        # Render all accumulated notices through the shared native Notice
        # channel. Safe to call from early-return paths.
        .renderWarnings = function() {
            .renderNativeNotices(
                self,
                c(private$.warningsBlocks, private$.messages),
                default_type = "WARNING"
            )
        },

        .createHTMLSection = function(title, content, style = "info", icon = NULL) {
            # Helper function to create consistent HTML sections
            styles <- list(
                info = "background-color: rgba(33, 152, 239, 0.13); color: inherit;",
                neutral = "background-color: rgba(88, 88, 88, 0.06); color: inherit;"
            )

            icon_html <- if (!is.null(icon)) paste0(icon, " ") else ""

            paste0(
                "<div style='", styles[[style]], " padding: 15px; border-radius: 8px; margin: 10px 0;'>",
                "<h4 style='margin-top: 0;'>", icon_html, title, "</h4>",
                content,
                "</div>"
            )
        },

        .init = function() {
            rows <- private$.exclusionRows()
            .layoutRows(self$results$exclusion_summary, names(rows), rows)
            private$.layoutMethodComparison()
            private$.layoutOutlierColumns()
        },

        # Flag columns of the methods the category combines, in the order of the results. A single
        # variable leaves out the multivariate methods.
        .combinedFlagColumns = function() {
            n_vars <- length(unique(self$options$vars))
            methods <- if (n_vars > 0L) switch(self$options$method_category,
                composite = c("zscore_robust", "iqr", "mahalanobis"),
                all = private$.allMethodSet()$methods)
            if (n_vars == 1L) methods <- intersect(methods, c("zscore_robust", "iqr", "ci"))
            all_columns <- private$.methodColumns()
            order <- c("zscore_robust", "iqr", "ci", "mahalanobis", "mcd", "ics", "optics", "lof", "mahalanobis_robust")
            names(all_columns)[match(intersect(order, methods), all_columns)]
        },

        # The options decide the columns of the flagged-observations table, so they are there from the start.
        .plannedOutlierColumns = function() {
            if (length(self$options$vars) == 0L) return(character(0))
            category <- self$options$method_category
            all_columns <- private$.methodColumns()
            flags <- switch(category,
                univariate = names(all_columns)[match(self$options$univariate_methods, all_columns)],
                multivariate = names(all_columns)[match(self$options$multivariate_methods, all_columns)],
                private$.combinedFlagColumns())
            c("Row", rbind(sub("^Outlier_", "Distance_", flags), flags), "Proportion_Outlier",
              if (category != "multivariate") "Driven by")
        },

        .layoutOutlierColumns = function() {
            for (raw_col in private$.plannedOutlierColumns())
                self$results$outlier_table$addColumn(name = make.names(raw_col), title = private$.outlierColumnTitle(raw_col),
                    type = if (startsWith(raw_col, "Distance_") || raw_col == "Proportion_Outlier") "number"
                        else if (startsWith(raw_col, "Outlier_")) "integer" else "text")
        },

        .outlierColumnTitle = function(raw_col) {
            if (startsWith(raw_col, "Outlier_"))
                return(.pasteT(.("Flagged by {method}"), method = private$.methodTitle(raw_col)))
            if (startsWith(raw_col, "Distance_"))
                return(.pasteT(.("Score for {method}"),
                    method = private$.methodTitle(sub("^Distance_", "Outlier_", raw_col))))
            switch(raw_col, Row = .("Row"), "Driven by" = .("Driven by"),
                   Proportion_Outlier = .("Proportion flagged"), .descriptivesCellText(raw_col))
        },

        # One row per method the category combines.
        .layoutMethodComparison = function() {
            columns <- private$.combinedFlagColumns()
            .layoutRows(self$results$method_comparison, columns,
                        lapply(columns, function(x) list(method = private$.methodTitle(x))))
        },

        # Rows of the exclusion summary. The rate expected by chance has one only when the method has such a rate.
        .exclusionRows = function() {
            has_benchmark <- !is.null(private$.expected_flag_rate(length(unique(self$options$vars)))) ||
                private$.isClassicalMahalanobis()
            c(list(complete = list(metric = .("Complete Cases")),
                   outliers = list(metric = .("Outliers Detected")),
                   retained = list(metric = .("Observations Retained"))),
              if (has_benchmark) list(expected = list(metric = .("Expected by Chance (large normal sample)"))))
        },

        .isClassicalMahalanobis = function() {
            self$options$method_category == "multivariate" &&
                self$options$multivariate_methods == "mahalanobis"
        },

        .clearResultOutputs = function() {
            for (name in c("outlier_summary", "exclusion_recommendations", "interpretation"))
                self$results[[name]]$setContent(" ")
            for (nm in c("outlier_table", "method_comparison")) {
                tbl <- self$results[[nm]]
                .deleteTableRows(tbl)
                for (k in names(tbl$notes)) tbl$setNote(k, NULL)
            }
            # Hide the columns this run did not plan, so no header from an earlier method stays visible.
            ot <- self$results$outlier_table
            for (cn in setdiff(names(ot$columns), make.names(private$.plannedOutlierColumns()))) {
                ot$getColumn(cn)$setVisible(FALSE)
            }
            es <- self$results$exclusion_summary
            for (k in names(es$notes)) es$setNote(k, NULL)
            for (i in seq_len(es$rowCount)) {
                es$setRow(rowNo = i, values = list(count = "", pct = "", details = ""))
            }
        },

        # Clear the previous results, once a run is accepted or when the selection is incomplete.
        .startRun = function() {
            private$.clearResultOutputs()
            self$results$plot$setState(NULL)
            .renderNativeNotices(self, list())
        },

        .selectionReady = function() {
            # Check if required variables have been selected
            if (is.null(self$options$vars) || length(self$options$vars) == 0) {
                intro_msg <- paste0(
                    "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; margin: 20px 0; color: inherit;'><h3 style='margin-top: 0;'>",
                    .("Outlier Detection"),
                    "</h3><p><strong>",
                    .("Comprehensive outlier detection using easystats performance package"),
                    "</strong></p><p>",
                    .("Complements the ClinicoPath data quality analyses with established screening methods"),
                    "</p><h4>",
                    .("Required Variables:"),
                    "</h4><ol><li>",
                    .("<strong>Variables for Analysis:</strong> Select continuous variables to analyze for outliers"),
                    "</li></ol><h4>",
                    .("Detection Methods Available:"),
                    "</h4><ul><li>",
                    .("<strong>Univariate Methods:</strong> Z-scores (robust/standard), IQR, confidence intervals"),
                    "</li><li>",
                    .("<strong>Multivariate Methods:</strong> Mahalanobis distance (classical and robust), MCD, OPTICS, LOF; ICS is included under All methods"),
                    "</li><li>",
                    .("<strong>Composite Scoring:</strong> Combines multiple methods for robust detection"),
                    "</li><li>",
                    .("<strong>All Methods:</strong> Comprehensive analysis using all available techniques"),
                    "</li></ul><h4>",
                    .("Useful For:"),
                    "</h4><ul><li>",
                    .("<strong>Clinical Data Quality:</strong> Identify problematic observations in patient data"),
                    "</li><li>",
                    .("<strong>Research Preprocessing:</strong> Clean datasets before statistical analysis"),
                    "</li><li>",
                    .("<strong>Exploratory Analysis:</strong> Understand data distribution and extreme values"),
                    "</li><li>",
                    .("<strong>Method Comparison:</strong> Compare different outlier detection approaches"),
                    "</li><li>",
                    .("<strong>Publication Preparation:</strong> Document outlier handling procedures"),
                    "</li></ul><h4>",
                    .("Key Features:"),
                    "</h4><ul><li>",
                    .("<strong>Multiple Algorithms:</strong> 10+ detection methods from easystats ecosystem"),
                    "</li><li>",
                    .("<strong>Robust Thresholds:</strong> Conservative defaults based on research literature"),
                    "</li><li>",
                    .("<strong>Comprehensive Output:</strong> Tables, plots, and exclusion recommendations"),
                    "</li><li>",
                    .("<strong>Method Documentation:</strong> Detailed interpretation and citation guidance"),
                    "</li></ul><p style='font-size: 12px; opacity: 0.8; margin-top: 20px;'><em>",
                    .("A screening tool: flagged observations are candidates to verify against source records, not errors by themselves"),
                    "</em></p></div>")

                self$results$todo$setContent(intro_msg)
                self$results$todo$setVisible(TRUE)
                return(FALSE)
            } else if (self$options$method_category == "multivariate" &&
                       length(self$options$vars) == 1L) {
                # A partial selection, not an error: quiet guidance until a second
                # variable is added (the reject() further down stays as a backstop).
                self$results$todo$setContent(paste0(
                    "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 15px; border-radius: 8px; color: inherit;'><p>",
                    .("Multivariate methods compare variables jointly, so they need at least two variables. Add another variable, or choose Univariate methods to screen this one."),
                    "</p></div>"))
                self$results$todo$setVisible(TRUE)
                return(FALSE)
            } else {
                self$results$todo$setContent(" ")
                self$results$todo$setVisible(FALSE)
            }
            TRUE
        },

        .checkMethods = function() {
            if (nrow(self$data) == 0L)
                jmvcore::reject(
                    .("Dataset contains no rows. Please provide data with at least one observation."),
                    code = "no_rows")

            # Safely require performance package
            if (!requireNamespace("performance", quietly = TRUE)) {
                jmvcore::reject(
                    .("The performance package, which this analysis depends on, is not available in this session. It ships with the module, so this usually means a broken or partial installation - reinstall the module. No outlier results can be produced until it loads."),
                    code = "missing_performance")
            }
            
            # Check for additional dependencies based on the methods that will
            # ACTUALLY run.
            #
            # This block used to key every check on self$options$multivariate_methods
            # for method_category in c("multivariate", "composite", "all"), but that
            # option is only read on the multivariate branch: composite hard-codes
            # c("zscore_robust", "iqr", "mahalanobis") and "all" builds its own set.
            # A user in the default composite category whose (disabled, invisible)
            # multivariate combobox still read "lof" from an earlier session was
            # therefore told about a method that was not running.
            method_category <- self$options$method_category
            if (method_category == "multivariate") {
                multivariate_method <- self$options$multivariate_methods

                # LOF's neighbourhood size is not a free parameter here: the
                # performance package hard-codes minPts = ncol(x), the number of
                # VARIABLES, which is far smaller than the 10-20 neighbours the LOF
                # literature normally assumes. Measured on 303 bivariate rows with
                # 3 planted joint outliers: minPts = 2 flags 11 points, minPts = 10
                # or 20 flag 4 - all settings catch the 3 real ones, so the extra
                # 7 are false positives. The user choosing LOF has no control over
                # this, so tell them what it means for their result.
                if (multivariate_method == "lof") {
                    private$.accumulateMessage(.("<strong>About Local Outlier Factor:</strong> the neighborhood size is fixed at the number of selected variables by the underlying package, which is small by the standards of the LOF literature. LOF therefore tends to flag more points than the other multivariate methods on the same data, and the extra flags are usually borderline rather than erroneous. Conversely, a small cluster of similar outliers of size at least the number of variables can become each other's nearest neighbors and mask one another. Cross-check anything it flags (or misses) against Mahalanobis distance or MCD before making exclusion decisions."), type = "INFO")
                }

                # Classical Mahalanobis measures each row against a covariance
                # matrix estimated from the same rows, so a group of observations
                # that are extreme in the same direction inflates the ellipsoid that
                # is meant to exclude them (Rousseeuw & Van Zomeren 1990 masking).
                # Verified with performance 0.17.1 on 200 rows, 3 variables with
                # rho = 0.6 and 20 rows shifted +12 SD on one variable: this method
                # flagged 1 of the 20 planted rows, MCD on byte-identical data
                # flagged 20 of 20. Note that performance:::.check_outliers_mcd
                # fixes percentage_central = 0.75 (25% breakdown, not 50%).
                if (multivariate_method == "mahalanobis") {
                    private$.accumulateMessage(.("<strong>About Mahalanobis distance:</strong> the covariance matrix each observation is measured against is estimated from the same rows being screened. A group of observations that are extreme in the same direction therefore widens that covariance and can fall inside its own boundary, so this method can report few or no outliers on data that contain several. <em>Minimum covariance determinant (MCD)</em> estimates the covariance from the most tightly grouped 75% subset of the rows instead, so it resists this up to roughly a quarter of the sample; run it as a cross-check, particularly when the count here is zero."), type = "INFO")
                }

                # MCD uses percentage_central = 0.75 (25% breakdown) and an asymptotic
                # chi-square cut-off without finite-sample consistency correction.
                if (multivariate_method == "mcd" &&
                    requireNamespace("MASS", quietly = TRUE)) {
                    private$.accumulateMessage(.("<strong>About Minimum Covariance Determinant (MCD):</strong> the underlying implementation fits the covariance to a 75% central subset (MASS::cov.mcd), so it resists masking up to roughly a quarter of the sample rather than half. In moderate samples (e.g., n = 200), its asymptotic chi-square cut-off is moderately liberal on clean normal data (roughly 2-3 times the nominal 0.1% rate)."), type = "INFO")
                }

                # OPTICS uses extractXi(xi = 0.05) with minPts = 2 * ncol(x).
                # When n <= 2 * p or no steep density clusters exist, dbscan::extractXi
                # can return cluster == 0 for every point (flagging 100%) or zero
                # outliers depending on dbscan version.
                if (multivariate_method == "optics" &&
                    requireNamespace("dbscan", quietly = TRUE)) {
                    private$.accumulateMessage(.("<strong>About OPTICS Clustering:</strong> OPTICS treats outliers as points left unassigned to any density cluster (extractXi with minPts = 2 x variables). When no steep density valleys are found, it can mark most or all observations as unassigned noise (or zero outliers depending on version), and small outlier clusters can go unflagged. Cross-check results against MCD or Mahalanobis distance."), type = "INFO")
                }

                # Robust Mahalanobis computes OGK distances (Maronna & Zamar, 2002)
                # on svd(scale(x))$u directly in base R (avoiding bigutilsr / AGPL
                # RhpcBLASctl). Reweighted covariance on the central 90% without a
                # tail-truncation consistency factor inflates clean-MVN FPR ~6-7x
                # against qchisq(0.999, p).
                if (multivariate_method == "mahalanobis_robust") {
                    private$.accumulateMessage(.("<strong>About Robust Mahalanobis Distance (OGK):</strong> this method computes Orthogonalized Gnanadesikan-Kettenring (OGK) distances (Maronna & Zamar, 2002) on standardized singular vectors against a chi-square cut-off, without a tail-truncation consistency correction. On clean multivariate normal data it flags more false positives than classical Mahalanobis distance (roughly 6-7 times the nominal 0.1% rate at n = 200) and is not invariant to general linear transformations. Cross-check flagged observations with MCD or classical Mahalanobis distance."), type = "INFO")
                }

                # Check for dbscan package for clustering methods
                if (multivariate_method %in% c("optics", "lof") &&
                    !requireNamespace("dbscan", quietly = TRUE)) {
                    private$.accumulateMessage(sprintf(
                        .("<strong>Missing Package:</strong> The %s method needs the dbscan package, which is not available in this session. It ships with the module, so this usually means a broken installation; meanwhile, choose Mahalanobis distance or MCD instead."),
                        multivariate_method
                    ))
                }

                # Check the package MCD actually needs. performance routes "mcd" to
                # MASS::cov.mcd (see performance:::.check_outliers_mcd), not to
                # robustbase::covMcd, so gating on robustbase tested the wrong
                # dependency: it could block MCD when it would have worked, and let it
                # through to fail with a raw error when MASS was the missing one.
                if (multivariate_method == "mcd" &&
                    !requireNamespace("MASS", quietly = TRUE)) {
                    private$.accumulateMessage(
                        .("<strong>Missing Package:</strong> The MCD method needs the MASS package, which is not available in this session. It is a recommended package that ships with R, so this usually means a broken installation; meanwhile, choose Mahalanobis distance or a univariate method instead.")
                    )
                }
            } else if (method_category == "all") {
                # "All methods" is assembled from whatever is loadable; tell the
                # user up front which techniques are not in the set, so a smaller
                # composite denominator is not mistaken for a complete comparison.
                all_set <- private$.allMethodSet()
                if (length(all_set$missing) > 0) {
                    private$.accumulateMessage(sprintf(
                        if (length(all_set$methods) == 1L) .("<strong>Methods Excluded From \"All\":</strong> %d of the available techniques could not be included because their supporting packages are not installed with this module (%s). The analysis ran with %d method: %s. The composite proportion below is therefore computed over that method only.") else .("<strong>Methods Excluded From \"All\":</strong> %d of the available techniques could not be included because their supporting packages are not installed with this module (%s). The analysis ran with %d methods: %s. The composite proportion below is therefore computed over those methods only."),
                        length(all_set$missing),
                        htmltools::htmlEscape(paste(all_set$missing, collapse = "; ")),
                        length(all_set$methods),
                        htmltools::htmlEscape(paste(all_set$methods, collapse = ", "))
                    ))
                }
            }
        },

        .screeningCohort = function() {
            # Get data and variables
            dataset <- self$data
            selected_vars <- self$options$vars
            
            # Perform comprehensive input validation
            validation_results <- private$.validateInputs(dataset, selected_vars)
            
            # Route validation findings to native notices (`interpretation` is
            # reserved for the interpretation guide).
            if (validation_results$should_stop) {
                message <- paste(validation_results$errors, collapse = " ")
                jmvcore::reject(chartr("{}", "()", message), code = "invalid_input")
            }
            for (warn in validation_results$warnings)
                private$.addNotice("WARNING", content = warn)
            for (info in validation_results$info)
                private$.addNotice("INFO", content = info)

            analysis_data <- dataset[selected_vars]

            # Handle single variable case - ensure it's a data frame
            if (is.vector(analysis_data) || is.factor(analysis_data)) {
                analysis_data <- data.frame(var = analysis_data)
                names(analysis_data) <- selected_vars
            }

            # Convert to numeric with safe variable access.
            # A bare as.numeric() on a factor returns LEVEL INDICES (1, 2, 3 ...),
            # not the labels, so every downstream outlier statistic would be wrong
            # by an unpredictable offset. `vars` is permitted:[numeric] so the GUI
            # never sends a factor, but the R API can. Convert through the labels
            # instead, and reject rather than silently analysing nonsense.
            # (jmvcore::toNumeric() is not a substitute here -- it is a no-op on
            # factors and characters, it only unwraps a `values` attribute.)
            for (var in selected_vars) {
                column <- analysis_data[[var]]
                if (is.factor(column))
                    column <- as.character(column)
                converted <- suppressWarnings(as.numeric(column))
                failed <- !is.na(column) & is.na(converted)
                if (any(failed))
                    jmvcore::reject(
                        .fmt(
                            if (sum(failed) == 1L) .("Variable '{var}' contains {n} non-missing value that cannot be converted to a number, so outlier detection cannot run on it. Correct that value or select a continuous variable.") else .("Variable '{var}' contains {n} non-missing values that cannot be converted to numbers, so outlier detection cannot run on it. Correct those values or select a continuous variable."),
                            var = var,
                            n = sum(failed)),
                        code = "non_numeric_variable")
                analysis_data[[var]] <- converted
            }

            # Infinities follow the same exclusion policy as missing observations.
            analysis_data[] <- lapply(analysis_data, function(x) {
                x[!is.finite(x)] <- NA_real_
                x
            })

            # Listwise deletion. Every count reported downstream - the plain-language
            # summary, the copy-ready report sentence, the exclusion table - is taken
            # from `original_n` below, i.e. from the COMPLETE CASES, so the rows lost
            # here have to be stated explicitly or they are never mentioned anywhere.
            # The validation summary reports per-variable missing percentages, which
            # is a different and much smaller number when the missingness is spread
            # across several variables (8 variables at 10% missing each can cost well
            # over half the rows jointly).
            n_input <- nrow(analysis_data)
            analysis_data <- analysis_data[stats::complete.cases(analysis_data), , drop = FALSE]

            # CRITICAL FIX: Preserve original dataset size before sampling
            original_n <- nrow(analysis_data)
            if (original_n == 0L) {
                jmvcore::reject(
                    .("No complete cases. 0 of {} rows contain finite values for every selected variable. Check the missing values or select fewer variables."),
                    code = NULL, as.character(n_input))
            }

            if (n_input > original_n) {
                private$.accumulateMessage(sprintf(
                    .("<strong>Rows Excluded For Missing or Infinite Data:</strong> %d of %d rows (%.1f%%) were dropped because at least one selected variable was missing or infinite. The analysis, and every count reported below, refers to the %d finite complete cases."),
                    n_input - original_n, n_input,
                    100 * (n_input - original_n) / n_input, original_n))
            }
            
            # Clinical Assumption Checklist
            # 1. Sample Size Check (post listwise deletion)
            if (original_n < 30) {
                small_msg <- sprintf(
                    .("<strong>Small Sample:</strong> Sample size is small (N=%d). Outlier detection may be unreliable. Recommended N >= 30."),
                    original_n
                )
                # Samuelson's inequality: max_i |z_i| <= (n - 1) / sqrt(n)
                if (original_n >= 2 &&
                    self$options$method_category == "univariate" &&
                    self$options$univariate_methods == "zscore") {
                    sam_max <- (original_n - 1) / sqrt(original_n)
                    if (self$options$zscore_threshold >= sam_max) {
                        small_msg <- paste0(
                            small_msg,
                            sprintf(
                                paste0(" ", .("By Samuelson's inequality, no observation in a sample of size N=%d can have |Z| > %.2f, so Standard Z-score at threshold %.2f will always report zero outliers; use Robust Z-score or IQR instead.")),
                                original_n, sam_max, self$options$zscore_threshold
                            )
                        )
                    }
                }
                private$.accumulateMessage(small_msg)
            }
            
            # 2. Skewness check for the methods that assume a symmetric distribution,
            # using the population moment skewness b1 = m3 / m2^(3/2) (n denominator).
            # A long tail inflates the SD, so the standard Z-score flags FEWER
            # valid tail values, while the median/MAD and quartile rules ignore the
            # tail and flag MORE (lognormal(0, 1), n = 2000, threshold 3.29:
            # standard Z 1.7%, Robust Z 8.1%). The advice therefore never points
            # to a robust rule; it points to a transformation or clinical limits.
            skew_univariate <- self$options$method_category == "univariate" &&
                               self$options$univariate_methods %in% c("zscore", "zscore_robust", "iqr")
            skew_distance <- self$options$method_category == "multivariate" &&
                             self$options$multivariate_methods %in% c("mahalanobis", "mahalanobis_robust", "mcd")
            skew_mixed <- self$options$method_category %in% c("composite", "all")
            if (skew_univariate || skew_distance || skew_mixed) {
                 for (col in names(analysis_data)) {
                     if (is.numeric(analysis_data[[col]])) {
                         x <- private$.standardZInput(analysis_data[[col]])
                         n <- length(x)
                         if (n >= 3) {
                             xc <- x - mean(x)
                             m2 <- sum(xc^2) / n
                             m3 <- sum(xc^3) / n
                             skew <- if (is.finite(m2) && m2 > 0) m3 / (m2^(3 / 2)) else NA_real_

                             if (!is.na(skew) && is.finite(skew) && abs(skew) > 2) {
                                 skew_template <- if (skew_univariate) {
                                     .("<strong>High Skewness:</strong> Variable %s is highly skewed (%.2f). Rules that assume a symmetric distribution flag valid values in its long tail; the Robust Z-score and IQR rules flag more of them than the standard Z-score, whose SD the tail inflates. Consider a log-transformed variable or clinically defined limits.")
                                 } else if (skew_distance) {
                                     .("<strong>High Skewness:</strong> Variable %s is highly skewed (%.2f). Distance-based methods assume a symmetric (elliptical) distribution and flag valid values in its long tail, robust estimates more often than classical ones. Consider a log-transformed variable.")
                                 } else {
                                     .("<strong>High Skewness:</strong> Variable %s is highly skewed (%.2f). Methods that assume a symmetric distribution flag valid values in its long tail, robust ones (Robust Z-score, IQR, robust distances) more often than classical ones; review per-method results in Method Comparison and consider a log-transformed variable.")
                                 }
                                 private$.accumulateMessage(sprintf(
                                     skew_template, htmltools::htmlEscape(col), skew))
                             }
                         }
                     }
                 }
            }
            list(data = analysis_data, n_input = n_input)
        },

        .sampleCohort = function(analysis_data) {
            original_n <- nrow(analysis_data)
            # Performance optimization for large datasets.
            # Threshold and retained size are user-configurable; the defaults
            # (10000 / 5000) reproduce the previously hard-coded behaviour.
            sample_threshold <- private$.optionOr("sampleThreshold", 10000)
            sample_size_opt <- private$.optionOr("sampleSize", 5000)
            # Only a sane lower bound here. Do NOT clamp to sample_threshold: the two
            # options are independent - the threshold decides WHEN to subsample, the
            # size decides HOW MANY rows to keep.
            sample_size_opt <- max(100, sample_size_opt)

            if (nrow(analysis_data) > min(5000, sample_threshold)) {
                # Only subsample (and permute via sample()) when sample_size_opt is
                # strictly smaller than nrow(analysis_data). When sampleSize >= n,
                # every row is retained so no subsampling actually happens.
                if (nrow(analysis_data) > sample_threshold && sample_size_opt < nrow(analysis_data)) {
                    sample_size <- sample_size_opt
                    # User-configurable seed for reproducible subsampling;
                    # falls back to 123 (previous fixed value) when unset.
                    # withr::with_seed() scopes the seed strictly to sample() and
                    # restores .GlobalEnv$.Random.seed immediately afterwards.
                    seed_val <- private$.validSeed()
                    sample_idx <- withr::with_seed(
                        seed_val,
                        sample(nrow(analysis_data), sample_size)
                    )
                    # Keep original_n preserved from above
                    analysis_data <- analysis_data[sample_idx, , drop = FALSE]

                    private$.addNotice(
                        "WARNING",
                        .("Performance Optimization"),
                        paste(
                            .pasteT(.("<strong>Large dataset detected:</strong> The selected variables give {originalN} complete cases, which is above the subsampling threshold of {sampleThreshold}. For faster analysis, we've sampled {sampleSize} observations."), originalN = original_n, sampleThreshold = sample_threshold, sampleSize = sample_size),
                            .("Only sampled rows were screened. Fitting the rules to all complete cases can change which rows are flagged and how many."),
                            .pasteT(.("To analyze every row, raise <strong>Subsample above (rows)</strong> under Threshold Settings past {originalN}; to keep more of them, raise <strong>Rows to analyze when subsampling</strong>. Both are slower."), originalN = original_n)
                        )
                    )
                } else if (nrow(analysis_data) > sample_threshold) {
                    private$.addNotice(
                        "INFO",
                        .("Processing Large Dataset"),
                        .pasteT(.("<strong>Large dataset detected:</strong> The selected variables give {originalN} complete cases, which is above the subsampling threshold of {sampleThreshold}, but <strong>Rows to analyze when subsampling</strong> ({sampleSizeOpt}) covers all {originalN} observations, so all {originalN} observations were analyzed in full (none left unsampled)."), originalN = original_n, sampleThreshold = sample_threshold, sampleSizeOpt = sample_size_opt)
                    )
                } else {
                    # For moderately large datasets, just notify
                    private$.addNotice(
                        "INFO",
                        .("Processing Large Dataset"),
                        paste(
                            .pasteT(.("Analyzing {nAnalysisData} observations. This may take a moment for complex multivariate methods."), nAnalysisData = nrow(analysis_data)),
                            .("Tip: For faster results, consider univariate methods or analyze fewer variables at once.")
                        )
                    )
                }
            }
            analysis_data
        },

        .run = function() {
            # Security note: all dynamic strings reaching HTML output are escaped
            # via htmltools::htmlEscape() (all_set, col, mad_zero_vars,
            # iqr_zero_vars, failed_methods, validation errors/warnings/info,
            # seed_text). Keep escaping any new dynamic
            # value interpolated into HTML.
            private$.resetMessages()

            if (!private$.selectionReady()) {
                private$.startRun()
                return()
            }

            # Every reject() comes before the first write, so a refused run leaves the previous results for
            # jamovi to grey.
            private$.checkMethods()
            cohort <- private$.screeningCohort()
            n_input <- cohort$n_input
            original_n <- nrow(cohort$data)
            analysis_data <- private$.sampleCohort(cohort$data)

            # The validation inside the detection raises jmvcore::reject(), and it must reach jamovi
            # as an error. A catch-all tryCatch here turned every specific message into a generic
            # "Outlier Detection Error" panel on an analysis marked complete, and swallowed
            # .checkpoint() restarts too. Only the performance::check_outliers() call is wrapped,
            # in .computeFlags().
            outlier_results <- private$.perform_outlier_detection(analysis_data)
            private$.noteMultivariateOnly(outlier_results)

            # Generate plain-language summary
            plain_summary <- private$.generate_plain_summary(outlier_results, analysis_data, original_n,
                                                             n_dropped = n_input - original_n)

            # Generate outputs with original dataset size
            # The flags depend on the seed when rows were subsampled, when MCD drew its random
            # subsets, or when ICS simulated its cutoff: name the seed on every panel that
            # reports them, not only on the main table.
            seeded <- (!is.null(original_n) && original_n != nrow(analysis_data)) ||
                any(outlier_results$method %in% c("mcd", "ics"))
            seed_text <- if (seeded) .fmt(
                .("Random seed: {seed}"),
                seed = private$.validSeed()
            ) else NULL
            seed_html <- if (!is.null(seed_text)) paste0("<p><em>", htmltools::htmlEscape(seed_text), "</em></p>") else ""

            private$.startRun()
            if (self$options$show_outlier_table) {
                self$results$outlier_summary$setContent(paste0(plain_summary, seed_html))
                private$.populateOutlierTable(outlier_results, analysis_data, original_n, seed_text)
            }

            if (self$options$show_method_comparison) {
                private$.populateMethodComparison(outlier_results, seed_text)
            }

            if (self$options$show_exclusion_summary) {
                rec_html <- private$.populateExclusionSummary(outlier_results, analysis_data, original_n, seed_text)
                self$results$exclusion_recommendations$setContent(paste0(rec_html, seed_html))
            }
            
            if (self$options$show_interpretation) {
                interpretation_html <- private$.generate_interpretation_guide()
                self$results$interpretation$setContent(interpretation_html)
            }

            # The
            # plot draws one point per analysed row from its composite score and original row index,
            # so state holds two compact numeric vectors only. The image reads no dataset: requiresData: false.
            proportion_outlier <- if (!is.null(outlier_results)) {
                private$.compute_outlier_proportion(outlier_results)
            } else {
                numeric(0)
            }

            if (self$options$show_visualization) {
                plot_scores <- unname(as.numeric(proportion_outlier))
                plot_scores[is.nan(plot_scores)] <- 0
                orig_idx <- suppressWarnings(as.integer(rownames(analysis_data)))
                has_orig_idx <- !is.null(orig_idx) && length(orig_idx) == length(plot_scores) && !any(is.na(orig_idx))
                self$results$plot$setState(list(
                    score = plot_scores,
                    row_id = if (has_orig_idx) orig_idx else seq_along(plot_scores),
                    row_id_is_orig = has_orig_idx,
                    binary = self$options$method_category %in% c("univariate", "multivariate")
                ))
            }

            # Optional write-back to dataset (Output columns): align strictly to original
            # spreadsheet rownames(self$data) so internal missingness, nonconsecutive jamovi
            # row filters, and random subsampling never shift values across rows. Unanalyzed
            # rows receive explicit NA.
            if (!is.null(outlier_results) && length(proportion_outlier) == nrow(analysis_data)) {
                need_flag <- !is.null(self$results$save_outlier_flag) &&
                    isTRUE(self$results$save_outlier_flag$enabled) &&
                    self$results$save_outlier_flag$isNotFilled()
                need_score <- !is.null(self$results$save_outlier_score) &&
                    isTRUE(self$results$save_outlier_score$enabled) &&
                    self$results$save_outlier_score$isNotFilled()
                if (need_flag || need_score) {
                    all_rn <- rownames(self$data)
                    if (is.null(all_rn) || length(all_rn) != nrow(self$data))
                        all_rn <- as.character(seq_len(nrow(self$data)))
                    row_nums_int <- suppressWarnings(as.integer(all_rn))
                    if (any(is.na(row_nums_int)))
                        row_nums_int <- seq_along(all_rn)
                    ana_rn <- rownames(analysis_data)
                    pos <- match(ana_rn, all_rn)
                    valid_pos <- !is.na(pos)

                    score_num <- unname(as.numeric(proportion_outlier))
                    score_num[is.nan(score_num)] <- NA_real_

                    if (need_score) {
                        full_score <- rep(NA_real_, length(all_rn))
                        full_score[pos[valid_pos]] <- score_num[valid_pos]
                        self$results$save_outlier_score$setRowNums(row_nums_int)
                        self$results$save_outlier_score$setValues(full_score)
                    }
                    if (need_flag) {
                        full_flag <- factor(rep(NA_character_, length(all_rn)),
                                            levels = c("Normal", "Outlier"))
                        scored <- valid_pos & !is.na(score_num)
                        if (any(scored)) {
                            flagged_vec <- score_num[scored] >= self$options$composite_threshold
                            full_flag[pos[scored]] <- ifelse(flagged_vec, "Outlier", "Normal")
                        }
                        self$results$save_outlier_flag$setRowNums(row_nums_int)
                        self$results$save_outlier_flag$setValues(full_flag)
                    }
                }
            }
            
            # Analysis-complete summary message: count outliers with the SAME composite
            # rule used by the tables/plot (proportion of per-method flags >= threshold),
            # so the message agrees with the displayed counts when threshold != 0.5.
            if (!is.null(outlier_results)) {
                n_analyzed <- nrow(analysis_data)
                n_outliers <- sum(proportion_outlier >= self$options$composite_threshold, na.rm = TRUE)
                raw_pct <- if (n_analyzed > 0) n_outliers / n_analyzed * 100 else 0
                pct_label <- if (n_outliers > 0 && raw_pct < 0.05) "&lt;0.1%" else sprintf("%.1f%%", raw_pct)

                private$.accumulateMessage(jmvcore::format(
                    if (n_outliers == 1L)
                        .("Analysis Complete: {count} observations analyzed, {flagged} outlier detected ({pct}) using {method}.")
                    else
                        .("Analysis Complete: {count} observations analyzed, {flagged} outliers detected ({pct}) using {method}."),
                    count = as.character(n_analyzed), flagged = as.character(n_outliers),
                    pct = pct_label, method = private$.get_method_description()
                ), type = "INFO")
            }

            # Render accumulated warning blocks + list messages to the always-visible panel.
            private$.renderWarnings()

        },

        .plot = function(image, ggtheme, theme, ...) {
            # Simple, reliable plot function

            # Draws from image$state only (no dataset): list(score = per-row score,
            # row_id = original row index, row_id_is_orig = logical,
            # binary = TRUE for single-method univariate/multivariate runs).
            st <- image$state
            if (is.null(st)) return(FALSE)
            # .omv files saved before 2026-11-27 hold the analysed rows and the raw results instead.
            if (is.null(st$score) && !is.null(st$outlier_results)) {
                sc_legacy <- as.numeric(private$.compute_outlier_proportion(st$outlier_results))
                sc_legacy[is.nan(sc_legacy)] <- 0
                st <- list(
                    score = sc_legacy,
                    row_id = seq_along(sc_legacy),
                    row_id_is_orig = FALSE,
                    binary = self$options$method_category %in% c("univariate", "multivariate")
                )
            }
            if (length(st$score) == 0) return(FALSE)

            scores <- as.numeric(st$score)
            scores[is.nan(scores)] <- 0
            row_ids <- if (!is.null(st$row_id) && length(st$row_id) == length(scores)) {
                st$row_id
            } else {
                seq_along(scores)
            }
            x_label <- if (isTRUE(st$row_id_is_orig)) .("Original Row Index") else .("Observation Index")

            is_outlier <- if (!isTRUE(st$binary)) {
                !is.na(scores) & (scores >= self$options$composite_threshold)
            } else {
                !is.na(scores) & (scores >= 0.5)
            }

            # Deterministic visual thinning when a user disables subsampling on very
            # large datasets (> 20,000 rows): always retain 100% of flagged outliers
            # and thin only normal points evenly so rasterization stays responsive.
            max_plot_points <- 20000L
            plot_subtitle <- NULL
            n_total_pts <- length(scores)
            if (n_total_pts > max_plot_points) {
                out_idx <- which(is_outlier)
                norm_idx <- which(!is_outlier)
                keep_norm_n <- max(0L, max_plot_points - length(out_idx))
                if (length(norm_idx) > keep_norm_n && keep_norm_n > 0L) {
                    thin_pos <- unique(as.integer(round(seq(1, length(norm_idx), length.out = keep_norm_n))))
                    keep_idx <- sort(c(out_idx, norm_idx[thin_pos]))
                    scores <- scores[keep_idx]
                    row_ids <- row_ids[keep_idx]
                    is_outlier <- is_outlier[keep_idx]
                    plot_subtitle <- .fmt(
                        if (length(out_idx) == 1L) .("Visual thinning: the {n_out} flagged outlier and {n_norm} of {n_norm_tot} normal points shown") else .("Visual thinning: all {n_out} flagged outliers and {n_norm} of {n_norm_tot} normal points shown"),
                        n_out = length(out_idx),
                        n_norm = length(thin_pos),
                        n_norm_tot = length(norm_idx)
                    )
                }
            }

            if (!isTRUE(st$binary)) {
                # Composite outlier score (per-method proportion), computed in .run()
                plot_data <- data.frame(
                    row_id = row_ids,
                    outlier_score = scores,
                    status = factor(ifelse(is_outlier, "Outlier", "Normal"), levels = c("Normal", "Outlier"),
                                    labels = c(.("Normal"), .("Outlier")))
                )

                # Create scatter plot using jamovi's global palette via ggtheme
                # (factor levels + labs(color = "Status") preserve legend title/labels without scale conflict)
                p <- ggplot2::ggplot(
                    plot_data,
                    ggplot2::aes(x = .data$row_id, y = .data$outlier_score, color = .data$status)
                ) +
                    ggplot2::geom_point(size = 2, alpha = 0.7) +
                    ggplot2::geom_hline(
                        yintercept = self$options$composite_threshold,
                        linetype = "dashed",
                        color = "#D55E00"
                    ) +
                    ggplot2::labs(
                        title = .("Outlier Detection Results"),
                        subtitle = plot_subtitle,
                        x = x_label,
                        y = .("Outlier Score"),
                        color = .("Status")
                    ) +
                    ggtheme

            } else {
                # Binary results (single univariate or multivariate method)
                plot_data <- data.frame(
                    row_id = row_ids,
                    y_val = as.numeric(is_outlier),
                    status = factor(ifelse(is_outlier, "Outlier", "Normal"), levels = c("Normal", "Outlier"),
                                    labels = c(.("Normal"), .("Outlier")))
                )

                # Create deterministic binary classification plot
                p <- ggplot2::ggplot(
                    plot_data,
                    ggplot2::aes(x = .data$row_id, y = .data$y_val, color = .data$status)
                ) +
                    ggplot2::geom_point(
                        size = 2, alpha = 0.7,
                        position = ggplot2::position_jitter(width = 0.2, height = 0.05, seed = 123)
                    ) +
                    ggplot2::scale_y_continuous(
                        breaks = c(0, 1),
                        labels = c(.("Normal"), .("Outlier")),
                        limits = c(-0.15, 1.15)
                    ) +
                    ggplot2::labs(
                        title = .("Outlier Detection Results"),
                        subtitle = plot_subtitle,
                        x = x_label,
                        y = .("Classification"),
                        color = .("Status")
                    ) +
                    ggtheme
            }

            print(p)
            return(TRUE)
        },

        # Only affine transformations are used. Subtract a recorded origin first
        # so close values at a large offset retain their representable differences.
        # If that subtraction overflows, the extremes have opposite signs.
        .standardZInput = function(x) {
            shifted <- x - x[1L]
            if (any(!is.finite(shifted))) shifted <- x
            magnitude <- max(abs(shifted))
            if (is.finite(magnitude) && magnitude > 0) shifted / magnitude else shifted
        },

        # Validate the rows, choose the methods that can run on them, flag the rows, and report
        # which methods classified nothing. Every reject() here ends the run before a result is written.
        .perform_outlier_detection = function(data) {
            private$.rejectUnusableColumns(data)

            # Use a bounded calculation copy for standard Z only. Preserve the
            # original values for the row labels, other methods and saved columns.
            if (self$options$method_category == "univariate" && self$options$univariate_methods == "zscore")
                data[] <- lapply(data, private$.standardZInput)
            private$.rejectOverflow(data)

            selected <- private$.selectMethods(data)
            threshold <- selected$threshold
            usable <- private$.dropDegenerateMethods(data, selected$method)
            method <- usable$method
            dropped_methods <- usable$dropped
            private$.checkDistanceMethods(data, method)

            if (length(method) == 0L) {
                jmvcore::reject(
                    .("No applicable outlier detection method remained after excluding the methods that cannot be used when more than half of the values of a variable are tied. Choose Standard Z-score or inspect the variable distribution with clinical cut-offs."),
                    code = "no_applicable_methods")
            }

            flagged <- private$.computeFlags(data, method, threshold)
            if ("iqr" %in% method)
                flagged <- private$.reclassifyIqr(flagged, data, threshold)
            failed_methods <- private$.unclassifiedMethods(flagged$data, nrow(data))

            # `outlier_data` is NULL when an older performance package returns no detailed scores.
            list(
                outlier_logical = as.logical(flagged$result),
                outlier_data = if (is.data.frame(flagged$data)) flagged$data,
                method = method,
                dropped_methods = dropped_methods,
                failed_methods = failed_methods,
                threshold = threshold,
                n_obs = nrow(data)
            )
        },

        .rejectUnusableColumns = function(data) {
            # Check data validity before proceeding
            if (is.null(data) || nrow(data) == 0) {
                jmvcore::reject(.("No data available for outlier detection"))
            }

            if (is.null(data) || ncol(data) == 0) {
                jmvcore::reject(.("No variables available for outlier detection"))
            }
            
            # Check for completely missing variables
            all_na_vars <- sapply(data, function(x) all(is.na(x)))
            if (any(all_na_vars)) {
                # `code = NULL` is required: reject()'s second POSITIONAL argument is
                # `code`, so passing the value positionally left "{}" unsubstituted
                # and the user saw a literal "{}" instead of the variable names.
                jmvcore::reject(.("Variables with all missing values: {}"), code = NULL,
                                paste(names(data)[all_na_vars], collapse = ", "))
            }
            
            # Check for constant variables  
            constant_vars <- sapply(data, function(x) {
                non_na_x <- x[!is.na(x)]
                length(unique(non_na_x)) <= 1
            })
            if (any(constant_vars)) {
                jmvcore::reject(.("Variables with constant values (no variation): {}"), code = NULL,
                                paste(names(data)[constant_vars], collapse = ", "))
            }
        },

        .rejectOverflow = function(data) {
            # Check for extreme numerical magnitudes that overflow double-precision
            # variance/SD calculations (e.g. |x| >= 1e155 -> sd() == Inf -> |z| == 0,
            # silently returning 0 outliers even when extreme outliers exist).
            overflow_vars <- names(data)[vapply(data, function(x) {
                non_na_x <- x[!is.na(x)]
                if (length(non_na_x) < 2L) return(FALSE)
                !is.finite(stats::sd(non_na_x))
            }, logical(1))]
            if (length(overflow_vars) > 0L) {
                jmvcore::reject(
                    .fmt(
                        if (length(overflow_vars) == 1L) .("Variable {vars} contains values whose magnitude overflows double-precision variance calculation (SD = Inf), so outlier statistics cannot be computed reliably. Rescale the variable to standard units before running outlier detection.") else .("Variables {vars} contain values whose magnitude overflows double-precision variance calculation (SD = Inf), so outlier statistics cannot be computed reliably. Rescale the variables to standard units before running outlier detection."),
                        vars = paste(overflow_vars, collapse = ", ")),
                    code = "numerical_overflow")
            }
        },

        # The detection methods of the chosen category, with their thresholds.
        .selectMethods = function(data) {
            method_category <- self$options$method_category
            # Set up method and threshold based on category
            if (method_category == "univariate") {
                method <- self$options$univariate_methods
                threshold <- private$.get_univariate_threshold(method)
                private$.checkIntervalMethod(data, method)

            } else if (method_category == "multivariate") {
                # Check if multivariate methods are applicable
                if (ncol(data) == 1) {
                    jmvcore::reject(.("Multivariate methods require multiple variables. Please select more variables or use univariate methods."))
                }
                
                method <- self$options$multivariate_methods
                threshold <- NULL  # Use default thresholds
                
                # Special checks for specific multivariate methods
                if (method %in% c("optics", "lof")) {
                    if (!requireNamespace("dbscan", quietly = TRUE)) {
                        jmvcore::reject(
                            .("The {} method needs the dbscan package, which is not available in this session. Choose Mahalanobis distance or MCD instead, or reinstall the module."),
                            code = NULL, method)
                    }
                }
                
                if (method == "optics" && nrow(data) <= 2L * ncol(data)) {
                    jmvcore::reject(
                        .fmt(
                            .("OPTICS clustering requires more observations than twice the number of variables (more than {minN} complete cases for {p} variables), because minPts is set to 2 x p. With {n} complete cases, no density cluster can form. Select fewer variables, provide more observations, or choose Mahalanobis distance or MCD instead."),
                            minN = 2L * ncol(data), p = ncol(data), n = nrow(data)
                        ),
                        code = "optics_small_n"
                    )
                }

                if (method == "mcd") {
                    # MASS, not robustbase: performance's MCD backend is MASS::cov.mcd.
                    if (!requireNamespace("MASS", quietly = TRUE)) {
                        jmvcore::reject(.("The MCD method needs the MASS package, which is not available in this session. Choose Mahalanobis distance or a univariate method instead, or reinstall the module."))
                    }
                }

            } else if (method_category == "composite") {
                method <- c("zscore_robust", "iqr", "mahalanobis")
                threshold <- private$.compositeThresholds()
                
                # For composite methods, check if we have enough variables for multivariate component
                if (ncol(data) == 1) {
                    method <- c("zscore_robust", "iqr")  # Remove mahalanobis for single variable
                }
                
            } else if (method_category == "all") {
                # Do NOT pass method = "all": the performance package expands that
                # to a set including mahalanobis_robust (which performance routes
                # to bigutilsr) and ics (needs ICS/ICSOutlier). Build the set from
                # what is loadable and compute mahalanobis_robust via base-R OGK.
                method <- private$.allMethodSet()$methods
                threshold <- private$.compositeThresholds()

                # Same single-variable restriction the composite branch applies.
                if (ncol(data) == 1)
                    method <- setdiff(method, c("mahalanobis", "mahalanobis_robust",
                                                "mcd", "optics", "lof", "ics"))

                # Disclose ETI's sample-size flag cap when `ci` (equal-tailed interval)
                # is included in "All methods".
                if ("ci" %in% method) {
                    ci <- self$options$confidence_level
                    cap_ci <- as.integer(2 * ceiling(round((1 - ci) / 2 * (nrow(data) - 1), 9)))
                    private$.accumulateMessage(sprintf(
                        .('<strong>Note on the Equal-Tailed Interval (CI) component:</strong> at confidence level %s with %d observations, the interval component places its bounds on the observed quantiles and flags up to about %d observations per variable regardless of tail extremity.'),
                        base::format(ci), nrow(data), cap_ci))
                }
            }
            list(method = method, threshold = threshold)
        },

        # The interval methods (ETI, HDI) flag a number of rows set by n and the confidence level:
        # refuse an HDI that cannot flag any, and state the cap otherwise.
        .checkIntervalMethod = function(data, method) {
            # HDI is estimated by bayestestR:::.hdi using window_size = ceiling(ci * n)
            # and nCIs = n - window_size. The resulting interval [x_(min_i), x_(min_i + window_size)]
            # leaves exactly (nCIs - 1) = n - 1 - ceiling(ci * n) observations strictly outside it.
            # Thus:
            #   - when nCIs < 1 (n < 1/(1-ci)), bayestestR returns NA for every row;
            #   - when nCIs == 1 (e.g., n = 1000..1999 at ci = 0.999), the interval spans
            #     [min(x), max(x)] and flags 0 observations no matter how extreme the data.
            # Require n - ceiling(ci * n) >= 2 (i.e. >= 1 observation can fall outside).
            if (method == "hdi") {
                ci <- self$options$confidence_level
                n_obs <- nrow(data)
                n_flaggable <- n_obs - 1L - as.integer(ceiling(ci * n_obs))
                if (n_flaggable < 1L) {
                    # Exact smallest integer n satisfying n - ceiling(ci * n) >= 2
                    # (immune to IEEE-754 rounding such as 1 / (1 - 0.90) = 10.000000000000002).
                    n_needed <- max(3L, as.integer(ceiling(round(2 / (1 - ci), 9))))
                    while (n_needed - as.integer(ceiling(ci * n_needed)) < 2L)
                        n_needed <- n_needed + 1L
                    while (n_needed > 3L && (n_needed - 1L) - as.integer(ceiling(ci * (n_needed - 1L))) >= 2L)
                        n_needed <- n_needed - 1L
                    max_ci <- floor((1 - 2 / n_obs) * 1000) / 1000
                    ci_advice <- if (max_ci >= 0.90) {
                        .fmt(
                            .("Lower the confidence level to at most {maxci} for this sample size, or choose the Robust Z-score or IQR method, which work at this sample size."),
                            maxci = base::format(max_ci))
                    } else {
                        .("Choose the Robust Z-score or IQR method, which work at this sample size.")
                    }
                    jmvcore::reject(
                        .fmt(
                            .("The highest density interval cannot flag any observation at a confidence level of {ci} from {n} complete cases: that level needs at least {needed} observations to leave at least one observation outside the interval bounds (below {needed}, HDI either returns NA or spans the full observed range and reports zero outliers regardless of extreme values). {advice}"),
                            ci = base::format(ci),
                            n = n_obs,
                            needed = n_needed,
                            advice = ci_advice),
                        code = "hdi_ci_too_wide")
                }
            }

            # Both interval methods place their bounds on the OBSERVED quantiles,
            # so the number of flags they can produce is a property of n and the
            # confidence level, not of how extreme the values are.
            # ETI max flaggable: 2 * ceiling((1 - ci) / 2 * (n - 1)) (rounded to 9 dp against FP noise).
            # HDI max flaggable: n - 1 - ceiling(ci * n).
            if (method %in% c("eti", "hdi")) {
                ci <- self$options$confidence_level
                cap <- if (method == "eti") {
                    as.integer(2 * ceiling(round((1 - ci) / 2 * (nrow(data) - 1), 9)))
                } else {
                    max(0L, as.integer(nrow(data) - 1L - ceiling(ci * nrow(data))))
                }
                # When (1 - ci) / 2 * (n - 1) <= 1 the type-7 quantiles sit between the
                # two smallest and the two largest order statistics (n <= 2001 at the
                # default 0.999), so the flags are the minimum and maximum of every
                # variable whatever the data are. HDI is rejected in the matching
                # regime because it flags nothing; here the flags exist but carry no
                # information, and that is stated as a strong warning.
                interval_msg <- if (method == "eti" && cap <= 2L) {
                    .fmt(
                        .("<strong>Flags are the minimum and maximum by construction:</strong> at a confidence level of {ci} with {n} observations the bounds of the equal-tailed interval fall between the two smallest and between the two largest values of each variable. The method therefore flags the lowest and the highest value of every variable (unless that value is tied), whatever the data contain, and the flags say nothing about whether those values are extreme. Another value can be flagged only from {needed} observations at this confidence level. Use Robust Z-score or IQR for a rule that responds to how far out the values are."),
                        ci = base::format(ci), n = nrow(data),
                        needed = as.integer(floor(round(2 / (1 - ci), 9))) + 2L
                    )
                } else if (method == "eti") {
                    .fmt(
                        .("<strong>How many values this method can flag:</strong> the equal-tailed interval places its bounds on the observed quantiles, so at a confidence level of {ci} with {n} observations it can flag at most about {cap} values per variable, however many extreme values the data contain. On data with no extreme values it will usually flag close to that many anyway, because the bounds fall between the outermost observations. Use Robust Z-score or IQR if you need a count that responds to how far out the values are."),
                        ci = base::format(ci), n = nrow(data), cap = cap
                    )
                } else {
                    .fmt(
                        if (cap == 1L) .("<strong>How many values this method can flag:</strong> the highest density interval places its bounds on the observed quantiles, so at a confidence level of {ci} with {n} observations it can flag at most about {cap} value per variable, however many extreme values the data contain. On data with no extreme values it will usually flag close to that many anyway, because the bounds fall between the outermost observations. Use Robust Z-score or IQR if you need a count that responds to how far out the values are.") else .("<strong>How many values this method can flag:</strong> the highest density interval places its bounds on the observed quantiles, so at a confidence level of {ci} with {n} observations it can flag at most about {cap} values per variable, however many extreme values the data contain. On data with no extreme values it will usually flag close to that many anyway, because the bounds fall between the outermost observations. Use Robust Z-score or IQR if you need a count that responds to how far out the values are."),
                        ci = base::format(ci), n = nrow(data), cap = cap
                    )
                }
                private$.accumulateMessage(
                    interval_msg,
                    type = if (method == "eti" && cap <= 2L) "STRONG_WARNING" else "WARNING")
            }
        },

        # Guard against degenerate robust scales (MAD == 0 or IQR == 0), common in
        # zero-inflated or below-LOD pathology measurements (e.g. PD-L1 TPS, mitotic
        # counts). Dividing by MAD = 0 yields Inf for every non-median row and NaN
        # for median rows, falsely flagging every positive observation; IQR = 0
        # collapses Tukey fences onto [Q1, Q1] and flags every differing observation
        # with blank/infinite distance.
        .dropDegenerateMethods = function(data, method) {
            method_category <- self$options$method_category
            mad_zero_vars <- names(data)[vapply(data, function(x) {
                m <- stats::mad(x, na.rm = TRUE)
                is.finite(m) && m == 0
            }, logical(1))]
            iqr_zero_vars <- names(data)[vapply(data, function(x) {
                iq <- stats::IQR(x, na.rm = TRUE)
                is.finite(iq) && iq == 0
            }, logical(1))]
            dropped_methods <- character(0)

            # One method that cannot run must not stop the others.
            too_small <- private$.outsideCaseLimits(method, nrow(data), ncol(data))
            if (length(too_small) > 0L) {
                if (method_category == "multivariate")
                    jmvcore::reject(
                        .fmt(
                            .("The selected method cannot be computed with {n} complete cases and {p} variables. Number of complete cases needed: {needs}. Select fewer variables, provide more observations, or choose a univariate method."),
                            n = nrow(data), p = ncol(data), needs = paste(too_small, collapse = "; ")),
                        code = "case_limits")
                method <- setdiff(method, names(too_small))
                dropped_methods <- c(dropped_methods, names(too_small))
                private$.accumulateMessage(.fmt(
                    .("<strong>Methods omitted (number of cases):</strong> some methods cannot be computed with {n} complete cases and {p} variables and were omitted from this run. Number of complete cases they need: {needs}."),
                    n = nrow(data), p = ncol(data), needs = paste(too_small, collapse = "; ")))
            }
            # MASS::cov.mcd() refuses a column whose quartiles coincide.
            if ("mcd" %in% method && length(iqr_zero_vars) > 0L) {
                zero_text <- .fmt(
                    .("Minimum covariance determinant (MCD) cannot be computed because the first and third quartiles coincide in: {vars}."),
                    vars = paste(iqr_zero_vars, collapse = ", "))
                if (method_category == "multivariate")
                    jmvcore::reject(
                        paste(chartr("{}", "()", zero_text), .("Remove these variables or choose Mahalanobis distance.")),
                        code = "zero_iqr_scale")
                method <- setdiff(method, "mcd")
                dropped_methods <- c(dropped_methods, "mcd")
                private$.accumulateMessage(paste(htmltools::htmlEscape(zero_text), .("MCD was omitted from this run.")))
            }

            if ("optics" %in% method && nrow(data) <= 2L * ncol(data)) {
                method <- setdiff(method, "optics")
                dropped_methods <- c(dropped_methods, "optics")
                private$.accumulateMessage(sprintf(
                    .("<strong>OPTICS omitted (n \u2264 2p):</strong> OPTICS requires more than %d complete cases for %d variables (minPts = 2 x p), and only %d are available. OPTICS was omitted from this run because it would otherwise leave every point unassigned."),
                    2L * ncol(data), ncol(data), nrow(data)
                ))
            }

            if ("zscore_robust" %in% method && length(mad_zero_vars) > 0) {
                if (method_category == "univariate") {
                    jmvcore::reject(
                        .fmt(
                            if (length(mad_zero_vars) == 1L) .("Robust Z-score (MAD-based) cannot be computed because variable {vars} has a median absolute deviation (MAD) of 0 (more than half of observations share the same value, such as zero-inflated or below-LOD measurements). Dividing by MAD = 0 would falsely flag every non-median value as infinite. Use Interquartile Range (IQR), Standard Z-score, or clinical cut-offs instead.") else .("Robust Z-score (MAD-based) cannot be computed because variables {vars} have a median absolute deviation (MAD) of 0 (more than half of observations share the same value, such as zero-inflated or below-LOD measurements). Dividing by MAD = 0 would falsely flag every non-median value as infinite. Use Interquartile Range (IQR), Standard Z-score, or clinical cut-offs instead."),
                            vars = paste(mad_zero_vars, collapse = ", ")),
                        code = "zero_mad_scale")
                } else {
                    method <- setdiff(method, "zscore_robust")
                    dropped_methods <- c(dropped_methods, "zscore_robust")
                    private$.accumulateMessage(sprintf(
                        if (length(mad_zero_vars) == 1L) .("<strong>Zero MAD (MAD = 0):</strong> Variable %s has a median absolute deviation of 0 (more than half of observations share the same value, e.g., zero-inflated or below-LOD measurements). Robust Z-score was omitted from this run because dividing by MAD = 0 flags every non-median value as infinite.") else .("<strong>Zero MAD (MAD = 0):</strong> Variables %s have a median absolute deviation of 0 (more than half of observations share the same value, e.g., zero-inflated or below-LOD measurements). Robust Z-score was omitted from this run because dividing by MAD = 0 flags every non-median value as infinite."),
                        htmltools::htmlEscape(paste(mad_zero_vars, collapse = ", "))
                    ))
                }
            }

            if ("iqr" %in% method && length(iqr_zero_vars) > 0) {
                if (method_category == "univariate") {
                    jmvcore::reject(
                        .fmt(
                            if (length(iqr_zero_vars) == 1L) .("Interquartile Range (IQR) outlier detection cannot be computed because variable {vars} has an interquartile range (IQR) of 0 because the first and third quartiles coincide. With IQR = 0, Tukey fences collapse onto Q1 = Q3 and would flag every differing observation with undefined distance. Use Standard Z-score or clinical cut-offs instead.") else .("Interquartile Range (IQR) outlier detection cannot be computed because variables {vars} have an interquartile range (IQR) of 0 because the first and third quartiles coincide. With IQR = 0, Tukey fences collapse onto Q1 = Q3 and would flag every differing observation with undefined distance. Use Standard Z-score or clinical cut-offs instead."),
                            vars = paste(iqr_zero_vars, collapse = ", ")),
                        code = "zero_iqr_scale")
                } else {
                    method <- setdiff(method, "iqr")
                    dropped_methods <- c(dropped_methods, "iqr")
                    private$.accumulateMessage(sprintf(
                        if (length(iqr_zero_vars) == 1L) .("<strong>Zero IQR (IQR = 0):</strong> Variable %s has an interquartile range of 0 because the first and third quartiles coincide. The IQR method was omitted from this run because zero-width Tukey fences collapse onto Q1 = Q3 and flag every differing value.") else .("<strong>Zero IQR (IQR = 0):</strong> Variables %s have an interquartile range of 0 because the first and third quartiles coincide. The IQR method was omitted from this run because zero-width Tukey fences collapse onto Q1 = Q3 and flag every differing value."),
                        htmltools::htmlEscape(paste(iqr_zero_vars, collapse = ", "))
                    ))
                }
            }

            # More than two thirds of the values tied at one value, IQR not zero. The
            # quartile that is free then lies below the first quartile of the values on
            # its side of the tie (it sits at their quantile 1 - 0.25 / m, m < 1/3 being
            # their share), so the box holds the tied value and less than a quarter of
            # the values beyond it, and the fences sort the minority instead of
            # isolating rare values. With zeros and an exponential non-zero part at the
            # default multiplier of 1.7 the fences flag 46 percent of the non-zero
            # values at two thirds zeros, 61 percent at 70 percent and every one at 75
            # percent, against 4 percent of an untied exponential sample (large-sample
            # values; 44, 61, 100 and 4 percent simulated at n = 4000). The
            # rule gets the treatment IQR = 0 already has: rejected when it is the
            # selected method, omitted from the vote otherwise. Up to two thirds it
            # still runs (60 percent zeros with an even non-zero part flags nothing)
            # and carries the warning below.
            tied_share <- vapply(data, private$.tiedShare, numeric(1))
            tied_iqr_vars <- setdiff(names(data)[tied_share > 2 / 3], iqr_zero_vars)
            if ("iqr" %in% method && length(tied_iqr_vars) > 0) {
                if (method_category == "univariate") {
                    jmvcore::reject(
                        .fmt(
                            .("The Interquartile Range (IQR) rule is not applied because more than two thirds of the observations of {vars} share one value. The quartiles then enclose that value and fewer than a quarter of the observations beyond it, so the fences would flag observations for differing from the common value and not for being extreme. Use Standard Z-score or clinical cut-offs for such a variable, or remove it from the selection."),
                            vars = paste(tied_iqr_vars, collapse = ", ")),
                        code = "tied_iqr_scale")
                } else {
                    method <- setdiff(method, "iqr")
                    dropped_methods <- c(dropped_methods, "iqr")
                    private$.accumulateMessage(.fmt(
                        .("<strong>IQR rule not applied (heavily tied values):</strong> more than two thirds of the observations of {vars} share one value. The quartiles then enclose that value and fewer than a quarter of the observations beyond it, so the fences would flag observations for differing from the common value and not for being extreme. The IQR method was omitted from this run."),
                        vars = htmltools::htmlEscape(paste(tied_iqr_vars, collapse = ", "))))
                }
            }

            # MAD = 0 with the IQR rule still running: more than half of the values are
            # tied and the fences are set by the values that differ.
            half_tied_vars <- setdiff(mad_zero_vars, c(iqr_zero_vars, tied_iqr_vars))
            if ("iqr" %in% method && length(half_tied_vars) > 0) {
                private$.accumulateMessage(.fmt(
                    .("<strong>Heavily tied values:</strong> more than half of the observations of {vars} share one value, so the IQR fences are set by the few values that differ and the IQR method can flag most of them. For such a variable its flags describe the tied distribution and are not evidence that the flagged values are errors."),
                    vars = htmltools::htmlEscape(paste(half_tied_vars, collapse = ", "))))
            }
            list(method = method, dropped = dropped_methods)
        },

        # The multivariate methods that cannot run on n cases and p variables, named by method,
        # each with the number of cases it needs. MASS::cov.mcd() is called with 75 percent of the
        # rows and needs p + 1 of them. ICS tests normality with moments::agostino.test(), which
        # accepts 8 to 46340 values. OPTICS has its own message in .dropDegenerateMethods().
        .outsideCaseLimits = function(method, n, p) {
            lowest <- c(mahalanobis = p + 1, mahalanobis_robust = p + 1,
                        mcd = ceiling((p + 1) / 0.75), lof = p, ics = max(8, p + 1))
            highest <- c(ics = 46340)
            labels <- private$.methodLabels()
            out <- character(0)
            for (m in intersect(method, names(lowest))) {
                if (n < lowest[[m]])
                    out[[m]] <- .fmt(.("{method} at least {min}"), method = labels[[m]], min = lowest[[m]])
                else if (m %in% names(highest) && n > highest[[m]])
                    out[[m]] <- .fmt(.("{method} at most {max}"), method = labels[[m]], max = highest[[m]])
            }
            out
        },

        # Sample-size and rank limits of the methods that use a covariance matrix.
        .checkDistanceMethods = function(data, method) {
            # Classical Mahalanobis distance has its own Samuelson-type bound: with
            # the sample mean and covariance no squared distance can exceed
            # (n - 1)^2 / n, while the cut-off is qchisq(0.999, p) (performance's
            # default; no threshold is passed for it). Below the crossing the
            # method cannot flag any row (n = 15, p = 2: 13.07 against 13.82).
            if ("mahalanobis" %in% method && ncol(data) >= 2L && nrow(data) >= 2L) {
                n_mah <- nrow(data)
                p_mah <- ncol(data)
                d2_max <- (n_mah - 1)^2 / n_mah
                d2_cut <- stats::qchisq(0.999, p_mah)
                if (d2_max <= d2_cut) {
                    b <- 2 + d2_cut
                    n_needed <- floor((b + sqrt(b^2 - 4)) / 2) + 1
                    private$.accumulateMessage(.fmt(
                        .("<strong>Mahalanobis distance cannot flag at this sample size:</strong> with {n} complete cases no squared Mahalanobis distance can exceed {dmax}, which is below the cut-off of {cutoff} for {p} variables, so Mahalanobis distance flags no observation whatever the data contain. It needs at least {needed} complete cases; use Minimum covariance determinant (MCD) as a cross-check."),
                        n = n_mah, p = p_mah, needed = n_needed,
                        dmax = sprintf("%.2f", d2_max), cutoff = sprintf("%.2f", d2_cut)),
                        type = "STRONG_WARNING")
                }
            }

            # The covariance-based methods invert the covariance matrix. A duplicated
            # column, a unit conversion or a total of its parts makes it singular, and
            # the run used to stop on the raw LAPACK text ("dgesv: system is exactly
            # singular") with advice about infinite values.
            if (ncol(data) >= 2L && nrow(data) > ncol(data) &&
                any(c("mahalanobis", "mcd", "ics") %in% method)) {
                qr_cor <- qr(stats::cor(data))
                if (qr_cor$rank < ncol(data)) {
                    redundant <- names(data)[qr_cor$pivot[seq.int(qr_cor$rank + 1L, ncol(data))]]
                    jmvcore::reject(
                        .fmt(
                            if (length(redundant) == 1L) .("Variable {vars} can be computed exactly from the other selected variables (for example a duplicated column, a unit conversion or a total of its parts), so the covariance matrix cannot be inverted and the distance-based methods cannot run. Remove the redundant variable and run the analysis again.") else .("Variables {vars} can be computed exactly from the other selected variables (for example a duplicated column, a unit conversion or a total of its parts), so the covariance matrix cannot be inverted and the distance-based methods cannot run. Remove the redundant variables and run the analysis again."),
                            vars = paste(redundant, collapse = ", ")),
                        code = "collinear_variables")
                }
            }
        },

        .computeFlags = function(data, method, threshold) {
            # Perform outlier detection
            #
            # Several of these methods are randomised: performance routes "mcd" to
            # MASS::cov.mcd, which draws random subsets, and OPTICS/LOF neighbour
            # search can tie-break randomly. Called unseeded, the same data returned
            # a different set of flagged rows on consecutive runs (21 vs 22), which
            # is unacceptable for a screening tool a clinician re-runs. Seed here
            # with the same user-configurable seed the subsampling uses, and restore
            # the caller's RNG state afterwards so nothing outside this call changes.
            seed_val <- private$.validSeed()

            private$.checkpoint()
            # Only the third-party call is wrapped: its error becomes one plain reject(), while the
            # reject() calls made before it pass through untouched. withr::with_seed()
            # scopes the user-configured seed strictly to check_outliers() and restores RNG state.
            # suppressMessages() silences performance's single-core parallel console notice under ICS.
            # mahalanobis_robust is computed directly via base-R Maronna & Zamar (2002) OGK so
            # jamovi users never depend on bigutilsr (which pulls AGPL-3 RhpcBLASctl).
            has_mahal_robust <- "mahalanobis_robust" %in% method
            perf_methods <- setdiff(method, "mahalanobis_robust")
            outlier_result <- NULL
            outlier_data <- NULL

            if (length(perf_methods) > 0L) {
                # The interval methods use and remove a column named Row.
                # Isolate calculation names and keep data intact for display.
                perf_data <- stats::setNames(data, paste0("v", seq_len(ncol(data))))
                outlier_result <- tryCatch(
                    withr::with_seed(
                        seed_val,
                        suppressMessages(
                            performance::check_outliers(perf_data, method = perf_methods, threshold = threshold)
                        )
                    ),
                    error = function(e) jmvcore::reject(
                        .("Outlier detection could not be computed: {}. Check for infinite or extremely large values, or choose another method; for multivariate methods, try fewer variables."),
                        code = NULL, conditionMessage(e))
                )
                if (is.null(outlier_result)) {
                    jmvcore::reject(.("Outlier detection returned no results"))
                }
                outlier_data <- attr(outlier_result, "data")
            }

            if (has_mahal_robust) {
                ogk_thr <- if (is.list(threshold) && !is.null(threshold$mahalanobis_robust)) {
                    threshold$mahalanobis_robust
                } else if (length(perf_methods) == 0L && is.numeric(threshold)) {
                    threshold
                } else {
                    NULL
                }
                if (length(perf_methods) == 0L) {
                    ogk_df <- tryCatch(
                        private$.computeRobustMahalanobisOGK(data, threshold = ogk_thr),
                        error = function(e) jmvcore::reject(
                            .("Outlier detection could not be computed: {}. Check for infinite or extremely large values, or choose another method; for multivariate methods, try fewer variables."),
                            code = NULL, conditionMessage(e))
                    )
                    ogk_df$Outlier <- ogk_df$Outlier_Mahalanobis_robust
                    outlier_data <- ogk_df
                    outlier_result <- ogk_df$Outlier > 0.5
                } else if (!is.null(outlier_data) && is.data.frame(outlier_data)) {
                    ogk_df <- tryCatch(
                        private$.computeRobustMahalanobisOGK(data, threshold = ogk_thr),
                        error = function(e) e
                    )
                    if (inherits(ogk_df, "error")) {
                        private$.accumulateMessage(.fmt(
                            .("Robust Mahalanobis distance (OGK) could not be computed. Reason: {reason}"),
                            reason = htmltools::htmlEscape(conditionMessage(ogk_df))))
                        ogk_df <- NULL
                    }
                    if (!is.null(ogk_df) && nrow(ogk_df) == nrow(outlier_data)) {
                        outlier_data$Distance_Mahalanobis_robust <- ogk_df$Distance_Mahalanobis_robust
                        outlier_data$Outlier_Mahalanobis_robust <- ogk_df$Outlier_Mahalanobis_robust
                    } else {
                        outlier_data$Distance_Mahalanobis_robust <- rep(NA_real_, nrow(outlier_data))
                        outlier_data$Outlier_Mahalanobis_robust <- rep(NA_real_, nrow(outlier_data))
                    }
                    flag_cols_now <- grep("^Outlier_", names(outlier_data), value = TRUE)
                    if (length(flag_cols_now) > 0L) {
                        outlier_data$Outlier <- rowMeans(outlier_data[, flag_cols_now, drop = FALSE], na.rm = TRUE)
                        outlier_result <- outlier_data$Outlier > 0.5
                    }
                }
            }
            private$.checkpoint()

            # Check if result is valid
            if (is.null(outlier_result)) {
                jmvcore::reject(.("Outlier detection returned no results"))
            }
            list(result = outlier_result, data = outlier_data)
        },

        # Use the same centered comparison for classification and the driver column.
        .reclassifyIqr = function(flagged, data, threshold) {
            outlier_data <- flagged$data
            if (!is.data.frame(outlier_data) || !"Outlier_IQR" %in% names(outlier_data))
                return(flagged)
            k_iqr <- if (is.list(threshold) && !is.null(threshold$iqr)) {
                threshold$iqr
            } else {
                self$options$iqr_multiplier
            }
            iqr_mat <- vapply(data, .outsideIqrFences, logical(nrow(data)),
                              multiplier = k_iqr)
            if (is.null(dim(iqr_mat)))
                iqr_mat <- matrix(iqr_mat, ncol = 1L)
            outlier_data$Outlier_IQR <- as.numeric(apply(iqr_mat, 1, any, na.rm = TRUE))
            flag_cols_now <- grep("^Outlier_", names(outlier_data), value = TRUE)
            if (length(flag_cols_now) > 0 && "Outlier" %in% names(outlier_data)) {
                outlier_data$Outlier <- rowMeans(outlier_data[, flag_cols_now, drop = FALSE], na.rm = TRUE)
                flagged$result <- outlier_data$Outlier > 0.5
            }
            flagged$data <- outlier_data
            flagged
        },

        # Detect complete or partial all-NA method failures.
        # When ALL methods fail (e.g., LOF ties yielding Inf -> sd = NaN, or interval
        # too wide), refuse with a method-specific diagnosis. When SOME methods fail
        # inside composite/all, disclose the failed method(s) explicitly so they are
        # never silently reported as 0 outliers (0.0%).
        .unclassifiedMethods = function(outlier_data, n_rows) {
            failed_methods <- character(0)
            if (!is.null(outlier_data) && is.data.frame(outlier_data)) {
                flag_cols <- grep("^Outlier_", names(outlier_data), value = TRUE)
                if (length(flag_cols) > 0) {
                    is_all_na <- vapply(outlier_data[flag_cols], function(x) all(is.na(x)), logical(1))
                    failed_methods <- flag_cols[is_all_na]
                    if (length(failed_methods) == length(flag_cols)) {
                        if ("Outlier_LOF" %in% failed_methods) {
                            jmvcore::reject(
                                .fmt(
                                    .("Local Outlier Factor returned no classification for any of the {n} observations analyzed because duplicate or tied observations produced infinite local outlier factors (zero k-nearest-neighbor distance). Choose Minimum Covariance Determinant (MCD), Mahalanobis distance, or a univariate method instead."),
                                    n = n_rows),
                                code = "no_classification_returned")
                        } else if (self$options$method_category == "univariate" &&
                                   self$options$univariate_methods %in% c("eti", "hdi")) {
                            jmvcore::reject(
                                .fmt(
                                    .("{method} returned no classification for any of the {n} observations analyzed, so no outlier result can be shown. This happens when the requested interval is too wide for the sample size. Lower the confidence level, or select Robust Z-score or the Interquartile range method, and run the analysis again."),
                                    method = private$.get_method_description(),
                                    n = n_rows),
                                code = "no_classification_returned")
                        } else {
                            jmvcore::reject(
                                .fmt(
                                    .("{method} returned no classification for any of the {n} observations analyzed, so no outlier result can be shown. Choose another detection method or inspect the data for tied or degenerate values."),
                                    method = private$.get_method_description(),
                                    n = n_rows),
                                code = "no_classification_returned")
                        }
                    } else if (length(failed_methods) > 0) {
                        private$.accumulateMessage(sprintf(
                            if (length(failed_methods) == 1L) .("<strong>Method Failed to Classify:</strong> %s returned NA for all %d observations and was excluded from the composite proportion and method-agreement count.") else .("<strong>Methods Failed to Classify:</strong> %s returned NA for all %d observations and were excluded from the composite proportion and method-agreement count."),
                            htmltools::htmlEscape(paste(vapply(failed_methods, private$.methodTitle, ""), collapse = ", ")),
                            n_rows
                        ))
                    }
                }
            }
            failed_methods
        },

        # Pure base-R Orthogonalized Gnanadesikan-Kettenring (OGK) robust
        # Mahalanobis distance on standardized singular vectors (Maronna &
        # Zamar, 2002; Yohai & Zamar, 1988 tau-scale). Matches performance's
        # mahalanobis_robust definition without requiring bigutilsr (which
        # transitively pulls AGPL-3 RhpcBLASctl).
        .computeRobustMahalanobisOGK = function(data, threshold = NULL, niter = 2L, beta = 0.9) {
            X <- as.matrix(data)
            n <- nrow(X)
            p <- ncol(X)
            if (p < 2L || n <= p) {
                stop(.("Robust Mahalanobis distance (OGK) requires at least 2 variables and more observations than variables."))
            }
            Xs <- scale(X)
            if (!all(is.finite(Xs))) {
                stop(.("Constant or non-finite variable prevents standardization for OGK robust Mahalanobis distance."))
            }
            sv <- svd(Xs)
            if (!all(is.finite(sv$d)) || max(sv$d) <= 0 || min(sv$d) <= max(sv$d) * 1e-7) {
                stop(.("Variables are collinear (singular covariance matrix), so Robust Mahalanobis distance (OGK) cannot be computed."))
            }
            U <- sv$u

            scale_tau2 <- function(v, c1 = 4.5, c2 = 3.0) {
                med <- stats::median(v)
                s0 <- stats::median(abs(v - med))
                if (!is.finite(s0) || s0 == 0) return(c(mu = med, sigma = 0))
                u1 <- (v - med) / (c1 * s0)
                w1 <- pmax(0, 1 - u1^2)^2
                sw1 <- sum(w1)
                mu <- if (sw1 > 0) sum(w1 * v) / sw1 else med
                r <- (v - mu) / s0
                sigma <- s0 * sqrt(mean(pmin(r^2, c2^2)))
                c(mu = mu, sigma = sigma)
            }

            Z <- U
            for (iter in seq_len(niter)) {
                s <- vapply(seq_len(p), function(j) scale_tau2(Z[, j])["sigma"], numeric(1))
                if (any(!is.finite(s) | s <= 0)) {
                    stop(.("Degenerate robust scale in OGK estimation."))
                }
                Y <- sweep(Z, 2L, s, "/")
                G <- diag(p)
                for (j in seq_len(p - 1L)) {
                    for (k in (j + 1L):p) {
                        sp <- scale_tau2(Y[, j] + Y[, k])["sigma"]
                        sm <- scale_tau2(Y[, j] - Y[, k])["sigma"]
                        G[j, k] <- G[k, j] <- 0.25 * (sp^2 - sm^2)
                    }
                }
                eig <- eigen(G, symmetric = TRUE)
                Z <- Y %*% eig$vectors
            }

            ms <- vapply(seq_len(p), function(j) scale_tau2(Z[, j]), numeric(2))
            if (any(!is.finite(ms["sigma", ]) | ms["sigma", ] <= 0)) {
                stop(.("Degenerate robust scale in OGK distance computation."))
            }
            d <- rowSums(sweep(sweep(Z, 2L, ms["mu", ], "-"), 2L, ms["sigma", ], "/")^2)
            cdelta <- stats::median(d) / stats::qchisq(0.5, df = p)
            keep <- d < stats::qchisq(beta, df = p) * cdelta
            if (sum(keep) <= p) {
                stop(.("Too few central observations to estimate the reweighted OGK covariance matrix."))
            }
            U_in <- U[keep, , drop = FALSE]
            wcenter <- colMeans(U_in)
            wcov <- crossprod(sweep(U_in, 2L, wcenter, "-")) / nrow(U_in)
            dist_ogk <- as.numeric(stats::mahalanobis(U, wcenter, wcov))
            thr <- if (is.null(threshold)) stats::qchisq(p = 1 - 0.001, df = p) else as.numeric(threshold)[1L]

            data.frame(
                Row = seq_len(n),
                Distance_Mahalanobis_robust = dist_ogk,
                Outlier_Mahalanobis_robust = as.numeric(dist_ogk > thr),
                stringsAsFactors = FALSE
            )
        },

        # The set of methods used for "All methods".
        #
        # performance::check_outliers(method = "all") expands to a fixed list that
        # includes mahalanobis_robust (computed via base-R OGK here) and ics
        # (needs ICS and ICSOutlier). Assemble the set from what is loadable.
        .allMethodSet = function() {
            methods <- c("zscore_robust", "iqr", "ci", "mahalanobis", "mahalanobis_robust")
            missing <- character(0)

            if (requireNamespace("MASS", quietly = TRUE))
                methods <- c(methods, "mcd")
            else
                missing <- c(missing, .("minimum covariance determinant, which needs MASS"))

            if (requireNamespace("dbscan", quietly = TRUE))
                methods <- c(methods, "optics", "lof")
            else
                missing <- c(missing, .("OPTICS clustering and local outlier factor, which need dbscan"))

            if (requireNamespace("ICS", quietly = TRUE) &&
                requireNamespace("ICSOutlier", quietly = TRUE))
                methods <- c(methods, "ics")
            else
                missing <- c(missing, .("invariant coordinate selection, which needs ICS and ICSOutlier"))

            list(methods = methods, missing = missing)
        },

        # Per-method thresholds for the composite and "all" categories.
        #
        # These branches used to pass threshold = NULL, so the Z-score threshold,
        # IQR multiplier and confidence level boxes did nothing at all outside the
        # univariate category - and the default category is composite. The inertness
        # was invisible because the module defaults (3.29 / 1.7 / 0.999) are exactly
        # performance's own defaults, so only a user who CHANGED a value was affected,
        # and they got a byte-identical result with no explanation.
        # check_outliers() accepts a named list and falls back to its own default for
        # any method not named, so naming methods that are not in the current set is
        # harmless (verified against performance 0.17.1, no warning emitted, and a
        # list carrying the defaults reproduces threshold = NULL exactly).
        .compositeThresholds = function() {
            list(
                zscore        = self$options$zscore_threshold,
                zscore_robust = self$options$zscore_threshold,
                iqr           = self$options$iqr_multiplier,
                ci            = self$options$confidence_level,
                eti           = self$options$confidence_level
            )
        },

        .get_univariate_threshold = function(method) {
            if (method %in% c("zscore", "zscore_robust")) {
                return(self$options$zscore_threshold)
            } else if (method == "iqr") {
                return(self$options$iqr_multiplier)
            } else if (method %in% c("eti", "hdi")) {
                return(self$options$confidence_level)
            }
            return(NULL)
        },

        # Human-readable statement of the cut-off actually applied, for the
        # explanatory text. Kept in one place so the wording cannot drift from
        # the value that was passed to check_outliers().
        # Every cut-off applied in this run, for the copy-ready report sentence.
        # Distance methods use performance's default qchisq(0.999, p); OPTICS,
        # LOF and ICS use that package's own defaults.
        .cutoffs_in_force = function(methods, p) {
            parts <- character(0)
            if (any(methods %in% c("zscore", "zscore_robust")))
                parts <- c(parts, paste0("Z = ", base::format(self$options$zscore_threshold)))
            if ("iqr" %in% methods)
                parts <- c(parts, .pasteT(.("IQR multiplier {val}"), val = base::format(self$options$iqr_multiplier)))
            if (any(methods %in% c("ci", "eti", "hdi")))
                parts <- c(parts, .pasteT(.("confidence level {val}"), val = base::format(self$options$confidence_level)))
            if (any(methods %in% c("mahalanobis", "mahalanobis_robust", "mcd")))
                parts <- c(parts, .pasteT(.("squared distance above {val} (chi-square 0.999 quantile, {p} df)"),
                                          val = sprintf("%.2f", stats::qchisq(0.999, p)), p = p))
            other <- c(optics = "OPTICS", lof = "LOF", ics = "ICS")
            other <- other[names(other) %in% methods]
            if (length(other) > 0L)
                parts <- c(parts, .pasteT(.("package defaults for {methods}"),
                                          methods = paste(other, collapse = ", ")))
            if (self$options$method_category %in% c("composite", "all"))
                parts <- c(parts, .pasteT(.("flagged by at least {v1}% of the methods used"),
                                          v1 = round(self$options$composite_threshold * 100)))
            paste(parts, collapse = "; ")
        },

        .threshold_in_force = function() {
            mcat <- self$options$method_category
            if (mcat == "univariate") {
                m <- self$options$univariate_methods
                if (m %in% c("zscore", "zscore_robust"))
                    return(paste0("Z = ", base::format(self$options$zscore_threshold)))
                if (m == "iqr")
                    return(.pasteT(.("IQR multiplier {val}"), val = base::format(self$options$iqr_multiplier)))
                return(.pasteT(.("confidence level {val}"), val = base::format(self$options$confidence_level)))
            }
            if (mcat == "multivariate")
                return(.("the package default cut-off for the selected multivariate method"))
            .pasteT(.("flagged by at least {v1}% of the methods used"), v1 = round(self$options$composite_threshold * 100))
        },

        # LARGE-SAMPLE rate of flags a normally distributed variable would produce
        # by chance at the cut-off actually in force, as a percentage, across n_vars
        # variables. This is the asymptotic tail probability; the finite-sample rate
        # differs (see the caller, which prints the small-sample caveat below n=500).
        # Returns NULL when there is no closed form - the composite, "all" and
        # multivariate categories combine cut-offs and are not summarised this way.
        #
        # The univariate flag is "extreme on at least one variable", so the
        # per-variable tail probability is combined across variables assuming
        # independence; correlated variables give a somewhat lower rate.
        .expected_flag_rate = function(n_vars) {
            if (self$options$method_category != "univariate")
                return(NULL)
            m <- self$options$univariate_methods
            per_var <- if (m %in% c("zscore", "zscore_robust")) {
                2 * stats::pnorm(-abs(self$options$zscore_threshold))
            } else if (m == "iqr") {
                # Tukey fences on a normal variable: Q1/Q3 sit at -/+ qnorm(0.75) SD and
                # the IQR is 2 * qnorm(0.75) SD, so the fence is qnorm(0.75) * (1 + 2*k) SD out.
                q75 <- stats::qnorm(0.75)
                2 * stats::pnorm(-(q75 + 2 * q75 * self$options$iqr_multiplier))
            } else {
                # No number is reported for the interval methods. They place their
                # bounds on the OBSERVED quantiles, so the flag count is a property
                # of the sample size rather than a tail probability: at ci = 0.999
                # with n = 200 the interpolated quantile sits between the two most
                # extreme order statistics, so ETI flags the min and max of every
                # variable whatever the distribution. Measured: 2.97% of rows over
                # 30 clean normal replicates, against the 0.30% a (1 - ci) tail
                # argument would predict - a ten-fold error, so it is not stated.
                return(NULL)
            }
            if (!is.finite(per_var) || is.null(n_vars) || n_vars < 1)
                return(NULL)
            100 * (1 - (1 - per_var)^n_vars)
        },

        # Per-variable attribution for the univariate categories.
        #
        # Returns, for every row, the variable(s) whose own statistic crosses the
        # threshold, with the offending value - or NULL when the category/method has
        # no per-variable statistic to recompute. The reconstructions below were
        # checked against performance 0.17.1 on 200x3 data with planted outliers and
        # reproduce its Outlier_* flags EXACTLY (identical() TRUE) for zscore,
        # zscore_robust, iqr and eti, so the attribution cannot disagree with the
        # flag it explains.
        #
        # Degenerate scales are part of that agreement, not an exception. A heavily
        # tied variable (limit-of-detection reads, a mostly-constant score) can have
        # mad == 0, sd == 0 or IQR == 0. performance does not bail out there: it
        # divides by zero, so every row that differs from the centre gets Inf and is
        # flagged, and rows equal to the centre get NaN -> NA. Returning all-FALSE
        # here instead printed "-" in the Driven by column for every one of those
        # flagged rows - exactly the case where the flags are most numerous and the
        # attribution most needed. Verified with performance 0.17.1 on
        # c(rep(5, 160), rnorm(40, 5, 1)) (mad == 0, IQR span == 0): it flags the
        # same 40 rows that `x != median(x)` and `x < q[1] | x > q[2]` identify.
        .univariate_drivers = function(data, outlier_results = NULL) {
            cat_opt <- self$options$method_category
            if (is.null(data) || !is.data.frame(data) || nrow(data) == 0)
                return(NULL)

            active_uni <- character(0)
            has_multi_cols <- FALSE
            multi_flagged <- rep(FALSE, nrow(data))

            if (cat_opt == "univariate") {
                method <- self$options$univariate_methods
                if (!method %in% c("zscore", "zscore_robust", "iqr", "eti", "hdi"))
                    return(NULL)
                active_uni <- method
            } else if (cat_opt %in% c("composite", "all")) {
                od <- if (is.list(outlier_results)) outlier_results$outlier_data else NULL
                if (is.null(od) || !is.data.frame(od) || nrow(od) != nrow(data))
                    return(NULL)
                failed <- if (is.list(outlier_results) && !is.null(outlier_results$failed_methods)) {
                    outlier_results$failed_methods
                } else {
                    character(0)
                }
                uni_col_map <- c(
                    Outlier_Zscore_robust = "zscore_robust",
                    Outlier_Zscore = "zscore",
                    Outlier_IQR = "iqr",
                    Outlier_ci = "eti",
                    Outlier_eti = "eti",
                    Outlier_hdi = "hdi"
                )
                present_uni <- setdiff(intersect(names(od), names(uni_col_map)), failed)
                active_uni <- unique(unname(uni_col_map[present_uni]))

                multi_cols <- setdiff(
                    intersect(
                        names(od),
                        c("Outlier_Mahalanobis", "Outlier_Mahalanobis_robust",
                          "Outlier_MCD", "Outlier_OPTICS", "Outlier_LOF", "Outlier_ICS")
                    ),
                    failed
                )
                if (length(multi_cols) > 0L) {
                    has_multi_cols <- TRUE
                    m_mat <- as.matrix(od[, multi_cols, drop = FALSE])
                    mode(m_mat) <- "numeric"
                    multi_flagged <- rowSums(m_mat > 0, na.rm = TRUE) > 0L
                }
                if (length(active_uni) == 0L && !has_multi_cols)
                    return(NULL)
            } else {
                return(NULL)
            }

            flag_one <- function(x, m) {
                x <- suppressWarnings(as.numeric(x))
                if (all(is.na(x)))
                    return(rep(FALSE, length(x)))
                if (m == "zscore_robust") {
                    centre <- stats::median(x, na.rm = TRUE)
                    scale <- stats::mad(x, na.rm = TRUE)
                    if (!is.finite(scale)) return(rep(FALSE, length(x)))
                    if (scale == 0) return(x != centre)
                    abs((x - centre) / scale) > self$options$zscore_threshold
                } else if (m == "zscore") {
                    x <- private$.standardZInput(x)
                    centre <- mean(x, na.rm = TRUE)
                    scale <- stats::sd(x, na.rm = TRUE)
                    if (!is.finite(scale)) return(rep(FALSE, length(x)))
                    if (scale == 0) return(x != centre)
                    abs((x - centre) / scale) > self$options$zscore_threshold
                } else if (m == "iqr") {
                    .outsideIqrFences(x, self$options$iqr_multiplier)
                } else if (m == "hdi") {
                    # Delegate single-column HDI check to performance so bounds match bit-for-bit
                    # without introducing a direct bayestestR:: namespace dependency.
                    tryCatch({
                        res <- performance::check_outliers(
                            data.frame(v = x),
                            method = "hdi",
                            threshold = self$options$confidence_level
                        )
                        out <- as.logical(res)
                        out[is.na(out)] <- FALSE
                        out
                    }, error = function(e) rep(FALSE, length(x)))
                } else {
                    tail_p <- (1 - self$options$confidence_level) / 2
                    q <- stats::quantile(x, c(tail_p, 1 - tail_p), na.rm = TRUE, names = FALSE)
                    (x < q[1]) | (x > q[2])
                }
            }

            labels <- rep("", nrow(data))
            for (nm in names(data)) {
                hit <- rep(FALSE, nrow(data))
                for (m in active_uni) {
                    mh <- flag_one(data[[nm]], m)
                    mh[is.na(mh)] <- FALSE
                    hit <- hit | mh
                }
                if (!any(hit))
                    next
                # NOT escaped here: native jmvcore::Table escapes display text itself.
                txt <- paste0(nm, " (",
                              base::format(data[[nm]][hit], trim = TRUE, digits = 4), ")")
                labels[hit] <- ifelse(nzchar(labels[hit]),
                                      paste(labels[hit], txt, sep = ", "), txt)
            }
            if (has_multi_cols) {
                multi_only <- !nzchar(labels) & multi_flagged
                labels[multi_only] <- .("Multivariate pattern")
            }
            labels[!nzchar(labels)] <- "-"
            labels
        },

        .methodLabels = function() {
            c(
                zscore_robust = .("Robust Z-score (MAD-based)"),
                zscore = .("Standard Z-score"),
                iqr = .("IQR"),
                eti = .("Equal-Tailed Interval"),
                hdi = .("Highest Density Interval"),
                ci = .("Equal-Tailed Interval (CI)"),
                mahalanobis = .("Mahalanobis distance"),
                mahalanobis_robust = .("Robust Mahalanobis distance (OGK)"),
                mcd = .("MCD"),
                optics = .("OPTICS"),
                lof = .("LOF"),
                ics = .("ICS")
            )
        },

        .methodColumns = function() {
            c(
                Outlier_Zscore_robust = "zscore_robust",
                Outlier_Zscore = "zscore",
                Outlier_IQR = "iqr",
                Outlier_eti = "eti",
                Outlier_hdi = "hdi",
                Outlier_ci = "ci",
                Outlier_Mahalanobis = "mahalanobis",
                Outlier_Mahalanobis_robust = "mahalanobis_robust",
                Outlier_MCD = "mcd",
                Outlier_OPTICS = "optics",
                Outlier_LOF = "lof",
                Outlier_ICS = "ics"
            )
        },

        .methodTitle = function(column) {
            key <- unname(private$.methodColumns()[column])
            if (is.na(key)) return(sub("^Outlier_", "", column))
            private$.methodLabels()[[key]]
        },

        .get_method_description = function() {
            method_category <- self$options$method_category
            
            if (method_category == "univariate") {
                method_name <- switch(self$options$univariate_methods,
                    "zscore_robust" = .("Robust Z-Score (MAD-based)"),
                    "zscore" = .("Standard Z-Score"),
                    "iqr" = .("Interquartile Range (IQR)"),
                    "eti" = .("Equal-Tailed Interval"),
                    "hdi" = .("Highest Density Interval"),
                    .("Univariate Method")
                )
            } else if (method_category == "multivariate") {
                method_name <- switch(self$options$multivariate_methods,
                    "mahalanobis" = .("Mahalanobis Distance"),
                    "mahalanobis_robust" = .("Robust Mahalanobis Distance"),
                    "mcd" = .("Minimum Covariance Determinant"),
                    "optics" = .("OPTICS Clustering"),
                    "lof" = .("Local Outlier Factor"),
                    .("Multivariate Method")
                )
            } else if (method_category == "composite") {
                method_name <- .("Composite (Multiple Methods)")
            } else {
                method_name <- .("All Available Methods")
            }
            
            return(method_name)
        },

        # Shared composite score: proportion of per-method flags per observation.
        # Uses ONLY the per-method '^Outlier_' flag columns so the aggregate
        # 'Outlier' column that performance::check_outliers also returns is not
        # double-counted. Falls back to the logical vector when detailed data
        # is unavailable. Reused by the summary, tables, exclusion and plot so
        # every producer applies the same proportion >= composite_threshold rule.
        .compute_outlier_proportion = function(outlier_results) {
            if (is.list(outlier_results) && "outlier_logical" %in% names(outlier_results)) {
                outlier_logical <- outlier_results$outlier_logical
                outlier_data <- outlier_results$outlier_data
                if (!is.null(outlier_data) && is.data.frame(outlier_data)) {
                    outlier_cols <- grep("^Outlier_", names(outlier_data), value = TRUE)
                    if (length(outlier_cols) > 0) {
                        return(rowMeans(outlier_data[, outlier_cols, drop = FALSE], na.rm = TRUE))
                    }
                }
                return(as.numeric(outlier_logical))
            }
            return(as.numeric(as.logical(outlier_results)))
        },

        # The composite vote counts two per-variable rules and one joint rule. At
        # the default threshold a row needs two flags, so a row that is unusual
        # only as a combination of values (Mahalanobis alone; height and weight
        # each within 2.4 SD, squared distance 113 against a cut-off of 13.8) is
        # never counted. The vote is unchanged; the rows it leaves out are named.
        .noteMultivariateOnly = function(outlier_results) {
            if (self$options$method_category != "composite" || !is.list(outlier_results))
                return(invisible(NULL))
            od <- outlier_results$outlier_data
            if (!is.data.frame(od) || !"Outlier_Mahalanobis" %in% names(od))
                return(invisible(NULL))
            flag_cols <- grep("^Outlier_", names(od), value = TRUE)
            n_methods <- sum(!vapply(od[flag_cols], function(x) all(is.na(x)), logical(1)))
            proportion <- private$.compute_outlier_proportion(outlier_results)
            only_joint <- od$Outlier_Mahalanobis == 1 &
                rowSums(od[, flag_cols, drop = FALSE], na.rm = TRUE) == 1 &
                proportion < self$options$composite_threshold
            missed <- sum(only_joint, na.rm = TRUE)
            if (missed == 0L)
                return(invisible(NULL))
            reach <- base::format(floor(100 / n_methods) / 100)
            private$.accumulateMessage(if (missed == 1L) {
                .fmt(
                    .("<strong>Unusual only in combination:</strong> 1 observation is flagged by Mahalanobis distance but is not counted as an outlier, because none of its values is extreme on its own and the composite threshold needs more than one method to agree. To list it, choose the Multivariate method category or lower the composite threshold to {reach}."),
                    reach = reach)
            } else {
                .fmt(
                    .("<strong>Unusual only in combination:</strong> {k} observations are flagged by Mahalanobis distance but are not counted as outliers, because none of their values is extreme on its own and the composite threshold needs more than one method to agree. To list them, choose the Multivariate method category or lower the composite threshold to {reach}."),
                    k = missed, reach = reach)
            })
        },

        .generate_plain_summary = function(outlier_results, data, original_n = NULL, n_dropped = 0L) {
            # Generate plain-language summary for clinical users

            n_total <- nrow(data)
            n_vars <- ncol(data)

            # Screening limits depend on the sample as well as the chosen settings.
            subsampled <- !is.null(original_n) && original_n != n_total
            sampling_caveat <- if (subsampled) {
                sprintf(
                    .("<strong>Only %d of %d complete cases were analyzed.</strong> Outliers in unsampled rows cannot be detected in this run. Fitting the rules to all complete cases may flag more or fewer observations."),
                    n_total, original_n)
            }

            # Composite outlier score via shared helper (per-method proportion)
            proportion_outlier <- private$.compute_outlier_proportion(outlier_results)
            threshold <- self$options$composite_threshold
            n_outliers <- sum(proportion_outlier >= threshold, na.rm = TRUE)

            # Branch on unrounded percentage so borderline values (e.g. 4.975%) do not
            # jump bands due to 1-decimal rounding, and never display non-zero counts as 0%.
            raw_pct <- if (n_total > 0) n_outliers / n_total * 100 else 0
            pct_summary <- if (n_outliers == 0) {
                "0%"
            } else if (raw_pct < 0.05) {
                "&lt;0.1%"
            } else {
                paste0(round(raw_pct, 1), "%")
            }
            pct_report <- if (n_outliers == 0) {
                "0.0%"
            } else if (raw_pct < 0.05) {
                "&lt;0.1%"
            } else {
                sprintf("%.1f%%", raw_pct)
            }

            # Threshold-calibrated clinical context (replaces unsourced fixed 1/5/10% bands
            # that flagged clean normal panels as "systematic issues" under lower thresholds).
            expected_pct <- private$.expected_flag_rate(n_vars)
            is_elevated <- FALSE
            if (n_outliers == 0) {
                clinical_context <- .("No values exceeded the detection thresholds used here. This does not by itself establish data quality: outliers can mask one another, so these methods may miss them.")
                action_text <- .("No observations exceeded the detection thresholds, so none are listed below for review. This is not a confirmation that the data contain no errors.")
            } else if (!is.null(expected_pct)) {
                exp_lbl <- base::format(round(expected_pct, 2), nsmall = 2)
                is_elevated <- raw_pct > max(expected_pct * 1.5, expected_pct + 0.5)
                if (!is_elevated) {
                    clinical_context <- sprintf(
                        if (n_vars == 1L) .("The observed flag rate (%s) is consistent with or near the large-sample normal-distribution expectation (~%s%% across %d independent variable at %s). Flagged values may reflect normal tail variation or genuine extreme values; review them individually against source records.") else .("The observed flag rate (%s) is consistent with or near the large-sample normal-distribution expectation (~%s%% across %d independent variables at %s). Flagged values may reflect normal tail variation or genuine extreme values; review them individually against source records."),
                        pct_summary, exp_lbl, n_vars, private$.threshold_in_force()
                    )
                    action_text <- .pasteT(if (n_outliers == 1L) .("Review the {nOutliers} flagged observation below against source records to distinguish data entry errors or measurement artifacts from expected tail variation.") else .("Review the {nOutliers} flagged observations below against source records to distinguish data entry errors or measurement artifacts from expected tail variation."), nOutliers = n_outliers)
                } else {
                    clinical_context <- sprintf(
                        if (n_vars == 1L) .("The observed flag rate (%s) exceeds the large-sample normal-distribution expectation (~%s%% across %d independent variable at %s). This pattern is consistent with heavier tails or skewness than a normal distribution, distinct clinical subgroups, or data quality issues (in samples below n = 500, finite-sample estimation error also shifts flag rates).") else .("The observed flag rate (%s) exceeds the large-sample normal-distribution expectation (~%s%% across %d independent variables at %s). This pattern is consistent with heavier tails or skewness than a normal distribution, distinct clinical subgroups, or data quality issues (in samples below n = 500, finite-sample estimation error also shifts flag rates)."),
                        pct_summary, exp_lbl, n_vars, private$.threshold_in_force()
                    )
                    action_text <- .pasteT(if (n_outliers == 1L) .("Review the {nOutliers} flagged observation below. Verify source records, inspect variable distributions for skewness or subgroups, and confirm that the chosen threshold ({v1}) matches your screening goal.") else .("Review the {nOutliers} flagged observations below. Verify source records, inspect variable distributions for skewness or subgroups, and confirm that the chosen threshold ({v1}) matches your screening goal."), nOutliers = n_outliers, v1 = private$.threshold_in_force())
                }
            } else {
                clinical_context <- sprintf(
                    if (n_outliers == 1L) .("%d observation (%s) exceeded the selected detection rule (%s). Whether this rate is high depends on the threshold in force, the number of variables, and the underlying distribution; these methods identify observations far from the bulk of the data but cannot distinguish data entry errors from skewness, subgroups, or genuine clinical extremes.") else .("%d observations (%s) exceeded the selected detection rule (%s). Whether this rate is high depends on the threshold in force, the number of variables, and the underlying distribution; these methods identify observations far from the bulk of the data but cannot distinguish data entry errors from skewness, subgroups, or genuine clinical extremes."),
                    n_outliers, pct_summary, private$.threshold_in_force()
                )
                action_text <- .pasteT(if (n_outliers == 1L) .("Review the {nOutliers} flagged observation below against source records before considering exclusion, and compare individual methods in Method Comparison where available.") else .("Review the {nOutliers} flagged observations below against source records before considering exclusion, and compare individual methods in Method Comparison where available."), nOutliers = n_outliers)
            }

            # Method description in plain language matching ONLY the methods that ACTUALLY classified rows
            method_label_map <- private$.methodLabels()
            col_to_method_map <- private$.methodColumns()
            format_method_list <- function(ms) {
                lbls <- vapply(ms, function(m) {
                    if (m %in% names(method_label_map)) method_label_map[[m]] else m
                }, character(1))
                if (length(lbls) == 0L) return(.("standard statistical methods"))
                if (length(lbls) == 1L) return(lbls[1])
                if (length(lbls) == 2L)
                    return(.pasteT(.("{first} and {second}"), first = lbls[1], second = lbls[2]))
                .pasteT(.("{head}, and {last}"),
                        head = paste(lbls[-length(lbls)], collapse = ", "),
                        last = lbls[length(lbls)])
            }
            actual_methods <- if (is.list(outlier_results) && !is.null(outlier_results$method)) {
                outlier_results$method
            } else character(0)
            failed_cols <- if (is.list(outlier_results) && !is.null(outlier_results$failed_methods)) {
                outlier_results$failed_methods
            } else character(0)
            failed_keys <- unname(col_to_method_map[intersect(failed_cols, names(col_to_method_map))])
            dropped_keys <- if (is.list(outlier_results) && !is.null(outlier_results$dropped_methods)) {
                outlier_results$dropped_methods
            } else character(0)
            active_methods <- setdiff(actual_methods, failed_keys)
            n_omitted <- length(unique(c(failed_keys, dropped_keys)))

            method_desc <- switch(self$options$method_category,
                "univariate" = {
                    specific_method <- switch(self$options$univariate_methods,
                        "zscore" = .("Z-score analysis"),
                        "zscore_robust" = .("Robust Z-score analysis"),
                        "iqr" = .("Interquartile Range (IQR) method"),
                        "eti" = .("Equal-Tailed Interval method"),
                        "hdi" = .("Highest Density Interval method"),
                        .("univariate analysis")
                    )
                    .pasteT(.("{specificMethod} (analyzing each variable independently)"), specificMethod = specific_method)
                },
                "multivariate" = {
                    specific_method <- switch(self$options$multivariate_methods,
                        "mahalanobis" = .("Mahalanobis distance"),
                        "mahalanobis_robust" = .("Robust Mahalanobis distance (OGK)"),
                        "mcd" = .("Minimum Covariance Determinant (MCD)"),
                        "optics" = .("OPTICS clustering method"),
                        "lof" = .("Local Outlier Factor (LOF)"),
                        .("multivariate analysis")
                    )
                    .pasteT(.("{specificMethod} (considering relationships between variables)"), specificMethod = specific_method)
                },
                "composite" = if (length(active_methods) == 1L) {
                    .pasteT(if (n_omitted == 1L) .("{activeMethods} (sole active method after excluding {nOmitted} method that could not be computed on these data)") else .("{activeMethods} (sole active method after excluding {nOmitted} methods that could not be computed on these data)"), activeMethods = format_method_list(active_methods), nOmitted = n_omitted)
                } else if (n_omitted > 0L) {
                    .pasteT(if (n_omitted == 1L) .("multiple detection methods combined for robust identification ({activeMethods}; {nOmitted} additional method could not be computed on these data and was excluded)") else .("multiple detection methods combined for robust identification ({activeMethods}; {nOmitted} additional methods could not be computed on these data and were excluded)"), activeMethods = format_method_list(active_methods), nOmitted = n_omitted)
                } else {
                    .pasteT(.("multiple detection methods combined for robust identification ({activeMethods})"), activeMethods = format_method_list(active_methods))
                },
                "all" = if (length(active_methods) == 1L) {
                    .pasteT(if (n_omitted == 1L) .("{activeMethods} (sole active method after excluding {nOmitted} method that could not be computed on these data)") else .("{activeMethods} (sole active method after excluding {nOmitted} methods that could not be computed on these data)"), activeMethods = format_method_list(active_methods), nOmitted = n_omitted)
                } else if (n_omitted > 0L) {
                    .pasteT(if (n_omitted == 1L) .("a comprehensive set of {nActiveMethods} active detection methods ({activeMethods}; {nOmitted} additional method could not be computed on these data and was excluded)") else .("a comprehensive set of {nActiveMethods} active detection methods ({activeMethods}; {nOmitted} additional methods could not be computed on these data and were excluded)"), nActiveMethods = length(active_methods), activeMethods = format_method_list(active_methods), nOmitted = n_omitted)
                } else {
                    .pasteT(.("a comprehensive set of {nActiveMethods} active detection methods ({activeMethods})"), nActiveMethods = length(active_methods), activeMethods = format_method_list(active_methods))
                },
                .("standard statistical methods")
            )

            # What the composite vote requires at the threshold in force. With two
            # active methods the default 0.5 is "either method"; with three it is
            # "two of three", which a joint-only outlier cannot reach.
            vote_text <- NULL
            if (self$options$method_category == "composite" && length(active_methods) >= 2L) {
                n_m <- length(active_methods)
                needed <- max(1L, as.integer(ceiling(round(threshold * n_m, 9))))
                vote_text <- if (needed <= 1L) {
                    .fmt(.("<strong>How the vote works:</strong> an observation is counted when any 1 of the {m} methods flags it, so the methods are not required to agree at this threshold."),
                         m = n_m)
                } else if ("mahalanobis" %in% active_methods) {
                    .fmt(.("<strong>How the vote works:</strong> an observation is counted when at least {needed} of the {m} methods flag it. Mahalanobis distance is the only one of them that looks at the variables together, so an observation that is unusual only as a combination of values is not counted at this threshold."),
                         needed = needed, m = n_m)
                } else {
                    .fmt(.("<strong>How the vote works:</strong> an observation is counted when at least {needed} of the {m} methods flag it."),
                         needed = needed, m = n_m)
                }
            }

            # Create the summary HTML
            # One whole sentence per case; the caveat is its own sentence, joined in code
            found_text <- if (subsampled) {
                .pasteT(if (n_vars == 1L && n_outliers == 1L) .("<strong>What we found:</strong> In a random subsample of {nTotal} observations drawn from the {originalN}-observation dataset across {nVars} variable, we identified {nOutliers} potential outlier ({pctSummary}) using {methodDesc}.") else if (n_vars == 1L) .("<strong>What we found:</strong> In a random subsample of {nTotal} observations drawn from the {originalN}-observation dataset across {nVars} variable, we identified {nOutliers} potential outliers ({pctSummary}) using {methodDesc}.") else if (n_outliers == 1L) .("<strong>What we found:</strong> In a random subsample of {nTotal} observations drawn from the {originalN}-observation dataset across {nVars} variables, we identified {nOutliers} potential outlier ({pctSummary}) using {methodDesc}.") else .("<strong>What we found:</strong> In a random subsample of {nTotal} observations drawn from the {originalN}-observation dataset across {nVars} variables, we identified {nOutliers} potential outliers ({pctSummary}) using {methodDesc}."), nTotal = n_total, originalN = original_n, nVars = n_vars, nOutliers = n_outliers, pctSummary = pct_summary, methodDesc = method_desc)
            } else {
                .pasteT(if (n_vars == 1L && n_outliers == 1L) .("<strong>What we found:</strong> In your dataset of {nTotal} observations across {nVars} variable, we identified {nOutliers} potential outlier ({pctSummary}) using {methodDesc}.") else if (n_vars == 1L) .("<strong>What we found:</strong> In your dataset of {nTotal} observations across {nVars} variable, we identified {nOutliers} potential outliers ({pctSummary}) using {methodDesc}.") else if (n_outliers == 1L) .("<strong>What we found:</strong> In your dataset of {nTotal} observations across {nVars} variables, we identified {nOutliers} potential outlier ({pctSummary}) using {methodDesc}.") else .("<strong>What we found:</strong> In your dataset of {nTotal} observations across {nVars} variables, we identified {nOutliers} potential outliers ({pctSummary}) using {methodDesc}."), nTotal = n_total, nVars = n_vars, nOutliers = n_outliers, pctSummary = pct_summary, methodDesc = method_desc)
            }
            action_para <- if (n_outliers == 0) {
                paste0("<p>", .pasteT(.("<strong>What this means:</strong> {actionText}"), actionText = action_text), "</p>")
            } else {
                paste0("<p>", .pasteT(.("<strong>Recommended action:</strong> {actionText}"), actionText = action_text), "</p>")
            }
            summary_html <- private$.createHTMLSection(
                .("Plain Language Summary"),
                paste0(
                    "<p>",
                    paste(c(found_text, sampling_caveat), collapse = " "),
                    "</p><p>",
                    if (!is.null(vote_text)) paste0(vote_text, "</p><p>"),
                    .pasteT(.("<strong>Clinical interpretation:</strong> {clinicalContext}"), clinicalContext = clinical_context),
                    "</p>",
                    action_para),
                # Zero detections is not a "success": several of the methods
                # offered here can return zero on contaminated data (classical
                # Mahalanobis masks, the interval methods are capped by n), and the
                # text below says so. Render it neutral rather than green.
                style = if (n_outliers == 0) "neutral" else "info",
                icon = ""
            )

            # Add copy-ready report sentence (compose complete translated sentences without trailing-space splices)
            report_main <- if (subsampled) {
                .pasteT(
                    if (n_vars == 1L && n_outliers == 1L) .("Outlier detection analysis was performed on a random subsample of {nTotal} observations from a dataset of {originalN} across {nVars} variable using {methodDesc}. A total of {nOutliers} outlier was identified ({pctReport} of the observations analyzed).") else if (n_vars == 1L) .("Outlier detection analysis was performed on a random subsample of {nTotal} observations from a dataset of {originalN} across {nVars} variable using {methodDesc}. A total of {nOutliers} outliers were identified ({pctReport} of the observations analyzed).") else if (n_outliers == 1L) .("Outlier detection analysis was performed on a random subsample of {nTotal} observations from a dataset of {originalN} across {nVars} variables using {methodDesc}. A total of {nOutliers} outlier was identified ({pctReport} of the observations analyzed).") else .("Outlier detection analysis was performed on a random subsample of {nTotal} observations from a dataset of {originalN} across {nVars} variables using {methodDesc}. A total of {nOutliers} outliers were identified ({pctReport} of the observations analyzed)."),
                    nTotal = n_total, originalN = original_n, nVars = n_vars,
                    methodDesc = method_desc, nOutliers = n_outliers, pctReport = pct_report
                )
            } else {
                .pasteT(
                    if (n_vars == 1L && n_outliers == 1L) .("Outlier detection analysis was performed on {nTotal} observations across {nVars} variable using {methodDesc}. A total of {nOutliers} outlier was identified ({pctReport} of the observations analyzed).") else if (n_vars == 1L) .("Outlier detection analysis was performed on {nTotal} observations across {nVars} variable using {methodDesc}. A total of {nOutliers} outliers were identified ({pctReport} of the observations analyzed).") else if (n_outliers == 1L) .("Outlier detection analysis was performed on {nTotal} observations across {nVars} variables using {methodDesc}. A total of {nOutliers} outlier was identified ({pctReport} of the observations analyzed).") else .("Outlier detection analysis was performed on {nTotal} observations across {nVars} variables using {methodDesc}. A total of {nOutliers} outliers were identified ({pctReport} of the observations analyzed)."),
                    nTotal = n_total, nVars = n_vars,
                    methodDesc = method_desc, nOutliers = n_outliers, pctReport = pct_report
                )
            }
            # A methods sentence must be reproducible: state every cut-off in force
            # and the rows lost to listwise deletion.
            report_parts <- c(
                report_main,
                .pasteT(.("Cut-offs in force: {cutoffs}."),
                        cutoffs = private$.cutoffs_in_force(active_methods, ncol(data))),
                if (n_dropped == 1L) .("1 row with a missing or infinite value in a selected variable was excluded before the analysis.")
                else if (n_dropped > 1L) .pasteT(.("{nDropped} rows with a missing or infinite value in a selected variable were excluded before the analysis."), nDropped = n_dropped),
                if (subsampled) .("The count and rate apply only to the subsample. Screening all complete cases may flag more or fewer observations."),
                if (n_outliers == 0) .("No observations exceeded the detection thresholds applied.")
                else .("Flagged observations should be verified against source records before exclusion.")
            )
            report_sentence <- paste(report_parts, collapse = " ")

            report_html <- private$.createHTMLSection(
                .("Report Sentence"),
                paste0(
                    "<div style='background-color: rgba(128, 128, 128, 0.09); color: inherit; padding: 10px; border: 1px solid rgba(128, 128, 128, 0.35); border-radius: 4px; font-family: monospace; font-size: 12px;'>",
                    report_sentence,
                    "</div><p style='margin-top: 10px; font-style: italic; opacity: 0.8; font-size: 11px;'>",
                    .("Copy the text above for use in clinical reports or documentation."),
                    "</p>"),
                style = "neutral",
                icon = ""
            )

            return(paste0(summary_html, report_html))
        },

        .populateOutlierTable = function(outlier_results, data, original_n = NULL, seed_text = NULL) {
            tbl <- self$results$outlier_table
            .deleteTableRows(tbl)
            for (k in names(tbl$notes)) tbl$setNote(k, NULL)

            if (is.list(outlier_results) && "outlier_data" %in% names(outlier_results)) {
                outlier_logical <- outlier_results$outlier_logical
                outlier_data <- outlier_results$outlier_data

                if (!is.null(outlier_data) && is.data.frame(outlier_data)) {
                    outlier_df <- outlier_data
                    if (ncol(outlier_df) > 0) {
                        outlier_cols <- grep("^Outlier_", names(outlier_df), value = TRUE)
                        if (length(outlier_cols) > 0) {
                            outlier_df$Proportion_Outlier <- rowMeans(outlier_df[, outlier_cols, drop = FALSE], na.rm = TRUE)
                            # Drop performance's aggregate `Outlier` column (rowMeans without na.rm=TRUE)
                            # which duplicates Proportion_Outlier or contradicts it as NA on partial failure.
                            if ("Outlier" %in% names(outlier_df))
                                outlier_df$Outlier <- NULL
                        } else {
                            outlier_df$Proportion_Outlier <- as.numeric(outlier_logical)
                        }
                    } else {
                        outlier_df$Proportion_Outlier <- as.numeric(outlier_logical)
                    }
                } else {
                    outlier_df <- data.frame(
                        Outlier = outlier_logical,
                        Proportion_Outlier = as.numeric(outlier_logical)
                    )
                }
            } else {
                outlier_df <- data.frame(
                    Outlier = as.logical(outlier_results),
                    Proportion_Outlier = as.numeric(as.logical(outlier_results))
                )
            }

            drivers <- private$.univariate_drivers(data, outlier_results = outlier_results)
            if (!is.null(drivers) && length(drivers) == nrow(outlier_df))
                outlier_df[["Driven by"]] <- drivers

            data_rownames <- rownames(data)
            if (!is.null(data_rownames) && length(data_rownames) == nrow(outlier_df)) {
                outlier_df$Row <- as.character(data_rownames)
            } else {
                outlier_df$Row <- as.character(seq_len(nrow(outlier_df)))
            }

            threshold <- self$options$composite_threshold
            n_outliers <- sum(outlier_df$Proportion_Outlier >= threshold, na.rm = TRUE)
            total_n <- if (!is.null(original_n)) original_n else nrow(data)
            outlier_rate <- private$.fmtRate(n_outliers, nrow(outlier_df))

            is_sampled_tbl <- !is.null(original_n) && original_n != nrow(outlier_df)
            summary_note <- if (is_sampled_tbl) {
                .pasteT(
                    .("Method: {method}. Complete Cases: {totalN} (analyzed {nSampled} sampled). Outliers Detected: {nOutliers} ({outlierRate}% of sampled observations)."),
                    method = private$.get_method_description(),
                    totalN = total_n,
                    nSampled = nrow(outlier_df),
                    nOutliers = n_outliers,
                    outlierRate = outlier_rate
                )
            } else {
                .pasteT(
                    .("Method: {method}. Complete Cases: {totalN}. Outliers Detected: {nOutliers} ({outlierRate}% of observations)."),
                    method = private$.get_method_description(),
                    totalN = total_n,
                    nOutliers = n_outliers,
                    outlierRate = outlier_rate
                )
            }

            flagged <- which(!is.na(outlier_df$Proportion_Outlier) &
                             outlier_df$Proportion_Outlier >= threshold)
            n_flagged <- length(flagged)

            if (n_flagged > 0L) {
                # Sort strongest first: by Proportion_Outlier descending, breaking ties by
                # Distance_* magnitude (single distance directly, or mean percentile rank across
                # multiple Distance_* columns) so the 100-row cap never drops extreme outliers.
                dist_cols <- grep("^Distance_", names(outlier_df), value = TRUE)
                if (length(dist_cols) == 1L) {
                    strength <- as.numeric(outlier_df[[dist_cols[1]]][flagged])
                    strength[is.na(strength) | is.nan(strength)] <- -Inf
                } else if (length(dist_cols) > 1L) {
                    n_all_rows <- nrow(outlier_df)
                    rank_mat <- vapply(dist_cols, function(dc) {
                        v <- as.numeric(outlier_df[[dc]])
                        r <- rep(NA_real_, n_all_rows)
                        fin <- is.finite(v)
                        if (any(fin))
                            r[fin] <- rank(v[fin], ties.method = "average") / n_all_rows
                        r[is.infinite(v) & v > 0] <- 1.0 + 1e-6
                        r[flagged]
                    }, numeric(n_flagged))
                    if (is.null(dim(rank_mat)))
                        rank_mat <- matrix(rank_mat, nrow = n_flagged)
                    strength <- rowMeans(rank_mat, na.rm = TRUE)
                    strength[is.na(strength) | is.nan(strength)] <- -Inf
                } else {
                    strength <- rep(0, n_flagged)
                }
                ordered <- flagged[order(outlier_df$Proportion_Outlier[flagged], strength,
                                         decreasing = TRUE, na.last = TRUE)]
                shown <- utils::head(ordered, 100L)
                display_df <- outlier_df[shown, , drop = FALSE]
                other_cols <- names(display_df)[names(display_df) != "Row"]
                orig_cols <- c("Row", other_cols)
                col_keys <- make.names(orig_cols, unique = TRUE)
                existing <- names(tbl$columns)

                for (cn in setdiff(existing, col_keys)) {
                    tbl$getColumn(cn)$setVisible(FALSE)
                }
                for (ci in seq_along(col_keys)) {
                    ck <- col_keys[ci]
                    raw_col <- orig_cols[ci]
                    vec <- display_df[[raw_col]]
                    col_type <- if (identical(raw_col, "Row")) {
                        "text"
                    } else if (is.logical(vec)) {
                        "text"
                    } else if (startsWith(raw_col, "Outlier_")) {
                        # A 0/1 flag: integer, so it is never shown with decimals.
                        "integer"
                    } else if (is.numeric(vec)) {
                        "number"
                    } else {
                        "text"
                    }
                    col_title <- private$.outlierColumnTitle(raw_col)
                    if (ck %in% existing) {
                        col_obj <- tbl$getColumn(ck)
                        col_obj$setTitle(col_title)
                        col_obj$setVisible(TRUE)
                    } else {
                        tbl$addColumn(name = ck, title = col_title, type = col_type)
                    }
                }

                for (ri in seq_len(nrow(display_df))) {
                    vals <- list()
                    for (ci in seq_along(col_keys)) {
                        ck <- col_keys[ci]
                        raw_col <- orig_cols[ci]
                        v <- display_df[[raw_col]][ri]
                        if (is.null(v) || length(v) == 0L || is.na(v)) {
                            vals[[ck]] <- ""
                        } else if (identical(raw_col, "Row")) {
                            vals[[ck]] <- .descriptivesCellText(v)
                        } else if (is.logical(v)) {
                            vals[[ck]] <- if (isTRUE(v)) .("Yes") else .("No")
                        } else if (is.numeric(v) && startsWith(raw_col, "Outlier_")) {
                            vals[[ck]] <- if (is.finite(v)) as.integer(v) else ""
                        } else if (is.numeric(v)) {
                            vals[[ck]] <- if (is.finite(v)) as.numeric(v) else ""
                        } else {
                            vals[[ck]] <- .descriptivesCellText(v)
                        }
                    }
                    # rows-in-run: outlier_table the flagged observations are the result
                    tbl$addRow(rowKey = as.character(ri), values = vals)
                }

                cap_note <- if (n_flagged > length(shown)) {
                    sprintf(.("Flagged Observations (showing %d of %d, strongest first)."),
                            length(shown), n_flagged)
                } else {
                    sprintf(.("Flagged Observations (all %d)."), n_flagged)
                }
                row_note <- if (!is.null(original_n) && original_n != nrow(outlier_df)) {
                    .("Row numbers refer to the original dataset, including when a subsample was analyzed. Verify each flagged value against source records before excluding it.")
                } else {
                    .("Row numbers refer to the original dataset. Verify each flagged value against source records before excluding it.")
                }
                tbl$setNote("summary", paste(summary_note, cap_note, row_note), init = FALSE)
                if (any(startsWith(orig_cols, "Distance_")))
                    tbl$setNote("scores", .("Score columns are on each method's own scale: the largest absolute Z across the selected variables for the Z-scores, the squared distance compared with a chi-square cut-off for Mahalanobis distance and MCD, and the value each other method compares with its own cut-off."), init = FALSE)
            } else {
                tbl$setNote("summary", .pasteT(.("{summaryNote} No observation reached the outlier threshold, so there is nothing to list here."), summaryNote = summary_note), init = FALSE)
            }

            if (!is.null(original_n) && original_n != nrow(outlier_df)) {
                tbl$setNote("sampling", .pasteT(.("Sampling Applied: Analysis performed on {nOutlierDf} randomly sampled observations from the original {originalN} observations. Outlier counts and rates refer to the sampled subset."), nOutlierDf = nrow(outlier_df), originalN = original_n), init = FALSE)
            }
            if (!is.null(seed_text)) {
                tbl$setNote("seed", seed_text, init = FALSE)
            }
            invisible(NULL)
        },

        .populateMethodComparison = function(outlier_results, seed_text = NULL) {
            tbl <- self$results$method_comparison
            .deleteTableRows(tbl)
            private$.layoutMethodComparison()
            for (k in names(tbl$notes)) tbl$setNote(k, NULL)

            if (!(self$options$method_category %in% c("composite", "all"))) {
                tbl$setNote("single_method", .pasteT(.("Nothing to Compare: The {v1} run applies a single detection method, so there is only one set of flags and no second method to compare it against. Set Detection method category to Composite (multiple methods) or All methods to get a per-method breakdown here."), v1 = private$.get_method_description()), init = FALSE)
                if (!is.null(seed_text)) tbl$setNote("seed", seed_text, init = FALSE)
                return(invisible(NULL))
            }

            detailed_data <- outlier_results$outlier_data
            if (!is.null(detailed_data) && is.data.frame(detailed_data)) {
                valid_cols <- grep("^Outlier_", names(detailed_data), value = TRUE)
                if (length(valid_cols) > 0L) {
                    n_total <- nrow(detailed_data)
                    failed_cols <- character(0)
                    for (col in valid_cols) {
                        vals <- detailed_data[[col]]
                        if (all(is.na(vals))) {
                            failed_cols <- c(failed_cols, col)
                            .fillRow(tbl, col, list(
                                method = private$.methodTitle(col),
                                outliers = "",
                                pct_flagged = ""
                            ))
                        } else {
                            n_flagged <- as.integer(sum(as.logical(vals), na.rm = TRUE))
                            prop <- if (n_total > 0L) n_flagged / n_total else ""
                            .fillRow(tbl, col, list(
                                method = private$.methodTitle(col),
                                outliers = n_flagged,
                                pct_flagged = prop
                            ))
                        }
                    }

                    for (col in setdiff(unlist(tbl$rowKeys), valid_cols))
                        .blankRow(tbl, col, list(method = private$.methodTitle(col)), "method",
                                  .("This method was left out of the run; a notice above the results says why."))

                    active_cols <- setdiff(valid_cols, failed_cols)
                    if (length(failed_cols) > 0L) {
                        tbl$setNote("unclassified_methods", .pasteT(if (length(failed_cols) == 1L) .("Method Not Classified: {failedCols} returned NA for all observations and is shown blank and excluded from the agreement denominator below.") else .("Methods Not Classified: {failedCols} returned NA for all observations and are shown blank and excluded from the agreement denominator below."), failedCols = paste(vapply(failed_cols, private$.methodTitle, ""), collapse = ", ")), init = FALSE)
                    }
                    if (length(active_cols) > 0L) {
                        flags <- as.matrix(detailed_data[, active_cols, drop = FALSE])
                        mode(flags) <- "numeric"
                        n_meth <- length(active_cols)
                        hits <- rowSums(flags, na.rm = TRUE)
                        n_none <- sum(hits == 0)
                        n_all <- sum(hits == n_meth)
                        n_some <- n_total - n_none - n_all
                        tbl$setNote("agreement", .pasteT(if (n_meth == 1L) .("Agreement Between Methods: Of the {nTotal} observations analyzed, {nAll} were flagged by the {nMeth} active method, {nSome} by some but not all of them, and {nNone} by none. Observations in the middle group are the ones the methods disagree about; which of them count as outliers here is decided entirely by the composite threshold.") else .("Agreement Between Methods: Of the {nTotal} observations analyzed, {nAll} were flagged by all {nMeth} active methods, {nSome} by some but not all of them, and {nNone} by none. Observations in the middle group are the ones the methods disagree about; which of them count as outliers here is decided entirely by the composite threshold."), nTotal = n_total, nAll = n_all, nMeth = n_meth, nSome = n_some, nNone = n_none), init = FALSE)
                    }
                }
            }

            tbl$setNote("logic", .pasteT(.("Composite Logic: An observation is classified as a composite outlier if it is flagged by at least {v1}% of the methods used."), v1 = round(self$options$composite_threshold * 100)), init = FALSE)
            if (!is.null(seed_text)) tbl$setNote("seed", seed_text, init = FALSE)
            invisible(NULL)
        },

        # The counts, rates and benchmark are rows of the native Table, and the sampling note is its footnote;
        # this Html is prose only.
        .populateExclusionSummary = function(outlier_results, data, original_n = NULL, seed_text = NULL) {
            proportion_outlier <- private$.compute_outlier_proportion(outlier_results)
            threshold <- self$options$composite_threshold
            n_outliers <- as.integer(sum(proportion_outlier >= threshold, na.rm = TRUE))

            n_total <- as.integer(if (!is.null(original_n)) original_n else nrow(data))
            n_analyzed <- as.integer(nrow(data))
            n_remaining <- as.integer(n_analyzed - n_outliers)
            exclusion_prop <- if (n_analyzed > 0L) n_outliers / n_analyzed else ""
            retention_prop <- if (n_analyzed > 0L) n_remaining / n_analyzed else ""
            is_sampled <- !is.null(original_n) && original_n != n_analyzed

            es <- self$results$exclusion_summary
            for (k in names(es$notes)) es$setNote(k, NULL)
            rows <- private$.exclusionRows()
            .layoutRows(es, names(rows), rows)
            fill_es <- function(key, count, pct = "", details = "")
                es$setRow(rowKey = key, values = list(count = count, pct = pct, details = details))
            fill_es("complete", n_total,
                    details = if (is_sampled) .pasteT(.("analyzed {nAnalyzed} sampled"), nAnalyzed = n_analyzed) else "")
            fill_es("outliers", n_outliers,
                    pct = exclusion_prop,
                    details = if (is_sampled) .("of sampled observations") else .("of observations"))
            fill_es("retained", n_remaining,
                    pct = retention_prop,
                    details = if (is_sampled) .("of sampled observations") else .("of observations"))

            if (is_sampled)
                es$setNote("sampling", .pasteT(.("Note: Statistics refer to the {nAnalyzed} sampled observations from the original {originalN} observations."), nAnalyzed = n_analyzed, originalN = original_n), init = FALSE)
            if (!is.null(seed_text)) es$setNote("seed", seed_text, init = FALSE)

            exclusion_html <- paste0(
                "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 20px; border-radius: 8px; color: inherit;'>",
                paste0(
                    "<h3 style='margin-top: 0;'>",
                    .("Exclusion Recommendations"),
                    "</h3>"),
                paste0(
                    "<h4>",
                    .("Recommendations:"),
                    "</h4>"),
                "<ul>"
            )
            
            # The old text here graded the observed rate against fixed 1 / 5 / 10 %
            # cut-offs and called anything under 5 % "acceptable for most analyses".
            # That is not a property of the data: at the module default of a robust
            # Z of 3.29, a well-behaved distribution produces about 0.1 % flags, so a
            # 4.9 % rate is a fifty-fold excess - the opposite of the verdict shown.
            # Conversely a permissive setting (Z = 2, or composite threshold 0.1)
            # produces double-digit rates on clean data. The rate is only readable
            # against the threshold in force, so state that comparison and let the
            # reader draw the conclusion.
            # The expected row is the LARGE-SAMPLE tail probability implied by the
            # cut-off (see .expected_flag_rate()), not the finite-sample rate. The
            # two differ materially in small samples, because the centre and scale
            # the cut-off is applied to are themselves estimated from the same rows.
            # Measured on clean N(0,1) data, 3 variables, 400 replicates: the robust
            # Z-score at 3.29 flagged 1.02% of rows at n = 50, 0.59% at n = 100 and
            # 0.47% at n = 200 against a large-sample value of 0.30%, converging by
            # n = 1000 (0.32%); the IQR rule at 1.7 flagged 2.20% at n = 50 and
            # 1.22% at n = 200 against 0.90%. Standard Z errs the other way (0.18%
            # at n = 50) because an extreme value inflates its own SD. So the number
            # is labelled as the large-sample value and the small-sample caveat is
            # printed below 500 rows rather than letting the reader treat a modest
            # excess as a finding.
            expected_pct <- private$.expected_flag_rate(ncol(data))
            if (!is.null(expected_pct)) {
                fill_es("expected", "", pct = expected_pct / 100, details = private$.threshold_in_force())
                exclusion_html <- paste0(
                    exclusion_html,
                    "<li>",
                    .("<strong>Observed vs expected:</strong> compare the percentages of the Outliers Detected and Expected by Chance rows of the Exclusion Summary table. The expected rate is for a large sample from a normal distribution and assumes independent variables. Correlation changes this benchmark; it is not a calibrated expectation for dependent variables. The comparison between those two numbers, not the observed rate on its own, is what indicates whether the data carry more extreme values than the threshold anticipates."),
                    "</li>",
                    if (n_analyzed < 500)
                        paste0(
                            "<li>",
                            .pasteT(.("<strong>Small sample:</strong> that large-sample figure is a poor guide at the {nAnalyzed} observations analyzed here. The center and spread the cut-off is applied to are estimated from the same rows, so on clean normal data the robust Z-score and IQR rules flag a higher percentage at this sample size than the large-sample value states, and the standard Z-score flags a lower one. Treat a modest difference between the two numbers as uninformative here."), nAnalyzed = n_analyzed),
                            "</li>")
                    else "",
                    "<li>",
                    .("An excess over the expected rate is consistent with heavier tails than a normal distribution, a mixture of distinct subgroups, or data errors. These methods cannot distinguish between those explanations."),
                    "</li>")
            } else if (private$.isClassicalMahalanobis()) {
                fill_es("expected", "", pct = 0.001, details = paste0("qchisq(0.999, df = ", ncol(data), ")"))
                exclusion_html <- paste0(
                    exclusion_html,
                    "<li>",
                    .("<strong>Observed vs expected:</strong> compare the percentages of the Outliers Detected and Expected by Chance rows of the Exclusion Summary table. The expected rate is the large-sample false-positive rate of the chi-square cut-off under multivariate normality, regardless of variable correlations (finite-sample rates follow a scaled Beta distribution and are slightly lower on clean normal data)."),
                    "</li><li>",
                    .("An excess over the expected rate is consistent with heavier tails than multivariate normality, distinct subgroups, or data errors; conversely, masking can produce 0% flags on contaminated data."),
                    "</li>")
            } else {
                exclusion_html <- paste0(
                    exclusion_html,
                    "<li>",
                    .pasteT(.("<strong>Observed rate:</strong> no single chance-expected rate is reported for the {v1} run: interval methods set bounds from observed quantiles, while composite, all-methods, and robust/density multivariate detectors lack a single calibrated closed-form tail probability across finite samples."), v1 = private$.get_method_description()),
                    "</li>",
                    if (self$options$method_category %in% c("composite", "all"))
                        paste0(
                            "<li>",
                            .("The <em>Method comparison</em> output reports what each individual method flagged, which is the comparison available here."),
                            "</li>")
                    else "",
                    "<li>",
                    .pasteT(.("Whether this rate is high depends on the threshold in force ({v1}); a more permissive setting raises it on any dataset, including a clean one."), v1 = private$.threshold_in_force()),
                    "</li>")
            }

            exclusion_html <- paste0(
                exclusion_html,
                "<li>",
                .("Excluding a flagged observation is a judgement about that observation, not a statistical conclusion: these methods identify values that are far from the rest, not values that are wrong."),
                "</li><li>",
                .("<strong>Independence assumption:</strong> these thresholds treat each row as an independent observation; for repeated measures, multiple slides, or multiple tissue cores per patient, screen at the patient level or within clusters."),
                "</li>",
                paste0(
                    "<li>",
                    .("Document outlier handling procedures for transparency"),
                    "</li>"),
                paste0(
                    "<li>",
                    .("Report analyses both with and without outliers when feasible"),
                    "</li>"),
                "</ul></div>")
            
            return(exclusion_html)
        },

        .generate_interpretation_guide = function() {
            
            method_category <- self$options$method_category
            
            interpretation_html <- paste0(
                "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; color: inherit;'>",
                paste0(
                    "<h3 style='margin-top: 0;'>",
                    .("Analysis Interpretation Guide"),
                    "</h3>"),
                
                paste0("<h4>", .pasteT(.("Current Method: {method}"), method = private$.get_method_description()), "</h4>")
            )
            
            if (method_category == "univariate") {
                interpretation_html <- paste0(interpretation_html,
                    paste0(
                        "<p>",
                        .("<strong>Univariate methods</strong> analyze each variable separately and detect observations that are extreme on at least one variable."),
                        "</p>"),
                    paste0(
                        "<p>",
                        .("<strong>Advantages:</strong> Simple to interpret, computationally efficient"),
                        "</p>"),
                    paste0(
                        "<p>",
                        .("<strong>Limitations:</strong> May miss multivariate outliers, liberal with high-dimensional data"),
                        "</p>")
                )
            } else if (method_category == "multivariate") {
                interpretation_html <- paste0(interpretation_html,
                    paste0(
                        "<p>",
                        .("<strong>Multivariate methods</strong> consider relationships between variables and detect observations that are unusual in the multivariate space."),
                        "</p>"),
                    paste0(
                        "<p>",
                        .("<strong>Advantages:</strong> Detect complex outlier patterns, account for variable correlations"),
                        "</p>"),
                    paste0(
                        "<p>",
                        .("<strong>Limitations:</strong> More complex to interpret, computationally intensive"),
                        "</p>")
                )
            } else {
                interpretation_html <- paste0(
                    interpretation_html,
                    paste0(
                        "<p>",
                        .("<strong>Composite methods</strong> combine multiple algorithms and flag observations reaching the chosen consensus threshold (reducing false positives relative to the most liberal individual component when at least 3 methods agree, e.g., 2 of 3). Note that when only 2 methods are active at threshold 0.5 (such as a single-variable composite), a flag from either method suffices (logical OR), which raises both sensitivity and the false-positive rate above either component alone; raise the composite threshold above 0.5 to require unanimous agreement."),
                        "</p>"),
                    paste0(
                        "<p>",
                        .("<strong>Advantages:</strong> Robust across different data patterns, comprehensive coverage"),
                        "</p>"),
                    "<p>",
                    .pasteT(.("<strong>Threshold:</strong> {compositeThreshold} means outliers detected by \u2265 {v1}% of methods"), compositeThreshold = self$options$composite_threshold, v1 = round(self$options$composite_threshold * 100)),
                    "</p>")
            }
            
            interpretation_html <- paste0(
                interpretation_html,
                paste0(
                    "<h4>",
                    .("Key Considerations:"),
                    "</h4>"),
                "<ul>",
                paste0(
                    "<li>",
                    .("<strong>Clinical Context:</strong> Consider whether outliers represent data errors or genuine biological variation"),
                    "</li>"),
                paste0(
                    "<li>",
                    .("<strong>Sample Size:</strong> Outlier impact is greater in smaller samples"),
                    "</li>"),
                paste0(
                    "<li>",
                    .("<strong>Study Design:</strong> Repeated measures may require different outlier handling"),
                    "</li>"),
                paste0(
                    "<li>",
                    .("<strong>Analysis Goals:</strong> Descriptive vs. inferential statistics may warrant different approaches"),
                    "</li>"),
                "</ul>",
                paste0(
                    "<h4>",
                    .("Reporting Guidelines:"),
                    "</h4>"),
                "<ul>",
                paste0(
                    "<li>",
                    .("Document outlier detection method and thresholds used"),
                    "</li>"),
                paste0(
                    "<li>",
                    .("Report number and percentage of outliers detected"),
                    "</li>"),
                paste0(
                    "<li>",
                    .("Justify outlier handling decisions with theoretical rationale"),
                    "</li>"),
                paste0(
                    "<li>",
                    .("Consider sensitivity analyses with/without outliers"),
                    "</li>"),
                "</ul><p style='font-size: 12px; opacity: 0.85; margin-top: 15px;'><em> ",
                .("Citation: L\u00fcdecke et al. (2021). performance: An R package for assessment, comparison and testing of statistical models. Journal of Open Source Software, 6(60), 3139."),
                "</em></p></div>")
            
            return(interpretation_html)
        },

        .validateInputs = function(dataset, selected_vars) {
            validation_results <- list(
                errors = character(0),
                warnings = character(0),
                info = character(0),
                should_stop = FALSE
            )
            
            # Check dataset validity
            if (is.null(dataset) || !is.data.frame(dataset)) {
                validation_results$errors <- c(validation_results$errors, .("Dataset is not a valid data frame"))
                validation_results$should_stop <- TRUE
                return(validation_results)
            }
            
            if (nrow(dataset) == 0) {
                validation_results$errors <- c(validation_results$errors, .("Dataset contains no rows"))
                validation_results$should_stop <- TRUE
                return(validation_results)
            }
            
            # Check variable selection
            if (length(selected_vars) == 0) {
                validation_results$errors <- c(validation_results$errors, .("No variables selected for analysis"))
                validation_results$should_stop <- TRUE
                return(validation_results)
            }
            
            # Check if selected variables exist in dataset
            missing_vars <- setdiff(selected_vars, names(dataset))
            if (length(missing_vars) > 0) {
                validation_results$errors <- c(validation_results$errors, 
                    .pasteT(.("Variables not found in dataset: {missingVars}"), missingVars = paste(missing_vars, collapse = ", ")))
                validation_results$should_stop <- TRUE
                return(validation_results)
            }
            
            # Sample size (< 30) is checked after listwise deletion in .run() to avoid
            # duplicate warnings and to reflect the actual complete-case N analyzed.
            
            # Check number of variables
            if (length(selected_vars) == 1) {
                validation_results$info <- c(validation_results$info,
                    .("Single variable selected. Multivariate methods will not be applicable."))
            } else if (length(selected_vars) > 10) {
                validation_results$warnings <- c(validation_results$warnings,
                    .pasteT(.("Many variables selected ({nSelectedVars}). Consider reducing dimensionality for better performance."), nSelectedVars = length(selected_vars)))
            }
            
            # Check variable types and data quality
            for (var in selected_vars) {
                var_data <- dataset[[var]]
                
                # Check if variable exists
                if (is.null(var_data)) {
                    validation_results$errors <- c(validation_results$errors, 
                        .pasteT(.("Variable {var} is NULL"), var = var))
                    validation_results$should_stop <- TRUE
                    next
                }
                
                # Check if variable is numeric or can be converted
                if (!is.numeric(var_data)) {
                    if (is.character(var_data) || is.factor(var_data)) {
                        # Try to convert to numeric
                        numeric_conversion <- suppressWarnings(as.numeric(as.character(var_data)))
                        failed <- !is.na(var_data) & is.na(numeric_conversion)
                        if (any(failed)) {
                            validation_results$errors <- c(validation_results$errors,
                                .pasteT(if (sum(failed) == 1L) .("Variable {var} contains {nFailed} non-missing value that cannot be converted to numeric") else .("Variable {var} contains {nFailed} non-missing values that cannot be converted to numeric"), var = var, nFailed = sum(failed)))
                            validation_results$should_stop <- TRUE
                            next
                        } else {
                            validation_results$warnings <- c(validation_results$warnings,
                                .pasteT(.("Variable {var} converted from character/factor to numeric"), var = var))
                        }
                    } else {
                        validation_results$warnings <- c(validation_results$warnings,
                            .pasteT(.("Variable {var} is not numeric. Attempting conversion."), var = var))
                    }
                }
                
                # Check missing data
                n_missing <- sum(is.na(var_data))
                if (n_missing > 0) {
                    missing_pct <- round(n_missing / length(var_data) * 100, 1)
                    if (missing_pct > 50) {
                        validation_results$warnings <- c(validation_results$warnings,
                            .pasteT(.("Variable {var} has {missingPct}% missing data. Consider exclusion."), var = var, missingPct = missing_pct))
                    } else if (missing_pct > 20) {
                        validation_results$warnings <- c(validation_results$warnings,
                            .pasteT(.("Variable {var} has {missingPct}% missing data. Results may be affected."), var = var, missingPct = missing_pct))
                    } else if (missing_pct > 0) {
                        validation_results$info <- c(validation_results$info,
                            .pasteT(.("Variable {var} has {missingPct}% missing data."), var = var, missingPct = missing_pct))
                    }
                }
                
                # Check for constant values
                # Initialize per-variable so unique_values is always defined even
                # when the variable is entirely NA (avoids an uncaught error at the
                # extreme-value check below for all-NA numeric variables).
                unique_values <- numeric(0)
                numeric_var <- if (is.numeric(var_data)) {
                    var_data
                } else {
                    suppressWarnings(as.numeric(as.character(var_data)))
                }
                if (!all(is.na(numeric_var))) {
                    unique_values <- unique(numeric_var[!is.na(numeric_var)])
                    if (length(unique_values) == 1) {
                        validation_results$warnings <- c(validation_results$warnings,
                            .pasteT(.("Variable {var} has only one unique value. Outlier detection not meaningful."), var = var))
                    } else if (length(unique_values) == 2) {
                        validation_results$warnings <- c(validation_results$warnings,
                            .pasteT(.("Variable {var} has only two unique values. Consider if outlier detection is appropriate."), var = var))
                    }
                }
                
                # Check for infinite values
                if (any(is.infinite(numeric_var), na.rm = TRUE)) {
                    validation_results$warnings <- c(validation_results$warnings,
                        .pasteT(.("Variable {var} contains infinite values. These will be excluded."), var = var))
                }
                
                # Check for extreme values that might indicate data entry errors
                # Guard iqr > 0 so zero-inflated variables (IQR == 0) do not collapse
                # q75 + 10*IQR onto Q3 and falsely label every non-zero value a data entry error.
                # More than two thirds tied with a small IQR does the same (49 of 50
                # non-zero values at 75 percent zeros), so it is guarded as well.
                if (length(unique_values) > 2) {
                    q75 <- stats::quantile(numeric_var, 0.75, na.rm = TRUE)
                    q25 <- stats::quantile(numeric_var, 0.25, na.rm = TRUE)
                    iqr <- q75 - q25

                    if (is.finite(iqr) && iqr > 0 && private$.tiedShare(numeric_var) <= 2 / 3) {
                        extreme_low <- q25 - 10 * iqr
                        extreme_high <- q75 + 10 * iqr

                        n_extreme <- sum(numeric_var < extreme_low | numeric_var > extreme_high, na.rm = TRUE)
                        if (n_extreme > 0) {
                            validation_results$info <- c(validation_results$info,
                                .pasteT(.("Variable {var} has {nExtreme} potentially extreme values (> 10 IQR from quartiles) that may represent data entry errors."), var = var, nExtreme = n_extreme))
                        }
                    }
                }
            }
            
            # A single variable under Multivariate methods never reaches here:
            # .run() shows guidance in the instructions panel instead.
            method_category <- self$options$method_category
            
            # Threshold settings.
            #
            # jmvcore::OptionNumber enforces the .a.yaml [min, max] bounds at option
            # initialization for both jamovi GUI and R-API callers (zscore_threshold
            # in [1.0, 5.0], iqr_multiplier in [1.0, 3.0], confidence_level in
            # [0.90, 0.999], composite_threshold in [0.1, 1.0]). Warn here only on
            # clinically permissive in-range settings for methods actually in force.
            uses_zscore <- (method_category == "univariate" &&
                            self$options$univariate_methods %in% c("zscore", "zscore_robust")) ||
                           method_category %in% c("composite", "all")
            if (uses_zscore) {
                zscore_threshold <- self$options$zscore_threshold
                if (zscore_threshold < 2) {
                    validation_results$warnings <- c(validation_results$warnings,
                        .pasteT(.("Z-score threshold {zscoreThreshold} is permissive: on a normally distributed variable roughly {v1}% of values fall beyond it by chance, so expect flags on clean data."), zscoreThreshold = zscore_threshold, v1 = base::format(round(100 * 2 * stats::pnorm(-abs(zscore_threshold)), 1), nsmall = 1)))
                }
            }

            uses_iqr <- (method_category == "univariate" &&
                         self$options$univariate_methods == "iqr") ||
                        method_category %in% c("composite", "all")
            if (uses_iqr) {
                iqr_multiplier <- self$options$iqr_multiplier
                if (iqr_multiplier < 1.5) {
                    validation_results$warnings <- c(validation_results$warnings,
                        .pasteT(.("IQR multiplier {iqrMultiplier} places the fences inside Tukey's usual 1.5 and will flag a substantial share of ordinary values."), iqrMultiplier = iqr_multiplier))
                }
            }
            
            # Add success message if no major issues
            if (length(validation_results$errors) == 0 && length(validation_results$warnings) == 0) {
                validation_results$info <- c(validation_results$info,
                    .("Data validation passed. Analysis can proceed."))
            }
            
            return(validation_results)
        }

    )
)
