#' @title Correlation Matrix
#' @importFrom R6 R6Class
#' @importFrom jmvcore .
#'
#' @return An \code{R6} class generator object for the \code{jjcorrmatClass} backend; used internally by the jamovi analysis wrapper and not called directly.


jjcorrmatClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "jjcorrmatClass",
    inherit = jjcorrmatBase,
    private = list(

        # Seed for the Bayesian sampler. Shared by the table and both plot
        # methods so a Bayesian correlation matrix is reproducible and the two
        # outputs report the same draw.
        .BAYES_SEED = 20250101L,

        # The seed actually used: the user's `bayesseed` when set, otherwise the
        # historical literal above so existing saved analyses reproduce exactly.
        .bayesSeed = function() {
            s <- self$options$bayesseed
            if (is.null(s) || is.na(s)) private$.BAYES_SEED else as.integer(s)
        },

        # Cache for processed data and options to avoid redundant computation
        .processedData = NULL,
        .processedOptions = NULL,
        # Rows before/after listwise deletion, cached alongside .processedData.
        # The exclusion count used to be written straight into the `todo` panel
        # from .prepareData(), and .prepareOptions() overwrote it with a
        # progress string two lines later, so the user never saw how many rows
        # had been dropped. Held as state and re-emitted from .run() on every
        # cycle, because .prepareData() is memoised and would otherwise skip the
        # message whenever only an option changed.
        .n_before = NA_integer_,
        .n_after = NA_integer_,
        # Per-pair N and the number of non-NA coefficients actually produced,
        # filled in by .populateTable and reused by the summary panel and the
        # completion notice. Under pairwise deletion nrow(data) is NOT the
        # sample size of any correlation in the table.
        .pair_n = integer(0),
        .n_valid_pairs = 0L,
        .n_partial_pairs = 0L,
        .winsor_collapsed = character(0),
        .effective_partial = FALSE,
        .partial_fallback_groups = character(0),
        # Pearson pairs whose r one observation drives, or whose relation is curved
        # (filled by .pearsonShapeFlags() from .populateTable, reported once by .run()).
        .pearson_influential = character(0),
        .pearson_curved = character(0),
        .stratum_has_missing = FALSE,
        .invalid_colors = character(0),
        .corr_cache = list(),
        .data_hash = NULL,
        .options_hash = NULL,
        # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: emit warnings via shared native jmvcore::Notice helper (guide §13)
        .warnings = list(),

        # Clear tabular and narrative outputs. Called only once nothing can refuse the run any more.
        .clearOutputs = function() {
            private$.layoutTable()
            self$results$table$setNote("seed", NULL)
            self$results$table$setNote("padj", NULL)
            # module audit 2026-12-07 [LOW] (C2): "" is skipped by the client, so a panel left ticked
            # kept the previous text; "<div></div>" actually clears it.
            self$results$interpretation$setContent("<div></div>")
            self$results$summary$setContent("<div></div>")
            self$results$assumptions$setContent("<div></div>")
            self$results$about$setContent("<div></div>")
        },

        # Groups the table has rows for: factor levels in level order (also the unused ones, .init()
        # sees no rows), otherwise the values in order of appearance. NULL without Split By.
        .groupLevels = function() {
            if (is.null(self$options$grvar)) return(NULL)
            x <- self$data[[private$.resolveName(self$options$grvar)]]
            lv <- if (is.factor(x)) levels(x) else as.character(unique(x))
            lv[!is.na(lv)]
        },

        # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: one row per pair of variables and group,
        #   laid out in .init() and filled in .run() with setRow() (guide section 6)
        .layoutTable = function() {
            vars <- unique(self$options$dep)
            labels <- list()
            if (length(vars) >= 2L) {
                pairs <- utils::combn(vars, 2L)
                groups <- if (is.null(self$options$grvar)) "All" else private$.groupLevels()
                for (g in groups) for (i in seq_len(ncol(pairs)))
                    labels[[length(labels) + 1L]] <- list(var1 = .safeCellText(pairs[1L, i]),
                                                          var2 = .safeCellText(pairs[2L, i]),
                                                          group = .safeCellText(g))
            }
            .layoutRows(self$results$table, seq_along(labels), labels)
            labels
        },

        .addWarning = function(type, message) {
            private$.warnings[[length(private$.warnings) + 1]] <- list(
                type = type,
                message = message
            )
        },

        .displayWarnings = function() {
            .renderNativeNotices(self, private$.warnings)
        },

        # Resolve possible B64-encoded column names supplied by jamovi.
        # Row filtering never changes column names, so resolving against
        # self$data (default) or a prepared subset is equivalent. Single
        # source of truth used by every code path (validation, data prep,
        # table, interpretation) so B64 handling stays consistent.
        .resolveName = function(var, data = NULL) {
            if (is.null(var)) return(NULL)
            if (is.null(data)) data <- self$data
            if (var %in% names(data)) return(var)
            b64 <- jmvcore::toB64(var)
            if (b64 %in% names(data)) return(b64)
            var
        },

        # Single source of truth for the getting-started welcome HTML,
        # shared by .init and .run to avoid drift between two copies.
        .welcomeMessage = function() {
            paste0(
                "<div style='background-color: rgba(33, 163, 188, 0.10); border-left: 4px solid #1976d2; padding: 14px 16px; margin: 10px 0; border-radius: 4px; color: inherit;'>",
                "<h3 style='margin-top: 0; color: inherit;'>", .("Correlation Matrix Analysis"), "</h3>",
                "<p><strong>", .("What this does:"), "</strong> ", .("Analyzes linear, rank-based, robust, or Bayesian relationships between continuous variables (e.g., biomarker levels, lab values, imaging metrics)."), "</p>",
                "<p><strong>", .("Quick Start:"), "</strong></p>",
                "<ol style='margin: 6px 0 10px 18px;'>",
                "<li>", .("Select 2 or more continuous variables."), "</li>",
                "<li>", .("Choose a correlation method (Pearson, Spearman, 20% Winsorized Pearson, or Bayesian Pearson)."), "</li>",
                "<li>", .("Optionally split by a categorical variable (e.g., tumor grade or treatment arm)."), "</li>",
                "<li>", .("Enable Partial correlations (with 3+ variables) to control for confounding variables."), "</li>",
                "</ol>",
                "<p><strong>", .("Correlation Types:"), "</strong><br>",
                "\u2022 <strong>", .("Zero-order:"), "</strong> ", .("Direct association between each pair of variables."), "<br>",
                "\u2022 <strong>", .("Partial:"), "</strong> ", .("Association between each pair while controlling for all other selected variables."), "</p>",
                "<p style='margin-bottom: 0; font-size: 0.92em;'>", .("Please cite jamovi and the packages listed in the References section below."), "</p>",
                "</div>"
            )
        },

        # init ----
        .init = function() {
            private$.layoutTable()

            # Show welcome message when no variables or insufficient variables are selected
            if (is.null(self$options$dep) || length(self$options$dep) < 2) {

                self$results$todo$setContent(private$.welcomeMessage())
                return()
            }



            # Use configurable plot dimensions with safe numeric bounds
            plotwidth <- suppressWarnings(as.integer(self$options$plotwidth))
            if (length(plotwidth) != 1L || is.na(plotwidth) || plotwidth < 300L || plotwidth > 1200L)
                plotwidth <- 600L
            plotheight <- suppressWarnings(as.integer(self$options$plotheight))
            if (length(plotheight) != 1L || is.na(plotheight) || plotheight < 300L || plotheight > 800L)
                plotheight <- 450L

            self$results$plot$setSize(plotwidth, plotheight)

            if (!is.null(self$options$grvar)) {

                mydata <- self$data

                # Resolve the possibly B64-encoded column name, as every other
                # code path does. Indexing with the raw name returns NULL when
                # jamovi encodes it, and nlevels(as.factor(NULL)) is 0, which
                # would size the grouped plot to zero width.
                grvar <- private$.resolveName(self$options$grvar, mydata)

                # Unused factor levels do not need panels or a larger raster canvas.
                num_levels <- .jjPanelCount(mydata[[grvar]])

                self$results$plot2$setSize(min(num_levels * plotwidth, 4096), plotheight)

            }


        },

        # Optimized data preparation with caching
        .prepareData = function(force_refresh = FALSE) {
            # Hash-based invalidation including selected column values so
            # in-place cell edits with unchanged dim/names never return stale data.
            mydata <- self$data
            resolve_name <- function(var) private$.resolveName(var, mydata)
            sel_cols <- character(0)
            if (!is.null(self$options$dep) && length(self$options$dep) > 0L)
                sel_cols <- c(sel_cols, vapply(self$options$dep, resolve_name, character(1)))
            if (!is.null(self$options$grvar))
                sel_cols <- c(sel_cols, resolve_name(self$options$grvar))
            sel_cols <- unique(sel_cols[sel_cols %in% names(mydata)])
            data_slice <- if (length(sel_cols) > 0L) mydata[, sel_cols, drop = FALSE] else NULL

            current_data_hash <- digest::digest(list(
                dep = self$options$dep,
                grvar = self$options$grvar,
                naHandling = self$options$naHandling,
                data_dim = dim(mydata),
                col_names = names(mydata),
                data_slice = data_slice
            ), algo = "md5")

            if (!is.null(private$.processedData) &&
                !is.null(private$.data_hash) &&
                private$.data_hash == current_data_hash &&
                !force_refresh) {
                return(private$.processedData)
            }

            for (v in self$options$dep) {
                nm <- resolve_name(v)
                x <- jmvcore::toNumeric(mydata[[nm]])
                if (!is.numeric(x)) jmvcore::reject(.("Correlation variables must be numeric."))
                x[!is.finite(x)] <- NA_real_
                mydata[[nm]] <- x
            }


            # SELECTIVE NA OMISSION - only remove rows with NAs in selected correlation variables
            # This prevents dropping patients with NAs in unused columns
            if (!is.null(self$options$dep) && length(self$options$dep) >= 2) {
                relevant_cols <- vapply(self$options$dep, resolve_name, character(1))

                # Add grouping variable if present
                if (!is.null(self$options$grvar)) {
                    grp_col <- resolve_name(self$options$grvar)
                    mydata[[grp_col]] <- .jjNormalizeFactorNA(mydata[[grp_col]])
                    relevant_cols <- c(relevant_cols, grp_col)
                }

                private$.checkpoint()

                if (self$options$naHandling == "listwise") {
                    private$.n_before <- nrow(mydata)
                    mydata <- mydata[complete.cases(mydata[relevant_cols]), ]
                    private$.n_after <- nrow(mydata)
                } else {
                    private$.n_before <- nrow(mydata)
                    private$.n_after <- nrow(mydata)
                }
            }

            # Cache the processed data
            private$.processedData <- mydata
            private$.data_hash <- current_data_hash
            return(mydata)
        },

        # Shared validation helper
        .validateInputs = function() {
            if (length(self$options$dep) < 2)
                return(FALSE)
            if (nrow(self$data) == 0)
                jmvcore::reject(.('Data contains no complete rows. Please check for missing values in selected variables.'))

            # Enhanced validation for correlation analysis
            mydata <- self$data
            resolve_name <- function(var) private$.resolveName(var, mydata)

            # Check if variables exist in data
            for (var in self$options$dep) {
                varname <- resolve_name(var)
                if (!(varname %in% names(mydata)))
                    jmvcore::reject(.fmt(.('Variable "{var}" not found in data. Please select valid variables and re-run.'), var = var))
            }

            # VALIDATE NUMERIC VARIABLES - check for categorical
            numeric_vars <- 0
            factor_warnings <- character()
            constant_vars <- character()
            sparse_vars <- character()

            for (var in unique(self$options$dep)) {
                private$.checkpoint()  # Before numeric conversion operations

                # Check if variable is a factor BEFORE conversion
                varname <- resolve_name(var)

                # An ordinal integer column arrives as an ordered factor carrying its
                # codes in the "values" attribute; toNumeric() recovers them, and a
                # (Spearman) correlation of an ordinal grade is legitimate. Only a
                # nominal factor, or text with no numeric codes, is categorical.
                col_v <- mydata[[varname]]
                if (is.factor(col_v) &&
                    !(is.ordered(col_v) && !is.null(attr(col_v, "values", exact = TRUE)))) {
                    factor_warnings <- c(factor_warnings, var)
                }

                num_vals <- jmvcore::toNumeric(mydata[[varname]])
                num_vals <- num_vals[is.finite(num_vals)]

                if (length(num_vals) >= 3) {  # Minimum observations for correlation
                    if (length(unique(num_vals)) >= 2) {  # Must have variation
                        numeric_vars <- numeric_vars + 1
                    } else {
                        constant_vars <- c(constant_vars, var)
                    }
                } else {
                    sparse_vars <- c(sparse_vars, var)
                }
            }

            # A constant column is undefined for correlation: it produces a row
            # of NAs in the table and is silently dropped from the figure, so
            # say so instead of leaving the user to guess.
            if (length(constant_vars) > 0)
                private$.addWarning("WARNING", sprintf(
                    .('%s has no variation (a single value), so its correlations are undefined: those rows are blank in the table and the variable is omitted from the plot.'),
                    htmltools::htmlEscape(paste(constant_vars, collapse = ', '))))

            # Stop if correlating category codes
            if (length(factor_warnings) > 0)
                jmvcore::reject(.fmt(.('Correlation analysis requires numeric variables. The following are categorical: {vars}. Please select continuous numeric variables.'), vars = paste(factor_warnings, collapse = ', ')))

            if (numeric_vars < 2) {
                why <- c(
                    if (length(sparse_vars)) .fmt(.('fewer than 3 non-missing values: {vars}'), vars = paste(sparse_vars, collapse = ', ')),
                    if (length(constant_vars)) .fmt(.('no variation: {vars}'), vars = paste(constant_vars, collapse = ', ')))
                jmvcore::reject(.fmt(
                    .('Correlation analysis requires at least 2 numeric variables, each with at least 3 non-missing values and some variation; {n} qualify ({why}).'),
                    n = numeric_vars, why = if (length(why)) paste(why, collapse = '; ') else .('too few variables selected')))
            }

            # Validate grouping variable has at least one non-missing row
            if (!is.null(self$options$grvar)) {
                grp_col <- resolve_name(self$options$grvar)
                split_values <- .jjNormalizeFactorNA(mydata[[grp_col]])
                if (grp_col %in% names(mydata) && all(is.na(split_values))) {
                    jmvcore::reject(.fmt(
                        .('Grouping variable "{var}" contains only missing values. Remove Split By or select a grouping variable with valid levels.'),
                        var = self$options$grvar))
                }
            }

            # Listwise deletion (and partial correlations) require rows complete
            # on every selected variable (excluding Inf/-Inf as non-finite).
            if (identical(self$options$naHandling, "listwise") || isTRUE(self$options$partial)) {
                cols <- vapply(unique(self$options$dep), resolve_name, character(1))
                sub_fin <- mydata[cols]
                for (cc in cols) {
                    v <- jmvcore::toNumeric(sub_fin[[cc]])
                    v[!is.finite(v)] <- NA_real_
                    sub_fin[[cc]] <- v
                }
                if (!is.null(self$options$grvar)) {
                    if (grp_col %in% names(mydata)) sub_fin[[grp_col]] <- split_values
                }
                n_complete <- sum(stats::complete.cases(sub_fin))
                if (n_complete < 3) {
                    n_missing <- vapply(cols, function(cc) sum(is.na(sub_fin[[cc]])), numeric(1))
                    worst <- unique(self$options$dep)[n_missing == max(n_missing)]
                    if (isTRUE(self$options$partial)) {
                        jmvcore::reject(.fmt(
                            .('Partial correlations require complete cases across all selected variables, leaving only {n} complete row(s). Most missing values are in: {vars}. Remove that variable or disable Partial Correlations.'),
                            n = n_complete, vars = paste(worst, collapse = ', ')))
                    } else {
                        jmvcore::reject(.fmt(
                            .('Listwise deletion leaves {n} complete row(s), too few for a correlation. Most missing values are in: {vars}. Remove that variable or switch Missing Data Handling to pairwise.'),
                            n = n_complete, vars = paste(worst, collapse = ', ')))
                    }
                }
            }

            return(TRUE)
        },

        # Optimized options preparation with caching
        .prepareOptions = function(force_refresh = FALSE) {
            # Create hash of current options to detect changes
            current_options_hash <- paste(
                paste(self$options$dep, collapse = ","),
                self$options$typestatistics, self$options$matrixtype, self$options$matrixmethod,
                self$options$siglevel, self$options$conflevel, self$options$padjustmethod, self$options$naHandling,
                self$options$k, self$options$partial,
                self$options$lowcolor, self$options$midcolor, self$options$highcolor,
                self$options$title, self$options$subtitle, self$options$caption,
                self$options$plotwidth, self$options$plotheight,
                self$options$bayesseed, self$options$originaltheme,
                collapse = "_"
            )

            if (!is.null(private$.processedOptions) && private$.options_hash == current_options_hash && !force_refresh) {
                return(private$.processedOptions)
            }

            # Process and validate statistical options (backend backstops for
            # direct R callers invoking run(noThrow = TRUE) past option checks).
            valid_types <- c("parametric", "nonparametric", "robust", "bayes")
            valid_mtype <- c("upper", "lower", "full")
            valid_mmeth <- c("square", "circle")
            valid_padj  <- c("holm", "none", "hochberg", "hommel", "bonferroni", "BH", "BY")
            valid_na    <- c("listwise", "pairwise")

            typestatistics <- self$options$typestatistics
            if (!is.character(typestatistics) || length(typestatistics) != 1L || !(typestatistics %in% valid_types))
                jmvcore::reject(.("Invalid correlation method selected."))

            siglevel <- self$options$siglevel
            if (!is.numeric(siglevel) || length(siglevel) != 1L || !is.finite(siglevel) || siglevel < 0 || siglevel > 1)
                jmvcore::reject(.("Significance level must be between 0 and 1."))

            conflevel <- self$options$conflevel
            if (!is.numeric(conflevel) || length(conflevel) != 1L || !is.finite(conflevel) || conflevel < 0.5 || conflevel > 0.999)
                jmvcore::reject(.("Confidence / credible level must be between 0.5 and 0.999."))

            padjustmethod <- self$options$padjustmethod
            if (!is.character(padjustmethod) || length(padjustmethod) != 1L || !(padjustmethod %in% valid_padj))
                jmvcore::reject(.("Invalid p-value adjustment method selected."))

            matrixtype <- if (is.character(self$options$matrixtype) && length(self$options$matrixtype) == 1L && self$options$matrixtype %in% valid_mtype) self$options$matrixtype else "upper"
            matrixmethod <- if (is.character(self$options$matrixmethod) && length(self$options$matrixmethod) == 1L && self$options$matrixmethod %in% valid_mmeth) self$options$matrixmethod else "square"
            naHandling <- if (is.character(self$options$naHandling) && length(self$options$naHandling) == 1L && self$options$naHandling %in% valid_na) self$options$naHandling else "listwise"
            k_val <- suppressWarnings(as.integer(self$options$k))
            if (length(k_val) != 1L || is.na(k_val) || k_val < 0L || k_val > 5L) k_val <- 2L

            # Process variables - dep is already a list of variables.
            # De-duplicate: ggcorrmat's tidyselect drops repeats, so a variable
            # selected twice produced a structural r = 1.000 row in the table
            # (and an extra test in the multiplicity correction) that the figure
            # never showed.
            myvars <- unique(self$options$dep)

            # Adjust partial flag if insufficient variables
            partial_flag <- isTRUE(self$options$partial)
            if (partial_flag && length(myvars) < 3) {
                partial_flag <- FALSE
            }

            # Process text parameters
            title <- if (is.character(self$options$title) && length(self$options$title) == 1L && nzchar(self$options$title)) self$options$title else NULL
            subtitle <- if (is.character(self$options$subtitle) && length(self$options$subtitle) == 1L && nzchar(self$options$subtitle)) self$options$subtitle else NULL
            caption <- if (is.character(self$options$caption) && length(self$options$caption) == 1L && nzchar(self$options$caption)) self$options$caption else NULL

            # Process and validate colors so an invalid color string falls back
            # to the default with a warning instead of crashing plot rendering.
            raw_cols <- c(low = self$options$lowcolor, mid = self$options$midcolor, high = self$options$highcolor)
            def_cols <- c(low = "#E69F00", mid = "white", high = "#009E73")
            bad_cols <- character(0)
            valid_cols <- character(3)
            for (ci_idx in seq_along(raw_cols)) {
                col_val <- raw_cols[ci_idx]
                ok_col <- is.character(col_val) && length(col_val) == 1L && nzchar(col_val) &&
                    tryCatch({ grDevices::col2rgb(col_val); TRUE }, error = function(e) FALSE)
                if (ok_col) {
                    valid_cols[ci_idx] <- col_val
                } else {
                    valid_cols[ci_idx] <- def_cols[ci_idx]
                    bad_cols <- c(bad_cols, sprintf("%s='%s'", names(raw_cols)[ci_idx], as.character(col_val)))
                }
            }
            private$.invalid_colors <- bad_cols
            colors <- unname(valid_cols)

            # Process ggcorrplot.args
            # pch.cex must be carried over from ggstatsplot's own default
            # (list(method = "square", outline.color = "black", pch.cex = 14)):
            # passing this list REPLACES that default, and ggcorrplot's own
            # formal is 5, which draws the non-significance cross small enough
            # to sit on top of the printed coefficient ("0.02" renders "0X2").
            ggcorrplot.args <- list(
                method = matrixmethod,
                outline.color = "black",
                pch.cex = 14
            )

            # Cache the processed options
            options_list <- list(
                typestatistics = typestatistics,
                myvars = myvars,
                matrixtype = matrixtype,
                ggcorrplot.args = ggcorrplot.args,
                siglevel = siglevel,
                conflevel = conflevel,
                padjustmethod = padjustmethod,
                k = k_val,
                partial = partial_flag,
                naHandling = naHandling,
                colors = colors,
                title = title,
                subtitle = subtitle,
                caption = caption
            )
            private$.processedOptions <- options_list
            private$.options_hash <- current_options_hash
            return(options_list)
        },

        # Clinical interpretation helper for correlation results.
        # `symbol` names the coefficient actually computed (r / rho / winsorized
        # r), `alpha` is the user's significance level and `adjusted` says
        # whether p_value has been corrected for multiple comparisons - all
        # three were previously hard-coded to Pearson, 0.05 and "unadjusted".
        .interpretCorrelation = function(r, p_value, bf = NA_real_, method = "Pearson",
                                         symbol = "r", alpha = 0.05, adjusted = FALSE,
                                         var1 = "Variable 1", var2 = "Variable 2") {
            if (is.na(r)) return(.("Unable to interpret correlation"))

            # module audit 2026-12-07 [LOW] (C5): the module's one strength convention,
            # Mukaka (2012) via the shared .correlationBandKey(), so the same r gets the same
            # word here as in jjscatterstats and linechart. Each band is one whole sentence.
            abs_r <- abs(r)
            band_key <- .correlationBandKey(r)
            if (band_key != "negligible")
                band_key <- paste0(if (r > 0) "pos_" else "neg_", band_key)
            band_tpl <- switch(band_key,
                negligible      = .("The correlation between {var1} and {var2} ({sym} = {r}) is negligible in magnitude."),
                pos_weak        = .("The correlation between {var1} and {var2} ({sym} = {r}) is a weak positive association."),
                pos_moderate    = .("The correlation between {var1} and {var2} ({sym} = {r}) is a moderate positive association."),
                pos_strong      = .("The correlation between {var1} and {var2} ({sym} = {r}) is a strong positive association."),
                pos_very_strong = .("The correlation between {var1} and {var2} ({sym} = {r}) is a very strong positive association."),
                neg_weak        = .("The correlation between {var1} and {var2} ({sym} = {r}) is a weak negative association."),
                neg_moderate    = .("The correlation between {var1} and {var2} ({sym} = {r}) is a moderate negative association."),
                neg_strong      = .("The correlation between {var1} and {var2} ({sym} = {r}) is a strong negative association."),
                neg_very_strong = .("The correlation between {var1} and {var2} ({sym} = {r}) is a very strong negative association."))

            # Determine the evidence statement. Bayesian analysis has no
            # p-value, so the Bayes factor carries the evidence using Jeffreys
            # (1961) / Lee & Wagenmakers (2013) conventions. Frequentist
            # significance is evaluated against `alpha` FIRST (so alpha < 0.001
            # cannot contradict itself), and `<` is HTML-escaped as `&lt;`.
            if (is.na(p_value) && is.na(bf) && identical(self$options$typestatistics, "bayes")) {
                return(paste(
                    .fmt(band_tpl, var1 = htmltools::htmlEscape(var1),
                         var2 = htmltools::htmlEscape(var2), sym = symbol, r = sprintf("%.3f", r)),
                    .("The Bayes factor is unavailable for this pair. Its posterior estimate alone cannot establish the strength of evidence.")
                ))
            }
            if (!is.na(bf) && is.na(p_value)) {
                is_notable <- bf >= 3
                bf_str <- base::format(signif(bf, 3), scientific = (bf >= 1e5 || (bf > 0 && bf < 1e-3)))
                significance <-
                    # Jeffreys (1961) / Lee & Wagenmakers (2013) grades, the same scale
                    # jjscatterstats uses (release review 1.2.1).
                    if (bf >= 100)       sprintf(.("supported by extreme evidence for a correlation (BF<sub>10</sub> = %s)"), bf_str)
                    else if (bf >= 30)   sprintf(.("supported by very strong evidence for a correlation (BF<sub>10</sub> = %s)"), bf_str)
                    else if (bf >= 10)   sprintf(.("supported by strong evidence for a correlation (BF<sub>10</sub> = %s)"), bf_str)
                    else if (bf >= 3)    sprintf(.("supported by moderate evidence for a correlation (BF<sub>10</sub> = %s)"), bf_str)
                    else if (bf > 1 / 3) sprintf(.("supported only by anecdotal, inconclusive evidence (BF<sub>10</sub> = %s)"), bf_str)
                    else                 sprintf(.("not supported: the evidence favors no correlation (BF<sub>10</sub> = %s)"), bf_str)
            } else if (is.na(p_value)) {
                is_notable <- FALSE
                significance <- .("of undetermined significance")
            } else {
                is_notable <- p_value < alpha
                # Format p with enough precision to distinguish p vs alpha even
                # when the user sets alpha < 0.001.
                pv <- .jjPValueNearCutoff(p_value, alpha, 3L)
                if (is.null(pv))
                    pv <- if (p_value < 0.001 && alpha < 0.001)
                        base::format(signif(p_value, 3), scientific = p_value < 1e-4)
                    else
                        sprintf("%.3f", p_value)
                significance <-
                    if (is_notable) {
                        if (p_value < 0.001 && alpha >= 0.001) {
                            if (adjusted) .("statistically significant (adjusted p &lt; 0.001)")
                            else          .("statistically significant (p &lt; 0.001)")
                        } else {
                            if (adjusted) sprintf(.("statistically significant (adjusted p = %s)"), pv)
                            else          sprintf(.("statistically significant (p = %s)"), pv)
                        }
                    } else {
                        if (adjusted) sprintf(.("not statistically significant (adjusted p = %s)"), pv)
                        else          sprintf(.("not statistically significant (p = %s)"), pv)
                    }
            }

            # Generate clinical interpretation
            interpretation <- paste(
                .fmt(band_tpl, var1 = htmltools::htmlEscape(var1), var2 = htmltools::htmlEscape(var2),
                     sym = symbol, r = sprintf("%.3f", r)),
                sprintf(.("This estimate is %s, using %s."), significance, htmltools::htmlEscape(method))
            )

            # Add clinical guidance (wording matches the Mukaka band above)
            if (abs_r >= 0.3 - 1e-12 && is_notable) {
                guidance <- .("<br><strong>Clinical Note:</strong> Clinical importance depends on the outcome, the study context, the interval estimate, and a prespecified criterion for a meaningful association.")
            } else if (abs_r < 0.3 - 1e-12) {
                guidance <- .("<br><strong>Clinical Note:</strong> The estimated correlation is negligible by this descriptive convention. Clinical importance depends on context, uncertainty and a prespecified clinical criterion.")
            } else {
                guidance <- switch(sub("^(pos|neg)_", "", band_key),
                    weak        = .("<br><strong>Clinical Note:</strong> Although the correlation appears weak, the evidence for it is not conclusive at the chosen threshold."),
                    moderate    = .("<br><strong>Clinical Note:</strong> Although the correlation appears moderate, the evidence for it is not conclusive at the chosen threshold."),
                    strong      = .("<br><strong>Clinical Note:</strong> Although the correlation appears strong, the evidence for it is not conclusive at the chosen threshold."),
                    .("<br><strong>Clinical Note:</strong> Although the correlation appears very strong, the evidence for it is not conclusive at the chosen threshold."))
            }

            return(paste0(interpretation, guidance))
        },

        # Validation with clinical warnings
        .validateClinicalInputs = function() {
            # Check minimum sample size for reliable correlations.
            # Use the effective complete-case N over the selected variables
            # (and grouping variable when set) rather than the raw row count,
            # and also check per-group complete-case sizes so a tiny subgroup
            # (e.g. n = 5 inside a N = 30 cohort) is never silently cleared.
            dep_cols <- vapply(unique(self$options$dep),
                               function(v) private$.resolveName(v),
                               character(1))
            dep_cols <- dep_cols[dep_cols %in% names(self$data)]
            grp_col <- if (!is.null(self$options$grvar)) private$.resolveName(self$options$grvar) else NULL
            has_grp <- !is.null(grp_col) && grp_col %in% names(self$data)
            if (has_grp) split_values <- .jjNormalizeFactorNA(self$data[[grp_col]])

            effective_n <- tryCatch({
                if (length(dep_cols) >= 2) {
                    cols <- if (has_grp) c(dep_cols, grp_col) else dep_cols
                    sub <- self$data[, cols, drop = FALSE]
                    for (cc in dep_cols) {
                        x <- jmvcore::toNumeric(sub[[cc]])
                        x[!is.finite(x)] <- NA_real_
                        sub[[cc]] <- x
                    }
                    if (has_grp) sub[[grp_col]] <- split_values
                    if (identical(self$options$naHandling, "pairwise") && !isTRUE(self$options$partial)) {
                        sub_p <- if (has_grp) sub[!is.na(sub[[grp_col]]), dep_cols, drop = FALSE] else sub[, dep_cols, drop = FALSE]
                        min_n <- Inf
                        for (i in seq_len(length(dep_cols) - 1L)) {
                            for (j in seq.int(i + 1L, length(dep_cols))) {
                                nij <- sum(stats::complete.cases(sub_p[[i]], sub_p[[j]]))
                                if (nij < min_n) min_n <- nij
                            }
                        }
                        if (is.finite(min_n)) min_n else 0L
                    } else {
                        sum(stats::complete.cases(sub))
                    }
                } else {
                    nrow(self$data)
                }
            }, error = function(e) nrow(self$data))

            if (effective_n < 20) {
                # module audit 2026-12-07 [LOW]: under pairwise deletion the number is the
                # smallest pairwise N, not a count of complete cases.
                pairwise_n <- identical(self$options$naHandling, "pairwise") && !isTRUE(self$options$partial)
                private$.addWarning("STRONG_WARNING", if (pairwise_n)
                    sprintf(.('Small sample size (N = %d for the pair with the fewest complete observations). Correlations with N < 20 may be unreliable. Consider collecting more data or interpreting results cautiously.'), effective_n)
                else
                    sprintf(.('Small sample size (N = %d complete cases). Correlations with N < 20 may be unreliable. Consider collecting more data or interpreting results cautiously.'), effective_n))
            } else if (has_grp && length(dep_cols) >= 2) {
                # Check per-group effective N when total N >= 20
                small_grps <- tryCatch({
                    sub <- self$data[, c(dep_cols, grp_col), drop = FALSE]
                    for (cc in dep_cols) {
                        x <- jmvcore::toNumeric(sub[[cc]])
                        x[!is.finite(x)] <- NA_real_
                        sub[[cc]] <- x
                    }
                    grp_vals <- split_values
                    lvls <- unique(grp_vals[!is.na(grp_vals)])
                    if (is.factor(grp_vals)) lvls <- lvls[order(as.integer(lvls))]
                    out_small <- character(0)
                    for (lvl in lvls) {
                        keep <- !is.na(grp_vals) & grp_vals == lvl
                        n_g <- if (identical(self$options$naHandling, "listwise") || isTRUE(self$options$partial)) {
                            sum(stats::complete.cases(sub[keep, dep_cols, drop = FALSE]))
                        } else {
                            # Minimum pairwise N in this group
                            min_n <- Inf
                            sub_g <- sub[keep, dep_cols, drop = FALSE]
                            for (i in seq_len(length(dep_cols) - 1L)) {
                                for (j in seq.int(i + 1L, length(dep_cols))) {
                                    nij <- sum(stats::complete.cases(sub_g[[i]], sub_g[[j]]))
                                    if (nij < min_n) min_n <- nij
                                }
                            }
                            if (is.finite(min_n)) min_n else 0L
                        }
                        if (n_g > 0L && n_g < 20L) {
                            out_small <- c(out_small, sprintf("%s (n = %d)", htmltools::htmlEscape(as.character(lvl)), n_g))
                        }
                    }
                    out_small
                }, error = function(e) character(0))

                if (length(small_grps) > 0L) {
                    private$.addWarning("STRONG_WARNING", sprintf(
                        .('Small sample size in subgroup(s): %s. Correlations with n &lt; 20 may be unreliable. Consider collecting more data or interpreting subgroup results cautiously.'),
                        paste(small_grps, collapse = ', ')))
                }
            }

            # Check for too many variables (interpretation complexity)
            n_uniq_dep <- length(unique(self$options$dep))
            if (n_uniq_dep > 10) {
                private$.addWarning("WARNING", sprintf(.('Correlation matrix with %d variables may be complex to interpret. Consider focusing on key variables of interest.'), n_uniq_dep))
            }

            # Check partial correlations requirements
            if (self$options$partial && n_uniq_dep < 3) {
                private$.addWarning("WARNING", sprintf(.('Partial correlations require at least 3 variables to control for confounding. Found %d variable(s). Computing zero-order correlations instead.'), n_uniq_dep))
            }

            return(TRUE)
        },

        # Human-readable method name for each `typestatistics` option.
        # "robust" is 20% Winsorized Pearson (Wilcox, 2012; matching WRS2::wincor).
        .methodName = function(typestatistics) {
            switch(typestatistics,
                "parametric"    = .("Pearson"),
                "nonparametric" = .("Spearman"),
                "robust"        = .("Winsorized Pearson"),
                "bayes"         = .("Bayesian Pearson"),
                typestatistics)
        },

        .methodLabel = function(typestatistics) {
            sprintf(.("%s correlations"), private$.methodName(typestatistics))
        },

        # Sample-size phrase built from the per-pair N recorded by
        # .populateTable, so it matches the table's N column under both
        # listwise and pairwise deletion.
        .pairNLabel = function() {
            if (length(private$.pair_n) == 0)
                return(sprintf(.("%d observations"), nrow(private$.prepareData())))
            lo <- min(private$.pair_n); hi <- max(private$.pair_n)
            if (lo == hi) return(sprintf(.("%d observations"), hi))
            # .pair_n pools the per-GROUP Ns when a Split By variable is set, so a
            # spread there means unequal group sizes, NOT pairwise deletion. Saying
            # "pairwise deletion" for a complete, grouped dataset misattributes the
            # split to missing data - and it fired under the listwise DEFAULT.
            if (!is.null(self$options$grvar))
                sprintf(.("%d to %d observations per group"), lo, hi)
            else if (identical(self$options$naHandling, "pairwise"))
                sprintf(.("%d to %d observations per pair (pairwise deletion)"), lo, hi)
            else
                sprintf(.("%d to %d observations per pair"), lo, hi)
        },

        # Coefficient symbol for the method actually run. Printing "r" for a
        # Spearman or Bayesian estimate mislabels the statistic.
        .coefSymbol = function(typestatistics) {
            switch(typestatistics,
                "parametric"    = "r",
                "nonparametric" = "rho",
                "robust"        = .("r (winsorized)"),
                "bayes"         = .("rho (median posterior)"),
                "r")
        },

        # Generate clinical interpretation of correlation results.
        #
        # Consumes the same .computeCorrelations() result the table does, so the
        # narrative, the table and the plot describe one set of numbers. The
        # previous version ran its own stats::cor.test loop, which reported
        # Pearson values under the robust and Bayes labels, emitted "Unable to
        # calculate correlations with the selected options" for EVERY partial
        # correlation, counted significance against a hard-coded 0.05 rather
        # than the user's significance level, and printed "r =" for every
        # method.
        .generateInterpretation = function(mydata, options_data) {
            if (length(options_data$myvars) < 2) return()

            # With a Split By variable the plot and the table are computed PER
            # GROUP, but this panel pooled every row. Groups that correlate in
            # opposite directions cancel: +0.99 and -0.99 pool to +0.38, so the
            # narrative could report a weak, non-significant association over a
            # figure showing two near-perfect ones. Summarise each group.
            is_bayes <- identical(options_data$typestatistics, "bayes")
            notable_bands <- c("moderate", "strong", "very_strong")
            if (!is.null(self$options$grvar)) {
                grp_var  <- private$.resolveName(self$options$grvar, mydata)
                grp_vals <- mydata[[grp_var]]
                lvls <- unique(grp_vals[!is.na(grp_vals)])
                if (is.factor(grp_vals)) lvls <- lvls[order(as.integer(lvls))]

                parts <- character()
                for (lvl in lvls) {
                    keep <- !is.na(grp_vals) & grp_vals == lvl
                    sub_res <- private$.computeCorrelations(
                        mydata[keep, , drop = FALSE], options_data)
                    if (is.null(sub_res) || nrow(sub_res) == 0 || all(is.na(sub_res$r))) {
                        parts <- c(parts, sprintf(
                            .("<li><strong>%s</strong>: no computable correlations (constant variable or insufficient complete observations).</li>"),
                            htmltools::htmlEscape(as.character(lvl))))
                        next
                    }
                    valid_idx <- !is.na(sub_res$r)
                    n_valid <- sum(valid_idx)
                    sig <- if (is_bayes)
                               (!is.na(sub_res$bf) & sub_res$bf >= 3)
                           else (!is.na(sub_res$p_adj) & sub_res$p_adj < options_data$siglevel)
                    notable <- vapply(sub_res$r, .correlationBandKey, character(1)) %in% notable_bands
                    n_lo <- min(sub_res$n[valid_idx], na.rm = TRUE)
                    n_hi <- max(sub_res$n[valid_idx], na.rm = TRUE)
                    n_str <- if (n_lo == n_hi) base::format(n_hi) else .fmt(.("{lo} to {hi}"), lo = n_lo, hi = n_hi)
                    best_i <- which.max(abs(sub_res$r))
                    evidence <- if (is_bayes)
                        private$.bayesEvidence(sub_res$bf[valid_idx])
                    else
                        .fmt(.("{n} pairs meet the significance threshold."), n = sum(sig))
                    parts <- c(parts, sprintf(
                        .("<li><strong>%s</strong> (n = %s): %d of %d pairs moderate or stronger (|%s| \u2265 0.5). %s Largest magnitude: %s = %s (%s vs %s).</li>"),
                        htmltools::htmlEscape(as.character(lvl)),
                        n_str,
                        sum(notable), n_valid,
                        private$.coefSymbol(options_data$typestatistics),
                        evidence,
                        private$.coefSymbol(options_data$typestatistics),
                        sprintf("%.3f", sub_res$r[best_i]),
                        htmltools::htmlEscape(sub_res$var1[best_i]),
                        htmltools::htmlEscape(sub_res$var2[best_i])))
                }

                self$results$interpretation$setContent(paste0(
                    "<h4>", .("Correlation Analysis Summary"), "</h4>",
                    "<p>", sprintf(.("Correlations are computed separately within each level of <strong>%s</strong>, matching the figure and the table. Pooling the groups would be misleading whenever they differ in direction."),
                                   htmltools::htmlEscape(self$options$grvar)), "</p>",
                    "<ul>", paste(parts, collapse = ""), "</ul>",
                    "<p><strong>", .("Interpretation Notes:"), "</strong><br>",
                    "\u2022 ", if (is_bayes)
                        .("Each Bayes factor describes evidence within its group. A conclusion that correlations differ requires a direct between-group contrast.")
                    else
                        .("Each p-value tests the correlation within its group. A difference in statistical significance can occur even when the correlations are equal. A conclusion that correlations differ requires a direct between-group contrast."),
                    "<br>\u2022 ", .("Strength labels follow Mukaka (2012): |r| below 0.30 negligible, 0.30 to 0.50 weak, 0.50 to 0.70 moderate, 0.70 to 0.90 strong, 0.90 or above very strong. These bands and the Bayes factor thresholds (BF<sub>10</sub> \u2265 3; Jeffreys, 1961) are descriptive conventions, not clinical decision cutoffs."),
                    "<br>\u2022 ", .("Remember that correlation does not imply causation."), "</p>"))
                return()
            }

            res <- private$.computeCorrelations(mydata, options_data)
            if (is.null(res) || nrow(res) == 0) {
                self$results$interpretation$setContent(
                    .("<p>Unable to calculate correlations with the selected options.</p>"))
                return()
            }
            if (all(is.na(res$n)) || max(res$n, na.rm = TRUE) < 3) {
                self$results$interpretation$setContent(
                    .("Insufficient data for correlation interpretation."))
                return()
            }

            alpha      <- options_data$siglevel
            # correlation::correlation reports the method it actually ran, so
            # the label cannot drift from the computation.
            method_display <- unique(res$method)[1]
            symbol     <- private$.coefSymbol(options_data$typestatistics)
            n_vars     <- length(options_data$myvars)
            n_obs      <- max(res$n, na.rm = TRUE)
            n_min      <- min(res$n, na.rm = TRUE)
            n_corr     <- nrow(res)
            partial_on <- any(res$partial)

            # Significance is judged on the ADJUSTED p-value at the user's
            # significance level - the same rule the plot uses to cross out
            # cells. Bayesian output has no p-value; BF10 >= 3 is the
            # conventional threshold for "moderate evidence".
            sig <- if (is_bayes) (!is.na(res$bf) & res$bf >= 3)
                   else (!is.na(res$p_adj) & res$p_adj < alpha)
            notable <- vapply(res$r, .correlationBandKey, character(1)) %in% notable_bands

            sig_label <- if (options_data$padjustmethod == "none")
                sprintf(.("Significant correlations (unadjusted p &lt; %s)"), base::format(alpha))
            else
                sprintf(.("Significant correlations (%s-adjusted p &lt; %s)"),
                        private$.padjustLabel(options_data$padjustmethod), base::format(alpha))

            n_label <- if (n_min == n_obs) sprintf(.("%d observations"), n_obs)
                       else if (identical(options_data$naHandling, "pairwise"))
                           sprintf(.("%d to %d observations per pair (pairwise deletion)"), n_min, n_obs)
                       else sprintf(.("%d to %d observations per pair"), n_min, n_obs)

            correlation_type_info <- ""
            if (partial_on) {
                correlation_type_info <- paste0(
                    "<p><strong>", .("Partial Correlations Explained:"), "</strong><br>",
                    "\u2022 ", .("Partial correlations show the relationship between two variables while controlling for other retained variables in the analysis"), "<br>",
                    "\u2022 ", .("Unlike zero-order (regular) correlations, partial correlations adjust each pair linearly for the other selected variables; confounders that were not selected are not adjusted for"), "<br>",
                    "\u2022 ", .("Values closer to zero indicate a weaker association after this adjustment"), "<br>",
                    "\u2022 ", .("A strong partial correlation is an association that remains after linear adjustment for the other selected variables; it does not establish a direct or causal relationship"), "</p>"
                )
            } else if (isTRUE(self$options$partial) && n_vars < 3) {
                correlation_type_info <- paste0(
                    "<p><strong>", .("Partial Correlations Note:"), "</strong><br>",
                    "\u2022 ", .("Partial correlations require at least 3 variables to control for confounding effects"), "<br>",
                    "\u2022 ", .("With fewer than 3 variables, regular (zero-order) correlations are computed instead"), "</p>"
                )
            }

            interpretation <- paste0(
                "<h4>", .("Correlation Analysis Summary"), "</h4>",
                "<p><strong>", .("Analysis Details:"), "</strong><br>",
                "\u2022 ", sprintf(.("Variables selected: %d"), n_vars), "<br>",
                "\u2022 ", sprintf(.("Sample size: %s"), n_label), "<br>",
                "\u2022 ", sprintf(.("Method: %s"), htmltools::htmlEscape(method_display)), "<br>",
                "\u2022 ", if (partial_on) .("Correlation type: Partial") else .("Correlation type: Zero-order"), "<br>",
                "\u2022 ", sprintf(.("Possible pairs: %d"), n_corr), "</p>",

                correlation_type_info,

                "<p><strong>", .("Key Findings:"), "</strong><br>",
                "\u2022 ", sprintf(.("Moderate or stronger correlations (|%s| \u2265 0.5): %d"), symbol, sum(notable)), "<br>",
                "\u2022 ", if (is_bayes) private$.bayesEvidence(res$bf[is.finite(res$r)])
                else paste0(sig_label, ": ", sum(sig)), "</p>"
            )

            # Details for the strongest correlations
            if (any(notable)) {
                top <- res[notable, , drop = FALSE]
                top <- top[order(abs(top$r), decreasing = TRUE), , drop = FALSE]
                top <- utils::head(top, 5)

                interpretation <- paste0(interpretation,
                                         "<p><strong>", .("Notable Correlations:"), "</strong></p><ul>")
                for (i in seq_len(nrow(top))) {
                    interpretation <- paste0(
                        interpretation, "<li>",
                        private$.interpretCorrelation(
                            r          = top$r[i],
                            p_value    = if (is_bayes) NA_real_ else top$p_adj[i],
                            bf         = top$bf[i],
                            method     = method_display,
                            symbol     = symbol,
                            alpha      = alpha,
                            adjusted   = options_data$padjustmethod != "none",
                            var1       = top$var1[i],
                            var2       = top$var2[i]
                        ),
                        "</li>")
                }
                interpretation <- paste0(interpretation, "</ul>")
            }

            interpretation <- paste0(
                interpretation,
                "<p><strong>", .("Interpretation Notes:"), "</strong><br>",
                if (is_bayes || sum(sig) > 0) {
                    .("\u2022 These correlations are exploratory and hypothesis-generating; they describe association within this sample only.")
                } else {
                    .("\u2022 No correlations reached the chosen threshold. A non-significant result does not show that the variables are unrelated; report the coefficients with their intervals.")
                },
                "<br>\u2022 ", .("Strength labels follow Mukaka (2012): |r| below 0.30 negligible, 0.30 to 0.50 weak, 0.50 to 0.70 moderate, 0.70 to 0.90 strong, 0.90 or above very strong. These bands and the Bayes factor thresholds (BF<sub>10</sub> \u2265 3; Jeffreys, 1961) are descriptive conventions, not clinical decision cutoffs."),
                "<br>\u2022 ", .("Remember that correlation does not imply causation."),
                "<br>\u2022 ", .("Consider potential confounding variables in your analysis."),
                if (partial_on) {
                    paste0("<br>\u2022 ", .("Partial correlations show which associations remain after linear adjustment for the other selected variables; they cannot adjust for confounders that were not selected."))
                } else {
                    ""
                },
                "</p>"
            )

            self$results$interpretation$setContent(interpretation)
        },

        # run ----
        
.bayesEvidence = function(bf) {
    available <- !is.na(bf)
    if (!any(available))
        return(.("Bayes factors are unavailable. The evidence threshold could not be assessed."))
    report <- .fmt(.("{met} of {evaluated} available Bayes factors meet the threshold for at least moderate evidence (BF<sub>10</sub> \u2265 3)."),
                   met = sum(bf[available] >= 3), evaluated = sum(available))
    if (all(available)) return(report)
    paste(report, .fmt(.("Bayes factors were unavailable for {n} other pairs."), n = sum(!available)))
},

.run = function() {

    # Initialize warnings and per-run tracking state
    private$.warnings <- list()
    private$.winsor_collapsed <- character(0)
    private$.effective_partial <- FALSE
    private$.partial_fallback_groups <- character(0)
    private$.pearson_influential <- character(0)
    private$.pearson_curved <- character(0)
    private$.stratum_has_missing <- FALSE

    # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
    #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
    configured <- length(self$options$dep) >= 2
    if (configured) {
        if (nrow(self$data) == 0) {
            jmvcore::reject(.('Data contains no complete rows after filtering. Please check for missing values.'))
        }

        # Validate inputs before processing
        private$.validateInputs()
        private$.validateClinicalInputs()

        # Pre-process data and options for performance
        mydata <- private$.prepareData()
        options_data <- private$.prepareOptions()
    }

    # Initial Message ----
    if (!configured) {

        private$.clearOutputs()
        private$.displayWarnings()
        self$results$todo$setContent(private$.welcomeMessage())

        return()

    } else {

        if (length(private$.invalid_colors) > 0L) {
            private$.addWarning("WARNING", sprintf(
                .('Invalid color value(s) (%s) were replaced with default palette colors.'),
                htmltools::htmlEscape(paste(private$.invalid_colors, collapse = ", "))))
        }

        # Populate the correlation table exactly once here (grouped when a
        # grouping variable is set, ungrouped otherwise). It clears the previous
        # outputs itself, after the last check that can refuse the run.
        private$.populateTable(
            mydata, options_data,
            group = if (!is.null(self$options$grvar)) self$options$grvar else NULL
        )

        # Clear welcome message and show processing message
        todo <- .("<br>You have selected to use a correlation matrix to compare continuous variables.<br><hr>")

        self$results$todo$setContent(todo)

        if (length(private$.winsor_collapsed) > 0L) {
            private$.addWarning("WARNING", sprintf(
                .('20%% Winsorization collapsed %s to zero variance (common when at least 80%% of observations share one value, e.g., zero-inflated scores). Correlations involving this variable are undefined for the Winsorized Pearson method; consider Spearman (nonparametric) instead.'),
                htmltools::htmlEscape(paste(unique(private$.winsor_collapsed), collapse = ", "))))
        }

        if (isTRUE(options_data$partial) && private$.n_valid_pairs > 0L && !isTRUE(private$.effective_partial)) {
            private$.addWarning("WARNING", .('Fewer than 3 variables retained non-zero variation after preprocessing, so no control variable remained (q = 0). Zero-order correlations were computed instead of partial correlations.'))
        } else if (isTRUE(options_data$partial) && length(private$.partial_fallback_groups) > 0L) {
            private$.addWarning("WARNING", sprintf(
                .('In subgroup(s) %s, fewer than 3 variables retained non-zero variation after preprocessing, so zero-order correlations were computed there instead of partial correlations.'),
                htmltools::htmlEscape(paste(unique(private$.partial_fallback_groups), collapse = ", "))))
        }

        # Pearson's r assumes a straight-line relation not carried by one point; the
        # assumptions panel says so in general, this says which pairs break it.
        show_pairs <- function(pairs) {
            k <- length(pairs)
            if (k <= 5L) return(paste(pairs, collapse = "; "))
            .fmt(.("{pairs} and {more} more pair(s)"),
                 pairs = paste(pairs[1:5], collapse = "; "), more = k - 5L)
        }
        if (length(private$.pearson_influential) > 0L)
            private$.addWarning("WARNING", .fmt(
                .("A single observation drives the Pearson correlation of {pairs}: dropping one point changes r by more than 0.2 or leaves a variable with no variation. Inspect those points on the plot, or use the Winsorized Pearson (robust) or Spearman (nonparametric) correlation, which are far less sensitive to them."),
                pairs = show_pairs(private$.pearson_influential)))
        if (length(private$.pearson_curved) > 0L)
            private$.addWarning("WARNING", .fmt(
                .("Possible curvature for {pairs}. In at least one of the two directions, a quadratic fit explains over 15 percentage points more of the sample variation than a straight line. Chance can produce this pattern. Inspect the scatter plots before interpreting Pearson's r."),
                pairs = show_pairs(private$.pearson_curved)))

        if (self$options$showexplanations) {
            private$.generateAboutContent()
            private$.generateSummary(options_data)
            private$.checkAssumptions(options_data)
            private$.generateInterpretation(mydata, options_data)

        }

        # Missing-data disclosure. Emitted here rather than from the memoised
        # .prepareData() so it survives an option-only change (cache hit).
        if (!is.na(private$.n_before) && private$.n_before > private$.n_after) {
            n_dropped <- private$.n_before - private$.n_after
            private$.addWarning("WARNING", sprintf(
                .('%d of %d rows (%s%%) were excluded because they had a missing value in at least one selected variable. %d rows were analysed.'),
                n_dropped, private$.n_before,
                base::format(round(100 * n_dropped / private$.n_before, 1)),
                private$.n_after))
        } else if (identical(self$options$naHandling, "pairwise") &&
                   isTRUE(options_data$partial) &&
                   isTRUE(private$.stratum_has_missing) &&
                   length(private$.pair_n) > 0) {
            # Partial correlations control for all selected variables at once
            # and therefore require complete cases across all selected variables.
            n_excl <- private$.n_before - max(private$.pair_n)
            if (is.null(self$options$grvar) && n_excl > 0) {
                private$.addWarning("WARNING", sprintf(
                    .('Partial correlations control for all selected variables simultaneously and require complete cases across all selected variables: %d of %d rows were excluded despite pairwise selection (%d complete rows analysed).'),
                    n_excl, private$.n_before, max(private$.pair_n)))
            } else {
                private$.addWarning("WARNING", .('Partial correlations control for all selected variables simultaneously and use complete cases across all selected variables within each group.'))
            }
        } else if (identical(self$options$naHandling, "pairwise") &&
                   isTRUE(private$.stratum_has_missing) &&
                   length(private$.pair_n) > 0) {
            # Only emit when rows were actually missing in at least one pair/stratum.
            if (is.null(self$options$grvar)) {
                private$.addWarning("WARNING", sprintf(
                    .('Pairwise deletion: each correlation uses only the rows complete for that pair, so the per-pair sample size ranges from %d to %d of %d rows.'),
                    min(private$.pair_n), max(private$.pair_n), private$.n_before))
            } else {
                private$.addWarning("WARNING", sprintf(
                    .('Pairwise deletion: each subgroup correlation uses only the rows complete for that pair within its subgroup (per-pair subgroup sample sizes range from %d to %d).'),
                    min(private$.pair_n), max(private$.pair_n)))
            }
        }

        # Multiplicity burden. A correlation matrix runs one test per PAIR, so
        # the test count grows quadratically with the number of variables while
        # the panel still shows a single "p" column per row. With 15 variables
        # and no correction that is 105 tests, and on pure noise about six of
        # them clear p < 0.05 - which reads as six findings. The table footnote
        # said so quietly; anyone screening biomarkers needs it as a notice.
        # Bayesian analysis has no p-value, so there is nothing to correct.
        if (!identical(options_data$typestatistics, "bayes") &&
            identical(options_data$padjustmethod, "none") &&
            private$.n_valid_pairs > 1) {
            expected_fp <- private$.n_valid_pairs * options_data$siglevel
            private$.addWarning("STRONG_WARNING", sprintf(
                .('No correction for multiple comparisons is applied across %d correlation tests at a threshold of %s, so about %s of them are expected to reach significance by chance alone. Select a p-value adjustment (Holm is the default) or report these as exploratory rather than confirmatory.'),
                private$.n_valid_pairs,
                base::format(options_data$siglevel),
                base::format(round(expected_fp, 1))))
        }

        # Completion notice. This lives here rather than in .plot() because
        # .run() is the only place that renders private$.warnings.
        # Count the coefficients actually produced, not the table rows: a
        # constant variable yields a row of NAs that was being counted as a
        # computed correlation.
        if (private$.n_valid_pairs > 0) {
            partial <- private$.n_partial_pairs
            zero <- private$.n_valid_pairs - partial
            private$.addWarning("INFO", if (partial > 0L && zero > 0L)
                .fmt(.("Computed {partial} partial and {zero} zero-order {method} across the subgroups. Check the method for each pair."),
                     partial = partial, zero = zero,
                     method = private$.methodLabel(self$options$typestatistics))
                else if (partial > 0L)
                sprintf(.('Computed %d partial %s of %d variables.'),
                        private$.n_valid_pairs,
                        private$.methodLabel(self$options$typestatistics),
                        length(options_data$myvars))
                else
                sprintf(.('Computed %d zero-order %s of %d variables.'),
                        private$.n_valid_pairs,
                        private$.methodLabel(self$options$typestatistics),
                        length(options_data$myvars)))
        }

        # Display all collected warnings at the end
        private$.displayWarnings()

    }
},

.generateAboutContent = function() {
    about_content <- paste0(
        "<h3>", .("About Correlation Matrix"), "</h3>",
        "<hr>",
        "<p><b>", .("Purpose:"), "</b> ",
        .("This analysis creates a correlation matrix to visualize the relationships between multiple continuous variables. It helps in understanding the direction, magnitude, and significance of the associations between pairs of variables."), "</p>",
        "<p><b>", .("When to Use:"), "</b></p>",
        "<ul>",
        "<li><b>", .("Exploratory Data Analysis:"), "</b> ", .("To get a quick overview of the relationships between a set of variables."), "</li>",
        "<li><b>", .("Feature Selection:"), "</b> ", .("To identify highly correlated variables that may be redundant in a predictive model."), "</li>",
        "<li><b>", .("Publication:"), "</b> ", .("To create a publication-ready summary of the associations between your variables of interest."), "</li>",
        "</ul>",
        "<p><b>", .("Key Features:"), "</b></p>",
        "<ul>",
        "<li>", .("Supports Pearson, Spearman, 20% Winsorized robust, and Bayesian correlation methods."), "</li>",
        "<li>", .("Can be split by a grouping variable to compare correlations across subgroups."), "</li>",
        "<li>", .("Can compute partial correlations to control for confounding variables."), "</li>",
        "<li>", .("Provides options for p-value adjustment, theming, and customizing the plot."), "</li>",
        "</ul>",
        "<hr>"
    )
    self$results$about$setContent(about_content)
},

        .generateSummary = function(options_data) {
    n_vars <- length(options_data$myvars)
    # Report the N the correlations were actually computed on. Under pairwise
    # deletion nrow() of the (unfiltered) frame is larger than every pair's N.
    n_label <- private$.pairNLabel()
    # Say whether that N is pooled or per group: with a Split By variable the
    # figure and table are per group, so a bare pooled count misdescribes them.
    if (!is.null(self$options$grvar))
        n_label <- sprintf(.("%s, analyzed separately within each level of %s"),
                           n_label, htmltools::htmlEscape(self$options$grvar))
    method_name <- private$.methodName(options_data$typestatistics)
    partial <- private$.n_partial_pairs
    zero <- private$.n_valid_pairs - partial
    corr_type <- if (partial > 0L && zero > 0L) {
        .fmt(.("{partial} partial and {zero} zero-order correlations across the subgroups"),
             partial = partial, zero = zero)
    } else if (partial > 0L) .("Partial") else .("Zero-order")

    summary_text <- paste0(
        "<h4>", .("Analysis Summary"), "</h4>",
        "<p><b>", .("Variables selected:"), "</b> ", n_vars, "</p>",
        "<p><b>", .("Sample size:"), "</b> ", n_label, "</p>",
        "<p><b>", .("Method:"), "</b> ", sprintf(.("%s correlation"), method_name), "</p>",
        "<p><b>", .("Correlation type:"), "</b> ", corr_type, "</p>"
    )

    self$results$summary$setContent(summary_text)
},

# Subset a prepared frame to the selected variables and restore the
# user-facing names, resolving possibly B64-encoded column names via
# .resolveName so downstream helpers see identical variable labels.
.plotFrame = function(df, myvars, extra = NULL) {
    resolved <- vapply(myvars, function(v) private$.resolveName(v, df), character(1))
    if (!is.null(extra))
        resolved <- c(resolved, private$.resolveName(extra, df))
    out <- df[, resolved, drop = FALSE]
    names(out) <- c(myvars, if (!is.null(extra)) extra)
    out
},

# 20% tail-clamping Winsorization matching WRS2::winval(..., tr = 0.2)
.winsorizeVec = function(v, tr = 0.2) {
    .jjWinsorize(v, tr)
},

# Single unified correlation engine shared by the table, the clinical
# interpretation, and both plot methods (.plot and .plot2).
#
# Uses safe internal syntactic names (v1..vp) so spaces, symbols and non-ASCII
# column names never break formula-based helpers; enforces complete cases and
# exact df = n - 2 - q (and CI SE = 1 / sqrt(n - 3 - q)) for partial
# correlations; rank-transforms BEFORE partialing for partial Spearman and
# winsorizes BEFORE partialing for partial robust; applies Wilcox's df = h - 2
# test and seeded percentile-bootstrap CI for Winsorized Pearson; and passes
# conflevel directly to parameters::model_parameters() for Bayesian HDIs.
.computeCorrelations = function(df, options_data) {
    myvars <- options_data$myvars
    p_vars <- length(myvars)
    if (p_vars < 2L) return(NULL)
    resolved <- vapply(myvars, function(v) private$.resolveName(v, df), character(1))
    if (!all(resolved %in% names(df))) return(NULL)

    cor_data <- df[, resolved, drop = FALSE]
    for (cc in names(cor_data)) {
        x <- jmvcore::toNumeric(cor_data[[cc]])
        x[!is.finite(x)] <- NA_real_
        cor_data[[cc]] <- x
    }
    # Safe syntactic column names internally; original myvars restored on output
    safe_names <- paste0("v", seq_len(p_vars))
    names(cor_data) <- safe_names

    type       <- options_data$typestatistics
    ci_lvl     <- options_data$conflevel
    partial_on <- isTRUE(options_data$partial) && p_vars >= 3L
    padj_meth  <- options_data$padjustmethod
    b_seed     <- if (type %in% c("bayes", "robust")) private$.bayesSeed() else NULL

    # Memoize across table, interpretation, and plot consumers so identical
    # data/options (especially expensive Bayesian MCMC draws) run once per cycle.
    cache_key <- digest::digest(list(
        myvars     = myvars,
        cor_data   = cor_data,
        type       = type,
        ci_lvl     = ci_lvl,
        partial_on = partial_on,
        padj_meth  = padj_meth,
        b_seed     = b_seed
    ), algo = "md5")
    if (cache_key %in% names(private$.corr_cache)) {
        cached <- private$.corr_cache[[cache_key]]
        if (length(cached$winsor_collapsed) > 0L)
            private$.winsor_collapsed <- unique(c(private$.winsor_collapsed, cached$winsor_collapsed))
        if (isTRUE(cached$effective_partial))
            private$.effective_partial <- TRUE
        return(cached$res)
    }

    z_crit     <- stats::qnorm(1 - (1 - ci_lvl) / 2)

    base_method <- switch(type,
        "nonparametric" = .("Spearman correlation"),
        "robust"        = .("Winsorized Pearson correlation"),
        "bayes"         = .("Bayesian Pearson correlation"),
        .("Pearson correlation")
    )
    partial_method <- switch(type,
        "nonparametric" = .("Partial Spearman correlation"),
        "robust"        = .("Partial Winsorized Pearson correlation"),
        "bayes"         = .("Partial Bayesian Pearson correlation"),
        .("Partial Pearson correlation")
    )
    effective_partial <- FALSE
    local_collapsed   <- character(0)

    # Pair index table in canonical upper-triangle order
    pair_i <- integer(0)
    pair_j <- integer(0)
    for (i in seq_len(p_vars - 1L)) {
        for (j in seq.int(i + 1L, p_vars)) {
            pair_i <- c(pair_i, i)
            pair_j <- c(pair_j, j)
        }
    }
    n_pairs <- length(pair_i)
    n_vec   <- rep(NA_integer_, n_pairs)
    r_vec   <- rep(NA_real_, n_pairs)
    lo_vec  <- rep(NA_real_, n_pairs)
    hi_vec  <- rep(NA_real_, n_pairs)
    p_vec   <- rep(NA_real_, n_pairs)
    bf_vec  <- rep(NA_real_, n_pairs)
    bayes_boundary <- rep(FALSE, n_pairs)
    bayes_failed   <- rep(FALSE, n_pairs)

    eval_bayes_r_n <- function(r_obs, n_eff) {
        if (is.na(r_obs) || is.na(n_eff) || n_eff < 3L) {
            return(list(r = NA_real_, lo = NA_real_, hi = NA_real_, bf = NA_real_))
        }
        if (abs(r_obs) >= 1 - 1e-12) {
            # At this numerical boundary the model does not provide a reliable
            # Bayes factor or posterior interval.
            return(list(r = NA_real_, lo = NA_real_, hi = NA_real_, bf = NA_real_,
                        boundary = TRUE))
        }
        # Exact sufficient-statistic representation of (r_obs, n_eff) for
        # BayesFactor::correlationBF (depends on x, y solely via r and n).
        # For partial correlations controlling for q covariates, n_eff = n - q
        # yields the exact Fisher (1924) / Wetzels & Wagenmakers (2012) / Ly et al.
        # (2018) marginal partial correlation likelihood.
        u <- seq_len(n_eff) - (n_eff + 1) / 2
        u <- u / sqrt(sum(u^2))
        w <- u^2 - mean(u^2)
        w <- w - sum(w * u) * u
        w <- w / sqrt(sum(w^2))
        v <- r_obs * u + sqrt(max(0, 1 - r_obs^2)) * w
        tryCatch({
            bf_obj <- suppressWarnings(BayesFactor::correlationBF(u, v, rscale = 0.707))
            mp <- suppressWarnings(parameters::model_parameters(
                bf_obj,
                ci = ci_lvl,
                ci_method = "hdi",
                test = "bf",
                dispersion = FALSE
            ))
            list(
                r  = as.numeric(mp$Median[1]),
                lo = as.numeric(mp$CI_low[1]),
                hi = as.numeric(mp$CI_high[1]),
                bf = as.numeric(mp$BF[1])
            )
        # module audit 2026-12-07 [LOW]: a sampler/summary error is a computation failure,
        # not a property of the data; flag it so the user gets its own notice.
        }, error = function(e) list(r = NA_real_, lo = NA_real_, hi = NA_real_, bf = NA_real_,
                                    failed = TRUE))
    }

    eval_bayes_pair <- function(xi, yi) {
        if (length(xi) < 3L || stats::sd(xi) == 0 || stats::sd(yi) == 0) {
            return(list(r = NA_real_, lo = NA_real_, hi = NA_real_, bf = NA_real_))
        }
        r_raw <- suppressWarnings(stats::cor(xi, yi))
        eval_bayes_r_n(r_raw, length(xi))
    }

    if (type %in% c("bayes", "robust")) {
        withr::local_seed(b_seed)
    }

    if (!partial_on) {
        for (k in seq_len(n_pairs)) {
            xi_all <- cor_data[[pair_i[k]]]
            yi_all <- cor_data[[pair_j[k]]]
            ok <- is.finite(xi_all) & is.finite(yi_all)
            n_ij <- sum(ok)
            n_vec[k] <- as.integer(n_ij)
            if (n_ij < 3L) next
            xi <- xi_all[ok]
            yi <- yi_all[ok]
            if (stats::sd(xi) == 0 || stats::sd(yi) == 0) next

            if (type == "parametric") {
                ct <- suppressWarnings(stats::cor.test(xi, yi, method = "pearson", conf.level = ci_lvl))
                rk <- unname(as.numeric(ct$estimate))
                r_vec[k] <- rk
                p_vec[k] <- as.numeric(ct$p.value)
                if (n_ij > 3L && is.finite(rk) && abs(rk) < 1 - 1e-15) {
                    lo_vec[k] <- as.numeric(ct$conf.int[1])
                    hi_vec[k] <- as.numeric(ct$conf.int[2])
                }
            } else if (type %in% c("nonparametric", "robust")) {
                st <- .jjPairCorrelation(self, xi, yi, type, ci_lvl)
                if (!isTRUE(st$valid)) {
                    if (any(st$collapsed)) {
                        collapsed <- myvars[c(pair_i[k], pair_j[k])[st$collapsed]]
                        local_collapsed <- unique(c(local_collapsed, collapsed))
                    }
                    next
                }
                r_vec[k] <- st$estimate
                p_vec[k] <- st$p.value
                lo_vec[k] <- st$conf.low
                hi_vec[k] <- st$conf.high
            } else if (type == "bayes") {
                private$.checkpoint()
                b_res <- eval_bayes_pair(xi, yi)
                r_vec[k]  <- b_res$r
                lo_vec[k] <- b_res$lo
                hi_vec[k] <- b_res$hi
                bf_vec[k] <- b_res$bf
                bayes_boundary[k] <- isTRUE(b_res$boundary)
                bayes_failed[k]   <- isTRUE(b_res$failed)
            }
        }
    } else {
        # Partial correlations control for all other variables simultaneously
        # and require complete cases across all selected variables.
        cc <- cor_data[stats::complete.cases(cor_data), , drop = FALSE]
        n_cc <- nrow(cc)
        if (n_cc < 3L) return(NULL)

        active <- vapply(cc, function(v) stats::sd(v) > 0, logical(1))
        act_idx <- which(active)
        p_act <- length(act_idx)
        if (p_act < 2L) return(NULL)

        X <- cc[, act_idx, drop = FALSE]

        # Transform BEFORE partialing so partial Spearman is rank-based
        # (monotone-invariant) and partial robust resists control-var outliers.
        if (type == "nonparametric") {
            X_work <- as.data.frame(lapply(X, rank, ties.method = "average"))
        } else if (type == "robust") {
            X_work <- as.data.frame(lapply(X, private$.winsorizeVec, tr = 0.2))
            still_var <- vapply(X_work, function(v) stats::sd(v) > 0, logical(1))
            if (!all(still_var)) {
                collapsed_names <- myvars[act_idx[!still_var]]
                local_collapsed <- unique(c(local_collapsed, collapsed_names))
                act_idx <- act_idx[still_var]
                # Bootstrap the same variables used in the fitted partial correlation.
                X <- X[, still_var, drop = FALSE]
                X_work <- X_work[, still_var, drop = FALSE]
                p_act <- length(act_idx)
                if (p_act < 2L) {
                    if (length(local_collapsed) > 0L)
                        private$.winsor_collapsed <- unique(c(private$.winsor_collapsed, local_collapsed))
                    return(NULL)
                }
            }
        } else {
            X_work <- X
        }

        q <- max(p_act - 2L, 0L)
        if (q == 0L) {
            # Keep the rows selected for the requested partial analysis. With no
            # varying control, use the ordinary estimator, including exact rank tails.
            options_data$partial <- FALSE
            return(private$.computeCorrelations(
                df[stats::complete.cases(cor_data), , drop = FALSE], options_data
            ))
        }
        effective_partial <- q >= 1L
        if (effective_partial) private$.effective_partial <- TRUE
        df_p <- n_cc - 2L - q
        # Refuse saturated / over-saturated partial systems (df <= 0)
        if (df_p <= 0L) return(NULL)

        R_mat <- tryCatch(stats::cor(X_work), error = function(e) NULL)
        if (is.null(R_mat) || any(!is.finite(R_mat))) return(NULL)
        P_mat <- tryCatch(solve(R_mat), error = function(e) NULL)
        if (is.null(P_mat) || any(!is.finite(P_mat)) || any(diag(P_mat) <= 0)) return(NULL)

        pcor_mat <- -P_mat / sqrt(outer(diag(P_mat), diag(P_mat)))
        pcor_mat <- pmin(pmax(pcor_mat, -1), 1)

        if (type == "bayes") {
            # Exact Fisher (1924) / Ly et al. (2018) marginal partial correlation
            # likelihood uses effective sample size n_eff = n - q (df_p = n_eff - 2 >= 1).
            n_eff <- n_cc - q
            for (k in seq_len(n_pairs)) {
                private$.checkpoint()
                n_vec[k] <- as.integer(n_cc)
                ai <- match(pair_i[k], act_idx)
                aj <- match(pair_j[k], act_idx)
                if (is.na(ai) || is.na(aj)) next
                rk <- as.numeric(pcor_mat[ai, aj])
                b_res <- eval_bayes_r_n(rk, n_eff)
                r_vec[k]  <- b_res$r
                lo_vec[k] <- b_res$lo
                hi_vec[k] <- b_res$hi
                bf_vec[k] <- b_res$bf
                bayes_boundary[k] <- isTRUE(b_res$boundary)
                bayes_failed[k]   <- isTRUE(b_res$failed)
            }
        } else {
            g <- if (type == "robust") floor(0.2 * n_cc) else 0L
            h <- n_cc - 2L * g
            df_test <- if (type == "robust") (h - 2L - q) else df_p
            if (df_test <= 0L) return(NULL)

            # For robust partial correlations, compute seeded percentile bootstrap CIs
            # by resampling complete rows simultaneously across all active variables.
            boot_pcor <- NULL
            if (type == "robust" && (n_cc - 3L - q) > 0L) {
                nboot <- 599L
                boot_pcor <- matrix(NA_real_, nrow = nboot, ncol = n_pairs)
                for (b in seq_len(nboot)) {
                    idx <- sample.int(n_cc, n_cc, replace = TRUE)
                    Xb <- as.data.frame(lapply(X[idx, , drop = FALSE], private$.winsorizeVec, tr = 0.2))
                    if (any(vapply(Xb, function(v) stats::sd(v) == 0, logical(1)))) next
                    Rb <- tryCatch(stats::cor(Xb), error = function(e) NULL)
                    if (is.null(Rb) || any(!is.finite(Rb))) next
                    Pb <- tryCatch(solve(Rb), error = function(e) NULL)
                    if (is.null(Pb) || any(!is.finite(Pb)) || any(diag(Pb) <= 0)) next
                    mb <- pmin(pmax(-Pb / sqrt(outer(diag(Pb), diag(Pb))), -1), 1)
                    for (k in seq_len(n_pairs)) {
                        ai <- match(pair_i[k], act_idx)
                        aj <- match(pair_j[k], act_idx)
                        if (!is.na(ai) && !is.na(aj)) boot_pcor[b, k] <- mb[ai, aj]
                    }
                }
            }

            for (k in seq_len(n_pairs)) {
                n_vec[k] <- as.integer(n_cc)
                ai <- match(pair_i[k], act_idx)
                aj <- match(pair_j[k], act_idx)
                if (is.na(ai) || is.na(aj)) next
                rk <- as.numeric(pcor_mat[ai, aj])
                r_vec[k] <- rk
                if (abs(rk) >= 1 - 1e-15) {
                    p_vec[k] <- 0
                } else {
                    # Exact Fisher (1924) df = n - 2 - q (and Wilcox df = h - 2 - q for robust)
                    t_val <- rk * sqrt(df_p / (1 - rk^2))
                    p_vec[k] <- 2 * stats::pt(-abs(t_val), df = df_test)
                    denom_ci <- n_cc - 3L - q
                    if (denom_ci > 0L) {
                        if (type == "robust" && !is.null(boot_pcor)) {
                            bvec <- sort(boot_pcor[is.finite(boot_pcor[, k]), k])
                            if (length(bvec) >= 50L) {
                                alpha_ci <- 1 - ci_lvl
                                nb <- length(bvec)
                                ilow <- max(1L, min(nb, as.integer(floor((alpha_ci / 2) * nb + 0.5))))
                                ihi  <- max(1L, min(nb, nb - ilow + 1L))
                                lo_vec[k] <- bvec[ilow]
                                hi_vec[k] <- bvec[ihi]
                            }
                        } else {
                            moe <- if (type == "nonparametric") {
                                z_crit * sqrt((1 + rk^2 / 2) / denom_ci)
                            } else {
                                z_crit / sqrt(denom_ci)
                            }
                            lo_vec[k] <- tanh(atanh(rk) - moe)
                            hi_vec[k] <- tanh(atanh(rk) + moe)
                        }
                    }
                }
            }
        }
    }

    if (length(local_collapsed) > 0L) {
        private$.winsor_collapsed <- unique(c(private$.winsor_collapsed, local_collapsed))
    }

    method_label <- if (effective_partial) partial_method else base_method

    p_adj <- if (all(is.na(p_vec))) as.numeric(p_vec)
             else stats::p.adjust(p_vec, method = padj_meth)

    res_df <- data.frame(
        var1      = myvars[pair_i],
        var2      = myvars[pair_j],
        n         = n_vec,
        r         = r_vec,
        conf_low  = lo_vec,
        conf_high = hi_vec,
        p         = p_vec,
        p_adj     = p_adj,
        bf        = bf_vec,
        bayes_boundary = bayes_boundary,
        bayes_failed   = bayes_failed,
        method    = rep(method_label, n_pairs),
        partial   = rep(effective_partial, n_pairs),
        stringsAsFactors = FALSE
    )

    if (length(private$.corr_cache) >= 32L) {
        private$.corr_cache <- list()
    }
    private$.corr_cache[[cache_key]] <- list(
        res               = res_df,
        winsor_collapsed  = local_collapsed,
        effective_partial = effective_partial
    )
    res_df
},

# Per-pair checks of a zero-order Pearson r, the same rules jjscatterstats applies to
# its single pair: leave-one-out influence (n >= 10, |r - r(-i)| > 0.2, or a drop that
# removes all variation) and curvature (n >= 20, quadratic R^2 beyond linear R^2 by
# more than 0.15, fitted both ways round). Records labelled pairs in private fields.
.pearsonShapeFlags = function(df, res, grp_label = NULL) {
    for (i in which(!is.na(res$r))) {
        x <- jmvcore::toNumeric(df[[private$.resolveName(res$var1[i], df)]])
        y <- jmvcore::toNumeric(df[[private$.resolveName(res$var2[i], df)]])
        ok <- is.finite(x) & is.finite(y)
        x <- x[ok]
        y <- y[ok]
        n <- length(x)
        if (n < 10L) next
        a <- htmltools::htmlEscape(res$var1[i])
        b <- htmltools::htmlEscape(res$var2[i])
        label <- if (is.null(grp_label)) .fmt(.("{a} with {b}"), a = a, b = b)
                 else .fmt(.("{a} with {b} (group {grp})"), a = a, b = b,
                           grp = htmltools::htmlEscape(as.character(grp_label)))

        # Leave-one-out r from centered running sums (O(n), no refits).
        xc <- x - mean(x)
        yc <- y - mean(y)
        m <- n - 1L
        sx <- sum(xc) - xc
        sy <- sum(yc) - yc
        sxx <- sum(xc^2) - xc^2
        syy <- sum(yc^2) - yc^2
        sxy <- sum(xc * yc) - xc * yc
        den <- sqrt(pmax(0, m * sxx - sx^2) * pmax(0, m * syy - sy^2))
        r_full <- stats::cor(x, y)
        collapses <- any(den <= .Machine$double.eps * sqrt(max(1e-30, m^2 * sum(xc^2) * sum(yc^2))))
        r_loo <- pmax(-1, pmin(1, (m * sxy - sx * sy) / den))
        delta <- suppressWarnings(max(abs(r_full - r_loo), na.rm = TRUE))
        if (collapses || (is.finite(delta) && delta > 0.2))
            private$.pearson_influential <- c(private$.pearson_influential, label)

        if (n >= 20L) {
            r2_quad_of <- function(u, v) {
                su <- stats::sd(u)
                if (!is.finite(su) || su <= 0) return(NA_real_)
                uc <- (u - mean(u)) / su
                fit <- stats::lm.fit(cbind(1, uc, uc^2), v)
                1 - sum(fit$residuals^2) / sum((v - mean(v))^2)
            }
            r2_quad <- suppressWarnings(max(r2_quad_of(x, y), r2_quad_of(y, x), na.rm = TRUE))
            if (is.finite(r2_quad) && (r2_quad - r_full^2) > 0.15)
                private$.pearson_curved <- c(private$.pearson_curved, label)
        }
    }
    invisible(NULL)
},

.populateTable = function(mydata, options_data, group = NULL) {
    table <- self$results$table
    start_table <- function() {
        private$.clearOutputs()
        # Bayesian and robust bootstrap estimates depend on the random seed
        table$setNote("seed", if (options_data$typestatistics %in% c("bayes", "robust"))
            .fmt(.("Random seed: {seed}"), seed = private$.bayesSeed()), init = FALSE)
    }
    # A split run is never refused here; a pooled run can be, after its correlations are computed.
    if (!is.null(group)) start_table()
    private$.pair_n <- integer(0)
    private$.n_valid_pairs <- 0L
    private$.n_partial_pairs <- 0L

    # `first_key`: the row before this group's first one, see .layoutTable()
    add_rows_for_subset <- function(df, grp_label = "All", first_key = 0L) {
        n_before_sub <- length(private$.winsor_collapsed)
        res <- private$.computeCorrelations(df, options_data)
        if (!is.null(res) && any(res$bayes_boundary)) {
            if (is.null(group) && all(is.na(res$r))) {
                jmvcore::reject(.("No Bayesian correlation could be estimated for perfectly or nearly collinear pairs. Check for duplicate variables or deterministic transformations."))
            }
            private$.addWarning("WARNING", if (is.null(group))
                .("Bayesian estimates are unavailable for perfectly or nearly collinear pairs. Check for duplicate variables or deterministic transformations.")
            else
                sprintf(.("Bayesian estimates are unavailable for perfectly or nearly collinear pairs in subgroup '%s'. Check for duplicate variables or deterministic transformations."),
                        htmltools::htmlEscape(as.character(grp_label))))
        }
        # module audit 2026-12-07 [LOW]: a failed Bayesian computation gets its own notice
        # instead of hiding behind the "not estimable with these data" footnote.
        n_bayes_failed <- if (is.null(res)) 0L else sum(res$bayes_failed %in% TRUE)
        # BayesFactor can return NA on numerical nonconvergence while posterior
        # sampling succeeds, so an exception handler alone misses this case.
        if (identical(options_data$typestatistics, "bayes") && !is.null(res)) {
            missing_bf <- sum(is.finite(res$r) & is.na(res$bf))
            if (missing_bf > 0L) {
                private$.addWarning("WARNING", if (is.null(group))
                    .fmt(.("Bayes factors are unavailable for {n} pair(s) despite estimated posteriors. Check numerical convergence before interpreting the evidence."),
                         n = missing_bf)
                else
                    .fmt(.("Bayes factors are unavailable for {n} pair(s) in subgroup '{grp}' despite estimated posteriors. Check numerical convergence before interpreting the evidence."),
                         n = missing_bf, grp = htmltools::htmlEscape(as.character(grp_label))))
            }
        }
        if (n_bayes_failed > 0L) {
            private$.addWarning("WARNING", if (is.null(group))
                .fmt(.("The Bayesian computation failed for {n} variable pair(s); their cells are left blank. This is a numerical failure of the sampler, not a property of the data: try another random seed or check the variables for extreme values."),
                     n = n_bayes_failed)
            else
                .fmt(.("The Bayesian computation failed for {n} variable pair(s) in subgroup '{grp}'; their cells are left blank. This is a numerical failure of the sampler, not a property of the data: try another random seed or check the variables for extreme values."),
                     n = n_bayes_failed, grp = htmltools::htmlEscape(as.character(grp_label))))
        }
        if (is.null(res) || nrow(res) == 0 || all(is.na(res$r))) {
            if (is.null(group)) {
                if (n_bayes_failed > 0L && n_bayes_failed == nrow(res)) {
                    jmvcore::reject(.("The Bayesian computation failed for every variable pair. This is a numerical failure of the sampler, not a property of the data: try another random seed or check the variables for extreme values."))
                }
                if (length(private$.winsor_collapsed) > 0L) {
                    jmvcore::reject(.fmt(
                        .('20%% Winsorization collapsed {vars} to zero variance (common when at least 80%% of observations share one value), so no robust correlations could be computed. Choose Spearman (nonparametric) as the type of statistic instead.'),
                        vars = paste(unique(private$.winsor_collapsed), collapse = ", ")))
                }
                jmvcore::reject(.('No correlations could be computed with the selected options. If partial correlations are switched on, check that the variables are not collinear and that complete observations exceed the number of variables (n > p, and effective h > p for robust).'))
            } else {
                private$.addWarning("WARNING", sprintf(
                    .('No correlations could be computed for group "%s"; its rows are blank.'),
                    htmltools::htmlEscape(as.character(grp_label))))
                if (!is.null(res)) fill_rows(res, grp_label, first_key)
            }
            return(invisible(NULL))
        }
        if (is.null(group)) start_table()
        if (identical(options_data$typestatistics, "parametric") && !any(res$partial))
            private$.pearsonShapeFlags(df, res, if (is.null(group)) NULL else grp_label)
        if (isTRUE(options_data$partial) && !any(res$partial)) {
            private$.partial_fallback_groups <- unique(c(private$.partial_fallback_groups, as.character(grp_label)))
        }
        if (any(!is.na(res$n) & res$n < nrow(df))) {
            private$.stratum_has_missing <- TRUE
        }
        private$.pair_n <- c(private$.pair_n, res$n[!is.na(res$n)])
        valid <- is.finite(res$r)
        private$.n_valid_pairs <- private$.n_valid_pairs + sum(valid)
        private$.n_partial_pairs <- private$.n_partial_pairs + sum(valid & res$partial)
        fill_rows(res, grp_label, first_key)
    }

    fill_rows <- function(res, grp_label, first_key) {
        is_bayes <- identical(options_data$typestatistics, "bayes")
        for (i in seq_len(nrow(res))) {
            row_key <- first_key + i
            table$setRow(
                rowKey = row_key,
                values = list(
                    var1      = .safeCellText(res$var1[i]),
                    var2      = .safeCellText(res$var2[i]),
                    n         = res$n[i],
                    r         = res$r[i],
                    conf_low  = res$conf_low[i],
                    conf_high = res$conf_high[i],
                    cred_low  = res$conf_low[i],
                    cred_high = res$conf_high[i],
                    p         = res$p[i],
                    p_adj     = res$p_adj[i],
                    bf        = res$bf[i],
                    method    = res$method[i],
                    group     = .safeCellText(grp_label)
                )
            )
            # release review 2026-12-06 [LOW]: a NA in a shown numeric cell renders "NaN" (CI at n = 3,
            #   partial CI at n = p + 1, a collinear pair under Bayes). Blank it and say why.
            .footnoteMissingCells(table, row_key, if (is_bayes)
                list(r = res$r[i], cred_low = res$conf_low[i], cred_high = res$conf_high[i], bf = res$bf[i])
            else
                list(r = res$r[i], conf_low = res$conf_low[i], conf_high = res$conf_high[i],
                     p = res$p[i], p_adj = res$p_adj[i]),
                if (is_bayes && is.finite(res$r[i]) && is.na(res$bf[i]))
                    .("The Bayes factor is unavailable. The posterior estimate is shown separately.")
                else if (isTRUE(res$bayes_failed[i]))
                    .("The Bayesian computation failed for this pair (see the notice); this is a numerical failure, not a property of the data.")
                else
                    .("Not estimable for this pair with these data (for example, too few complete observations for an interval, a perfect correlation with no defined interval, or a perfectly collinear pair under the Bayesian method)."))
        }
    }

    if (!is.null(group)) {
        grp_var <- private$.resolveName(group, mydata)
        grp_vals <- mydata[[grp_var]]
        n_missing_group <- sum(is.na(grp_vals))
        if (n_missing_group > 0)
            private$.addWarning("WARNING", sprintf(
                .('%d row(s) have no value for the grouping variable and are excluded from the grouped correlation table.'),
                n_missing_group))

        lvls <- private$.groupLevels()
        labels <- private$.layoutTable()
        n_pairs <- length(labels) %/% max(length(lvls), 1L)   # integer, like the row keys
        for (k in seq_along(lvls)) {
            keep <- !is.na(grp_vals) & as.character(grp_vals) == lvls[k]
            first_key <- (k - 1L) * n_pairs
            if (any(keep))
                add_rows_for_subset(mydata[keep, , drop = FALSE], lvls[k], first_key)
            else for (key in first_key + seq_len(n_pairs))
                .blankRow(table, key, labels[[key]], "group", .("This group has no usable values."))
        }
    } else {
        add_rows_for_subset(mydata, grp_label = "All")
    }

    # Method-specific uncertainty & multiplicity disclosure note
    method_note <- if (options_data$typestatistics == "bayes") {
        if (isTRUE(private$.effective_partial)) {
            .("Bayesian partial correlations use the exact Fisher/Ly effective sample size (n_eff = n - q, where q is the number of controlled variables) under a fixed shifted Beta(1.414, 1.414) prior (rscale = 0.707). Reports median posterior estimate, HDI credible interval at the selected level, and BF<sub>10</sub>; no p-value is defined.")
        } else {
            .("Bayesian correlations use a fixed shifted Beta(1.414, 1.414) prior (rscale = 0.707) and report the median posterior estimate, an HDI credible interval at the selected level (not a confidence interval), and BF<sub>10</sub>; no p-value is defined.")
        }
    } else {
        padj_txt <- if (options_data$padjustmethod == "none") {
            .("No correction for multiple comparisons was applied, so <b>p (adjusted)</b> repeats the unadjusted p-value. Each additional variable adds several pairwise tests.")
        } else {
            sprintf(
                .("<b>p (adjusted)</b> applies the %s correction across pairwise tests within each split panel (not across panels). This is the p-value the plot uses to mark cells as non-significant at %s."),
                private$.padjustLabel(options_data$padjustmethod),
                base::format(options_data$siglevel))
        }
        extra_txt <- switch(options_data$typestatistics,
            "nonparametric" = .("Spearman confidence intervals use the Bonett-Wright (2000) Fisher-z variance (1 + rho^2/2)/(n - 3), with n - 3 - q for partial correlations; zero-order p-values use AS 89 when untied (exact for n < 10, an Edgeworth-series approximation for 10 <= n < 1290) and exact permutation at tied |rho| = 1."),
            "robust"        = .("Winsorized Pearson (20% per tail) uses Wilcox's (2012) effective degrees of freedom (df = h - 2, reduced by control variables when partial) and seeded percentile bootstrap confidence intervals (599 resamples)."),
            "")
        if (nzchar(extra_txt)) paste(padj_txt, extra_txt) else padj_txt
    }
    table$setNote("padj", method_note, init = FALSE)
},

# Human-readable name for a stats::p.adjust method.
.padjustLabel = function(method) {
    switch(method,
        holm       = .("Holm"),
        hochberg   = .("Hochberg"),
        hommel     = .("Hommel"),
        bonferroni = .("Bonferroni"),
        BH         = .("Benjamini-Hochberg (FDR)"),
        BY         = .("Benjamini-Yekutieli"),
        method)
},

.checkAssumptions = function(options_data) {
    method_name <- private$.methodName(options_data$typestatistics)
    method_bullet <- switch(options_data$typestatistics,
        "parametric" = paste0(
            "<li><b>", .("Pearson:"), "</b> ",
            .("Assumes that the variables are approximately normally distributed and that their relationship is linear."),
            "</li>"
        ),
        "nonparametric" = paste0(
            "<li><b>", .("Spearman:"), "</b> ",
            .("Does not assume normality; it is based on ranks and detects monotonic relationships. Confidence intervals use the Bonett-Wright (2000) Fisher-z variance (1 + rho<sup>2</sup>/2)/(n - 3); zero-order p-values use AS 89 when untied (exact for n < 10, an Edgeworth-series approximation for 10 \u2264 n < 1290) and exact permutations at tied |rho| = 1."),
            "</li>"
        ),
        "robust" = paste0(
            "<li><b>", .("Winsorized Pearson:"), "</b> ",
            .("Pearson's r computed after winsorizing the most extreme 20% of observations in each tail (outliers are pulled in rather than removed), tested with Wilcox's (2012) effective degrees of freedom (df = h - 2) and seeded percentile bootstrap confidence intervals. Less sensitive to outliers than Pearson, but it still measures a linear association."),
            "</li>"
        ),
        "bayes" = paste0(
            "<li><b>", .("Bayesian Pearson:"), "</b> ",
            .("Evaluates evidence via BF<sub>10</sub> using a fixed shifted Beta(1.414, 1.414) prior with scale <code>rscale = 0.707</code> (not user-configurable) and reports the posterior median and HDI credible interval at the chosen level."),
            if (isTRUE(private$.effective_partial))
                paste0(" ", .("Partial Bayesian correlations use the exact Fisher/Ly effective sample size (n_eff = n - q) controlling for q covariates under multivariate normality."))
            else "",
            "</li>"
        ),
        "")

    assumptions_content <- paste0(
        "<h3>", .("Statistical Assumptions &amp; Warnings"), "</h3>",
        "<hr>",
        "<p><b>", sprintf(.("For %s correlation:"), method_name), "</b></p>",
        "<ul>", method_bullet, "</ul>",
        "<p><b>", .("General Warnings:"), "</b></p>",
        "<ul>",
        "<li><b>", .("Independence:"), "</b> ",
        .("Standard tests and intervals assume independent observations (one row per patient). Repeated measures, multiple biopsies, TMA cores, or bilateral specimens per patient violate independence and can inflate false positives."),
        "</li>",
        "<li>", .("Correlation does not imply causation."), "</li>",
        "<li>", .("Outliers can have a large influence on the correlation coefficient, especially for Pearson correlation."), "</li>",
        "<li>", .("Restricting the range of the variables can artificially lower the correlation coefficient."), "</li>",
        "</ul>",
        "<hr>"
    )

    self$results$assumptions$setContent(assumptions_content)
},

# Build a single correlation matrix ggplot directly from .computeCorrelations()
# so the plotted numbers, cross-out markers, Bayesian MCMC draws, partial
# correlations, and Winsorized p-values are guaranteed identical to the table.
.buildCorrPlot = function(df, options_data, ggtheme,
                          title = NULL, subtitle = NULL, caption = NULL) {
    res <- private$.computeCorrelations(df, options_data)
    if (is.null(res) || nrow(res) == 0L || all(is.na(res$r))) return(NULL)

    myvars <- options_data$myvars
    # Omit constant/all-NA variables from the plotted matrix (consistent with
    # .validateInputs warning), keeping original variable order.
    valid_rows <- res[!is.na(res$r), , drop = FALSE]
    keep_vars <- myvars[myvars %in% unique(c(valid_rows$var1, valid_rows$var2))]
    if (length(keep_vars) < 2L) return(NULL)

    pv <- length(keep_vars)
    # Unestimable pairs must remain absent, including when both variables have
    # estimable correlations with a third variable and therefore stay in the plot.
    corr_mat <- matrix(NA_real_, nrow = pv, ncol = pv)
    diag(corr_mat) <- 1
    dimnames(corr_mat) <- list(keep_vars, keep_vars)
    p_mat <- matrix(NA_real_, nrow = pv, ncol = pv, dimnames = list(keep_vars, keep_vars))
    diag(p_mat) <- 0

    for (k in seq_len(nrow(valid_rows))) {
        v1 <- valid_rows$var1[k]
        v2 <- valid_rows$var2[k]
        if (v1 %in% keep_vars && v2 %in% keep_vars) {
            corr_mat[v1, v2] <- valid_rows$r[k]
            corr_mat[v2, v1] <- valid_rows$r[k]
            pk <- valid_rows$p_adj[k]
            p_mat[v1, v2] <- pk
            p_mat[v2, v1] <- pk
        }
    }

    is_bayes <- identical(options_data$typestatistics, "bayes")
    r_method_text <- private$.methodName(options_data$typestatistics)
    n_heading <- .("sample sizes:")
    r_type <- if (any(valid_rows$partial)) .("correlation (partial):") else .("correlation:")
    ns_valid <- valid_rows$n[!is.na(valid_rows$n)]
    n_lo <- min(ns_valid)
    n_hi <- max(ns_valid)
    if (n_lo == n_hi) {
        legend_title <- bquote(atop(
            atop(scriptstyle(bold(.(n_heading))), italic(n) ~ "=" ~ .(base::format(n_hi, big.mark = ","))),
            atop(scriptstyle(bold(.(r_type))), .(r_method_text))
        ))
    } else {
        legend_title <- bquote(atop(
            atop(scriptstyle(bold(.(n_heading))),
                 italic(n) ~ "=" ~ .(paste0(base::format(n_lo, big.mark = ","), " - ", base::format(n_hi, big.mark = ",")))),
            atop(scriptstyle(bold(.(r_type))), .(r_method_text))
        ))
    }

    plot_theme <- if (isTRUE(self$options$originaltheme)) {
        ggstatsplot::theme_ggstatsplot()
    } else if (!is.null(ggtheme)) {
        .extractThemeOnly(ggtheme, fallback = ggplot2::theme_bw())
    } else {
        ggplot2::theme_bw()
    }

    # ggcorrplot crosses only p.mat > sig.level, whereas caption and interpretation
    # use strict p < sig.level; nudge exact equality cells above sig.level so both agree.
    p_mat_plot <- p_mat
    if (!is_bayes && !is.null(p_mat_plot)) {
        eq_mask <- !is.na(p_mat_plot) & (p_mat_plot == options_data$siglevel)
        if (any(eq_mask)) p_mat_plot[eq_mask] <- options_data$siglevel + 1e-12
    }

    p <- ggcorrplot::ggcorrplot(
        corr = corr_mat,
        method = options_data$ggcorrplot.args$method,
        type = options_data$matrixtype,
        ggtheme = plot_theme,
        colors = options_data$colors,
        outline.color = options_data$ggcorrplot.args$outline.color,
        lab = TRUE,
        # ggcorrplot rounds the data before mapping color and circle area.
        digits = Inf,
        p.mat = if (is_bayes) NULL else p_mat_plot,
        sig.level = if (is_bayes) Inf else options_data$siglevel,
        insig = "pch",
        pch = "cross",
        pch.cex = options_data$ggcorrplot.args$pch.cex,
        legend.title = legend_title
    )

    # Keep the text layer below the non-significance marks. Only its labels round.
    for (layer in p$layers) {
        if (inherits(layer$geom, "GeomText"))
            layer$aes_params$label <- round(p$data$value, options_data$k)
    }

    # Non-significance cross legend caption (matches ggstatsplot::ggcorrmat)
    cap_out <- caption
    if (!is_bayes) {
        nonsig_text <- .("non-significant at")
        p_label <- if (identical(options_data$padjustmethod, "none")) {
            substitute(italic(p)[unadj.] ~ "< " ~ sig.level, list(sig.level = options_data$siglevel))
        } else {
            substitute(italic(p)[adj.text - adj.] ~ "< " ~ sig.level,
                       list(sig.level = options_data$siglevel,
                            adj.text = private$.padjustLabel(options_data$padjustmethod)))
        }
        cap_out <- if (is.null(caption) || !nzchar(caption)) {
            substitute(bold("X") ~ "=" ~ ns.text ~ p_label, list(ns.text = nonsig_text, p_label = p_label))
        } else {
            substitute(atop(displaystyle(top.text), bold("X") ~ "=" ~ ns.text ~ p_label),
                       list(top.text = caption, ns.text = nonsig_text, p_label = p_label))
        }
    }

    p +
        ggplot2::theme(
            panel.grid.major = ggplot2::element_blank(),
            panel.grid.minor = ggplot2::element_blank(),
            legend.title = ggplot2::element_text(size = 15)
        ) +
        ggplot2::labs(title = title, subtitle = subtitle, caption = cap_out, x = NULL, y = NULL)
},

.buildPlot = function(mydata, options_data, ggtheme = NULL) {
    plot <- private$.buildCorrPlot(
        df = mydata,
        options_data = options_data,
        ggtheme = ggtheme,
        title = options_data$title,
        subtitle = options_data$subtitle,
        caption = options_data$caption
    )
    if (is.null(plot)) return(NULL)
    if (options_data$typestatistics %in% c("bayes", "robust"))
        plot <- addSeedCaption(plot, self, private$.bayesSeed())
    plot
},

.buildPlot2 = function(mydata, options_data, ggtheme = NULL) {
    if (is.null(self$options$grvar)) return(NULL)
    grp_var <- private$.resolveName(self$options$grvar, mydata)
    grp_vals <- mydata[[grp_var]]
    lvls <- unique(grp_vals[!is.na(grp_vals)])
    if (is.factor(grp_vals)) lvls <- lvls[order(as.integer(lvls))]

    plots <- list()
    for (lvl in lvls) {
        keep <- !is.na(grp_vals) & grp_vals == lvl
        p_sub <- private$.buildCorrPlot(
            df = mydata[keep, , drop = FALSE],
            options_data = options_data,
            ggtheme = ggtheme,
            title = paste0(self$options$grvar, ": ", as.character(lvl)),
            subtitle = NULL,
            caption = NULL
        )
        if (!is.null(p_sub)) plots[[as.character(lvl)]] <- p_sub
    }
    if (length(plots) == 0L) return(NULL)

    plot2 <- patchwork::wrap_plots(plots) +
        patchwork::plot_annotation(
            title = options_data$title,
            subtitle = options_data$subtitle,
            caption = options_data$caption
        )

    if (options_data$typestatistics %in% c("bayes", "robust"))
        plot2 <- addSeedCaption(plot2, self, private$.bayesSeed())
    plot2
},

.plot = function(image, ggtheme, theme, ...) {
            # Check for sufficient variables before any processing
            if (is.null(self$options$dep) || length(self$options$dep) < 2)
                return()

            # Pooled plot is hidden when a grouping variable is active
            if (!is.null(self$options$grvar))
                return()

            # Use shared validation ----
            if (!private$.validateInputs())
                return()

            # Use cached data and options for performance ----
            mydata <- private$.prepareData()
            options_data <- private$.prepareOptions()

            # Checkpoint before expensive correlation computation
            private$.checkpoint()

            if (Sys.getenv("TESTTHAT") == "true")
                return(TRUE)

            plot <- private$.buildPlot(mydata, options_data, ggtheme = ggtheme)
            if (is.null(plot))
                return(FALSE)

            print(plot)
            TRUE
        },


        .plot2 = function(image, ggtheme, theme, ...) {
            # Check for sufficient variables before any processing
            if (is.null(self$options$dep) || length(self$options$dep) < 2)
                return()

            # Use shared validation with additional grouping variable check ----
            if (!private$.validateInputs() || is.null(self$options$grvar))
                return()

            # Use cached data and options for performance ----
            mydata <- private$.prepareData()
            options_data <- private$.prepareOptions()

            # Checkpoint before expensive grouped correlation computation
            private$.checkpoint()

            if (Sys.getenv("TESTTHAT") == "true")
                return(TRUE)

            plot2 <- private$.buildPlot2(mydata, options_data, ggtheme = ggtheme)
            if (is.null(plot2))
                return(FALSE)

            print(plot2)
            TRUE
        },

        # Hardened per-option syntax serializer: drops undeclared option names
        # and list payloads that can arrive from crafted .omv/.omt files, and
        # properly escapes character scalars via encodeString() so quotes,
        # backslashes, or newlines cannot break out of string literals.
        .sourcifyOption = function(option) {
            if (!option$name %in% names(formals(jjcorrmat)))
                return("")
            value <- option$value
            if (is.list(value))
                return("")
            if (is.character(value)) {
                if (length(value) != 1L || is.na(value) || identical(value, option$default))
                    return("")
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            super$.sourcifyOption(option)
        }

    ), # End of private list
    public = list(
        #' @description
        #' Generate R source code for Correlation Matrix analysis
        #' @return Character string with R syntax for reproducible analysis
        asSource = function() {
            dep <- self$options$dep

            if (is.null(dep) || length(dep) == 0)
                return('')

            # Build the argument list in option-declaration order, filtering
            # strictly to declared jjcorrmat formals and encoding all string
            # values via encodeString() so crafted .omv options or variable
            # names with quotes/backslashes/newlines cannot inject arguments.
            allowed_args <- setdiff(names(formals(jjcorrmat)), "data")
            args <- character(0)
            for (option in private$.options$options) {
                if (!option$name %in% allowed_args)
                    next
                if (inherits(option, 'OptionVariable') || inherits(option, 'OptionVariables')) {
                    val <- option$value
                    if (is.character(val) && length(val) > 0L && !any(is.na(val))) {
                        encoded <- encodeString(unname(val), quote = '"')
                        rhs <- if (length(encoded) == 1L) encoded else paste0("c(", paste(encoded, collapse = ", "), ")")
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
            paste0(pkg_name, '::jjcorrmat(\n    data = data,\n    ',
                   paste(args, collapse = ',\n    '), ')')
        }
    ) # End of public list
) else NULL
