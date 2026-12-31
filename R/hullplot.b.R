#' @title Hull Plot for Group Visualization
#' @return Hull plot using ggforce for cluster and group visualization
#'
#' @importFrom R6 R6Class
#' @importFrom magrittr %>%
#' @importFrom ggplot2 ggplot aes geom_point scale_color_manual scale_fill_manual
#' @importFrom ggplot2 theme_minimal theme_classic theme_light theme_dark labs
#' @importFrom ggplot2 scale_color_viridis_d scale_fill_viridis_d theme_bw stat_ellipse
#' @importFrom ggforce geom_mark_hull
#' @importFrom RColorBrewer brewer.pal
#' @importFrom scales alpha hue_pal
#' @importFrom htmltools HTML
#' @importFrom dplyr group_by summarise n
#' @importFrom viridis viridis
#' @importFrom rlang .data
#' @importFrom grid unit
hullplotClass <- if (requireNamespace("jmvcore")) R6::R6Class("hullplotClass",
    inherit = hullplotBase,
    private = list(
        .prepared_data = NULL,
        .data_cache_key = NULL,

        # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: emit notices via shared native jmvcore::Notice helper (guide §13)
        .noticeList = list(),

        .addNotice = function(type, title, content) {
            private$.noticeList[[length(private$.noticeList) + 1]] <-
                list(type = type, title = title, content = content)
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        # The axis titles over the statistics columns and the rows of both per-group tables are known
        # from the options and the factor levels, so nothing below them moves when results arrive.
        .init = function() {
            if (!private$.configured()) return()
            # module audit 2026-12-07 [LOW]: the client parses superTitles and cells as HTML, so a
            # name or level such as "<LOD" rendered blank; .safeCellText() breaks the tag opener.
            for (axis in c("x", "y")) for (stat in c("mean", "sd"))
                self$results$statistics$getColumn(paste0(axis, "_", stat))$setSuperTitle(
                    .safeCellText(self$options[[paste0(axis, "_var")]]))
            if (is.factor(self$data[[self$options$group_var]]))
                private$.layoutGroupRows()
        },

        .configured = function() {
            chosen <- list(self$options$x_var, self$options$y_var, self$options$group_var)
            !any(vapply(chosen, function(v) is.null(v) || identical(v, ""), logical(1)))
        },

        # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: the rows follow from the grouping levels:
        #   .init() lays them out, .run() fills them with setRow(), and a level without usable cases
        #   keeps a blank row with a footnote.
        # `used` holds the groups that have data; NULL in .init(), where that is not known yet.
        .layoutGroupRows = function(used = NULL) {
            values <- self$data[[self$options$group_var]]
            if (is.numeric(values)) values <- values[is.finite(values)]
            groups <- levels(as.factor(values))
            groups <- groups[!is.na(groups) & nzchar(trimws(groups))]  # .prepare_data() reads these as missing
            # ponytail: Table$addRow() re-encodes every key, so rows cost n^2. Above 200 levels only
            # the groups with data are listed, once .run() knows them.
            if (length(groups) > 200L) groups <- as.character(used)

            for (table in list(if (self$options$show_statistics) self$results$statistics,
                               if (self$options$outlier_detection) self$results$outliers)) {
                if (is.null(table)) next
                if (!identical(table$rowKeys, as.list(groups))) {
                    .deleteTableRows(table)
                    for (group in groups) table$addRow(rowKey = group)
                }
                blank <- lapply(table$columns, function(column) "")
                for (group in groups) {
                    blank$group <- .safeCellText(group)
                    table$setRow(rowKey = group, values = blank)
                    if (!is.null(used) && !group %in% used)
                        table$addFootnote(rowKey = group, col = "group", note = .("This group has no usable values."))
                }
            }
        },

        .sourcifyOption = function(option) {
            name <- option$name
            if (identical(name, "data")) return(super$.sourcifyOption(option))
            if (!name %in% names(formals(hullplot))) return("")
            value <- option$value
            if (is.character(value)) {
                if (length(value) != 1L || is.na(value) || identical(value, option$default))
                    return("")
                return(paste0(name, " = ", encodeString(value, quote = '"')))
            }
            super$.sourcifyOption(option)
        },

        .validate_numeric_options = function() {
            check_range <- function(val, label, lo, hi) {
                if (is.null(val)) return()
                if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val < lo || val > hi) {
                    jmvcore::reject(
                        .("{label} must be a finite number between {lo} and {hi}."),
                        label = label, lo = lo, hi = hi
                    )
                }
            }
            check_range(self$options$hull_concavity, .("Hull concavity"), 1, 20)  # same bounds as hullplot.a.yaml (module audit 2026-12-07)
            check_range(self$options$hull_alpha, .("Hull transparency"), 0, 1)
            check_range(self$options$hull_expand, .("Hull boundary expansion"), 0, 1)
            check_range(self$options$point_size, .("Point size"), 0.5, 10)
            check_range(self$options$point_alpha, .("Point transparency"), 0, 1)
        },

        .ellipse_eligibility = function(plot_data, x_var, y_var, group_var) {
            lvls <- levels(droplevels(as.factor(plot_data[[group_var]])))
            too_small <- character(0)
            degenerate <- character(0)
            eligible <- character(0)
            for (lv in lvls) {
                sub <- plot_data[plot_data[[group_var]] == lv, , drop = FALSE]
                gx <- sub[[x_var]]
                gy <- sub[[y_var]]
                finite <- is.finite(gx) & is.finite(gy)
                if (sum(finite) < 4L) {
                    too_small <- c(too_small, lv)
                    next
                }
                gx <- gx[finite]
                gy <- gy[finite]
                # Check the rank of centered, unit-free coordinates. Squaring the
                # correlation and subtracting from 1 loses precision near collinearity.
                gx <- gx / max(abs(gx), .Machine$double.xmin)
                gy <- gy / max(abs(gy), .Machine$double.xmin)
                centered <- cbind(gx - mean(gx), gy - mean(gy))
                if (qr(centered, tol = sqrt(.Machine$double.eps))$rank == 2L) {
                    eligible <- c(eligible, lv)
                } else {
                    degenerate <- c(degenerate, lv)
                }
            }
            list(eligible = eligible, too_small = too_small, degenerate = degenerate)
        },

        .prepare_data = function() {
            # CRITICAL FIX: Create cache key including data CONTENT hash
            # This prevents stale data after filtering/editing
            data_size <- if (is.null(self$data)) 0 else nrow(self$data)

            # Calculate hash of relevant data columns to detect content changes
            data_hash <- ""
            if (!is.null(self$data) && data_size > 0) {
                # Select only the columns that will be used in the plot
                relevant_cols <- c(
                    self$options$x_var,
                    self$options$y_var,
                    self$options$group_var,
                    self$options$color_var,
                    self$options$size_var
                )
                relevant_cols <- relevant_cols[!sapply(relevant_cols, is.null)]
                relevant_cols <- relevant_cols[relevant_cols != ""]
                relevant_cols <- relevant_cols[relevant_cols %in% names(self$data)]

                if (length(relevant_cols) > 0) {
                    relevant_data <- self$data[, relevant_cols, drop = FALSE]
                    # Use digest for fast, reliable hashing
                    if (requireNamespace("digest", quietly = TRUE)) {
                        data_hash <- digest::digest(relevant_data, algo = "xxhash64")
                    } else {
                        # Base-R fallback fingerprint (no digest dependency):
                        # dimensions plus a per-column checksum. Not cryptographic,
                        # but deterministic and sufficient as a cache-invalidation key.
                        col_sig <- vapply(relevant_data, function(col) {
                            if (is.numeric(col)) {
                                fin <- col[is.finite(col)]
                                paste0(
                                    length(fin), "_",
                                    if (length(fin) > 0) paste(range(fin), collapse = ":") else "empty", "_",
                                    sum(fin), "_",
                                    if (length(fin) > 1) stats::sd(fin) else 0
                                )
                            } else {
                                ch <- as.character(col)
                                paste0(length(unique(ch)), "_", sum(nchar(ch), na.rm = TRUE), "_", sum(is.na(ch)))
                            }
                        }, character(1))
                        data_hash <- paste0(
                            nrow(relevant_data), "x", ncol(relevant_data), ":",
                            paste(col_sig, collapse = "|")
                        )
                    }
                }
            }

            cache_key <- paste(
                self$options$x_var,
                self$options$y_var,
                self$options$group_var,
                self$options$color_var,
                self$options$size_var,
                data_size,
                data_hash,  #  Now includes actual data content
                sep = "|"
            )

            # Return cached data if key matches
            if (!is.null(private$.data_cache_key) && private$.data_cache_key == cache_key && !is.null(private$.prepared_data)) {
                return(private$.prepared_data)
            }

            # Check if required variables have been selected
            if (is.null(self$options$x_var) || is.null(self$options$y_var) || is.null(self$options$group_var) ||
                self$options$x_var == "" || self$options$y_var == "" || self$options$group_var == "") {
                return(NULL)
            }

            # Validate dataset exists and has data
            if (is.null(self$data)) {
                return(NULL)
            }

            if (nrow(self$data) == 0) {
                return(NULL)
            }

            # Get data and variables
            dataset <- self$data
            x_var <- self$options$x_var
            y_var <- self$options$y_var
            group_var <- self$options$group_var
            color_var <- self$options$color_var
            size_var <- self$options$size_var

            # Validate variable names exist in dataset
            required_vars <- c(x_var, y_var, group_var)
            missing_vars <- required_vars[!required_vars %in% names(dataset)]
            if (length(missing_vars) > 0) {
                jmvcore::reject(.("Variables not found in dataset: {missing}"), missing = paste(missing_vars, collapse = ", "))
            }

            # Guard against the same variable appearing twice among x/y/group,
            # which creates duplicate column names in plot_data. `[[<-` then
            # writes to the FIRST matching column, so selecting the X variable
            # as the grouping variable silently converted the X axis to a
            # factor and plotted the wrong data with no error.
            if (x_var == y_var) {
                jmvcore::reject(.("X-Axis and Y-Axis variables must be different (both are set to '{var}')."), var = x_var)
            }
            if (group_var == x_var || group_var == y_var) {
                jmvcore::reject(
                    .("The Grouping Variable must differ from the X and Y variables ('{var}' is used for both). Grouping by an axis variable would place every distinct value in its own hull."),
                    var = group_var)
            }

            # Unwrap jamovi Nominal-typed integer factors (which carry a `values`
            # attribute and pass `permitted: [ numeric ]`) to true numeric vectors.
            x_vals <- jmvcore::toNumeric(dataset[[x_var]])
            y_vals <- jmvcore::toNumeric(dataset[[y_var]])
            if (!is.numeric(x_vals)) {
                jmvcore::reject(.("X-Axis variable '{var}' must be numeric."), var = x_var)
            }
            if (!is.numeric(y_vals)) {
                jmvcore::reject(.("Y-Axis variable '{var}' must be numeric."), var = y_var)
            }

            # Prepare data - create subset with required variables
            plot_data <- data.frame(
                x = x_vals,
                y = y_vals,
                group = dataset[[group_var]]
            )
            names(plot_data) <- c(x_var, y_var, group_var)

            # Add color variable if specified and different from group variable.
            # Use make.unique() so a synthetic prefix never collides with an
            # existing axis/group column literally named "color_<color_var>".
            color_mapping <- group_var  # Default to group variable
            if (!is.null(color_var) && color_var != "" && color_var != group_var && color_var %in% names(dataset)) {
                color_col <- make.unique(c(names(plot_data), paste0("color_", color_var)))[ncol(plot_data) + 1L]
                plot_data[[color_col]] <- dataset[[color_var]]
                color_mapping <- color_col
            }

            # Add size variable if specified (also collision-free)
            size_col <- NULL
            if (!is.null(size_var) && size_var != "" && size_var %in% names(dataset)) {
                size_vals <- jmvcore::toNumeric(dataset[[size_var]])
                if (!is.numeric(size_vals)) {
                    jmvcore::reject(.("Size variable '{var}' must be numeric."), var = size_var)
                }
                size_col <- make.unique(c(names(plot_data), paste0("size_", size_var)))[ncol(plot_data) + 1L]
                plot_data[[size_col]] <- size_vals
            }

            # Remove rows with missing values in required variables. Also filter
            # NA in any active optional color/size column so points do not render
            # as grey (NA colour) or get silently dropped with a warning (NA size).
            # module audit 2026-12-21 [MEDIUM]: the colour/size filter also shrank the group
            # statistics, outlier counts and summary (n 20 -> 10). Those use complete
            # (x, y, group) rows; only the plot drops rows missing a colour or size value.
            required_cols <- c(x_var, y_var, group_var)
            cosmetic_cols <- character()
            if (color_mapping != group_var && color_mapping %in% names(plot_data)) {
                cosmetic_cols <- c(cosmetic_cols, color_mapping)
            }
            if (!is.null(size_col) && size_col %in% names(plot_data)) {
                cosmetic_cols <- c(cosmetic_cols, size_col)
            }
            usable <- function(v) {
                if (is.numeric(v)) is.finite(v)
                else !is.na(v) & !is.na(as.character(v)) & nzchar(trimws(as.character(v)))
            }

            # complete.cases() treats only NA as missing, so Inf/-Inf survived
            # into the hull, the axis scales and - worse - the group statistics
            # ("Inf +/- NaN") and the copy-ready summary, where an infinite
            # centroid distance made every comparison read "well-separated".
            # is.finite() rules out NA, NaN, Inf and -Inf for numeric columns in
            # one step; factors also check !is.na(as.character(v)) so explicit
            # NA levels created by factor(..., exclude = NULL) / addNA() are
            # excluded rather than plotted as a real "NA" group.
            n_before <- nrow(plot_data)
            keep <- rep(TRUE, n_before)
            n_nonfinite <- 0L
            for (cc in required_cols) {
                v <- plot_data[[cc]]
                if (is.numeric(v))
                    n_nonfinite <- n_nonfinite + sum(!is.na(v) & !is.finite(v))
                keep <- keep & usable(v)
            }
            stats_data <- plot_data[keep, , drop = FALSE]
            n_excluded <- n_before - nrow(stats_data)
            keep_plot <- rep(TRUE, nrow(stats_data))
            for (cc in cosmetic_cols) keep_plot <- keep_plot & usable(stats_data[[cc]])
            plot_data <- stats_data[keep_plot, , drop = FALSE]
            n_cosmetic <- nrow(stats_data) - nrow(plot_data)

            if (nrow(plot_data) == 0) {
                jmvcore::reject(.("No complete cases found for the selected variables."))
            }
            stats_data[[group_var]] <- droplevels(as.factor(stats_data[[group_var]]))

            # Convert group variable to factor. droplevels() matters: a level
            # whose every row was excluded above survives as an empty level, and
            # downstream code counts levels() - producing "3 groups" for a
            # two-group plot, an unused palette colour, and an outlier-panel row
            # for a group that is not in the data.
            plot_data[[group_var]] <- droplevels(as.factor(plot_data[[group_var]]))

            # Convert color mapping variable to factor if it's not the group variable
            if (color_mapping != group_var && color_mapping %in% names(plot_data)) {
                plot_data[[color_mapping]] <- droplevels(as.factor(plot_data[[color_mapping]]))
            }

            # Validate group sizes and add warnings
            group_counts <- table(plot_data[[group_var]])
            min_group_size <- 3
            small_groups <- names(group_counts[group_counts < min_group_size])

            # Each entry carries its own severity so .run() can hand it straight
            # to .addNotice() without a name-to-severity lookup that would have to
            # be kept in step with this block.
            validation_warnings <- list()

            # Rows dropped above were previously invisible: the interpretation
            # panel reported the surviving N with no indication that anything
            # had been removed.
            if (n_excluded > 0) {
                pct_excluded <- base::format(round(100 * n_excluded / n_before, 1))
                excluded_msg <- if (n_nonfinite > 0) {
                    .fmt(
                        .("{nExcluded} of {nBefore} rows ({pct}%) were excluded because an axis or grouping variable was missing or not a finite number ({nNonfinite} infinite/undefined value(s) found). {nKept} rows were analyzed."),
                        nExcluded = n_excluded,
                        nBefore = n_before,
                        pct = pct_excluded,
                        nNonfinite = n_nonfinite,
                        nKept = nrow(stats_data)
                    )
                } else {
                    .fmt(
                        .("{nExcluded} of {nBefore} rows ({pct}%) were excluded because an axis or grouping variable was missing. {nKept} rows were analyzed."),
                        nExcluded = n_excluded,
                        nBefore = n_before,
                        pct = pct_excluded,
                        nKept = nrow(stats_data)
                    )
                }
                validation_warnings$excluded <- list(
                    type = "STRONG_WARNING",
                    title = .("Rows excluded"),
                    content = excluded_msg
                )
            }
            if (n_cosmetic > 0) {
                validation_warnings$cosmetic <- list(
                    type = "WARNING",
                    title = .("Rows left out of the plot only"),
                    content = .fmt(
                        .("{n} row(s) with a missing or non-finite Color or Size value are not drawn. The group statistics, outlier analysis and summary use all {nKept} analyzed rows."),
                        n = n_cosmetic, nKept = nrow(stats_data))
                )
            }

            if (length(small_groups) > 0) {
                validation_warnings$small_groups <- list(
                    type = "WARNING",
                    title = .("Groups too small for a meaningful hull"),
                    content = .fmt(
                        .("Groups with fewer than {minN} points: {groups}. Hull boundaries may not be meaningful for these groups."),
                        minN = min_group_size,
                        groups = paste(small_groups, collapse = ", ")
                    )
                )
            }

            if (length(levels(plot_data[[group_var]])) > 10) {
                validation_warnings$many_groups <- list(
                    type = "WARNING",
                    title = .("Many groups"),
                    content = .("More than 10 groups detected. Consider grouping similar categories for clearer visualization.")
                )
            }

            # The colour variable is cast to a factor and drawn with a discrete
            # palette, so a continuous variable dropped here produces one legend
            # key per distinct value rather than a colour gradient.
            if (color_mapping != group_var && color_mapping %in% names(plot_data)) {
                n_color_levels <- length(levels(plot_data[[color_mapping]]))
                if (n_color_levels > 10) {
                    validation_warnings$many_colors <- list(
                        type = "WARNING",
                        title = .("Color variable has many distinct values"),
                        content = .fmt(
                            .("The color variable '{var}' has {n} distinct values, each drawn as a separate legend entry. Color is treated as categorical here; choose a categorical variable, or leave it empty to color by the grouping variable."),
                            var = color_var,
                            n = n_color_levels
                        )
                    )
                }
            }

            # Cache the prepared data
            prepared_data <- list(
                data = plot_data,
                stats_data = stats_data,
                x_var = x_var,
                y_var = y_var,
                group_var = group_var,
                color_mapping = color_mapping,
                size_var = size_var,
                size_col = size_col,
                validation_warnings = validation_warnings
            )

            private$.prepared_data <- prepared_data
            private$.data_cache_key <- cache_key

            return(prepared_data)
        },

        .run = function() {

            # Check if required variables have been selected
            configured <- private$.configured()
            # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
            #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
            if (configured) {
                # ggforce (>= 0.5.0) computes concave hulls itself: geom_mark_hull()
                # carries its own C++ port of concaveman, so neither the concaveman
                # package nor V8 is needed and there is no convex fallback.
                if (!requireNamespace("ggforce", quietly = TRUE))
                    jmvcore::reject(.("Hull plots are drawn with ggforce::geom_mark_hull(). Install it with install.packages('ggforce') and re-run the analysis."))

                # Validate numeric plot options before data prep/rendering
                private$.validate_numeric_options()

                # Prepare data using cached method
                prepared <- private$.prepare_data()
                if (is.null(prepared)) {
                    # All three variables are selected (checked above), so reaching
                    # here means the dataset is empty or absent. Previously every
                    # panel was simply left blank with no explanation.
                    jmvcore::reject(.("No data to plot: the dataset contains no rows. Check any row filters that are active, and confirm the data has been loaded."))
                }
            }

            # Reset per run: .addNotice() appends, so without this the same
            # notice would accumulate once per run cycle. on.exit() renders them
            # on every exit path of an accepted run, early returns included.
            private$.noticeList <- list()
            on.exit(private$.renderNotices(), add = TRUE)

            # The optional panels remain enabled while an axis is being changed.
            # Send explicit empty HTML so an early return leaves no old cohort.
            for (nm in c("summary", "interpretation", "assumptions"))
                self$results[[nm]]$setContent("<div></div>")
            if (configured) {
                private$.layoutGroupRows(used = levels(prepared$stats_data[[prepared$group_var]]))
            } else {
                .deleteTableRows(self$results$statistics)
                .deleteTableRows(self$results$outliers)
            }
            for (key in c("summary", "n1_sd"))
                self$results$statistics$setNote(key, NULL, init = FALSE)
            for (key in c("total", "zero_iqr", "method"))
                self$results$outliers$setNote(key, NULL, init = FALSE)
            self$results$plot$setState(NULL)

            if (!configured) {
                intro_msg <- paste0(
                    "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; margin: 20px 0; color: inherit;'>",
                    "<h3 style='color: inherit; margin-top: 0;'> ", .("Welcome to Hull Plot Visualization!"), "</h3>",
                    "<p>", .("Outline the groups you define in a scatter plot with ggforce hull polygons."), "</p>",
                    "<h4 style='color: inherit;'>", .("Quick Start:"), "</h4>",
                    "<ol>",
                    "<li><strong>", .("X-Axis Variable:"), "</strong> ", .("Select a continuous variable for horizontal axis"), "</li>",
                    "<li><strong>", .("Y-Axis Variable:"), "</strong> ", .("Select a continuous variable for vertical axis"), "</li>",
                    "<li><strong>", .("Grouping Variable:"), "</strong> ", .("Choose categorical variable to define hull boundaries"), "</li>",
                    "<li><strong>", .("Optional:"), "</strong> ", .("Add color and size variables for enhanced visualization"), "</li>",
                    "<li><strong>", .("Customize:"), "</strong> ", .("Adjust hull appearance, colors, and themes"), "</li>",
                    "</ol>",
                    "<h4 style='color: inherit;'>", .("Perfect For:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Clinical Clusters:"), "</strong> ", .("Show patient subgroups in clinical research"), "</li>",
                    "<li><strong>", .("Data Exploration:"), "</strong> ", .("Compare the spread and overlap of pre-defined groups; the hulls outline the groups you supply and do not discover new ones"), "</li>",
                    "<li><strong>", .("Research Presentation:"), "</strong> ", .("Professional publication-ready plots"), "</li>",
                    "</ul>",
                    "<p style='font-size: 12px; color: inherit; opacity: 0.75; margin-top: 20px;'>",
                    " <em>", .("Hull plots use ggforce::geom_mark_hull() to create polygonal boundaries around grouped data points"), "</em>",
                    "</p>",
                    "</div>"
                )

                self$results$todo$setContent(intro_msg)
                return()
            } else {
                self$results$todo$setContent("<div></div>")   # "" would leave the welcome text on screen
            }

            plot_data <- prepared$data
            stats_data <- prepared$stats_data
            x_var <- prepared$x_var
            y_var <- prepared$y_var
            group_var <- prepared$group_var
            sample_note <- private$.sample_note(plot_data, stats_data, group_var)

            # Surface data-quality findings above the plot rather than inside the
            # interpretation guide, which renders below it.
            for (w in prepared$validation_warnings)
                private$.addNotice(w$type, w$title, w$content)

            if (is.numeric(self$options$hull_expand) && self$options$hull_expand > 0.25) {
                private$.addNotice(
                    "INFO",
                    .("Large hull expansion margin"),
                    .fmt(
                        .("Hull boundary expansion is set to {expand} (above 0.25), so wide plot margins are used to keep expanded hulls inside the frame. Values between 0.02 and 0.15 are typical."),
                        expand = sprintf("%.2f", self$options$hull_expand)
                    )
                )
            }

            # stat_ellipse() fits a multivariate t and needs at least 4 non-collinear
            # points; groups with < 4 points or singular 2D covariance (zero variance or
            # exact collinearity) cannot form an ellipse. Report them here and exclude
            # them from the stat_ellipse() layer so rendering never crashes or warns.
            if (self$options$confidence_ellipses) {
                el_info <- private$.ellipse_eligibility(plot_data, x_var, y_var, group_var)
                if (length(el_info$too_small) > 0L) {
                    private$.addNotice(
                        "WARNING",
                        .("Some groups have no data ellipse"),
                        .fmt(
                            .("A 95 percent data ellipse needs at least 4 points, so no ellipse is drawn for: {groups}. The hull and the points for these groups are unaffected."),
                            groups = paste(el_info$too_small, collapse = ", ")
                        )
                    )
                }
                if (length(el_info$degenerate) > 0L) {
                    private$.addNotice(
                        "WARNING",
                        .("Data ellipse omitted for groups with insufficient variation"),
                        .fmt(
                            .("Group(s) {groups} have zero variance on an axis or points too close to a straight line to fit a 95 percent data ellipse reliably. Their hulls and points remain shown."),
                            groups = paste(el_info$degenerate, collapse = ", ")
                        )
                    )
                }
            }

            # Populate group statistics table if requested
            if (self$options$show_statistics) {
                private$.populate_group_statistics(stats_data, x_var, y_var, group_var)
            }

            # Generate outlier analysis if requested
            if (self$options$outlier_detection) {
                private$.generate_outlier_analysis(stats_data, x_var, y_var, group_var)
            }

            # Generate natural language summary if requested
            if (self$options$show_summary) {
                summary_html <- private$.generate_natural_summary(
                    stats_data, x_var, y_var, group_var, sample_note)
                self$results$summary$setContent(summary_html)
            }

            # Generate assumptions guide if requested
            if (self$options$show_assumptions) {
                assumptions_html <- private$.generate_assumptions_guide()
                self$results$assumptions$setContent(assumptions_html)
            }

            # Data-quality warnings are notices now (rendered above the plot),
            # so the guide carries explanation only.
            if (isTRUE(self$options$show_interpretation)) {
                self$results$interpretation$setContent(
                    private$.generate_interpretation_guide(
                        plot_data, x_var, y_var, group_var, sample_note))
            }

            # library-audit 2026-09-16 jjstatsplot [LOW] DONE: store only a compact readiness flag in image$state;
            # .plot() rebuilds prepared data from self$data under requiresData: true (no raw rows saved in .omv).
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
                prepared <- st
            } else if (is.list(st) && isTRUE(st$ready)) {
                if (is.null(self$data) || nrow(self$data) == 0L) {
                    return(FALSE)
                }
                prepared <- tryCatch(private$.prepare_data(), error = function(e) NULL)
                if (is.null(prepared)) {
                    return(FALSE)
                }
            } else {
                return(FALSE)
            }

            plot_data <- prepared$data
            x_var <- prepared$x_var
            y_var <- prepared$y_var
            group_var <- prepared$group_var
            color_mapping <- prepared$color_mapping
            size_var <- prepared$size_var
            size_col <- prepared$size_col

            # geom_mark_hull() computes the concave hull with ggforce's own C++
            # concaveman (ggforce >= 0.5.0), so this always takes effect.
            private$.checkpoint(flush = FALSE)
            hull_concavity <- self$options$hull_concavity

            # Hull padding as a FRACTION OF THE PANEL ("npc"), not millimetres.
            # The option is declared 0-1 with a 0.05 default, and ggforce's own
            # default is unit(5, "mm"); handing 0-1 to "mm" made the control
            # inert - sweeping the entire range grew the inked hull area by 68
            # pixels out of 374,400 (0.018%) on an 800x600 render. In "npc" the
            # same range spans a visible 0-100% of the panel, which is what the
            # label "Higher values create larger hulls" promises.
            hull_expand <- grid::unit(self$options$hull_expand, "npc")

            # Create base plot
            p <- ggplot2::ggplot(plot_data, ggplot2::aes(.data[[x_var]], .data[[y_var]]))

            # ggforce converts the padding with convertWidth(), so a hull grows by
            # e x panel WIDTH in every direction. The default 5% axis margin cannot hold
            # that and hulls were cut off at the panel edge. A margin m on an axis whose
            # panel length is L holds a pad of e x W when m / (1 + 2m) * L >= e * W, i.e.
            # m >= k / (1 - 2k) with k = e * W / L (W / L = 1 for x, the aspect for y).
            # The extra 0.05 keeps ggplot's usual breathing room.
            aspect <- if (is.numeric(image$width) && is.numeric(image$height) && image$height > 0)
                image$width / image$height else 4 / 3
            axis_margin <- function(k) { k <- min(k, 0.45); 0.05 + k / (1 - 2 * k) }
            p <- p +
                ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = axis_margin(self$options$hull_expand))) +
                ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = axis_margin(self$options$hull_expand * aspect)))

            # Add hull polygons via ggforce with proper concavity handling
            if (self$options$show_labels) {
                p <- p + ggforce::geom_mark_hull(
                    ggplot2::aes(fill = .data[[group_var]], label = .data[[group_var]]),
                    concavity = hull_concavity,
                    expand = hull_expand,
                    # radius = expand: ggforce offsets by (expand - radius) with MITER
                    # joins (miterlim 1000), which shot long spikes from every sharp
                    # concave corner far past the data; with nothing left for that step
                    # the hull is a plain rounded offset of exactly `expand`.
                    radius = hull_expand,
                    alpha = self$options$hull_alpha,
                    show.legend = TRUE
                )
            } else {
                p <- p + ggforce::geom_mark_hull(
                    ggplot2::aes(fill = .data[[group_var]]),
                    concavity = hull_concavity,
                    expand = hull_expand,
                    # radius = expand: ggforce offsets by (expand - radius) with MITER
                    # joins (miterlim 1000), which shot long spikes from every sharp
                    # concave corner far past the data; with nothing left for that step
                    # the hull is a plain rounded offset of exactly `expand`.
                    radius = hull_expand,
                    alpha = self$options$hull_alpha,
                    show.legend = TRUE
                )
            }

            # Add confidence ellipses if requested (restricted to non-degenerate groups with n >= 4)
            if (self$options$confidence_ellipses) {
                el_info <- private$.ellipse_eligibility(plot_data, x_var, y_var, group_var)
                ellipse_data <- plot_data[as.character(plot_data[[group_var]]) %in% el_info$eligible, , drop = FALSE]
                if (nrow(ellipse_data) > 0L) {
                    if (color_mapping == group_var) {
                        # Points and ellipses share the same colour scale (both driven
                        # by group_var), so mapping colour is safe.
                        p <- p + ggplot2::stat_ellipse(
                            data = ellipse_data,
                            ggplot2::aes(color = .data[[group_var]]),
                            level = 0.95,
                            linetype = "dashed",
                            linewidth = 0.8
                        )
                    } else {
                        # A separate color_var drives the point colour scale. Mapping
                        # ellipse colour to group_var as well would force the single
                        # discrete colour scale to cover the UNION of both variables'
                        # levels, triggering "Insufficient values in manual scale".
                        # Instead group ellipses by group_var but draw a neutral colour.
                        p <- p + ggplot2::stat_ellipse(
                            data = ellipse_data,
                            ggplot2::aes(group = .data[[group_var]]),
                            level = 0.95,
                            linetype = "dashed",
                            linewidth = 0.8,
                            color = "grey30"
                        )
                    }
                }
            }
            
            # Add points - fix aes construction
            if (!is.null(size_col) && size_col %in% names(plot_data)) {
                p <- p + ggplot2::geom_point(
                    ggplot2::aes(color = .data[[color_mapping]], size = .data[[size_col]]),
                    alpha = self$options$point_alpha
                )
            } else {
                p <- p + ggplot2::geom_point(
                    ggplot2::aes(color = .data[[color_mapping]]),
                    alpha = self$options$point_alpha,
                    size = self$options$point_size
                )
            }
            
            # CRITICAL FIX: Calculate correct number of levels for each aesthetic
            # - Hulls (fill) use group_var levels
            # - Points (color) use color_mapping levels (could be different variable)
            n_groups <- length(levels(plot_data[[group_var]]))
            n_colors <- length(levels(plot_data[[color_mapping]]))

            # Generate color palettes with correct sizes
            fill_palette <- private$.get_color_palette(n_groups, theme = theme)
            color_palette <- if (color_mapping == group_var) {
                fill_palette  # Same variable - reuse palette
            } else {
                private$.get_color_palette(n_colors, theme = theme)  # Different variable - separate palette
            }

            # Apply fill scale for hulls (always based on group_var)
            p <- p + ggplot2::scale_fill_manual(
                values = fill_palette,
                name = group_var
            )

            # Apply colour scale for points (based on color_mapping)
            p <- p + ggplot2::scale_colour_manual(
                values = color_palette,
                name = if (color_mapping == group_var) group_var else self$options$color_var
            )
            
            # Apply theme
            p <- p + private$.get_plot_theme(ggtheme = ggtheme)
            
            # Add labels
            x_label <- if (self$options$x_label != "") self$options$x_label else x_var
            y_label <- if (self$options$y_label != "") self$options$y_label else y_var
            plot_title <- if (self$options$plot_title != "") self$options$plot_title else .("Hull Plot - Group Visualization")
            
            # Legend titles are set by scale_fill_manual()/scale_colour_manual()
            # above (they name the variable). Setting fill=/color= here would
            # override those with a generic "Groups".
            p <- p + ggplot2::labs(
                title = plot_title,
                x = x_label,
                y = y_label
            )

            # Handle size legend (only when a size aesthetic was actually mapped,
            # matching the geom_point branch above)
            if (!is.null(size_col) && size_col %in% names(plot_data)) {
                p <- p + ggplot2::labs(size = size_var)
            }
            
            # Muffle ONLY the two known ggplot2 notices that the notice panel now
            # explains (see .run()). Everything else is left to reach the user:
            # a blanket suppressWarnings() here would hide real render failures.
            withCallingHandlers(
                print(p),
                message = function(cond) {
                    if (grepl("Too few points to calculate an ellipse", conditionMessage(cond), fixed = TRUE))
                        invokeRestart("muffleMessage")
                },
                warning = function(cond) {
                    if (grepl("containing missing values or values outside the scale range",
                              conditionMessage(cond), fixed = TRUE))
                        invokeRestart("muffleWarning")
                })
            TRUE
        },

        .get_color_palette = function(n_colors, theme = NULL) {
            palette_name <- self$options$color_palette

            if (palette_name == "jamovi") {
                if (!is.null(theme) && !is.null(theme$palette) &&
                    exists("colorPalette", envir = asNamespace("jmvcore"), inherits = FALSE)) {
                    return(jmvcore::colorPalette(n_colors, theme$palette))
                }
                return(scales::hue_pal()(n_colors))
            } else if (palette_name == "viridis") {
                return(viridis::viridis(n_colors))
            } else if (palette_name == "clinical") {
                # Okabe-Ito 8-color CVD-safe palette; interpolate beyond 8 rather
                # than recycling exact hex codes onto distinct groups.
                clinical_colors <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7",
                                     "#E69F00", "#56B4E9", "#F0E442", "#000000")
                if (n_colors <= length(clinical_colors)) {
                    return(clinical_colors[seq_len(n_colors)])
                } else {
                    return(grDevices::colorRampPalette(clinical_colors)(n_colors))
                }
            } else if (palette_name %in% c("set1", "set2", "dark2")) {
                palette_r_name <- switch(palette_name,
                    "set1" = "Set1",
                    "set2" = "Set2",
                    "dark2" = "Dark2"
                )
                if (n_colors <= 8) {
                    return(RColorBrewer::brewer.pal(min(max(3, n_colors), 8), palette_r_name)[seq_len(n_colors)])
                } else {
                    base_colors <- RColorBrewer::brewer.pal(8, palette_r_name)
                    return(grDevices::colorRampPalette(base_colors)(n_colors))
                }
            } else {
                # Default ggplot2 colors
                return(scales::hue_pal()(n_colors))
            }
        },

        .get_plot_theme = function(ggtheme = NULL) {
            theme_name <- self$options$plot_theme

            if (theme_name == "jamovi") {
                # Apply only ggplot2 theme elements from jamovi's ggtheme so jmvcore's
                # discrete color/fill scales do not overwrite scale_fill_manual / scale_colour_manual.
                if (inherits(ggtheme, "theme")) return(ggtheme)
                if (is.list(ggtheme)) {
                    th_parts <- Filter(function(el) inherits(el, "theme"), ggtheme)
                    if (length(th_parts) > 0L) return(th_parts)
                }
                return(ggplot2::theme_minimal())
            }

            switch(theme_name,
                "minimal" = ggplot2::theme_minimal(),
                "classic" = ggplot2::theme_classic(),
                "light" = ggplot2::theme_light(),
                "dark" = ggplot2::theme_dark(),
                "clinical" = ggplot2::theme_minimal() +
                    ggplot2::theme(
                        panel.grid.minor = ggplot2::element_blank(),
                        panel.border = ggplot2::element_rect(fill = NA, color = "grey20"),
                        plot.title = ggplot2::element_text(size = 14, face = "bold"),
                        axis.title = ggplot2::element_text(size = 12),
                        legend.title = ggplot2::element_text(size = 11, face = "bold")
                    ),
                ggplot2::theme_minimal()  # fallback
            )
        },

        .populate_group_statistics = function(data, x_var, y_var, group_var) {
            # Copy into fixed internal column names before dplyr::summarise() so user
            # variables named "n", "x_mean", "x_sd", "y_mean", or "y_sd" cannot shadow.
            summary_input <- data.frame(
                .grp = data[[group_var]],
                .x = data[[x_var]],
                .y = data[[y_var]],
                stringsAsFactors = FALSE
            )
            group_stats <- summary_input %>%
                dplyr::group_by(.data$.grp) %>%
                dplyr::summarise(
                    n = dplyr::n(),
                    x_mean = mean(.data$.x, na.rm = TRUE),
                    x_sd = sd(.data$.x, na.rm = TRUE),
                    y_mean = mean(.data$.y, na.rm = TRUE),
                    y_sd = sd(.data$.y, na.rm = TRUE),
                    .groups = "drop"
                )

            table <- self$results$statistics
            for (i in seq_len(nrow(group_stats))) {
                grp <- as.character(group_stats$.grp[i])
                table$setRow(
                    rowKey = grp,
                    # module audit 2026-12-07 [LOW]: n = 1 SD is "" (blank, as the note says);
                    # a NULL cell rendered ".".
                    values = list(
                        group  = .safeCellText(grp),
                        n      = as.integer(group_stats$n[i]),
                        x_mean = group_stats$x_mean[i],
                        x_sd   = if (is.na(group_stats$x_sd[i])) "" else group_stats$x_sd[i],
                        y_mean = group_stats$y_mean[i],
                        y_sd   = if (is.na(group_stats$y_sd[i])) "" else group_stats$y_sd[i]
                    )
                )
            }

            table$setNote(
                "summary",
                if (nrow(group_stats) == 1L) {
                    .fmt(
                        .("Statistics calculated for {n} complete observations across 1 group."),
                        n = nrow(data)
                    )
                } else {
                    .fmt(
                        .("Statistics calculated for {n} complete observations across {k} groups."),
                        n = nrow(data),
                        k = nrow(group_stats)
                    )
                },
                init = FALSE
            )
            if (any(group_stats$n < 2L)) {
                table$setNote("n1_sd", .("SD is not estimable for groups with n = 1 (left blank)."), init = FALSE)
            } else {
                table$setNote("n1_sd", NULL, init = FALSE)
            }
        },

        # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: per-group counts are a native Table; the
        #   rule, the total and the caveats are its notes.
        .generate_outlier_analysis = function(data, x_var, y_var, group_var) {
            # Simple outlier detection using IQR method within groups
            table <- self$results$outliers
            total_outliers <- 0L
            zero_iqr_groups <- character(0)
            # Quartiles are essentially the data extremes below this n, so an IQR
            # outlier count would be statistically meaningless; report "n too small"
            # instead of a definite number for such groups.
            min_group_n <- 5

            for (group in levels(data[[group_var]])) {
                group_data <- data[data[[group_var]] == group, ]
                n <- nrow(group_data)
                row <- list(group = .safeCellText(group), n = n, outliers = "")

                if (n < min_group_n) {
                    table$setRow(rowKey = group, values = row)
                    table$addFootnote(rowKey = group, col = "outliers", note =
                        .fmt(.("n too small for reliable outlier detection (n < {minN})"), minN = min_group_n))
                    next
                }

                # Combined outliers: extreme on either axis
                outlying <- logical(n)
                zero_iqr <- FALSE
                for (axis in c(x_var, y_var)) {
                    values <- group_data[[axis]]
                    q <- stats::quantile(values, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
                    iqr <- q[2] - q[1]
                    outlying <- outlying | values < (q[1] - 1.5 * iqr) | values > (q[2] + 1.5 * iqr)
                    zero_iqr <- zero_iqr || (is.finite(iqr) && iqr == 0)
                }
                if (zero_iqr) zero_iqr_groups <- c(zero_iqr_groups, group)
                row$outliers <- sum(outlying)
                total_outliers <- total_outliers + row$outliers
                table$setRow(rowKey = group, values = row)
            }

            table$setNote("total", paste(.("Total potential outliers in assessed groups:"), total_outliers), init = FALSE)
            if (length(zero_iqr_groups) > 0L) {
                table$setNote("zero_iqr", .fmt(
                    .("Note: {groups} had zero IQR on at least one axis (over half the values are identical); under IQR = 0, any observation differing from the median is flagged as an outlier."),
                    groups = .safeNoteText(paste(zero_iqr_groups, collapse = ", "))
                ), init = FALSE)
            }
            table$setNote("method", paste(
                .("Outliers are points beyond 1.5 \u00d7 IQR from Q1/Q3 (R type-7 quartiles)."),
                .("The rule is applied to <strong>each axis separately</strong> and the two results are combined, so it finds points with an extreme X value or an extreme Y value."),
                .("It does <strong>not</strong> test the X-Y combination: a point that sits far off the pattern the other points follow - visibly outside its hull - is not flagged if both of its coordinates are individually unremarkable."),
                .("Note also that under normality, combining two marginal 1.5 \u00d7 IQR rules routinely flags roughly 1-2% of observations by chance (so 1-2 flagged points in a 50-observation group is common even without true outliers)."),
                .("Read the plot alongside these counts, and consider investigating flagged points for data quality or interesting patterns.")
            ), init = FALSE)
            invisible(table)
        },

        .sample_note = function(plot_data, stats_data, group_var) {
            if (nrow(plot_data) == nrow(stats_data)) return("")
            plotted <- nlevels(plot_data[[group_var]])
            analyzed <- nlevels(stats_data[[group_var]])
            shown <- if (nrow(plot_data) == 1L) {
                .("The plot shows 1 data point from 1 group.")
            } else if (plotted == 1L) {
                .fmt(.("The plot shows {n} data points from 1 group."), n = nrow(plot_data))
            } else {
                .fmt(.("The plot shows {n} data points from {k} groups."),
                     n = nrow(plot_data), k = plotted)
            }
            used <- if (analyzed == 1L) {
                .fmt(.("The statistics use {n} observations from 1 group."), n = nrow(stats_data))
            } else {
                .fmt(.("The statistics use {n} observations from {k} groups."),
                     n = nrow(stats_data), k = analyzed)
            }
            paste(shown, used, .("Missing or non-finite Color or Size values affect only the display."))
        },

        .generate_interpretation_guide = function(data, x_var, y_var, group_var, sample_note = "") {
            n_groups <- length(levels(data[[group_var]]))
            n_total <- nrow(data)

            groups_item <- if (n_groups == 1L) {
                .fmt(.("1 group defined by {groupVar}"), groupVar = htmltools::htmlEscape(group_var))
            } else {
                .fmt(.("{n} groups defined by {groupVar}"), n = n_groups, groupVar = htmltools::htmlEscape(group_var))
            }

            interpretation_html <- paste0(
                "<div style='background-color: rgba(33, 163, 188, 0.21); padding: 20px; border-radius: 8px; color: inherit;'>",
                "<h3 style='color: inherit; margin-top: 0;'> ", .("Hull Plot Interpretation Guide"), "</h3>",

                "<h4 style='color: inherit;'>", .("Plot Summary:"), "</h4>",
                "<ul>",
                "<li><strong>", .("Variables:"), "</strong> ",
                .fmt(
                    .("{xVar} (X-axis) vs {yVar} (Y-axis)"),
                    xVar = htmltools::htmlEscape(x_var),
                    yVar = htmltools::htmlEscape(y_var)
                ),
                "</li>",
                "<li><strong>", .("Groups:"), "</strong> ", groups_item, "</li>",
                "<li><strong>", .("Observations:"), "</strong> ",
                if (nzchar(sample_note)) sample_note else .fmt(.("{n} data points"), n = n_total),
                "</li>",
                "</ul>",

                "<h4 style='color: inherit;'>", .("How to Read Hull Plots:"), "</h4>",
                "<ul>",
                "<li><strong>", .("Data ellipses:"), "</strong> ",
                .("Optional 95% ellipses describe model-based data dispersion, not confidence regions for the group means."),
                "</li>",
                "<li><strong>", .("Hull Boundaries:"), "</strong> ",
                .("Each polygon is a concave outline that encloses every point of a group, padded by the Hull Boundary Expansion margin and drawn with rounded corners, so it runs outside the points rather than through them."),
                "</li>",
                "<li><strong>", .("Overlap and separation:"), "</strong> ",
                .("Because a hull is set by its most extreme points, one outlying observation can create overlap, or apparent separation, on its own. Overlapping hulls do not show that groups are similar, and separate hulls do not show that they differ: compare the centers and spread (for example with the data ellipses) instead."),
                "</li>",
                "<li><strong>", .("Point Density:"), "</strong> ",
                .("A hull shows the range a group covers, not how tightly its points cluster: a compact group with one outlier gets a large hull. Judge typical spread from the points themselves or the data ellipses."),
                "</li>",
                "</ul>",

                "<h4 style='color: inherit;'>", .("Clinical/Research Applications:"), "</h4>",
                "<ul>",
                "<li><strong>", .("Patient Segmentation:"), "</strong> ", .("Outline pre-defined patient subgroups"), "</li>",
                "<li><strong>", .("Treatment Response:"), "</strong> ", .("Visualize how different treatments cluster"), "</li>",
                "<li><strong>", .("Biomarker Analysis:"), "</strong> ", .("Show relationships between biomarkers and outcomes"), "</li>",
                "<li><strong>", .("Quality Control:"), "</strong> ", .("Detect unusual patterns or outliers"), "</li>",
                "</ul>",

                "<p style='font-size: 12px; color: inherit; margin-top: 15px;'>",
                "<em> ", .("A hull plot is a descriptive display. It shows where each group's observations lie, not whether groups differ; use a formal test or a classification model for that."), "</em>",
                "</p></div>"
            )

            return(interpretation_html)
        },

        # html-list: .generate_natural_summary a sentence per group; the numbers are in the statistics table
        .generate_natural_summary = function(data, x_var, y_var, group_var, sample_note = "") {
            n_groups <- length(levels(data[[group_var]]))
            n_total <- nrow(data)

            # Calculate a descriptive separation measure in within-group SD units.
            # NOTE: This is a DESCRIPTIVE HEURISTIC, not a validated statistical test.
            # Copy into fixed column names before dplyr::summarise() to prevent column shadowing.
            summary_input <- data.frame(
                .grp = data[[group_var]],
                .x = data[[x_var]],
                .y = data[[y_var]],
                stringsAsFactors = FALSE
            )
            group_stats <- summary_input %>%
                dplyr::group_by(.data$.grp) %>%
                dplyr::summarise(
                    x_mean = mean(.data$.x, na.rm = TRUE),
                    y_mean = mean(.data$.y, na.rm = TRUE),
                    x_sd = sd(.data$.x, na.rm = TRUE),
                    y_sd = sd(.data$.y, na.rm = TRUE),
                    n = dplyr::n(),
                    .groups = "drop"
                )

            if (n_groups < 2) {
                # Single group - no inter-group distances to calculate
                separation_quality <- .("single cohort (no comparison available)")
            } else {
                # Standardize each axis separately using degrees-of-freedom-weighted
                # pooled within-group SD across groups with n >= 2.
                valid_var_grps <- group_stats[group_stats$n >= 2L & is.finite(group_stats$x_sd) & is.finite(group_stats$y_sd), , drop = FALSE]
                discrim_index <- NA_real_
                if (nrow(valid_var_grps) >= 2L) {
                    df_w <- valid_var_grps$n - 1
                    total_df <- sum(df_w)
                    pooled_x_sd <- sqrt(sum(df_w * valid_var_grps$x_sd^2) / total_df)
                    pooled_y_sd <- sqrt(sum(df_w * valid_var_grps$y_sd^2) / total_df)
                    axis_sd <- c(pooled_x_sd, pooled_y_sd)
                    if (all(is.finite(axis_sd) & axis_sd > 0)) {
                        centres <- as.matrix(valid_var_grps[c("x_mean", "y_mean")])
                        centres <- sweep(centres, 2, axis_sd, "/")
                        # The CLOSEST pair decides whether the groups are actually
                        # distinguishable.
                        discrim_index <- min(stats::dist(centres))
                    }
                }

                # Determine separation based on discriminability index
                # IMPORTANT: These thresholds are DESCRIPTIVE RULES OF THUMB, not validated cutoffs
                separation_quality <- if (is.na(discrim_index)) {
                    .("unable to calculate")
                } else if (discrim_index > 3) {
                    .("well-separated")
                } else if (discrim_index > 1.5) {
                    .("moderately separated")
                } else {
                    .("overlapping")
                }
            }

            copy_ready_text <- if (nzchar(sample_note)) {
                distance <- if (n_groups < 2L) {
                    .("No between-group comparison is possible from a single group.")
                } else if (is.na(discrim_index)) {
                    .("Standardized centroid separation could not be estimated for the analyzed groups.")
                } else {
                    .fmt(.("The closest analyzed group centroids are described as {descriptor} (index = {index} in within-group SD units). This measures centroid distance independently of the visible hulls."),
                         descriptor = separation_quality, index = sprintf("%.2f", discrim_index))
                }
                paste(.fmt(.("The analysis relates {x} and {y} across levels of {group}."),
                           x = htmltools::htmlEscape(x_var), y = htmltools::htmlEscape(y_var),
                           group = htmltools::htmlEscape(group_var)),
                      sample_note, distance)
            } else if (n_groups < 2) {
                .fmt(
                    .("Hull plot analysis described a single group defined by {groupVar}. The visualization shows the relationship between {xVar} and {yVar} across {nTotal} observations, with a hull enclosing all of that group's points. No between-group comparison is possible from a single group."),
                    groupVar = htmltools::htmlEscape(group_var),
                    xVar = htmltools::htmlEscape(x_var),
                    yVar = htmltools::htmlEscape(y_var),
                    nTotal = n_total
                )
            } else if (is.na(discrim_index)) {
                .fmt(
                    .("Hull plot analysis visualized {nGroups} groups defined by {groupVar}. The visualization shows the relationship between {xVar} and {yVar} across {nTotal} observations. Standardized centroid separation could not be calculated because within-group variability was zero or not estimable on at least one axis; each hull encloses all of its group's points."),
                    nGroups = n_groups,
                    groupVar = htmltools::htmlEscape(group_var),
                    xVar = htmltools::htmlEscape(x_var),
                    yVar = htmltools::htmlEscape(y_var),
                    nTotal = n_total
                )
            } else {
                .fmt(
                    .("Hull plot analysis visualized {nGroups} groups defined by {groupVar}. The visualization shows the relationship between {xVar} and {yVar} across {nTotal} observations. The closest pair of group centroids, measured in within-group SD units (index = {index}), is described as {descriptor}; this describes centroid distance, not hull overlap, with each hull enclosing all of its group's points."),
                    nGroups = n_groups,
                    groupVar = htmltools::htmlEscape(group_var),
                    xVar = htmltools::htmlEscape(x_var),
                    yVar = htmltools::htmlEscape(y_var),
                    nTotal = n_total,
                    index = sprintf("%.2f", discrim_index),
                    descriptor = separation_quality
                )
            }

            if (n_groups >= 2L && nrow(valid_var_grps) < n_groups) {
                copy_ready_text <- paste(copy_ready_text, .fmt(
                    .("Only {eligible} of {total} groups were eligible for the centroid comparison. Each needs at least two observations and finite within-group variability on both axes."),
                    eligible = nrow(valid_var_grps), total = n_groups))
            }

            # Generate copy-ready summary
            summary_html <- paste0(
                "<div style='background-color: rgba(33, 159, 33, 0.1); border-left: 4px solid #28a745; padding: 20px; margin-bottom: 20px; border-radius: 4px; color: inherit;'>",
                "<h3 style='color: inherit; margin-top: 0;'> ", .("Natural Language Summary"), "</h3>",

                # Add disclaimer about descriptive nature
                if (n_groups >= 2) {
                    if (is.na(discrim_index)) {
                        paste0(
                            "<div>",
                            "<p style='margin: 0; font-size: 13px;'><strong> ", .("Note on 'Separation' Assessment:"), "</strong> ",
                            .("The standardized centroid separation index could not be calculated because within-group SD was zero or not estimable on at least one axis."), " ",
                            "<strong>", .("This is NOT a formal statistical test."), "</strong> ",
                            .("For formal inference about group differences, use appropriate statistical tests (MANOVA, discriminant analysis, etc.)."), "</p>",
                            "</div>"
                        )
                    } else {
                        paste0(
                            "<div>",
                            "<p style='margin: 0; font-size: 13px;'><strong> ", .("Note on 'Separation' Assessment:"), "</strong> ",
                            .fmt(
                                .("The descriptor '{descriptor}' is based on a descriptive heuristic (discriminability index = {index}; cutoffs: \u2264 1.5 overlapping, > 1.5 to 3.0 moderately separated, > 3.0 well-separated), defined as the smallest centroid distance between any two groups, after dividing each axis by its pooled (degrees-of-freedom-weighted) within-group SD; groups with fewer than 2 observations are excluded."),
                                descriptor = separation_quality,
                                index = sprintf("%.2f", discrim_index)
                            ), " ",
                            .("It therefore describes the worst-separated pair, not the average pair, and ignores X-Y correlation."), " ",
                            "<strong>", .("This is NOT a formal statistical test."), "</strong> ",
                            .("Thresholds are arbitrary descriptive categories, not validated clinical cutoffs."), " ",
                            .("For formal inference about group differences, use appropriate statistical tests (MANOVA, discriminant analysis, etc.)."), "</p>",
                            "</div>"
                        )
                    }
                } else {
                    ""
                },

                "<div style='background-color: rgba(255, 255, 255, 0.06); padding: 15px; border-radius: 6px; margin: 15px 0; border: 1px solid #c3e6cb; color: inherit;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", .("Copy-Ready Text:"), "</h4>",
                "<p style='font-family: \"Times New Roman\", serif; line-height: 1.6; margin: 0;'>",
                # With a single group the comparative wording is not merely
                # ungrammatical ("revealed 1 distinct groups"), it asserts a
                # comparison that does not exist - and this text is offered for
                # use in manuscripts. Give that case its own sentence.
                "<strong>", copy_ready_text, "</strong>",
                "</p>",
                "</div>",

                "<h4 style='color: inherit;'>",
                if (nzchar(sample_note)) .("Analyzed groups") else .("Key Findings:"), "</h4>",
                "<ul style='color: inherit;'>"
            )

            # Add specific findings for each group
            for (i in seq_len(nrow(group_stats))) {
                # group_stats holds the group in `.grp` (fixed name, see above);
                # group_stats[[group_var]] is NULL and blanked every label.
                group_name <- as.character(group_stats$.grp[i])
                n_points <- group_stats$n[i]
                summary_html <- paste0(
                    summary_html,
                    "<li><strong>", htmltools::htmlEscape(group_name), ":</strong> ",
                    .fmt(
                        .("{n} observations ({pct}% of total)"),
                        n = n_points,
                        pct = round(100 * n_points / n_total, 1)
                    ),
                    "</li>"
                )
            }

            summary_html <- paste0(
                summary_html,
                "</ul>",

                "<h4 style='color: inherit;'>", .("Clinical Interpretation:"), "</h4>",
                "<p style='color: inherit;'>",
                .("Hull plots outline pre-defined groups, such as patient subgroups or treatment arms, to show their spread, overlap and biomarker relationships; they do not discover new groups."), " ",
                # The trailing `else` used to catch the single-group case and
                # claim "substantial overlap between categories" when there was
                # only one category.
                if (n_groups < 2)
                    .("With only one group present there are no categories to compare; add a grouping variable with at least two levels, or check whether missing data removed every observation from the other groups.")
                else
                    .("Separation of sample centroids does not establish biological differences, treatment response, or diagnostic discrimination. Interpret the axes and group definitions in context and validate any clinical claim independently."),
                "</p>",

                "<p style='font-size: 11px; color: inherit; opacity: 0.75; margin-top: 20px; font-style: italic;'>",
                .("Check the analyzed sample and the plotted observations before using this summary in a report."),
                "</p>",
                "</div>"
            )

            return(summary_html)
        },

        .generate_assumptions_guide = function() {
            assumptions_html <- paste0(
                "<div>",
                "<h3 style='color: inherit; margin-top: 0;'> ", .("Data Requirements &amp; Assumptions"), "</h3>",

                "<h4 style='color: inherit;'>", .("Data Requirements:"), "</h4>",
                "<ul style='color: inherit;'>",
                "<li><strong>", htmltools::htmlEscape(.("X & Y Variables:")), "</strong> ", .("Continuous numeric variables (measurements, scores, biomarker levels)"), "</li>",
                "<li><strong>", .("Grouping Variable:"), "</strong> ", .("Categorical variable (treatment groups, patient types, disease stages)"), "</li>",
                "<li><strong>", .("Minimum Sample Size:"), "</strong> ", .("At least 3 observations per group for meaningful hull boundaries"), "</li>",
                "<li><strong>", .("Complete Cases:"), "</strong> ", .("Missing values in key variables will be excluded from analysis"), "</li>",
                "</ul>",

                "<h4 style='color: inherit;'>", .("Key Assumptions:"), "</h4>",
                "<ul style='color: inherit;'>",
                "<li><strong>", .("Meaningful Grouping:"), "</strong> ", .("The grouping variable represents biologically or clinically relevant categories"), "</li>",
                "<li><strong>", .("Scale Appropriateness:"), "</strong> ", .("X and Y variables are on appropriate scales for comparison"), "</li>",
                "<li><strong>", .("Data Independence:"), "</strong> ", .("Observations should be independent (not repeated measures without appropriate handling)"), "</li>",
                "<li><strong>", .("Outlier Consideration:"), "</strong> ", .("Extreme outliers may distort hull boundaries and interpretation"), "</li>",
                "</ul>",

                "<h4 style='color: inherit;'>", .("Best Practices:"), "</h4>",
                "<ul style='color: inherit;'>",
                "<li><strong>", .("Sample Size:"), "</strong> ", .("Larger groups (n > 10) provide more stable hull boundaries"), "</li>",
                "<li><strong>", .("Variable Selection:"), "</strong> ", .("Choose variables that are expected to differentiate between groups"), "</li>",
                "<li><strong>", .("Outlier Management:"), "</strong> ", .("Review and investigate outliers before final interpretation"), "</li>",
                "<li><strong>", .("Clinical Context:"), "</strong> ", .("Always interpret results within the specific clinical or research context"), "</li>",
                "<li><strong>", .("Validation:"), "</strong> ", .("Consider complementing with statistical tests for group differences"), "</li>",
                "</ul>",

                "<h4 style='color: inherit;'>", .("When Hull Plots Are Most Useful:"), "</h4>",
                "<ul style='color: inherit;'>",
                "<li><strong>", .("Exploratory Analysis:"), "</strong> ", .("Initial investigation of group patterns and relationships"), "</li>",
                "<li><strong>", .("Presentation:"), "</strong> ", .("Clear visual communication of group boundaries to clinical audiences"), "</li>",
                "<li><strong>", .("Hypothesis Generation:"), "</strong> ", .("Identifying potential subgroups or response patterns"), "</li>",
                "<li><strong>", .("Quality Control:"), "</strong> ", .("Detecting unusual patterns or data quality issues"), "</li>",
                "</ul>",

                "<div>",
                "<h4 style='color: inherit; margin-top: 0;'> ", .("Critical Reminder: Exploratory vs. Inferential Analysis"), "</h4>",
                "<p style='color: inherit; margin: 5px 0;'><strong>", .("Hull plots are DESCRIPTIVE VISUALIZATIONS, not statistical tests."), "</strong></p>",
                "<ul style='color: inherit; margin: 10px 0;'>",
                "<li><strong>", .("Visual separation \u2260 statistical significance:"), "</strong> ", .("Groups may appear separated in a hull plot but not differ significantly when tested formally"), "</li>",
                "<li><strong>", .("Descriptive indices (e.g., 'well-separated') are heuristics:"), "</strong> ", .("These use arbitrary thresholds, not validated statistical cutoffs"), "</li>",
                "<li><strong>", .("Required for inference:"), "</strong> ", .("Complement hull plots with appropriate statistical tests:"),
                "<ul>",
                "<li>", .("MANOVA for multivariate group differences"), "</li>",
                "<li>", .("Discriminant analysis for classification"), "</li>",
                "<li>", .("Hotelling's T\u00b2 for two-group comparisons"), "</li>",
                "<li>", .("Permutation tests for complex designs"), "</li>",
                "</ul></li>",
                "<li><strong>", .("Best use case:"), "</strong> ", .("Exploratory analysis, hypothesis generation, presentation of patterns"), "</li>",
                "</ul>",
                "<p style='color: inherit; margin: 5px 0; font-style: italic;'>",
                .("Never claim statistical significance based solely on hull plot appearance or separation descriptors."),
                "</p>",
                "</div>",
                "</div>"
            )

            return(assumptions_html)
        }

    )
)
