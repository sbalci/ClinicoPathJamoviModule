#' @title Multi-Variable Visual Quality
#' @return HTML summary of data quality issues including duplicates and missing values
#'
#' @importFrom R6 R6Class
#' @import jmvcore
#
# NOTE: no other @importFrom tags here on purpose. Every call in this file is
# fully namespaced (visdat::, ggplot2::, htmltools::, stats::), and the tags that
# used to sit here named symbols the file never uses - magrittr's %>%,
# dplyr::n_distinct, htmltools::HTML, ggplot2::ggsave/theme_minimal - which only
# inflated NAMESPACE and fed the module-wide import-collision warnings.
dataqualityClass <- if (requireNamespace("jmvcore")) R6::R6Class("dataqualityClass",
    inherit = dataqualityBase,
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

    # Notice collection helpers. A single Preformatted (plain-text) output item
    # is used by project convention for multi-line plain-text notices. ====
    .noticeList = list(),

    # Escape syntax-pane code generation so crafted column names, forced
    # strings, undeclared option names, or list values from saved files cannot
    # inject executable R expressions into asSource().
    .sourcifyOption = function(option) {
        if (option$name == "data")
            return("data = data")
        if (!option$name %in% names(formals(dataquality)))
            return("")
        value <- option$value
        if (is.list(value))
            return("")
        if (option$name == "vars") {
            if (!is.character(value) || length(value) == 0L || anyNA(value) || identical(value, option$default))
                return("")
            quoted <- encodeString(value, quote = '"')
            val_src <- if (length(quoted) == 1L) quoted else paste0("c(", paste(quoted, collapse = ", "), ")")
            return(paste0("vars = ", val_src))
        }
        if (is.character(value)) {
            if (length(value) == 1L && !is.na(value) && !identical(value, option$default))
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            return("")
        }
        super$.sourcifyOption(option)
    },

    # HTML assembly for the translated report. Tags and styles stay outside
    # .(); a translated sentence is escaped BEFORE its {placeholders} are
    # filled, so a placeholder may carry trusted inline markup (<em>, <code>)
    # while any data value inside it is escaped by the caller. The exception is
    # an emphasised word of the sentence itself: its <em> stays in the string.
    .h = function(text, ...) {
        text <- htmltools::htmlEscape(text)
        if (...length() == 0)
            return(text)
        .fmt(text, ...)
    },
    # <li><strong>head</strong> body</li>, both escaped plain text
    .li = function(head, body = NULL) {
        paste0("<li><strong>", htmltools::htmlEscape(head), "</strong>",
               if (is.null(body)) "" else paste0(" ", htmltools::htmlEscape(body)),
               "</li>")
    },
    .lip = function(text) paste0("<li>", htmltools::htmlEscape(text), "</li>"),

    # Missingness-threshold backstop and test on a summary row. Integer
    # cross-multiplication with a small floating-point tolerance avoids both
    # pre-rounding mismatches (251/2500 = 10.04% vs 10%) and IEEE-754 boundary
    # breaches (323/1000 == 32.3% vs 1000 * 32.3 / 100 = 322.99999999999994).
    .validatedThreshold = function() {
        thr <- self$options$missing_threshold_visual
        if (!is.numeric(thr) || length(thr) != 1L || !is.finite(thr) || thr < 0 || thr > 100)
            jmvcore::reject(.("Missing-data flag threshold must be a finite number between 0 and 100."), code = "invalid_threshold")
        as.numeric(thr)
    },

    .missingAbove = function(row, pct) {
        if (row$n <= 0)
            return(FALSE)
        lhs <- as.numeric(row$missing) * 100
        rhs <- as.numeric(row$n) * as.numeric(pct)
        eps <- 64 * .Machine$double.eps * max(1, abs(lhs), abs(rhs))
        lhs > rhs + eps
    },

    # round(x, 1) with an exact tie taken upward. The Variable Quality Summary
    # table is printed by the jamovi client, which shows 2/32 = 6.25% as 6.3;
    # round() alone takes a tie to the even digit and the text said 6.2. A tie
    # at one decimal is a value whose fractional part is exactly .25 (at .75
    # both rules give .8).
    .roundPct1 = function(x) {
        round(if (is.finite(x) && (x * 4) %% 4 == 1) x + 0.01 else x, 1)
    },

    # Format a variable's missing percentage so a value that strictly exceeds a
    # decision boundary (e.g., 12501/25000 = 50.004% > 50% or 251/2500 = 10.04%
    # > 10%) never rounds back down to the boundary in displayed prose.
    .formatPctAboveBoundary = function(row, boundaries = numeric(0), fixed_1dp = FALSE) {
        if (row$n <= 0)
            return("NA")
        pct <- as.numeric(row$missing) / as.numeric(row$n) * 100
        disp <- if (fixed_1dp) sprintf("%.1f", private$.roundPct1(pct)) else as.character(private$.roundPct1(pct))
        crossed <- boundaries[vapply(boundaries, function(b) {
            is.finite(b) && private$.missingAbove(row, b)
        }, logical(1))]
        if (length(crossed) > 0L) {
            max_b <- max(crossed)
            if (is.finite(suppressWarnings(as.numeric(disp))) && as.numeric(disp) <= max_b) {
                for (dp in 2:6) {
                    cand <- sprintf(paste0("%.", dp, "f"), pct)
                    if (as.numeric(cand) > max_b) {
                        disp <- cand
                        break
                    }
                    if (dp == 6L)
                        disp <- paste0(">", max_b)
                }
            }
        }
        disp
    },

    # jmvcore's ggtheme is a list(theme, ScaleDiscrete(colour), ScaleDiscrete(fill)).
    # Appending the full list to visdat plots replaces visdat's fill scales, wiping
    # vis_miss's Present/Missing % legend, collapsing 0% and 100% missing to one
    # color, and setting na.value = NA in vis_dat/vis_guess while coloring an
    # observed type gray. Keep only ggplot2 theme elements so visdat scales stay intact.
    .themeOnly = function(ggtheme) {
        if (inherits(ggtheme, "theme"))
            return(ggtheme)
        if (is.list(ggtheme)) {
            themes <- Filter(function(el) inherits(el, "theme"), ggtheme)
            if (length(themes) > 0L)
                return(themes)
        }
        NULL
    },

    # Right margin (pt) that keeps the 45-degree column labels of a visdat plot
    # inside the image when there is no legend to their right. A label starts at
    # its column centre and runs right by cos(45 deg) of its width, so the last
    # columns' labels ran off the edge ("smoking_histo", "patient"). Widths are
    # estimated at 0.52 em per character; `width` is the image width in px (72 ppi).
    .labelOverhang = function(plot, width) {
        labs <- tryCatch(
            as.character(ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$x$get_labels()),
            error = function(e) character(0))
        n <- length(labs)
        if (n == 0L || !is.numeric(width) || length(width) != 1L || !is.finite(width))
            return(5)
        size <- tryCatch(ggplot2::calc_element("axis.text.x", ggplot2::theme_grey() + plot$theme)$size,
                         error = function(e) NULL)
        if (!is.numeric(size) || length(size) != 1L || !is.finite(size)) size <- 11
        col_width <- 0.9 * (width - 70) / n
        over <- 0.707 * 0.52 * size * nchar(labs) + 4 - (n - seq_len(n) + 0.5) * col_width
        min(max(5, over, na.rm = TRUE), 0.3 * width)
    },

    .visdatTheme = function(ggtheme, legend_bottom = FALSE) {
        th <- ggplot2::theme(
            axis.text.x = ggplot2::element_text(
                angle = 45,
                hjust = 0,
                vjust = 0.5,
                margin = ggplot2::margin(t = 5)
            ),
            plot.margin = ggplot2::margin(t = 5, r = 5, b = 40, l = 5)
        )
        if (legend_bottom)
            th <- th + ggplot2::theme(legend.position = "bottom")
        list(private$.themeOnly(ggtheme), th)
    },

    # Match checkdata for both summary tables and plots. Preserve literal "NA"
    # and the order of nonblank levels, including ordered factors with addNA().
    .normalizeFactorNA = function(df) {
        for (nm in names(df)) {
            col <- df[[nm]]
            if (is.factor(col)) {
                lv <- levels(col)
                invalid <- is.na(lv) | !nzchar(trimws(lv))
                if (any(invalid)) {
                    lv[invalid] <- NA_character_
                    levels(col) <- lv
                    df[[nm]] <- col
                }
            } else if (is.numeric(col) && any(is.nan(col))) {
                # Use the same missing key for row comparisons and display.
                col[is.nan(col)] <- NA_real_
                df[[nm]] <- col
            } else if (is.character(col)) {
                blank <- !is.na(col) & !nzchar(trimws(col))
                if (any(blank)) {
                    col[blank] <- NA_character_
                    df[[nm]] <- col
                }
            }
        }
        df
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
        private$.renderNotices()
    },

    .renderNotices = function() {
        .renderNativeNotices(self, private$.noticeList)
    },

    # A plot renderer cannot populate a results element, so when a plot fails the
    # explanation has to travel inside the plot itself.
    .placeholderPlot = function(message) {
        plot <- ggplot2::ggplot() +
            ggplot2::geom_text(
                ggplot2::aes(
                    x = 0.5,
                    y = 0.5,
                    label = paste(strwrap(message, width = 70), collapse = "\n")
                ),
                size = 4
            ) +
            ggplot2::xlim(0, 1) +
            ggplot2::ylim(0, 1) +
            ggplot2::theme_void()

        print(plot)
        return(TRUE)
    },

    .mcarTestMessage = function(data) {
        numeric_all <- data[vapply(data, is.numeric, logical(1))]
        n_non_numeric <- ncol(data) - ncol(numeric_all)

        # Exclude all-NA and constant (zero-variance) numeric columns before
        # calling naniar::mcar_test(): all-NA columns deflate df = sum(kj) - ncol
        # (and can yield df = 0, p = 0.0000), constant-with-NA columns inflate df
        # via norm::em.norm() numerical residuals, and constant-without-NA columns
        # trigger singular matrix inversion errors.
        is_all_na <- vapply(numeric_all, function(x) all(is.na(x)), logical(1))
        is_const <- vapply(numeric_all, function(x) {
            obs <- x[!is.na(x)]
            length(obs) > 0L && length(unique(obs)) <= 1L
        }, logical(1))
        excluded_num <- names(numeric_all)[is_all_na | is_const]
        numeric_data <- numeric_all[!(is_all_na | is_const)]

        excluded_note <- if (length(excluded_num) > 0L) {
            paste0(" ", .fmt(
                .("Excluded from Little's MCAR test because all-missing and constant numeric variables carry no testable variance: {names}."),
                names = paste(excluded_num, collapse = ", ")
            ))
        } else {
            ""
        }
        # The test runs on the eligible numeric columns ONLY, while the
        # per-variable missingness printed above covers every selected variable,
        # so the scope is stated explicitly.
        scope_note <- if (n_non_numeric > 0L) {
            paste0(" ", .fmt(
                .("Computed on numeric variables only ({nNum}: {names}); missingness in non-numeric variables ({nNon}) was not tested."),
                nNum = ncol(numeric_data),
                names = paste(names(numeric_data), collapse = ", "),
                nNon = n_non_numeric
            ))
        } else {
            ""
        }
        assumption_note <- paste0(" ",
            .("Little's test assumes multivariate normality within missing-data patterns (using MLE covariance in naniar, which differs by factor n/(n-1) from SPSS MVA in small samples) and has little power when patterns contain few cases.")
        )
        if (ncol(numeric_data) < 2L) {
            return(paste0(
                .fmt(
                    .("Little's MCAR test was not run because it requires at least two numeric variables with non-zero variance; it is computed on numeric variables only, and the number of eligible numeric variables in the selection is {n}."),
                    n = ncol(numeric_data)
                ),
                excluded_note
            ))
        }
        if (!anyNA(numeric_data)) {
            return(paste0(
                .("Little's MCAR test was not run because the selected numeric variables have no missing values."),
                excluded_note
            ))
        }
        if (ncol(numeric_data) > 53L) {
            return(.("Little's MCAR test was not run because more than 53 varying numeric variables were selected (exceeding naniar::mcar_test's bitmask precision limit). Select 53 or fewer numeric variables."))
        }

        # An entirely missing row contributes no information to the fitted
        # distribution. Keep it in the descriptive data, but omit it before
        # the pattern checks and EM fit so all test steps use the same rows.
        observed <- !is.na(numeric_data)
        non_empty <- rowSums(observed) > 0L
        obs_ne <- observed[non_empty, , drop = FALSE]
        numeric_data <- numeric_data[non_empty, , drop = FALSE]
        n_eff <- nrow(numeric_data)

        # norm::prelim.norm uses as.integer(1 + sum(missing[j] * 2^(j-1))).
        # Give the incomplete columns the low bits. More than 31 such columns,
        # or a row missing all 31, would overflow the signed integer and pool
        # distinct patterns. The order of the reported variables stays unchanged.
        incomplete <- vapply(numeric_data, anyNA, logical(1))
        n_incomplete <- sum(incomplete)
        if (n_incomplete > 31L ||
            (n_incomplete == 31L && any(rowSums(is.na(numeric_data)) == 31L))) {
            return(paste0(
                .("Little's MCAR test was not run because the calculation cannot encode these missing-data patterns in a signed 32-bit integer. Select at most 30 incomplete numeric variables to avoid this limit."),
                excluded_note
            ))
        }

        # Check structural identifiability of Little (1988)'s MVN EM model before
        # invoking naniar::mcar_test(): norm::em.norm() can emit finite-looking
        # chi-square statistics on rank-deficient (n <= p), single-overlap (1
        # complete case), or collinear matrices due to numerical residuals.
        p_num <- ncol(numeric_data)

        pat_keys <- apply(obs_ne, 1L, function(r) paste0(as.integer(r), collapse = ""))
        uniq_pat_rows <- obs_ne[!duplicated(pat_keys), , drop = FALSE]
        df_expected <- sum(uniq_pat_rows) - p_num
        if (df_expected <= 0L) {
            return(paste0(
                .("Little's MCAR test could not be computed because the missing-data patterns provide zero degrees of freedom (for example, variables are missing on identical rows or no complete cases exist across them)."),
                excluded_note
            ))
        }

        if (n_eff <= p_num + 1L) {
            return(paste0(
                .fmt(
                    .("Little's MCAR test was not run because there are too few non-empty observations ({nEff}) relative to the {pNum} numeric variables to identify a full covariance matrix (requires more than {minRows} non-empty rows)."),
                    nEff = n_eff,
                    pNum = p_num,
                    minRows = p_num + 1L
                ),
                excluded_note
            ))
        }

        co_obs <- crossprod(obs_ne)
        if (any(co_obs[lower.tri(co_obs)] < 2L)) {
            return(paste0(
                .("Little's MCAR test was not run because at least one pair of numeric variables shares fewer than two co-observed rows, so their pairwise covariance cannot be identified from the data."),
                excluded_note
            ))
        }

        pw_cor <- suppressWarnings(stats::cor(numeric_data, use = "pairwise.complete.obs"))
        pw_mask <- lower.tri(pw_cor) & (co_obs >= 3L) & is.finite(pw_cor)
        is_collinear <- any(pw_mask) && any(abs(pw_cor[pw_mask]) >= 1 - 1e-8)
        if (!is_collinear) {
            # Check multivariate collinearity on complete cases AND within each
            # distinct missing-data pattern holding >= 3 observed variables, so
            # compositional sets (e.g. Neut + Lymph + Other = 100) are caught even
            # when a sparse fourth column leaves too few fully complete rows.
            check_sub_collinear <- function(sub_df) {
                if (nrow(sub_df) < 3L) return(FALSE)
                sds <- vapply(sub_df, stats::sd, numeric(1))
                sub_var <- sub_df[, is.finite(sds) & sds > 0, drop = FALSE]
                if (ncol(sub_var) < 2L || nrow(sub_var) <= ncol(sub_var)) return(FALSE)
                cm <- suppressWarnings(stats::cor(sub_var))
                any(!is.finite(cm)) || rcond(cm) < 1e-8
            }
            if (check_sub_collinear(jmvcore::naOmit(numeric_data))) {
                is_collinear <- TRUE
            } else {
                uniq_pats <- unique(pat_keys)
                for (pk in uniq_pats) {
                    obs_cols <- which(strsplit(pk, "", fixed = TRUE)[[1]] == "1")
                    if (length(obs_cols) >= 3L) {
                        rows_ok <- rowSums(!is.na(numeric_data[, obs_cols, drop = FALSE])) == length(obs_cols)
                        if (check_sub_collinear(numeric_data[rows_ok, obs_cols, drop = FALSE])) {
                            is_collinear <- TRUE
                            break
                        }
                    }
                }
            }
        }
        if (is_collinear) {
            return(paste0(
                .("Little's MCAR test was not run because the selected numeric variables are linearly dependent (collinear / singular covariance matrix), so Little's quadratic form is not identifiable. Remove duplicate or linearly derived numeric columns and re-run."),
                excluded_note
            ))
        }

        if (!requireNamespace("naniar", quietly = TRUE)) {
            return(.("Little's MCAR test is unavailable because the optional naniar package is not installed."))
        }

        # Unbiased adjusted Fisher-Pearson sample skewness G1 (Joanes & Gill 1998 Type 2)
        skew_vars <- names(numeric_data)[vapply(numeric_data, function(x) {
            obs <- x[!is.na(x)]
            n_obs <- length(obs)
            if (n_obs < 10L) return(FALSE)
            m <- mean(obs)
            m2 <- mean((obs - m)^2)
            if (!is.finite(m2) || m2 <= 0) return(FALSE)
            g1 <- mean((obs - m)^3) / (m2^(3 / 2))
            G1 <- sqrt(n_obs * (n_obs - 1)) / (n_obs - 2) * g1
            is.finite(G1) && abs(G1) > 2
        }, logical(1))]
        skew_note <- if (length(skew_vars) > 0L) {
            paste0(" ", .fmt(
                .("Caution: pronounced skewness (|G1| > 2) in {names} violates Little's multivariate normality assumption and may inflate false-positive rejections (heavy tails or multimodality can also inflate rejections)."),
                names = paste(skew_vars, collapse = ", ")
            ))
        } else {
            ""
        }

        tryCatch({
            # Anonymize column names so a user column named 'miss_pattern'
            # cannot collide with naniar::mcar_test()'s internal column.
            mcar_input <- stats::setNames(numeric_data[order(!incomplete)], paste0("v", seq_len(p_num)))
            result <- as.data.frame(.quietly(naniar::mcar_test(mcar_input)))[1, , drop = FALSE]

            # Guard against zero/negative df or non-finite output (e.g. co-missing
            # columns or zero complete cases), where 1 - pchisq(d2, 0) yields 0.
            if (!is.finite(result$df) || result$df <= 0 ||
                !is.finite(result$statistic) || !is.finite(result$p.value)) {
                return(paste0(
                    .("Little's MCAR test could not be computed because the missing-data patterns provide zero degrees of freedom (for example, variables are missing on identical rows or no complete cases exist across them)."),
                    excluded_note
                ))
            }

            p_str <- if (result$p.value < 0.0001) "< 0.0001" else sprintf("= %.4f", result$p.value)
            rejected <- result$p.value < 0.05
            interpretation <- if (rejected) {
                .("The data provide evidence against the MCAR assumption.")
            } else {
                .("The test does not reject the MCAR assumption, but this does not prove that the data are MCAR.")
            }
            message <- paste0(
                .fmt(
                    .("Little's MCAR test (naniar): chi-square = {chi2}, df = {df}, p {p}, missing patterns = {patterns}. {interp}"),
                    chi2 = sprintf("%.2f", result$statistic),
                    df = as.integer(result$df),
                    p = p_str,
                    patterns = as.integer(result$missing.patterns),
                    interp = interpretation
                ),
                " ", .fmt(.("Test N = {n} of {total} rows with at least one observed value among eligible numeric variables."),
                          n = n_eff, total = nrow(data)),
                scope_note,
                excluded_note,
                assumption_note,
                skew_note
            )
            # Preserve the original message interface. Only completed tests
            # carry a decision, made from the unrounded p-value.
            structure(message, mcar_rejected = rejected)
        }, error = function(e) {
            msg <- conditionMessage(e)
            if (grepl("singular|dgesv", msg, ignore.case = TRUE)) {
                return(paste0(
                    .("Little's MCAR test was not run because the selected numeric variables are linearly dependent (collinear / singular covariance matrix), so Little's quadratic form is not identifiable. Remove duplicate or linearly derived numeric columns and re-run."),
                    excluded_note
                ))
            }
            .fmt(.("Little's MCAR test could not be computed. Review variable types and missing-data patterns. Reason: {reason}"),
                 reason = msg)
        })
    },

    # library-audit 2026-10-23 meddecide [HIGH] DONE (same class): scaffold fixed rows in .init() for native summary Tables (guide section 6, section 26)
    .init = function() {
        vars <- unique(as.character(self$options$vars))
        if (length(vars) > 0L) {
            qs <- self$results$qualitySummary
            for (v in vars) {
                qs$addRow(rowKey = v, values = list(variable = .descriptivesCellText(v)))
            }
        }
        vo <- self$results$visualOverview
        vo$addRow(rowKey = "variables", values = list(metric = .("Variables")))
        vo$addRow(rowKey = "observations", values = list(metric = .("Observations")))
        vo$addRow(rowKey = "missing_vars", values = list(metric = .("Variables with Missing")))
        vo$addRow(rowKey = "complete_vars", values = list(metric = .("Complete Variables")))
        private$.layoutVisualCounts(self$data)
    },

    # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the type and missing-value counts
    #   behind the visual checks are rows of a native Table, known from the options and column classes.
    .visualCountLabels = function(data) {
        data <- data[intersect(unique(as.character(self$options$vars)), names(data))]
        rows <- list()
        if (length(data) == 0L) return(rows)
        if (self$options$plot_data_overview) {
            types <- sort(unique(private$.classLabels(data)))
            rows[paste0("class_", types)] <- lapply(types, function(type)
                list(check = .("Data Overview"), measure = .descriptivesCellText(type)))
        }
        if (self$options$plot_missing_patterns) {
            check <- .("Missing Patterns")
            rows$above_threshold <- list(check = check, measure = .fmt(
                .("Variables above {threshold}% missing threshold"), threshold = self$options$missing_threshold_visual))
            rows$total_missing <- list(check = check, measure = .("Total missing values"))
        }
        if (self$options$plot_data_types) {
            check <- .("Data Types")
            rows$character <- list(check = check, measure = .("Character variables (may need conversion)"))
            rows$numeric <- list(check = check, measure = .("Numeric variables"))
            rows$factor <- list(check = check, measure = .("Factor variables"))
            rows$datetime <- list(check = check, measure = .("Date/Time variables"))
            rows$logical <- list(check = check, measure = .("Logical variables"))
            if (any(private$.storageGroups(data) == "other"))
                rows$other <- list(check = check, measure = .("Other variable types"))
        }
        rows
    },

    # Multiple classes collapse into one string.
    .classLabels = function(data) {
        vapply(data, function(x) paste(class(x), collapse = "/"), character(1))
    },

    # Storage group of every selected variable; the groups always add up to ncol(data).
    .storageGroups = function(data) {
        vapply(data, function(x) {
            if (is.character(x)) "character"
            else if (is.numeric(x)) "numeric"
            else if (is.factor(x)) "factor"
            else if (inherits(x, c("Date", "POSIXt"))) "datetime"
            else if (is.logical(x)) "logical"
            else "other"
        }, character(1))
    },

    # The rows with blank counts, as shown before a run fills them.
    .layoutVisualCounts = function(data) {
        vc <- self$results$visualCounts
        rows <- private$.visualCountLabels(data)
        .layoutRows(vc, names(rows), rows)
        for (key in names(rows))
            vc$setRow(rowKey = key, values = c(rows[[key]], count = ""))
        vc$setNote("types", NULL)
    },

    .fillVisualCounts = function(data, threshold) {
        vc <- self$results$visualCounts
        missing_counts <- vapply(data, function(x) sum(is.na(x)), integer(1))
        # The same tolerance-safe helper as the missing-value notices.
        above <- vapply(missing_counts, function(mc) {
            private$.missingAbove(list(n = nrow(data), missing = mc), threshold)
        }, logical(1))
        classes <- table(private$.classLabels(data))
        groups <- table(factor(private$.storageGroups(data),
                               levels = c("character", "numeric", "factor", "datetime", "logical", "other")))
        counts <- c(stats::setNames(as.integer(classes), paste0("class_", names(classes))),
                    stats::setNames(as.integer(groups), names(groups)),
                    above_threshold = sum(above), total_missing = sum(missing_counts))
        for (key in as.character(unlist(vc$rowKeys)))
            vc$setRow(rowKey = key, values = list(count = counts[[key]]))
        if (self$options$plot_data_types)
            vc$setNote("types", .("Data types are the storage types of the columns. See the Data Types plot below for cell-level inference."))
    },

    # Clear the previous values once a run is accepted or no variable is chosen.
    # Panel visibility follows the options.
    .resetQualityOutputs = function(selected) {
        qs <- self$results$qualitySummary
        vars <- unique(as.character(self$options$vars))
        if (!identical(as.character(unlist(qs$rowKeys, use.names = FALSE)), vars)) {
            # On a reused instance .init() may still describe a previous
            # selection. Rebuild labels in the new order.
            .deleteTableRows(qs)
            for (v in vars)
                qs$addRow(rowKey = v, values = list(variable = .descriptivesCellText(v)))
        }
        qs$setNote("flags", NULL)
        qs$setNote("iqr_zero", NULL)
        for (i in seq_len(qs$rowCount)) {
            qs$setRow(rowNo = i, values = list(
                type = "", n = "", missing = "", missing_pct = "",
                unique = "", dup_pct = "", constant = "", high_card = "",
                outliers = "", outlier_pct = ""
            ))
        }
        qs$setVisible(selected)
        vo <- self$results$visualOverview
        for (i in seq_len(vo$rowCount)) {
            vo$setRow(rowNo = i, values = list(count = "", details = ""))
        }
        private$.layoutVisualCounts(self$data)
        vo$setVisible(selected && (self$options$plot_data_overview ||
                                   self$options$plot_missing_patterns ||
                                   self$options$plot_data_types))
        self$results$todo$setContent("<div></div>")
        self$results$text$setContent("<div></div>")
        self$results$text$setVisible(selected)
        self$results$summary$setContent("<div></div>")
        self$results$recommendations$setContent("<div></div>")
        self$results$explanations$setContent("<div></div>")
        # A valid run repopulates only the requested plots.
        self$results$plotDataOverview$setState(NULL)
        self$results$plotMissingPatterns$setState(NULL)
        self$results$plotDataTypes$setState(NULL)

    },

    .run = function() {
        # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
        #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
        validated_threshold <- private$.validatedThreshold()

        var_list <- unique(as.character(self$options$vars))
        if (length(var_list) > 0L) {
            if (nrow(self$data) == 0L)
                jmvcore::reject(.("Dataset contains no rows. Please provide data with at least one observation."),
                                code = "empty_dataset")
            missing_vars <- setdiff(var_list, names(self$data))
            if (length(missing_vars) > 0L)
                jmvcore::reject(.("Variables not found in dataset: {}. Please check variable names and try again."),
                                code = NULL, paste(missing_vars, collapse = ", "))
        }

        # Reset notices so the same message is not appended once per run cycle
        private$.noticeList <- list()
        private$.renderNotices()
        private$.resetQualityOutputs(length(var_list) > 0L)

        # Check if variables have been selected. If not, display a welcoming message.
        if (length(var_list) == 0L) {
            self$results$todo$setContent(private$.welcomeHtml())
            return()
        }

        analysis_data <- private$.normalizeFactorNA(self$data[, var_list, drop = FALSE])

        # Pre-compute per-variable summaries for downstream reporting.
        # .checkpoint() lets jamovi cancel a wide-table scan instead of freezing.
        summary_rows <- list()
        for (nm in names(analysis_data)) {
            private$.checkpoint()
            summary_rows[[length(summary_rows) + 1]] <- private$.profileVariable(nm, analysis_data[[nm]])
        }

        sizes <- private$.sampleSizes(summary_rows, analysis_data)
        flags <- private$.flagVariables(summary_rows)
        private$.addQualityNotices(flags, sizes)

        h <- private$.h
        quality_results <- list()

        # A disabled test has no report. An unavailable test carries its
        # diagnostic but no decision. Never infer either from translated text.
        mcar <- NULL
        if (self$options$check_missing) {
            missing_report <- private$.missingValueReport(analysis_data, summary_rows,
                                                          validated_threshold, flags$high_missing)
            mcar <- missing_report$mcar
            quality_results$missing <- missing_report$html
        }

        # duplicate_rows and na_dup_rows are set if the duplicate analysis runs
        duplicate_rows <- NA
        na_dup_rows <- 0L
        if (self$options$check_duplicates) {
            duplicates <- if (isTRUE(self$options$row_level_duplicates))
                private$.duplicateRowReport(analysis_data)
            else
                private$.duplicateValueReport(summary_rows)
            duplicate_rows <- duplicates$count
            na_dup_rows <- duplicates$with_missing
            quality_results$duplicate_mode_note <- duplicates$mode_note
            quality_results$duplicates <- duplicates$html
        }

        # Complete cases analysis (n_complete already computed above)
        if (length(var_list) > 1L) {
            complete_cases <- sizes$n_complete
            total_cases <- nrow(analysis_data)
            complete_pct <- round(complete_cases / total_cases * 100, 1)

            quality_results$completeness <- paste0(
                "<h4>", h(.("Data Completeness")), "</h4>",
                h(.("Complete cases: {complete}/{total} ({pct}%)"),
                  complete = complete_cases, total = total_cases, pct = complete_pct)
            )
        }

        # visdat Visual Analysis - Individual plot options
        if (self$options$plot_data_overview || self$options$plot_missing_patterns ||
            self$options$plot_data_types) {
            if (!requireNamespace("visdat", quietly = TRUE)) {
                private$.addNotice(
                    "WARNING",
                    .("Visual plots unavailable"),
                    .("The requested visual data quality plots cannot be drawn because the visdat package is not installed on this computer. All other checks - missing values, duplicates, constant variables and outliers - are complete and unaffected. To get the plots, install the package with install.packages('visdat') and re-run the analysis; otherwise switch the plot options off to hide the empty plot areas.")
                )
            }
            # One argument: .generate_visdat_analysis() builds its narrative from the
            # data and the plot options alone. It was briefly called with a second
            # `summary_rows` argument, which made every plot option abort .run() with
            # "unused argument (summary_rows)".
            visdat_results <- private$.generate_visdat_analysis(analysis_data)
            quality_results$visual <- visdat_results
        }

        private$.fillQualitySummary(summary_rows, flags$iqr_zero)

        # Combine all results and hide the HTML summary block when nothing populated it
        final_results <- paste(unlist(quality_results), collapse = "<br><br>")
        self$results$text$setContent(if (nzchar(final_results)) final_results else "<div></div>")
        self$results$text$setVisible(nzchar(final_results))

        private$.setPlotStates(analysis_data, var_list, validated_threshold)

        # Generate clinical summaries if requested
        if (self$options$showSummary) {
            private$.generateSummary(
                summary_rows, sizes$n_total, flags$high_missing, flags$constant,
                duplicate_rows, flags$high_card, flags$high_outlier,
                iqr_zero_vars = flags$iqr_zero, n_complete = sizes$n_complete, mcar = mcar
            )
        }

        if (self$options$showRecommendations) {
            private$.generateRecommendations(
                summary_rows, sizes$n_total, flags$high_missing, flags$constant,
                duplicate_rows, flags$high_card, flags$high_outlier, na_dup_rows,
                n_complete = sizes$n_complete, mcar = mcar
            )
        }

        if (self$options$showExplanations) {
            private$.generateExplanations()
        }

    },

    # Instructions shown until a variable is selected.
    .welcomeHtml = function() {
        h <- private$.h
        li <- private$.li
        paste0(
            "<div style='background-color: rgba(33, 159, 33, 0.1); padding: 20px; border-radius: 8px; margin: 20px 0; color: inherit;'>",
            "<h3 style='color: inherit; margin-top: 0;'>", h(.("Welcome to Enhanced Data Quality Assessment!")), "</h3>",
            "<p><strong>", h(.("Comprehensive data quality analysis with visual exploration capabilities")), "</strong></p>",
            "<p>", h(.("Includes visual data exploration through the {pkg} package"), pkg = "<strong>visdat</strong>"), "</p>",
            "<h4 style='color: inherit;'>", h(.("Quick Start:")), "</h4>",
            "<ol>",
            li(.("Select Variables:"), .("Choose one or more variables to assess")),
            li(.("Configure Analysis:"), .("Enable duplicate detection, missing value analysis")),
            li(.("Visual Exploration:"), .("Use visdat for visual data quality assessment")),
            li(.("Run Analysis:"), .("Get comprehensive data quality insights")),
            "</ol>",
            "<h4 style='color: inherit;'>", h(.("Analysis Features:")), "</h4>",
            "<ul>",
            li(.("Missing Value Analysis:"), .("Patterns and statistical summaries")),
            li(.("Duplicate Detection:"), .("Row and value-level duplicate analysis")),
            li(.("Data Completeness:"), .("Complete cases across variables")),
            li(.("Visual Data Overview:"), .("visdat integration for visual exploration")),
            li(.("Data Type Analysis:"), .("Automatic type detection and validation")),
            "</ul>",
            "</div>"
        )
    },

    # One row of per-variable facts: every report below reads these instead of the column.
    .profileVariable = function(var, data_vec) {
        n_total <- length(data_vec)
        n_missing <- sum(is.na(data_vec))
        missing_pct <- if (n_total > 0) private$.roundPct1(n_missing / n_total * 100) else NA
        n_nonmiss <- n_total - n_missing
        n_unique <- length(unique(jmvcore::naOmit(data_vec)))
        dup_pct <- if (n_nonmiss > 0) private$.roundPct1((n_nonmiss - n_unique) / n_nonmiss * 100) else NA
        vtype <- paste(class(data_vec), collapse = "/")

        near_zero_var <- FALSE
        high_card <- FALSE
        outlier_n <- NA
        iqr_zero <- FALSE
        # Constant = a single observed value, for numeric and categorical
        # alike. This detects EXACTLY constant variables, not "near-zero
        # variance" in the caret::nearZeroVar sense: a variable with
        # sd = 1e-9 - genuinely degenerate and quite capable of breaking a
        # model - is not flagged, because any absolute SD cut-off is
        # scale-dependent (metres vs millimetres gives SDs 1000x apart). A
        # proper frequency-ratio / percent-unique screen would be a new
        # feature. The former numeric rule (sd < .Machine$double.eps) left
        # a single non-missing value unflagged (sd is NA) while the
        # categorical rule flagged the same shape.
        near_zero_var <- n_nonmiss > 0 && n_unique <= 1
        if (is.numeric(data_vec)) {
            # High cardinality is expected/normal for continuous numeric
            # variables (e.g. tumor size, lab values), so it is only flagged
            # for non-numeric (ID-like / categorical) variables below to
            # reduce false alarms.
            if (n_nonmiss > 10) {
                q <- stats::quantile(data_vec, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE)
                iqr <- q[2] - q[1]
                if (!is.na(iqr) && is.finite(iqr)) {
                    iqr_zero <- (iqr == 0 && !near_zero_var)
                    # With Q1 = Q3 both fences equal that quartile and every
                    # differing value (all the non-zero counts of a
                    # zero-inflated variable) would be an "outlier", so the
                    # rule is not applied and the cells stay blank.
                    outlier_n <- if (iqr_zero) {
                        NA_integer_
                    } else {
                        sum(.outsideIqrFences(data_vec, 1.5, q), na.rm = TRUE)
                    }
                } else {
                    outlier_n <- NA_integer_
                }
            }
        } else if (is.factor(data_vec) || is.character(data_vec)) {
            high_card <- n_unique > 50 && n_unique > 0.5 * n_nonmiss
        }

        data.frame(
            variable = var,
            type = vtype,
            n = n_total,
            missing = n_missing,
            missing_pct = missing_pct,
            unique = n_unique,
            dup_pct = dup_pct,
            near_zero_var = near_zero_var,
            high_card = high_card,
            iqr_zero = iqr_zero,
            outlier_n = outlier_n,
            # An outlier COUNT cannot be read without the sample size behind
            # it: Tukey's 1.5xIQR rule has an asymptotic Normal outside rate
            # of 0.698%, rising in finite samples (~2% at n=30, ~3.5% at n=11).
            outlier_pct = if (!is.na(outlier_n) && n_nonmiss > 0) {
                private$.roundPct1(outlier_n / n_nonmiss * 100)
            } else {
                NA
            },
            stringsAsFactors = FALSE
        )
    },

    # Total and effective sample size (accounting for missingness so scattered
    # missing data across variables is flagged consistently across notices,
    # summary, and recommendations)
    .sampleSizes = function(summary_rows, data) {
        n_total <- nrow(data)
        n_complete <- sum(stats::complete.cases(data))
        obs_counts <- vapply(summary_rows, function(r) as.integer(r$n - r$missing), integer(1))
        min_obs <- if (length(obs_counts) > 0L) min(obs_counts) else n_total
        eff_n <- min(n_total, min_obs, as.integer(n_complete))
        list(n_total = n_total, n_complete = n_complete, min_obs = min_obs, eff_n = eff_n)
    },

    # Names of the variables that cross each screening rule.
    .flagVariables = function(summary_rows) {
        # Check for high missingness (>50%)
        high_missing_vars <- vapply(summary_rows, function(r) {
            if (private$.missingAbove(r, 50)) r$variable else NA_character_
        }, character(1))
        high_missing_vars <- high_missing_vars[!is.na(high_missing_vars)]

        # Check for constant (zero variance), high cardinality, and severe outliers (>5%)
        near_zero_vars <- vapply(summary_rows, function(r) {
            if (isTRUE(r$near_zero_var)) r$variable else NA_character_
        }, character(1))
        near_zero_vars <- near_zero_vars[!is.na(near_zero_vars)]

        high_card_vars <- vapply(summary_rows, function(r) {
            if (isTRUE(r$high_card)) r$variable else NA_character_
        }, character(1))
        high_card_vars <- high_card_vars[!is.na(high_card_vars)]

        # Exclude zero-IQR variables (where Tukey fences collapse to [Q1, Q1],
        # e.g. 0/1 binary indicators or zero-inflated counts) and require at least
        # 2 flagged observations to avoid small-sample single-point false alarms.
        high_outlier_vars <- vapply(summary_rows, function(r) {
            n_nonmiss_r <- r$n - r$missing
            if (!isTRUE(r$iqr_zero) && !is.na(r$outlier_n) && r$outlier_n >= 2L && n_nonmiss_r > 0 &&
                (r$outlier_n * 100 > n_nonmiss_r * 5 + 64 * .Machine$double.eps * max(1, n_nonmiss_r * 5))) {
                r$variable
            } else {
                NA_character_
            }
        }, character(1))
        high_outlier_vars <- high_outlier_vars[!is.na(high_outlier_vars)]

        iqr_zero_vars <- vapply(summary_rows, function(r) {
            if (isTRUE(r$iqr_zero)) r$variable else NA_character_
        }, character(1))
        iqr_zero_vars <- iqr_zero_vars[!is.na(iqr_zero_vars)]

        list(high_missing = high_missing_vars, constant = near_zero_vars, high_card = high_card_vars,
             high_outlier = high_outlier_vars, iqr_zero = iqr_zero_vars)
    },

    # Native notices carry warnings. The report retains the descriptive results.
    .addQualityNotices = function(flags, sizes) {
        high_missing_vars <- flags$high_missing
        near_zero_vars <- flags$constant
        if (length(high_missing_vars) > 0) {
            private$.addNotice(
                "STRONG_WARNING",
                .("High missingness (>50%)"),
                if (length(high_missing_vars) == 1L) {
                    .fmt(.("1 variable exceeds 50% missingness: {vars}. Complete-case analysis may be severely biased."),
                         vars = high_missing_vars)
                } else {
                    .fmt(.("{count} variables exceed 50% missingness: {vars}. Complete-case analysis may be severely biased."),
                         count = length(high_missing_vars), vars = paste(high_missing_vars, collapse = ", "))
                }
            )
        }
        if (length(near_zero_vars) > 0) {
            private$.addNotice(
                "STRONG_WARNING",
                .("Constant (zero-variance) variables"),
                .fmt(.("Variables with no variation at all: {vars}. Exclude from predictive models."),
                     vars = paste(near_zero_vars, collapse = ", "))
            )
        }
        if (sizes$n_total < 20) {
            private$.addNotice(
                "STRONG_WARNING",
                .("Very small sample size"),
                .fmt(.("Dataset has n={n} observations; statistical estimates may be unstable."),
                     n = sizes$n_total)
            )
        } else if (sizes$eff_n < 20) {
            private$.addNotice(
                "STRONG_WARNING",
                .("Very small effective sample size"),
                .fmt(.("Dataset has n={n} rows, but missing values reduce the effective sample to {eff} (complete cases: {complete}; minimum non-missing per variable: {minObs}); statistical estimates may be unstable."),
                     n = sizes$n_total, eff = sizes$eff_n, complete = as.integer(sizes$n_complete), minObs = as.integer(sizes$min_obs))
            )
        }
    },

    # Missing values per variable and per case, with Little's test. `mcar` holds its decision.
    .missingValueReport = function(data, summary_rows, threshold, high_missing_vars) {
        h <- private$.h
        esc <- htmltools::htmlEscape
        # OPTIMIZED: Extract directly from summary_rows instead of re-iterating
        missing_summary <- setNames(
            vapply(summary_rows, function(row) {
                pct_str <- private$.formatPctAboveBoundary(row, c(threshold, 50), fixed_1dp = FALSE)
                h(.("Missing: {missing}/{n} ({pct}%)"),
                  missing = row$missing, n = row$n, pct = pct_str)
            }, character(1)),
            vapply(summary_rows, function(r) r$variable, character(1))
        )

        # Case-level missingness distribution
        case_missing <- rowSums(is.na(data))
        case_summary <- h(
            .("Case-level missing: median {median}, mean {mean}, max {max} (of {nvars} vars)"),
            median = sprintf("%.1f", stats::median(case_missing)),
            mean = sprintf("%.1f", mean(case_missing)),
            max = as.integer(max(case_missing)),
            nvars = ncol(data))

        private$.checkpoint()
        mcar_msg <- private$.mcarTestMessage(data)
        rejected <- attr(mcar_msg, "mcar_rejected", exact = TRUE)
        finding <- if (is.null(rejected)) {
            mcar_msg
        } else if (rejected) {
            .("Little's test found evidence against the MCAR assumption for the numeric variables tested.")
        } else {
            .("Little's test does not reject the MCAR assumption for the numeric variables tested. This does not establish MCAR.")
        }
        mcar <- list(rejected = rejected, finding = finding)
        if (isTRUE(rejected)) {
            mcar$advice <- .("Investigate why values are missing and assess the risk of selection bias before relying on complete cases.")
            private$.addNotice("WARNING", "", paste(finding, mcar$advice))
        }

        # Threshold flagging
        flags <- vapply(summary_rows, function(row) {
            if (private$.missingAbove(row, threshold)) row$variable else NA_character_
        }, character(1))
        flags <- flags[!is.na(flags)]

        flag_html <- if (length(flags) > 0) {
            paste0("<p><strong>", h(.("Variables exceeding {threshold}% missing:"), threshold = threshold),
                   "</strong> ", esc(paste(flags, collapse = ", ")), "</p>")
        } else if (threshold > 50 && length(high_missing_vars) > 0) {
            paste0("<p><em>", h(.("Note: 0 variables exceed the custom {threshold}% threshold, but the fixed >50% critical missingness warning above still applies."), threshold = threshold), "</em></p>")
        } else {
            ""
        }

        html <- paste0(
            "<h4>", h(.("Missing Value Analysis")), "</h4>",
            paste(esc(names(missing_summary)), missing_summary, sep = ": ", collapse = "<br>"),
            "<br>", case_summary,
            "<br>", esc(mcar_msg),
            flag_html
        )
        list(html = html, mcar = mcar)
    },

    # Duplicate rows across all selected variables.
    .duplicateRowReport = function(data) {
        h <- private$.h
        esc <- htmltools::htmlEscape

        # When only one variable is selected, explain that multi-column row
        # signatures need >=2 variables, while still applying true row-level
        # duplicate semantics (counting repeated NA rows consistently with
        # multi-variable row mode).
        mode_note <- if (ncol(data) <= 1L) {
            paste0(
                "<div style='background-color: rgba(33, 144, 246, 0.11); color: inherit; padding: 10px; ",
                "border-left: 4px solid #2196f3; border-radius: 4px; margin-bottom: 10px;'>",
                h(.("Row-level duplicate analysis needs at least two variables to compare multi-column row signatures. With one variable selected, the row-level count below counts repeated values including repeated missing (NA) entries (unlike value-level mode, which excludes NAs). Select more variables to compare full row signatures.")),
                "</div>")
        }

        # Check for duplicate rows across all selected variables
        total_rows <- nrow(data)
        dup_idx <- duplicated(data)
        duplicate_rows <- sum(dup_idx)
        unique_rows <- total_rows - duplicate_rows
        duplicate_pct <- round(duplicate_rows / total_rows * 100, 1)
        na_dup_rows <- sum(dup_idx & rowSums(is.na(data)) > 0L)

        # Identify top duplicated row signatures
        dup_keys <- ""
        if (duplicate_rows > 0) {
            # Pasting every row into a signature and tabulating it is the
            # most expensive step here on a large registry export.
            private$.checkpoint()
            # unname() is load bearing: lapply() preserves column names, so a
            # selected column called `sep`, `collapse`, or `recycle0` would be
            # matched as a formal argument of paste() instead of a value vector.
            # Group by integer-coded tuples, not delimiter-bearing values.
            row_keys <- do.call(paste, c(unname(lapply(data, function(x) {
                match(x, unique(x))
            })), sep = ":"))
            group_id <- match(row_keys, unique(row_keys))
            first_rows <- which(!duplicated(group_id))
            patterns <- do.call(paste, c(unname(lapply(data, function(x) {
                vals_sub <- x[first_rows]
                na_mask <- is.na(vals_sub)
                values <- as.character(vals_sub)
                lit_na <- !na_mask & values == "NA"
                values[na_mask] <- "<NA>"
                values[lit_na] <- "\"NA\""
                if (any(grepl("||", values, fixed = TRUE), na.rm = TRUE))
                    values <- encodeString(values, quote = '"')
                values
            })), sep = "||"))
            key_freq <- data.frame(Var1 = patterns, Freq = tabulate(group_id))
            key_freq <- key_freq[key_freq$Freq > 1, ]
            key_freq <- key_freq[order(-key_freq$Freq), ]
            top_keys <- utils::head(key_freq, 5)
            top_lines <- vapply(seq_len(nrow(top_keys)), function(i) {
                h(.("{pattern} (n={n})"),
                  pattern = esc(as.character(top_keys$Var1[i])),
                  n = top_keys$Freq[i])
            }, character(1))
            dup_keys <- paste0("<br><em>", h(.("Top duplicated patterns (first 5):")), "</em><br>",
                               paste(top_lines, collapse = "<br>"))
        }

        na_dup_note <- if (na_dup_rows > 0L) {
            paste0(
                "<p style='margin-top: 8px; font-size: 0.9em; color: inherit; opacity: 0.85;'>",
                "<em>", h(.("Missing-Value Duplicate Note:")), "</em> ",
                h(.("Duplicate rows that contain missing values (NA): {naDups} of {dups}. Distinct patients who share the same unmeasured fields match as duplicate rows; verify patient identifiers before deduplicating."),
                  naDups = na_dup_rows, dups = duplicate_rows),
                "</p>"
            )
        } else {
            ""
        }

        html <- paste0(
            "<h4>", h(.("Duplicate Row Analysis")), "</h4>",
            h(.("Total rows: {n}"), n = total_rows), "<br>",
            h(.("Unique rows: {n}"), n = unique_rows), "<br>",
            h(.("Duplicate rows: {n} ({pct}%)"), n = duplicate_rows, pct = duplicate_pct),
            dup_keys,
            na_dup_note
        )
        list(html = html, count = duplicate_rows, with_missing = na_dup_rows, mode_note = mode_note)
    },

    # Repeated values within each variable.
    .duplicateValueReport = function(summary_rows) {
        h <- private$.h
        esc <- htmltools::htmlEscape

        # Check for duplicates within each variable, read from the
        # per-variable profile already computed above (non-missing minus
        # unique) rather than re-scanning every column. The total feeds
        # the plain-language summary and recommendations so they report
        # a non-zero count in value-level mode.
        dup_counts <- vapply(summary_rows, function(r) (r$n - r$missing) - r$unique, integer(1))
        duplicate_rows <- sum(dup_counts)

        dup_summary <- setNames(
            vapply(seq_along(summary_rows), function(i) {
                r <- summary_rows[[i]]
                if (is.na(r$dup_pct)) {
                    h(.("Unique: {unique}, Duplicates: {dups} (N/A - no non-missing values)"),
                      unique = r$unique, dups = dup_counts[i])
                } else {
                    h(.("Unique: {unique}, Duplicates: {dups} ({pct}% of non-missing)"),
                      unique = r$unique, dups = dup_counts[i], pct = r$dup_pct)
                }
            }, character(1)),
            vapply(summary_rows, function(r) r$variable, character(1))
        )

        html <- paste0(
            "<h4>", h(.("Duplicate Value Analysis")), "</h4>",
            paste(esc(names(dup_summary)), dup_summary, sep = ": ", collapse = "<br>"),
            "<p style='margin-top: 10px; font-size: 0.9em; color: inherit; opacity: 0.75;'>",
            "<em>", h(.("Interpretation Note:")), "</em> ",
            h(.("For categorical variables with few unique levels (e.g., 'Gender', 'Status'), a high number of 'Duplicates' often reflects data redundancy (many observations sharing the same valid value), not necessarily data errors. For identifier variables (e.g., 'Patient ID'), duplicates would typically indicate errors.")),
            "</p>"
        )
        list(html = html, count = duplicate_rows, with_missing = 0L)
    },

    # Populate native Variable Quality Summary Table (guide section 26)
    .fillQualitySummary = function(summary_rows, iqr_zero_vars) {
        qs <- self$results$qualitySummary
        existing_keys <- unlist(qs$rowKeys)
        for (r in summary_rows) {
            n_total <- as.integer(r$n)
            n_miss <- as.integer(r$missing)
            n_nonmiss <- n_total - n_miss
            n_uniq <- as.integer(r$unique)
            miss_prop <- if (n_total > 0L) n_miss / n_total else ""
            dup_prop <- if (n_nonmiss > 0L) (n_nonmiss - n_uniq) / n_nonmiss else ""
            out_n <- if (!is.na(r$outlier_n)) as.integer(r$outlier_n) else ""
            out_prop <- if (!is.na(r$outlier_n) && n_nonmiss > 0L) r$outlier_n / n_nonmiss else ""
            vals <- list(
                variable = .descriptivesCellText(r$variable),
                type = as.character(r$type),
                n = n_total,
                missing = n_miss,
                missing_pct = miss_prop,
                unique = n_uniq,
                dup_pct = dup_prop,
                constant = if (isTRUE(r$near_zero_var)) .("Yes") else .("No"),
                high_card = if (isTRUE(r$high_card)) .("Yes") else .("No"),
                outliers = out_n,
                outlier_pct = out_prop
            )
            if (r$variable %in% existing_keys) {
                qs$setRow(rowKey = r$variable, values = vals)
            } else {
                qs$addRow(rowKey = r$variable, values = vals)
            }
        }
        qs$setVisible(TRUE)
        qs$setNote("flags", paste(
            .("The Rows column counts every row, including those with a missing value; %Duplicates and %Outliers are percentages of the non-missing values."),
            .("Empty and whitespace-only labels count as missing. The literal label 'NA' counts as an observed value."),
            .("Numeric NA and NaN count as the same missing value when comparing rows."),
            .("Flags: constant (zero-variance) variables, high cardinality (many unique values), and IQR-based outlier counts for numeric variables."),
            .("The constant flag identifies variables with no variation at all; it does not screen for the broader near-zero variance case (very low but non-zero variation), for which caret::nearZeroVar() is the appropriate tool."),
            .("The high-cardinality flag is applied to categorical and text variables only (>50 unique values and >50% of non-missing observations); numeric, date/time, and logical variables are deliberately not flagged."),
            .("A high %Duplicates is expected for categorical variables with few levels. Repeated identifiers may represent legitimate visits or specimens."),
            .fmt(.("Read %Outliers rather than the raw count: under Tukey's 1.5{times}IQR rule (computed with Hyndman-Fan type-7 quartiles, which can differ from boxplot hinges in small samples), the asymptotic Normal outside rate is 0.698% (n -> Inf), whereas finite Normal samples have higher expected rates (~2% at n=30 and ~3.5% at n=11; Hoaglin, Iglewicz & Tukey, 1986). The rule is not applied to variables with 10 or fewer non-missing values, and the >5% summary warning requires at least 2 flagged values and IQR > 0."), times = "\u00d7")
        ), init = FALSE)
        if (length(iqr_zero_vars) > 0L) {
            qs$setNote("iqr_zero", .fmt(
                .("Zero-IQR variables ({vars}): the first and third quartiles coincide, so both Tukey fences equal that quartile and every differing value would count as an outlier. The rule is not applied to these variables and their outlier cells are blank."),
                # setNote() re-translates the note; older jmvcore cuts it at " [".
                vars = paste(chartr("[]", "()", .descriptivesCellText(iqr_zero_vars)), collapse = ", ")
            ), init = FALSE)
        }
    },

    # library-audit 2026-09-16 ClinicoPathDescriptives [LOW]: the visdat plots draw every cell of the
    #   selection, so state holds the variable names, not the rows (state is saved in the .omv); each
    #   renderer rebuilds the frame from self$data, which jamovi re-reads for it (requiresData: true).
    .setPlotStates = function(data, var_list, threshold) {
        plotData <- list(
            vars = var_list,
            threshold = threshold
        )

        if (self$options$plot_data_overview) {
            private$.checkpoint()
            self$results$plotDataOverview$setState(plotData)
        }

        if (self$options$plot_missing_patterns) {
            private$.checkpoint()
            self$results$plotMissingPatterns$setState(plotData)
        }

        if (self$options$plot_data_types) {
            private$.checkpoint()
            # visdat::vis_guess() type-guesses every individual CELL, so its cost
            # is proportional to rows x columns and it runs on the render thread
            # where nothing can cancel it. Above this size the plot is replaced by
            # an explanation rather than freezing jamovi.
            n_cells <- nrow(data) * ncol(data)
            if (n_cells > 2e5) {
                # Plain text: it is drawn with geom_text, not rendered as HTML.
                plotData$skip_message <- .fmt(
                    .("The data types plot was not drawn because the selection is too large: {rows} rows x {cols} variables is {cells} cells, and this plot guesses a type for every cell individually (the limit is 200,000 cells). Nothing else in the report is affected - the 'Type' column of the Variable Quality Summary above reports each variable's storage type for the full selection. To see the plot, select fewer variables or apply a row filter, then run again."),
                    rows = nrow(data),
                    cols = ncol(data),
                    # base:: is REQUIRED here: `@import jmvcore` brings
                    # jmvcore::format into this namespace, which masks
                    # base::format and silently swallows big.mark/scientific.
                    cells = base::format(n_cells, big.mark = ",", scientific = FALSE)
                )
            }
            self$results$plotDataTypes$setState(plotData)
        }
    },

    # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): a warning is a native notice, so
    #   the missing visdat package is reported once, by the "Visual plots unavailable" notice.
    .generate_visdat_analysis = function(data) {
        h <- private$.h

        # Populate native Visual Analysis Overview Table (guide section 26) before checking
        # visdat availability: these counts use base R only and should never remain
        # blank when visual plot options are enabled.
        n_vars <- as.integer(ncol(data))
        n_obs <- as.integer(nrow(data))
        missing_vars <- as.integer(sum(vapply(data, function(x) any(is.na(x)), logical(1))))
        complete_vars <- as.integer(n_vars - missing_vars)

        vo <- self$results$visualOverview
        vo_keys <- unlist(vo$rowKeys)
        fill_vo <- function(key, metric, count, details = "") {
            vals <- list(metric = metric, count = as.integer(count), details = details)
            if (key %in% vo_keys) vo$setRow(rowKey = key, values = vals)
            else vo$addRow(rowKey = key, values = vals)
        }
        fill_vo("variables", .("Variables"), n_vars)
        fill_vo("observations", .("Observations"), n_obs)
        fill_vo("missing_vars", .("Variables with Missing"), missing_vars,
                details = paste0(missing_vars, " / ", n_vars))
        fill_vo("complete_vars", .("Complete Variables"), complete_vars,
                details = paste0(complete_vars, " / ", n_vars))
        vo$setVisible(TRUE)
        private$.fillVisualCounts(data, private$.validatedThreshold())

        # Safely require visdat for plot narrative
        if (!requireNamespace("visdat", quietly = TRUE)) {
            return(NULL)
        }

        # Determine which analyses are enabled
        enabled_analyses <- character(0)
        if (self$options$plot_data_overview) enabled_analyses <- c(enabled_analyses, .("Data Overview"))
        if (self$options$plot_missing_patterns) enabled_analyses <- c(enabled_analyses, .("Missing Patterns"))
        if (self$options$plot_data_types) enabled_analyses <- c(enabled_analyses, .("Data Types"))

        # Generate visual analysis summary
        header_html <- paste0(
            "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; margin-bottom: 20px; color: inherit;'>",
            "<h3 style='color: inherit; margin-top: 0;'>", h(.("Visual Data Exploration (visdat)")), "</h3>",
            "<p>", h(.("Visual data quality assessment via visdat (Tierney, 2017, Journal of Open Source Software)")), "</p>",
            "<p><strong>", h(.("Enabled Analyses:")), "</strong> ", htmltools::htmlEscape(paste(enabled_analyses, collapse = ", ")), "</p>",
            "</div>"
        )

        # Analysis insights based on enabled plots
        insights_html <- private$.generate_visdat_insights(data)

        return(paste0(header_html, insights_html))
    },

    .generate_visdat_insights = function(data) {
        h <- private$.h
        lip <- private$.lip

        # Generate insights based on enabled plot types
        insights_html <- paste0(
            "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border-radius: 8px; margin-bottom: 15px; color: inherit;'>",
            "<h4 style='color: inherit; margin-top: 0;'>", h(.("Visual Analysis Insights")), "</h4>"
        )

        if (self$options$plot_data_types) {
            insights_html <- paste0(insights_html,
                "<p>", h(.("How to read the Data Types plot: each cell is classified from its printed text, so in a column coded F/M or T/F the F and T cells are shown as logical, and decimal values that happen to be whole numbers are shown as integer. Stripes of this kind within one column are expected and do not indicate corrupted data.")), "</p>"
            )
        }

        # Add recommendations
        insights_html <- paste0(insights_html,
            "<p><strong>", h(.("Recommendations:")), "</strong></p>",
            "<ul>",
            lip(.("Review visual plots below for detailed patterns")),
            if (anyNA(data)) lip(.("Address missing value issues before analysis")) else "",
            lip(.("Validate data types match analysis requirements")),
            "</ul>",
            "</div>"
        )

        return(insights_html)
    },

    # The selection a visdat plot draws: the same columns .run() analysed, rebuilt from self$data
    # (requiresData: true), with explicit NA factor levels normalized identically to .run().
    .visdatFrame = function(plotData) {
        if (is.null(plotData) || length(plotData$vars) == 0 || is.null(self$data)) return(NULL)
        if (!all(plotData$vars %in% names(self$data))) return(NULL)
        d <- private$.normalizeFactorNA(as.data.frame(self$data[, plotData$vars, drop = FALSE]))
        if (nrow(d) == 0) NULL else d
    },

    .plotDataOverview = function(image, ggtheme, theme, ...) {
        # Get plot state
        plotData <- image$state
        if (is.null(plotData)) {
            return(FALSE)
        }

        plotFrame <- private$.visdatFrame(plotData)
        if (is.null(plotFrame)) {
            return(FALSE)
        }

        # Check if visdat package is available
        if (!requireNamespace("visdat", quietly = TRUE)) {
            return(FALSE)
        }

        tryCatch({
            # Create data overview plot; apply theme elements only so vis_dat's
            # fill scale (with na.value = "grey50") is preserved intact.
            plot <- .quietly(visdat::vis_dat(plotFrame)) +
                private$.visdatTheme(ggtheme)

            print(plot)
            return(TRUE)

        }, error = function(e) {
            private$.placeholderPlot(.fmt(
                .("The data overview plot could not be drawn for this selection (variables selected: {n}). Every other data quality check above is unaffected - only this picture is missing. This usually means the selection exceeds visdat's 900,000-cell display limit or contains a variable type the overview cannot display (such as a list column). Try selecting fewer variables, filtering rows, or turning off 'Data overview plot' and reading the Variable Quality Summary table instead. Technical detail: {detail}"),
                n = ncol(plotFrame), detail = conditionMessage(e)
            ))
        })
    },

    .plotMissingPatterns = function(image, ggtheme, theme, ...) {
        # Get plot state
        plotData <- image$state
        if (is.null(plotData)) {
            return(FALSE)
        }

        plotFrame <- private$.visdatFrame(plotData)
        if (is.null(plotFrame)) {
            return(FALSE)
        }

        # Check if visdat package is available
        if (!requireNamespace("visdat", quietly = TRUE)) {
            return(FALSE)
        }

        tryCatch({
            # Create missing patterns plot.
            # visdat::vis_miss() uses an unnamed manual fill scale, which maps
            # 100%-missing frames to grey80 (same as 0% missing), and jamovi's
            # full ggtheme replaces the fill scale altogether. Pin named FALSE/TRUE
            # colors while preserving vis_miss's Present/Missing % labels, and
            # apply only theme elements from ggtheme with bottom legend preserved.
            base_plot <- .quietly(visdat::vis_miss(
                plotFrame,
                sort_miss = TRUE,  # Sort by missingness for clarity
                show_perc = TRUE,  # Show percentage missing
                show_perc_col = TRUE  # Show percentage by column
            ))
            orig_fill <- base_plot$scales$get_scales("fill")
            miss_labels <- if (!is.null(orig_fill) && is.character(orig_fill$labels) && length(orig_fill$labels) == 2L) {
                orig_fill$labels
            } else {
                c("Present", "Missing")
            }

            plot <- .quietly(
                base_plot +
                    ggplot2::scale_fill_manual(
                        name = "",
                        values = c("FALSE" = "grey80", "TRUE" = "grey20"),
                        limits = c(FALSE, TRUE),
                        labels = miss_labels
                    )
            ) +
                ggplot2::labs(
                    subtitle = .fmt(.("Missing value patterns (threshold for warnings: {threshold}%)"), threshold = plotData$threshold)
                ) +
                private$.visdatTheme(ggtheme, legend_bottom = TRUE)
            plot <- plot + ggplot2::theme(plot.margin = ggplot2::margin(
                t = 5, r = private$.labelOverhang(plot, image$width), b = 40, l = 5))

            print(plot)
            return(TRUE)

        }, error = function(e) {
            private$.placeholderPlot(.fmt(
                .("The missing-values pattern plot could not be drawn for this selection (variables selected: {n}). The missing-value counts and percentages in the summary table above are unaffected - only this picture is missing, so you cannot see how the gaps line up across variables. This usually means the selection exceeds visdat's 900,000-cell display limit or a selected variable has an unsupported type. Try selecting fewer variables or filtering rows and running again. Technical detail: {detail}"),
                n = ncol(plotFrame), detail = conditionMessage(e)
            ))
        })
    },

    .plotDataTypes = function(image, ggtheme, theme, ...) {
        # Get plot state
        plotData <- image$state

        if (is.null(plotData)) {
            return(FALSE)
        }

        # .run() refused this plot on size grounds; say so where the user is looking
        if (!is.null(plotData$skip_message)) {
            return(private$.placeholderPlot(plotData$skip_message))
        }

        plotFrame <- private$.visdatFrame(plotData)
        if (is.null(plotFrame)) {
            return(FALSE)
        }

        # Check if visdat package is available
        if (!requireNamespace("visdat", quietly = TRUE)) {
            return(FALSE)
        }

        tryCatch({
            # Create data types plot; apply theme elements only so vis_guess's
            # fill scale (with na.value = "grey50") is preserved intact.
            plot <- .quietly(visdat::vis_guess(plotFrame)) +
                private$.visdatTheme(ggtheme)

            print(plot)
            return(TRUE)

        }, error = function(e) {
            private$.placeholderPlot(.fmt(
                .("The data types plot could not be drawn for this selection (variables selected: {n}). The 'Type' column of the Variable Quality Summary table above still reports each variable's storage type - only this value-by-value guess is missing. Guessing types cell by cell is also slow on large tables, so this can fail on very wide or very long data. Try selecting fewer variables, or turn off 'Data types plot' and use the summary table instead. Technical detail: {detail}"),
                n = ncol(plotFrame), detail = conditionMessage(e)
            ))
        })
    },

    .generateSummary = function(summary_rows, n_total, high_missing_vars, near_zero_vars,
                                duplicate_rows, high_card_vars = character(0),
                                high_outlier_vars = character(0),
                                iqr_zero_vars = character(0),
                                n_complete = n_total, mcar = NULL) {
        h <- private$.h
        esc <- htmltools::htmlEscape

        n_vars_analyzed <- length(summary_rows)
        threshold <- private$.validatedThreshold()

        # Identify the single worst variable for missingness using UNROUNDED
        # proportions (VAL-dataquality-04) so 50.04% always beats 49.96% and
        # agrees with high_missing_vars. Format with extra decimals whenever
        # rounding would collapse a strictly-above-threshold value to the boundary.
        miss_props <- vapply(summary_rows, function(r) {
            if (r$n > 0) r$missing / r$n else 0
        }, numeric(1))
        worst_idx <- if (length(miss_props) > 0) which.max(miss_props) else integer(0)
        worst_missing_var <- if (length(worst_idx) > 0) summary_rows[[worst_idx]]$variable else NA_character_
        max_missing_pct_str <- if (length(worst_idx) > 0) {
            paste0(private$.formatPctAboveBoundary(summary_rows[[worst_idx]], c(threshold, 50), fixed_1dp = TRUE), "%")
        } else {
            "0.0%"
        }

        # Effective sample size accounts for missingness so a table with 100 rows
        # and 95% missing values is never rated as having a large sample.
        obs_counts <- vapply(summary_rows, function(r) as.integer(r$n - r$missing), integer(1))
        min_obs <- if (length(obs_counts) > 0L) min(obs_counts) else n_total
        eff_n <- min(n_total, min_obs, as.integer(n_complete))

        # Get duplicate info
        dup_count <- if (!is.null(duplicate_rows) && !is.na(duplicate_rows)) as.integer(duplicate_rows) else 0L
        row_level_dupes <- isTRUE(self$options$row_level_duplicates)

        # Disabled optional checks so users never mistake an unchecked run for an all-clear
        unchecked <- character(0)
        if (!isTRUE(self$options$check_missing))
            unchecked <- c(unchecked, .("Missing value analysis (including Little's MCAR test)"))
        if (!isTRUE(self$options$check_duplicates)) {
            unchecked <- c(unchecked, .("Duplicate detection (row-level and value-level)"))
        } else if (!row_level_dupes) {
            unchecked <- c(unchecked, .("Row-level duplicate detection"))
        }

        # Count variables exceeding the user's own stated missingness tolerance
        vars_above_threshold <- sum(vapply(summary_rows, function(r) {
            private$.missingAbove(r, threshold)
        }, logical(1)))

        # Shared "no flags" criterion covering every flag raised in the summary
        # table and Recommended Actions (including high cardinality, >5% outliers,
        # and effective sample size after missingness).
        no_flags_raised <- !isTRUE(mcar$rejected) &&
            length(high_missing_vars) == 0 &&
            vars_above_threshold == 0 &&
            (!row_level_dupes || dup_count == 0L) &&
            length(near_zero_vars) == 0 &&
            length(high_card_vars) == 0 &&
            length(high_outlier_vars) == 0 &&
            eff_n >= 30

        # Determine overall assessment. This describes what the checks found, not
        # whether the data are fit for any particular purpose.
        overall_assessment <- if (no_flags_raised) {
            h(.("No quality flags raised by the checks that were run"))
        } else if (isTRUE(mcar$rejected)) {
            h(mcar$advice)
        } else if (!isTRUE(self$options$showRecommendations)) {
            # The Recommended Actions panel is switched off: do not point at it.
            if (eff_n < 20 || length(high_missing_vars) > 0) {
                h(.("Quality flags raised - see the Key Findings above"))
            } else {
                h(.("Minor quality flags raised - see the Key Findings above"))
            }
        } else if (eff_n < 20 || length(high_missing_vars) > 0) {
            h(.("Quality flags raised - see Recommended Actions below"))
        } else {
            h(.("Minor quality flags raised - see Recommended Actions below"))
        }

        # Intro sentence (complete translatable sentences for singular/plural)
        vars_strong <- if (n_vars_analyzed == 1L) {
            paste0("<strong>", h(.("{n} variable"), n = n_vars_analyzed), "</strong>")
        } else {
            paste0("<strong>", h(.("{n} variables"), n = n_vars_analyzed), "</strong>")
        }
        obs_strong <- if (n_total == 1L) {
            paste0("<strong>", h(.("{n} observation"), n = n_total), "</strong>")
        } else {
            paste0("<strong>", h(.("{n} observations"), n = n_total), "</strong>")
        }
        analyzed_sentence <- h(.("Analyzed {vars} from {obs}."), vars = vars_strong, obs = obs_strong)

        # Missing data bullet
        missing_item <- ""
        if (self$options$check_missing || vars_above_threshold > 0L || length(high_missing_vars) > 0L) {
            n_high <- length(high_missing_vars)
            worst_em <- if (!is.na(worst_missing_var)) paste0("<em>", esc(worst_missing_var), "</em>") else ""
            if (threshold > 50 && n_high > 0L && vars_above_threshold < n_high) {
                crit_part <- if (n_high == 1L) {
                    h(.("{nHigh} variable exceeds the fixed >50% critical missingness threshold"), nHigh = n_high)
                } else {
                    h(.("{nHigh} variables exceed the fixed >50% critical missingness threshold"), nHigh = n_high)
                }
                custom_part <- if (vars_above_threshold == 1L) {
                    h(.("{nCustom} exceeds the custom {threshold}% threshold"), nCustom = vars_above_threshold, threshold = threshold)
                } else {
                    h(.("{nCustom} exceed the custom {threshold}% threshold"), nCustom = vars_above_threshold, threshold = threshold)
                }
                missing_body <- h(.("{crit} ({custom}; highest: {var} at {pct} missing)"),
                                  crit = crit_part, custom = custom_part, var = worst_em, pct = esc(max_missing_pct_str))
            } else {
                base_part <- if (vars_above_threshold == 1L) {
                    h(.("{n} variable exceeds {threshold}% missing threshold"), n = vars_above_threshold, threshold = threshold)
                } else {
                    h(.("{n} variables exceed {threshold}% missing threshold"), n = vars_above_threshold, threshold = threshold)
                }
                if (n_high > 0L && !is.na(worst_missing_var)) {
                    missing_body <- h(.("{base} (highest: {var} at {pct} missing)"),
                                      base = base_part, var = worst_em, pct = esc(max_missing_pct_str))
                } else {
                    missing_body <- base_part
                }
            }
            missing_item <- paste0("<li><strong>", h(.("Missing Data:")), "</strong> ", missing_body, "</li>")
        }

        # Duplicate bullet
        dup_item <- ""
        if (self$options$check_duplicates) {
            dup_body <- if (row_level_dupes) {
                if (dup_count == 0L) {
                    h(.("{n} duplicate rows detected"), n = dup_count)
                } else if (dup_count == 1L) {
                    h(.("{n} duplicate row detected - review for data entry errors, valid repetitions, or shared missingness patterns"), n = dup_count)
                } else {
                    h(.("{n} duplicate rows detected - review for data entry errors, valid repetitions, or shared missingness patterns"), n = dup_count)
                }
            } else {
                if (dup_count == 0L) {
                    h(.("{n} duplicate values detected"), n = dup_count)
                } else if (dup_count == 1L) {
                    h(.("{n} duplicate value detected - expected for categorical variables; only diagnostic for identifier variables"), n = dup_count)
                } else if (length(summary_rows) > 1L) {
                    # The count is a sum over variables; say so, or it reads as
                    # a number of duplicated records.
                    h(.("{n} duplicate values detected across the {k} selected variables combined - expected for categorical variables; only diagnostic for identifier variables"),
                      n = dup_count, k = length(summary_rows))
                } else {
                    h(.("{n} duplicate values detected - expected for categorical variables; only diagnostic for identifier variables"), n = dup_count)
                }
            }
            dup_item <- paste0("<li><strong>", h(.("Duplicates:")), "</strong> ", dup_body, "</li>")
        }

        # Constant variables bullet
        const_item <- ""
        if (length(near_zero_vars) > 0L) {
            const_em <- paste0("<em>", paste(esc(near_zero_vars), collapse = ", "), "</em>")
            const_body <- if (length(near_zero_vars) == 1L) {
                h(.("{n} variable has no variation at all ({vars})"), n = length(near_zero_vars), vars = const_em)
            } else {
                h(.("{n} variables have no variation at all ({vars})"), n = length(near_zero_vars), vars = const_em)
            }
            const_item <- paste0("<li><strong>", h(.("Constant Variables:")), "</strong> ", const_body, "</li>")
        }

        # High cardinality bullet
        hc_item <- ""
        if (length(high_card_vars) > 0L) {
            hc_em <- paste0("<em>", paste(esc(high_card_vars), collapse = ", "), "</em>")
            hc_body <- if (length(high_card_vars) == 1L) {
                h(.("{n} categorical/text variable flagged ({vars})"), n = length(high_card_vars), vars = hc_em)
            } else {
                h(.("{n} categorical/text variables flagged ({vars})"), n = length(high_card_vars), vars = hc_em)
            }
            hc_item <- paste0("<li><strong>", h(.("High Cardinality:")), "</strong> ", hc_body, "</li>")
        }

        # Outliers (>5%) bullet
        out_item <- ""
        if (length(high_outlier_vars) > 0L) {
            out_em <- paste0("<em>", paste(esc(high_outlier_vars), collapse = ", "), "</em>")
            out_body <- if (length(high_outlier_vars) == 1L) {
                h(.("{n} numeric variable exceeds 5% outside Tukey 1.5\u00d7IQR fences ({vars})"),
                  n = length(high_outlier_vars), vars = out_em)
            } else {
                h(.("{n} numeric variables exceed 5% outside Tukey 1.5\u00d7IQR fences ({vars})"),
                  n = length(high_outlier_vars), vars = out_em)
            }
            out_item <- paste0("<li><strong>", h(.("Outliers (>5%):")), "</strong> ", out_body, "</li>")
        }

        # Zero-IQR numeric variables disclosure
        iqr_zero_item <- ""
        if (length(iqr_zero_vars) > 0L) {
            iz_em <- paste0("<em>", paste(esc(iqr_zero_vars), collapse = ", "), "</em>")
            iz_body <- if (length(iqr_zero_vars) == 1L) {
                h(.("{n} numeric variable ({vars}) has IQR = 0 (typical for 0/1 binary indicators or zero-inflated counts); Tukey fences collapse to the single point Q1 (Q1 = Q3), so the outlier rule is not applied to it"),
                  n = length(iqr_zero_vars), vars = iz_em)
            } else {
                h(.("{n} numeric variables ({vars}) have IQR = 0 (typical for 0/1 binary indicators or zero-inflated counts); Tukey fences collapse to the single point Q1 (Q1 = Q3), so the outlier rule is not applied to them"),
                  n = length(iqr_zero_vars), vars = iz_em)
            }
            iqr_zero_item <- paste0("<li><strong>", h(.("Zero-IQR Numeric Variables:")), "</strong> ", iz_body, "</li>")
        }

        # Sample size assessment bullet
        size_prefix <- if (eff_n < n_total) {
            h(.("The data have {n} rows (complete cases: {complete}; minimum non-missing per variable: {minObs})."),
              n = n_total, complete = as.integer(n_complete), minObs = as.integer(min_obs))
        } else if (n_total == 1L) {
            h(.("The data have 1 row."))
        } else {
            h(.("The data have {n} rows."), n = n_total)
        }
        # Each band is one whole sentence, so a translator sees it in full.
        size_band <- if (eff_n < 20) {
            h(.("This is a very small effective sample, and estimates may be unstable."))
        } else if (eff_n < 30) {
            h(.("This is a small effective sample; use caution with complex analyses."))
        } else if (eff_n < 100) {
            h(.("This row count is moderate for basic descriptive comparisons; verify outcome event counts before multivariable modeling."))
        } else {
            h(.("This is a larger row count; statistical power and model feasibility still depend on outcome event counts, predictors, and independent patients."))
        }
        size_caveat <- h(.("The count is of rows: if multiple cores, slides, or visits exist per patient, the effective sample size is the number of independent patients."))
        sample_size_item <- paste0(
            "<li><strong>", h(.("Sample Size:")), "</strong> ",
            size_prefix, " ", size_band, " ", size_caveat, "</li>"
        )

        # Disabled optional checks bullet
        unchecked_item <- if (length(unchecked) > 0L) {
            paste0("<li><strong>", h(.("Checks Not Enabled:")), "</strong> ",
                   esc(paste(unchecked, collapse = "; ")), "</li>")
        } else {
            ""
        }

        summary_html <- paste0(
            "<div style='background-color: rgba(33, 159, 43, 0.1); padding: 20px; border-radius: 8px; border-left: 5px solid #4caf50; color: inherit;'>",
            "<h3 style='color: inherit; margin-top: 0;'>", h(.("Plain-Language Summary")), "</h3>",

            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<p style='font-size: 1.1em; line-height: 1.6;'>", analyzed_sentence, "</p>",

            "<h4 style='color: inherit; margin-top: 15px;'>", h(.("Key Findings:")), "</h4>",
            "<ul style='line-height: 1.8;'>",
            missing_item,
            if (!is.null(mcar)) private$.lip(mcar$finding),
            dup_item,
            const_item,
            hc_item,
            out_item,
            iqr_zero_item,
            sample_size_item,
            unchecked_item,
            "</ul>",
            "</div>",

            # Overall assessment box. Translucent tints plus explicit color: inherit
            # keep text legible in jamovi's dark theme.
            sprintf(
                "<div style='background-color: %s; color: inherit; padding: 15px; border-radius: 5px; border-left: 4px solid %s;'>",
                if (no_flags_raised) "rgba(25, 190, 155, 0.2)" else "rgba(138, 155, 172, 0.06)",
                if (no_flags_raised) "#00695c" else "#8a9bac"
            ),
            "<p style='margin: 0; font-weight: bold;'>", h(.("Overall Assessment:")), " ", overall_assessment, "</p>",
            "</div>",

            "<p style='margin-top: 15px; font-size: 0.9em; color: inherit; opacity: 0.75;'>",
            "<em>", h(.("This summary is written in plain language for clinical documentation. Copy this text for inclusion in study reports, quality control logs, or data management plans.")), "</em>",
            "</p>",

            "</div>"
        )

        self$results$summary$setContent(summary_html)
    },

    .generateRecommendations = function(summary_rows, n_total, high_missing_vars, near_zero_vars,
                                        duplicate_rows, high_card_vars = character(0),
                                        high_outlier_vars = character(0), na_dup_rows = 0L,
                                        n_complete = n_total, mcar = NULL) {
        h <- private$.h
        li <- private$.li
        lip <- private$.lip
        esc <- htmltools::htmlEscape

        recs_html <- paste0(
            "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 20px; border-radius: 8px; color: inherit;'>",
            "<h3 style='color: inherit; margin-top: 0;'>", h(.("Recommended Actions")), "</h3>",

            "<p style='font-size: 1.05em; margin-bottom: 20px;'>",
            h(.("Based on the quality assessment, here are specific actions to improve your data before analysis:")),
            "</p>"
        )

        has_recommendations <- FALSE
        if (!is.null(mcar)) {
            has_recommendations <- isTRUE(mcar$rejected)
            recs_html <- paste0(recs_html, "<p>", h(mcar$finding),
                                if (has_recommendations) paste0(" ", h(mcar$advice)), "</p>")
        }

        # Entirely unobserved fields have no data from which to estimate an
        # imputation model. Separate them before offering any such guidance.
        empty_vars <- unlist(lapply(summary_rows, function(r) if (r$n > 0 && r$missing == r$n) r$variable))
        if (length(empty_vars) > 0L) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<p>", h(.("No observed values at all (cannot be imputed; exclude from the analysis): {vars}"),
                          vars = esc(paste(empty_vars, collapse = ", "))), ". ",
                h(.("Check the source records, import settings and reasons for noncollection before reselecting these fields.")), "</p>")
            high_missing_vars <- setdiff(high_missing_vars, empty_vars)
        }

        # High missingness recommendations
        if (length(high_missing_vars) > 0L) {
            has_recommendations <- TRUE
            pct_incomplete <- ceiling((n_total - as.integer(n_complete)) / n_total * 100)  # n_total > 0: empty data is rejected
            m_rec <- max(51L, as.integer(pct_incomplete))
            mice_code <- paste0("<code>mice::mice(data, m=", m_rec, ")</code>")
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", h(.("High Missingness (>50%)")), "</h4>",
                "<p><strong>", h(.("Variables affected:")), "</strong> ", paste(esc(high_missing_vars), collapse = ", "), "</p>",
                "<p><strong>", h(.("Actions:")), "</strong></p>",
                "<ol style='line-height: 1.8;'>",
                li(.("Investigate root cause:"), .("Why is data missing? (not collected, measurement failure, data entry error)")),
                li(.("Consider exclusion:"), .("Variables with >50% missing often provide limited information")),
                if (length(empty_vars) == 0L) paste0(
                "<li><strong>", h(.("If retaining, assess whether imputation is justified:")), "</strong>",
                "<ul>",
                "<li>", h(.("Multiple imputation (mice package): {code} (uses variable-type-appropriate defaults such as pmm for numeric, logreg/polyreg for unordered factors, and polr for ordered factors; White, Royston & Wood 2011 recommend setting m at least equal to the percentage of incomplete cases, here ~{pct}%)"),
                          code = mice_code, pct = m_rec), "</li>",
                lip(.("Review Little's MCAR test when available, but do not infer MAR solely from this test")),
                lip(.("Report imputation method and sensitivity analysis in your manuscript")),
                "</ul></li>",
                li(.("Alternative:"), .("Restrict to complete cases but report potential selection bias"))
                ) else lip(.("Reassess completeness after resolving the entirely unobserved fields.")),
                "</ol>",
                "<p>", h(.("Listwise deletion (complete-case analysis) with >50% missing can severely bias results. Consult a statistician if you're uncertain about the best approach.")), "</p>",
                "</div>"
            )
        }

        # Moderate missingness: above the user's flag threshold, up to 50%.
        threshold <- private$.validatedThreshold()
        moderate_missing_vars <- vapply(summary_rows, function(r) {
            if (private$.missingAbove(r, threshold) && !private$.missingAbove(r, 50)) {
                r$variable
            } else {
                NA_character_
            }
        }, character(1))
        moderate_missing_vars <- moderate_missing_vars[!is.na(moderate_missing_vars)]

        if (length(moderate_missing_vars) > 0L) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>",
                h(.("Moderate Missingness ({threshold}-50%)"), threshold = threshold), "</h4>",
                "<p><strong>",
                h(.("Variables affected (>{threshold}% to \u226450% missing):"), threshold = threshold),
                "</strong> ", paste(esc(moderate_missing_vars), collapse = ", "), "</p>",
                "<p><strong>", h(.("Recommended approach:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                li(.("Preferred:"), .("Multiple imputation with sensitivity analysis")),
                li(.("Complete-case analysis:"), .("Consider only when MCAR is substantively plausible; a non-significant Little's test does not prove MCAR")),
                li(.("Report:"), .("Compare baseline characteristics between complete vs. incomplete cases")),
                li(.("Document:"), .("State missingness mechanism and handling method in Methods section")),
                "</ul>",
                "</div>"
            )
        }

        # Duplicate recommendations (row-level duplicates are a flag; value-level
        # repetition is styled as a neutral informational note so it never clashes
        # with the all-clear card below).
        dup_count <- if (!is.null(duplicate_rows) && !is.na(duplicate_rows)) as.integer(duplicate_rows) else 0L
        if (dup_count > 0L) {
            row_level_dupes <- isTRUE(self$options$row_level_duplicates)
            if (row_level_dupes) {
                has_recommendations <- TRUE
                dup_head <- if (dup_count == 1L) {
                    h(.("{n} Duplicate Row Detected"), n = dup_count)
                } else {
                    h(.("{n} Duplicate Rows Detected"), n = dup_count)
                }
                na_dup_li <- if (na_dup_rows > 0L) {
                    paste0("<li><strong>", h(.("Check missing-value matches:")), "</strong> ",
                           h(.("Duplicate rows that contain NA values: {naDups} of {dups}; do not run {code} blindly or distinct patients with unmeasured fields will be dropped"),
                             naDups = na_dup_rows, dups = dup_count, code = "<code>dplyr::distinct()</code>"),
                           "</li>")
                } else {
                    ""
                }
                recs_html <- paste0(recs_html,
                    "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                    "<h4 style='color: inherit; margin-top: 0;'>", dup_head, "</h4>",
                    "<p><strong>", h(.("Actions:")), "</strong></p>",
                    "<ol style='line-height: 1.8;'>",
                    li(.("Verify the study key and unit of observation:"), .("Check which patient, visit, specimen or lesion each row represents against source records.")),
                    na_dup_li,
                    lip(.("Retain separate observations for the same patient. Matching selected values alone do not establish a duplicate.")),
                    lip(.("Reconcile only confirmed duplicate entries for the same observation according to the study protocol. Document any changes.")),
                    "</ol>",
                    "</div>"
                )
            } else {
                val_head <- if (dup_count == 1L) {
                    h(.("Value-Level Repetition Context ({n} repeated value)"), n = dup_count)
                } else {
                    h(.("Value-Level Repetition Context ({n} repeated values)"), n = dup_count)
                }
                recs_html <- paste0(recs_html,
                    "<div style='background-color: rgba(33, 152, 239, 0.10); color: inherit; padding: 15px; border-left: 4px solid #1976d2; border-radius: 5px; margin-bottom: 15px;'>",
                    "<h4 style='color: inherit; margin-top: 0;'>", val_head, "</h4>",
                    "<p><strong>", h(.("Interpretation (informational - not a quality flag by itself):")), "</strong></p>",
                    "<ul style='line-height: 1.8;'>",
                    li(.("For categorical variables:"), .("High repetition is expected (e.g., many patients sharing 'Male' or 'Stage II')")),
                    li(.("For continuous variables:"), .("Check whether repeated values reflect normal rounding or sensor/entry artifacts")),
                    li(.("For ID variables:"), .("Verify the study key and unit of observation. Repeated identifiers can represent different visits, specimens or lesions.")),
                    "</ul>",
                    "</div>"
                )
            }
        }

        # High cardinality recommendations (categorical/text variables)
        if (length(high_card_vars) > 0L) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", h(.("High-Cardinality Categorical/Text Variables")), "</h4>",
                "<p><strong>", h(.("Variables affected:")), "</strong> ", paste(esc(high_card_vars), collapse = ", "), "</p>",
                "<p><strong>", h(.("Actions:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                li(.("Identifier or free-text fields:"), .("Exclude patient/specimen IDs and unstructured notes from statistical models")),
                li(.("Sparse categories:"), .("Collapse rare levels before regression or cross-tabulation to avoid quasi-separation and excessive degrees of freedom")),
                li(.("Check spelling/formatting:"), .("High cardinality can stem from inconsistent capitalization or trailing spaces")),
                "</ul>",
                "</div>"
            )
        }

        # Severe outlier (>5%) recommendations
        if (length(high_outlier_vars) > 0L) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", h(.("Elevated Outlier Proportion (>5% Outside Tukey 1.5\u00d7IQR Fences)")), "</h4>",
                "<p><strong>", h(.("Variables affected:")), "</strong> ", paste(esc(high_outlier_vars), collapse = ", "), "</p>",
                "<p><strong>", h(.("Actions:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                li(.("Check for missing-value sentinels:"), .("Verify whether extreme values (e.g. 999, -99) represent uncoded missing data or unit-entry errors")),
                li(.("Assess distribution shape:"), .("Skewed clinical biomarkers (e.g. PSA, CRP, length of stay) naturally exceed 5% outside symmetric IQR fences without being errors")),
                li(.("Do not delete automatically:"), .("Verify against source records and run sensitivity analyses or use robust/rank-based methods")),
                "</ul>",
                "</div>"
            )
        }

        # Constant (zero-variance) recommendations
        if (length(near_zero_vars) > 0L) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", h(.("Constant (Zero-Variance) Variables")), "</h4>",
                "<p><strong>", h(.("Variables affected:")), "</strong> ", paste(esc(near_zero_vars), collapse = ", "), "</p>",
                "<p><strong>", h(.("Actions:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                li(.("Exclude from models:"), .("Variables with no variation cannot predict outcomes")),
                li(.("Investigate:"), .("Is lack of variation a data quality issue or a true population characteristic?")),
                li(.("Consider:"), .("May still be useful for descriptive statistics or subgroup identification")),
                "<li><strong>", h(.("Wider screen:")), "</strong> ",
                # library-audit 2026-09-16 ClinicoPathDescriptives [LOW] DONE: the emphasised word stays in its sentence
                .fmt(.("This flag catches only variables with <em>no</em> variation. For the broader near-zero-variance case (very low but non-zero variation, which can destabilize models just as badly), use {code}"),
                  code = "<code>caret::nearZeroVar()</code>"), "</li>",
                "</ul>",
                "</div>"
            )
        }

        # Small sample / effective sample size recommendations
        obs_counts <- vapply(summary_rows, function(r) as.integer(r$n - r$missing), integer(1))
        min_obs <- if (length(obs_counts) > 0L) min(obs_counts) else n_total
        eff_n <- min(n_total, min_obs, as.integer(n_complete))

        if (n_total < 20) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", h(.("Very Small Sample Size (n={n})"), n = n_total), "</h4>",
                "<p><strong>", h(.("Critical limitations:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                li(.("Statistical power:"), .("Severely underpowered for most analyses")),
                li(.("Model stability:"), .("Regression models may not converge or produce unreliable estimates")),
                li(.("Generalizability:"), .("Results may not generalize beyond this specific sample")),
                "</ul>",
                "<p><strong>", h(.("Recommended actions:")), "</strong></p>",
                "<ol style='line-height: 1.8;'>",
                li(.("Primary recommendation:"), .("Increase sample size if possible, guided by a formal sample-size calculation for the planned analysis or prediction model (Riley et al. 2020) rather than an arbitrary minimum row count")),
                "<li><strong>", h(.("If sample size fixed:")), "</strong>",
                "<ul>",
                lip(.("Limit to descriptive statistics only")),
                lip(.("Use exact tests instead of asymptotic (e.g., Fisher's exact vs. chi-square)")),
                lip(.("Avoid multivariable regression (the historical 10 events-per-variable heuristic of Peduzzi et al. 1996 is only an informal lower bound; follow Riley et al. 2020 for formal sample-size criteria)")),
                lip(.("Consider case series or qualitative analysis instead")),
                "</ul></li>",
                li(.("Reporting:"), .("Clearly state sample size limitation in Discussion section")),
                "</ol>",
                "</div>"
            )
        } else if (eff_n < 20) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>",
                h(.("Very Small Effective Sample Size (n={n} rows; {eff} effective)"), n = n_total, eff = eff_n), "</h4>",
                "<p>",
                h(.("Although the dataset has {n} rows, missing values reduce complete cases to {complete} (minimum non-missing per variable: {minObs}). Any multivariable or complete-case analysis will run on fewer than 20 observations."),
                  n = n_total, complete = as.integer(n_complete), minObs = as.integer(min_obs)),
                "</p>",
                "<p><strong>", h(.("Recommended actions:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                if (length(empty_vars) == 0L)
                    li(.("Address cumulative missingness:"), .("Consider multiple imputation or narrowing the variable set rather than relying on listwise deletion")),
                li(.("Avoid complex models on complete cases:"), .("With fewer than 20 complete cases, multivariable regression estimates are unreliable; follow formal sample-size criteria (Riley et al. 2020)")),
                li(.("Prefer exact descriptive methods:"), .("Use exact tests and report both total N and complete-case N transparently")),
                "</ul>",
                "</div>"
            )
        } else if (n_total < 30) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", h(.("Small Sample Size (n={n})"), n = n_total), "</h4>",
                "<p><strong>", h(.("Recommendations:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                li(.("Prefer exact tests:"), .("Use exact methods when possible (Fisher's exact, permutation tests)")),
                li(.("Limit model complexity:"), .("Base predictor count on outcome events and formal sample-size criteria (Riley et al. 2020), not total row count N; binary or survival studies with few events may not support multivariable regression at all")),
                li(.("Account for clustering:"), .("If multiple specimens, cores, or visits exist per patient, effective sample size is the number of independent patients")),
                li(.("Use cross-validation:"), .("LOOCV (leave-one-out) or bootstrap optimism correction instead of a single train/test split")),
                li(.("Report uncertainty:"), .("Always include confidence intervals, not just p-values")),
                li(.("Consider pilot study:"), .("Frame results as preliminary findings requiring validation")),
                "</ul>",
                "</div>"
            )
        } else if (eff_n < 30) {
            has_recommendations <- TRUE
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>",
                h(.("Small Effective Sample Size (n={n} rows; {eff} effective)"), n = n_total, eff = eff_n), "</h4>",
                "<p>",
                h(.("Missing values across selected variables reduce complete cases to {complete} out of {n} rows (minimum non-missing per variable: {minObs})."),
                  complete = as.integer(n_complete), n = n_total, minObs = as.integer(min_obs)),
                "</p>",
                "<p><strong>", h(.("Recommendations:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                li(.("Recover information where valid:"), .("Consider multiple imputation with sensitivity analysis instead of listwise deletion")),
                li(.("Use caution with complex models:"), .("Limit predictor count using formal sample-size criteria (Riley et al. 2020) and report confidence intervals alongside exact or cross-validated estimates")),
                "</ul>",
                "</div>"
            )
        }

        # If no issues detected by enabled checks
        if (!has_recommendations) {
            unchecked <- character(0)
            if (!isTRUE(self$options$check_missing))
                unchecked <- c(unchecked, .("Missing value analysis (including Little's MCAR test)"))
            if (!isTRUE(self$options$check_duplicates)) {
                unchecked <- c(unchecked, .("Duplicate detection (row-level and value-level)"))
            } else if (!isTRUE(self$options$row_level_duplicates)) {
                unchecked <- c(unchecked, .("Row-level duplicate detection"))
            }
            unchecked_html <- if (length(unchecked) > 0L) {
                paste0(
                    "<p style='line-height: 1.6; margin-top: 8px;'>",
                    "<strong>", h(.("Checks not enabled:")), "</strong> ",
                    h(.("{checks}. Enable these options in Analysis Options before concluding the dataset is free of duplicate records or non-random missingness."),
                      checks = esc(paste(unchecked, collapse = "; "))),
                    "</p>"
                )
            } else {
                ""
            }
            recs_html <- paste0(recs_html,
                "<div style='background-color: rgba(33, 192, 159, 0.21); padding: 15px; border-radius: 5px; color: inherit;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", h(.("No Critical Issues Detected")), "</h4>",
                "<p style='line-height: 1.8;'>",
                h(.("No issues were flagged by the checks that were run. However, always:")),
                "</p>",
                "<ul style='line-height: 1.8;'>",
                lip(.("Check assumptions specific to your planned analysis (normality, homoscedasticity, etc.)")),
                lip(.("Visualize distributions and relationships before modeling")),
                lip(.("Screen for outliers that may influence results")),
                lip(.("Document any data transformations or exclusions in your analysis plan")),
                "</ul>",
                unchecked_html,
                "</div>"
            )
        }

        recs_html <- paste0(recs_html,
            "<p style='margin-top: 20px; font-size: 0.9em; color: inherit; opacity: 0.75;'>",
            "<em>", h(.("These recommendations are based on general statistical best practices. Consult with a biostatistician for guidance specific to your research question and study design.")), "</em>",
            "</p>",
            "</div>"
        )

        self$results$recommendations$setContent(recs_html)
    },

    .generateExplanations = function() {
        h <- private$.h
        li <- private$.li
        lip <- private$.lip

        visual_section <- if (self$options$plot_data_overview || self$options$plot_missing_patterns || self$options$plot_data_types) {
            paste0(
                "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", h(.("Visual Data Exploration (visdat)")), "</h4>",

                "<p><strong>", h(.("Package background:")), "</strong> ",
                h(.("visdat provides visual exploratory data analysis for whole data frames (Tierney, 2017, Journal of Open Source Software, 2(16):355; doi:10.21105/joss.00355).")), "</p>",

                "<p><strong>", h(.("Plot interpretations:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                if (self$options$plot_data_overview) {
                    li(.("Data Overview (vis_dat):"), .("Shows data types and missing patterns in matrix format. Each row = observation, each column = variable. Colors indicate data type. Gray = missing."))
                } else {
                    ""
                },
                if (self$options$plot_missing_patterns) {
                    li(.("Missing Patterns (vis_miss):"), .("Shows where values are missing in the dataset's current row order, with variables sorted by missingness; the subtitle quotes the flag threshold used in the report. Useful for spotting co-missingness across columns or block gaps (e.g., after a protocol change), though random-looking scatter in unsorted row order does not prove MCAR (sort by key predictors or inspect Little's test and subgroup tables to evaluate MAR/MNAR)."))
                } else {
                    ""
                },
                if (self$options$plot_data_types) {
                    paste0("<li><strong>", h(.("Data Types (vis_guess):")), "</strong> ",
                           h(.("Uses {code} on each individual cell to infer scalar value types (such as integer, double, logical, date/datetime, or character; it does not predict R factors). Useful for spotting numeric or date columns accidentally imported as text, or mixed value formats within a column."),
                             code = "<code>readr::guess_parser()</code>"), " ",
                           h(.("How to read the Data Types plot: each cell is classified from its printed text, so in a column coded F/M or T/F the F and T cells are shown as logical, and decimal values that happen to be whole numbers are shown as integer. Stripes of this kind within one column are expected and do not indicate corrupted data.")), "</li>")
                } else {
                    ""
                },
                "</ul>",

                "<p><strong>", h(.("Clinical applications:")), "</strong></p>",
                "<ul style='line-height: 1.8;'>",
                lip(.("Quickly spot data collection issues (e.g., missing Stage for all patients after certain date)")),
                lip(.("Identify variables that should be recoded (e.g., '999' used as missing indicator)")),
                lip(.("Verify data types match intended analysis (factors for categorical, numeric for continuous)")),
                "</ul>",
                "</div>"
            )
        } else {
            ""
        }

        expl_html <- paste0(
            "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; border-left: 5px solid #1976d2; color: inherit;'>",
            "<h3 style='color: inherit; margin-top: 0;'>", h(.("Understanding Quality Metrics")), "</h3>",

            "<p style='font-size: 1.05em; margin-bottom: 20px;'>",
            h(.("This guide explains the quality metrics used in this analysis and how to interpret them.")),
            "</p>",

            # Missing Data section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: inherit; margin-top: 0;'>", h(.("Missing Data Analysis")), "</h4>",

            "<p><strong>", h(.("What it measures:")), "</strong> ", h(.("Percentage of observations with missing values for each variable.")), "</p>",

            "<p><strong>", h(.("Heuristic conventions (context-dependent; even <5% missingness can bias results under MNAR or in rare subgroups):")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            li(.("<5% missing:"), .("Generally low - still check mechanism and rare subgroups")),
            li(.("5% to \u226410% missing:"), .("Mild - document and address appropriately")),
            li(.(">10% to \u226420% missing:"), .("Moderate concern - consider multiple imputation")),
            li(.(">20% to \u226450% missing:"), .("Serious concern - complete-case results may be biased")),
            li(.(">50% missing:"), .("Critical - consider excluding variable or using sensitivity analyses")),
            "</ul>",

            "<p><strong>", h(.("Little's MCAR Test (Little, 1988):")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            li(.("What it tests:"), .("Whether missing data are consistent with Missing Completely at Random (MCAR) vs. systematic missingness (MAR/MNAR)")),
            "<li><strong>", h(.("Scope:")), "</strong> ",
            # library-audit 2026-09-16 ClinicoPathDescriptives [LOW] DONE: the emphasised word stays in its sentence
            .("Computed on the selected varying <em>numeric</em> variables only (all-missing and constant numeric columns are excluded); missingness in factor, text, logical, and date variables is reported in the table above but is not part of the test"), "</li>",
            "<li><strong>", h(.("Assumptions & implementation:")), "</strong> ",
            h(.("Assumes multivariate normality within each missing-data pattern and has low power when patterns contain few cases. {code} uses the MLE covariance (denominator n), so test statistics differ by factor n/(n-1) from SPSS MVA in small samples"),
              code = "<code>naniar::mcar_test()</code>"), "</li>",
            "<li><strong>", h(.("Interpretation:")), "</strong>",
            "<ul>",
            lip(.("p \u2265 0.05: The test does not reject MCAR; it does not prove MCAR")),
            lip(.("p < 0.05: The data provide evidence against MCAR; use caution with complete-case analysis")),
            "</ul></li>",
            li(.("Clinical relevance:"), .("Even when MCAR is plausible, deleting cases reduces power and should be reported")),
            "</ul>",
            "</div>",

            # Duplicate Detection section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: inherit; margin-top: 0;'>", h(.("Duplicate Detection")), "</h4>",

            "<p><strong>", h(.("Two types checked:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            li(.("Duplicate rows:"), .("Identical combinations across all selected variables (may indicate data entry errors or repeated measurements)")),
            li(.("Duplicate values:"), .("Repeated values within each variable (normal for categorical data, unusual for IDs)")),
            "</ul>",

            "<p><strong>", h(.("When duplicates are concerning:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            lip(.("Patient ID variables should have ~0% duplicates")),
            lip(.("Exact matches across many variables may indicate copy-paste errors")),
            lip(.("Unexpected patterns (e.g., same tumor size for multiple patients)")),
            "</ul>",

            "<p><strong>", h(.("When duplicates are normal:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            lip(.("Categorical variables (Gender, Stage, etc.) expected to have many duplicates")),
            lip(.("Rounded measurements (e.g., age in years)")),
            lip(.("Binary outcomes (yes/no, positive/negative)")),
            "</ul>",
            "</div>",

            # Constant / zero-variance section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: inherit; margin-top: 0;'>", h(.("Constant (Zero-Variance) Variables")), "</h4>",

            "<p><strong>", h(.("What it means:")), "</strong> ",
            h(.("Every non-missing observation of the variable has the same value (standard deviation is zero when 2 or more values are observed, or undefined/NA when only 1 value is observed).")), "</p>",

            "<p><strong>", h(.("What this check does not cover:")), "</strong> ",
            h(.("variables with very low but non-zero variation (\"near-zero variance\"). Those can destabilize a model just as badly but are not flagged here, because any absolute cut-off on the standard deviation depends on the measurement scale - the same quantity in meters and millimeters differs by a factor of 1000. Use caret::nearZeroVar(), which screens on the frequency ratio and percent-unique instead, if you need that wider check.")), "</p>",

            "<p><strong>", h(.("Why it matters:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            lip(.("Cannot predict outcomes if predictor doesn't vary")),
            lip(.("May cause numerical instability in regression models")),
            lip(.("Often indicates all patients have same value (e.g., all 'Stage IV')")),
            "</ul>",

            "<p><strong>", h(.("Actions:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            li(.("For analysis:"), .("Exclude from regression models")),
            li(.("For reporting:"), .("State as constant in descriptive statistics")),
            li(.("For study design:"), .("May indicate homogeneous sample (affects generalizability)")),
            "</ul>",
            "</div>",

            # High Cardinality section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: inherit; margin-top: 0;'>", h(.("High Cardinality")), "</h4>",

            "<p><strong>", h(.("Definition:")), "</strong> ",
            h(.("Variable has >50 unique non-missing values and these represent >50% of non-missing observations. This flag is applied to categorical (factor) and text (character) variables only - many distinct values are expected and normal for continuous numeric measurements and dates, so numeric, date/time, and logical variables are deliberately never flagged and the High card column reads \"No\" for all of them.")), "</p>",

            "<p><strong>", h(.("Examples that are flagged:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            lip(.("Patient ID stored as text (each patient unique) - very high cardinality")),
            lip(.("Free-text fields such as a diagnosis comment or specimen description")),
            lip(.("A site or surgeon code with almost as many levels as patients")),
            "</ul>",

            "<p><strong>", h(.("Implications:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            li(.("For categorical variables:"), .("May need to collapse categories (e.g., group age into bands)")),
            li(.("For continuous variables:"), .("Normal and expected - a tumor size in mm or an age in years has many distinct values by construction, which is why the flag is not raised for them")),
            li(.("For factors in regression:"), .("High cardinality increases parameters and reduces power")),
            "</ul>",
            "</div>",

            # Outliers section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: inherit; margin-top: 0;'>", h(.("Outlier Detection (IQR Method)")), "</h4>",

            "<p><strong>", h(.("Method used:")), "</strong> ",
            h(.("Tukey's IQR (Interquartile Range) rule (Tukey, 1977), computed with Hyndman-Fan type-7 quartiles ({code}, which can differ from boxplot hinges in small samples)"),
              code = "<code>stats::quantile(..., type = 7)</code>"), "</p>",

            "<p><strong>", h(.("Formula:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            lip(.("Lower bound = Q1 - 1.5 \u00d7 IQR")),
            lip(.("Upper bound = Q3 + 1.5 \u00d7 IQR")),
            lip(.("Values strictly outside these bounds are flagged as outliers")),
            "</ul>",

            "<p><strong>", h(.("Heuristic interpretation:")), "</strong> ",
            .("judge the <em>proportion</em> (%Outliers column), not the raw count. Under this rule, the asymptotic (large-sample) outside rate for a normal distribution is 0.698%, but in finite normal samples the expected outside rate is higher (roughly 2% at n=30 and 3.5% at n=11; Hoaglin, Iglewicz & Tukey, 1986). Thus about 7 flagged values in n=1000 is expected for a clean normal variable, whereas 1 flagged value in n=15 (6.7%) occurs frequently by chance alone; therefore the summary >5% warning requires at least 2 flagged values and a non-zero IQR."), "</p>",
            "<ul style='line-height: 1.8;'>",
            li(.("\u22641%:"), .("typical for a large approximately normal distribution")),
            li(.(">1% to \u22645%:"), .("common in small normal samples or mild skew / heavier tails")),
            li(.(">5% (with \u22652 flagged values and IQR > 0):"), .("suggests marked skew, a mixture of subpopulations, or a coding problem (e.g. 999 entered as a missing indicator)")),
            li(.("Zero IQR (IQR = 0):"), .("the first and third quartiles coincide and both fences equal that value, so every differing observation would be flagged. The rule is not applied to these variables and their cells are blank.")),
            li(.("Blank cell (NA in R):"), .("the variable is non-numeric, has 10 or fewer non-missing values, or has IQR = 0, so the rule was not applied to it")),
            "</ul>",

            "<p><strong>", h(.("Actions:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            li(.("Don't automatically delete outliers:"), .("they may represent true biological variation")),
            lip(.("Verify against source data for transcription errors")),
            lip(.("Consider robust statistical methods (median-based, trimmed means)")),
            lip(.("Run sensitivity analysis with/without outliers")),
            "</ul>",
            "</div>",

            # Sample Size section
            "<div style='background-color: rgba(127, 127, 127, 0.08); color: inherit; padding: 15px; border-radius: 5px; margin-bottom: 15px;'>",
            "<h4 style='color: inherit; margin-top: 0;'>", h(.("Sample Size Guidelines")), "</h4>",

            "<p><strong>", h(.("Heuristic conventions (assuming independent patients; repeated slides, cores, blocks, or visits reduce effective sample size):")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            li(.("n < 20 (Very small):"), .("Descriptive only; avoid complex inference")),
            li(.("n = 20\u201329 (Small):"), .("Simple comparisons; prefer exact tests")),
            li(.("n = 30\u201399 (Adequate for basic):"), .("Basic analyses acceptable; check event counts before multivariable modeling")),
            li(.("n = 100\u2013499 (Larger series):"), .("Multivariable regression may be feasible depending on outcome events and predictors")),
            li(.("n \u2265 500 (Large series):"), .("Complex models may be feasible if event counts and predictor complexity satisfy formal sample-size criteria")),
            "</ul>",

            "<p style='margin-top: 15px;'><strong>", h(.("Events per variable (EPV) and modern sample-size criteria:")), "</strong></p>",
            "<ul style='line-height: 1.8;'>",
            li(.("Historical rule of thumb:"), .("10 events per predictor variable (Peduzzi et al., 1996) is an informal lower heuristic, not a guarantee of model stability")),
            li(.("Recommended standard:"), .("Use formal sample-size calculations based on outcome prevalence, candidate parameters, and expected performance (Riley et al., 2020, BMJ)")),
            li(.("Survival and binary outcomes:"), .("Effective information depends on the number of events (or smaller outcome group), not total row count N")),
            "</ul>",
            "</div>",

            visual_section,

            # Footer
            "<p style='margin-top: 20px; font-size: 0.9em; color: inherit; opacity: 0.75;'>",
            "<em>", h(.("These explanations provide general guidance for clinical researchers. For detailed statistical consultation, work with a biostatistician familiar with your research domain.")), "</em>",
            "</p>",

            "</div>"
        )

        self$results$explanations$setContent(expl_html)
    }

    )
)
