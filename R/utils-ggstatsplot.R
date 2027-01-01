# ============================================================================
# ggstatsplot UTILITY FUNCTIONS
# ============================================================================
# Shared helpers for the analyses that wrap ggstatsplot / statsExpressions.

#' Run an expression with base R's `as.character()` restored for formulas
#'
#' This is not defensive programming, it is a live session-wide bug.
#'
#' Any package loaded in the session can register an `as.character.formula` S3
#' method, and `formula.tools` does exactly that - returning ONE deparsed string
#' where base R returns three elements:
#'
#' ```
#' as.character(v ~ g)   # base:          c("~", "v", "g")   length 3
#' as.character(v ~ g)   # formula.tools: "v ~ g"            length 1
#' ```
#'
#' In this umbrella repo `formula.tools` arrives via `logistf` (an Import, used by
#' the odds-ratio and Firth regression analyses). The generated jjstatsplot module
#' ships neither, but the shield stays: the method is registered session-wide by
#' whoever loads it, so a user with `formula.tools` (or any package depending on
#' it) attached breaks these plots just the same.
#'
#' `stats::oneway.test()` does `dp <- as.character(formula)` and rejects
#' anything of length != 3 with "a two-sided formula is required". So once that
#' method is registered, Welch's ANOVA is broken for the whole R session, not just
#' inside this package.
#'
#' The damage is silent. `ggstatsplot` swallows the failure and hands back a plot
#' whose `subtitle` is NULL, so a user who ticks "Statistical results in plot"
#' gets a figure with no statistics on it and nothing saying why. Measured on
#' three groups of 40 with ClinicoPath loaded:
#'
#' | call                              | subtitle |
#' |-----------------------------------|----------|
#' | `ggbetweenstats()`, 3 groups      | NULL     |
#' | `ggbetweenstats()`, 2 groups      | present  |
#' | `ggwithinstats()`, 3 measurements | present  |
#'
#' Only the 3-or-more-group BETWEEN-subjects parametric path routes through
#' `oneway.test`; the two-group `t.test` path and the repeated-measures path
#' (which goes through afex) are unharmed.
#'
#' The S3 methods table is an ordinary unlocked environment, so the fix is to
#' swap the method for the duration of the call and put it back on exit. Wrap
#' every `ggbetweenstats()`, `grouped_ggbetweenstats()` and
#' `statsExpressions::oneway_anova()` call in an analysis with this.
#'
#' Usage: wrap the call, e.g.
#' `withBaseFormulaChar(ggstatsplot::ggbetweenstats(data, x = g, y = v))`.
#'
#' Internal and unexported on purpose: no NAMESPACE entry and no .Rd file, so it
#' needs neither `jmvtools::prepare()` nor `devtools::document()` to take effect.
#'
#' @param expr Expression to evaluate. Lazily evaluated inside the shield.
#' @return The value of `expr`.
#' @noRd
#' @keywords internal
withBaseFormulaChar <- function(expr) {
    tbl <- tryCatch(get(".__S3MethodsTable__.", envir = asNamespace("base")),
                    error = function(e) NULL)

    # Only intervene when the offending method is actually registered, and only
    # when the binding can be written back. Never leave the table modified.
    shield <- !is.null(tbl) &&
        exists("as.character.formula", envir = tbl, inherits = FALSE) &&
        !environmentIsLocked(tbl) &&
        !isTRUE(tryCatch(bindingIsLocked("as.character.formula", tbl),
                         error = function(e) TRUE))

    if (shield) {
        old <- get("as.character.formula", envir = tbl, inherits = FALSE)
        if (!isTRUE(attr(old, "jj_base_formula_shim"))) {
            shim_fn <- function(x, ...) as.character(unclass(x))
            attr(shim_fn, "jj_base_formula_shim") <- TRUE
            assign("as.character.formula", shim_fn, envir = tbl)
            # add = TRUE so this still runs if `expr` itself registers an on.exit,
            # and it runs on the error path as well as the happy one.
            on.exit(assign("as.character.formula", old, envir = tbl), add = TRUE)
        }
    }

    force(expr)
}

#' Does a ggstatsplot / statsExpressions result change with the random seed?
#'
#' Measured on statsExpressions 2.1.1 by computing each test under two seeds:
#' parametric results never change; robust ones do (bootstrap intervals for
#' between/within/one-sample tests and Winsorized correlations); Bayesian ones
#' do for one-, two- and multi-sample tests, correlations and contingency tables
#' (posterior / MCMC draws); nonparametric ones do for three or more groups in
#' between-subjects (bootstrap interval of epsilon-squared) and within-subjects
#' (bootstrap interval of Kendall's W).
#'
#' @param type `typestatistics`: "parametric", "nonparametric", "robust" or "bayes".
#' @param design "between", "within", "one_sample", "correlation" or "contingency".
#' @param k Number of groups or measurements compared.
#' @return TRUE when the reported numbers depend on the seed.
#' @noRd
#' @keywords internal
statsSeedMatters <- function(type, design, k = 2L) {
    switch(design,
        between     = type == "robust" || type == "bayes" || (type == "nonparametric" && k >= 3),
        within      = type == "robust" || type == "bayes" || (type == "nonparametric" && k >= 3),
        one_sample  = type %in% c("robust", "bayes"),
        correlation = type %in% c("robust", "bayes"),
        contingency = type == "bayes",
        FALSE)
}

#' Correct the robust repeated-measures effect size for three or more conditions
#'
#' statsExpressions 2.1.1 `oneway_anova(paired = TRUE, type = "robust")` hands
#' `WRS2::wmcpAKP()` a tibble. Its `listm()` takes each column as `x[, j]`,
#' which on a tibble stays a one-column tibble, so every condition has length 1
#' and the reported AKP average and its CI are wrong. Measured (n = 60, three
#' conditions, F = 22.3, p = 1.7e-07): shown -0.10 (CI -0.45 to 0.23), correct
#' 0.54 (CI 0.18 to 0.87) from the numeric matrix. This recomputes the effect from
#' the wide numeric matrix (complete subjects, as statsExpressions uses) and
#' rebuilds the expression with statsExpressions' own formatter. The test
#' statistic, df and p-value are untouched. Two conditions are not affected and
#' are returned unchanged. Release review of jjstatsplot 1.1.9, 2026-12-06.
#'
#' @param res One-row result of `statsExpressions::oneway_anova()`.
#' @param data Long data holding `x`, `y` and `subject`.
#' @param x,y,subject Column names: condition, outcome, subject id.
#' @param digits Digits used for the expression, as passed to statsExpressions.
#' @param tr,nboot Trimming and bootstrap draws, statsExpressions' defaults.
#' @return `res` with corrected `estimate`, `conf.low`, `conf.high` and `expression`.
#' @noRd
#' @keywords internal
fixRobustPairedAKP <- function(res, data, x, y, subject, digits = 2L, tr = 0.2, nboot = 100L) {
    m <- tapply(data[[y]], list(data[[subject]], droplevels(as.factor(data[[x]]))),
                function(v) v[1L])
    m <- m[stats::complete.cases(m), , drop = FALSE]
    if (ncol(m) < 3L || nrow(m) < 2L) return(res)
    akp <- tryCatch(
        WRS2::wmcpAKP(unclass(m), tr = tr, nboot = nboot),
        error = function(e) NULL
    )
    if (is.null(akp) || !is.finite(akp[["Effect.Size"]])) return(res)
    res_new <- res
    res_new$estimate  <- unname(akp[["Effect.Size"]])
    res_new$conf.low  <- unname(akp[["ci.low"]])
    res_new$conf.high <- unname(akp[["ci.up"]])
    res_new$expression <- NULL
    tryCatch(
        statsExpressions::add_expression_col(
            data = res_new, paired = TRUE, n = res_new$n.obs[1L], digits = digits,
            digits.df = digits, digits.df.error = digits),
        error = function(e) res
    )
}

#' Two-group robust effect size on a ggbetweenstats figure, with the pooled winsorized SD
#'
#' ggbetweenstats(type = "robust") with two groups shows statsExpressions' AKP d scaled by
#' the FIRST group's winsorized SD (`akp.effect(EQVAR = FALSE)`), so its size changes with
#' the level order. Replaces it, in the subtitle and in the table `extract_stats()` reads,
#' with the pooled-SD AKP (20% trimming, 2000-draw percentile bootstrap CI, seeded), and
#' signs the Yuen t like the effect (first minus second group). The fix jjbetweenstats and
#' jjdotplotstats carry since 1.2.1; statsplot2 drew the old value (module audit 2026-12-21).
#'
#' @param plot A single ggbetweenstats ggplot (one panel).
#' @param x,y Column names of the group and the outcome in `plot$data`.
#' @param seed Seed for the bootstrap CI.
#' @return `plot`, patched when the pooled value could be computed, otherwise unchanged.
#' @noRd
#' @keywords internal
# ggstatsplot >= 1.1.4 keeps statistical data frames in plot$plot_env$stats_output
# rather than directly in plot$plot_env; extract_stats() checks plot_env[[field]]
# first and falls back to plot_env$stats_output[[field]]. Read and write both.
.jjGetPlotStat <- function(plot, field) {
    env <- tryCatch(plot$plot_env, error = function(e) NULL)
    if (!is.environment(env)) return(NULL)
    if (exists(field, envir = env, inherits = FALSE))
        return(get(field, envir = env, inherits = FALSE))
    if (exists("stats_output", envir = env, inherits = FALSE)) {
        so <- get("stats_output", envir = env, inherits = FALSE)
        if (is.list(so) && field %in% names(so)) return(so[[field]])
    }
    NULL
}

.jjSetPlotStat <- function(plot, field, value) {
    env <- tryCatch(plot$plot_env, error = function(e) NULL)
    if (!is.environment(env)) return(invisible(NULL))
    assign(field, value, envir = env)
    if (exists("stats_output", envir = env, inherits = FALSE)) {
        so <- get("stats_output", envir = env, inherits = FALSE)
        if (is.list(so)) {
            so[field] <- list(value)
            assign("stats_output", so, envir = env)
        }
    }
    invisible(value)
}

.jjPooledAKPPlot <- function(plot, x, y, seed = 42L, digits = 2L) {
    sub_df <- .jjGetPlotStat(plot, "subtitle_df")
    if (is.null(sub_df) || nrow(sub_df) != 1L || !"estimate" %in% names(sub_df)) return(plot)
    d <- plot$data
    if (is.null(d) || !all(c(x, y) %in% names(d))) return(plot)
    g <- as.factor(d[[x]])
    v <- d[[y]]
    keep <- !is.na(g) & is.finite(v)
    df <- data.frame(y = v[keep], g = droplevels(g[keep]))
    if (nlevels(df$g) != 2L) return(plot)
    cl <- if (is.finite(sub_df$conf.level[1])) sub_df$conf.level[1] else 0.95
    akp <- tryCatch(
        withr::with_seed(seed, WRS2::akp.effect(y ~ g, data = df, EQVAR = TRUE, tr = 0.2,
                                                nboot = 2000L, alpha = 1 - cl)),
        error = function(e) NULL)
    if (is.null(akp) || !all(is.finite(c(akp$AKPeffect, akp$AKPci)))) return(plot)
    res <- sub_df
    res$estimate[1]  <- akp$AKPeffect
    res$conf.low[1]  <- akp$AKPci[1]
    res$conf.high[1] <- akp$AKPci[2]
    res$statistic[1] <- sign(akp$AKPeffect) * abs(sub_df$statistic[1])
    res$expression <- NULL
    res <- tryCatch(
        statsExpressions::add_expression_col(data = res, paired = FALSE, n = res$n.obs[1],
                                             digits = digits, digits.df = digits),
        error = function(e) NULL)
    if (is.null(res)) return(plot)
    .jjSetPlotStat(plot, "subtitle_df", res)
    plot + ggplot2::labs(subtitle = res$expression[[1]])
}

# Clamp Wilcox & Tian (2011) explanatory measure xi and its bootstrap CI to [0, 1]
# on a single ggplot or patchwork (WRS2::t1way does not clamp bootstrap bounds above 1.0).
.jjClampXiExpr <- function(expr, digits = 2L) {
    if (is.null(expr)) return(NULL)
    ex <- if (is.expression(expr)) expr[[1]] else expr
    if (!is.call(ex) || length(ex) < 6L) return(expr)
    s <- paste(deparse(ex), collapse = " ")
    if (!grepl("widehat(xi)", s, fixed = TRUE)) return(expr)
    fmt <- function(v) formatC(v, format = "f", digits = digits)
    tryCatch({
        est <- suppressWarnings(as.numeric(ex[[4]][[3]]))
        lo  <- suppressWarnings(as.numeric(ex[[5]][[3]][[3]]))
        hi  <- suppressWarnings(as.numeric(ex[[6]][[2]]))
        if (is.finite(est) && (est < 0 || est > 1))
            ex[[4]][[3]] <- fmt(min(max(est, 0), 1))
        if (is.finite(lo) && (lo < 0 || lo > 1))
            ex[[5]][[3]][[3]] <- fmt(min(max(lo, 0), 1))
        if (is.finite(hi) && (hi < 0 || hi > 1))
            ex[[6]][[2]] <- fmt(min(max(hi, 0), 1))
        if (is.expression(expr)) as.expression(ex) else ex
    }, error = function(e) expr)
}

.jjClampXiPanel <- function(plot, digits = 2L) {
    if (is.null(plot) || !inherits(plot, "gg")) return(plot)
    sub_df <- .jjGetPlotStat(plot, "subtitle_df")
    if (is.null(sub_df) || nrow(sub_df) != 1L || !"estimate" %in% names(sub_df)) return(plot)
    expr <- if ("expression" %in% names(sub_df)) sub_df$expression[[1]] else plot$labels$subtitle
    s <- paste(deparse(expr), collapse = " ")
    if (!grepl("widehat(xi)", s, fixed = TRUE)) return(plot)
    if ("estimate" %in% names(sub_df) && is.finite(sub_df$estimate[1]))
        sub_df$estimate[1] <- min(max(sub_df$estimate[1], 0), 1)
    if ("conf.low" %in% names(sub_df) && is.finite(sub_df$conf.low[1]))
        sub_df$conf.low[1] <- min(max(sub_df$conf.low[1], 0), 1)
    if ("conf.high" %in% names(sub_df) && is.finite(sub_df$conf.high[1]))
        sub_df$conf.high[1] <- min(max(sub_df$conf.high[1], 0), 1)
    new_expr <- .jjClampXiExpr(expr, digits = digits)
    if ("expression" %in% names(sub_df)) sub_df$expression[[1]] <- new_expr
    .jjSetPlotStat(plot, "subtitle_df", sub_df)
    plot + ggplot2::labs(subtitle = .jjClampXiExpr(plot$labels$subtitle, digits = digits))
}

.jjClampXiPlot <- function(plot, digits = 2L) {
    if (is.null(plot)) return(plot)
    if (inherits(plot, "patchwork")) {
        for (i in seq_len(length(plot$patches$plots) + 1L))
            plot[[i]] <- .jjClampXiPanel(plot[[i]], digits = digits)
        return(plot)
    }
    .jjClampXiPanel(plot, digits = digits)
}

# Relabel [unadj.] -> ["GH-adj."] on Games-Howell brackets after forwarding
# p.adjust.method = "none" so studentized-range p-values are not double-adjusted.
.jjRelabelGamesHowellPanel <- function(plot) {
    if (is.null(plot) || !inherits(plot, "gg")) return(plot)
    sig_idx <- which(vapply(plot$layers, function(l) inherits(l$geom, "GeomSignif"), logical(1)))
    if (length(sig_idx) == 0L) return(plot)
    idx <- sig_idx[1]
    sp <- plot$layers[[idx]]$stat_params
    if (!is.null(sp$annotations)) {
        sp$annotations <- gsub("italic(p)[unadj.]", 'italic(p)["GH-adj."]',
                               sp$annotations, fixed = TRUE)
        plot$layers[[idx]]$stat_params <- sp
    }
    plot
}

.jjRelabelGamesHowellPlot <- function(plot) {
    if (is.null(plot)) return(plot)
    if (inherits(plot, "patchwork")) {
        for (i in seq_len(length(plot$patches$plots) + 1L))
            plot[[i]] <- .jjRelabelGamesHowellPanel(plot[[i]])
        return(plot)
    }
    .jjRelabelGamesHowellPanel(plot)
}

# Keep ordinary report precision, but retain small signed measurements and
# distinguish values that would otherwise have the same two-decimal label.
.jjMeasurementText <- function(values, unavailable) {
    text <- sprintf("%.2f", values)
    finite <- is.finite(values)
    distinct <- unique(values[finite])
    if (anyDuplicated(sprintf("%.2f", distinct))) {
        for (digits in 4:15) {
            if (!anyDuplicated(signif(distinct, digits))) break
        }
        text[finite] <- vapply(values[finite], function(x)
            base::format(x, digits = digits, trim = TRUE, scientific = abs(x) < 1e-8 && x != 0),
            character(1))
    } else {
        small <- finite & values != 0 & abs(values) < .01
        text[small] <- vapply(values[small], function(x)
            base::format(x, digits = 4, trim = TRUE, scientific = abs(x) < 1e-8),
            character(1))
    }
    text[!finite] <- unavailable
    text
}

# Keep small positive estimates and interval limits distinguishable from zero.
# Extra precision near unity also preserves which side of the null a ratio lies on.
.jjFormatRatio <- function(x, digits = 2L) {
    if (is.finite(x) && x > 0 && round(x, digits) == 0)
        return(base::format(x, digits = 2L, trim = TRUE))
    near_one <- .jjPValueNearCutoff(x, 1, digits)
    if (!is.null(near_one)) return(near_one)
    formatC(x, format = "f", digits = digits)
}

#' Fisher's exact test for a sparse 2x2 table, as a ggstatsplot-style subtitle and result row
#'
#' ggbarstats has no exact test, so on a 2x2 table with an expected count below 5 its
#' subtitle shows a Pearson chi-squared that is not valid there. Returns NULL when the
#' table is not 2x2 or no expected count is below 5. The row carries no statistic, only
#' the p-value and the odds ratio with its CI (omitted when a zero cell makes it 0 or Inf).
#' The one implementation behind jjbarstats/jjpiestats `.exactSubtitle()` and statsplot2's
#' bar chart. Release review 2026-12-06.
#'
#' @param tb A 2x2 table of counts.
#' @param conf.level Confidence level for the odds ratio.
#' @param digits Digits for the odds ratio and its CI (the p-value uses at least 3).
#' @return NULL, or `list(expression = <plotmath>, data = <one-row data.frame>)`.
#' @noRd
#' @keywords internal
fisherExactSubtitle <- function(tb, conf.level = 0.95, digits = 2L) {
    if (!identical(dim(tb), c(2L, 2L))) return(NULL)
    expected <- tryCatch(suppressWarnings(stats::chisq.test(tb)$expected), error = function(e) NULL)
    if (is.null(expected) || !any(expected < 5)) return(NULL)
    ft <- stats::fisher.test(tb, conf.level = conf.level)
    fmt <- function(x) .jjFormatRatio(x, digits)
    p_digits <- max(3L, digits)
    p_part <- if (ft$p.value < 10^(-p_digits))
        bquote(italic("p")["Fisher"] < .(formatC(10^(-p_digits), format = "f", digits = p_digits)))
    else
        bquote(italic("p")["Fisher"] == .(formatC(ft$p.value, format = "f", digits = p_digits)))
    # A zero cell sends the odds ratio to 0 or Inf: leave it out rather than print it.
    or <- unname(ft$estimate)
    has_or <- is.finite(or) && or > 0 && all(is.finite(ft$conf.int))
    n <- as.character(sum(tb))
    expr <- if (has_or)
        bquote(list(.(p_part), widehat(italic("OR"))["CMLE"] == .(fmt(or)),
                    CI[.(sprintf("%g%%", conf.level * 100))] ~ "[" * .(fmt(ft$conf.int[1])),
                    .(fmt(ft$conf.int[2])) * "]", italic("n")["obs"] == .(n)))
    else
        bquote(list(.(p_part), italic("n")["obs"] == .(n)))
    row <- data.frame(statistic = NA_real_, p.value = ft$p.value, method = "Fisher's exact test",
                      effectsize = if (has_or) "odds ratio (conditional MLE)" else NA_character_,
                      estimate = if (has_or) or else NA_real_, conf.level = conf.level,
                      conf.low = if (has_or) ft$conf.int[1] else NA_real_,
                      conf.high = if (has_or) ft$conf.int[2] else NA_real_,
                      n.obs = sum(tb), stringsAsFactors = FALSE)
    # Which odds the OR compares (module audit 2026-12-07 C6): fisher.test()'s estimate is the
    # conditional MLE of (a*d)/(b*c), i.e. the odds of row 1 (vs row 2) in column 1 relative to
    # column 2. Callers name these levels next to any "OR > 1" sentence.
    dn <- dimnames(tb)
    levels <- if (!is.null(dn) && length(dn) == 2L && length(dn[[1]]) == 2L && length(dn[[2]]) == 2L)
        list(row = as.character(dn[[1]]), col = as.character(dn[[2]])) else NULL
    list(expression = expr, data = row, levels = if (has_or) levels else NULL)
}

#' Does the Bayes-factor CAPTION under a plot depend on the random seed?
#'
#' ggstatsplot writes a `bf.message` caption only for a PARAMETRIC test (and
#' frequentist contingency tables) when `results.subtitle = TRUE`, carrying
#' sampled posterior intervals (including Bayesian R-squared HDI for 3+ groups
#' in ggstatsplot >= 1.0).
#'
#' @param type `typestatistics`.
#' @param design "between", "within", "one_sample", "correlation" or "contingency".
#' @param k Number of groups or measurements compared.
#' @param bfmessage Whether the Bayes-factor message is switched on.
#' @param resultssubtitle Whether statistical results are enabled on the plot.
#' @return TRUE when the caption is drawn AND its numbers depend on the seed.
#' @noRd
#' @keywords internal
captionSeedMatters <- function(type, design, k = 2L, bfmessage = FALSE, resultssubtitle = TRUE) {
    if (!isTRUE(bfmessage) || !isTRUE(resultssubtitle)) return(FALSE)
    if (identical(design, "contingency")) {
        return(!identical(type, "bayes"))
    }
    if (!identical(type, "parametric")) return(FALSE)
    switch(design,
        between     = TRUE,
        within      = TRUE,
        one_sample  = TRUE,
        correlation = TRUE,
        FALSE)
}

#' Name the random seed under a plot whose statistics depend on it
#'
#' Appended to an existing text caption; a combined (patchwork) plot gets it as the
#' overall caption.
#'
#' @param plot A ggplot or patchwork object.
#' @param self The analysis, for the translation of the caption.
#' @param seed The seed the statistics were computed with.
#' @return The plot with the caption added.
#' @noRd
#' @keywords internal
addSeedCaption <- function(plot, self, seed) {
    text <- .fmt(.("Random seed: {seed}"), seed = seed)
    if (inherits(plot, "patchwork")) {
        old <- plot$patches$annotation$caption
        caption <- if (is.character(old) && any(nzchar(old))) {
            paste(c(old, text), collapse = "\n")
        } else if (is.language(old) || is.expression(old)) {
            expr <- if (is.expression(old)) old[[1]] else old
            as.expression(bquote(atop(.(expr), .(text))))
        } else {
            text
        }
        return(plot + patchwork::plot_annotation(caption = caption))
    }
    old <- plot$labels$caption
    caption <- if (is.character(old) && any(nzchar(old))) {
        paste(c(old, text), collapse = "\n")
    } else if (is.language(old) || is.expression(old)) {
        # The Bayes-factor caption is plotmath, not text: stack the seed under it with atop()
        # rather than replacing it, or the figure loses the Bayes factor it was drawing.
        expr <- if (is.expression(old)) old[[1]] else old
        as.expression(bquote(atop(.(expr), .(text))))
    } else {
        text
    }
    plot + ggplot2::labs(caption = caption)
}

# One correlation-strength convention for the module (module audit 2026-12-07 C5): Mukaka MM,
# Malawi Med J 2012;24(3):69-71 (refs key Mukaka2012). |r| < 0.30 negligible, < 0.50 weak,
# < 0.70 moderate, < 0.90 strong, otherwise very strong. Returns an untranslated key; callers
# map it to whole translated sentences. A tolerance keeps 0.3 itself out of "negligible".
.correlationBandKey <- function(r) {
    if (length(r) != 1L || is.na(r)) return("undetermined")
    a <- abs(r) + 1e-12
    if (a < 0.30) "negligible" else if (a < 0.50) "weak" else if (a < 0.70) "moderate"
    else if (a < 0.90) "strong" else "very_strong"
}

# Preserve the side of a reporting threshold when ordinary rounding obscures it. A non-zero
# cutoff that itself rounds to 0 (0.05 at 0 decimals) cannot be "near" anything: every p below
# 0.5 would match and p = 1e-5 printed "0.00" (module audit 2026-12-21). Cutoff 0 stays: it
# keeps a small estimate's side of zero.
.jjPValueNearCutoff <- function(p, cutoff, digits) {
    if (!is.finite(p) || !is.finite(cutoff) || p == cutoff ||
        (cutoff != 0 && round(cutoff, digits) == 0) ||
        round(p, digits) != round(cutoff, digits))
        return(NULL)
    places <- max(digits, ceiling(-log10(abs(p - cutoff))))
    if (places > 15L)
        return(base::format(p, digits = 16L, trim = TRUE))
    sprintf("%.*f", as.integer(places), p)
}

# Number of Split By panels to size a plot for. jamovi calls .init() with the columns and their
# factor levels but no rows, so an empty column falls back to its declared levels; with rows,
# only the observed values count (release 1.2.1: grouped plots were always one panel wide).
.jjPanelCount <- function(x) {
    if (is.null(x)) return(1L)
    if (length(x) == 0L)
        return(max(1L, sum(!is.na(levels(x)))))
    x <- as.character(x)
    max(1L, length(unique(x[!is.na(x)])))
}

.jjNormalizeFactorNA <- function(x) {
    if (!is.factor(x) || !anyNA(levels(x))) return(x)
    metadata <- attributes(x)
    old_levels <- metadata$levels
    # Factor replacement recodes a true NA level to missing and preserves the literal label "NA".
    levels(x) <- old_levels
    metadata$levels <- levels(x)
    if (!is.null(metadata$values) && length(metadata$values) == length(old_levels))
        metadata$values <- metadata$values[!is.na(old_levels)]
    attributes(x) <- metadata
    x
}

# Table cells and superTitles are HTML-parsed by the jamovi client: break any "<" that could
# open a tag so a level such as "<LOD" is shown, not swallowed (module audit 2026-12-07 C3).
.safeCellText <- function(x) gsub("<(?=[A-Za-z/!?])", "< ", as.character(x), perl = TRUE)

# Plain text for Table$setNote(): breaks "<tag" via .safeCellText() and converts
# "[" / "]" to "(" / ")" so jmvcore::Translator never truncates notes at " [...]".
.safeNoteText <- function(x) {
    chartr("[]", "()", .safeCellText(x))
}

# Extract only ggplot2::theme objects from jamovi's ggtheme (which bundles
# discrete scale_fill/scale_colour manuals alongside the theme).
.extractThemeOnly <- function(ggtheme, fallback = ggplot2::theme_minimal()) {
    if (inherits(ggtheme, "theme")) return(ggtheme)
    if (is.null(ggtheme)) return(fallback)
    th <- Filter(function(el) inherits(el, "theme"), as.list(ggtheme))
    if (length(th) > 0L) Reduce(`+`, th) else fallback
}

# Rename user columns that collide with ggstatsplot internal summary columns
# (e.g. "perc", "counts", ".label", ".p.label", "n") before calling ggbarstats/ggpiestats.
.aliasReservedCols <- function(df, cols, reserved = c("perc", "counts", ".label", ".p.label", "n")) {
    map <- stats::setNames(cols, cols)
    for (i in seq_along(cols)) {
        nm <- cols[[i]]
        if (!is.null(nm) && nzchar(nm) && nm %in% names(df) && nm %in% reserved) {
            safe <- paste0("..jj_col_", i)
            while (safe %in% names(df)) safe <- paste0(safe, "_")
            names(df)[names(df) == nm] <- safe
            map[[nm]] <- safe
        }
    }
    list(data = df, map = map)
}

# .noticeText() and .renderNativeNotices() live in R/utils-native-notices.R so
# all submodules can share one native jmvcore::Notice renderer without pulling
# ggstatsplot helpers.

# `.()` for a file-level helper called from an analysis method: jmvcore's own `.()` looks for
# `self` in the helper's frame and fails, so take the translator from the caller's `self`.
.jjCallerTranslator <- function(caller) {
    function(text) {
        translate <- tryCatch(get0("self", envir = caller)$options$translate,
                              error = function(e) NULL)
        if (is.function(translate)) return(translate(text))
        outer <- get0(".", envir = caller, inherits = FALSE)
        if (is.function(outer)) outer(text) else text
    }
}

# Association margins and prespecified goodness-of-fit nulls have different
# expected counts. Test the latter using frequencies and the pooled support,
# including categories with no cases in a particular panel.
.jjSparseGof <- function(data, dep, group, split_by, counts, ratio,
                         overall = FALSE, within = FALSE, pie = FALSE,
                         valid_panel = NULL) {
    . <- .jjCallerTranslator(parent.frame())
    grouped <- !is.null(group) && nzchar(group)
    if (!overall && !(within && grouped)) return(NULL)
    outcome <- droplevels(as.factor(data[[dep]]))
    k <- nlevels(outcome)
    if (k < 2L) return(NULL)
    weights <- if (!is.null(counts) && nzchar(counts)) data[[counts]] else rep(1, nrow(data))
    prob <- if (is.null(ratio)) rep.int(1 / k, k) else ratio
    min_prob <- min(prob)
    esc <- function(x) htmltools::htmlEscape(as.character(x))
    detail <- function(scope, n) {
        e <- n * min_prob
        if (e >= 5 || n <= 0) return(NULL)
        .fmt(.("{scope} (N = {n}, minimum expected count = {expected})"),
             scope = scope, n = n, expected = base::format(e, digits = 6L, trim = TRUE))
    }
    check <- function(rows, panel = NULL) {
        if (!length(rows)) return(NULL)
        pooled <- is.null(panel)
        scope <- if (pooled) .("pooled") else paste(esc(split_by), "=", esc(panel))
        if (overall && (pooled || !grouped)) {
            one <- detail(scope, sum(weights[rows]))
        } else one <- NULL
        if (!within || !grouped) return(one)
        # The grouped pie withholds a custom null when a whole outcome
        # level is missing. McNemar panels may also be ineligible.
        if (pie && !pooled && !is.null(ratio) && length(unique(outcome[rows])) < k)
            return(one)
        if (!is.null(valid_panel) && !valid_panel(data[rows, , drop = FALSE]))
            return(one)
        totals <- tapply(weights[rows], droplevels(as.factor(data[[group]][rows])), sum)
        totals <- totals[is.finite(totals) & totals > 0]
        if (length(totals) < 2L) return(one)
        sparse <- which(totals * min_prob < 5)
        c(one, vapply(sparse, function(i) {
            label <- paste(esc(group), "=", esc(names(totals)[i]))
            detail(paste(scope, label, sep = ", "), totals[[i]])
        }, character(1L), USE.NAMES = FALSE))
    }
    rows <- which(weights > 0)
    findings <- check(rows)
    if (!is.null(split_by) && split_by %in% names(data) && !(split_by %in% c(dep, group)) &&
        (!grouped || within)) {
        panels <- split(rows, data[[split_by]][rows], drop = TRUE)
        split_findings <- lapply(seq_along(panels), function(i) check(panels[[i]], names(panels)[i]))
        findings <- c(findings, unlist(split_findings, use.names = FALSE))
    }
    if (!length(findings)) return(NULL)
    .fmt(.("For {outcome}, the Pearson goodness-of-fit approximation is unreliable when an expected count under the specified proportions is below 5. Affected tests: {tests}. Avoid significance claims from these p-values. For two categories, consider a separate exact binomial test. This check concerns composition and is separate from any association test."),
         outcome = esc(dep), tests = paste(findings, collapse = "; "))
}
