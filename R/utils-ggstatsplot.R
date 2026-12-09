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
    akp <- WRS2::wmcpAKP(unclass(m), tr = tr, nboot = nboot)
    res$estimate  <- unname(akp[["Effect.Size"]])
    res$conf.low  <- unname(akp[["ci.low"]])
    res$conf.high <- unname(akp[["ci.up"]])
    res$expression <- NULL
    statsExpressions::add_expression_col(
        data = res, paired = TRUE, n = res$n.obs[1L], digits = digits,
        digits.df = digits, digits.df.error = digits)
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
    fmt <- function(x) formatC(x, format = "f", digits = digits)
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

# Preserve the side of a reporting threshold when ordinary rounding obscures it.
.jjPValueNearCutoff <- function(p, cutoff, digits) {
    if (!is.finite(p) || !is.finite(cutoff) || p == cutoff ||
        round(p, digits) != round(cutoff, digits))
        return(NULL)
    places <- max(digits, ceiling(-log10(abs(p - cutoff))))
    if (places > 15L)
        return(base::format(p, digits = 16L, trim = TRUE))
    sprintf("%.*f", as.integer(places), p)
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

# Plain text for a jmvcore::Notice. Notices are plain text by project rule, but the jamovi
# 28.x client inserts Notice content as HTML (template.innerHTML, no sanitiser), so a level
# such as "<LOD" or an escaped name decoded back to "<b>" opened a tag and swallowed the rest
# of the notice. Strip real markup, decode entities, then break every "<" that could open a
# tag ("<LOD" -> "< LOD"; "<5" and "< 0.05" are untouched). Idempotent. Same rule as
# raincloud's .safeCellText() (module audit 2026-12-07).
.noticeText <- function(x) {
    if (is.null(x) || length(x) == 0L) return("")
    s <- paste(as.character(x), collapse = " ")
    s <- gsub("<br\\s*/?>|</p>|<hr\\s*/?>|</li>", " ", s, ignore.case = TRUE)
    # Strip real HTML tags only (<letter, </letter, <!); preserve "<5" and "< 0.05".
    s <- gsub("</?[A-Za-z!][^>]*>", "", s)
    s <- gsub("&nbsp;", " ", s, fixed = TRUE)
    s <- gsub("&lt;", "<", s, fixed = TRUE)
    s <- gsub("&gt;", ">", s, fixed = TRUE)
    s <- gsub("&quot;", "\"", s, fixed = TRUE)
    s <- gsub("&#0?39;", "'", s)
    s <- gsub("&amp;", "&", s, fixed = TRUE)
    s <- gsub("<(?=[A-Za-z/!?])", "< ", s, perl = TRUE)
    trimws(gsub("[ \t\r\n]+", " ", s))
}

# library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: single shared native jmvcore::Notice
#   renderer for all jjstatsplot analyses; sorts by severity, deduplicates, strips legacy
#   HTML markup/entities to plain text, and hides stale notices on reruns (guide §13).
.renderNativeNotices <- function(self, notices, default_type = "INFO", prefix = ".notice") {
    if (is.null(self) || is.null(self$results) || is.null(self$results$insert)) {
        return(invisible(NULL))
    }

    # Hide previously emitted notices with this prefix so reruns with fewer
    # (or zero) notices never leave stale banners visible (jmvcore::Group$remove
    # has an off-by-one bug, so in-place setVisible(FALSE) + set() is used).
    existing_items <- self$results$items
    if (!is.null(existing_items)) {
        for (nm in names(existing_items)) {
            if (startsWith(nm, prefix) && inherits(existing_items[[nm]], "Notice")) {
                existing_items[[nm]]$setVisible(FALSE)
            }
        }
    }

    if (is.null(notices) || length(notices) == 0L) {
        return(invisible(NULL))
    }

    clean_text <- .noticeText

    entries <- list()
    for (item in notices) {
        if (is.character(item)) {
            type_key <- default_type
            title_txt <- ""
            body_txt <- clean_text(item)
        } else if (is.list(item)) {
            type_key <- if (!is.null(item$type) && length(item$type) > 0L && nzchar(as.character(item$type[1L]))) {
                toupper(as.character(item$type[1L]))
            } else {
                default_type
            }
            title_txt <- if (!is.null(item$title)) clean_text(item$title) else ""
            raw_body <- if (!is.null(item$content)) item$content else item$message
            body_txt <- clean_text(raw_body)
        } else {
            next
        }

        text <- if (nzchar(title_txt) && nzchar(body_txt)) {
            if (startsWith(tolower(body_txt), paste0(tolower(title_txt), ":"))) {
                body_txt
            } else {
                jmvcore::format(jmvcore::.("{title}: {detail}"), title = title_txt, detail = body_txt)
            }
        } else if (nzchar(body_txt)) {
            body_txt
        } else {
            title_txt
        }
        if (!nzchar(text)) next
        entries[[length(entries) + 1L]] <- list(type = type_key, text = text)
    }

    if (length(entries) == 0L) {
        return(invisible(NULL))
    }

    severity_rank <- c(ERROR = 1L, STRONG_WARNING = 2L, WARNING = 3L, INFO = 4L)
    ranks <- vapply(entries, function(e) {
        r <- unname(severity_rank[e$type])  # `[[` errors on an unknown type; `[` gives NA (module audit 2026-12-07)
        if (is.na(r)) 4L else r
    }, integer(1))
    entries <- entries[order(ranks, seq_along(ranks))]

    dedup_keys <- vapply(entries, function(e) paste0(e$type, "|", e$text), character(1))
    entries <- entries[!duplicated(dedup_keys)]

    to_notice_type <- function(type_key) {
        switch(type_key,
            ERROR          = jmvcore::NoticeType$ERROR,
            STRONG_WARNING = jmvcore::NoticeType$STRONG_WARNING,
            WARNING        = jmvcore::NoticeType$WARNING,
            jmvcore::NoticeType$INFO
        )
    }

    for (i in seq_along(entries)) {
        nm <- paste0(prefix, i)
        ntype <- to_notice_type(entries[[i]]$type)
        msg <- entries[[i]]$text
        existing <- self$results$items[[nm]]
        if (!is.null(existing) && inherits(existing, "Notice")) {
            existing$set(ntype, msg)
            existing$setVisible(TRUE)
        } else {
            notice <- jmvcore::Notice$new(options = self$options, name = nm, type = ntype)
            notice$setContent(msg)
            if (i <= length(self$results$items)) {
                self$results$insert(i, notice)
            } else {
                self$results$add(notice)
            }
        }
    }

    invisible(NULL)
}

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
