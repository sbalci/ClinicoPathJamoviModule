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

    clean_text <- function(x) {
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
        trimws(gsub("[ \t\r\n]+", " ", s))
    }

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
        r <- severity_rank[[e$type]]
        if (is.null(r)) 4L else r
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
