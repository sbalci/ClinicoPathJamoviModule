# Shared plain-text native jmvcore::Notice renderer and text sanitizer.
# Used across submodules (jjstatsplot, ClinicoPathDescriptives, etc.) so every
# shipped analysis renders banners through the same native jmvcore::Notice channel.

# Plain text for a jmvcore::Notice. Notices are plain text by project rule, but the jamovi
# 28.x client inserts Notice content as HTML (template.innerHTML, no sanitizer), so a level
# such as "<LOD" or an escaped name decoded back to "<b>" opened a tag and swallowed the rest
# of the notice. Strip real markup, decode entities, then break every "<" that could open a
# tag ("<LOD" -> "< LOD"; "<5" and "< 0.05" are untouched). Idempotent. Same rule as
# raincloud's .safeCellText().
.noticeText <- function(x) {
    if (is.null(x) || length(x) == 0L) return("")
    x <- as.character(x)
    x <- x[!is.na(x)]
    if (length(x) == 0L) return("")
    s <- paste(x, collapse = " ")
    s <- gsub("<br\\s*/?>|</p>|<hr\\s*/?>|</li>", " ", s, ignore.case = TRUE)
    # Strip real HTML tags only: a known tag name with or without name=value attributes, or any
    # name that carries at least one such attribute (<img src="x" onerror='...'>). Any other "<" is
    # the user's text ("<pT2 (n = 4), >pT3", R's "<NA>") and is spaced out below, not removed; a
    # looser pattern ran to the next ">" in the sentence and deleted the words in between.
    attr <- "\\s+[A-Za-z:-]+\\s*=\\s*(?:\"[^\"]*\"|'[^']*'|[^\\s\"'>]+)"
    tag <- paste0("</?(?:a|b|blockquote|body|br|button|code|dd|details|div|dl|dt|em|font|h[1-6]|head|",
                  "hr|html|i|iframe|img|input|label|li|meta|ol|p|pre|script|section|small|span|strong|",
                  "style|sub|summary|sup|svg|table|tbody|td|th|thead|title|tr|u|ul)(?:", attr, ")*\\s*/?>",
                  "|<[A-Za-z][A-Za-z0-9]*(?:", attr, ")+\\s*/?>")
    s <- gsub(tag, "", s, perl = TRUE, ignore.case = TRUE)
    s <- gsub("&nbsp;", " ", s, fixed = TRUE)
    s <- gsub("&lt;", "<", s, fixed = TRUE)
    s <- gsub("&gt;", ">", s, fixed = TRUE)
    s <- gsub("&quot;", "\"", s, fixed = TRUE)
    s <- gsub("&#0?39;", "'", s)
    s <- gsub("&amp;", "&", s, fixed = TRUE)
    s <- gsub("<(?=[A-Za-z/!?])", "< ", s, perl = TRUE)
    trimws(gsub("[ \t\r\n]+", " ", s))
}

# Single shared native jmvcore::Notice renderer; sorts by severity (ERROR ->
# STRONG_WARNING -> WARNING -> INFO), deduplicates, strips legacy HTML
# markup/entities to plain text, and hides stale notices on reruns (guide section 13).
# A list entry may carry `refs` (keys of 00refs.yaml): they are set on that banner, so the
# analysis lists a source only while the notice citing it is shown.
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
            refs <- character(0)
        } else if (is.list(item)) {
            type_key <- if (!is.null(item$type) && length(item$type) > 0L && nzchar(as.character(item$type[1L]))) {
                toupper(as.character(item$type[1L]))
            } else {
                default_type
            }
            title_txt <- if (!is.null(item$title)) clean_text(item$title) else ""
            raw_body <- if (!is.null(item$content)) item$content else item$message
            body_txt <- clean_text(raw_body)
            raw_refs <- as.character(unlist(item$refs))
            refs <- unique(raw_refs[!is.na(raw_refs) & nzchar(raw_refs)])
        } else {
            next
        }

        text <- if (nzchar(title_txt) && nzchar(body_txt)) {
            if (startsWith(tolower(body_txt), paste0(tolower(title_txt), ":"))) {
                body_txt
            } else {
                .pasteT(jmvcore::.("{title}: {detail}"), title = title_txt, detail = body_txt)
            }
        } else if (nzchar(body_txt)) {
            body_txt
        } else {
            title_txt
        }
        if (!nzchar(text)) next
        entries[[length(entries) + 1L]] <- list(type = type_key, text = text, refs = refs)
    }

    if (length(entries) == 0L) {
        return(invisible(NULL))
    }

    severity_rank <- c(ERROR = 1L, STRONG_WARNING = 2L, WARNING = 3L, INFO = 4L)
    ranks <- vapply(entries, function(e) {
        r <- unname(severity_rank[e$type])  # `[[` errors on an unknown type; `[` gives NA
        if (is.na(r)) 4L else r
    }, integer(1))
    entries <- entries[order(ranks, seq_along(ranks))]

    dedup_keys <- vapply(entries, function(e) paste0(e$type, "|", e$text), character(1))
    merged <- list()
    seen <- character(0)
    for (i in seq_along(entries)) {
        k <- dedup_keys[[i]]
        idx <- match(k, seen)
        if (is.na(idx)) {
            seen <- c(seen, k)
            merged[[length(merged) + 1L]] <- entries[[i]]
        } else {
            merged[[idx]]$refs <- unique(c(merged[[idx]]$refs, entries[[i]]$refs))
        }
    }
    entries <- merged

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
            existing$setRefs(entries[[i]]$refs)
            existing$setVisible(TRUE)
        } else {
            notice <- jmvcore::Notice$new(options = self$options, name = nm, type = ntype)
            notice$setContent(msg)
            notice$setRefs(entries[[i]]$refs)
            if (i <= length(self$results$items)) {
                self$results$insert(i, notice)
            } else {
                self$results$add(notice)
            }
        }
    }

    invisible(NULL)
}
