# Regression test for the Turkish catalog of ClinicoPathDescriptives 1.2.0
# (/audit-module, 2026-12-21): three reportcat translations wrote "%{percent}"
# while the value that fills {percent} already ends in "%", so Turkish output
# read "%60.0%". The block fails with the catalog shipped before the fix.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

test_that("reportcat in Turkish prints each percentage with one percent sign", {
    catalog <- system.file("i18n", "tr.json", package = .rel_pkg)
    skip_if_not(nzchar(catalog), "no compiled Turkish catalog in this build")
    tr <- getFromNamespace("Translator", "jmvcore")$new(jsonlite::read_json(catalog))

    opts <- .rel_get("reportcatOptions")$new(vars = "g", showSummaries = TRUE, showInterpretation = TRUE, showReportSentences = TRUE,
        showAssumptions = TRUE, styledTable = TRUE)
    opts$.__enclos_env__$private$.translator <- tr
    a <- .rel_get("reportcatClass")$new(
        options = opts, data = data.frame(g = factor(c("a", "a", "a", "b", "b"))))
    a$init()
    a$run()

    text <- paste(vapply(a$results$items, function(i) {
        if (inherits(i, c("Html", "Preformatted"))) paste(as.character(i$content), collapse = " ") else ""
    }, character(1)), collapse = " ")
    text <- gsub("<[^>]+>", " ", text)

    # Oracle: 3 of 5 valid cases is 60.0 percent.
    pct <- paste0(formatC(100 * 3 / 5, format = "f", digits = 1), "%")
    expect_match(text, pct, fixed = TRUE)
    expect_no_match(text, paste0("%", pct), fixed = TRUE)
    # The translated sentences are the ones being checked, not an English fallback.
    expect_match(text, "geçerli", fixed = TRUE)
})
