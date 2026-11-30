# Pre-release 1.1.8 regression tests for the decision/agreement calculators
# (cotest, kappaSizeCI). Portable between ClinicoPath and meddecide.

.r118calculators_pkg <- function() {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package))) {
        stop("Cannot determine package under test", call. = FALSE)
    }
    package
}

.r118calculators_ns <- function() asNamespace(.r118calculators_pkg())

.r118calculators_text <- function(x) {
    txt <- gsub("<[^>]+>", " ", paste(x, collapse = " "))
    trimws(gsub("[[:space:]]+", " ", txt))
}

test_that("F-1 kappaSizeCI never reports fewer than 11 subjects, and its panes agree", {
    skip_if_not_installed("kappaSize")
    ns <- .r118calculators_ns()
    # Closed form: ceil(qchisq(0.80, 1) / slope) = 4 for this design; kappaSize's own search
    # starts at 11 and kappaSizeFixedN accepts n >= 11.
    r <- ns$kappaSizeCI(outcome = "5", props = "0.2,0.2,0.2,0.2,0.2", raters = "4",
                        kappa0 = 0.30, kappaL = 0.10, alpha = 0.10, citype = "one_sided",
                        showSummary = TRUE, showExplanations = TRUE)
    head1 <- r$text1$content
    expect_match(head1, "Required sample size: 11", fixed = TRUE)
    expect_match(.r118calculators_text(r$notices$content), "Required sample size: 11 subjects", fixed = TRUE)
    expect_match(r$text_summary$content, "A minimum of 11 subjects", fixed = TRUE)
    expect_false(grepl("the required\nsample size is 4", r$text_summary$content, fixed = TRUE))
    # The closed-form value stays visible, with the reason it is not reported.
    expect_match(r$text2$content, "= 4:", fixed = TRUE)
    expect_match(r$text2$content, "at least 25 subjects are advised", fixed = TRUE)
    # An ordinary design is unchanged (kappaSize: 118).
    expect_match(ns$kappaSizeCI()$text1$content, "Required sample size: 118", fixed = TRUE)
})

test_that("F-2 kappaSizeCI states the plug-in coverage range found by simulation", {
    skip_if_not_installed("kappaSize")
    ns <- .r118calculators_ns()
    # Independent simulation (binary, 6 raters, p 0.05, kappa 0.6, n 600, 3000 reps): plug-in
    # coverage 0.864, so "0.91 to 0.93" understated the worst case.
    r <- ns$kappaSizeCI(props = "0.05, 0.95", raters = "6", showExplanations = TRUE)
    txt <- .r118calculators_text(r$notices$content)
    expect_match(txt, "about 0.86 to 0.93 instead of 0.95", fixed = TRUE)
    expect_match(txt, "lowest with many raters and a rare category", fixed = TRUE)
})

test_that("F-3 cotest does not call a large likelihood-ratio shift 'about the same'", {
    ns <- .r118calculators_ns()
    r <- ns$cotest(test1_sens = .99, test1_spec = .99, test2_sens = .99, test2_spec = .99,
                   prevalence = .999, indep = TRUE)
    txt <- .r118calculators_text(r$explanation$content)
    # Oracle: P(either+ | D) = 1 - .01^2, P(either+ | nD) = 1 - .99^2; post = 0.999980...
    pD <- 1 - 0.01^2; pN <- 1 - 0.99^2
    post <- 0.999 * pD / (0.999 * pD + 0.001 * pN)
    expect_equal(r$cotestResultsTable$asDF$postProb[1], post, tolerance = 1e-10)
    expect_false(grepl("about the same as the prevalence", txt, fixed = TRUE))
    expect_match(txt, "1.001x increase", fixed = TRUE)
    # A genuinely uninformative row still reads "about the same" (LR = 1).
    r0 <- ns$cotest(test1_sens = .5, test1_spec = .5, test2_sens = .5, test2_spec = .5,
                    prevalence = .3, indep = TRUE)
    expect_match(.r118calculators_text(r0$explanation$content), "about the same as the prevalence", fixed = TRUE)
})

test_that("F-4 cotest blanks an impossible row's cells and words it once", {
    ns <- .r118calculators_ns()
    r <- ns$cotest(test1_sens = .99, test1_spec = .01, test2_sens = .05, test2_spec = .20,
                   prevalence = .1, indep = FALSE, cond_dep_pos = -1, cond_dep_neg = -.5)
    tbl <- r$cotestResultsTable
    for (col in c("postProb", "relativeProbability", "orValue")) {
        v <- tbl$getCell(rowKey = "both_neg", col)$value
        expect_false(is.double(v) && is.na(v), info = col)   # a double NA renders "NaN"
        expect_identical(v, "", info = col)
    }
    txt <- .r118calculators_text(r$explanation$content)
    expect_false(grepl("not estimable probability", txt, fixed = TRUE))
    expect_false(grepl("(not estimable)", txt, fixed = TRUE))
    expect_match(txt, "cannot occur in either disease group under the dependence entered", fixed = TRUE)
})
