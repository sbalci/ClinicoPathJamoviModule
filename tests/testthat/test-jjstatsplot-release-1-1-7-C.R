# Pre-release 1.1.7 regressions, jjstatsplot group C (independent review 2026-11-30).
# Each test failed on 1.1.6. Audit: development-scripts/audit_jjstatsplot_C.R
# Portable: runs in the umbrella (ClinicoPath) and in the jjstatsplot sibling.

r117c_pkg <- local({
    desc <- testthat::test_path("..", "..", "DESCRIPTION")
    pkg <- if (file.exists(desc)) unname(read.dcf(desc, fields = "Package")[1, 1]) else testthat::testing_package()
    if (is.null(pkg) || is.na(pkg) || !nzchar(pkg)) stop("Cannot determine the package under test.")
    pkg
})
r117c_fn <- function(name) get(name, envir = asNamespace(r117c_pkg), inherits = FALSE)
r117c_quiet <- function(expr) suppressWarnings(suppressMessages(force(expr)))
r117c_strip <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", if (is.null(x)) "" else x)))

test_that("hullplot: Key Findings names every group (was blank after the .grp rename)", {
    set.seed(1)
    df <- data.frame(x = c(rnorm(10), rnorm(10, 3)), y = c(rnorm(10), rnorm(10, 3)),
                     grp = rep(c("Alpha", "Beta"), each = 10))
    r <- r117c_quiet(r117c_fn("hullplot")(data = df, x_var = "x", y_var = "y", group_var = "grp",
                                          show_summary = TRUE))
    s <- r117c_strip(r$summary$content)
    expect_match(s, "Alpha: 10 observations (50% of total)", fixed = TRUE)
    expect_match(s, "Beta: 10 observations (50% of total)", fixed = TRUE)
    expect_false(grepl("Key Findings: :", s, fixed = TRUE))
})

test_that("statsplot2: a repeating Subject ID under the Independent design is rejected", {
    set.seed(2)
    long <- data.frame(id = rep(1:20, 2), time = rep(c("pre", "post"), each = 20),
                       val = c(rnorm(20, 10), rnorm(20, 10.5)))
    expect_error(
        r117c_quiet(r117c_fn("statsplot2")(data = long, dep = "val", group = "time",
                                           subjectID = "id", direction = "independent")),
        "repeats across rows")
    # the same rows are fine as a repeated design, and unique IDs are fine as independent
    expect_no_error(r117c_quiet(r117c_fn("statsplot2")(data = long, dep = "val", group = "time",
                                                       subjectID = "id", direction = "repeated")))
    uniq <- data.frame(id = 1:40, time = rep(c("pre", "post"), each = 20), val = rnorm(40))
    expect_no_error(r117c_quiet(r117c_fn("statsplot2")(data = uniq, dep = "val", group = "time",
                                                       subjectID = "id", direction = "independent")))
})

test_that("advancedraincloud: the change-score follow-up level is named and non-chronological levels are flagged", {
    set.seed(3)
    n <- 12
    base <- runif(n, 10, 20); fu1 <- base * runif(n, .7, 1.5); fu2 <- base * runif(n, .5, 1.8)
    long <- data.frame(pid = rep(sprintf("P%02d", 1:n), 3),
                       visit = factor(rep(c("Screening", "Week4", "Week12"), each = n)),  # alphabetical
                       y = c(base, fu1, fu2))
    r <- r117c_quiet(r117c_fn("advancedraincloud")(data = long, y_var = "y", x_var = "visit", id_var = "pid",
                                                   show_change_scores = TRUE, baseline_group = "Screening"))
    # factor order is Screening, Week12, Week4: the convention uses the factor-last level
    expect_equal(r$changeSummaryTable$asDF$mean, mean(fu1 - base))
    note <- r$changeSummaryTable$notes$followup$note
    expect_false(is.null(note))
    expect_match(note, "Week4 (n = 12)", fixed = TRUE)
    # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: advancedraincloud analysis notes now emit via native jmvcore::Notice
    arc_notices <- function(res) {
        paste(vapply(
            Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), res$items),
            function(it) as.character(it$content), character(1)
        ), collapse = "\n")
    }
    expect_match(arc_notices(r), "not in numeric order", fixed = TRUE)
    expect_match(r$change_analysis$content, "Week4 (n = 12)", fixed = TRUE)

    long$visit <- factor(long$visit, levels = c("Screening", "Week4", "Week12"))
    r <- r117c_quiet(r117c_fn("advancedraincloud")(data = long, y_var = "y", x_var = "visit", id_var = "pid",
                                                   show_change_scores = TRUE, baseline_group = "Screening"))
    expect_equal(r$changeSummaryTable$asDF$mean, mean(fu2 - base))
    expect_match(r$changeSummaryTable$notes$followup$note, "Week12 (n = 12)", fixed = TRUE)
    expect_false(grepl("not in numeric order", arc_notices(r), fixed = TRUE))
})

# library-audit 2026-12-05 jjstatsplot [HIGH] DONE: raincloud comparison is now a native Table with native Notice for untestable cases
test_that("raincloud and advancedraincloud: all-identical outcome is 'not testable', never p = 1", {
    dc <- data.frame(y = rep(5, 10), g = factor(rep(c("A", "B"), each = 5)))
    r <- r117c_quiet(r117c_fn("raincloud")(data = dc, dep_var = "y", group_var = "g",
                                           comparison_test = TRUE, comparison_method = "wilcoxon"))
    ct_rc <- r$comparison$asDF
    expect_true(is.na(ct_rc$p))
    expect_match(ct_rc$method, "Not testable", fixed = TRUE)
    expect_match(r$items[[".comparisonNotice"]]$content, "no test was run", fixed = TRUE)
    expect_false(grepl("Copy-Ready", r117c_strip(r$comparisonReport$content), fixed = TRUE))
    r <- r117c_quiet(r117c_fn("advancedraincloud")(data = dc, y_var = "y", x_var = "g", show_comparisons = TRUE))
    ct <- r$comparisonTable$asDF
    expect_true(is.na(ct$p_value))
    expect_match(ct$method, "Not testable", fixed = TRUE)
})
