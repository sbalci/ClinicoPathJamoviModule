# Regression tests for the jjstatsplot 1.2.1 release review (group g4: jjsegmentedtotalbar,
# statsplot2). Portable under both pkgload::load_all() and installed R CMD check.

seg_notes <- function(tbl) {
  vapply(tbl$notes, function(n) if (is.character(n)) n else n$note, character(1))
}
strip_html <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", x))
sp2_notices <- function(res) {
  paste(vapply(res$items, function(it) if (inherits(it, "Notice")) it$content else "", ""),
        collapse = "\n")
}

seg_2x2 <- data.frame(
  arm = factor(rep(c("A", "B"), each = 2), levels = c("A", "B")),
  out = factor(rep(c("Yes", "No"), 2), levels = c("Yes", "No")),
  n = c(3, 7, 9, 30)
)

test_that("jjsegmentedtotalbar: Fisher odds ratio names its levels and ignores Sort Categories", {
  oracle <- unname(stats::fisher.test(matrix(c(3, 9, 7, 30), 2))$estimate)
  for (srt in c("none", "total")) {
    r <- ClinicoPath::jjsegmentedtotalbar(
      data = seg_2x2, x_var = "arm", y_var = "n", fill_var = "out", y_is_count = TRUE,
      show_statistical_tests = TRUE, fisher_exact = TRUE, sort_categories = srt)
    df <- r$statistical_tests$asDF
    fisher <- df[df$test_name == "Fisher's Exact Test", ]
    expect_equal(fisher$statistic, oracle, tolerance = 1e-6, info = srt)
    expect_match(fisher$interpretation, "odds of 'Yes' (rather than 'No') in 'A' relative to 'B'",
                 fixed = TRUE, info = srt)
  }
})

test_that("jjsegmentedtotalbar: a '(Missing)' category never enters the tests", {
  d <- data.frame(arm = factor(c("A", "A", "B", "B", NA, NA)), out = factor(c("Y", "N", "Y", "N", "Y", "N")),
                  n = c(10, 20, 15, 15, 30, 2))
  r <- ClinicoPath::jjsegmentedtotalbar(
    data = d, x_var = "arm", y_var = "n", fill_var = "out", y_is_count = TRUE,
    show_statistical_tests = TRUE, exclude_missing = FALSE, showSummary = TRUE)
  oracle <- suppressWarnings(stats::chisq.test(matrix(c(10, 15, 20, 15), 2), correct = FALSE))
  df <- r$statistical_tests$asDF
  chi <- df[df$test_name == "Pearson's Chi-square", ]
  expect_equal(chi$statistic, unname(oracle$statistic), tolerance = 1e-8)
  expect_equal(chi$df, 1L)
  expect_false(any(grepl("(Missing)", df$interpretation, fixed = TRUE)))
  expect_true(any(grepl("excluded from every test", seg_notes(r$statistical_tests), fixed = TRUE)))
  # still displayed
  expect_true("(Missing)" %in% r$composition_table$asDF$category)
  expect_match(strip_html(r$clinical_summary$content), "leaves out 32 case(s) with a missing category", fixed = TRUE)
})

test_that("jjsegmentedtotalbar: the copy-ready sentence quotes the test instead of calling noise variation", {
  d <- data.frame(arm = factor(rep(c("A", "B"), each = 2)), out = factor(rep(c("Yes", "No"), 2)),
                  n = c(30, 70, 32, 68))
  r <- ClinicoPath::jjsegmentedtotalbar(
    data = d, x_var = "arm", y_var = "n", fill_var = "out", y_is_count = TRUE,
    show_statistical_tests = TRUE, showSummary = TRUE)
  txt <- strip_html(r$clinical_summary$content)
  expect_false(grepl("Distribution patterns varied", txt, fixed = TRUE))
  expect_false(grepl("relatively equal representation", txt, fixed = TRUE))
  expect_match(txt, "did not detect an association between arm and out (p = 0.760)", fixed = TRUE)
  expect_match(txt, "N = 200 cases from 4 data rows", fixed = TRUE)
  expect_match(txt, "differed between categories by up to 2.0 percentage points", fixed = TRUE)
})

test_that("jjsegmentedtotalbar: no constant Mean Percentage row; panels get Holm-adjusted p-values", {
  d4 <- expand.grid(arm = c("A", "B"), out = c("Y", "N"), site = c("S1", "S2", "S3"))
  d4$n <- c(10, 5, 8, 12, 6, 9, 7, 11, 12, 4, 6, 14)
  r <- ClinicoPath::jjsegmentedtotalbar(
    data = d4, x_var = "arm", y_var = "n", fill_var = "out", facet_var = "site",
    y_is_count = TRUE, show_statistical_tests = TRUE)
  expect_false("Mean Percentage" %in% r$detailed_stats$asDF$measure)
  holm <- stats::p.adjust(c(0.118269655, 0.948138678, 0.007290358), "holm")
  note <- seg_notes(r$statistical_tests)[["panel_holm"]]
  expect_match(note, sprintf("S1: p = %.3f; S2: p = %.3f; S3: p = %.3f", holm[1], holm[2], holm[3]), fixed = TRUE)
})

test_that("statsplot2: a numeric (Continuous) variable is never re-read as categorical", {
  set.seed(9)
  sp <- data.frame(sex = factor(rep(c("F", "M"), 6)), age = sample(35:80, 12))
  r <- ClinicoPath::statsplot2(data = sp, dep = "age", group = "sex", showSummary = TRUE)
  txt <- strip_html(r$summary$content)
  oracle <- stats::t.test(age ~ sex, data = sp)
  expect_match(txt, "Welch Two Sample t-test", fixed = TRUE)
  expect_match(txt, sprintf("test statistic = %s", signif(unname(oracle$statistic), 3)), fixed = TRUE)
  expect_false(grepl("Chi-squared", txt, fixed = TRUE))
  # a few whole-number values get a hint, not a different test
  d <- data.frame(y = rnorm(40), code = rep(1:3, length.out = 40))
  r2 <- ClinicoPath::statsplot2(data = d, dep = "y", group = "code")
  n2 <- sp2_notices(r2)
  expect_match(n2, "set its measure type to Nominal or Ordinal", fixed = TRUE)
  expect_match(n2, "Plot type: scatter plot", fixed = TRUE)
})

test_that("statsplot2: incomplete subjects are not reported as missing values; contrast is named", {
  set.seed(7)
  n <- 15; base <- rnorm(n, 50, 10)
  long <- data.frame(id = factor(rep(paste0("P", 1:n), 2)),
                     visit = factor(rep(c("Pre", "Post"), each = n), levels = c("Pre", "Post")),
                     score = c(base, base + rnorm(n, 3, 2)))
  long <- long[!(long$id == "P1" & long$visit == "Post"), ]
  r <- ClinicoPath::statsplot2(data = long, dep = "score", group = "visit", subjectID = "id",
                               direction = "repeated", showSummary = TRUE)
  nt <- sp2_notices(r)
  expect_match(nt, "1 complete row(s) from 1 subject(s) without an observation at every condition", fixed = TRUE)
  expect_false(grepl("carried a missing value", nt, fixed = TRUE))
  expect_match(strip_html(r$summary$content), "compares 'Pre' with 'Post'", fixed = TRUE)
})
