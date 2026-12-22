# jjstatsplot 1.1.7 pre-release independent review, group B
# (jjscatterstats, jjcorrmat, jjbarstats, jjpiestats, jwaffle) - 2026-11-30.
# Each test fails on the 1.1.6 code. Oracles: base R stats (mcnemar.test).
# Full audit: development-scripts/audit_jjstatsplot_B.R and
# development-ideas/jjstatsplot-B-independent-review-2026-11-30.md

b_ns <- local({
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    unname(read.dcf(description, fields = "Package")[1L, 1L])
  } else {
    testthat::testing_package()
  }
  if (length(package) != 1L || is.na(package) || !nzchar(package))
    stop("Cannot identify the package under test from DESCRIPTION or testthat context.")
  asNamespace(package)
})
b_get <- function(name) get(name, envir = b_ns, inherits = FALSE)

b_run <- function(fn, data, ...) {
  opts <- b_get(paste0(fn, "Options"))$new(...)
  ana <- b_get(paste0(fn, "Class"))$new(options = opts, data = data)
  ana$init()
  ana$run()
  ana
}
b_notices <- function(ana) {
  vapply(ana$.__enclos_env__$private$.noticeList,
         function(n) paste(n$title, n$content, sep = ": "), character(1))
}

# Truth: 30 neg->neg, 12 neg->pos, 4 pos->neg, 20 pos->pos (b = 12, c = 4).
b_paired <- function(fu_labels = c("Neg", "Pos"), fu_levels = c("Pos", "Neg"),
                     base_labels = c("Neg", "Pos")) {
  base <- rep(base_labels[c(1, 1, 2, 2)], c(30, 12, 4, 20))
  fu <- rep(fu_labels[c(1, 2, 1, 2)], c(30, 12, 4, 20))
  data.frame(base = factor(base, levels = base_labels),
             fu = factor(fu, levels = fu_levels))
}

test_that("B-01 jjbarstats: paired variables with different labels are refused, not paired by position", {
  testthat::skip_if_not_installed("ggstatsplot")
  # No/Yes against Positive/Negative: positional pairing put the concordant
  # No-Negative pairs off the diagonal and showed McNemar chi2 = 2, p = 0.157
  # where the true paired table gives chi2 = 4, p = 0.046.
  d <- b_paired(fu_labels = c("Negative", "Positive"), fu_levels = c("Positive", "Negative"),
                base_labels = c("No", "Yes"))
  expect_error(
    b_run("jjbarstats", d, dep = "fu", group = "base", paired = TRUE, resultssubtitle = TRUE),
    "same two categories")

  # Same labels in a different level order are aligned and still tested.
  d_ok <- b_paired()
  ana <- b_run("jjbarstats", d_ok, dep = "fu", group = "base", paired = TRUE, resultssubtitle = TRUE)
  priv <- ana$.__enclos_env__$private
  p <- priv$.createBarPlot(priv$.getCachedData(), "fu", ggplot2::theme_grey())
  st <- ggstatsplot::extract_stats(p)$subtitle_data
  oracle <- stats::mcnemar.test(matrix(c(30, 4, 12, 20), 2), correct = FALSE)
  expect_equal(st$statistic, unname(oracle$statistic), tolerance = 1e-8)
  expect_equal(st$p.value, oracle$p.value, tolerance = 1e-8)
})

test_that("B-02 jjbarstats: expected proportions name the category each value is matched to", {
  set.seed(4)
  d <- data.frame(
    y = factor(sample(c("Low", "Mid", "High"), 200, TRUE, prob = c(.5, .3, .2)),
               levels = c("Low", "Mid", "High")),
    g = factor(sample(c("X", "Y"), 200, TRUE)))
  ana <- b_run("jjbarstats", d, dep = "y", group = "g", ratio = "0.5,0.3,0.2",
               proportiontest = TRUE)  # only the proportion tests use the ratio (audit 2026-12-21)
  expect_true(any(grepl("Low = 0.5, Mid = 0.3, High = 0.2", b_notices(ana), fixed = TRUE)))

  # A text variable is ordered alphabetically, and the notice must say so.
  d$y <- as.character(d$y)
  ana <- b_run("jjbarstats", d, dep = "y", group = "g", ratio = "5,3,2",
               proportiontest = TRUE)  # only the proportion tests use the ratio (audit 2026-12-21)
  expect_true(any(grepl("High = 0.5, Low = 0.3, Mid = 0.2", b_notices(ana), fixed = TRUE)))
})

test_that("B-03 jjpiestats: expected proportions name the category each value is matched to", {
  set.seed(4)
  d <- data.frame(y = sample(c("Low", "Mid", "High"), 200, TRUE, prob = c(.5, .3, .2)))
  ana <- b_run("jjpiestats", d, dep = "y", ratio = "0.5,0.3,0.2", resultssubtitle = TRUE)
  expect_true(any(grepl("High = 0.5, Low = 0.3, Mid = 0.2", b_notices(ana), fixed = TRUE)))
})

test_that("B-04 jjpiestats: 'Nonparametric'/'Robust' say they run the same chi-square as 'Parametric'", {
  set.seed(5)
  d <- data.frame(y = factor(sample(c("R", "NR"), 120, TRUE)), g = factor(sample(c("A", "B", "C"), 120, TRUE)))
  for (ty in c("nonparametric", "robust")) {
    # 1.2.1: the notice now needs the subtitle on - with it off no test is shown, so
    # naming one was wrong.
    ana <- b_run("jjpiestats", d, dep = "y", group = "g", typestatistics = ty,
                 resultssubtitle = TRUE)
    expect_true(any(grepl("Pearson's chi-squared test of independence, exactly as with 'Parametric'",
                          b_notices(ana), fixed = TRUE)), info = ty)
  }
  ana <- b_run("jjpiestats", d, dep = "y", group = "g", typestatistics = "parametric")
  expect_false(any(grepl("Same test as Parametric", b_notices(ana), fixed = TRUE)))
})
