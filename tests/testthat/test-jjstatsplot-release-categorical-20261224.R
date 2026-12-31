# Retain pooled support for visual comparisons and goodness-of-fit. Test association
# only on the observed margins in each panel.
.cat_release_counts <- function() {
  d <- expand.grid(out = c("A", "B", "C"), grp = c("Treatment", "Control"),
                   site = c("First", "Second"))
  d$n <- c(10, 20, 30, 25, 35, 45, 0, 25, 25, 0, 16, 34)
  d
}

.cat_release_plot <- function(image) {
  out <- tempfile(fileext = ".png")
  on.exit(unlink(out))
  ggplot2::set_last_plot(NULL)
  image$saveAs(out)
  expect_true(file.info(out)$size > 1024)
  ggplot2::last_plot()
}

.cat_release_notices <- function(res) {
  notices <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), res$items)
  paste(vapply(notices, function(x) x$content, character(1)), collapse = " ")
}

test_that("split pies preserve pooled colors and equal null but test the observed margins", {
  d <- .cat_release_counts()
  for (ratio in c("", "1,1,1")) {
    fit <- jjpiestats(data = d, dep = "out", group = "grp", grvar = "site", counts = "n",
                      proportiontest = TRUE, ratio = ratio, resultssubtitle = TRUE)
    p <- .cat_release_plot(fit$plot4)
    fill <- function(i) {
      scale <- ggplot2::ggplot_build(p[[i]])$plot$scales$get_scales("fill")
      as.character(scale$map(c("A", "B", "C")))
    }
    expect_identical(fill(2), fill(1))
    # B,C by treatment,control. A has no observations in either group.
    oracle <- stats::chisq.test(matrix(c(25, 25, 16, 34), 2), correct = FALSE)
    stats <- ggstatsplot::extract_stats(p[[2]])
    expect_equal(stats$subtitle_data$p.value, oracle$p.value, tolerance = 1e-10)
    if (!nzchar(ratio)) {
      gof <- stats$one_sample_data
      # 0,25,25 against equal thirds gives X²=25, df=2.
      expect_equal(gof$statistic[gof$grp == "Treatment"], 25, tolerance = 1e-10)
      expect_equal(gof$p.value[gof$grp == "Treatment"], exp(-25 / 2), tolerance = 1e-10)
    } else {
      expect_match(.cat_release_notices(fit), "Affected panels: Second", fixed = TRUE)
      expect_null(stats$one_sample_data)
      expect_false(any(vapply(p[[2]]$layers, function(x) inherits(x$geom, "GeomText"),
                              logical(1))))
    }
  }
})

test_that("bar multiplicity counts pooled results and eligible split groups", {
  d <- .cat_release_counts()
  counts_note <- function(d) {
    .cat_release_notices(jjbarstats(data = d, dep = "out", group = "grp", grvar = "site",
                                   counts = "n", proportiontest = TRUE))
  }
  expect_match(counts_note(d), "6 separate goodness-of-fit tests", fixed = TRUE)
  expect_match(counts_note(d), "2 pooled", fixed = TRUE)
  # A split panel with a single group has no within-group p-value above its bar.
  d$n[d$site == "Second" & d$grp == "Control"] <- 0
  expect_match(counts_note(d), "4 separate goodness-of-fit tests", fixed = TRUE)
})

.cat_release_seg <- function(n) {
  d <- expand.grid(arm = c("A", "B"), status = c("Positive", "Negative"),
                   site = c("East", "West"))
  d$n <- n
  jjsegmentedtotalbar(data = d, x_var = "arm", fill_var = "status", y_var = "n",
                      facet_var = "site", y_is_count = TRUE, show_statistical_tests = TRUE,
                      fisher_exact = TRUE, showSummary = TRUE, showInterpretation = TRUE)
}

test_that("the segmented summary compares categories inside each panel", {
  r <- .cat_release_seg(c(2, 2, 18, 18, 18, 18, 2, 2))
  expect_equal(r$statistical_tests$asDF$p_value[1], 1)
  expect_match(r$clinical_summary$content, "identical within each", fixed = TRUE)
  expect_false(grepl("80.0 percentage points", r$clinical_summary$content, fixed = TRUE))
  r <- .cat_release_seg(c(2, 10, 18, 10, 0, 0, 0, 1))
  expect_true(any(is.finite(r$statistical_tests$asDF$p_value)))
  expect_match(r$clinical_summary$content, "40.0 percentage points", fixed = TRUE)
  expect_match(r$clinical_summary$content, "panel-specific", fixed = TRUE)
  expect_false(grepl("no test of whether", r$clinical_summary$content, fixed = TRUE))
})

test_that("empty bars have no percentage while empty cells in a nonempty bar have zero", {
  r <- .cat_release_seg(rep(0, 8))
  ct <- r$composition_table$asDF
  expect_equal(nrow(ct), 8L)
  expect_true(all(is.na(ct$percentage)))
  expect_true(all(is.na(ct$overall_percentage)))
  for (item in list(r$clinical_summary, r$interpretation)) {
    expect_match(item$content, "undefined", fixed = TRUE)
    expect_false(grepl("uniform", item$content, ignore.case = TRUE))
  }
  ct <- .cat_release_seg(c(0, 10, 0, 10, 0, 8, 20, 12))$composition_table$asDF
  expect_true(all(is.na(ct$percentage[ct$total_in_category == 0])))
  expect_equal(ct$percentage[ct$total_in_category > 0 & ct$count == 0], 0)
  expect_equal(sum(ct$overall_percentage), 1)
})

test_that("a small positive Fisher interval limit stays positive on tables and plots", {
  d <- expand.grid(status = c("No", "Yes"), arm = c("Extra", "Routine"))
  d$n <- c(4, 3, 21, 1)
  oracle <- stats::fisher.test(matrix(d$n, 2))
  expect_equal(signif(oracle$conf.int[1], 2), 0.0012)
  r <- jjsegmentedtotalbar(data = d, x_var = "arm", fill_var = "status", y_var = "n",
                           y_is_count = TRUE, show_statistical_tests = TRUE, fisher_exact = TRUE)
  tab <- r$statistical_tests$asDF
  expect_match(tab$interpretation[grepl("Fisher", tab$test_name)], "0.0012", fixed = TRUE)
  pie <- jjpiestats(data = d, dep = "status", group = "arm", counts = "n",
                    resultssubtitle = TRUE, digits = 2L)
  bar <- jjbarstats(data = d, dep = "status", group = "arm", counts = "n",
                    resultssubtitle = TRUE, digits = 2L)
  for (item in list(pie$plot2, bar$plot)) {
    subtitle <- .cat_release_plot(item)$labels$subtitle
    expect_match(paste(deparse(subtitle), collapse = " "), "0.0012", fixed = TRUE)
  }
})

test_that("waffle summaries preserve small positive fractional weights", {
  d <- data.frame(g = factor(c("A", "B", "C")), w = c(.998, .001, .001))
  r <- jwaffle(data = d, groups = "g", counts = "w", showSummaries = TRUE)
  expect_match(r$analysisSummary$content, "0.1% (n=0.001)", fixed = TRUE)
  expect_match(r$analysisSummary$content, "99.8% (n=0.998)", fixed = TRUE)
})

test_that("the largest sum of adjacent distances need not identify a peripheral node", {
  d <- data.frame(src = factor(c("A", "A", "A", "B", "B", "C")),
                  dst = factor(c("B", "C", "D", "C", "D", "D")),
                  w = c(20, 5, 1, 5, 2, 6))
  # All degrees are 3. B has the largest sum (27) but its shortest distances
  # to A,C,D are 3,5,2. C and D are farther apart (6).
  r <- jjarcdiagram(data = d, source = "src", target = "dst", weight = "w",
                    weightMode = "distance", directed = FALSE, showStats = TRUE)
  expect_match(r$networkInterpretation$content, "largest summed edge distance (27)", fixed = TRUE)
  expect_false(grepl("most peripheral", r$networkInterpretation$content, fixed = TRUE))
  d$w <- rep(1, 6)
  tied <- jjarcdiagram(data = d, source = "src", target = "dst", weight = "w",
                       weightMode = "distance", directed = FALSE, showStats = TRUE)
  expect_false(grepl("most peripheral", tied$networkInterpretation$content, fixed = TRUE))
  expect_match(tied$networkInterpretation$content, "depends on both link count and length", fixed = TRUE)
})
