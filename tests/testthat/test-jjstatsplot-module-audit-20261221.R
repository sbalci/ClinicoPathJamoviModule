# Regression tests for the module audit of 2026-12-21 (docs/audit/MODULE_AUDIT_REPORT_20261221-2358.md):
# the 8 MEDIUM findings and the near-cutoff p-value helper. Each test fails on the code before the fix.

pkg <- "ClinicoPath"
ns_get <- function(nm) getFromNamespace(nm, pkg)
run_analysis <- function(fn, data, ...) {
  a <- ns_get(paste0(fn, "Class"))$new(options = ns_get(paste0(fn, "Options"))$new(...), data = data)
  a$init()
  a$run()
  a
}
notice_text <- function(a) {
  it <- Filter(function(i) inherits(i, "Notice") && isTRUE(i$visible), a$results$items)
  paste(vapply(it, function(i) i$content, character(1)), collapse = "\n")
}
strip_html <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", x))
rendered_plot <- function(image) {
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf))
  image$saveAs(tf)
  ggplot2::last_plot()
}

test_that(".jjPValueNearCutoff() is not triggered by a cutoff that rounds to 0", {
  near <- ns_get(".jjPValueNearCutoff")
  expect_null(near(1e-5, 0.05, 0L))   # was "0.00"
  expect_null(near(0.3, 0.05, 0L))
  expect_false(is.null(near(0.0455, 0.05, 2L)))  # the 1.2.1 behaviour is kept
  expect_equal(near(0.3, 0, 0L), "0.3")           # cutoff 0 keeps a value's side of zero
})

test_that("statsplot2 robust two-group effect size does not depend on the group order", {
  set.seed(1)
  d <- data.frame(g = rep(c("A", "B"), each = 20), y = c(rnorm(20, 10, 1), rnorm(20, 12, 4)))
  est <- function(lv) {
    d$g <- factor(d$g, levels = lv)
    a <- run_analysis("statsplot2", d, dep = "y", group = "g", distribution = "r")
    ggstatsplot::extract_stats(rendered_plot(a$results$plot))$subtitle_data
  }
  ab <- est(c("A", "B"))
  ba <- est(c("B", "A"))
  expect_equal(ab$estimate, -ba$estimate, tolerance = 1e-8)  # was -2.30 vs 0.694
  expect_equal(sign(ab$statistic), sign(ab$estimate))
  df <- data.frame(y = d$y, g = factor(d$g))
  oracle <- WRS2::akp.effect(y ~ g, data = df, EQVAR = TRUE, tr = 0.2, nboot = 10)$AKPeffect
  expect_equal(ab$estimate, oracle, tolerance = 1e-8)
})

test_that("jjsegmentedtotalbar summary quotes Fisher's test when it was run on a sparse table", {
  d <- data.frame(x = factor(c("A", "A", "B", "B")), f = factor(c("yes", "no", "yes", "no")), n = c(0, 8, 4, 4))
  fisher_p <- stats::fisher.test(matrix(c(0, 4, 8, 4), 2))$p.value
  with_f <- ns_get("jjsegmentedtotalbar")(data = d, x_var = "x", y_var = "n", fill_var = "f",
    y_is_count = TRUE, show_statistical_tests = TRUE, fisher_exact = TRUE, showSummary = TRUE)
  s <- strip_html(with_f$clinical_summary$content)
  expect_match(s, "Fisher's exact test did not detect", fixed = TRUE)
  expect_match(s, sprintf("p = %.3f", fisher_p), fixed = TRUE)
  expect_false(grepl("Pearson", s))
  without_f <- ns_get("jjsegmentedtotalbar")(data = d, x_var = "x", y_var = "n", fill_var = "f",
    y_is_count = TRUE, show_statistical_tests = TRUE, showSummary = TRUE)
  expect_match(strip_html(without_f$clinical_summary$content), "This p-value is unreliable", fixed = TRUE)
})

test_that("jjbarstats does not report expected proportions as applied when proportion tests are off", {
  set.seed(3)
  d <- data.frame(y = factor(sample(c("Lo", "Mid", "Hi"), 120, TRUE)), g = factor(sample(c("A", "B"), 120, TRUE)))
  off <- run_analysis("jjbarstats", d, dep = "y", group = "g", ratio = "1,2,1", proportiontest = FALSE)
  expect_match(notice_text(off), "which are switched off, so they were ignored", fixed = TRUE)
  expect_false(grepl("Matched to the categories", notice_text(off), fixed = TRUE))
  expect_false(grepl("Expected proportions: 1,2,1", off$results$todo$content, fixed = TRUE))
  on <- run_analysis("jjbarstats", d, dep = "y", group = "g", ratio = "1,2,1", proportiontest = TRUE)
  expect_match(notice_text(on), "Matched to the categories", fixed = TRUE)
  u_path <- testthat::test_path("..", "..", "jamovi", "jjbarstats.u.yaml")
  skip_if_not(file.exists(u_path), "jamovi/ sources are not in the installed-check layout")
  u <- yaml::read_yaml(u_path)
  find_ctrl <- function(x) {
    if (is.list(x) && identical(x$name, "ratio")) return(x)
    if (is.list(x)) for (el in x) { r <- find_ctrl(el); if (!is.null(r)) return(r) }
    NULL
  }
  skip_if(is.null(u))
  expect_equal(find_ctrl(u)$enable, "(proportiontest && !typestatistics:bayes)")
})

test_that("jjbetweenstats names the Split By panel that removed the pairwise brackets", {
  set.seed(6)
  d1 <- data.frame(y = c(rnorm(15, 10, 1), rnorm(15, 14, 1), rnorm(15, 18, 1)), g = rep(c("A", "B", "C"), each = 15), s = "S1")
  d2 <- data.frame(y = c(rnorm(15, 10, 1), rnorm(15, 14, 1), 20), g = c(rep(c("A", "B"), each = 15), "C"), s = "S2")
  d <- rbind(d1, d2); d$g <- factor(d$g); d$s <- factor(d$s)
  a <- run_analysis("jjbetweenstats", d, dep = "y", group = "g", grvar = "s",
                    pairwisecomparisons = TRUE, typestatistics = "robust", resultssubtitle = TRUE)
  diag <- strip_html(a$results$diagnostics$content)
  expect_match(diag, "Split By panel(s) S2 because", fixed = TRUE)
  expect_false(grepl("S1 because", diag, fixed = TRUE))
})

test_that("jjwithinstats line plot draws labelled within-subject (Cousineau-Morey) SE bars", {
  set.seed(11); n <- 30
  d <- data.frame(T1 = rlnorm(n, 2, 0.5)); d$T2 <- d$T1 * exp(rnorm(n, 0.2, 0.3)); d$T3 <- d$T1 * exp(rnorm(n, 0.35, 0.4))
  a <- run_analysis("jjwithinstats", d, dep1 = "T1", dep2 = "T2", dep3 = "T3",
                    addGGPubrPlot = TRUE, ggpubrPlotType = "line")
  p <- rendered_plot(a$results$ggpubrPlot)
  expect_match(p$labels$caption, "within-subject standard error", fixed = TRUE)
  m <- as.matrix(d)
  normed <- m - rowMeans(m) + mean(m)
  se <- apply(normed, 2, sd) / sqrt(n) * sqrt(3 / 2)
  eb <- ggplot2::layer_data(p, which(vapply(p$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))
  expect_equal((eb$ymax - eb$ymin) / 2, unname(se), tolerance = 1e-8)
})

test_that("raincloud typed axis labels title the drawn axes in the horizontal layout", {
  set.seed(4)
  d <- data.frame(y = rnorm(40, 10, 2), g = factor(rep(c("A", "B"), 20)))
  lab_text <- function(p, where) {
    g <- ggplot2::ggplotGrob(p)
    g$grobs[[which(g$layout$name == where)]]$children[[1]]$label
  }
  h <- ns_get("raincloud")(data = d, dep_var = "y", group_var = "g", x_label = "Ki-67 (%)", y_label = "Arm")
  ph <- rendered_plot(h$plot)
  expect_equal(lab_text(ph, "xlab-b"), "Ki-67 (%)")
  expect_equal(lab_text(ph, "ylab-l"), "Arm")
  v <- ns_get("raincloud")(data = d, dep_var = "y", group_var = "g", x_label = "Arm", y_label = "Ki-67 (%)",
                           orientation = "vertical")
  pv <- rendered_plot(v$plot)
  expect_equal(lab_text(pv, "xlab-b"), "Arm")
  expect_equal(lab_text(pv, "ylab-l"), "Ki-67 (%)")
})

test_that("hullplot statistics use every complete (x, y, group) row when a colour value is missing", {
  set.seed(3)
  d <- data.frame(x = c(rnorm(20, 0), rnorm(20, 3), rnorm(3, 1)), y = c(rnorm(20, 0), rnorm(20, 2), rnorm(3, 5)),
                  g = factor(rep(c("A", "B", "C"), c(20, 20, 3))), col = factor(c(rep(NA, 10), rep("k", 33))))
  r <- ns_get("hullplot")(data = d, x_var = "x", y_var = "y", group_var = "g", color_var = "col",
                          show_statistics = TRUE)
  st <- r$statistics$asDF
  n_col <- intersect(c("n", "N", "count"), names(st))[1]
  expect_equal(as.numeric(st[[n_col]][1]), 20)  # was 10
  expect_equal(as.numeric(st[[grep("mean.*x|x.*mean", names(st), ignore.case = TRUE)[1]]][1]),
               mean(d$x[1:20]), tolerance = 1e-6)
  expect_match(paste(vapply(Filter(function(i) inherits(i, "Notice") && isTRUE(i$visible), r$items),
                            function(i) i$content, character(1)), collapse = "\n"),
               "10 row(s) with a missing or non-finite Color or Size value are not drawn", fixed = TRUE)
})
