# Regression tests for the LOW findings of the module audit of 2026-12-21, group D
# (docs/audit/MODULE_AUDIT_REPORT_20261221-2358.md): jjcorrmat, jjscatterstats, jjhistostats,
# jjridges. Each test fails on the code before the fix.

pkg <- getNamespaceName(asNamespace("ClinicoPath"))
ns_get <- function(nm) getFromNamespace(nm, pkg)
run_analysis <- function(fn, data, ...) {
  a <- ns_get(paste0(fn, "Class"))$new(options = ns_get(paste0(fn, "Options"))$new(...), data = data)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  a
}
notice_text <- function(a) {
  it <- Filter(function(i) inherits(i, "Notice") && isTRUE(i$visible), a$results$items)
  paste(vapply(it, function(i) i$content, character(1)), collapse = "\n")
}
priv_of <- function(a) a$.__enclos_env__$private
rendered_plot <- function(image) {
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf))
  suppressWarnings(image$saveAs(tf))
  ggplot2::last_plot()
}
spearman_bw_ci <- function(rho, n_eff, level = 0.95) {
  tanh(atanh(rho) + c(-1, 1) * stats::qnorm(1 - (1 - level) / 2) * sqrt((1 + rho^2 / 2) / n_eff))
}

# ---- jjcorrmat ------------------------------------------------------------------------------

test_that("jjcorrmat names a categorical column with braces in its rejection message", {
  set.seed(1)
  d <- data.frame(a = rnorm(20), b = rnorm(20))
  d[["Grade {WHO}"]] <- factor(sample(c("G1", "G2"), 20, TRUE))
  # In jamovi a Nominal integer passes `permitted: numeric` and reaches this check; the R
  # wrapper's option check stops it earlier, so call the analysis's own validation.
  a <- ns_get("jjcorrmatClass")$new(
    options = ns_get("jjcorrmatOptions")$new(dep = c("a", "b", "Grade {WHO}")), data = d)
  expect_error(priv_of(a)$.validateInputs(), "categorical: Grade (WHO)", fixed = TRUE)  # was "Grade ..."
})

test_that("Spearman CIs use Bonett-Wright in jjcorrmat (zero-order and partial) and match jjscatterstats", {
  set.seed(11)
  n <- 30
  z <- rnorm(n)
  d <- data.frame(x = z + rnorm(n), y = z + rnorm(n, sd = 1.5), w = rnorm(n))
  a <- run_analysis("jjcorrmat", d, dep = c("x", "y"), typestatistics = "nonparametric",
                    padjustmethod = "none")
  tab <- as.data.frame(a$results$table)
  rho <- stats::cor(d$x, d$y, method = "spearman")
  expect_equal(c(tab$conf_low[1], tab$conf_high[1]), spearman_bw_ci(rho, n - 3), tolerance = 1e-10)

  st <- priv_of(run_analysis("jjscatterstats", d, dep = "x", group = "y"))$.computeCorrStats(
    d$x, d$y, type = "nonparametric", conf_level = 0.95, digits = 2)
  expect_equal(c(st$conf.low, st$conf.high), c(tab$conf_low[1], tab$conf_high[1]), tolerance = 1e-10)

  # partial Spearman of x, y given w: ranks first, then partial, SE on n - 3 - q
  ap <- run_analysis("jjcorrmat", d, dep = c("x", "y", "w"), typestatistics = "nonparametric",
                     partial = TRUE, padjustmethod = "none", showexplanations = TRUE)
  tp <- as.data.frame(ap$results$table)
  rk <- as.data.frame(lapply(d, rank))
  r_p <- stats::cor(stats::resid(stats::lm(x ~ w, rk)), stats::resid(stats::lm(y ~ w, rk)))
  row <- which(tp$var1 == "x" & tp$var2 == "y")
  expect_equal(tp$r[row], r_p, tolerance = 1e-10)
  expect_equal(c(tp$conf_low[row], tp$conf_high[row]), spearman_bw_ci(r_p, n - 3 - 1), tolerance = 1e-10)
  expect_identical(tp$method[row], "Partial Spearman correlation")
  expect_match(ap$results$assumptions$content, "Bonett-Wright", fixed = TRUE)
  expect_false(grepl("Fieller", ap$results$assumptions$content, fixed = TRUE))
})

test_that("jjcorrmat warns when a Pearson r is driven by one point or the relation is curved", {
  set.seed(2)
  d_out <- data.frame(a = c(rnorm(29), 10), b = c(rnorm(29), 10))
  a1 <- run_analysis("jjcorrmat", d_out, dep = c("a", "b"))
  expect_match(notice_text(a1), "A single observation drives the Pearson correlation of a with b", fixed = TRUE)
  # rank methods are resistant: no such notice
  a1s <- run_analysis("jjcorrmat", d_out, dep = c("a", "b"), typestatistics = "nonparametric")
  expect_false(grepl("A single observation drives", notice_text(a1s), fixed = TRUE))

  x <- seq(-2, 2, length.out = 40)
  d_curve <- data.frame(x = x, y = x^2 + rnorm(40, sd = 0.1))
  a2 <- run_analysis("jjcorrmat", d_curve, dep = c("x", "y"))
  expect_match(notice_text(a2), "Possible curvature for x with y", fixed = TRUE)

  d_lin <- data.frame(p = rnorm(50))
  d_lin$q <- d_lin$p + rnorm(50, sd = 0.5)
  a3 <- run_analysis("jjcorrmat", d_lin, dep = c("p", "q"))
  expect_false(grepl("A single observation drives|Possible curvature", notice_text(a3)))
})

# ---- jjscatterstats ---------------------------------------------------------------------------

test_that("jjscatterstats warns when a nominal factor's codes are correlated", {
  set.seed(3)
  codes <- sample(1:3, 40, TRUE)
  nom <- factor(codes, levels = 1:3)
  attr(nom, "values") <- 1:3
  ord <- factor(codes, levels = 1:3, ordered = TRUE)
  attr(ord, "values") <- 1:3
  d <- data.frame(y = rnorm(40))
  d$nom <- nom
  d$ord <- ord
  a <- run_analysis("jjscatterstats", d, dep = "nom", group = "y")
  expect_match(notice_text(a), "Nominal variable correlated as numbers", fixed = TRUE)
  b <- run_analysis("jjscatterstats", d, dep = "ord", group = "y")
  expect_false(grepl("Nominal variable correlated", notice_text(b), fixed = TRUE))
})

test_that("jjscatterstats plot subtitle floors an exact p = 0 at the Summary's 0.001", {
  priv <- priv_of(run_analysis("jjscatterstats", data.frame(x = 1:5, y = c(2, 1, 4, 3, 5)),
                               dep = "x", group = "y"))
  st <- list(valid = TRUE, type = "parametric", estimate = 0.99, statistic = Inf, df = 10,
             p.value = 0, conf.low = 0.9, conf.high = 1, conf_level = 0.95, n = 12)
  txt <- gsub("\\s+", " ", paste(deparse(priv$.buildPlotmathExpr(st, 2L)), collapse = " "))
  expect_match(txt, "italic(p) < \"0.001\"", fixed = TRUE)   # was "0.01"
})

test_that("jjscatterstats aesthetics plot names the failed correlation step and its reason", {
  set.seed(4)
  d <- data.frame(x = rnorm(30), y = rnorm(30), g = factor(rep(c("a", "b"), 15)))
  a <- run_analysis("jjscatterstats", d, dep = "x", group = "y", colorvar = "g", resultssubtitle = TRUE)
  priv <- priv_of(a)
  unlockBinding(".computeCorrStats", priv)
  priv$.computeCorrStats <- function(...) stop("engine exploded")
  p <- rendered_plot(a$results$plot3)
  sub <- ggplot2::get_labs(p)$subtitle
  expect_match(sub, "Correlation for this plot failed: engine exploded", fixed = TRUE)  # was "Correlation not computed"
})

test_that("jjscatterstats method-mismatch notice names the methods, not raw option values", {
  set.seed(5)
  d <- data.frame(x = rnorm(30), y = rnorm(30))
  a <- run_analysis("jjscatterstats", d, dep = "x", group = "y", typestatistics = "nonparametric",
                    addGGPubrPlot = TRUE, ggpubrAddCorr = TRUE, ggpubrCorrMethod = "pearson")
  expect_match(notice_text(a), "reporting a Pearson correlation while the main plot reports Spearman", fixed = TRUE)
})

test_that("jjscatterstats and jjhistostats document that presets override explicit R arguments", {
  root <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(root))
  desc <- function(f) {
    y <- yaml::read_yaml(file.path(root, f))
    o <- Filter(function(x) identical(x$name, "clinicalPreset"), y$options)[[1]]
    gsub("\\s+", " ", o$description$R)
  }
  expect_match(desc("jjscatterstats.a.yaml"), "even when they are passed explicitly", fixed = TRUE)
  expect_match(desc("jjhistostats.a.yaml"), "even when that default was passed explicitly", fixed = TRUE)
})

# ---- jjhistostats -----------------------------------------------------------------------------

test_that("jjhistostats Bayesian notices need Statistical results and make no timing claim", {
  set.seed(6)
  d <- data.frame(x = rnorm(60, 5))
  off <- run_analysis("jjhistostats", d, dep = "x", typestatistics = "bayes", resultssubtitle = FALSE)
  expect_false(grepl("Bayesian|seconds|minutes", notice_text(off)))
  on <- run_analysis("jjhistostats", d, dep = "x", typestatistics = "bayes", resultssubtitle = TRUE)
  expect_match(notice_text(on), "Frequentist alternatives", fixed = TRUE)
  expect_false(grepl("seconds|minutes", notice_text(on)))
})

test_that("jjhistostats accepts an Ordinal integer variable and still rejects a nominal one", {
  set.seed(7)
  codes <- sample(1:4, 50, TRUE)
  ord <- factor(codes, levels = 1:4, ordered = TRUE)
  attr(ord, "values") <- 1:4
  nom <- factor(codes, levels = 1:4)
  d <- data.frame(id = 1:50)
  d$grade <- ord
  d$site <- nom
  expect_no_error(suppressWarnings(ns_get("jjhistostats")(data = d, dep = "grade")))  # was rejected
  a <- ns_get("jjhistostatsClass")$new(options = ns_get("jjhistostatsOptions")$new(dep = "site"), data = d)
  expect_error(priv_of(a)$.prepareData(), "categorical: site", fixed = TRUE)
})

test_that("jjhistostats does not call right-tail values of a skewed variable errors", {
  set.seed(8)
  d <- data.frame(x = rlnorm(80))
  a <- run_analysis("jjhistostats", d, dep = "x")
  txt <- notice_text(a)
  expect_match(txt, "can be genuine tail values rather than errors", fixed = TRUE)
  expect_false(grepl("extreme outlier|reviewing data quality", txt))
})

# ---- jjridges ---------------------------------------------------------------------------------

test_that("jjridges drops the repeated-ID scan and states one row per subject in the assumptions", {
  set.seed(9)
  d <- data.frame(mrn = rep(paste0("M", 1:5), each = 4), val = rnorm(20, 10, 2),
                  grp = factor(rep(c("Core", "Margin"), 10)))
  a <- run_analysis("jjridges", d, x_var = "val", y_var = "grp", show_stats = TRUE, showAssumptions = TRUE)
  expect_false(grepl("Independence Assumption Violation|INDEPENDENCE ASSUMPTION", notice_text(a)))
  expect_match(a$results$assumptionsPanel$content, "one per subject", fixed = TRUE)
  expect_match(a$results$assumptionsPanel$content, "cannot tell whether rows belong to the same subject", fixed = TRUE)
})

test_that("jjridges labels no density peak for a group of 2", {
  set.seed(10)
  d <- data.frame(val = c(rnorm(20, 5), 4, 7), grp = factor(c(rep("A", 20), "B", "B")))
  a <- run_analysis("jjridges", d, x_var = "val", y_var = "grp", add_density_values = TRUE)
  priv <- priv_of(a)
  p <- suppressWarnings(priv$.createPlot(priv$.prepareData(emit_notices = FALSE)))
  lay <- Filter(function(l) is.data.frame(l$data) && "peak_label" %in% names(l$data), p$layers)
  expect_length(lay, 1L)
  pk <- lay[[1]]$data
  expect_identical(pk$peak_label[pk$y == "B"], "")          # was "5.5", the mean
  expect_true(nzchar(pk$peak_label[pk$y == "A"]))
})

test_that("jjridges violin quantile lines use the argument this ggplot2 understands", {
  set.seed(12)
  d <- data.frame(val = rnorm(40), grp = factor(rep(c("A", "B"), 20)))
  a <- run_analysis("jjridges", d, x_var = "val", y_var = "grp", plot_type = "violin_ridges",
                    add_quantiles = TRUE)
  priv <- priv_of(a)
  p <- suppressWarnings(priv$.createPlot(priv$.prepareData(emit_notices = FALSE)))
  vl <- Filter(function(l) inherits(l$geom, "GeomViolin"), p$layers)[[1]]
  params <- c(vl$geom_params, vl$stat_params)
  if (utils::packageVersion("ggplot2") >= "4.0.0") {
    expect_equal(params$quantiles, c(0.25, 0.5, 0.75))
    expect_equal(params$quantile_gp$linetype, 1)
  } else {
    expect_equal(params$draw_quantiles, c(0.25, 0.5, 0.75))
  }
})

test_that("jjridges notices and panels show option labels, not raw option values", {
  set.seed(13)
  d <- data.frame(val = rnorm(40), grp = factor(rep(c("A", "B"), 20)))
  a <- run_analysis("jjridges", d, x_var = "val", y_var = "grp", show_stats = TRUE,
                    test_type = "bayes", showAssumptions = TRUE)
  expect_match(notice_text(a), "Plot type: Density Ridges", fixed = TRUE)    # was density_ridges
  expect_match(a$results$assumptionsPanel$content, "Selected Test Type:</strong> Bayesian", fixed = TRUE)
})

test_that("jjridges Lab Values preset pairs Yuen's test with a robust rank effect size", {
  set.seed(14)
  d <- data.frame(val = rnorm(40), grp = factor(rep(c("A", "B"), 20)))
  a <- run_analysis("jjridges", d, x_var = "val", y_var = "grp", clinicalPreset = "lab_values_by_group")
  priv <- priv_of(a)
  expect_identical(priv$.option("test_type"), "robust")
  expect_identical(priv$.option("effsize_type"), "cliff_delta")   # was "g"
  js <- testthat::test_path("..", "..", "jamovi", "js", "jjridges.events.js")
  skip_if_not(file.exists(js))
  src <- paste(readLines(js), collapse = "\n")
  expect_match(src, 'lab_values_by_group: \\{[^}]*effsize_type: "cliff_delta"')
})
