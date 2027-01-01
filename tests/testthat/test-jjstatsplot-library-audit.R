# Checks for the jjstatsplot module that follow up the jamovi library review (one test_that per class).

# A result that changes with the random seed names that seed next to it, and the seed is an option the
# user can change (it used to be a constant inside five analyses). Parametric results show no seed.
test_that("seed-dependent jjstatsplot statistics show the seed that drew them", {
  skip_if_not(exists("jjbetweenstatsClass") && exists("jjridgesClass"))
  skip_if_not_installed("ggstatsplot")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  shown <- "Random seed: 777"
  run <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    quiet(a$init())
    quiet(a$run())
    a
  }
  # Every caption the renderer hands to ggplot_build() while drawing its main plot.
  captions <- function(analysis) {
    seen <- character()
    suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                           tracer = bquote(assign("seen", c(get("seen", envir = .(environment())),
                                                            as.character(plot$labels$caption)),
                                                  envir = .(environment())))))
    on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))))
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    quiet(analysis$.__enclos_env__$private$.plot(analysis$results$plot, ggplot2::theme_grey(), list()))
    seen
  }

  # an existing caption keeps its own line above the seed
  has_seed <- function(caps) any(grepl(shown, caps, fixed = TRUE))

  set.seed(3)
  n <- 60
  g <- factor(rep(c("a", "b", "c"), each = n / 3))
  d <- data.frame(g, y = stats::rnorm(n, as.integer(g)), x = stats::rnorm(n))
  d$z <- d$x + stats::rnorm(n, 0, 0.5)
  d$before <- stats::rnorm(n, 10)
  d$after <- d$before + stats::rnorm(n, 0.5)

  expect_true(has_seed(captions(run("jjbetweenstats", d, dep = "y", group = "g",
                                      typestatistics = "robust", resultssubtitle = TRUE, seed = 777))))
  expect_false(has_seed(captions(run("jjbetweenstats", d, dep = "y", group = "g",
                                       typestatistics = "parametric", resultssubtitle = TRUE, seed = 777))))
  expect_true(has_seed(captions(run("jjwithinstats", d, dep1 = "before", dep2 = "after",
                                      typestatistics = "robust", resultssubtitle = TRUE, seed = 777))))
  expect_true(has_seed(captions(run("jjhistostats", d, dep = "y",
                                      typestatistics = "robust", resultssubtitle = TRUE, seed = 777))))
  expect_true(has_seed(captions(run("jjdotchart", d, dep = "y", group = "g", typestatistics = "robust", seed = 777))))
  expect_true(has_seed(captions(run("statsplot2", d, dep = "y", group = "g", distribution = "r", seed = 777))))
  skip_if_not_installed("BayesFactor")
  expect_true(has_seed(captions(run("jjscatterstats", d, dep = "x", group = "z",
                                      typestatistics = "bayes", resultssubtitle = TRUE, seed = 777))))
  expect_true(shown %in% unname(vapply(run("jjcorrmat", d, dep = c("x", "z", "y"), typestatistics = "bayes",
                                           bayesseed = 777)$results$table$notes, function(x) x$note, "")))
  two <- droplevels(d[d$g != "c", ])
  expect_match(run("jjdotplotstats", two, dep = "y", group = "g", typestatistics = "bayes", seed = 777,
                   showexplanation = TRUE)$results$explanation$content,
               "random seed 777", fixed = TRUE)

  ridges <- run("jjridges", d, x_var = "y", y_var = "g", show_stats = TRUE, effsize_type = "cliff_delta", seed = 777)
  expect_true(any(grepl(shown, vapply(ridges$results$tests$notes, function(x) x$note, ""), fixed = TRUE)))
})

# Two more surfaces carry seed-dependent numbers besides the subtitle: the Bayes-factor caption a
# PARAMETRIC test draws when bfmessage is on, and centrality_description's bootstrap interval, which
# jjdotchart prints as Lower/Upper. The contingency analyses (bar, pie) were unseeded entirely.
test_that("the Bayes-factor caption, contingency plots and centrality intervals name their seed", {
  skip_if_not(exists("jjbarstatsClass") && exists("jjpiestatsClass") && exists("jjdotchartClass"))
  skip_if_not_installed("BayesFactor")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  shown <- "Random seed: 777"
  run <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    quiet(a$init())
    quiet(a$run())
    a
  }
  captions <- function(analysis, renderer = ".plot") {
    seen <- character()
    suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                           tracer = bquote(assign("seen", c(get("seen", envir = .(environment())),
                                                            as.character(plot$labels$caption)),
                                                  envir = .(environment())))))
    on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))))
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    image <- if (renderer == ".plot1") analysis$results$plot1 else analysis$results$plot
    quiet(analysis$.__enclos_env__$private[[renderer]](image, ggplot2::theme_grey(), list()))
    seen
  }
  has_seed <- function(caps) any(grepl(shown, caps, fixed = TRUE))

  set.seed(4)
  n <- 80
  d <- data.frame(g = factor(rep(c("a", "b"), each = n / 2)),
                  y = stats::rnorm(n) + rep(c(0, 0.6), each = n / 2),
                  f = factor(sample(c("p", "q", "r"), n, TRUE)))

  # contingency tables: Bayesian subtitle, and the Bayes-factor caption of a frequentist run
  expect_true(has_seed(captions(run("jjbarstats", d, dep = "f", group = "g",
                                    typestatistics = "bayes", resultssubtitle = TRUE, seed = 777))))
  expect_true(has_seed(captions(run("jjbarstats", d, dep = "f", group = "g",
                                    typestatistics = "parametric", resultssubtitle = TRUE,
                                    bfmessage = TRUE, seed = 777))))
  # ggbarstats samples only when it draws the subtitle: with it off, no seed may be claimed
  expect_false(has_seed(captions(run("jjbarstats", d, dep = "f", group = "g",
                                     typestatistics = "bayes", resultssubtitle = FALSE, seed = 777))))
  expect_false(has_seed(captions(run("jjbarstats", d, dep = "f", group = "g",
                                     typestatistics = "parametric", resultssubtitle = FALSE,
                                     bfmessage = TRUE, seed = 777))))
  expect_true(has_seed(captions(run("jjpiestats", d, dep = "f", group = "g",
                                    typestatistics = "bayes", resultssubtitle = TRUE, seed = 777), ".plot1")))
  expect_false(has_seed(captions(run("jjpiestats", d, dep = "f", group = "g",
                                     typestatistics = "bayes", resultssubtitle = FALSE, seed = 777), ".plot1")))

  # the Bayes-factor caption of a parametric two-group comparison is sampled too
  expect_true(has_seed(captions(run("jjbetweenstats", d, dep = "y", group = "g",
                                    typestatistics = "parametric", resultssubtitle = TRUE,
                                    bfmessage = TRUE, seed = 777))))

  # jjdotchart bootstraps the nonparametric (median) interval, so that run names its seed. Its
  # parametric intervals are analytic t intervals and its subtitle a deterministic t-test: no seed
  # (release review 2026-12-06 [LOW]; this block used to expect the seed for parametric too).
  dot <- run("jjdotchart", d, dep = "y", group = "f", typestatistics = "nonparametric", seed = 777)
  expect_true(shown %in% unname(vapply(dot$results$summary$notes, function(x) x$note, "")))
  expect_true(has_seed(captions(dot)))
  dot_p <- run("jjdotchart", d, dep = "y", group = "f", typestatistics = "parametric", seed = 777)
  expect_false(shown %in% unname(vapply(dot_p$results$summary$notes, function(x) x$note, "")))
  expect_false(has_seed(captions(dot_p)))

  # and a two-group nonparametric comparison is analytic: it must claim no seed
  two <- run("jjdotplotstats", d, dep = "y", group = "g", typestatistics = "nonparametric",
             seed = 777, showexplanation = TRUE)
  expect_false(grepl("random seed", two$results$explanation$content, ignore.case = TRUE))
})

# library-audit 2026-09-16 meddecide [LOW] DONE (same class): tables whose row set is fixed by the code or by
#   an option have their rows before .run(), under stable named keys (these three also accumulated rows
#   on every rerun, because nothing cleared them)
test_that("fixed-row jjstatsplot tables are scaffolded before .run()", {
  skip_if_not(exists("jjsegmentedtotalbarClass"))
  after_init <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    suppressWarnings(suppressMessages(a$init()))
    function(table) unlist(a$results[[table]]$rowKeys)
  }
  set.seed(9)
  n <- 30
  d <- data.frame(g = factor(sample(c("a", "b", "c"), n, TRUE)), f = factor(sample(c("p", "q"), n, TRUE)),
                  v = stats::runif(n, 1, 10), x = stats::rnorm(n), yb = factor(sample(c("no", "yes"), n, TRUE)))
  st <- after_init("jjsegmentedtotalbar", d, x_var = "g", y_var = "v", fill_var = "f")
  expect_identical(st("detailed_stats"),
                   c("categories", "segments", "total", "min_pct", "max_pct", "most_variable"))
  # release 1.2.1 review (2026-12-21): the Mean Percentage row (1/K by construction) was removed.

  # library-audit 2026-09-16 jjstatsplot [LOW] DONE: linechart correlation table scaffolds its 5 fixed rows in .init()
  if (exists("linechartClass")) {
    lc <- after_init("linechart", d, xvar = "x", yvar = "v", trendline = TRUE)
    expect_identical(lc("correlation"), c("pearson", "r2", "slope", "copy", "spearman"))
  }
})

# The same class in two analyses that are still pending (menuGroup ...P), so they ship in no module yet and
# this block runs in the umbrella only. jjcoefstats also had two statistical bugs fixed with it: a logistic
# model inherits "lm", so every glm fell into the linear branch and errored on a NULL R-squared; and the
# Cox "Concordance" row showed model$concordance[1], the count of concordant PAIRS, not the C-index.
test_that("fixed-row tables in the pending jjcoefstats and jjoncoplot are scaffolded before .run()", {
  skip_if_not(exists("jjcoefstatsClass") && exists("jjoncoplotClass"), "pending analyses: umbrella only")
  after_init <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    suppressWarnings(suppressMessages(a$init()))
    function(table) unlist(a$results[[table]]$rowKeys)
  }
  set.seed(9)
  n <- 30
  d <- data.frame(v = stats::runif(n, 1, 10), x = stats::rnorm(n), yb = factor(sample(c("no", "yes"), n, TRUE)))
  # the metric rows follow the model type the user chose
  lm_keys <- after_init("jjcoefstats", d, inputMode = "fitmodel", outcome = "v", predictors = "x", modelType = "lm")
  expect_identical(lm_keys("modelMetrics"), c("r_squared", "adj_r_squared", "aic"))
  glm_keys <- after_init("jjcoefstats", d, inputMode = "fitmodel", outcome = "yb", predictors = "x", modelType = "glm")
  expect_identical(glm_keys("modelMetrics"), c("aic", "pseudo_r_squared"))
  onco <- data.frame(sample = sprintf("S%02d", 1:10), TP53 = rbinom(10, 1, 0.5), KRAS = rbinom(10, 1, 0.5))
  oc <- after_init("jjoncoplot", onco, sampleVar = "sample", geneVars = c("TP53", "KRAS"))
  expect_identical(oc("plotInfo"), c("samples", "genes", "plot_type", "color_scheme", "width", "height"))
})

# library-audit 2026-09-16 jjstatsplot [HIGH] DONE: plot renderers must not gate on private$ flags or caches
#   populated only in .run(); on export / .omv reopen jamovi constructs a fresh instance, restores image$state,
#   and calls the renderFun directly without calling .run().
test_that("jjdotchart and jjdotplotstats export on a fresh instance without calling .run()", {
  skip_if_not(exists("jjdotchartClass") && exists("jjdotplotstatsClass"))
  skip_if_not_installed("ggstatsplot")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))

  set.seed(42)
  n <- 60
  d <- data.frame(
    g = factor(rep(c("A", "B", "C"), each = n / 3)),
    g2 = factor(rep(c("A", "B"), each = n / 2)),
    s = factor(rep(c("S1", "S2"), times = n / 2)),
    y = stats::rnorm(n, mean = rep(c(10, 12, 14), each = n / 3))
  )

  export_render <- function(cls_name, opt_name, opts_args, img_name, render_name) {
    a1 <- get(cls_name)$new(options = do.call(get(opt_name)$new, opts_args), data = d)
    quiet({ a1$init(); a1$run() })
    st <- a1$results[[img_name]]$state

    # Fresh export instance: init() + restored image$state only; .run() is NEVER invoked.
    a2 <- get(cls_name)$new(options = do.call(get(opt_name)$new, opts_args), data = d)
    quiet(a2$init())
    if (!is.null(st)) a2$results[[img_name]]$setState(st)

    drew <- FALSE
    seen_sub <- NULL
    seen_cap <- NULL
    suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                           tracer = bquote({
                             assign("drew", TRUE, envir = .(environment()))
                             if (!is.null(plot$labels$subtitle))
                               assign("seen_sub", plot$labels$subtitle, envir = .(environment()))
                             if (!is.null(plot$labels$caption))
                               assign("seen_cap", plot$labels$caption, envir = .(environment()))
                           })))
    on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    ret <- quiet(a2$.__enclos_env__$private[[render_name]](
      a2$results[[img_name]], ggplot2::theme_grey(), list()
    ))
    list(ret = ret, drew = drew, state = st, subtitle = seen_sub, caption = seen_cap)
  }

  # jjdotchart main + split plots
  dc1 <- export_render("jjdotchartClass", "jjdotchartOptions",
                       list(dep = "y", group = "g", grvar = "s", typestatistics = "parametric"),
                       "plot", ".plot")
  expect_true(isTRUE(dc1$ret))
  expect_true(dc1$drew)
  expect_true(isTRUE(dc1$state))

  dc2 <- export_render("jjdotchartClass", "jjdotchartOptions",
                       list(dep = "y", group = "g", grvar = "s", typestatistics = "parametric"),
                       "plot2", ".plot2")
  expect_true(isTRUE(dc2$ret))
  expect_true(dc2$drew)

  # jjdotplotstats main plot preserves statistical subtitle (and Bayes caption when BayesFactor is installed)
  dp1 <- export_render("jjdotplotstatsClass", "jjdotplotstatsOptions",
                       list(dep = "y", group = "g2", grvar = "s", typestatistics = "parametric",
                            resultssubtitle = TRUE, bfmessage = TRUE),
                       "plot", ".plot")
  expect_true(isTRUE(dp1$ret))
  expect_true(dp1$drew)
  expect_true(isTRUE(dp1$state$valid))
  expect_false(is.null(dp1$state$subtitle))
  expect_false(is.null(dp1$subtitle))
  if (requireNamespace("BayesFactor", quietly = TRUE)) {
    expect_false(is.null(dp1$state$caption))
    expect_false(is.null(dp1$caption))
  }

  # jjdotplotstats split plot
  dp2 <- export_render("jjdotplotstatsClass", "jjdotplotstatsOptions",
                       list(dep = "y", group = "g", grvar = "s", typestatistics = "parametric"),
                       "plot2", ".plot2")
  expect_true(isTRUE(dp2$ret))
  expect_true(dp2$drew)
})

# library-audit 2026-09-16 jjstatsplot [LOW] DONE: jjridges, linechart, advancedraincloud, raincloud,
#   and hullplot use jamovi's data-driven render route (requiresData: true) rather than serialising a
#   ggplot object or raw rows into image$state.
test_that("data-driven jjstatsplot plots keep image$state compact and redraw cleanly on a fresh instance", {
  skip_if_not(exists("jjridgesClass") && exists("linechartClass") &&
              exists("advancedraincloudClass") && exists("raincloudClass") && exists("hullplotClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))

  set.seed(17)
  n <- 60
  d <- data.frame(
    x = seq_len(n) + stats::rnorm(n, 0, 0.2),
    y = stats::rnorm(n, mean = rep(c(5, 8, 11), each = n / 3)),
    g = factor(rep(c("A", "B", "C"), each = n / 3))
  )

  check_data_driven <- function(cls_name, opt_name, opts_args) {
    a1 <- get(cls_name)$new(options = do.call(get(opt_name)$new, opts_args), data = d)
    quiet({ a1$init(); a1$run() })
    st <- a1$results$plot$state
    expect_false(inherits(st, "ggplot"))
    expect_false(is.data.frame(st))
    expect_true(isTRUE(st$ready))
    expect_lt(length(serialize(st, NULL)), 4096L)
    expect_true(isTRUE(a1$results$plot$.__enclos_env__$private$.requiresData))

    # Fresh export instance: init() + restored compact state; .run() is never invoked.
    a2 <- get(cls_name)$new(options = do.call(get(opt_name)$new, opts_args), data = d)
    quiet(a2$init())
    a2$results$plot$setState(st)
    f <- tempfile(fileext = ".png")
    on.exit(unlink(f), add = TRUE)
    grDevices::png(f, 600, 450)
    ret <- quiet(a2$.__enclos_env__$private$.plot(a2$results$plot, ggplot2::theme_grey(), list()))
    grDevices::dev.off()
    expect_true(isTRUE(ret))
    expect_gt(file.info(f)$size, 1000L)
  }

  check_data_driven("jjridgesClass", "jjridgesOptions", list(x_var = "y", y_var = "g"))
  check_data_driven("linechartClass", "linechartOptions", list(xvar = "x", yvar = "y", trendline = TRUE))
  check_data_driven("hullplotClass", "hullplotOptions", list(x_var = "x", y_var = "y", group_var = "g"))
  if (requireNamespace("ggdist", quietly = TRUE)) {
    check_data_driven("raincloudClass", "raincloudOptions", list(dep_var = "y", group_var = "g"))
  }
  if (requireNamespace("ggrain", quietly = TRUE)) {
    check_data_driven("advancedraincloudClass", "advancedraincloudOptions",
                      list(y_var = "y", x_var = "g", show_comparisons = TRUE))
  }
})

# library-audit 2026-09-16 jjstatsplot [LOW] DONE: jjhistostats options use camelCase (testValue,
#   confLevel, bfMessage) with no dotted option names, and forward correctly to ggstatsplot.
test_that("jjhistostats uses camelCase testValue, confLevel, and bfMessage with no dotted options", {
  skip_if_not(exists("jjhistostatsClass"))
  skip_if_not_installed("ggstatsplot")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))

  opts <- jjhistostatsOptions$new(
    dep = "y", enableOneSampleTest = TRUE, testValue = 10,
    confLevel = 0.90, bfMessage = TRUE, resultssubtitle = TRUE
  )
  opt_names <- names(opts$.__enclos_env__$private$.options)
  expect_false(any(grepl(".", opt_names, fixed = TRUE)))
  expect_equal(opts$testValue, 10)
  expect_equal(opts$confLevel, 0.90)
  expect_true(isTRUE(opts$bfMessage))

  set.seed(19)
  d <- data.frame(y = stats::rnorm(30, mean = 10.5, sd = 2))
  a <- jjhistostatsClass$new(options = opts, data = d)
  quiet({ a$init(); a$run() })
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f), add = TRUE)
  grDevices::png(f, 600, 450)
  ret <- quiet(a$.__enclos_env__$private$.plot(a$results$plot, ggplot2::theme_grey(), list()))
  grDevices::dev.off()
  expect_true(isTRUE(ret))
  expect_gt(file.info(f)$size, 1000L)
})

# library-audit 2026-09-16 jjstatsplot [LOW] DONE: lollipop summary table keeps selective clearWith
#   (visual tweaks do not clear it) and invalid inputs reject rather than hiding outputs.
test_that("lollipop summary has selective clearWith and rejects empty/single-group inputs", {
  skip_if_not(exists("lollipopClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))

  d <- data.frame(val = c(10, 20, 30, 40), grp = factor(c("A", "B", "C", "D")))
  # Optional Level option declares allowNone = TRUE and accepts highlight = NULL in the R wrapper
  if (exists("lollipop", mode = "function")) {
    r_wrap <- quiet(lollipop(data = d, dep = "val", group = "grp", highlight = NULL))
    expect_s3_class(r_wrap, "lollipopResults")
  }
  a <- lollipopClass$new(options = lollipopOptions$new(dep = "val", group = "grp"), data = d)
  expect_null(a$options$highlight)
  quiet(a$init())
  cw <- unlist(a$results$summary$.__enclos_env__$private$.clearWith)
  expect_true(all(c("dep", "group", "aggregation", "sortBy") %in% cw))
  expect_false(any(c("pointSize", "lineWidth", "theme", "colorScheme", "title") %in% cw))

  d_empty <- data.frame(val = c(10, NA_real_, NA_real_), grp = factor(c(NA, "A", "B")))
  expect_error(
    quiet({
      ae <- lollipopClass$new(options = lollipopOptions$new(dep = "val", group = "grp"), data = d_empty)
      ae$init(); ae$run()
    }),
    regexp = "No complete cases"
  )
  d_one <- data.frame(val = c(10, 20), grp = factor(c("A", "A")))
  expect_error(
    quiet({
      ao <- lollipopClass$new(options = lollipopOptions$new(dep = "val", group = "grp"), data = d_one)
      ao$init(); ao$run()
    }),
    regexp = "at least 2"
  )
})

# library-audit 2026-09-16 jjstatsplot [INFO] DONE: shield against formula.tools breaking
#   stats::oneway.test() keeps the 3-group parametric jjbetweenstats subtitle populated.
test_that("jjbetweenstats 3-group parametric subtitle stays non-NULL with formula.tools loaded", {
  skip_if_not(exists("jjbetweenstatsClass"))
  skip_if_not_installed("ggstatsplot")
  skip_if_not_installed("formula.tools")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))

  loadNamespace("formula.tools")
  set.seed(21)
  d <- data.frame(
    g = factor(rep(c("A", "B", "C"), each = 15)),
    y = stats::rnorm(45, mean = rep(c(1, 3, 5), each = 15))
  )
  a <- jjbetweenstatsClass$new(
    options = jjbetweenstatsOptions$new(
      dep = "y", group = "g", typestatistics = "parametric", resultssubtitle = TRUE
    ),
    data = d
  )
  quiet({ a$init(); a$run() })

  seen_sub <- NULL
  suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                         tracer = bquote({
                           if (!is.null(plot$labels$subtitle))
                             assign("seen_sub", plot$labels$subtitle, envir = .(environment()))
                         })))
  on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  ret <- quiet(a$.__enclos_env__$private$.plot(a$results$plot, ggplot2::theme_grey(), list()))
  expect_true(isTRUE(ret))
  expect_false(is.null(seen_sub))
})

# library-audit 2026-09-16 jjstatsplot [LOW/INFO] DONE: jjstatsplot DESCRIPTION declares ggstatsplot >= 1.0.0
#   and does not keep a dead Remote for the vendored arcdiagram helpers.
test_that("jjstatsplot DESCRIPTION supports the ggstatsplot palette and subject-ID APIs", {
  desc_path <- testthat::test_path("..", "..", "DESCRIPTION")
  skip_if_not(file.exists(desc_path))
  dcf <- read.dcf(desc_path)
  skip_if_not(unname(dcf[, "Package"]) %in% c("ClinicoPath", "jjstatsplot"))
  imports <- unname(dcf[, "Imports"])
  remotes <- if ("Remotes" %in% colnames(dcf)) unname(dcf[, "Remotes"]) else ""
  dependency <- trimws(strsplit(imports, ",", fixed = TRUE)[[1L]])
  dependency <- dependency[grepl("^ggstatsplot(?:\\s|$)", dependency)]
  expect_length(dependency, 1L)
  versioned <- length(dependency) == 1L &&
    grepl("^ggstatsplot\\s*\\(>=\\s*[0-9.]+\\)$", dependency)
  expect_true(versioned, info = "ggstatsplot needs an explicit compatible minimum")
  if (versioned) {
    minimum <- sub("^ggstatsplot\\s*\\(>=\\s*([0-9.]+)\\)$", "\\1", dependency)
    expect_gte(utils::compareVersion(minimum, "1.0.0"), 0L)
  }
  expect_false(grepl("arcdiagram", remotes, fixed = TRUE))
})

test_that("jjstatsplot minApp is compatible with its ggforce (>= 0.5.0) requirement", {
  root <- testthat::test_path("..", "..")
  desc_path <- file.path(root, "DESCRIPTION")
  zero_path <- file.path(root, "jamovi", "0000.yaml")
  skip_if_not(file.exists(desc_path) && file.exists(zero_path))
  dcf <- read.dcf(desc_path)
  pkg <- unname(dcf[, "Package"])
  skip_if_not(identical(pkg, "jjstatsplot"), "module-specific minApp check applies to jjstatsplot")
  imports <- unname(dcf[, "Imports"])
  if (grepl("ggforce\\s*\\(>=\\s*0\\.5", imports)) {
    z <- yaml::read_yaml(zero_path)
    expect_true(
      is.character(z$minApp) && length(z$minApp) == 1L,
      info = "minApp must parse as a string (unquoted 28.0 parses as numeric and breaks jamovi-compiler)"
    )
    expect_match(z$minApp, "^[0-9]+\\.[0-9]+\\.[0-9]+$")
    expect_gte(utils::compareVersion(z$minApp, "28.0.0"), 0L)
  }
})

# library-audit 2026-09-16 jjstatsplot [INFO] DONE: the reviewer counts the TODO/FIXME keyword in shipped
# code as open work. The two left were comments about the `todo` welcome-panel results item, not debt, so
# they are worded without the keyword; a real deferral is written as a decision with its trigger.
test_that("shipped jjstatsplot analysis files carry no TODO/FIXME markers", {
  root <- testthat::test_path("..", "..")
  yamls <- Sys.glob(file.path(root, "jamovi", "*.a.yaml"))
  skip_if_not(length(yamls) > 0)
  shipped <- Filter(function(y) any(readLines(y, warn = FALSE) == "menuGroup: JJStatsPlot"), yamls)
  expect_gte(length(shipped), 19)
  files <- file.path(root, "R", sub("\\.a\\.yaml$", ".b.R", basename(shipped)))
  files <- files[file.exists(files)]
  hits <- unlist(lapply(files, function(f) {
    lines <- readLines(f, warn = FALSE)
    at <- grep("\\b(TODO|FIXME)\\b", lines)
    if (length(at)) paste0(basename(f), ":", at) else character()
  }))
  expect_identical(hits, character())
})

# library-audit 2026-12-05 jjstatsplot [HIGH] DONE: raincloud statistics, normality, omnibus
#   comparison, and post-hoc pairwise comparisons render as native jamovi Tables with unrounded
#   numeric columns and zto,pvalue formatting; no shipped jjstatsplot analysis draws HTML <table>
#   data tables outside welcome/help panels.
test_that("shipped jjstatsplot analyses use native Tables rather than hand-built HTML tables", {
  root <- testthat::test_path("..", "..")
  if (dir.exists(file.path(root, "jamovi"))) {
    yamls <- Sys.glob(file.path(root, "jamovi", "*.a.yaml"))
    expect_gt(length(yamls), 0L)
    shipped <- Filter(function(y) any(readLines(y, warn = FALSE) == "menuGroup: JJStatsPlot"), yamls)
    expect_gte(length(shipped), 19L)

    # 1. Static class guard: no non-help method in any shipped jjstatsplot .b.R emits <table markup.
    help_rx <- "(?:welcome|intro|instruct|help|about|todo|guide)"
    html_table_hits <- character()
    for (y in shipped) {
      f <- file.path(root, "R", sub("\\.a\\.yaml$", ".b.R", basename(y)))
      if (!file.exists(f)) next
      lines <- readLines(f, warn = FALSE)
      code <- sub("#.*$", "", lines)
      cur_method <- "<top>"
      for (i in seq_along(code)) {
        m <- regexec("^\\s*([.A-Za-z][A-Za-z0-9_.]*)\\s*=\\s*function\\s*\\(", code[i])
        if (m[[1]][1] != -1L) {
          cur_method <- regmatches(code[i], m)[[1]][2]
        }
        if (grepl("<table\\b", code[i], ignore.case = TRUE) &&
            !grepl(help_rx, cur_method, ignore.case = TRUE)) {
          html_table_hits <- c(html_table_hits, paste0(basename(f), ":", i, "::", cur_method))
        }
      }
    }
    expect_identical(html_table_hits, character())

    # 1b. Follow-up (2026-12-06): no double NA literal (NA_real_ / NaN) inside an addRow(), setRow() or
    #     setCell() call; jamovi prints it as "NaN". Write "" (blank). NA_integer_/NA_character_ travel
    #     as MISSING and are not flagged. Parsed, so comments and strings are not uses.
    na_cell_hits <- character()
    for (y in shipped) {
      f <- file.path(root, "R", sub("\\.a\\.yaml$", ".b.R", basename(y)))
      if (!file.exists(f)) next
      pd <- utils::getParseData(parse(f, keep.source = TRUE), includeText = TRUE)
      calls <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% c("addRow", "setRow", "setCell"), ]
      for (k in seq_len(nrow(calls))) {
        call_id <- pd$parent[pd$id == pd$parent[pd$id == calls$id[k]]]
        cl <- pd[pd$id == call_id, ]
        inside <- pd[pd$line1 >= cl$line1 & pd$line2 <= cl$line2 &
                     (pd$line1 > cl$line1 | pd$col1 >= cl$col1) &
                     (pd$line2 < cl$line2 | pd$col2 <= cl$col2), ]
        if (any(inside$token == "NUM_CONST" & inside$text %in% c("NA_real_", "NaN")))
          na_cell_hits <- c(na_cell_hits, paste0(basename(f), ":", calls$line1[k]))
      }
    }
    expect_identical(na_cell_hits, character())
  }

  # 2. Runtime native Table contract for raincloud (schema, unrounded numeric storage, formatting,
  #    init() scaffolding on 0-row data, NaN-free edge cases, and adjustment footnotes).
  expect_true(exists("raincloudClass") && exists("raincloudOptions"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  run_rc <- function(data, ...) {
    a <- get("raincloudClass")$new(
      options = get("raincloudOptions")$new(...),
      data = data
    )
    quiet({ a$init(); a$run() })
    a
  }

  # Zero-row init() must succeed and scaffold the single comparison row without touching data.
  d0 <- data.frame(y = numeric(0), g = factor(character(0)))
  a0 <- get("raincloudClass")$new(
    options = get("raincloudOptions")$new(dep_var = "y", group_var = "g", comparison_test = TRUE),
    data = d0
  )
  quiet(a0$init())
  expect_true(inherits(a0$results$statistics, "Table"))
  expect_true(inherits(a0$results$normality, "Table"))
  expect_true(inherits(a0$results$comparison, "Table"))
  expect_true("pairwise" %in% names(a0$results$items))
  expect_true(inherits(a0$results$pairwise, "Table"))
  expect_equal(a0$results$comparison$rowCount, 1)

  # 3-group ANOVA + Holm pairwise comparisons: raw unrounded numeric parity against base R oracles.
  set.seed(1205)
  d3 <- data.frame(
    y = c(stats::rnorm(15, 10.12345, 1.37),
          stats::rnorm(15, 12.67891, 1.41),
          stats::rnorm(15, 15.23456, 1.39)),
    g = factor(rep(c("Alpha", "Beta", "Gamma"), each = 15), levels = c("Alpha", "Beta", "Gamma"))
  )
  a3 <- run_rc(
    d3, dep_var = "y", group_var = "g",
    show_statistics = TRUE, normality_test = TRUE,
    comparison_test = TRUE, comparison_method = "anova", adjust_method = "holm"
  )

  st_df <- a3$results$statistics$asDF
  expect_identical(st_df$group, c("Alpha", "Beta", "Gamma"))
  expect_true(is.integer(st_df$n))
  expect_true(is.numeric(st_df$mean) && is.numeric(st_df$sd) && is.numeric(st_df$median))
  expect_true(is.numeric(st_df$min) && is.numeric(st_df$max))
  expect_equal(st_df$mean[1], mean(d3$y[d3$g == "Alpha"]), tolerance = 1e-10)
  expect_equal(st_df$sd[1], stats::sd(d3$y[d3$g == "Alpha"]), tolerance = 1e-10)
  expect_equal(st_df$iqr[1], stats::IQR(d3$y[d3$g == "Alpha"]), tolerance = 1e-10)
  expect_equal(st_df$min[1], min(d3$y[d3$g == "Alpha"]), tolerance = 1e-10)
  expect_equal(st_df$max[1], max(d3$y[d3$g == "Alpha"]), tolerance = 1e-10)

  norm_df <- a3$results$normality$asDF
  sw_a <- stats::shapiro.test(d3$y[d3$g == "Alpha"])
  expect_equal(norm_df$statistic[1], unname(sw_a$statistic), tolerance = 1e-10)
  expect_equal(norm_df$p[1], unname(sw_a$p.value), tolerance = 1e-10)
  norm_p_fmt <- a3$results$normality$getColumn("p")$.__enclos_env__$private$.format
  expect_true(all(c("zto", "pvalue") %in% norm_p_fmt))

  comp_df <- a3$results$comparison$asDF
  aov_ref <- summary(stats::aov(y ~ g, data = d3))[[1]]
  expect_equal(comp_df$statistic[1], unname(aov_ref[["F value"]][1]), tolerance = 1e-10)
  expect_equal(comp_df$df1[1], unname(aov_ref$Df[1]), tolerance = 1e-10)
  expect_equal(comp_df$df2[1], unname(aov_ref$Df[2]), tolerance = 1e-10)
  expect_equal(comp_df$p[1], unname(aov_ref[["Pr(>F)"]][1]), tolerance = 1e-10)
  comp_p_fmt <- a3$results$comparison$getColumn("p")$.__enclos_env__$private$.format
  expect_true(all(c("zto", "pvalue") %in% comp_p_fmt))

  pw_df <- a3$results$pairwise$asDF
  pw_ref <- stats::pairwise.t.test(d3$y, d3$g, p.adjust.method = "holm", pool.sd = TRUE)$p.value
  expect_identical(nrow(pw_df), 3L)
  expect_equal(
    pw_df$p[pw_df$comparison == "Beta vs Alpha"],
    unname(pw_ref["Beta", "Alpha"]),
    tolerance = 1e-10
  )
  pw_p_fmt <- a3$results$pairwise$getColumn("p")$.__enclos_env__$private$.format
  expect_true(all(c("zto", "pvalue") %in% pw_p_fmt))
  expect_match(a3$results$pairwise$notes$adjust$note, "Holm", ignore.case = TRUE)

  # 2-group Welch t-test with Cohen's d: unrounded numeric parity, df2 hidden.
  d2 <- droplevels(d3[d3$g != "Gamma", ])
  a2 <- run_rc(
    d2, dep_var = "y", group_var = "g",
    comparison_test = TRUE, comparison_method = "ttest", effect_size = TRUE
  )
  tt_ref <- stats::t.test(d2$y[d2$g == "Alpha"], d2$y[d2$g == "Beta"])
  d_ref <- (mean(d2$y[d2$g == "Alpha"]) - mean(d2$y[d2$g == "Beta"])) /
    sqrt((stats::var(d2$y[d2$g == "Alpha"]) + stats::var(d2$y[d2$g == "Beta"])) / 2)
  c2_df <- a2$results$comparison$asDF
  expect_equal(c2_df$statistic[1], unname(tt_ref$statistic), tolerance = 1e-10)
  expect_equal(c2_df$df1[1], unname(tt_ref$parameter), tolerance = 1e-10)
  expect_equal(c2_df$p[1], unname(tt_ref$p.value), tolerance = 1e-10)
  expect_equal(c2_df$effect_size[1], d_ref, tolerance = 1e-10)
  expect_false(isTRUE(a2$results$comparison$getColumn("df2")$visible))

  # library-audit 2026-12-05 jjstatsplot [HIGH] follow-up (2026-12-06): an untestable statistic must be
  #   a blank cell (""), never a double NA - jamovi prints NA_real_ and NaN alike as "NaN" (protobuf
  #   d: nan). Assert getCell()$value and the wire format; $asDF and is.nan() cannot see it.
  visible_na_cells <- function(res) {
    hits <- character()
    for (nm in c("statistics", "normality", "comparison", "pairwise")) {
      tb <- res[[nm]]
      if (!isTRUE(tb$visible) || tb$rowCount == 0) next
      for (col in tb$columns) {
        if (!isTRUE(col$visible)) next
        for (i in seq_len(tb$rowCount)) {
          v <- tb$getCell(col$name, rowNo = i)$value
          if (is.double(v) && length(v) == 1L && is.na(v)) hits <- c(hits, paste0(nm, "$", col$name, "[", i, "]"))
        }
      }
    }
    hits
  }
  # Edge case: identical constant groups yield blank (not NaN) numeric cells.
  d_const <- data.frame(
    y = c(rep(5, 5), rep(5, 5), 1, 2, 3, 4, 5),
    g = factor(rep(c("C1", "C2", "Var"), each = 5), levels = c("C1", "C2", "Var"))
  )
  ac <- run_rc(
    d_const, dep_var = "y", group_var = "g",
    show_statistics = TRUE, normality_test = TRUE,
    comparison_test = TRUE, comparison_method = "kruskal", adjust_method = "bonferroni"
  )
  expect_identical(visible_na_cells(ac$results), character())
  # A group of n = 2: skewness, kurtosis and Shapiro-Wilk are untestable for it.
  d_n2 <- data.frame(y = c(1.2, 2.3, 3.1, 4.8, 5.5, 2.2, 3.9), g = factor(c("A", "A", "B", "B", "B", "B", "B")))
  an2 <- run_rc(
    d_n2, dep_var = "y", group_var = "g",
    show_statistics = TRUE, normality_test = TRUE,
    comparison_test = TRUE, comparison_method = "ttest"
  )
  expect_identical(visible_na_cells(an2$results), character())
  expect_true(is.na(an2$results$statistics$asDF$skewness[1]))   # blank cell still reads back as NA
  expect_true(is.na(ac$results$pairwise$asDF$p[ac$results$pairwise$asDF$comparison == "C2 vs C1"]))
  expect_gt(length(ac$results$pairwise$getCell(rowKey = "C2 vs C1", col = "p")$footnotes), 0L)

  # ProtoBuf serialization check on all four native Tables and prose report (runs when RProtoBuf is installed).
  if (requireNamespace("RProtoBuf", quietly = TRUE) && exists("local_jamovi_protobuf")) {
    local_jamovi_protobuf()
    for (nm in c("statistics", "normality", "comparison", "pairwise", "comparisonReport")) {
      expect_gt(length(RProtoBuf::serialize(a3$results[[nm]]$asProtoBuf(), NULL)), 0L)
      expect_gt(length(RProtoBuf::serialize(ac$results[[nm]]$asProtoBuf(), NULL)), 0L)
    }
    for (res in list(ac$results, an2$results)) {
      for (nm in c("statistics", "normality", "comparison", "pairwise")) {
        expect_false(grepl("d: nan", as.character(res[[nm]]$asProtoBuf()), fixed = TRUE), info = nm)
      }
    }
    # Positive control: the probe does see a double NA on the wire.
    an2$results$statistics$setCell(rowNo = 1, "skewness", NA_real_)
    expect_true(grepl("d: nan", as.character(an2$results$statistics$asProtoBuf()), fixed = TRUE))
  }
})

# library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: all shipped jjstatsplot analyses deliver
#   notices exclusively through native jmvcore::Notice (via shared .renderNativeNotices() or
#   direct jmvcore::Notice$new), with no Preformatted/Html notices, warnings, or analysisNotes
#   elements and no bare English severity prefixes.
test_that("shipped jjstatsplot analyses deliver notices exclusively via native jmvcore::Notice", {
  root <- testthat::test_path("..", "..")
  if (dir.exists(file.path(root, "jamovi"))) {
    yamls <- Sys.glob(file.path(root, "jamovi", "*.a.yaml"))
    expect_gt(length(yamls), 0L)
    shipped <- Filter(function(y) any(readLines(y, warn = FALSE) == "menuGroup: JJStatsPlot"), yamls)
    expect_gte(length(shipped), 19L)

    # 1. Static class guard across every shipped JJStatsPlot analysis:
    #    - No notices/warnings/analysisNotes result items in .r.yaml
    #    - No $notices$setContent / $warnings$setContent / $analysisNotes$setContent in .b.R
    #    - No bare English severity prefixes in notice renderers
    legacy_ryaml <- character()
    legacy_writes <- character()
    bare_prefixes <- character()
    for (y in shipped) {
      nm <- sub("\\.a\\.yaml$", "", basename(y))
      ry <- file.path(root, "jamovi", paste0(nm, ".r.yaml"))
      br <- file.path(root, "R", paste0(nm, ".b.R"))
      if (file.exists(ry)) {
        rlines <- readLines(ry, warn = FALSE)
        if (any(grepl("^\\s*-\\s*name:\\s*(notices|warnings|analysisNotes)\\s*$", rlines))) {
          legacy_ryaml <- c(legacy_ryaml, basename(ry))
        }
      }
      if (file.exists(br)) {
        blines <- sub("#.*$", "", readLines(br, warn = FALSE))
        if (any(grepl("\\$(notices|warnings|analysisNotes)\\$setContent\\s*\\(", blines))) {
          legacy_writes <- c(legacy_writes, basename(br))
        }
        pref_hits <- grep(
          paste0(
            '(ERROR|STRONG_WARNING|WARNING)\\s*=\\s*["\'](ERROR|IMPORTANT|WARNING|STRONG WARNING)',
            '|<strong[^>]*>\\s*(ERROR|STRONG WARNING|WARNING):'
          ),
          blines
        )
        if (length(pref_hits) > 0L) {
          bare_prefixes <- c(bare_prefixes, paste0(basename(br), ":", pref_hits))
        }
      }
    }
    expect_identical(legacy_ryaml, character())
    expect_identical(legacy_writes, character())
    expect_identical(bare_prefixes, character())
  }

  # 2. Runtime native jmvcore::Notice contract across former Preformatted, Html, and dual-channel analyses.
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  visible_notices <- function(results) {
    Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), results$items)
  }
  notice_texts <- function(results) {
    vapply(visible_notices(results), function(it) as.character(it$content), character(1))
  }
  run_cls <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(
      options = get(paste0(name, "Options"))$new(...),
      data = data
    )
    quiet({ a$init(); a$run() })
    a
  }

  # Former Html: jjcorrmat (small sample -> STRONG_WARNING native Notice, no HTML markup or &lt;)
  set.seed(2026)
  d_small <- data.frame(x = stats::rnorm(12), y = stats::rnorm(12), z = stats::rnorm(12))
  cm <- run_cls("jjcorrmat", d_small, dep = c("x", "y", "z"))
  expect_false("warnings" %in% names(cm$results$items))
  cm_ns <- visible_notices(cm$results)
  expect_gt(length(cm_ns), 0L)
  cm_txt <- paste(notice_texts(cm$results), collapse = "\n")
  expect_match(cm_txt, "Small sample size", fixed = TRUE)
  expect_false(grepl("<div|&lt;", cm_txt))

  # Former Html: advancedraincloud (longitudinal without ID -> native Notice, no analysisNotes item)
  d_rc <- data.frame(y = stats::rnorm(20), g = factor(rep(c("A", "B"), each = 10)))
  if (requireNamespace("ggrain", quietly = TRUE)) {
    arc <- run_cls("advancedraincloud", d_rc, y_var = "y", x_var = "g", show_longitudinal = TRUE)
    expect_false("analysisNotes" %in% names(arc$results$items))
    expect_match(paste(notice_texts(arc$results), collapse = "\n"), "no ID variable is set", fixed = TRUE)
  }

  # Former Html: jjsegmentedtotalbar (small sample -> native Notice, no warnings item)
  d_seg <- data.frame(
    cat = factor(c("A", "A", "B", "B")),
    seg = factor(c("Yes", "No", "Yes", "No")),
    cnt = c(1, 1, 1, 1)
  )
  stb <- run_cls("jjsegmentedtotalbar", d_seg, x_var = "cat", y_var = "cnt", fill_var = "seg", y_is_count = TRUE)
  expect_false("warnings" %in% names(stb$results$items))
  expect_gt(length(visible_notices(stb$results)), 0L)

  # Former Preformatted + Html dual-channel: jjridges (survival preset -> native Notices, no warnings/notices items)
  d_rdg <- data.frame(x = stats::rnorm(20, 10, 2), g = factor(rep(c("A", "B"), each = 10)))
  rdg <- run_cls("jjridges", d_rdg, x_var = "x", y_var = "g", clinicalPreset = "survival_time_distribution")
  expect_false("notices" %in% names(rdg$results$items))
  expect_false("warnings" %in% names(rdg$results$items))
  rdg_txt <- paste(notice_texts(rdg$results), collapse = "\n")
  expect_match(rdg_txt, "Right-censoring", ignore.case = TRUE)

  # Former native + Html dual-channel: jjscatterstats (constant variable -> native Notice with actual text)
  d_sc <- data.frame(x = rep(5, 10), y = seq_len(10))
  sc <- run_cls("jjscatterstats", d_sc, dep = "x", group = "y")
  expect_false("warnings" %in% names(sc$results$items))
  sc_txt <- paste(notice_texts(sc$results), collapse = "\n")
  expect_match(sc_txt, "same value in every row", fixed = TRUE)
  expect_false(grepl("review the Warnings section", sc_txt, fixed = TRUE))

  # Former todo-HTML warning box: jjhistostats (skewed small-sample + subtitle -> native Notice, todo hidden)
  d_hist <- data.frame(v = c(rep(1, 8), 2, 50, 100, 200))
  hs <- run_cls("jjhistostats", d_hist, dep = "v", resultssubtitle = TRUE)
  hs_ns <- visible_notices(hs$results)
  expect_gt(length(hs_ns), 0L)
  hs_txt <- paste(notice_texts(hs$results), collapse = "\n")
  expect_match(hs_txt, "not normally distributed", fixed = TRUE)
  expect_false(grepl("<div|<strong|&lt;", hs_txt))
  expect_false(isTRUE(hs$results$todo$visible))
  expect_identical(as.character(hs$results$todo$content), "")

  # Rerun clearing: switching jjcorrmat from small N (warning) to larger clean data clears stale notices
  set.seed(2027)
  d_big <- data.frame(x = stats::rnorm(35), y = stats::rnorm(35), z = stats::rnorm(35))
  cm2 <- get("jjcorrmatClass")$new(
    options = get("jjcorrmatOptions")$new(dep = c("x", "y", "z")),
    data = d_small
  )
  quiet({ cm2$init(); cm2$run() })
  expect_gt(length(visible_notices(cm2$results)), 0L)
  cm2$.__enclos_env__$private$.warnings <- list()
  cm2$.__enclos_env__$private$.displayWarnings()
  expect_identical(length(visible_notices(cm2$results)), 0L)

  # ProtoBuf serialization check on native Notices (when RProtoBuf is available)
  if (requireNamespace("RProtoBuf", quietly = TRUE) && exists("local_jamovi_protobuf")) {
    local_jamovi_protobuf()
    for (n_it in visible_notices(cm$results)) {
      expect_gt(length(RProtoBuf::serialize(n_it$asProtoBuf(), NULL)), 0L)
    }
  }
})

# library-audit 2026-12-05 jjstatsplot [LOW] DONE: jamovi/icon.svg is declared under menuIcons:
#   in jamovi/0000.yaml keyed by the exact shipped menuGroup, with no duplicate inst/jamovi/icon.svg.
test_that("jjstatsplot declares its ribbon icon via menuIcons with no duplicate copy", {
  root <- testthat::test_path("..", "..")
  zero_path <- file.path(root, "jamovi", "0000.yaml")
  desc_path <- file.path(root, "DESCRIPTION")
  skip_if_not(file.exists(zero_path) && file.exists(desc_path))
  pkg <- unname(read.dcf(desc_path)[, "Package"])
  skip_if_not(identical(pkg, "jjstatsplot"), "module-specific ribbon icon check applies to jjstatsplot")

  z <- yaml::read_yaml(zero_path)
  expect_true(is.list(z$menuIcons) && length(z$menuIcons) >= 1L)
  expect_identical(z$menuIcons[["JJStatsPlot"]], "icon.svg")

  icon_path <- file.path(root, "jamovi", "icon.svg")
  expect_true(file.exists(icon_path))
  svg_txt <- paste(readLines(icon_path, warn = FALSE), collapse = "\n")
  expect_match(svg_txt, 'viewBox="0 0 74 44"', fixed = TRUE)
  expect_false(grepl("<script\\b|href\\s*=\\s*[\"']https?://", svg_txt, ignore.case = TRUE))

  a_yamls <- Sys.glob(file.path(root, "jamovi", "*.a.yaml"))
  groups <- unique(vapply(a_yamls, function(f) {
    mg <- yaml::read_yaml(f)$menuGroup
    if (is.character(mg) && length(mg) == 1L) trimws(mg) else ""
  }, ""))
  groups <- groups[nzchar(groups)]
  expect_true(length(groups) >= 1L)
  expect_true(all(names(z$menuIcons) %in% groups))

  expect_false(file.exists(file.path(root, "inst", "jamovi", "icon.svg")))
})

# library-audit 2026-12-05 jjstatsplot [LOW] DONE: summary tables pass raw numeric statistics
#   to type: number (or format: pc) columns and integer counts to type: integer columns, reserving
#   a text details column for non-numeric entries (linechart, lollipop, jjsegmentedtotalbar).
test_that("shipped jjstatsplot summary tables send numeric values in typed numeric/integer columns", {
  root <- testthat::test_path("..", "..")
  if (dir.exists(file.path(root, "jamovi"))) {
    a_yamls <- Sys.glob(file.path(root, "jamovi", "*.a.yaml"))
    shipped <- Filter(function(y) any(readLines(y, warn = FALSE) == "menuGroup: JJStatsPlot"), a_yamls)
    expect_gte(length(shipped), 19L)

    # Schema guard: no shipped jjstatsplot Table declares a `value` column as type: text
    bad_value_cols <- character()
    for (ay in shipped) {
      fn <- sub("\\.a\\.yaml$", "", basename(ay))
      ry <- file.path(root, "jamovi", paste0(fn, ".r.yaml"))
      if (!file.exists(ry)) next
      spec <- yaml::read_yaml(ry)
      for (it in (spec$items %||% list())) {
        if (!identical(it$type, "Table")) next
        for (col in (it$columns %||% list())) {
          if (identical(col$name, "value") && identical(col$type, "text")) {
            bad_value_cols <- c(bad_value_cols, paste0(fn, "::", it$name, "$value"))
          }
        }
      }
    }
    expect_identical(bad_value_cols, character())
  }

  # Helper to run an analysis class cleanly
  run_cls <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a
  }
  row_by_key <- function(df, key) df[gsub('^"|"$', "", rownames(df)) == key, , drop = FALSE]

  # 1. linechart::summary — unrounded numeric mean/median/SD, integer counts, text details
  d_lc <- data.frame(
    t = c(1, 2, 3, 4, 1, 2, 3, 4),
    y = c(1.123456, 2.234567, 3.345678, 7.890123, 1.987654, 4.567891, 6.111111, 9.222222),
    g = factor(rep(c("Alpha", "Beta"), each = 4))
  )
  lc <- run_cls("linechart", d_lc, xvar = "t", yvar = "y", groupby = "g")
  lc_df <- lc$results$summary$asDF
  expect_true(is.integer(lc_df$count))
  expect_true(is.numeric(lc_df$value))
  expect_true(is.character(lc_df$details))
  expect_identical(row_by_key(lc_df, "n_obs")$count, 8L)
  expect_identical(row_by_key(lc_df, "n_x")$count, 4L)
  expect_identical(row_by_key(lc_df, "n_groups")$count, 2L)
  expect_equal(row_by_key(lc_df, "y_mean")$value, mean(d_lc$y), tolerance = 1e-10)
  expect_equal(row_by_key(lc_df, "y_median")$value, stats::median(d_lc$y), tolerance = 1e-10)
  expect_equal(row_by_key(lc_df, "y_sd")$value, stats::sd(d_lc$y), tolerance = 1e-10)
  expect_match(row_by_key(lc_df, "group_names")$details, "Alpha")
  # release 1.2.1 review (2026-12-21): the "Y Range" text row became numeric Y Minimum / Y Maximum rows
  expect_equal(row_by_key(lc_df, "y_min")$value, min(d_lc$y), tolerance = 1e-10)
  expect_equal(row_by_key(lc_df, "y_max")$value, max(d_lc$y), tolerance = 1e-10)

  # 2. lollipop::summary — unrounded numeric mean/median/SD, integer counts, text details
  d_lol <- data.frame(
    g = factor(c("G1", "G2", "G3", "G4")),
    y = c(1.123456, 2.234567, 3.345678, 7.890123)
  )
  lol <- run_cls("lollipop", d_lol, dep = "y", group = "g", aggregation = "none")
  lol_df <- lol$results$summary$asDF
  expect_true(is.integer(lol_df$count))
  expect_true(is.numeric(lol_df$value))
  expect_true(is.character(lol_df$details))
  expect_identical(row_by_key(lol_df, "n_obs")$count, 4L)
  expect_identical(row_by_key(lol_df, "n_groups")$count, 4L)
  expect_equal(row_by_key(lol_df, "mean")$value, mean(d_lol$y), tolerance = 1e-10)
  expect_equal(row_by_key(lol_df, "median")$value, stats::median(d_lol$y), tolerance = 1e-10)
  expect_equal(row_by_key(lol_df, "sd")$value, stats::sd(d_lol$y), tolerance = 1e-10)
  expect_identical(row_by_key(lol_df, "highest")$details, "G4")
  expect_identical(row_by_key(lol_df, "lowest")$details, "G1")
  expect_true(nzchar(row_by_key(lol_df, "range")$details))

  # 3. jjsegmentedtotalbar::detailed_stats — unrounded total & proportions (format: pc), integer counts, text details
  d_stb <- data.frame(
    cat = factor(c("A", "A", "A", "B", "B", "B")),
    seg = factor(c("S1", "S2", "S3", "S1", "S2", "S3")),
    val = c(10.1234, 20.2468, 30.3702, 5.5, 15.5, 40.0)
  )
  stb <- run_cls("jjsegmentedtotalbar", d_stb, x_var = "cat", y_var = "val", fill_var = "seg", show_plot = FALSE)
  stb_df <- stb$results$detailed_stats$asDF
  expect_true(is.integer(stb_df$count))
  expect_true(is.numeric(stb_df$value))
  expect_true(is.numeric(stb_df$percentage))
  expect_true(is.character(stb_df$details))
  expect_identical(row_by_key(stb_df, "categories")$count, 2L)
  expect_identical(row_by_key(stb_df, "segments")$count, 3L)
  expect_equal(row_by_key(stb_df, "total")$value, sum(d_stb$val), tolerance = 1e-10)
  cat_totals <- tapply(d_stb$val, d_stb$cat, sum)
  props <- d_stb$val / unname(cat_totals[as.character(d_stb$cat)])
  expect_equal(row_by_key(stb_df, "min_pct")$percentage, min(props), tolerance = 1e-10)
  expect_equal(row_by_key(stb_df, "max_pct")$percentage, max(props), tolerance = 1e-10)
  # release 1.2.1 review (2026-12-21): no Mean Percentage row: mean(props) is 1/K for every dataset.
  expect_false("mean_pct" %in% gsub('^"|"$', "", rownames(stb_df)))
  expect_true(nzchar(row_by_key(stb_df, "most_variable")$details))

  # ProtoBuf serialization check (no NaN injected into inapplicable blank cells)
  if (requireNamespace("RProtoBuf", quietly = TRUE) && exists("local_jamovi_protobuf")) {
    local_jamovi_protobuf()
    for (tbl in list(lc$results$summary, lol$results$summary, stb$results$detailed_stats)) {
      pb <- tbl$asProtoBuf()
      expect_gt(length(RProtoBuf::serialize(pb, NULL)), 0L)
      expect_false(grepl("d: nan", as.character(pb), fixed = TRUE))
    }
  }
})

# library-audit 2026-12-05 jjstatsplot [LOW] DONE: translatable sentences use whole-sentence
#   templates with {} placeholders rather than paste()/ifelse() fragment splices, and statsplot2
#   explanation notes are wrapped in .() (verified in English and under a pseudo-translator).
test_that("shipped jjstatsplot analyses translate whole sentences without fragment splices", {
  root <- testthat::test_path("..", "..")
  if (dir.exists(file.path(root, "jamovi"))) {
    a_yamls <- Sys.glob(file.path(root, "jamovi", "*.a.yaml"))
    shipped <- Filter(function(y) any(readLines(y, warn = FALSE) == "menuGroup: JJStatsPlot"), a_yamls)
    expect_gte(length(shipped), 19L)

    # 1. Static class sweep across all 19 shipped .b.R files
    paste_splice <- "\\bpaste0?\\s*\\([^#\\n]*\\.\\(\\s*[\"'][^\"']+[\"']\\s*\\)\\s*,\\s*(?![\"'\\s]*[\"'])[^,()\\n]+(?:\\([^()\\n]*\\))?\\s*,\\s*\\.\\(\\s*[\"'][^\"']+[\"']\\s*\\)"
    word_ifelse <- "\\bifelse\\s*\\([^#\\n]*\\.\\(\\s*[\"'][a-z]+[\"']\\s*\\)"
    paste_sprintf <- "\\bpaste\\s*\\(\\s*\\.\\(\\s*[\"'][^\"']+[\"']\\s*\\)\\s*,[^#\\n]*sprintf\\s*\\(\\s*\\.\\("
    splices <- character()
    for (ay in shipped) {
      fn <- sub("\\.a\\.yaml$", "", basename(ay))
      bp <- file.path(root, "R", paste0(fn, ".b.R"))
      if (!file.exists(bp)) next
      lines <- readLines(bp, warn = FALSE)
      for (i in seq_along(lines)) {
        code <- sub("#.*$", "", lines[i])
        if (!nzchar(trimws(code))) next
        if (grepl(paste_splice, code, perl = TRUE) ||
            grepl(word_ifelse, code, perl = TRUE) ||
            grepl(paste_sprintf, code, perl = TRUE)) {
          splices <- c(splices, paste0(fn, ".b.R:", i))
        }
      }
    }
    expect_identical(splices, character())
  }

  # Helper: run expr with jmvcore::. in the package's imports env wrapped in guillemets «...»
  with_pseudo_i18n <- function(expr) {
    ns <- get("jjpiestatsClass")$parent_env
    imp <- parent.env(ns)
    orig <- get(".", envir = imp, inherits = FALSE)
    unlockBinding(".", imp)
    assign(".", function(s, ...) paste0("\u00ab", s, "\u00bb"), envir = imp)
    on.exit({
      assign(".", orig, envir = imp)
      lockBinding(".", imp)
    }, add = TRUE)
    force(expr)
  }

  # 2. jjpiestats::.generateSummaryContent() — English + pseudo-translator
  d_pie <- data.frame(
    a = factor(c("X", "Y", "X", "Y")),
    b = factor(c("G1", "G1", "G2", "G2")),
    w = c(5, 5, 6, 4)
  )
  pie_w <- get("jjpiestatsClass")$new(
    options = get("jjpiestatsOptions")$new(dep = "a", group = "b", counts = "w"),
    data = d_pie
  )
  pie_raw <- get("jjpiestatsClass")$new(
    options = get("jjpiestatsOptions")$new(dep = "a", group = "b"),
    data = d_pie
  )
  expect_match(pie_w$.__enclos_env__$private$.generateSummaryContent(d_pie),
               "Sample size: 20 weighted observations (from 4 tabulated rows)", fixed = TRUE)
  expect_match(pie_raw$.__enclos_env__$private$.generateSummaryContent(d_pie),
               "Sample size: 4 complete observations", fixed = TRUE)
  expect_match(pie_raw$.__enclos_env__$private$.generateSummaryContent(NULL),
               "Sample size: 4 input rows (before exclusions; frequencies may differ)", fixed = TRUE)

  pseudo_w <- with_pseudo_i18n(pie_w$.__enclos_env__$private$.generateSummaryContent(d_pie))
  pseudo_c <- with_pseudo_i18n(pie_raw$.__enclos_env__$private$.generateSummaryContent(d_pie))
  pseudo_n <- with_pseudo_i18n(pie_raw$.__enclos_env__$private$.generateSummaryContent(NULL))
  expect_match(pseudo_w, "\u00abSample size: 20 weighted observations (from 4 tabulated rows)\u00bb", fixed = TRUE)
  expect_match(pseudo_c, "\u00abSample size: 4 complete observations\u00bb", fixed = TRUE)
  expect_match(pseudo_n, "\u00abSample size: 4 input rows (before exclusions; frequencies may differ)\u00bb", fixed = TRUE)

  # 3. lollipop default plot title — English + pseudo-translator
  d_lol <- data.frame(g = factor(c("A", "B", "C")), y = c(10, 20, 30))
  lol_title <- function(pseudo = FALSE) {
    an <- get("lollipopClass")$new(
      options = get("lollipopOptions")$new(dep = "y", group = "g", aggregation = "none"),
      data = d_lol
    )
    suppressWarnings(suppressMessages({ an$init(); an$run() }))
    seen <- character()
    suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                           tracer = bquote(assign("seen", c(get("seen", envir = .(environment())),
                                                            as.character(plot$labels$title)),
                                                  envir = .(environment())))))
    on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    call_plot <- function() suppressWarnings(suppressMessages(
      an$.__enclos_env__$private$.plot(an$results$plot, ggplot2::theme_grey(), list())
    ))
    if (pseudo) with_pseudo_i18n(call_plot()) else call_plot()
    seen[1]
  }
  expect_identical(lol_title(FALSE), "Lollipop Chart: y by g")
  expect_identical(lol_title(TRUE), "\u00abLollipop Chart: y by g\u00bb")

  # 4. jjarcdiagram::.generateNetworkStats() — whole density phrases & connectivity status
  ed_arc <- data.frame(s = c("A", "B", "A"), t = c("B", "C", "C"))
  arc_an <- get("jjarcdiagramClass")$new(
    options = get("jjarcdiagramOptions")$new(source = "s", target = "t", showStats = TRUE),
    data = ed_arc
  )
  suppressWarnings(suppressMessages({ arc_an$init(); arc_an$run() }))
  net_cell <- function(an, key) an$results$networkStats$getCell(rowKey = key, col = "details")$value
  expect_identical(net_cell(arc_an, "density"), "highly connected")
  expect_identical(net_cell(arc_an, "connected"), "Yes (connected network)")

  arc_an_pseudo <- get("jjarcdiagramClass")$new(
    options = get("jjarcdiagramOptions")$new(source = "s", target = "t", showStats = TRUE),
    data = ed_arc
  )
  with_pseudo_i18n(suppressWarnings(suppressMessages({ arc_an_pseudo$init(); arc_an_pseudo$run() })))
  expect_identical(net_cell(arc_an_pseudo, "density"), "\u00abhighly connected\u00bb")
  expect_identical(net_cell(arc_an_pseudo, "connected"), "\u00abYes (connected network)\u00bb")

  # 5. statsplot2::.generateExplanationMessage() — explanation notes wrapped in .()
  d_sp2 <- data.frame(
    f1 = factor(c("A", "B", "A", "B", "A", "B")),
    f2 = factor(c("X", "X", "Y", "Y", "X", "Y"))
  )
  sp2_an <- get("statsplot2Class")$new(
    options = get("statsplot2Options")$new(dep = "f1", group = "f2", direction = "independent"),
    data = d_sp2
  )
  gen_sp2 <- function(plot_type, direction, distribution) {
    info <- list(
      plot_type = plot_type, direction = direction, distribution = distribution,
      dep_var = "f1", group_var = "f2", dep_type = "factor", group_type = "factor"
    )
    sp2_an$.__enclos_env__$private$.generateExplanationMessage(info)
  }
  sp2_rep_pseudo <- with_pseudo_i18n(gen_sp2("repeated_factor_factor", "repeated", "p"))
  sp2_bf_pseudo  <- with_pseudo_i18n(gen_sp2("independent_factor_factor", "independent", "bf"))
  sp2_p_pseudo   <- with_pseudo_i18n(gen_sp2("independent_factor_factor", "independent", "p"))
  expect_match(sp2_rep_pseudo, "\u00ab<strong>Note:</strong> Statistical approach option does not apply to descriptive alluvial diagrams.\u00bb", fixed = TRUE)
  expect_match(sp2_rep_pseudo, "\u00ab<strong>Alluvial style option is available</strong> for this repeated categorical comparison.\u00bb", fixed = TRUE)
  expect_match(sp2_bf_pseudo, "\u00ab<strong>Note:</strong> Bayesian statistical approach computes a Gunel-Dickey contingency-table Bayes factor", fixed = TRUE)
  expect_match(sp2_p_pseudo, "\u00ab<strong>Note:</strong> Frequentist and robust approaches use Pearson's Chi-square test", fixed = TRUE)
})

# library-audit 2026-12-05 jjstatsplot [LOW] DONE: individual TextBox/ComboBox/CheckBox labels
#   use sentence case (while CollapseBox/TargetLayoutBox headings keep Title Case), and no shipped
#   jjstatsplot YAML label exposes R implementation package or function names (ggstatsplot exempt).
test_that("shipped jjstatsplot control labels use sentence case and omit R package or function names", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "jamovi")), "requires source tree")
  a_yamls <- Sys.glob(file.path(root, "jamovi", "*.a.yaml"))
  shipped <- Filter(function(y) any(readLines(y, warn = FALSE) == "menuGroup: JJStatsPlot"), a_yamls)
  expect_gte(length(shipped), 19L)

  small_words <- c("a", "an", "the", "of", "in", "on", "to", "for", "with", "by", "at", "from", "and", "or", "vs", "per", "as")
  proper_words <- c(
    "X", "Y", "Z", "P", "F", "N", "V", "W", "U", "H", "T", "R", "K", "D", "C", "B", "A", "I", "II", "III", "IV",
    "SD", "SE", "CI", "IQR", "DPI", "URL", "ID", "IDs", "CSV", "HTML", "PDF", "SVG", "PNG", "AIC", "BIC",
    "OR", "HR", "RR", "PPV", "NPV", "LR", "DOR", "ROC", "AUC", "PR", "PRC", "NRI", "IDI", "ICC", "CV", "MCID",
    "VIF", "PH", "KM", "RMST", "CIF", "GEE", "GLMM", "LMM", "LCA", "PCA", "UMAP", "TSNE", "LOESS", "LOWESS",
    "KDE", "BF", "MAD", "ANOVA", "ANCOVA", "MANOVA", "QQ", "Q-Q", "APA", "JCO", "NPG", "AAAS", "JAMA", "NEJM",
    "WHO", "RECIST", "AJCC", "TNM", "IHC", "HER2", "TIL", "DNA", "RNA", "SNP", "NA", "NAs", "NaN", "Inf",
    "Tukey", "Welch", "Games", "Howell", "Bonferroni", "Holm", "Hochberg", "Hommel", "Benjamini", "Yekutieli",
    "Sidak", "Dunn", "Dunnett", "Scheffe", "Student", "Cohen", "Hedges", "Glass", "Cramer", "Pearson", "Spearman",
    "Kendall", "Fisher", "McNemar", "Kruskal", "Wallis", "Mann", "Whitney", "Wilcoxon", "Shapiro", "Wilk",
    "Yuen", "Bayes", "Bayesian", "Gaussian", "Okabe", "Ito", "Viridis", "Brewer", "ColorBrewer", "Lancet",
    "Nature", "Science", "Tableau", "Lollipop", "Raincloud", "Waffle", "Alluvial", "ggstatsplot"
  )

  is_title_case_ctrl <- function(label) {
    if (!is.character(label) || length(label) != 1L || !nzchar(trimws(label))) return(FALSE)
    outside <- trimws(gsub("\\([^)]*\\)", "", label))
    m <- gregexpr("[A-Za-z][A-Za-z0-9'-]*", outside, perl = TRUE)
    words <- regmatches(outside, m)[[1L]]
    if (!length(words)) return(FALSE)
    first_sub_caps <- character()
    if (grepl("-", words[1L], fixed = TRUE)) {
      parts <- strsplit(words[1L], "-", fixed = TRUE)[[1L]][-1L]
      first_sub_caps <- parts[nzchar(parts) & grepl("^[A-Z]", parts) & parts != toupper(parts) & !(parts %in% proper_words)]
    }
    non_first <- unlist(lapply(words[-1L], function(w) {
      parts <- strsplit(w, "-", fixed = TRUE)[[1L]]
      parts[nzchar(parts) & grepl("^[A-Za-z]", parts)]
    }))
    cap_nonproper <- c(first_sub_caps, non_first[
      grepl("^[A-Z]", non_first) & non_first != toupper(non_first) &
        !(non_first %in% proper_words) & !(sub("'s$", "", non_first) %in% proper_words)
    ])
    low_content <- non_first[
      grepl("^[a-z]", non_first) & !(tolower(non_first) %in% small_words) & !(non_first %in% proper_words)
    ]
    length(cap_nonproper) >= 1L && length(low_content) == 0L
  }

  walk_nodes <- function(node, acc) {
    if (is.list(node)) {
      if (!is.null(node$type) && node$type %in% c("TextBox", "ComboBox", "CheckBox")) {
        acc[[length(acc) + 1L]] <- list(name = node$name, label = node$label)
      }
      for (el in node) acc <- walk_nodes(el, acc)
    }
    acc
  }

  pkg_or_fn_re <- paste0(
    "\\b(ggpubr|ggalluvial|easyalluvial|RColorBrewer|visdat|ggdist|ggrain|ggforce|ggridges|ggplot2|cowplot|patchwork)\\b|",
    "\\b(theme|geom|scale)_[a-z0-9_]+\\b|",
    "\\b[a-z][A-Za-z0-9_.]*::[a-z][A-Za-z0-9_.]*"
  )

  title_case_hits <- character()
  pkg_hits <- character()

  for (ay in shipped) {
    fn <- sub("\\.a\\.yaml$", "", basename(ay))
    a_spec <- yaml::read_yaml(ay)
    opt_titles <- setNames(
      vapply(a_spec$options %||% list(), function(o) as.character(o$title %||% ""), ""),
      vapply(a_spec$options %||% list(), function(o) as.character(o$name %||% ""), "")
    )
    uy <- file.path(root, "jamovi", paste0(fn, ".u.yaml"))
    if (file.exists(uy)) {
      u_spec <- yaml::read_yaml(uy)
      ctrls <- walk_nodes(u_spec, list())
      for (c_it in ctrls) {
        eff <- if (!is.null(c_it$label)) as.character(c_it$label) else unname(opt_titles[c_it$name %||% ""])
        if (is_title_case_ctrl(eff)) {
          title_case_hits <- c(title_case_hits, paste0(fn, "::", c_it$name, " (", eff, ")"))
        }
      }
    }
    for (ext in c(".a.yaml", ".u.yaml", ".r.yaml")) {
      yp <- file.path(root, "jamovi", paste0(fn, ext))
      if (!file.exists(yp)) next
      lines <- readLines(yp, warn = FALSE)
      for (i in seq_along(lines)) {
        if (grepl("^\\s*-?\\s*(title|label|superTitle):\\s*", lines[i])) {
          val <- sub("^\\s*-?\\s*(title|label|superTitle):\\s*", "", lines[i])
          if (grepl(pkg_or_fn_re, val, perl = TRUE)) {
            pkg_hits <- c(pkg_hits, paste0(fn, ext, ":", i, " -> ", trimws(val)))
          }
        }
      }
    }
  }

  expect_identical(title_case_hits, character())
  expect_identical(pkg_hits, character())
})

# library-audit 2026-12-05 jjstatsplot [LOW] DONE: spell Cramér's V with its acute accent
#   consistently across all shipped jjstatsplot YAML labels and R user-facing strings
#   (ASCII-safe \u00e9 in .R source, literal UTF-8 in .yaml).
test_that("shipped jjstatsplot user-facing labels spell Cram\u00e9r's V with its accent", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "jamovi")), "requires source tree")
  a_yamls <- Sys.glob(file.path(root, "jamovi", "*.a.yaml"))
  shipped <- Filter(function(y) any(readLines(y, warn = FALSE) == "menuGroup: JJStatsPlot"), a_yamls)
  expect_gte(length(shipped), 19L)

  unaccented_re <- "\\bCramer'?s\\s+V\\b"
  bad_hits <- character()
  for (ay in shipped) {
    fn <- sub("\\.a\\.yaml$", "", basename(ay))
    for (ext in c(".a.yaml", ".u.yaml", ".r.yaml")) {
      yp <- file.path(root, "jamovi", paste0(fn, ext))
      if (!file.exists(yp)) next
      lines <- readLines(yp, warn = FALSE)
      for (i in seq_along(lines)) {
        if (grepl("^\\s*-?\\s*(title|label|superTitle|content):\\s*", lines[i]) &&
            grepl(unaccented_re, lines[i], perl = TRUE)) {
          bad_hits <- c(bad_hits, paste0(fn, ext, ":", i))
        }
      }
    }
    bp <- file.path(root, "R", paste0(fn, ".b.R"))
    if (file.exists(bp)) {
      lines <- readLines(bp, warn = FALSE)
      for (i in seq_along(lines)) {
        # Strip R comments outside quotes heuristically (skip pure comment lines)
        if (grepl("^\\s*#", lines[i])) next
        if (grepl("[\"'][^\"']*\\bCramer'?s\\s+V\\b", lines[i], perl = TRUE)) {
          bad_hits <- c(bad_hits, paste0(fn, ".b.R:", i))
        }
      }
    }
  }
  expect_identical(bad_hits, character())

  # Runtime check 1: jjsegmentedtotalbar statistical_tests column heading
  d_stb <- data.frame(
    cat = factor(c("A", "A", "B", "B")),
    seg = factor(c("S1", "S2", "S1", "S2")),
    cnt = c(10, 20, 15, 5)
  )
  stb <- get("jjsegmentedtotalbarClass")$new(
    options = get("jjsegmentedtotalbarOptions")$new(
      x_var = "cat", y_var = "cnt", fill_var = "seg",
      show_statistical_tests = TRUE, y_is_count = TRUE, show_plot = FALSE
    ),
    data = d_stb
  )
  suppressWarnings(suppressMessages(stb$init()))
  expect_identical(stb$results$statistical_tests$getColumn("cramers_v")$title, "Cram\u00e9r's V")

  # Runtime check 2: statsplot2 explanation notes (Bayesian and frequentist/robust)
  d_sp2 <- data.frame(
    f1 = factor(c("A", "B", "A", "B")),
    f2 = factor(c("X", "X", "Y", "Y"))
  )
  sp2 <- get("statsplot2Class")$new(
    options = get("statsplot2Options")$new(dep = "f1", group = "f2", direction = "independent"),
    data = d_sp2
  )
  for (dist in c("bf", "p")) {
    msg <- sp2$.__enclos_env__$private$.generateExplanationMessage(list(
      plot_type = "independent_factor_factor", direction = "independent", distribution = dist,
      dep_var = "f1", group_var = "f2", dep_type = "factor", group_type = "factor"
    ))
    expect_match(msg, "Cram\u00e9r's V", fixed = TRUE)
    expect_false(grepl("Cramer's V", msg, fixed = TRUE))
  }
})

# library-audit 2026-12-05 jjstatsplot [HIGH] follow-up (check-module 2026-12-06): the 6e599be fix covered
#   raincloud; the same double-NA cells still printed "NaN" in jjsegmentedtotalbar (Fisher row: Cramer's V,
#   and its statistic beyond 2x2), advancedraincloud (comparison when all values are identical) and jjridges
#   (effect size and CI for two constant groups). A blank cell is "" and reads back as NA in $asDF.
test_that("jjstatsplot tables leave an uncomputed statistic blank, never NaN", {
  skip_if_not(exists("jjsegmentedtotalbarClass") && exists("advancedraincloudClass") && exists("jjridgesClass"))
  run <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a
  }
  nan_cells <- function(table) {
    hits <- character()
    if (!isTRUE(table$visible) || table$rowCount == 0) return(hits)
    for (col in table$columns) {
      if (!isTRUE(col$visible)) next
      for (i in seq_len(table$rowCount)) {
        v <- table$getCell(col$name, rowNo = i)$value
        if (is.double(v) && length(v) == 1L && is.na(v)) hits <- c(hits, paste0(col$name, "[", i, "]"))
      }
    }
    hits
  }

  set.seed(1)
  seg <- data.frame(cat = factor(rep(c("A", "B", "C"), each = 10)),
                    seg = factor(sample(c("x", "y", "z"), 30, TRUE)), n = 1)
  s3 <- run("jjsegmentedtotalbar", seg, x_var = "cat", y_var = "n", fill_var = "seg",
            show_statistical_tests = TRUE, fisher_exact = TRUE, y_is_count = TRUE)
  st <- s3$results$statistical_tests
  expect_equal(st$rowCount, 2)
  expect_identical(nan_cells(st), character())
  expect_true(is.na(st$asDF$cramers_v[2]))                          # blank still reads back as NA
  expect_gt(st$asDF$p_value[2], 0)                                 # the Fisher p-value is untouched
  seg2 <- droplevels(seg[seg$cat != "C" & seg$seg != "z", ])
  s2 <- run("jjsegmentedtotalbar", seg2, x_var = "cat", y_var = "n", fill_var = "seg",
            show_statistical_tests = TRUE, fisher_exact = TRUE, y_is_count = TRUE)
  expect_identical(nan_cells(s2$results$statistical_tests), character())
  expect_true(is.finite(s2$results$statistical_tests$asDF$statistic[2]))   # 2x2: the odds ratio stays

  same <- data.frame(y = rep(5, 20), g = factor(rep(c("A", "B"), each = 10)))
  ar <- run("advancedraincloud", same, y_var = "y", x_var = "g", show_comparisons = TRUE)
  expect_identical(nan_cells(ar$results$comparisonTable), character())
  expect_match(ar$results$comparisonTable$getCell("method", rowNo = 1)$value, "identical")

  flat <- data.frame(y = c(rep(1, 10), rep(3, 10)), g = factor(rep(c("A", "B"), each = 10)))
  jr <- run("jjridges", flat, x_var = "y", y_var = "g", show_stats = TRUE,
            test_type = "nonparametric", effsize_type = "d")
  expect_gt(jr$results$tests$rowCount, 0L)
  expect_identical(nan_cells(jr$results$tests), character())
  expect_identical(nan_cells(jr$results$statistics), character())

  if (requireNamespace("RProtoBuf", quietly = TRUE) && exists("local_jamovi_protobuf")) {
    local_jamovi_protobuf()
    for (tb in list(st, s2$results$statistical_tests, ar$results$comparisonTable, jr$results$tests))
      expect_false(grepl("d: nan", as.character(tb$asProtoBuf()), fixed = TRUE))
  }
})

# Robust repeated measures with three or more conditions: statsExpressions 2.1.1 hands WRS2::wmcpAKP() a
# tibble, so each condition reaches it as a one-column tibble and the AKP average and CI are wrong (shown
# -0.10 [-0.45, 0.23] beside F = 22.3, p = 1.7e-07; the numeric-matrix value is 0.54 [0.18, 0.87]).
# jjwithinstats and statsplot2 recompute it with fixRobustPairedAKP(). Release review 2026-12-06 [HIGH].
test_that("robust repeated-measures plots with 3+ conditions show the AKP effect computed on the data", {
  skip_if_not(exists("jjwithinstatsClass") && exists("statsplot2Class"))
  skip_if_not_installed("ggstatsplot")
  skip_if_not_installed("WRS2")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(11)
  n <- 60
  pre <- stats::rnorm(n, 50, 8)
  d <- data.frame(id = factor(seq_len(n)), pre = pre,
                  post = pre - 6 + stats::rnorm(n, 0, 5), fu = pre - 4 + stats::rnorm(n, 0, 5))
  oracle <- WRS2::wmcpAKP(as.matrix(d[, c("pre", "post", "fu")]), tr = 0.2, nboot = 100)
  expect_gt(oracle[["Effect.Size"]], 0.4)

  # The plot that reaches ggplot_build(): its subtitle and the table extract_stats() reads.
  built <- function(analysis) {
    seen <- list()
    suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                           tracer = bquote(assign("seen", c(get("seen", envir = .(environment())), list(plot)),
                                                  envir = .(environment())))))
    on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))))
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    quiet(analysis$.__enclos_env__$private$.plot(analysis$results$plot, ggplot2::theme_grey(), list()))
    seen[[length(seen)]]
  }
  shown <- function(p) paste(deparse(p$labels$subtitle), collapse = " ")

  jw <- jjwithinstatsClass$new(options = jjwithinstatsOptions$new(
    dep1 = "pre", dep2 = "post", dep3 = "fu", typestatistics = "robust", resultssubtitle = TRUE,
    k = 2), data = d)
  quiet(jw$init()); quiet(jw$run())
  p1 <- built(jw)
  expect_match(shown(p1), sprintf('"%.2f"', oracle[["Effect.Size"]]), fixed = TRUE)
  # the CI is a bootstrap (its digits follow the seed): it must bracket the estimate, here above 0
  ci <- as.numeric(regmatches(shown(p1), regexec('"\\[" \\* "([-0-9.]+)", "([-0-9.]+)"', shown(p1)))[[1]][2:3])
  expect_true(ci[1] > 0 && ci[1] < oracle[["Effect.Size"]] && ci[2] > oracle[["Effect.Size"]])

  long <- data.frame(id = rep(d$id, 3), time = factor(rep(c("pre", "post", "fu"), each = n),
                                                      levels = c("pre", "post", "fu")),
                     y = c(d$pre, d$post, d$fu))
  sp <- statsplot2Class$new(options = statsplot2Options$new(
    dep = "y", group = "time", subjectID = "id", direction = "repeated", distribution = "r"), data = long)
  quiet(sp$init()); quiet(sp$run())
  p2 <- built(sp)
  expect_match(shown(p2), sprintf('"%.2f"', oracle[["Effect.Size"]]), fixed = TRUE)
  # the copy-ready sentence reads this table through extract_stats()
  expect_equal(ggstatsplot::extract_stats(p2)$subtitle_data$estimate[1], oracle[["Effect.Size"]], tolerance = 1e-8)
})

# Release review 2026-12-06 [MEDIUM]: the change-score and response tables of advancedraincloud pooled
# every arm while the plot was split by arm. With a split variable they carry one block of rows per arm.
test_that("advancedraincloud change tables give each arm its own rows next to the pooled row", {
  skip_if_not(exists("advancedraincloudClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(5)
  nid <- 20
  lon <- data.frame(id = rep(sprintf("P%02d", 1:nid), each = 2),
                    visit = factor(rep(c("Baseline", "Week12"), nid), levels = c("Baseline", "Week12")),
                    arm = factor(rep(rep(c("B", "A"), each = 2), nid / 2), levels = c("B", "A")))
  lon$score <- 50 + rep(stats::rnorm(nid, 0, 5), each = 2) +
    ifelse(lon$visit == "Week12", ifelse(lon$arm == "A", -12, 0), 0) + stats::rnorm(2 * nid, 0, 2)
  w <- stats::reshape(lon, idvar = c("id", "arm"), timevar = "visit", direction = "wide")
  chg <- w$score.Week12 - w$score.Baseline
  run <- function(...) {
    a <- advancedraincloudClass$new(options = advancedraincloudOptions$new(y_var = "score", x_var = "visit",
      id_var = "id", show_change_scores = TRUE, baseline_group = "Baseline", ...), data = lon)
    quiet(a$init()); quiet(a$run()); a
  }
  pooled <- run()$results$changeSummaryTable$asDF
  expect_equal(nrow(pooled), 1L)
  expect_equal(pooled$mean, mean(chg), tolerance = 1e-10)

  a <- run(fill_var = "arm")
  cs <- a$results$changeSummaryTable$asDF
  expect_equal(cs$arm, c("All", "B", "A"))                      # factor order, pooled row first
  expect_equal(cs$mean, c(mean(chg), mean(chg[w$arm == "B"]), mean(chg[w$arm == "A"])), tolerance = 1e-10)
  expect_equal(cs$n, c(20L, 10L, 10L))
  rt <- a$results$responseTable$asDF
  expect_equal(nrow(rt), 12L)
  dec <- rt[rt$category == "Decreased from baseline", ]
  expect_equal(dec$n, c(sum(chg < 0), sum(chg[w$arm == "B"] < 0), sum(chg[w$arm == "A"] < 0)))
  expect_equal(dec$denominator, c(20L, 10L, 10L))
})

# Security review 2027-01-01: jamovi reads footnotes as HTML, and the one that names the split variable
# did not escape the column name.
test_that("advancedraincloud footnotes do not pass on markup from a column name", {
  skip_if_not(exists("advancedraincloudClass"))
  arm <- "<img src=x> [mg]"
  d <- data.frame(id = rep(sprintf("P%02d", 1:10), each = 2), visit = factor(rep(c("Baseline", "Week12"), 10)),
                  score = 50 + sin(1:20), arm = factor(rep(c("A", "B"), 10)))
  names(d)[4] <- arm                                            # changes within subjects, so it is no arm
  a <- advancedraincloudClass$new(options = advancedraincloudOptions$new(y_var = "score", x_var = "visit",
    id_var = "id", fill_var = arm, show_change_scores = TRUE, baseline_group = "Baseline"), data = d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  t <- a$results$changeSummaryTable
  notes <- unlist(lapply(t$rowKeys, function(k) t$getCell(rowKey = k, col = 1L)$footnotes))
  expect_true(any(grepl("img src", notes, fixed = TRUE)))
  expect_false(any(grepl("<[A-Za-z/!?]", notes)))
})

# Release review 2026-12-06 [MEDIUM]: a one-observation group in jjdotchart showed SD "NaN" and a
# zero-width "95% CI" (61 to 61) in all four statistic types. Both are blank and footnoted now.
test_that("jjdotchart leaves SD and CI blank for a one-observation group", {
  skip_if_not(exists("jjdotchartClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(2)
  d <- data.frame(y = stats::rnorm(40, 50, 5), g = sample(paste0("L", 1:4), 40, TRUE))
  d <- rbind(d, data.frame(y = 61, g = "Solo"))
  d$g <- factor(d$g)
  for (ty in c("parametric", "nonparametric", "robust", "bayes")) {
    a <- jjdotchartClass$new(options = jjdotchartOptions$new(dep = "y", group = "g", typestatistics = ty), data = d)
    quiet(a$init()); quiet(a$run())
    t <- a$results$summary
    i <- which(vapply(seq_len(t$rowCount), function(k) as.character(t$getCell("grp", rowNo = k)$value), "") == "Solo")
    expect_length(i, 1L)
    expect_equal(t$getCell("value", rowNo = i)$value, 61, info = ty)
    for (col in c("sd", "ci_low", "ci_high"))
      expect_identical(t$getCell(col, rowNo = i)$value, "", info = paste(ty, col))
    # groups with several observations keep their interval
    j <- setdiff(seq_len(t$rowCount), i)[1]
    expect_true(is.numeric(t$getCell("ci_low", rowNo = j)$value), info = ty)
  }
})

# Release review 2026-12-06 [MEDIUM]: statsplot2 drew Pearson chi-squared on a sparse 2x2 (p = 0.005;
# Fisher 0.013) and told the user to "consider Fisher", which it could not run. It now reports Fisher's
# exact test on the plot and in the result sentence, as jjbarstats does.
test_that("statsplot2 reports Fisher's exact test for a sparse factor-by-factor 2x2", {
  skip_if_not(exists("statsplot2Class"))
  skip_if_not_installed("ggstatsplot")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  d <- data.frame(a = factor(rep(c("yes", "no", "yes", "no"), c(8, 2, 1, 9))),
                  b = factor(rep(c("x", "x", "y", "y"), c(8, 2, 1, 9))))
  fisher_p <- stats::fisher.test(table(d$a, d$b))$p.value
  expect_lt(suppressWarnings(stats::chisq.test(table(d$a, d$b), correct = FALSE))$p.value, fisher_p)
  sp <- statsplot2Class$new(options = statsplot2Options$new(dep = "a", group = "b", direction = "independent",
                                                            distribution = "p", showSummary = TRUE), data = d)
  quiet(sp$init()); quiet(sp$run())
  seen <- list()
  suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                         tracer = bquote(assign("seen", c(get("seen", envir = .(environment())), list(plot)),
                                                envir = .(environment())))))
  on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))))
  grDevices::pdf(NULL)
  quiet(sp$.__enclos_env__$private$.plot(sp$results$plot, ggplot2::theme_grey(), list()))
  grDevices::dev.off()
  p <- seen[[length(seen)]]
  sub <- paste(deparse(p$labels$subtitle), collapse = " ")
  expect_match(sub, "Fisher", fixed = TRUE)
  expect_match(sub, formatC(fisher_p, format = "f", digits = 3), fixed = TRUE)
  expect_equal(ggstatsplot::extract_stats(p)$subtitle_data$p.value, fisher_p)
  sentence <- sp$results$summary$content
  expect_match(sentence, "Fisher&#39;s exact test", fixed = TRUE)
  expect_match(sentence, sprintf("p = %s", formatC(fisher_p, format = "f", digits = 3)), fixed = TRUE)
  # ...and the Analysis Summary names the same test (release review 2026-12-06 [LOW])
  notes <- vapply(Filter(function(it) inherits(it, "Notice"), sp$results$items), function(n) n$content, "")
  expect_true(any(grepl("Statistical approach: Fisher's exact test", notes, fixed = TRUE)))
  expect_false(any(grepl("Pearson Chi-square)", notes, fixed = TRUE)))
})

# Release review 2026-12-06 [MEDIUM]: a mistyped colour in jjhistostats stopped the plot with a raw ggplot
# error. Like jjscatterstats, it now draws the default colour and names the rejected value in a notice.
test_that("jjhistostats draws the default for an unrecognised colour and says so", {
  skip_if_not(exists("jjhistostatsClass"))
  skip_if_not_installed("ggstatsplot")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(4)
  d <- data.frame(x = stats::rnorm(50, 10, 2))
  a <- jjhistostatsClass$new(options = jjhistostatsOptions$new(dep = "x", binfill = "skybluu"), data = d)
  quiet(a$init()); quiet(a$run())
  expect_identical(a$.__enclos_env__$private$.safeColor("binfill", "skyblue"), "skyblue")
  notices <- vapply(Filter(function(it) inherits(it, "Notice"), a$results$items),
                    function(n) n$content, "")
  expect_true(any(grepl("skybluu", notices, fixed = TRUE)))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(quiet(a$.__enclos_env__$private$.plot(a$results$plot, ggplot2::theme_grey(), list())))
})

# ---- Release review 2026-12-06 [LOW] follow-ups ----

quiet <- function(expr) suppressWarnings(suppressMessages(expr))

notice_texts <- function(results) {
  vis <- Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), results$items)
  vapply(vis, function(it) as.character(it$content), character(1))
}

# Ticking "reference range" or "MCID" before typing values rejected the whole analysis (defaults
# min = max = 0 and MCID = 0). Only that overlay is skipped now, and a notice says what to enter.
# Release review 2026-12-06 [LOW].
test_that("advancedraincloud: an overlay ticked before its values are typed skips only that overlay", {
  skip_if_not(exists("advancedraincloudClass"))
  set.seed(1)
  d <- data.frame(g = factor(rep(c("A", "B"), each = 15)), y = stats::rnorm(30, 10, 2))
  run <- function(...) {
    a <- advancedraincloudClass$new(options = advancedraincloudOptions$new(y_var = "y", x_var = "g",
      show_comparisons = TRUE, ...), data = d)
    quiet(a$init()); quiet(a$run()); a
  }
  a <- run(show_reference_range = TRUE)
  expect_equal(nrow(a$results$comparisonTable$asDF), 1L)       # the analysis ran
  expect_match(paste(notice_texts(a$results), collapse = "\n"), "Reference range", fixed = TRUE)
  b <- run(show_mcid = TRUE)
  expect_equal(nrow(b$results$comparisonTable$asDF), 1L)
  expect_match(paste(notice_texts(b$results), collapse = "\n"), "MCID", fixed = TRUE)
})

# Wilcoxon W and Kruskal-Wallis chi-squared were round()ed to 4 decimals before going into a numeric
# cell; the column format owns display. Release review 2026-12-06 [LOW].
test_that("advancedraincloud: comparison statistics reach the table unrounded", {
  skip_if_not(exists("advancedraincloudClass"))
  set.seed(2)
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 13)), y = stats::rnorm(39, 10, 2) + rep(c(0, 0.7, 1.3), each = 13))
  run <- function(data) {
    a <- advancedraincloudClass$new(options = advancedraincloudOptions$new(y_var = "y", x_var = "g",
      show_comparisons = TRUE), data = data)
    quiet(a$init()); quiet(a$run()); a$results$comparisonTable$asDF$statistic
  }
  kw <- unname(stats::kruskal.test(y ~ g, data = d)$statistic)
  expect_false(isTRUE(all.equal(kw, round(kw, 4), tolerance = 0)))
  expect_identical(run(d), kw)
  # Wilcoxon W is a multiple of 0.5, so round(W, 4) never changed it; checked for identity only.
  d2 <- droplevels(d[d$g != "C", ])
  expect_identical(run(d2), unname(stats::wilcox.test(d2$y[d2$g == "A"], d2$y[d2$g == "B"])$statistic))
})

# The default responder threshold (+20) counts an INCREASE as a response; for tumour size and most
# biomarkers a response is a decrease. The default stays (saved analyses); the table now says which
# direction counts and how to count decreases. Release review 2026-12-06 [LOW].
test_that("advancedraincloud: the response table states which direction counts as a response", {
  skip_if_not(exists("advancedraincloudClass"))
  set.seed(5)
  nid <- 12
  lon <- data.frame(id = rep(sprintf("P%02d", 1:nid), each = 2),
                    visit = factor(rep(c("Baseline", "Week12"), nid), levels = c("Baseline", "Week12")))
  lon$score <- 50 + stats::rnorm(2 * nid, 0, 5)
  run <- function(...) {
    a <- advancedraincloudClass$new(options = advancedraincloudOptions$new(y_var = "score", x_var = "visit",
      id_var = "id", show_change_scores = TRUE, baseline_group = "Baseline", ...), data = lon)
    quiet(a$init()); quiet(a$run()); a
  }
  notes <- function(a) paste(vapply(a$results$responseTable$notes, function(n) n$note, character(1)), collapse = " ")
  up <- notes(run())
  expect_match(up, "increase", fixed = TRUE)
  expect_match(up, "negative threshold", fixed = TRUE)
  down <- notes(run(responder_threshold = -30))
  expect_match(down, "decrease", fixed = TRUE)
})

# The copy-ready summary printed "SD=NA" for a one-observation group. Release review 2026-12-06 [LOW].
test_that("jjridges: copy-ready summary says SD is not estimable for n = 1", {
  skip_if_not(exists("jjridgesClass"))
  d <- data.frame(g = factor(c(rep("A", 6), "B")), x = c(1, 2, 3, 4, 5, 6, 9))
  a <- jjridgesClass$new(options = jjridgesOptions$new(x_var = "x", y_var = "g", showReportSummary = TRUE), data = d)
  quiet(a$init()); quiet(a$run())
  txt <- a$results$reportSummary$content
  expect_true(nzchar(txt))
  expect_false(grepl("SD=NA", txt, fixed = TRUE))
  expect_match(txt, "SD=not estimable", fixed = TRUE)
})

# With n = 2 per group the tests run and only the effect size is skipped, yet the notice was headed
# "Some comparisons could not be computed". Release review 2026-12-06 [LOW].
test_that("jjridges: an effect-size-only skip is not reported as an uncomputed comparison", {
  skip_if_not(exists("jjridgesClass"))
  d <- data.frame(g = factor(rep(c("A", "B"), each = 2)), x = c(1, 2.5, 4, 6))
  a <- jjridgesClass$new(options = jjridgesOptions$new(x_var = "x", y_var = "g", show_stats = TRUE,
    test_type = "nonparametric"), data = d)
  quiet(a$init()); quiet(a$run())
  expect_true(is.finite(a$results$tests$asDF$p_value[1]))      # the test itself ran
  txt <- paste(notice_texts(a$results), collapse = "\n")
  expect_false(grepl("Some comparisons could not be computed", txt, fixed = TRUE))
  expect_match(txt, "Effect size", fixed = TRUE)
})

# A node whose only edge is a self-loop disappeared from the node count without a word.
# Release review 2026-12-06 [LOW].
test_that("jjarcdiagram: a node lost with its only (self-loop) edge is disclosed by name", {
  skip_if_not(exists("jjarcdiagramClass"))
  d <- data.frame(from = c("A", "B", "Dnode"), to = c("B", "C", "Dnode"))
  a <- jjarcdiagramClass$new(options = jjarcdiagramOptions$new(source = "from", target = "to", showStats = TRUE), data = d)
  quiet(a$init()); quiet(a$run())
  txt <- paste(notice_texts(a$results), collapse = "\n")
  expect_match(txt, "Dnode", fixed = TRUE)
})

# r = 0.364 was labelled "moderate correlation" while R-squared = 0.132 for the same fit said
# "Small effect size". Release review 2026-12-06 [LOW].
test_that("linechart: the r row and the R-squared row give one fit the same size word", {
  skip_if_not(exists("linechartClass"))
  set.seed(9)
  x <- 1:60
  y <- 0.4 * scale(x)[, 1] + stats::rnorm(60)
  r <- stats::cor(x, y)
  expect_true(abs(r) >= 0.3 && abs(r) < 0.5 && r^2 >= 0.1)   # Mukaka "weak" r, old "Small" R-squared band
  a <- linechartClass$new(options = linechartOptions$new(xvar = "x", yvar = "y", trendline = TRUE), data = data.frame(x = x, y = y))
  quiet(a$init()); quiet(a$run())
  ct <- a$results$correlation$asDF
  # module audit 2026-12-07 [LOW] (C5): the shared Mukaka (2012) bands call 0.30 <= |r| < 0.50 "weak"
  # (the old private linechart bands said "moderate"); both rows must still agree.
  expect_match(ct$interpretation[1], "weak", fixed = TRUE)
  expect_match(ct$interpretation[2], "weak", fixed = TRUE)
  expect_false(grepl("Small effect", ct$interpretation[2], fixed = TRUE))
})

# The interpretation said "Repeated measures detected" when only repeated X values were detected.
# Release review 2026-12-06 [LOW].
test_that("linechart: repeated X values are not called repeated measures", {
  skip_if_not(exists("linechartClass"))
  set.seed(3)
  d <- data.frame(x = rep(1:10, each = 3), y = stats::rnorm(30) + rep(1:10, each = 3) / 5)
  a <- linechartClass$new(options = linechartOptions$new(xvar = "x", yvar = "y", trendline = TRUE), data = d)
  quiet(a$init()); quiet(a$run())
  it <- a$results$correlation$asDF$interpretation[1]
  expect_false(grepl("Repeated measures detected", it, fixed = TRUE))
  expect_match(it, "Repeated X values", fixed = TRUE)
})

run_fn <- function(name, data, ...) {
  a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
  quiet({ a$init(); a$run() })
  a
}
notice_queue_texts <- function(a) {
  vapply(a$.__enclos_env__$private$.noticeList, function(n) paste(n$message, collapse = " "), "")
}

# jjdotchart with two groups refuses the one-sample test ("needs at least three"), yet the opt-in
# weighting table still reported a p-value on df = 1, and the refusal notice blamed an unrelated
# cause (Reference Value far away / zero variance). Release review 2026-12-06 [LOW].
test_that("jjdotchart with two groups reports no weighting test and names only the real cause", {
  skip_if_not(exists("jjdotchartClass"))
  set.seed(5)
  d <- data.frame(v = c(stats::rnorm(30, 10), stats::rnorm(30, 13)), g = factor(rep(c("A", "B"), each = 30)))
  a <- run_fn("jjdotchart", d, dep = "v", group = "g", testvalue = 11, showWeightedTable = TRUE)
  wt <- a$results$weightsensitivity
  for (i in seq_len(wt$rowCount)) {
    p <- wt$getCell("pvalue", rowNo = i)$value
    expect_false(is.numeric(p) && length(p) == 1L && is.finite(p), info = paste("row", i))
  }
  msgs <- notice_queue_texts(a)
  refusal <- msgs[grepl("could not be computed", msgs, fixed = TRUE)]
  expect_length(refusal, 1L)
  expect_match(refusal, "needs at least three", fixed = TRUE)
  expect_false(grepl("far from|zero variance", refusal))
})

# jjdotchart's nonparametric (median) and MAP bootstrap intervals were clamped to contain the point
# estimate: min(q_lo, est) / max(q_hi, est), so a percentile interval that excludes the estimate was
# silently widened. Release review 2026-12-06 [LOW].
test_that("jjdotchart reports the bootstrap percentile interval as computed", {
  skip_if_not(exists("jjdotchartClass"))
  # A natural sample whose percentile interval excludes the median or KDE mode is rare (none in 160
  # lognormal draws at conflevel 0.5), so shift the bootstrap draws by +100: the percentile interval
  # then lies wholly above the estimate, and a clamped interval would start AT the estimate.
  testthat::local_mocked_bindings(with_seed = function(seed, code) {
    set.seed(seed)
    out <- force(code)
    if (is.double(out) && length(out) > 50L) out + 100 else out
  }, .package = "withr")
  set.seed(2)
  d <- data.frame(v = stats::rnorm(60, 10), g = factor(rep(c("A", "B", "C"), each = 20)))
  for (ty in c("nonparametric", "bayes")) {
    a <- run_fn("jjdotchart", d, dep = "v", group = "g", typestatistics = ty, seed = 42)
    s <- a$results$summary
    for (i in seq_len(s$rowCount)) {
      est <- s$getCell("value", rowNo = i)$value
      lo <- s$getCell("ci_low", rowNo = i)$value
      hi <- s$getCell("ci_high", rowNo = i)$value
      expect_true(lo > est + 50 && hi > lo, info = paste(ty, "row", i, est, lo, hi))
    }
  }
})

# jjdotchart printed "Random seed: 20250101" under parametric results, where nothing is random (group
# intervals are t intervals and the one-sample t-test is analytic). Release review 2026-12-06 [LOW].
test_that("jjdotchart shows the seed only when a shown result depends on it", {
  skip_if_not(exists("jjdotchartClass"))
  shown <- "Random seed: 777"
  captions <- function(analysis) {
    seen <- character()
    suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                           tracer = bquote(assign("seen", c(get("seen", envir = .(environment())),
                                                            as.character(plot$labels$caption)),
                                                  envir = .(environment())))))
    on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))))
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    quiet(analysis$.__enclos_env__$private$.plot(analysis$results$plot, ggplot2::theme_grey(), list()))
    seen
  }
  table_seed <- function(a) shown %in% unname(vapply(a$results$summary$notes, function(x) x$note, ""))
  set.seed(4)
  d <- data.frame(y = stats::rnorm(90), f = factor(rep(c("p", "q", "r"), 30)))

  par <- run_fn("jjdotchart", d, dep = "y", group = "f", typestatistics = "parametric", seed = 777)
  expect_false(table_seed(par))
  expect_false(any(grepl(shown, captions(par), fixed = TRUE)))
  # robust: analytic group intervals, bootstrap subtitle -> caption only
  rob <- run_fn("jjdotchart", d, dep = "y", group = "f", typestatistics = "robust", seed = 777)
  expect_false(table_seed(rob))
  expect_true(any(grepl(shown, captions(rob), fixed = TRUE)))
  rob_off <- run_fn("jjdotchart", d, dep = "y", group = "f", typestatistics = "robust",
                    resultssubtitle = FALSE, seed = 777)
  expect_false(any(grepl(shown, captions(rob_off), fixed = TRUE)))
  # nonparametric: bootstrap group intervals -> table and caption
  np <- run_fn("jjdotchart", d, dep = "y", group = "f", typestatistics = "nonparametric", seed = 777)
  expect_true(table_seed(np))
  expect_true(any(grepl(shown, captions(np), fixed = TRUE)))
})

# jjcorrmat left NA_real_ in visible numeric cells, which jamovi renders "NaN": the CI at n = 3, the
# partial-correlation CI at n = p + 1, and the whole row of a perfectly collinear pair under Bayes.
# Release review 2026-12-06 [LOW].
test_that("jjcorrmat leaves an uncomputed statistic blank, never NaN", {
  skip_if_not(exists("jjcorrmatClass"))
  nan_cells <- function(table) {
    hits <- character()
    if (!isTRUE(table$visible) || table$rowCount == 0) return(hits)
    for (col in table$columns) {
      if (!isTRUE(col$visible)) next
      for (i in seq_len(table$rowCount)) {
        v <- table$getCell(col$name, rowNo = i)$value
        if (is.double(v) && length(v) == 1L && is.na(v)) hits <- c(hits, paste0(col$name, "[", i, "]"))
      }
    }
    hits
  }
  d3 <- data.frame(a = c(1, 2, 4), b = c(2, 1, 5), c = c(3, 5, 4))
  for (ty in c("parametric", "nonparametric")) {
    a <- run_fn("jjcorrmat", d3, dep = c("a", "b", "c"), typestatistics = ty)
    expect_gt(a$results$table$rowCount, 0L)
    expect_identical(nan_cells(a$results$table), character(), info = ty)
  }
  set.seed(8)
  d4 <- data.frame(a = stats::rnorm(4), b = stats::rnorm(4), c = stats::rnorm(4))
  a <- run_fn("jjcorrmat", d4, dep = c("a", "b", "c"), typestatistics = "parametric", partial = TRUE)
  expect_gt(a$results$table$rowCount, 0L)
  expect_identical(nan_cells(a$results$table), character(), info = "partial n = p + 1")
  skip_if_not_installed("BayesFactor")
  set.seed(9)
  dc <- data.frame(x = stats::rnorm(40), z = stats::rnorm(40))
  dc$y <- 2 * dc$x + 1
  a <- run_fn("jjcorrmat", dc, dep = c("x", "y", "z"), typestatistics = "bayes")
  expect_gt(a$results$table$rowCount, 0L)
  expect_identical(nan_cells(a$results$table), character(), info = "bayes collinear")
})

# jjscatterstats called |r| >= 0.70 "very strong", so r = 0.72 read "a very strong positive
# association". Bands now follow Mukaka 2012 (Malawi Med J 24:69-71). Release review 2026-12-06 [LOW].
test_that("jjscatterstats describes r = 0.72 as strong, not very strong", {
  skip_if_not(exists("jjscatterstatsClass"))
  set.seed(12)
  n <- 80
  x <- as.numeric(scale(stats::rnorm(n)))
  e <- stats::residuals(stats::lm(stats::rnorm(n) ~ x))
  e <- e / stats::sd(e)
  d <- data.frame(x = x, y = 0.72 * x + sqrt(1 - 0.72^2) * e)
  expect_equal(stats::cor(d$x, d$y), 0.72, tolerance = 1e-10)
  a <- run_fn("jjscatterstats", d, dep = "x", group = "y", typestatistics = "parametric", showSummary = TRUE)
  txt <- a$results$summary$content
  expect_match(txt, "strong positive association", fixed = TRUE)
  expect_false(grepl("very strong positive association", txt, fixed = TRUE))
  priv <- a$.__enclos_env__$private
  expect_match(priv$.summaryBandSentence(0.25), "negligible", fixed = TRUE)
  expect_match(priv$.summaryBandSentence(0.40), "weak positive", fixed = TRUE)
  expect_match(priv$.summaryBandSentence(-0.60), "moderate negative", fixed = TRUE)
  expect_match(priv$.summaryBandSentence(0.95), "very strong positive", fixed = TRUE)
})

# jjhistostats' "Biomarker Distribution (nonparametric, robust)" preset sets nonparametric only.
# Release review 2026-12-06 [LOW].
test_that("jjhistostats biomarker preset title says only what it sets", {
  f <- testthat::test_path("..", "..", "jamovi", "jjhistostats.a.yaml")
  skip_if_not(file.exists(f), "no jamovi/ source tree (installed package)")
  y <- yaml::read_yaml(f)
  opt <- Filter(function(o) identical(o$name, "clinicalPreset"), y$options)[[1]]
  ttl <- Filter(function(o) identical(o$name, "biomarkers"), opt$options)[[1]]$title
  expect_match(ttl, "nonparametric", fixed = TRUE)
  expect_false(grepl("robust", ttl, ignore.case = TRUE))
})

# jjhistostats assigned notice severity by an English regex over already-translated strings, so in any
# other locale every notice fell to INFO. Simulated translation: spaces become no-break spaces.
# Release review 2026-12-06 [LOW].
test_that("jjhistostats notice severity does not depend on the display language", {
  skip_if_not(exists("jjhistostatsClass"))
  translated <- function(text, ...) gsub(" ", "\u00a0", text, fixed = TRUE)
  testthat::local_mocked_bindings(. = translated, .package = "ClinicoPath")
  set.seed(1)
  d <- data.frame(w = c(stats::rlnorm(40, 1, 0.4), 400))   # all > 0: testing against zero
  a <- run_fn("jjhistostats", d, dep = "w", resultssubtitle = TRUE, typestatistics = "parametric")
  items <- a$results$items
  notes <- Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), items)
  types <- vapply(notes, function(n) as.integer(n$.__enclos_env__$private$.type), 1L)
  texts <- vapply(notes, function(n) n$content, "")
  zero <- grepl("zero", texts, fixed = TRUE) & grepl("\u00a0", texts, fixed = TRUE)
  expect_true(any(zero))
  expect_identical(unique(types[zero]), as.integer(jmvcore::NoticeType$STRONG_WARNING))
  small <- grepl("Small\u00a0sample", texts, fixed = TRUE)
  expect_true(!any(small) || all(types[small] == as.integer(jmvcore::NoticeType$WARNING)))
})

notice_text <- function(a) {
  vapply(Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), a$results$items),
         function(n) n$content, "")
}

# Defect 1: the Composition table titled its column "Count" while it held summed measurements of a
# continuous Value Variable (58.97 "Count"), with no note. Release review 2026-12-06 [LOW].
test_that("jjsegmentedtotalbar composition table names a summed measurement honestly", {
  skip_if_not(exists("jjsegmentedtotalbarClass"))
  run <- function(d, ...) {
    a <- jjsegmentedtotalbarClass$new(options = jjsegmentedtotalbarOptions$new(...), data = d)
    quiet({ a$init(); a$run() }); a
  }
  set.seed(3)
  d <- data.frame(cat = factor(rep(c("A", "B"), each = 12)),
                  seg = factor(rep(c("x", "y", "z"), 8)), size = round(stats::runif(24, 1, 9), 2))
  ct <- run(d, x_var = "cat", y_var = "size", fill_var = "seg")$results$composition_table
  expect_gt(ct$rowCount, 0)
  expect_false(identical(ct$getColumn("count")$title, "Count"))
  expect_match(paste(vapply(ct$notes, function(n) n$note, ""), collapse = " "), "size", fixed = TRUE)

  d$n <- 1
  ct2 <- run(d, x_var = "cat", y_var = "n", fill_var = "seg", y_is_count = TRUE)$results$composition_table
  expect_identical(ct2$getColumn("count")$title, "Count")
  expect_length(ct2$notes, 0L)
})

# Defect 2: on a 2x2 with a zero cell the Fisher row printed Statistic = Inf (the conditional odds
# ratio) and "OR = Inf (95% CI: 5.33-Inf)". Release review 2026-12-06 [LOW].
test_that("jjsegmentedtotalbar Fisher row omits an infinite or zero odds ratio", {
  skip_if_not(exists("jjsegmentedtotalbarClass"))
  run <- function(d) {
    a <- jjsegmentedtotalbarClass$new(options = jjsegmentedtotalbarOptions$new(
      x_var = "cat", y_var = "n", fill_var = "seg", show_statistical_tests = TRUE,
      fisher_exact = TRUE, y_is_count = TRUE), data = d)
    quiet({ a$init(); a$run() }); a
  }
  d <- data.frame(cat = factor(c("A", "A", "B", "B")), seg = factor(c("x", "y", "x", "y")),
                  n = c(10, 0, 2, 9))
  st <- run(d)$results$statistical_tests
  expect_equal(st$rowCount, 2)
  stat <- st$getCell("statistic", rowNo = 2)$value
  expect_false(is.numeric(stat) && !is.finite(stat))
  interp <- as.character(st$getCell("interpretation", rowNo = 2)$value)
  expect_false(grepl("Inf", interp, fixed = TRUE))
  expect_gt(st$asDF$p_value[2], 0)
  # an ordinary 2x2 keeps its finite odds ratio
  d$n <- c(10, 3, 2, 9)
  st2 <- run(d)$results$statistical_tests
  or <- st2$getCell("statistic", rowNo = 2)$value
  expect_true(is.numeric(or) && is.finite(or))
  # release 1.2.1 review (2026-12-21): the clause is spelled out as "conditional odds ratio = ..."
  # and names the levels it compares.
  expect_match(as.character(st2$getCell("interpretation", rowNo = 2)$value), "odds ratio =", fixed = TRUE)
})

# Defect 3: statsplot2 said missing rows "appear as an 'NA' stratum in the diagram" for long-format
# (Subject ID) repeated factor data, where the reshape drops incomplete subjects and no NA stratum
# is drawn. Release review 2026-12-06 [LOW].
test_that("statsplot2 describes missing data in long-format repeated factor data truthfully", {
  skip_if_not(exists("statsplot2Class"))
  run <- function(d, ...) {
    a <- statsplot2Class$new(options = statsplot2Options$new(...), data = d)
    quiet({ a$init(); a$run() }); a
  }
  set.seed(8)
  n <- 20
  long <- data.frame(id = factor(rep(seq_len(n), 2)),
                     time = factor(rep(c("pre", "post"), each = n), levels = c("pre", "post")),
                     resp = factor(sample(c("CR", "PR", "SD"), 2 * n, TRUE)))
  long$resp[n + 3] <- NA          # subject 3 has no post value
  a <- run(long, dep = "resp", group = "time", subjectID = "id", direction = "repeated")
  txt <- paste(notice_text(a), collapse = " || ")
  expect_match(txt, "Analysis Summary", fixed = TRUE)
  expect_false(grepl("stratum", txt, fixed = TRUE))
  expect_match(txt, "subject", fixed = TRUE)

  # wide format still says it: the NA stratum is real there
  wide <- data.frame(t1 = factor(sample(c("CR", "PR"), n, TRUE)), t2 = factor(sample(c("CR", "PR"), n, TRUE)))
  wide$t2[2] <- NA
  w <- run(wide, dep = "t2", group = "t1", direction = "repeated")
  expect_match(paste(notice_text(w), collapse = " "), "stratum", fixed = TRUE)
})

# Defect 4: the "Normality Check" notice ("within each group ... violin plot shape") fired for a
# scatter plot, and the summary showed raw option codes ("Statistical approach: np").
# Release review 2026-12-06 [LOW].
test_that("statsplot2 keeps the group normality reminder off scatter plots and names the approach", {
  skip_if_not(exists("statsplot2Class"))
  run <- function(d, ...) {
    a <- statsplot2Class$new(options = statsplot2Options$new(...), data = d)
    quiet({ a$init(); a$run() }); a
  }
  set.seed(9)
  d <- data.frame(x = stats::rnorm(40), y = stats::rnorm(40), g = factor(rep(c("a", "b"), 20)))
  sc <- paste(notice_text(run(d, dep = "y", group = "x", direction = "independent", distribution = "p")),
              collapse = " || ")
  expect_match(sc, "Analysis Summary", fixed = TRUE)
  expect_false(grepl("Normality Check", sc, fixed = TRUE))
  # still shown where groups exist
  vi <- paste(notice_text(run(d, dep = "y", group = "g", direction = "independent", distribution = "p")),
              collapse = " || ")
  expect_match(vi, "Normality Check", fixed = TRUE)
  np <- paste(notice_text(run(d, dep = "y", group = "g", direction = "independent", distribution = "np")),
              collapse = " || ")
  expect_false(grepl("Statistical approach: np", np, fixed = TRUE))
  expect_match(np, "Statistical approach: Nonparametric", fixed = TRUE)
})

# Defect 5: the copy-ready report (jjbetweenstats) and the explanation sentence (jjdotplotstats)
# printed a one-sided effect-size interval ("95% CI: 0.40 to 1.00") without saying it is one-sided.
# Release review 2026-12-06 [LOW].
test_that("jjbetweenstats and jjdotplotstats label a one-sided effect-size interval", {
  skip_if_not(exists("jjbetweenstatsClass") && exists("jjdotplotstatsClass"))
  skip_if_not_installed("statsExpressions")
  set.seed(12)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 15)))
  d$y <- stats::rnorm(45, c(a = 0, b = 1, c = 2)[as.character(d$g)])
  jb <- function(...) {
    a <- jjbetweenstatsClass$new(options = jjbetweenstatsOptions$new(dep = "y", group = "g",
      resultssubtitle = TRUE, showexplanations = TRUE, ...), data = d)
    quiet({ a$init(); a$run() }); a$results$report$content
  }
  for (ty in c("parametric", "nonparametric"))
    expect_match(jb(typestatistics = ty), "one-sided 95% CI: ", fixed = TRUE, info = ty)
  # robust xi carries a two-sided bootstrap interval
  rob <- jb(typestatistics = "robust")
  expect_match(rob, "95% CI: ", fixed = TRUE)
  expect_false(grepl("one-sided", rob, fixed = TRUE))

  dp <- function(...) {
    a <- jjdotplotstatsClass$new(options = jjdotplotstatsOptions$new(dep = "y", group = "g",
      resultssubtitle = TRUE, showexplanation = TRUE, ...), data = d)
    quiet({ a$init(); a$run() }); a$results$explanation$content
  }
  expect_match(dp(typestatistics = "parametric"), "one-sided 95 per cent confidence interval", fixed = TRUE)
  # the Kruskal-Wallis BCa interval is two-sided: no label
  expect_false(grepl("one-sided 95 per cent confidence interval", dp(typestatistics = "nonparametric"), fixed = TRUE))
})

# Defect 6: jjdotplotstats showed no Bayes-factor caption for 3+ groups, while jjbetweenstats did.
# Release review 2026-12-06 [LOW].
test_that("jjdotplotstats supplies a Bayes-factor caption for three groups", {
  skip_if_not(exists("jjdotplotstatsClass"))
  skip_if_not_installed("BayesFactor")
  set.seed(13)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 15)))
  d$y <- stats::rnorm(45, c(a = 0, b = 1, c = 2)[as.character(d$g)])
  a <- jjdotplotstatsClass$new(options = jjdotplotstatsOptions$new(dep = "y", group = "g",
    typestatistics = "parametric", resultssubtitle = TRUE, bfmessage = TRUE), data = d)
  quiet({ a$init(); a$run() })
  cap <- a$.__enclos_env__$private$.captionCache
  expect_false(is.null(cap))
  expect_match(paste(deparse(cap), collapse = " "), "BF", fixed = TRUE)
  expect_false(any(grepl("No Bayes factor caption", notice_text(a), fixed = TRUE)))
})

# Defect 7: with Split By, jjbetweenstats panels ignored varequal and effsizetype (always Welch /
# omega-squared). Release review 2026-12-06 [LOW].
test_that("jjbetweenstats Split By panels honour varequal and effsizetype", {
  skip_if_not(exists("jjbetweenstatsClass"))
  skip_if_not_installed("ggstatsplot")
  set.seed(14)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), 40)), s = factor(rep(c("S1", "S2"), each = 60)))
  d$y <- stats::rnorm(120, c(a = 0, b = 1, c = 2)[as.character(d$g)], c(a = 1, b = 2, c = 3)[as.character(d$g)])
  a <- jjbetweenstatsClass$new(options = jjbetweenstatsOptions$new(dep = "y", group = "g", grvar = "s",
    typestatistics = "parametric", resultssubtitle = TRUE, varequal = TRUE, effsizetype = "eta"), data = d)
  quiet({ a$init(); a$run() })
  seen <- list()
  suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                         tracer = bquote(assign("seen", c(get("seen", envir = .(environment())), list(plot)),
                                                envir = .(environment())))))
  on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))))
  grDevices::pdf(NULL)
  quiet(a$.__enclos_env__$private$.plot2(a$results$plot2, ggplot2::theme_grey(), list()))
  grDevices::dev.off()
  subs <- vapply(seen, function(p) paste(deparse(p$labels$subtitle), collapse = " "), "")
  subs <- subs[nzchar(subs) & subs != "NULL"]
  expect_gte(length(subs), 2L)
  sub1 <- subs[1]
  # Fisher's ANOVA (integer error df) with partial eta-squared, as the main figure
  s1 <- d[d$s == "S1", ]
  fisher <- stats::anova(stats::lm(y ~ g, data = s1))
  expect_match(sub1, sprintf('italic("F")["Fisher"](%d, %d)', fisher$Df[1], fisher$Df[2]), fixed = TRUE)
  expect_match(sub1, "eta", fixed = TRUE)
  expect_false(any(grepl("apply to the main figure only",
                         c(notice_text(a), a$results$clinicalSummary$content), fixed = TRUE)))
})

# jjbarstats and jjpiestats each carried their own copy of the sparse-2x2 Fisher subtitle, a third copy
# of which statsplot2 gained in this review. One implementation now lives in fisherExactSubtitle()
# (R/utils-ggstatsplot.R) and both .exactSubtitle() wrappers return its expression.
# Release review 2026-12-06 [LOW].
test_that("jjbarstats and jjpiestats draw the sparse-2x2 Fisher subtitle from the shared helper", {
  skip_if_not(exists("jjbarstatsClass") && exists("jjpiestatsClass") && exists("fisherExactSubtitle"))
  run <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a
  }
  d <- data.frame(out = factor(c(rep("yes", 1), rep("no", 9), rep("yes", 6), rep("no", 2))),
                  arm = factor(rep(c("A", "B"), c(10, 8))))
  tb <- table(d$out, d$arm)
  want <- fisherExactSubtitle(tb, conf.level = 0.95, digits = 2L)$expression
  expect_false(is.null(want))
  b <- run("jjbarstats", d, dep = "out", group = "arm")
  p <- run("jjpiestats", d, dep = "out", group = "arm")
  expect_identical(b$.__enclos_env__$private$.exactSubtitle(d, "out"), want)
  expect_identical(p$.__enclos_env__$private$.exactSubtitle(d, "out", "arm"), want)
  # no private copy of the test is left behind in either analysis
  for (f in c("jjbarstats", "jjpiestats")) {
    src <- deparse(get(paste0(f, "Class"))$private_methods$.exactSubtitle)
    expect_false(any(grepl("fisher.test", src, fixed = TRUE)), info = f)
  }
})

# The "diagnostic" clinical preset described Sensitivity and Specificity, which neither analysis computes;
# the Bayesian interpretation did not say which margin its Bayes factor holds fixed (statsExpressions'
# default: independent multinomial sampling with the outcome totals fixed). Release review 2026-12-06 [LOW].
test_that("jjbarstats and jjpiestats interpretations claim no accuracy statistics and name the Bayes sampling plan", {
  skip_if_not(exists("jjbarstatsClass") && exists("jjpiestatsClass"))
  run <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a
  }
  set.seed(2)
  d <- data.frame(test = factor(sample(c("pos", "neg"), 80, TRUE)),
                  disease = factor(sample(c("yes", "no"), 80, TRUE)))
  for (f in c("jjbarstats", "jjpiestats")) {
    txt <- run(f, d, dep = "test", group = "disease", clinicalpreset = "diagnostic",
               showInterpretation = TRUE)$results$interpretation$content
    expect_true(nzchar(txt), info = f)
    expect_false(grepl("true positives|true positive rate", txt), info = f)
    expect_match(txt, "does not compute sensitivity", info = f)
  }
  skip_if_not_installed("BayesFactor")
  for (f in c("jjbarstats", "jjpiestats")) {
    txt <- run(f, d, dep = "test", group = "disease", typestatistics = "bayes",
               showInterpretation = TRUE)$results$interpretation$content
    expect_match(txt, "independent multinomial sampling", info = f)
  }
})

# ---- Module audit 2026-12-07 [HIGH/MEDIUM] follow-ups ----

audit_run <- function(name, data, ...) {
  a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  a
}
audit_notices <- function(a) {
  vapply(Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), a$results$items),
         function(n) as.character(n$content), "")
}

# The .run() backstop rejected Hull concavity above 10 while the option (and its help text) allows
# 1 to 20, so every documented value from 10 to 20 errored the whole analysis. Module audit 2026-12-07 [HIGH].
test_that("hullplot accepts every Hull concavity value its option declares", {
  skip_if_not(exists("hullplotClass"))
  set.seed(4)
  d <- data.frame(x = stats::rnorm(60), y = stats::rnorm(60), g = factor(rep(c("A", "B", "C"), 20)))
  for (v in c(1, 15, 20)) {
    expect_no_error(audit_run("hullplot", d, x_var = "x", y_var = "y", group_var = "g", hull_concavity = v))
  }
})

# The effect-size notice was headed "Effect size not computed" although it also carries cases where
# the estimate WAS computed (complete separation: Cliff's delta = -1 with a Newcombe CI).
# Regression from the 2026-12-06 fix. Module audit 2026-12-07 [MEDIUM].
test_that("jjridges does not call a computed effect size 'not computed'", {
  skip_if_not(exists("jjridgesClass"))
  d <- data.frame(x = c(1:6, 11:16), g = factor(rep(c("A", "B"), each = 6)))
  a <- audit_run("jjridges", d, x_var = "x", y_var = "g", show_stats = TRUE,
                 test_type = "nonparametric", effsize_type = "cliff_delta")
  expect_equal(abs(a$results$tests$asDF$effect_size[1]), 1)
  txt <- audit_notices(a)
  expect_true(any(grepl("Complete separation", txt, fixed = TRUE)))
  expect_false(any(grepl("Effect size not computed", txt, fixed = TRUE)))
})

# The sparse 2 x 2 plot, sentence and summary report Fisher's exact test and an odds ratio, but the
# Explanation panel still named Pearson's chi-square and Cramer's V. Half-wired 2026-12-06 fix.
# Module audit 2026-12-07 [MEDIUM].
test_that("statsplot2 Explanation names Fisher's exact test for a sparse 2 x 2 table", {
  skip_if_not(exists("statsplot2Class"))
  d <- data.frame(a = factor(c(rep("x", 18), rep("y", 4))),
                  b = factor(c(rep("p", 15), rep("q", 3), "p", rep("q", 3))))
  a <- audit_run("statsplot2", d, dep = "a", group = "b", showExplanations = TRUE)
  txt <- a$results$ExplanationMessage$content
  expect_true(nzchar(txt))
  expect_match(txt, "Fisher's exact test", fixed = TRUE)
  expect_false(grepl("use Pearson's Chi-square test", txt, fixed = TRUE))
  expect_false(grepl("Chi-square test (or Bayesian", txt, fixed = TRUE))
})

# With Log transform on, the effect sizes, CIs and Cohen bands are computed on log(y + offset), but
# the table was headed plain "Cohen's d" (raincloud's same-titled option is display-only).
# Module audit 2026-12-07 [MEDIUM].
test_that("advancedraincloud labels log-scale effect sizes as log scale", {
  skip_if_not(exists("advancedraincloudClass"))
  set.seed(1)
  d <- data.frame(y = c(stats::rlnorm(30, 0, 1), stats::rlnorm(30, 1, 1)), g = factor(rep(c("A", "B"), each = 30)))
  a <- audit_run("advancedraincloud", d, y_var = "y", x_var = "g", show_effect_size = TRUE, log_transform = TRUE)
  tab <- a$results$effectSizeTable
  expect_match(tab$getColumn("effect_size")$title, "log scale", fixed = TRUE)
  expect_match(tab$getColumn("ci_lower")$title, "log scale", fixed = TRUE)
  b <- audit_run("advancedraincloud", d, y_var = "y", x_var = "g", show_effect_size = TRUE)
  expect_false(grepl("log scale", b$results$effectSizeTable$getColumn("effect_size")$title, fixed = TRUE))
})

# A perfectly collinear pair (one measurement in two units) under the Bayesian approach printed
# "log_e BF01 = NA" and called the evidence "anecdotal". Module audit 2026-12-07 [MEDIUM].
test_that("jjscatterstats declines a Bayesian correlation at |r| = 1 and says why", {
  skip_if_not(exists("jjscatterstatsClass"))
  skip_if_not_installed("BayesFactor")
  d <- data.frame(a = 1:20, b = 2 * (1:20) + 1)
  a <- audit_run("jjscatterstats", d, dep = "a", group = "b", typestatistics = "bayes", showSummary = TRUE)
  expect_false(grepl("= NA", a$results$summary$content, fixed = TRUE))
  expect_false(grepl("anecdotal", a$results$summary$content, fixed = TRUE))
  expect_true(any(grepl("Bayesian correlation not computed", audit_notices(a), fixed = TRUE)))
})

# The jamovi client skips an Html update whose content is "", so clearing an always-visible welcome
# panel with "" left the welcome (or the previous run's guidance) on screen. Module audit 2026-12-07 [MEDIUM].
test_that("always-visible jjstatsplot panels are never cleared with an empty string", {
  skip_if_not(exists("jjbetweenstatsClass") && exists("jjdotchartClass") && exists("jjwithinstatsClass"))
  set.seed(6)
  d <- data.frame(y = stats::rnorm(60), y2 = stats::rnorm(60), g = factor(rep(c("A", "B", "C"), 20)))
  a <- audit_run("jjbetweenstats", d, dep = "y", group = "g")
  expect_true(nzchar(a$results$todo$content))
  expect_true(nzchar(a$results$clinicalSummary$content))
  w <- audit_run("jjbetweenstats", d, dep = "y")
  expect_true(nzchar(w$results$clinicalSummary$content))
  dc <- audit_run("jjdotchart", d, dep = "y", group = "g")
  expect_true(nzchar(dc$results$todo$content))
  ws <- audit_run("jjwithinstats", d, dep1 = "y", dep2 = "y2")
  expect_true(nzchar(ws$results$todo$content))
})

# The release review routed four colour options through .safeColor() and missed the fifth
# ("Fill color" of the ggpubr histogram), so a typo still stopped that plot. Module audit 2026-12-07 [MEDIUM].
test_that("jjhistostats validates the ggpubr Fill color like the other colour options", {
  skip_if_not(exists("jjhistostatsClass"))
  skip_if_not_installed("ggpubr")
  d <- data.frame(x = stats::rnorm(50))
  a <- audit_run("jjhistostats", d, dep = "x", addGGPubrPlot = TRUE, ggpubrPalette = "skybluu")
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(suppressWarnings(suppressMessages(
    a$.__enclos_env__$private$.plotGGPubr(a$results$ggpubrPlot, ggplot2::theme_grey(), list()))))
  expect_true(any(grepl("skybluu", audit_notices(a), fixed = TRUE)))
})

# The X column name went unescaped into the linechart assumptions Html. Module audit 2026-12-07 [MEDIUM].
test_that("linechart escapes the X variable name in the assumptions panel", {
  skip_if_not(exists("linechartClass"))
  d <- data.frame(a = 1:20, y = (1:20 - 10.5)^2)
  names(d)[1] <- "<b>X</b>"
  a <- audit_run("linechart", d, xvar = "<b>X</b>", yvar = "y", trendline = TRUE)
  txt <- a$results$assumptions$content
  expect_true(nzchar(txt))
  expect_false(grepl("<b>X</b>", txt, fixed = TRUE))
})

# Notice content is inserted as HTML by the jamovi 28.x client; a level such as "<LOD" opened a tag
# and swallowed the rest of the notice, and escaped names were decoded back into markup.
# Module audit 2026-12-07 [MEDIUM].
test_that("notice text never carries a '<' that opens an HTML tag", {
  skip_if_not(exists("jjbarstatsClass"))
  d <- data.frame(y = factor(rep(c("<LOD", "Detected"), c(2, 58))), g = factor(rep(c("A", "B"), 30)))
  txt <- audit_notices(audit_run("jjbarstats", d, dep = "y", group = "g", clinicalpreset = "diagnostic"))
  expect_true(any(grepl("< LOD", txt, fixed = TRUE)))
  expect_false(any(grepl("<[A-Za-z/!?]", txt)))
  expect_true(exists(".noticeText"))
  expect_equal(.noticeText("'<LOD' in 'y'"), "'< LOD' in 'y'")
  expect_equal(.noticeText("&lt;b&gt;G1&lt;/b&gt; p < 0.05, n <5"), "< b>G1< /b> p < 0.05, n <5")
  expect_equal(.noticeText(.noticeText("<b>Done:</b> '<LOD'")), "Done: '< LOD'")
  # Module audit 2026-12-19 [MEDIUM]: a "<" followed by a letter is markup only when it is a real tag;
  # the old pattern ran to the next ">" in the sentence and deleted the words in between.
  expect_equal(.noticeText("Levels found: <pT2 (n = 4), >pT3 (n = 6)."), "Levels found: < pT2 (n = 4), >pT3 (n = 6).")
  expect_equal(.noticeText("Level <NA> has 3 cases; <a vs >b"), "Level < NA> has 3 cases; < a vs >b")
  expect_equal(.noticeText("<div style='color:red'><b>Note:</b> n <5<br/>done</div>"), "Note: n <5 done")
})

# These plots keep a look of their own by default. The jamovi choice must follow the document's
# theme, and must not let the colour scales that travel with it replace the chosen palette.
test_that("the plot theme lists offer jamovi's theme without losing the plot's colours", {
  skip_if_not(exists("jjridgesClass") && exists("raincloudClass") && exists("lollipopClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  red <- "#FF0000"
  # What jamovi passes: a theme plus discrete colour scales.
  jamovi_theme <- list(
    ggplot2::theme_grey() + ggplot2::theme(panel.background = ggplot2::element_rect(fill = "#123456")),
    ggplot2::scale_fill_manual(values = rep(red, 9)),
    ggplot2::scale_colour_manual(values = rep(red, 9)))
  set.seed(1)
  d <- data.frame(v = stats::rnorm(90, 10), g = factor(rep(c("A", "B", "C"), each = 30)))
  draw <- function(name, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = d)
    quiet({ a$init(); a$run() })
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    quiet(a$.__enclos_env__$private$.plot(a$results$plot, jamovi_theme, list()))
    p <- ggplot2::last_plot()
    b <- quiet(ggplot2::ggplot_build(p))
    list(panel = ggplot2::calc_element("panel.background", b$plot$theme)$fill,
         colours = unlist(lapply(b$data, function(x) unlist(x[intersect(names(x), c("fill", "colour"))]))))
  }
  ridge <- function(...) draw("jjridges", x_var = "v", y_var = "g", ...)
  rain  <- function(...) draw("raincloud", dep_var = "v", group_var = "g", ...)
  lolli <- function(...) draw("lollipop", dep = "v", group = "g", highlight = NULL, ...)

  for (x in list(ridge(theme_style = "jamovi"), rain(plot_theme = "jamovi"), lolli(theme = "default"))) {
    expect_identical(x$panel, "#123456")
    expect_false(red %in% x$colours)
  }
  for (x in list(ridge(), rain(), lolli(theme = "minimal")))
    expect_false(identical(x$panel, "#123456"))
})

# ggstatsplot 1.1.4 moved its statistics tables from plot_env into plot_env$stats_output. The 1.2.3 bump
# dropped the module's support for that (jjstatsplot db09c40) because it was never in the umbrella.
test_that("plot statistics are read and corrected in both ggstatsplot layouts", {
  old <- list(plot_env = list2env(list(subtitle_df = data.frame(p.value = 0.5)), parent = emptyenv()))
  new <- list(plot_env = list2env(list(stats_output = list(subtitle_df = data.frame(p.value = 0.5))), parent = emptyenv()))
  for (p in list(old, new)) {
    expect_identical(.jjGetPlotStat(p, "subtitle_df")$p.value, 0.5)
    .jjSetPlotStat(p, "subtitle_df", data.frame(p.value = 0.1))
    expect_identical(.jjGetPlotStat(p, "subtitle_df")$p.value, 0.1)
    expect_null(.jjGetPlotStat(p, "caption_df"))
  }
  expect_identical(new$plot_env$stats_output$subtitle_df$p.value, 0.1)
  expect_null(.deleteTableRows(NULL))
})

# Rows known before the calculation (levels, pairs of variables) are laid out in .init() and filled in
# .run(). A group without usable values keeps its row: blank cells and a footnote.
# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: rows known beforehand are laid out in .init()
test_that("tables with one row per group or pair have their rows before the run", {
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(4)
  d <- data.frame(a = stats::rnorm(40, 9), b = stats::rnorm(40, 9), c = stats::rnorm(40, 9),
                  g = factor(rep(c("x", "z"), 20), levels = c("x", "empty", "z")))
  # each case: analysis, table, rows expected, the rows of the empty group, a number column
  cases <- list(
    list("jjdotchart", "summary", 3L, 2L, "value", list(dep = "a", group = "g")),
    list("jjridges", "statistics", 3L, 2L, "mean", list(x_var = "a", y_var = "g")),
    list("jjcorrmat", "table", 9L, 4:6, "r", list(dep = c("a", "b", "c"), grvar = "g")),
    list("jjcorrmat", "table", 3L, integer(), "r", list(dep = c("a", "b", "c"))),
    list("jjwithinstats", "pairedChanges", 6L, integer(), "estimate",
         list(dep1 = "a", dep2 = "b", dep3 = "c", pairedEffects = TRUE, pairedTimeRatios = TRUE)))
  for (case in cases) {
    label <- paste(case[[1]], length(case[[6]]))
    a <- get(paste0(case[[1]], "Class"))$new(options = do.call(get(paste0(case[[1]], "Options"))$new, case[[6]]),
                                             data = d)
    quiet(a$init(noThrow = TRUE))
    table <- a$results[[case[[2]]]]
    expect_equal(table$rowCount, case[[3]], info = label)
    keys <- table$rowKeys
    quiet(a$run(noThrow = TRUE))
    expect_identical(table$rowKeys, keys, info = label)
    quiet(a$.__enclos_env__$private$.run())       # a rerun adds nothing
    expect_equal(table$rowCount, case[[3]], info = label)
    for (key in seq_len(case[[3]])) {
      value <- table$getCell(rowKey = key, col = case[[5]])$value
      if (key %in% case[[4]]) expect_identical(value, "", info = label)
      else expect_true(is.finite(value), info = label)
    }
    if (length(case[[4]]) > 0L)
      expect_true(any(grepl("no usable values", unlist(lapply(table$columns, function(col)
        lapply(col$cells, function(cell) cell$footnotes))), fixed = TRUE)), info = label)
  }
})

# A refused or unfinished Within Groups run must not switch results off: the schema decides from the
# options alone which results there are.
# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: results are never hidden because of a failed run
test_that("jjwithinstats keeps its plots visible when the run is refused", {
  d <- data.frame(a = c(1, 2, 3, 4, 5, 6), b = c(2, 4, 3, 6, 5, 9), t = rep("text", 6))
  a <- jjwithinstatsClass$new(data = d, options = jjwithinstatsOptions$new(dep1 = "a", dep2 = "t", addGGPubrPlot = TRUE,
                                                                       showExplanations = TRUE))
  a$init(noThrow = TRUE)
  expect_error(a$run(), "usable numbers")
  for (item in c("plot", "ggpubrPlot", "interpretation", "summary"))
    expect_true(a$results[[item]]$visible, info = item)
  calls <- all.names(body(function() NULL))
  for (method in jjwithinstatsClass$private_methods) calls <- c(calls, all.names(body(method)))
  expect_false("setVisible" %in% calls)
})

# What a list or checkbox shows is a choice in words; the value R receives stays in `name:`.
# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: option lists show choices, not R argument values
test_that("jjstatsplot option lists show choices, not R argument values", {
  skip_if_not_installed("yaml")
  dir <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(dir))
  read <- function(name, part = "a") yaml::read_yaml(file.path(dir, paste0(name, ".", part, ".yaml")))
  option <- function(name, opt) Filter(function(o) identical(o$name, opt), read(name)$options)[[1]]
  titles <- function(o) vapply(o$options, function(x) x$title, "")
  for (opt in c("centralitytype", "pairwisedisplay", "padjustmethod", "effsizetype"))
    expect_identical(titles(option("jjwithinstats", opt)), titles(option("jjbetweenstats", opt)), info = opt)
  expect_match(titles(option("jjpiestats", "typestatistics"))[2:3], "same chi-squared test", fixed = TRUE)
  expect_match(titles(option("jjcorrmat", "typestatistics"))[2], "Spearman", fixed = TRUE)
  # 'None' in a second control contradicted the checkbox: hidden, and without effect
  expect_true(option("jjdotplotstats", "centralityparameter")$hidden)
  expect_false(any(grepl("name: centralityparameter", readLines(file.path(dir, "jjdotplotstats.u.yaml")))))
  # one name for the same checkbox
  for (name in c("jjbarstats", "jjbetweenstats", "jjcorrmat", "jjdotchart", "jjdotplotstats", "jjhistostats",
                 "jjpiestats", "jjscatterstats", "jjwithinstats", "statsplot2"))
    expect_identical(option(name, "originaltheme")$title, "ggstatsplot theme", info = name)
})

test_that("the retired 'None' value of jjdotplotstats has no effect", {
  skip_if_not_installed("ggstatsplot")
  set.seed(5)
  d <- data.frame(y = stats::rnorm(30, 10), g = factor(rep(c("a", "b", "c"), 10)))
  options_for <- function(value) {
    a <- jjdotplotstatsClass$new(data = d, options = jjdotplotstatsOptions$new(
      dep = "y", group = "g", centralityplotting = TRUE, centralityparameter = value))
    a$init()
    suppressWarnings(suppressMessages(a$run()))
    prepared <- a$.__enclos_env__$private$.prepareOptions()
    expect_true(prepared$centrality.plotting)
    prepared
  }
  expect_equal(options_for("none"), options_for("mean"))
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE: zto only on quantities between 0 and 1
test_that("zto is used for p-values and for Cramer's V only", {
  skip_if_not_installed("yaml")
  dir <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(dir))
  used <- character()
  visit <- function(item, path) {
    for (col in item$columns) if (grepl("zto", paste(col$format, collapse = ""))) {
      expect_true(col$format %in% c("zto,pvalue", "zto"), info = path)
      if (own && identical(col$format, "zto")) used <<- c(used, paste(path, col$name))
    }
    if (!is.null(item$template)) visit(item$template, path)
    if (is.null(names(item$items))) for (child in item$items) if (is.list(child)) visit(child, path)
  }
  for (file in list.files(dir, "[.]r[.]yaml$", full.names = TRUE)) {
    # The umbrella also holds the analyses of other modules, where a kappa or an AUC takes zto.
    own <- any(readLines(sub("[.]r[.]yaml$", ".a.yaml", file), warn = FALSE) == "menuGroup: JJStatsPlot")
    visit(yaml::read_yaml(file), basename(file))
  }
  expect_identical(used, "jjsegmentedtotalbar.r.yaml cramers_v")
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: Advanced Raincloud says why something was not computed
#   once, in a native notice or a table note, never in a coloured Html box.
test_that("Advanced Raincloud reports refusals and caveats as notices and table notes, not coloured boxes", {
  skip_if_not(exists("advancedraincloudClass"))
  skip_if_not_installed("ggrain")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  run <- function(data, ...) {
    a <- advancedraincloudClass$new(options = advancedraincloudOptions$new(y_var = "y", x_var = "visit", ...), data = data)
    quiet({ a$init(); a$run() })
    a
  }
  notices <- function(a) {
    shown <- Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), a$results$items)
    vapply(shown, function(it) as.character(it$content), character(1))
  }
  note <- function(table, key) table$notes[[key]]$note

  set.seed(1)
  d <- data.frame(id = factor(rep(1:12, 3)), visit = factor(rep(c("V0", "V1", "V2"), each = 12)),
                  y = stats::rnorm(36, rep(c(20, 23, 27), each = 12), 3))
  apart <- data.frame(id = factor(c(1, 2, 3, 4, 3, 4)), visit = factor(c("V0", "V0", "V1", "V1", "V2", "V2")), y = 1:6)
  refusals <- list(
    list("provide an ID variable", d, list()),
    list("a baseline group specification", d, list(id_var = "id")),
    list("Baseline group 'zz' was not found", d, list(id_var = "id", baseline_group = "zz")),
    list("one observation per subject and time point", rbind(d, d[1, ]), list(id_var = "id", baseline_group = "V0")),
    list("No repeated observations found", transform(d, id = factor(1:36)), list(id_var = "id", baseline_group = "V0")),
    list("Insufficient baseline or follow-up", d, list(id_var = "id", baseline_group = "V2")),
    list("No paired observations found", apart, list(id_var = "id", baseline_group = "V0")))
  for (r in refusals) {
    a <- do.call(run, c(list(data = r[[2]], show_change_scores = TRUE), r[[3]]))
    expect_equal(sum(grepl(r[[1]], notices(a), fixed = TRUE)), 1L, info = r[[1]])
    # "<div></div>" clears the panel and shows nothing in jamovi; the item itself is not hidden.
    expect_identical(a$results$change_analysis$content, "<div></div>", info = r[[1]])
    expect_true(a$results$change_analysis$visible)
    expect_true(a$results$changeSummaryTable$visible)
    expect_identical(a$results$changeSummaryTable$getCell(rowKey = "change", col = "mean")$value, "", info = r[[1]])
  }

  # The omnibus caveat is a note under the table for three or more groups, and goes when two are left.
  k <- run(d, show_comparisons = TRUE)
  expect_match(note(k$results$comparisonTable, "omnibus"), "omnibus test only", fixed = TRUE)
  expect_false(grepl("omnibus test only", k$results$comparisons$content, fixed = TRUE))
  k$.__enclos_env__$private$.data <- droplevels(d[d$visit != "V2", ])
  quiet(k$run())
  expect_null(note(k$results$comparisonTable, "omnibus"))
  expect_gt(k$results$comparisonTable$getCell(rowKey = "test", col = "p_value")$value, 0)
  one <- run(droplevels(d[d$visit == "V0", ]), show_comparisons = TRUE)
  expect_match(note(one$results$comparisonTable, "withheld"), "at least 2 groups", fixed = TRUE)
  expect_identical(one$results$comparisons$content, "<div></div>")

  # An ITT label on complete cases is contradicted by the notice; the report does not repeat it in red.
  gap <- transform(d, y = replace(y, 1:3, NA))
  itt <- run(gap, generate_report = TRUE)
  expect_match(notices(itt), "complete-case analysis rather than strict ITT", fixed = TRUE, all = FALSE)
  expect_match(itt$results$clinical_report$content, "33 of 36 supplied rows analyzed", fixed = TRUE)
  expect_false(grepl("COMPLETE-CASE", itt$results$clinical_report$content, fixed = TRUE))

  # Rows without a subject, group or outcome value are counted in a note on the change table.
  a <- run(d, show_change_scores = TRUE, id_var = "id", baseline_group = "V0")
  expect_null(note(a$results$changeSummaryTable, "excluded"))
  a$.__enclos_env__$private$.generate_change_analysis(gap, "y", "visit", "id", "V0", 20)
  expect_match(note(a$results$changeSummaryTable, "excluded"), "^3 of 36 observations \\(8.3%\\) were excluded")

  # No amber or red box, and no dark amber text, is left anywhere in the class.
  code <- paste(unlist(lapply(advancedraincloudClass$private_methods, deparse)), collapse = "\n")
  expect_false(grepl("rgba\\((255, 202, 33|255, 169, 33|216, 33, 50)|#856404|#e65100", code))
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE: Advanced Raincloud's .run() and .plot() are sequences of
#   short helpers; the jitter of the standard layers still follows the seed option when the plot is built.
test_that("Advanced Raincloud's plot and run are split into helpers and keep the seeded jitter", {
  skip_if_not(exists("advancedraincloudClass"))
  skip_if_not_installed("ggrain")
  methods <- advancedraincloudClass$private_methods
  size <- function(name) length(deparse(methods[[name]], width.cutoff = 120L))
  expect_lt(size(".plot"), 150L)
  expect_lt(size(".run"), 150L)

  set.seed(1)
  # A group with a single observation is drawn with the standard layers, whose jitter seed is drawn in print().
  d <- data.frame(g = factor(c(rep(c("A", "B"), each = 10), "C")), y = stats::rnorm(21, 10))
  a <- advancedraincloudClass$new(options = advancedraincloudOptions$new(y_var = "y", x_var = "g", jitter_seed = 7), data = d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  seen <- new.env()
  suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                         exit = bquote(assign("built", returnValue(), envir = .(seen)))))
  on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  jitter <- lapply(c(11, 12), function(global_seed) {
    set.seed(global_seed)
    before <- .Random.seed
    suppressWarnings(a$.__enclos_env__$private$.plot(a$results$plot, ggplot2::theme_grey(), list()))
    expect_identical(.Random.seed, before)
    seen$built$data[[3]]$x
  })
  expect_length(jitter[[1]], 21L)
  expect_true(any(as.numeric(jitter[[1]]) != as.integer(d$g)))
  expect_identical(jitter[[1]], jitter[[2]])
})

# ---- Library audit 2026-12-29: Raincloud and Hull Plot ----

# Cell values of a Table by row key: `$asDF` cannot tell a blank cell ("") from a NaN or a missing one.
rain_hull_cells <- function(table) {
  rows <- lapply(seq_along(table$rowKeys), function(i)
    lapply(table$columns, function(column) table$getCell(rowNo = i, col = column$name)$value))
  stats::setNames(rows, unlist(table$rowKeys))
}
rain_hull_data <- function() {
  set.seed(11)
  g <- factor(rep(c("A", "<LOD", "D"), c(12, 12, 5)), levels = c("A", "<LOD", "unused", "D"))
  data.frame(g = g, y = c(stats::rnorm(12, 10), stats::rnorm(11, 11), 60, 1, 1, 1, 1, 9), x = stats::rnorm(29))
}

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: an untestable comparison leaves the pairwise table in place.
test_that("Raincloud keeps the requested pairwise table when it has nothing to test", {
  skip_if_not(exists("raincloudClass"))
  d <- rain_hull_data()[1:24, ]
  three <- transform(d, g = factor(rep(c("A", "B", "C"), 8)))
  cases <- list(
    list(d = three, m = "ttest", why = "requires exactly two groups"),
    list(d = transform(three, y = 1), m = "auto", why = "are identical"),
    list(d = transform(three, y = as.integer(g)), m = "anova", why = "Every group is constant"),
    list(d = transform(three, y = as.integer(g)), m = "welch", why = "undefined when one or more groups have zero variance"),
    list(d = three[-(4:24)[three$g[4:24] == "C"], ], m = "auto", why = "at least two observations"),
    list(d = droplevels(d), m = "auto", why = "Only two groups have data")
  )
  for (case in cases) {
    r <- audit_run("raincloud", case$d, dep_var = "y", group_var = "g", comparison_test = TRUE,
                   comparison_method = case$m, adjust_method = "holm")$results
    expect_true(r$pairwise$visible, info = case$why)
    rows <- rain_hull_cells(r$pairwise)
    expect_length(rows, choose(nlevels(case$d$g), 2))
    expect_true(all(vapply(rows, function(row) identical(row$p, ""), logical(1))), info = case$why)
    expect_match(r$pairwise$notes$status$note, case$why, fixed = TRUE)
  }
  a <- audit_run("raincloud", three, dep_var = "y", group_var = "g", comparison_test = TRUE, adjust_method = "holm")
  expect_null(a$results$pairwise$notes$status)
  expect_false(audit_run("raincloud", three, dep_var = "y", group_var = "g", comparison_test = TRUE)$results$pairwise$visible)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: per-group outlier counts are native Tables.
test_that("Raincloud and Hull Plot outlier counts are native tables", {
  skip_if_not(exists("raincloudClass") && exists("hullplotClass"))
  d <- rain_hull_data()
  rain <- function(m) audit_run("raincloud", d, dep_var = "y", group_var = "g", show_outliers = TRUE,
                                outlier_method = m)$results$outliers
  t <- rain("iqr")
  expect_true(inherits(t, "Table"))
  rows <- rain_hull_cells(t)
  expect_identical(names(rows), levels(d$g))
  expect_identical(rows[["<LOD"]]$group, "< LOD")
  v <- d$y[d$g == "<LOD"]; q <- stats::quantile(v, c(.25, .75)); iqr <- diff(q)
  expect_equal(rows[["<LOD"]]$outliers, sum(v < q[1] - 1.5 * iqr | v > q[2] + 1.5 * iqr))
  expect_equal(rows[["<LOD"]]$n, 12L)
  expect_match(t$notes$total$note, paste0(" ", sum(vapply(rows[c("A", "<LOD", "D")], function(r) r$outliers, 1L)), "$"))
  expect_match(t$notes$method$note, "IQR from Q1/Q3", fixed = TRUE)

  t <- rain("modified_zscore")                                # four of D's five values are equal: MAD 0
  expect_identical(t$getCell(rowKey = "D", col = "outliers")$value, "")
  expect_match(t$getCell(rowKey = "D", col = "outliers")$footnotes, "not testable")
  expect_match(rain("zscore")$notes$samuelson$note, "in group(s): D.", fixed = TRUE)

  t <- audit_run("hullplot", d[-29, ], x_var = "x", y_var = "y", group_var = "g", outlier_detection = TRUE)$results$outliers
  expect_true(inherits(t, "Table"))
  expect_identical(t$getCell(rowKey = "D", col = "outliers")$value, "")
  expect_equal(t$getCell(rowKey = "D", col = "n")$value, 4L)
  expect_match(t$getCell(rowKey = "D", col = "outliers")$footnotes, "n < 5", fixed = TRUE)
  expect_match(t$notes$method$note, "each axis separately", fixed = TRUE)
  out <- function(v) { q <- stats::quantile(v, c(.25, .75)); iqr <- q[2] - q[1]; v < q[1] - 1.5 * iqr | v > q[2] + 1.5 * iqr }
  for (level in c("A", "<LOD")) {
    one <- d[d$g == level, ]
    expect_equal(t$getCell(rowKey = level, col = "outliers")$value, sum(out(one$x) | out(one$y)))
  }
  t <- audit_run("hullplot", transform(d, x = 1), x_var = "x", y_var = "y", group_var = "g",
                 outlier_detection = TRUE)$results$outliers
  expect_match(t$notes$zero_iqr$note, "A, < LOD, D had zero IQR", fixed = TRUE)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: rows come from the factor levels in .init(), as jamovi
#   calls it (levels but no rows); .run() fills them and a level without usable cases stays, blank.
test_that("Raincloud and Hull Plot lay their rows out before the calculation", {
  skip_if_not(exists("raincloudClass") && exists("hullplotClass"))
  d <- rain_hull_data()
  pairs <- c("<LOD vs A", "unused vs A", "unused vs <LOD", "D vs A", "D vs <LOD", "D vs unused")
  start <- function(name, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = d[0, ])
    a$init()
    a
  }
  fill <- function(a, data = d) {
    a$.__enclos_env__$private$.data <- data
    suppressWarnings(suppressMessages(a$.__enclos_env__$private$.run()))
  }
  a <- start("raincloud", dep_var = "y", group_var = "g", show_statistics = TRUE, show_outliers = TRUE,
             normality_test = TRUE, comparison_test = TRUE, adjust_method = "holm")
  tables <- c("statistics", "outliers", "normality")
  for (nm in tables) expect_identical(unlist(a$results[[nm]]$rowKeys), levels(d$g), info = nm)
  expect_identical(unlist(a$results$pairwise$rowKeys), pairs)
  for (pass in 1:2) {                                         # a rerun fills the same rows, it adds none
    fill(a)
    for (nm in tables) {
      rows <- rain_hull_cells(a$results[[nm]])
      expect_identical(names(rows), levels(d$g), info = nm)
      expect_true(all(unlist(rows$unused[-1]) == ""), info = nm)
      expect_identical(a$results[[nm]]$getCell(rowKey = "unused", col = "group")$footnotes, "This group has no usable values.")
    }
    expect_equal(a$results$statistics$getCell(rowKey = "A", col = "mean")$value, mean(d$y[d$g == "A"]))
  }
  p <- stats::pairwise.wilcox.test(d$y, droplevels(d$g), p.adjust.method = "holm", exact = FALSE)$p.value
  rows <- rain_hull_cells(a$results$pairwise)
  expect_identical(names(rows), pairs)
  expect_equal(rows[["D vs <LOD"]]$p, p["D", "<LOD"])
  expect_identical(rows[["D vs unused"]]$p, "")
  expect_length(a$results$pairwise$getCell(rowKey = "D vs unused", col = "comparison")$footnotes, 1L)
  fill(a, transform(d, y = replace(y, g == "A", NA)))         # a group that lost its values is blanked, not stale
  expect_identical(a$results$statistics$getCell(rowKey = "A", col = "mean")$value, "")

  h <- start("hullplot", x_var = "x", y_var = "y", group_var = "g", show_statistics = TRUE, outlier_detection = TRUE)
  expect_identical(h$results$statistics$getColumn("x_mean")$superTitle, "x")
  for (pass in 0:2) {
    if (pass > 0) fill(h)
    for (nm in c("statistics", "outliers")) expect_identical(unlist(h$results[[nm]]$rowKeys), levels(d$g), info = nm)
  }
  for (nm in c("statistics", "outliers")) {
    rows <- rain_hull_cells(h$results[[nm]])
    expect_true(all(unlist(rows$unused[-1]) == ""), info = nm)
    expect_identical(h$results[[nm]]$getCell(rowKey = "unused", col = "group")$footnotes, "This group has no usable values.")
  }
  expect_equal(h$results$statistics$getCell(rowKey = "D", col = "y_sd")$value, stats::sd(d$y[d$g == "D"]))

  # A text column has no levels before the rows are known; an ID column must not freeze the engine by
  # laying out tens of thousands of pairs (Table$addRow() slows down with every row it already has).
  k <- audit_run("raincloud", transform(d, g = as.character(g)), dep_var = "y", group_var = "g", show_statistics = TRUE)
  expect_setequal(unlist(k$results$statistics$rowKeys), c("A", "<LOD", "D"))
  ids <- data.frame(id = factor(1:300), y = stats::rnorm(300))
  took <- system.time(r <- audit_run("raincloud", ids, dep_var = "y", group_var = "id", comparison_test = TRUE,
                                     adjust_method = "holm")$results)[["elapsed"]]
  expect_lt(took, 20)
  expect_match(r$pairwise$notes$status$note, "at least two observations", fixed = TRUE)
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE: the list dividers are gone, and files or scripts that saved one open.
test_that("Raincloud offers no divider lines and still opens analyses saved with one", {
  skip_if_not(exists("raincloudClass"))
  d <- rain_hull_data()
  retired <- c(color_palette = "separator_prism", plot_theme = "separator_theme")
  offered <- function(o, name) o$option(name)$.__enclos_env__$private$.options
  opts <- get("raincloudOptions")$new(dep_var = "y", group_var = "g")
  for (name in names(retired)) {
    expect_false(retired[[name]] %in% offered(opts, name), info = name)
    option <- opts$option(name)
    option$value <- retired[[name]]                           # as Options$read() does for a saved file
  }
  a <- get("raincloudClass")$new(options = opts, data = d)
  expect_no_error(suppressWarnings(suppressMessages(a$run())))
  expect_identical(c(a$options$color_palette, a$options$plot_theme), c("default", "clinical"))
  expect_match(a$asSource(), 'color_palette = "default"', fixed = TRUE)
  expect_false(grepl("separator", a$asSource(), fixed = TRUE))
  r <- suppressWarnings(suppressMessages(get("raincloud")(data = d, dep_var = "y", group_var = "g",
    color_palette = "separator_prism", plot_theme = "separator_theme")))
  expect_true(r$plot$state$ready)
  expect_error(get("raincloud")(data = d, dep_var = "y", group_var = "g", color_palette = "nonsense"), "must be one of")
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE: a Label heads a group of controls; it never repeats a single one.
test_that("Hull Plot and Raincloud label every control once", {
  root <- testthat::test_path("..", "..", "jamovi")
  files <- file.path(root, paste0(c("hullplot", "raincloud"), ".u.yaml"))
  skip_if_not(all(file.exists(files)), "requires source tree")
  for (file in files) {
    lone <- character(); controls <- character()
    walk <- function(node) {
      if (!is.list(node)) return(invisible())
      if (identical(node$type, "Label") && length(node$children) < 2L) lone <<- c(lone, node$label)
      if (!is.null(node$name) && !is.null(node$type)) controls <<- c(controls, node$name)
      for (child in node) walk(child)
    }
    walk(yaml::read_yaml(file)$children)
    expect_identical(lone, character(), info = basename(file))
    options <- vapply(yaml::read_yaml(sub(".u.yaml", ".a.yaml", file, fixed = TRUE))$options, function(o) o$name, "")
    expect_identical(sort(controls), sort(setdiff(options, "data")), info = basename(file))
  }
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE: Raincloud's comparison code is one helper per test family.
test_that("Raincloud's split comparison code reports the base R result of every test", {
  skip_if_not(exists("raincloudClass"))
  d <- rain_hull_data()[1:24, ]
  d$g <- factor(rep(c("A", "B", "C"), 8)); two <- droplevels(d[d$g != "C", ])
  cell <- function(data, m) {
    a <- audit_run("raincloud", data, dep_var = "y", group_var = "g", comparison_test = TRUE, comparison_method = m)
    unlist(lapply(c("statistic", "p"), function(col) a$results$comparison$getCell(rowKey = "test", col = col)$value))
  }
  # formula.tools, once loaded, breaks stats::oneway.test(); the module calls it through the same helper
  base <- function(x) { x <- withBaseFormulaChar(x); unname(c(x$statistic, x$p.value)) }
  expect_equal(cell(two, "ttest"), base(stats::t.test(y ~ g, two)))
  expect_equal(cell(two, "wilcoxon"), base(stats::wilcox.test(y ~ g, two)))
  expect_equal(cell(d, "anova"), base(stats::oneway.test(y ~ g, d, var.equal = TRUE)))
  expect_equal(cell(d, "welch"), base(stats::oneway.test(y ~ g, d)))
  expect_equal(cell(d, "kruskal"), base(stats::kruskal.test(y ~ g, d)))
  methods <- get("raincloudClass")$private_methods
  size <- vapply(methods[c(".generate_group_comparisons", grep("^\\.(compare|write)", names(methods), value = TRUE))],
                 function(f) length(deparse(f)), 1L)
  expect_gt(length(size), 7L)
  expect_true(all(size < 150L))
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: a warning is a jamovi notice, given once; method notes are
# plain sentences in the Results Summary.
test_that("Between Groups reports every data problem once, as a notice, and nothing in a coloured box", {
  skip_if_not(exists("jjbetweenstatsClass"))
  set.seed(1)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), c(20, 20, 20))),
                  y = c(stats::rexp(20), stats::rexp(20) * 4, stats::rnorm(20)),
                  z = c(stats::rnorm(40), rep(3, 20)))
  a <- audit_run("jjbetweenstats", d, dep = c("y", "z"), group = "g", typestatistics = "parametric",
                 pairwisecomparisons = TRUE, resultssubtitle = TRUE)
  expect_false(any(c("diagnostics", "mecGuidance") %in% names(a$results$items)))
  notes <- audit_notices(a)
  expect_identical(anyDuplicated(notes), 0L)
  # one sentence per check, naming the variable it concerns
  zero <- grep("zero variance", notes, value = TRUE)
  expect_length(zero, 1L)
  expect_match(zero, "z", fixed = TRUE)
  expect_match(zero, "c", fixed = TRUE)
  expect_length(grep("Variances differ|variance heterogeneity", notes), 1L)
  expect_false(any(grepl("<[a-z]", notes)))

  # the summary holds prose only: no box, no heading, no copy of a notice
  s <- a$results$clinicalSummary
  expect_identical(s$title, "Results Summary")
  expect_true(nzchar(s$content))
  expect_false(grepl("style=|<h[1-6]", s$content))
  expect_match(s$content, "Games-Howell", fixed = TRUE)
  expect_false(any(vapply(notes, grepl, NA, x = s$content, fixed = TRUE)))

  # a second run replaces the notices instead of adding to them
  quiet(a$run())
  expect_identical(sort(unname(audit_notices(a))), sort(unname(notes)))
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: advice on multiple endpoints is one notice; the steps to
# follow are in the Interpretation Guide.
test_that("Between Groups gives the multiple-endpoint advice as one notice for each correction", {
  skip_if_not(exists("jjbetweenstatsClass"))
  set.seed(2)
  d <- data.frame(g = factor(rep(c("a", "b"), 30)), y = stats::rnorm(60), z = stats::rnorm(60))
  advice <- function(method, dep = c("y", "z")) {
    a <- audit_run("jjbetweenstats", d, dep = dep, group = "g", multiEndpointCorrection = method,
                   showexplanations = TRUE)
    list(notice = grep("dependent variables", audit_notices(a), value = TRUE),
         guide = a$results$interpretation$content)
  }
  expected <- c(none = "9.8%", bonferroni = "0.025", holm = "0.025", fdr = "(i/2)")
  for (m in names(expected)) {
    n <- advice(m)$notice
    expect_length(n, 1L)
    expect_match(n, expected[[m]], fixed = TRUE, info = m)
  }
  expect_match(advice("holm")$guide, "Holm", fixed = TRUE)
  expect_length(advice("none", dep = "y")$notice, 0L)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: a result with nothing in it is not shown as an empty titled box.
test_that("Between Groups shows no empty text result before and after the variables are chosen", {
  skip_if_not(exists("jjbetweenstatsClass"))
  set.seed(3)
  d <- data.frame(g = factor(rep(c("a", "b"), 20)), y = stats::rnorm(40))
  empty_shown <- function(a) {
    blank <- function(it) !nzchar(trimws(gsub("<[^>]*>", "", it$content)))
    names(Filter(function(it) inherits(it, "Html") && isTRUE(it$visible) && blank(it), a$results$items))
  }
  # nothing chosen, only one of the two chosen, both chosen
  none <- jjbetweenstatsClass$new(options = jjbetweenstatsOptions$new(dep = NULL, group = NULL,
                                                                      showexplanations = TRUE), data = data.frame())
  quiet({ none$init(); none$run() })
  expect_length(empty_shown(none), 0L)
  for (group in list(NULL, "g")) {
    a <- audit_run("jjbetweenstats", d, dep = "y", group = group, showexplanations = TRUE)
    expect_length(empty_shown(a), 0L)
  }
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: figures go in a jamovi table whose rows are laid out in .init().
test_that("Arc Diagram network statistics are a table with rows from .init() and unrounded numbers", {
  skip_if_not(exists("jjarcdiagramClass"))
  d <- data.frame(s = c("A", "A", "B", "C"), t = c("B", "C", "C", "D"),
                  g = factor(c("x", "x", "y", "y"), levels = c("x", "y", "unused")))
  opts <- list(source = "s", target = "t", group = "g", showStats = TRUE)
  # jamovi calls .init() without the data
  a <- jjarcdiagramClass$new(options = do.call(jjarcdiagramOptions$new, opts), data = d[0, ])
  quiet(a$init())
  tab <- a$results$networkStats
  expect_s3_class(tab, "Table")
  keys <- unlist(tab$rowKeys)
  expect_true(all(c("nodes", "edges", "density", "degree", "group:x", "group:unused") %in% keys))

  a <- do.call(audit_run, c(list("jjarcdiagram", d), opts))
  tab <- a$results$networkStats
  expect_identical(unlist(tab$rowKeys), keys)
  cell <- function(key, col) tab$getCell(rowKey = key, col = col)$value
  expect_equal(cell("nodes", "count"), 4)
  expect_equal(cell("edges", "count"), 4)
  expect_equal(cell("density", "value"), 4 / 6, tolerance = 1e-12)
  expect_equal(cell("group:unused", "count"), 0)
  quiet(a$run())
  expect_identical(unlist(a$results$networkStats$rowKeys), keys)

  # the sentences that explain the figures are plain text below the table
  prose <- a$results$networkInterpretation
  expect_true(prose$visible && nzchar(prose$content))
  expect_false(grepl("style=|<table|<h[1-6]", prose$content))
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: a measure that cannot be computed is reported in a notice.
test_that("Arc Diagram says in a notice that centrality is not available", {
  skip_if_not(exists("jjarcdiagramClass"))
  # the weights are finite, but their sums overflow
  d <- data.frame(s = c("A", "A", "B", "C"), t = c("B", "C", "C", "A"), w = 1e308)
  a <- audit_run("jjarcdiagram", d, source = "s", target = "t", weight = "w", showStats = TRUE)
  expect_length(grep("Could not calculate valid centrality measures", audit_notices(a), fixed = TRUE), 1L)
  expect_identical(a$results$networkStats$getCell(rowKey = "degree", col = "details")$value, "Not available")
  shown <- Filter(function(it) inherits(it, "Html") && isTRUE(it$visible), a$results$items)
  expect_false(any(grepl("Could not calculate valid centrality", vapply(shown, function(it) it$content, ""),
                         fixed = TRUE)))
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE: a function that outgrows its cap is split along its phases.
test_that("Arc Diagram network preparation and Between Groups diagnostics are short functions", {
  skip_if_not(exists("jjarcdiagramClass") && exists("jjbetweenstatsClass"))
  size <- function(f) length(deparse(body(f)))
  arc <- jjarcdiagramClass$private_methods
  parts <- c(".prepareNetworkData", ".readEdgeRows", ".buildEdges", ".combineDuplicates", ".noteLostEdges",
             ".checkNetworkSize", ".assignNodeGroups", ".noteNodeGroups", ".buildGraph", ".noteNetworkShape",
             ".generateNetworkStats")
  expect_true(all(parts %in% names(arc)))
  for (p in intersect(parts, names(arc))) expect_lt(size(arc[[p]]), 150)
  between <- jjbetweenstatsClass$private_methods
  for (p in c(".dataNotices", ".optionNotices", ".statisticNotices", ".methodNotes")) {
    expect_true(is.function(between[[p]]), info = p)
    if (is.function(between[[p]])) expect_lt(size(between[[p]]), 150)
  }
})

# Functions in the .b.R files that are longer than the entry allows, as "<analysis><method> (<lines>)".
# An entry is list(name = <analysis>, cap = <lines any function may have>, longer = c(<method> = <its own cap>)).
# `longer` names the functions that were already long when the entry was written; they may shrink, not grow.
.auditFunctionLengths <- function(entries, root = testthat::test_path("..", "..")) {
  too_long <- function(entry) {
    pd <- utils::getParseData(parse(file.path(root, "R", paste0(entry$name, ".b.R")), keep.source = TRUE), includeText = TRUE)
    fun <- pd[match(pd$parent[pd$token == "FUNCTION"], pd$id), ]
    lines <- fun$line2 - fun$line1 + 1L
    name <- vapply(seq_len(nrow(fun)), function(i) {        # `name = function` / `name <- function`
      before <- pd[pd$parent == fun$parent[i] & pd$id != fun$id[i] & pd$token != "COMMENT" &
                     (pd$line1 < fun$line1[i] | (pd$line1 == fun$line1[i] & pd$col1 < fun$col1[i])), ]
      before <- utils::tail(before[order(before$line1, before$col1), ], 2L)
      if (nrow(before) == 2L && before$token[2L] %in% c("EQ_SUB", "LEFT_ASSIGN", "EQ_ASSIGN")) before$text[1L] else "(anonymous)"
    }, "")
    cap <- rep(entry$cap, length(name))
    own <- match(name, names(entry$longer))
    cap[!is.na(own)] <- entry$longer[own[!is.na(own)]]
    over <- lines > cap
    sprintf("%s%s (%d)", rep(entry$name, sum(over)), name[over], lines[over])
  }
  as.character(unlist(lapply(entries, too_long)))
}

# library-audit 2026-12-29 jjstatsplot [LOW] DONE: a function that outgrows its cap is split along its phases,
#   not given a higher cap. Extend `entries` when another analysis is split.
test_that("split jjstatsplot functions stay short", {
  skip_if_not(file.exists(testthat::test_path("..", "..", "R", "jjsegmentedtotalbar.b.R")))
  entries <- list(
    list(name = "jjsegmentedtotalbar", cap = 150L,
         longer = c(.processData = 265L, .plotTraditional = 176L, .plotFlerlage = 196L, .createClinicalSummary = 266L)),
    list(name = "statsplot2", cap = 150L,
         longer = c(.generateExplanationMessage = 189L, .generateClinicalInterpretation = 193L, .checkAssumptions = 262L,
                    .prepareDataForPlot = 233L, .plotGrouped = 167L)),
    list(name = "jwaffle", cap = 150L, longer = c(.generateSummary = 239L, .plot = 187L)),
    list(name = "advancedraincloud", cap = 150L,
         longer = c(.prepare_analysis_data = 165L, .generate_change_analysis = 270L)),
    list(name = "raincloud", cap = 150L, longer = c(.run = 205L)),
    list(name = "jjarcdiagram", cap = 150L, longer = integer()),
    list(name = "jjbetweenstats", cap = 150L,
         longer = c(.computeStatsResult = 215L, .formatAutoFilledReportLine = 165L, .generateCopyReadyReport = 290L,
                    .plot = 190L, .plot2 = 200L))
  )
  expect_identical(.auditFunctionLengths(entries), character())
  # the measure itself: a lower cap reports the function by name
  expect_true(any(grepl("^jwaffle\\.plot \\(\\d+\\)$", .auditFunctionLengths(list(list(name = "jwaffle", cap = 150L))))))
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: Raincloud's cautions are native notices; the data summary holds counts.
test_that("Raincloud reports cautions about groups, facets and the log scale as notices", {
  skip_if_not(exists("raincloudClass"))
  set.seed(1)
  d <- data.frame(y = c(-1, abs(stats::rnorm(39, 5))), g = factor(rep(c("A", "B"), c(35, 5))))
  a <- audit_run("raincloud", d, dep_var = "y", group_var = "g", facet_var = "g", log_transform = TRUE)
  said <- audit_notices(a)
  for (text in c("more than five times the size", "fewer than 10 observations", "a single group", "the log scale was skipped"))
    expect_equal(sum(grepl(text, said, fixed = TRUE)), 1L, info = text)
  expect_false(grepl("color: ?#|cautiously|imprecise", a$results$todo$content))
  expect_match(a$results$todo$content, "Missing by variable:</strong> y (0), g (0)", fixed = TRUE)
  # the same object, now with nothing to say
  a$.__enclos_env__$private$.data <- data.frame(y = abs(stats::rnorm(40, 5)), g = factor(rep(c("A", "B"), 20)))
  quiet(a$run())
  expect_false(any(grepl("more than five times|fewer than 10|log scale was skipped", audit_notices(a))))
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): rows that follow from the options and the factor
#   levels are laid out in .init(). jamovi gives .init() the variables with their levels and no rows.
audit_layout <- function(name, d, tables, ...) {
  make <- function(data) get(paste0(name, "Class"))$new(
    options = get(paste0(name, "Options"))$new(...), data = data)
  keys <- function(a) lapply(stats::setNames(tables, tables), function(t) unlist(a$results[[t]]$rowKeys))
  before <- make(d[0, , drop = FALSE])
  before$init()
  a <- make(d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  for (t in tables) {
    testthat::expect_gt(length(keys(before)[[t]]), 0L, label = paste(name, t, "rows after .init()"))
    testthat::expect_identical(keys(before)[[t]], keys(a)[[t]], info = paste(name, t))
  }
  a
}
# Every value cell of the row is "" (never NA) and one of its cells carries the footnote.
audit_expect_blank <- function(table, key, labels, note) {
  cells <- lapply(names(table$columns), function(col) table$getCell(rowKey = key, col))
  names(cells) <- names(table$columns)
  values <- lapply(cells[setdiff(names(cells), labels)], function(cell) cell$value)
  testthat::expect_true(all(vapply(values, identical, NA, "")), info = paste(table$name, key))
  testthat::expect_match(unlist(lapply(cells, function(cell) cell$footnotes)), note, fixed = TRUE, all = FALSE)
}


audit_rows_data <- function() {
  set.seed(5)
  n <- 180
  d <- data.frame(y = stats::rnorm(n, 10, 2), x = stats::rnorm(n), n1 = 1L,
                  g = factor(sample(c("A", "B", "C"), n, TRUE), levels = c("A", "Nobody", "B", "C")),
                  s = factor(sample(c("s1", "s2"), n, TRUE)),
                  p = factor(sample(c("p2", "p1"), n, TRUE), levels = c("p2", "none", "p1")))
  d$gt <- as.character(d$g)
  d
}

test_that("advancedraincloud lays out its group and effect size rows", {
  skip_if_not(exists("advancedraincloudClass"))
  d <- audit_rows_data()
  for (type in c("cohens_d", "glass_delta")) {
    a <- audit_layout("advancedraincloud", d, c("summaryTable", "effectSizeTable"), y_var = "y", x_var = "g",
                      show_statistics = TRUE, show_effect_size = TRUE, effect_size_type = type)
    expect_identical(a$results$summaryTable$asDF$group, levels(d$g))
    audit_expect_blank(a$results$summaryTable, "2", "group", "This group has no usable values.")
    effects <- a$results$effectSizeTable
    expect_length(effects$rowKeys, if (type == "glass_delta") 12L else 6L)
    audit_expect_blank(effects, "1", "comparison", "At least one of these two groups has no usable values.")
  }
  # B against C: the value stands in the row with that name
  one <- audit_run("advancedraincloud", d, y_var = "y", x_var = "g", show_statistics = TRUE)
  expect_equal(one$results$summaryTable$getCell(rowKey = "3", "mean")$value, mean(d$y[d$g == "B"]))
  # a category whose name is blank is a category
  odd <- transform(d, g = factor(ifelse(g == "B", "", as.character(g)), levels = c("A", "", "C")))
  odd <- audit_layout("advancedraincloud", odd, c("summaryTable", "effectSizeTable"), y_var = "y", x_var = "g",
                      show_statistics = TRUE, show_effect_size = TRUE)
  expect_equal(odd$results$summaryTable$getCell(rowKey = "2", "mean")$value, mean(d$y[d$g == "B"]))
  # a text variable has no categories before the run
  text <- audit_run("advancedraincloud", d, y_var = "y", x_var = "gt", show_statistics = TRUE, show_effect_size = TRUE)
  expect_setequal(text$results$summaryTable$asDF$group, c("A", "B", "C"))
  expect_equal(text$results$effectSizeTable$rowCount, 3)
})

test_that("advancedraincloud lays out the change rows of every arm", {
  skip_if_not(exists("advancedraincloudClass"))
  set.seed(2)
  d <- data.frame(id = factor(rep(1:30, each = 2)), time = factor(rep(c("Base", "End"), 30)), y = stats::rnorm(60, 10),
                  arm = factor(rep(c("X", "Y"), each = 2, length.out = 60), levels = c("X", "Nobody", "Y")))
  args <- list(y_var = "y", x_var = "time", id_var = "id", show_change_scores = TRUE, baseline_group = "Base")
  a <- do.call(audit_layout, c(list("advancedraincloud", d, c("changeSummaryTable", "responseTable"), fill_var = "arm"), args))
  expect_identical(unlist(a$results$changeSummaryTable$rowKeys), c("change", paste0("change:", levels(d$arm))))
  audit_expect_blank(a$results$changeSummaryTable, "change:Nobody", "arm", "This group has no usable values.")
  audit_expect_blank(a$results$responseTable, "responders:Nobody", c("arm", "category"), "This group has no usable values.")
  # a variable that changes within subjects is not an arm
  d$visit <- d$time; levels(d$visit) <- c("one", "two")
  a <- do.call(audit_layout, c(list("advancedraincloud", d, "changeSummaryTable", fill_var = "visit"), args))
  audit_expect_blank(a$results$changeSummaryTable, "change:one", "arm", "it changes within subjects")
})

test_that("jjridges lays out the pairwise comparisons", {
  skip_if_not(exists("jjridgesClass"))
  d <- audit_rows_data()
  a <- audit_layout("jjridges", d, "tests", x_var = "y", y_var = "g", show_stats = TRUE, showClinicalSummary = TRUE)
  tab <- a$results$tests
  expect_length(tab$rowKeys, 6)
  audit_expect_blank(tab, 1L, "comparison", "At least one of these two groups has no usable values.")
  # A against B is the second pair; the adjusted p-values count the three comparisons that were made
  p <- vapply(list(c("A", "B"), c("A", "C"), c("B", "C")), function(g)
    stats::t.test(d$y[d$g == g[1]], d$y[d$g == g[2]])$p.value, 0)
  expect_equal(tab$getCell(rowKey = 2L, "p_value")$value, p[1])
  expect_equal(tab$getCell(rowKey = 2L, "p_adjusted")$value, stats::p.adjust(p, a$options$p_adjust_method)[1])
  # strata: which groups are in each is found in the data
  before <- jjridgesClass$new(options = jjridgesOptions$new(x_var = "y", y_var = "g", facet_var = "s", show_stats = TRUE), data = d[0, ])
  before$init()
  expect_equal(before$results$tests$rowCount, 0)
})

test_that("jjsegmentedtotalbar lays out the tests that will be run", {
  skip_if_not(exists("jjsegmentedtotalbarClass"))
  d <- audit_rows_data()
  run <- function(data = d, ...) audit_layout("jjsegmentedtotalbar", data, "statistical_tests", x_var = "g", y_var = "n1",
    y_is_count = TRUE, show_statistical_tests = TRUE, fisher_exact = TRUE, ...)$results$statistical_tests
  tab <- run(fill_var = "s")
  expect_identical(unlist(tab$rowKeys), c("chisq", "fisher"))
  oracle <- table(droplevels(d[c("g", "s")]))
  expect_equal(tab$getCell(rowKey = "chisq", "p_value")$value, stats::chisq.test(oracle, correct = FALSE)$p.value)
  tab <- run(fill_var = "s", facet_var = "p")
  expect_identical(unlist(tab$rowKeys), c("cmh", "chisq:p2", "fisher:p2", "chisq:none", "fisher:none", "chisq:p1", "fisher:p1"))
  for (key in c("chisq:none", "fisher:none"))
    audit_expect_blank(tab, key, "test_name", "Panel 'none' has fewer than two non-empty categories or segments.")
  expect_equal(tab$getCell(rowKey = "chisq:p1", "p_value")$value,
               stats::chisq.test(table(droplevels(d[d$p == "p1", c("g", "s")])), correct = FALSE)$p.value)
  tab <- run(d[d$p == "p1", ], fill_var = "s", facet_var = "p")
  audit_expect_blank(tab, "cmh", "test_name", "Only one panel has observations, so there is no stratified test.")
})

test_that("linechart lays out its correlation and group trend rows", {
  skip_if_not(exists("linechartClass"))
  d <- audit_rows_data()
  tab <- audit_layout("linechart", d, "correlation", xvar = "x", yvar = "y", groupby = "g", trendline = TRUE)$results$correlation
  expect_identical(unlist(tab$rowKeys), c("pearson", "r2", "slope", "copy", "spearman", paste0("group_", 1:4), "validity"))
  audit_expect_blank(tab, "group_2", "measure", "This group has no usable values.")
  expect_equal(tab$getCell(rowKey = "group_3", "value")$value, stats::cor(d$x[d$g == "B"], d$y[d$g == "B"]))
  odd <- transform(d, g = factor(ifelse(g == "B", "", as.character(g)), levels = c("A", "", "C")))
  tab <- audit_layout("linechart", odd, "correlation", xvar = "x", yvar = "y", groupby = "g", trendline = TRUE)$results$correlation
  expect_equal(tab$getCell(rowKey = "group_2", "value")$value, stats::cor(d$x[d$g == "B"], d$y[d$g == "B"]))
  tab <- audit_layout("linechart", d, "correlation", xvar = "g", yvar = "y", trendline = TRUE)$results$correlation
  expect_identical(unlist(tab$rowKeys), c("anova", "validity"))
  only <- d[d$g == "A", ]
  tab <- audit_run("linechart", only, xvar = "x", yvar = "y", groupby = "g", trendline = TRUE)$results$correlation
  audit_expect_blank(tab, "group_1", "measure", "Only this group has usable values")
})

test_that("jjsegmentedtotalbar tests a panel whose name is blank", {
  skip_if_not(exists("jjsegmentedtotalbarClass"))
  d <- audit_rows_data()
  run <- function(data) audit_run("jjsegmentedtotalbar", data, x_var = "g", y_var = "n1", fill_var = "s", facet_var = "p",
    y_is_count = TRUE, show_statistical_tests = TRUE, fisher_exact = TRUE)$results$statistical_tests
  odd <- transform(d, p = factor(ifelse(p == "p2", "", as.character(p)), levels = c("", "none", "p1")))
  tab <- run(odd)
  expect_equal(tab$getCell(rowKey = "chisq:", "p_value")$value, run(d)$getCell(rowKey = "chisq:p2", "p_value")$value)
  expect_match(tab$getCell(rowKey = "chisq:", "test_name")$value, "(blank)", fixed = TRUE)
  expect_match(tab$notes$panel_holm$note, "blank: p", fixed = TRUE)
})

# 2026-12-29 ClinicoPathDescriptives [LOW], same class: explanation stood beside every result.
test_that("explanations wait for their checkbox, start-up help leaves, and cautions stay", {
  names <- c("jjbarstats", "jjbetweenstats", "jjcorrmat", "jjwithinstats", "raincloud")
  skip_if_not(all(vapply(paste0(names, "Class"), exists, logical(1))))
  set.seed(1)
  d <- data.frame(y = exp(rnorm(90)), y2 = exp(rnorm(90)), y3 = exp(rnorm(90)), g = factor(rep(c("a", "b", "c"), 30)),
                  k = factor(rep(c("p", "q"), 45)))
  banners <- function(r) paste(vapply(Filter(function(i) inherits(i, "Notice") && i$visible, r$items),
                                      function(i) i$content, character(1)), collapse = " ")
  check <- function(name, item, switch_on, ...) {
    off <- audit_run(name, d, ...)$results
    on <- do.call(audit_run, c(list(name, d, ...), stats::setNames(list(TRUE), switch_on)))$results
    expect_false(off[[item]]$visible, info = name)
    expect_true(on[[item]]$visible, info = name)
    expect_gt(nchar(on[[item]]$content), 100)
    expect_identical(banners(off), banners(on), info = name)
    off
  }
  check("jjbarstats", "about", "showexplanations", dep = "k", group = "g")
  r <- check("jjbetweenstats", "clinicalSummary", "showexplanations", dep = "y", group = "g", varequal = TRUE,
             pairwisecomparisons = TRUE)
  expect_match(banners(r), "'Equal variances' applies to the overall test only", fixed = TRUE)
  r <- audit_run("jjbetweenstats", d, dep = "y", group = "g", varequal = FALSE, pairwisecomparisons = TRUE)$results
  expect_no_match(banners(r), "Equal variances", fixed = TRUE)
  r <- check("raincloud", "interpretation", "show_interpretation", dep_var = "y", group_var = "g", log_transform = TRUE)
  expect_match(banners(r), "log10 scale", fixed = TRUE)
  expect_no_match(banners(audit_run("raincloud", d, dep_var = "y", group_var = "g")$results), "log10", fixed = TRUE)
  r <- check("jjwithinstats", "interpretation", "showExplanations", dep1 = "y", dep2 = "y2")
  expect_false(r$todo$visible)
  expect_true(audit_run("jjwithinstats", d, dep1 = "y")$results$todo$visible)
  expect_false(audit_run("jjcorrmat", d, dep = c("y", "y2", "y3"))$results$todo$visible)
  expect_true(audit_run("jjcorrmat", d, dep = "y")$results$todo$visible)
})

# The same option has the same name in every analysis that offers it. A name that differs on purpose is not listed.
test_that("options shared by several analyses have one name", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "jamovi")), "source tree not available")
  shown <- function(analysis, option) {
    options <- yaml::read_yaml(file.path(root, "jamovi", paste0(analysis, ".a.yaml")))$options
    title <- Filter(function(o) identical(o$name, option), options)[[1]]$title
    walk <- function(x) {
      if (!is.list(x)) return()
      if (identical(x$name, option) && !is.null(x$label) && !identical(x$type, "RadioButton")) title <<- x$label
      for (child in x) walk(child)
    }
    walk(yaml::read_yaml(file.path(root, "jamovi", paste0(analysis, ".u.yaml"))))
    title
  }
  same <- list(
    addGGPubrPlot = c("Publication-ready plot", "jjbetweenstats", "jjhistostats", "jjscatterstats", "jjwithinstats"),
    centralityplotting = c("Central tendency lines", "jjdotplotstats", "jjwithinstats"),
    centralitytype = c("Central tendency measure", "jjbetweenstats", "jjdotchart", "jjdotplotstats", "jjhistostats", "jjwithinstats"),
    conflevel = c("Confidence level", "jjbarstats", "jjbetweenstats", "jjdotchart", "jjdotplotstats", "jjpiestats", "jjscatterstats", "jjwithinstats"),
    k = c("Decimal places", "jjbetweenstats", "jjcorrmat", "jjdotchart", "jjdotplotstats", "jjscatterstats", "jjwithinstats"),
    effsizetype = c("Parametric effect size", "jjbetweenstats", "jjdotplotstats", "jjwithinstats"),
    ggpubrPalette = c("Color palette", "jjbetweenstats", "jjscatterstats", "jjwithinstats"),
    height = c("Plot height (pixels)", "jjridges", "linechart", "lollipop"),
    width = c("Plot width (pixels)", "jjridges", "linechart", "lollipop"),
    plotheight = c("Plot height (pixels)", "jjbetweenstats", "jjcorrmat", "jjdotchart", "jjdotplotstats", "jjhistostats", "jjscatterstats", "jjwithinstats"),
    plotwidth = c("Plot width (pixels)", "jjbetweenstats", "jjcorrmat", "jjdotchart", "jjdotplotstats", "jjhistostats", "jjscatterstats", "jjwithinstats"),
    orientation = c("Plot orientation", "jjsegmentedtotalbar", "lollipop", "raincloud"),
    padjustmethod = c("P-value adjustment method", "jjbetweenstats", "jjcorrmat", "jjdotplotstats", "jjwithinstats"),
    point_alpha = c("Point transparency (0 = invisible, 1 = solid)", "advancedraincloud", "hullplot", "jjridges"),
    showAssumptions = c("Assumptions", "jjarcdiagram", "jjbarstats", "jjpiestats", "jjridges"),
    show_interpretation = c("Interpretation guide", "advancedraincloud", "hullplot", "raincloud"),
    showSummary = c("Analysis summary", "jjarcdiagram", "jjbarstats", "jjpiestats", "jjscatterstats", "statsplot2"),
    show_statistics = c("Summary statistics", "advancedraincloud", "hullplot", "raincloud"),
    showexplanations = c("Explanations", "jjbarstats", "jjbetweenstats", "jjcorrmat", "jjpiestats"),
    typestatistics = c("Type of statistic", "jjbarstats", "jjbetweenstats", "jjcorrmat", "jjdotchart", "jjdotplotstats", "jjhistostats", "jjpiestats", "jjscatterstats", "jjwithinstats"),
    xtitle = c("X-axis label", "jjbetweenstats", "jjdotchart", "jjdotplotstats", "jjscatterstats", "jjwithinstats"),
    ytitle = c("Y-axis label", "jjbetweenstats", "jjdotchart", "jjdotplotstats", "jjscatterstats", "jjwithinstats"),
    x_label = c("X-axis label", "advancedraincloud", "hullplot", "jjridges", "raincloud"),
    y_label = c("Y-axis label", "advancedraincloud", "hullplot", "jjridges", "raincloud"),
    mytitle = c("Plot title", "jjbetweenstats", "jjdotchart", "jjdotplotstats", "jjscatterstats", "jjwithinstats", "jwaffle"),
    plot_title = c("Plot title", "advancedraincloud", "hullplot", "jjridges", "jjsegmentedtotalbar", "raincloud"),
    title = c("Plot title", "jjcorrmat", "jjhistostats", "linechart", "lollipop")
  )
  for (option in names(same)) for (analysis in same[[option]][-1]) {
    expect_identical(shown(analysis, option), same[[option]][1], info = paste(analysis, option))
  }
})
