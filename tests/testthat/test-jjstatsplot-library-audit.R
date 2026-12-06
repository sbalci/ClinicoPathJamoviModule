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

  # centrality_description bootstraps its interval for every test, parametric included
  dot <- run("jjdotchart", d, dep = "y", group = "f", typestatistics = "parametric", seed = 777)
  expect_true(shown %in% unname(vapply(dot$results$summary$notes, function(x) x$note, "")))
  expect_true(has_seed(captions(dot)))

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
                   c("categories", "segments", "total", "min_pct", "max_pct", "mean_pct", "most_variable"))

  # library-audit 2026-09-16 jjstatsplot [LOW] DONE: linechart correlation table scaffolds its 4 fixed rows in .init()
  if (exists("linechartClass")) {
    lc <- after_init("linechart", d, xvar = "x", yvar = "v", trendline = TRUE)
    expect_identical(lc("correlation"), c("pearson", "r2", "slope", "copy"))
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
  expect_true(nzchar(row_by_key(lc_df, "y_range")$details))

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
  expect_equal(row_by_key(stb_df, "mean_pct")$percentage, mean(props), tolerance = 1e-10)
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
  net_html_en <- arc_an$results$networkStats$content
  expect_match(net_html_en, "highly connected", fixed = TRUE)
  expect_match(net_html_en, "Yes (connected network)", fixed = TRUE)

  arc_an_pseudo <- get("jjarcdiagramClass")$new(
    options = get("jjarcdiagramOptions")$new(source = "s", target = "t", showStats = TRUE),
    data = ed_arc
  )
  with_pseudo_i18n(suppressWarnings(suppressMessages({ arc_an_pseudo$init(); arc_an_pseudo$run() })))
  net_html_pseudo <- arc_an_pseudo$results$networkStats$content
  expect_match(net_html_pseudo, "\u00abhighly connected\u00bb", fixed = TRUE)
  expect_false(grepl("\u00abhighly\u00bb connected", net_html_pseudo, fixed = TRUE))
  expect_match(net_html_pseudo, "\u00abYes (connected network)\u00bb", fixed = TRUE)
  expect_false(grepl("\u00abYes\u00bb", net_html_pseudo, fixed = TRUE))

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
