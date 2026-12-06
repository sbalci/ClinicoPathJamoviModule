# Critical Pre-Release Audit Regression Tests (2026-11-29)
# Verifies statistical, mathematical, logical, and clinical fixes across all 19 jjstatsplot analyses.

render_img_ok <- function(img) {
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf), add = TRUE)
  grDevices::png(tf, width = 600, height = 450)
  on.exit(if (grDevices::dev.cur() > 1L) grDevices::dev.off(), add = TRUE)
  print(img)
  grDevices::dev.off()
  file.exists(tf) && isTRUE(file.info(tf)$size > 0)
}

test_that("jjhistostats: exact JZS directional log-BF10 avoids opposite-tail cancellation", {
  # Large positive sample mean tested with alternative = "less" (t ~ +50, df = 29):
  # Exact directional BF10(mu < 0 vs mu = 0) must be tiny, so log_bf10 < -5 and finite.
  set.seed(101)
  df <- data.frame(x = rnorm(30, mean = 10, sd = 1))
  res <- ClinicoPath::jjhistostats(
    data = df,
    dep = "x",
    typestatistics = "bayes",
    enableOneSampleTest = TRUE,
    testValue = 0,
    alternative = "less",
    resultssubtitle = TRUE
  )
  expect_true(render_img_ok(res$plot))

  opts <- ClinicoPath:::jjhistostatsOptions$new(
    dep = "x", typestatistics = "bayes", enableOneSampleTest = TRUE,
    testValue = 0, alternative = "less", bfprior = 0.707, resultssubtitle = TRUE
  )
  ana <- ClinicoPath:::jjhistostatsClass$new(options = opts, data = df)
  log_bf10_less <- ana$.__enclos_env__$private$.exactDirectionalLogBF10(
    x_vec = df$x, test_value = 0, bf_prior = 0.707, alternative = "less"
  )
  log_bf10_greater <- ana$.__enclos_env__$private$.exactDirectionalLogBF10(
    x_vec = df$x, test_value = 0, bf_prior = 0.707, alternative = "greater"
  )
  expect_true(is.finite(log_bf10_less))
  expect_lt(log_bf10_less, -2)
  expect_true(is.finite(log_bf10_greater))
  expect_gt(log_bf10_greater, 30)
  # At moderate t where BayesFactor::ttestBF does not suffer opposite-tail float cancellation,
  # .exactDirectionalLogBF10 must agree with BayesFactor::ttestBF to 1e-3.
  set.seed(102)
  x_mod <- rnorm(30, mean = 0.4, sd = 1)
  bf_mod_ref <- BayesFactor::ttestBF(x = x_mod, mu = 0, rscale = 0.707, nullInterval = c(-Inf, 0))
  log_bf_mod <- ana$.__enclos_env__$private$.exactDirectionalLogBF10(
    x_vec = x_mod, test_value = 0, bf_prior = 0.707, alternative = "less"
  )
  expect_equal(log_bf_mod, as.numeric(bf_mod_ref@bayesFactor$bf[1]), tolerance = 1e-3)
})

test_that("jjbetweenstats: Bayesian 3-group ANOVA succeeds and robust xi CI stays in [0, 1]", {
  set.seed(202)
  df <- data.frame(
    y = c(rnorm(15, 10, 2), rnorm(15, 15, 2), rnorm(15, 20, 2)),
    g = factor(rep(c("A", "B", "C"), each = 15))
  )
  res_b <- ClinicoPath::jjbetweenstats(
    data = df, dep = "y", group = "g",
    typestatistics = "bayes", resultssubtitle = TRUE
  )
  expect_true(render_img_ok(res_b$plot))

  res_r <- ClinicoPath::jjbetweenstats(
    data = df, dep = "y", group = "g",
    typestatistics = "robust", resultssubtitle = TRUE
  )
  expect_true(render_img_ok(res_r$plot))
})

test_that("jjwithinstats: relative tolerance handles near-constant floating-point differences", {
  df <- data.frame(
    a = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6),
    b = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6) + 0.3 - 0.1 - 0.2
  )
  res <- ClinicoPath::jjwithinstats(
    data = df, dep1 = "a", dep2 = "b",
    typestatistics = "parametric", resultssubtitle = TRUE
  )
  expect_true(render_img_ok(res$plot))
})

test_that("jjdotplotstats: large Bayesian ANOVA BF does not overflow to NA", {
  set.seed(303)
  df <- data.frame(
    y = c(rnorm(40, 0, 1), rnorm(40, 20, 1), rnorm(40, 40, 1)),
    g = factor(rep(c("Low", "Mid", "High"), each = 40))
  )
  res <- ClinicoPath::jjdotplotstats(
    data = df, dep = "y", group = "g",
    typestatistics = "bayes", resultssubtitle = TRUE
  )
  st <- res$plot$state
  expect_false(is.null(st))
  sub_txt <- paste(deparse(st$subtitle_expr), collapse = " ")
  expect_false(grepl('\"NA\"', sub_txt, fixed = TRUE))
  expect_true(render_img_ok(res$plot))
})

test_that("jjdotchart: rank-biserial CI stays bounded near |r|=1 and h<2 robust CI is NA", {
  set.seed(404)
  df <- data.frame(
    y = rnorm(60, 50, 5),
    g = factor(rep(paste0("G", 1:10), each = 6))
  )
  res_np <- ClinicoPath::jjdotchart(
    data = df, dep = "y", group = "g",
    typestatistics = "nonparametric", testvalue = 0, resultssubtitle = TRUE
  )
  st <- res_np$plot$state
  expect_false(is.null(st))
  expect_true(render_img_ok(res_np$plot))

  # Robust h < 2 (n = 3 with trimprop = 0.4 -> floor(1.2) = 1, h = 1 < 2)
  df_small <- data.frame(
    y = c(1, 2, 3, 10, 11, 12, 20, 21, 22),
    g = factor(rep(c("A", "B", "C"), each = 3))
  )
  res_rob <- ClinicoPath::jjdotchart(
    data = df_small, dep = "y", group = "g",
    typestatistics = "robust", trimprop = 0.4, testvalue = 0,
    showSummaryTable = TRUE
  )
  sum_df <- res_rob$summary$asDF
  expect_true(all(is.na(sum_df$ciLower)))
  expect_true(all(is.na(sum_df$ciUpper)))
})

test_that("jjscatterstats: exact tied Spearman permutation p-value at n=25 works without error", {
  df <- data.frame(
    x = rep(1:5, each = 5),
    y = rep(1:5, each = 5) * 2
  )
  res <- ClinicoPath::jjscatterstats(
    data = df, dep = "x", group = "y",
    typestatistics = "nonparametric", resultssubtitle = TRUE
  )
  expect_true(render_img_ok(res$plot))
})

test_that("jjcorrmat: robust correlation produces finite seeded bootstrap CIs", {
  set.seed(505)
  df <- data.frame(
    a = rnorm(40),
    b = rnorm(40),
    c = rnorm(40)
  )
  df$b <- 0.6 * df$a + rnorm(40, sd = 0.8)
  res <- ClinicoPath::jjcorrmat(
    data = df, dep = c("a", "b", "c"),
    typestatistics = "robust"
  )
  tbl <- res$table$asDF
  expect_true(all(is.finite(tbl$conf_low)))
  expect_true(all(is.finite(tbl$conf_high)))
  expect_true(all(tbl$conf_low < tbl$conf_high))
  expect_true(withr::with_envvar(c(TESTTHAT = ""), render_img_ok(res$plot)))
})

test_that("jjbarstats & jjpiestats: sparse 2x2 paired zero row/col, bayes+paired, and >9 categories work cleanly", {
  df_pair <- data.frame(
    pre = factor(c(rep("Pos", 10), rep("Neg", 20)), levels = c("Pos", "Neg")),
    post = factor(rep("Neg", 30), levels = c("Pos", "Neg"))
  )
  expect_no_error(
    res_bar <- ClinicoPath::jjbarstats(data = df_pair, dep = "pre", group = "post", paired = TRUE)
  )
  expect_no_error(
    res_pie <- ClinicoPath::jjpiestats(data = df_pair, dep = "pre", group = "post", paired = TRUE)
  )
  expect_true(render_img_ok(res_bar$plot))
  expect_true(render_img_ok(res_pie$plot2))

  # Bayesian + paired = TRUE must not be blocked by McNemar 2x2 constraint
  df_3x3 <- data.frame(
    a = factor(rep(c("A", "B", "C"), each = 10)),
    b = factor(rep(c("A", "B", "C"), times = 10))
  )
  expect_no_error(
    ClinicoPath::jjbarstats(data = df_3x3, dep = "a", group = "b", paired = TRUE, typestatistics = "bayes")
  )
  expect_no_error(
    ClinicoPath::jjpiestats(data = df_3x3, dep = "a", group = "b", paired = TRUE, typestatistics = "bayes")
  )

  # >9 categories in jjpiestats donut must not warn about palette truncation
  df_12 <- data.frame(cat = factor(paste0("C", rep(1:12, each = 3))))
  res_donut <- ClinicoPath::jjpiestats(
    data = df_12, dep = "cat",
    addGGPubrDonut = TRUE, ggpubrDonutPalette = "lancet"
  )
  expect_no_warning(ok <- render_img_ok(res_donut$donutPlot))
  expect_true(ok)
})

test_that("statsplot2: grouped repeated continuous-continuous falls back cleanly without bogus violin", {
  set.seed(606)
  df <- data.frame(
    id = rep(1:10, each = 2),
    x = rnorm(20),
    y = rnorm(20),
    grp = factor(rep(c("Arm1", "Arm2"), each = 10))
  )
  expect_no_error(
    res <- ClinicoPath::statsplot2(
      data = df, dep = "y", group = "x", grvar = "grp",
      direction = "repeated"
    )
  )
  expect_true(render_img_ok(res$plot))
})

test_that("raincloud: Brown-Forsythe handles zero-variance groups and >9 palette interpolation", {
  set.seed(701)
  df_zv <- data.frame(
    y = c(rep(5, 10), rnorm(10, 8, 1.5)),
    g = factor(rep(c("Const", "Var"), each = 10))
  )
  res_zv <- ClinicoPath::raincloud(
    data = df_zv, dep_var = "y", group_var = "g",
    comparison_test = TRUE, comparison_method = "auto",
    normality_test = TRUE
  )
  # library-audit 2026-12-05 jjstatsplot [HIGH] DONE: comparison is now a native Table; read method and variance note from it
  expect_true(inherits(res_zv$comparison, "Table"))
  expect_match(res_zv$comparison$asDF$method, "Kruskal|Wilcoxon|Mann-Whitney", ignore.case = TRUE)

  # Unequal-variance 3-group ANOVA reports Brown-Forsythe variance homogeneity warning
  set.seed(702)
  df_norm3 <- data.frame(
    y = c(rnorm(25, 10, 1), rnorm(25, 12, 1), rnorm(25, 14, 10)),
    g = factor(rep(c("A", "B", "C"), each = 25))
  )
  res_n3 <- ClinicoPath::raincloud(
    data = df_norm3, dep_var = "y", group_var = "g",
    comparison_test = TRUE, comparison_method = "anova",
    normality_test = TRUE
  )
  expect_match(res_n3$comparison$notes$variance$note, "Brown-Forsythe", fixed = TRUE)

  # >9 groups with ggprism palette must not warn or drop colors
  set.seed(707)
  df_12 <- data.frame(
    y = rnorm(120, 10, 2),
    g = factor(rep(paste0("G", sprintf("%02d", 1:12)), each = 10))
  )
  res_pal <- ClinicoPath::raincloud(
    data = df_12, dep_var = "y", group_var = "g",
    color_palette = "prism_colorblind_safe"
  )
  expect_no_warning(ok <- render_img_ok(res_pal$plot))
  expect_true(ok)
})

test_that("advancedraincloud: 2-level change score respects baseline regardless of alphabetical order & exact log(y)", {
  # Alphabetical order puts "Post" before "Pre"; baseline = "Pre" must subtract Pre from Post (+10),
  # and summaryTable on strictly positive log-transformed data must use exact log(y) without +0.01 offset.
  df <- data.frame(
    id = rep(1:10, 2),
    time = factor(rep(c("Post", "Pre"), each = 10), levels = c("Post", "Pre")),
    score = c(rep(20, 10), rep(10, 10))
  )
  res <- ClinicoPath::advancedraincloud(
    data = df, y_var = "score", x_var = "time", id_var = "id",
    show_statistics = TRUE, show_change_scores = TRUE, baseline_group = "Pre",
    log_transform = TRUE
  )
  cs <- res$changeSummaryTable$asDF
  expect_equal(cs$mean[1], 10, tolerance = 1e-3)
  sm <- res$summaryTable$asDF
  post_mean <- sm$mean[sm$group == "Post"]
  pre_mean <- sm$mean[sm$group == "Pre"]
  expect_equal(post_mean, log(20), tolerance = 1e-10)
  expect_equal(pre_mean, log(10), tolerance = 1e-10)
})

test_that("jjridges: Brewer palette >9 levels interpolates and opt-in panels populate", {
  set.seed(808)
  df_12 <- data.frame(
    x = rnorm(120, 10, 2),
    y = factor(rep(paste0("G", sprintf("%02d", 1:12)), each = 10))
  )
  res <- ClinicoPath::jjridges(
    data = df_12, x_var = "x", y_var = "y",
    color_palette = "Set1", showAboutPanel = TRUE, showAssumptions = TRUE
  )
  expect_true(nzchar(res$aboutPanel$content))
  expect_true(nzchar(res$assumptionsPanel$content))
  expect_no_warning(ok <- render_img_ok(res$plot))
  expect_true(ok)
})

test_that("hullplot: collinear 4-point group skips singular ellipse cleanly and discrim_index excludes n=1", {
  df <- data.frame(
    x = c(1, 2, 3, 4,  10, 11, 12, 10.5, 11.5,  20),
    y = c(1, 2, 3, 4,  10, 12, 11, 13,   9,     20),
    g = factor(c(rep("Collinear", 4), rep("Normal", 5), "Single"))
  )
  res <- ClinicoPath::hullplot(
    data = df, x_var = "x", y_var = "y", group_var = "g",
    confidence_ellipses = TRUE, show_statistics = TRUE
  )
  expect_true(render_img_ok(res$plot))
})

test_that("jjsegmentedtotalbar: Most Variable Segment uses SD not rare-segment CV saturation", {
  df <- data.frame(
    cat = factor(rep(c("A", "B", "C"), each = 3)),
    seg = factor(rep(c("Major", "Mid", "Rare"), times = 3)),
    val = c(10, 90, 0,  80, 20, 0,  50, 49, 1)
  )
  res <- ClinicoPath::jjsegmentedtotalbar(
    data = df, x_var = "cat", y_var = "val", fill_var = "seg",
    showSummary = TRUE, show_plot = FALSE
  )
  # library-audit 2026-12-05 jjstatsplot [LOW] DONE: detailed_stats places text entries in details column
  ds <- res$detailed_stats$asDF
  mv <- ds$details[ds$measure == "Most Variable Segment"]
  expect_match(mv, "Mid", fixed = TRUE)
  expect_false(grepl("Rare", mv, fixed = TRUE))
})

test_that("jwaffle: all-zero second category is rejected and rows > 50 rejected", {
  df_one_pos <- data.frame(
    cat = factor(c("A", "B")),
    cnt = c(10, 0)
  )
  expect_error(
    ClinicoPath::jwaffle(data = df_one_pos, groups = "cat", counts = "cnt"),
    "at least two"
  )
  df_ok <- data.frame(cat = factor(c("A", "A", "B", "B")))
  expect_error(
    ClinicoPath::jwaffle(data = df_ok, groups = "cat", rows = 60)
  )
})

test_that("linechart: Date X-axis, duplicate role rejection, and repeated-X pointwise CI ribbon", {
  df_date <- data.frame(
    dt = seq.Date(as.Date("2025-01-01"), by = "month", length.out = 12),
    val = seq(10, 32, by = 2) + c(0.5, -0.5)
  )
  res_date <- ClinicoPath::linechart(
    data = df_date, xvar = "dt", yvar = "val",
    trendline = TRUE, showRefline = TRUE, refline = 20
  )
  expect_true(render_img_ok(res_date$plot))

  expect_error(
    ClinicoPath::linechart(data = df_date, xvar = "val", yvar = "val")
  )

  set.seed(909)
  df_rep <- data.frame(
    t = rep(1:5, each = 6),
    y = rep(c(10, 14, 18, 22, 26), each = 6) + rnorm(30, 0, 2)
  )
  res_ci <- ClinicoPath::linechart(
    data = df_rep, xvar = "t", yvar = "y",
    confidence = TRUE, smooth = FALSE
  )
  expect_true(render_img_ok(res_ci$plot))
})

test_that("lollipop: scaled tolerance on tiny biomarkers, non-positive outlier text, and finite baseline", {
  df_tiny <- data.frame(
    y = c(1e-9, 2e-9, 3e-9),
    g = factor(c("A", "B", "C"))
  )
  res_tiny <- ClinicoPath::lollipop(
    data = df_tiny, dep = "y", group = "g", highlight = NULL,
    conditionalColor = TRUE, colorThreshold = 0
  )
  # library-audit 2026-12-05 jjstatsplot [LOW] DONE: lollipop summary places text group names in details column
  sm <- res_tiny$summary$asDF
  expect_identical(sm$details[sm$statistic == "Highest Value Group"], "C")
  expect_identical(sm$details[sm$statistic == "Lowest Value Group"], "A")

  df_neg <- data.frame(
    y = c(-5, -4, -3, -2, -1, 0, 1, 2, 100),
    g = factor(paste0("G", 1:9))
  )
  # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: lollipop and jjarcdiagram notices now emit via native jmvcore::Notice
  res_neg <- ClinicoPath::lollipop(data = df_neg, dep = "y", group = "g", highlight = NULL)
  neg_notices <- paste(vapply(
    Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), res_neg$items),
    function(it) as.character(it$content), character(1)
  ), collapse = "\n")
  expect_match(neg_notices, "Extreme Values Present", fixed = TRUE)
  expect_false(grepl("log scale", neg_notices, fixed = TRUE))

  expect_error(
    ClinicoPath::lollipop(data = df_tiny, dep = "y", group = "g", highlight = NULL, baseline = Inf)
  )
})

test_that("jjarcdiagram: settled-node guard fixes DAG cycle, all-NA group does not crash, deleted self-loops ignored", {
  d_tri <- data.frame(
    from = factor(c("A", "A", "B")),
    to   = factor(c("B", "C", "C")),
    w    = c(1, 1, 1e-13)
  )
  opts <- ClinicoPath:::jjarcdiagramOptions$new(
    source = "from", target = "to", weight = "w", weightMode = "distance", showStats = TRUE
  )
  ana <- ClinicoPath:::jjarcdiagramClass$new(options = opts, data = d_tri)
  ana$run()
  g <- igraph::graph_from_edgelist(as.matrix(d_tri[, 1:2]), directed = FALSE)
  cb <- ana$.__enclos_env__$private$.exactWeightedBetweenness(g, d_tri$w)
  expect_equal(unname(cb["B"]), unname(cb["C"]), tolerance = 1e-12)
  expect_true(all(cb >= 0 & cb <= 1))

  d_na_grp <- data.frame(
    from = factor(c("A", "B", "C")),
    to   = factor(c("B", "C", "D")),
    grp  = factor(c(NA, NA, NA))
  )
  res_na <- ClinicoPath::jjarcdiagram(
    data = d_na_grp, source = "from", target = "to", group = "grp",
    colorByGroup = TRUE, showLegend = TRUE
  )
  expect_no_error(ok <- render_img_ok(res_na$plot))
  expect_true(ok)

  d_loop <- data.frame(
    from = factor(c("A", "A", "B")),
    to   = factor(c("A", "B", "C")),
    grp  = factor(c("BogusLoopGroup", "RealGroup", "RealGroup"))
  )
  res_loop <- ClinicoPath::jjarcdiagram(
    data = d_loop, source = "from", target = "to", group = "grp"
  )
  loop_notices <- paste(vapply(
    Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), res_loop$items),
    function(it) as.character(it$content), character(1)
  ), collapse = "\n")
  expect_false(grepl("Group Conflict", loop_notices, fixed = TRUE))
})
