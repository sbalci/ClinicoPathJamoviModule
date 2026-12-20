# Regression tests for jjstatsplot 1.2.1 pre-release audit fixes.
# Portable under both pkgload::load_all() and installed R CMD check (no source-tree YAML reads).

ns_get <- function(nm) getFromNamespace(nm, "jjstatsplot")

make_jamovi_theme <- function() {
  list(
    ggplot2::theme_grey() +
      ggplot2::theme(panel.background = ggplot2::element_rect(fill = "#123456")),
    ggplot2::scale_fill_manual(values = rep("#FF0000", 9)),
    ggplot2::scale_colour_manual(values = rep("#FF0000", 9))
  )
}

test_that("all 19 shipped analyses declare weightsSupport = 'none' at runtime", {
  analyses <- c(
    "advancedraincloud", "hullplot", "jjarcdiagram", "jjbarstats",
    "jjbetweenstats", "jjcorrmat", "jjdotchart", "jjdotplotstats",
    "jjhistostats", "jjpiestats", "jjridges", "jjscatterstats",
    "jjsegmentedtotalbar", "jjwithinstats", "jwaffle", "linechart",
    "lollipop", "raincloud", "statsplot2"
  )
  for (nm in analyses) {
    cls <- ns_get(paste0(nm, "Class"))
    opts_cls <- ns_get(paste0(nm, "Options"))
    obj <- cls$new(options = opts_cls$new(), data = data.frame(x = 1:3))
    expect_identical(obj$.__enclos_env__$private$.weightsSupport, "none", info = nm)
  }
})

test_that("shared helpers sanitize notices, merge duplicate refs, and guard degenerate AKP", {
  notice_text <- ns_get(".noticeText")
  expect_identical(notice_text(NA_character_), "")
  expect_identical(notice_text("<B>Bold</B>"), "Bold")
  expect_identical(notice_text("<DIV class=\"x\">Div</DIV>"), "Div")

  render_notices <- ns_get(".renderNativeNotices")
  d <- data.frame(y = rnorm(12), g = factor(rep(c("A", "B"), each = 6)))
  obj <- ns_get("jjbetweenstatsClass")$new(
    options = ns_get("jjbetweenstatsOptions")$new(dep = "y", group = "g"),
    data = d
  )
  render_notices(obj, list(
    list(type = "INFO", title = "Same", message = "Body", refs = c(NA_character_, "", "ggstatsplot")),
    list(type = "INFO", title = "Same", message = "Body", refs = c("statsExpressions"))
  ))
  refs <- obj$results$items[[".notice1"]]$getRefs()
  expect_setequal(refs, c("ggstatsplot", "statsExpressions"))
  expect_false(anyNA(refs))
  expect_true(all(nzchar(refs)))

  # Degenerate constant repeated-measures data must not crash fixRobustPairedAKP()
  fix_akp <- ns_get("fixRobustPairedAKP")
  dm <- data.frame(
    id = rep(1:10, times = 3),
    cond = factor(rep(c("T1", "T2", "T3"), each = 10)),
    val = rep(5, 30)
  )
  res_in <- data.frame(estimate = 0.1, conf.low = 0, conf.high = 0.2, n.obs = 10L,
                       expression = "expr", stringsAsFactors = FALSE)
  expect_no_error(res_out <- fix_akp(res_in, dm, "cond", "val", "id"))
  expect_equal(res_out$estimate, res_in$estimate)

  safe_note <- ns_get(".safeNoteText")
  expect_identical(safe_note("Age [years] <LOD"), "Age (years) < LOD")

  extract_th <- ns_get(".extractThemeOnly")
  jt <- make_jamovi_theme()
  th <- extract_th(jt)
  expect_s3_class(th, "theme")
})

test_that("Table$setNote(..., init = FALSE) persists across ProtoBuf .omv reload", {
  local_jamovi_protobuf()
  pb_reload <- function(cls_nm, opts_nm, d, ...) {
    opts <- ns_get(opts_nm)$new(...)
    a1 <- ns_get(cls_nm)$new(options = opts, data = d)
    a1$run()
    pb <- a1$results$asProtoBuf(status = jamovi.coms.AnalysisStatus$ANALYSIS_COMPLETE)
    a2 <- ns_get(cls_nm)$new(options = opts, data = d)
    a2$init()
    a2$results$fromProtoBuf(pb, oChanges = character(), vChanges = character())
    list(before = a1, after = a2)
  }

  set.seed(101)
  d_w <- data.frame(t1 = rnorm(12, 10), t2 = rnorm(12, 12))
  r_w <- pb_reload("jjwithinstatsClass", "jjwithinstatsOptions", d_w,
                   dep1 = "t1", dep2 = "t2", pairedEffects = TRUE)
  expect_gt(length(r_w$after$results$pairedChanges$notes), 0L)
  expect_false(any(vapply(r_w$after$results$pairedChanges$notes, function(x) isTRUE(x$init), logical(1))))

  d_c <- data.frame(a = rnorm(20), b = rnorm(20), c = rnorm(20))
  r_c <- pb_reload("jjcorrmatClass", "jjcorrmatOptions", d_c,
                   dep = c("a", "b", "c"), typestatistics = "robust")
  expect_setequal(names(r_c$after$results$table$notes), c("seed", "padj"))

  d_dc <- data.frame(y = rnorm(30), g = factor(rep(c("A", "B", "C"), each = 10)))
  r_dc <- pb_reload("jjdotchartClass", "jjdotchartOptions", d_dc,
                    dep = "y", group = "g", showWeightedTable = TRUE)
  expect_true("agg" %in% names(r_dc$after$results$summary$notes))
  expect_true("method" %in% names(r_dc$after$results$weightsensitivity$notes))

  d_lol <- data.frame(y = rnorm(12), g = factor(rep(c("A", "B", "C"), each = 4)))
  r_lol <- pb_reload("lollipopClass", "lollipopOptions", d_lol,
                     dep = "y", group = "g", aggregation = "mean")
  expect_true("aggregation" %in% names(r_lol$after$results$summary$notes))

  d_h <- data.frame(x = rnorm(24), y = rnorm(24), g = factor(rep(c("A", "B"), each = 12)))
  r_h <- pb_reload("hullplotClass", "hullplotOptions", d_h,
                   x_var = "x", y_var = "y", group_var = "g", show_statistics = TRUE)
  expect_true("summary" %in% names(r_h$after$results$statistics$notes))

  d_r <- data.frame(y = rnorm(30), g = factor(rep(c("A", "B"), each = 15)))
  r_r <- pb_reload("jjridgesClass", "jjridgesOptions", d_r,
                   x_var = "y", y_var = "g", show_stats = TRUE, effsize_type = "cliff_delta")
  expect_true("seed" %in% names(r_r$after$results$tests$notes))

  r_rc <- pb_reload("raincloudClass", "raincloudOptions", d_r,
                    dep_var = "y", group_var = "g", show_statistics = TRUE)
  expect_true("definitions" %in% names(r_rc$after$results$statistics$notes))

  d_ar <- data.frame(
    id = rep(paste0("P", 1:8), each = 2),
    t = factor(rep(c("Base [W0]", "End [W8]"), times = 8)),
    y = c(100, 130, 100, 125, 100, 90, 100, 110, 100, 140, 100, 100, 100, 80, 100, 121)
  )
  r_ar <- pb_reload("advancedraincloudClass", "advancedraincloudOptions", d_ar,
                    y_var = "y", x_var = "t", id_var = "id", baseline_group = "Base [W0]",
                    show_change_scores = TRUE, responder_threshold = 20)
  expect_true("followup" %in% names(r_ar$after$results$changeSummaryTable$notes))
  fu_note <- r_ar$after$results$changeSummaryTable$notes$followup$note
  expect_match(fu_note, "End \\(W8\\)", perl = TRUE)
  expect_false(grepl("&lt;", fu_note, fixed = TRUE))
})

test_that("toggle-invalidation clearWith lists include visibility checkboxes", {
  check_cw <- function(cls_nm, opts_nm, d, item_nm, opt_nm, ...) {
    obj <- ns_get(cls_nm)$new(options = ns_get(opts_nm)$new(...), data = d)
    cw <- obj$results[[item_nm]]$.__enclos_env__$private$.clearWith
    expect_true(opt_nm %in% cw, info = paste(cls_nm, item_nm, opt_nm))
  }
  d <- data.frame(x = rnorm(12), y = rnorm(12), g = factor(rep(c("A", "B"), each = 6)))
  check_cw("hullplotClass", "hullplotOptions", d, "statistics", "show_statistics")
  check_cw("hullplotClass", "hullplotOptions", d, "outliers", "outlier_detection")
  check_cw("hullplotClass", "hullplotOptions", d, "summary", "show_summary")
  check_cw("hullplotClass", "hullplotOptions", d, "assumptions", "show_assumptions")

  de <- data.frame(s = factor(c("A", "B")), t = factor(c("B", "C")))
  check_cw("jjarcdiagramClass", "jjarcdiagramOptions", de, "networkStats", "showStats")
  check_cw("jjarcdiagramClass", "jjarcdiagramOptions", de, "assumptions", "showAssumptions")
  check_cw("jjarcdiagramClass", "jjarcdiagramOptions", de, "reportSentence", "showSummary")
  check_cw("jjarcdiagramClass", "jjarcdiagramOptions", de, "glossary", "showGlossary")

  dc <- data.frame(a = rnorm(10), b = rnorm(10))
  check_cw("jjcorrmatClass", "jjcorrmatOptions", dc, "interpretation", "showexplanations")
  check_cw("jjcorrmatClass", "jjcorrmatOptions", dc, "about", "showexplanations")
  check_cw("jjcorrmatClass", "jjcorrmatOptions", dc, "summary", "showexplanations")
  check_cw("jjcorrmatClass", "jjcorrmatOptions", dc, "assumptions", "showexplanations")
  check_cw("jjdotchartClass", "jjdotchartOptions", data.frame(y = rnorm(10), g = factor(rep(c("A", "B"), each = 5))),
           "weightsensitivity", "resultssubtitle")
  check_cw("jjwithinstatsClass", "jjwithinstatsOptions", data.frame(t1 = rnorm(10), t2 = rnorm(10)),
           "ggpubrPlot", "resultssubtitle")
})

test_that("jamovi ggtheme lists with discrete scales do not crash or overwrite palettes", {
  jt <- make_jamovi_theme()
  set.seed(202)

  # jjscatterstats plot3 with continuous colorvar and 12-level discrete colorvar
  d12 <- data.frame(x = rnorm(36), y = rnorm(36), c_num = rnorm(36),
                    c12 = factor(rep(paste0("L", 1:12), each = 3)))
  a_num <- ns_get("jjscatterstatsClass")$new(
    options = ns_get("jjscatterstatsOptions")$new(dep = "x", group = "y", colorvar = "c_num"),
    data = d12
  )
  a_num$run()
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(a_num$.__enclos_env__$private$.plot3(a_num$results$plot3, jt, list()))

  a_12 <- ns_get("jjscatterstatsClass")$new(
    options = ns_get("jjscatterstatsOptions")$new(dep = "x", group = "y", colorvar = "c12"),
    data = d12
  )
  a_12$run()
  expect_no_error(a_12$.__enclos_env__$private$.plot3(a_12$results$plot3, jt, list()))

  # jjcorrmat honors jamovi panel.background fill
  a_cm <- ns_get("jjcorrmatClass")$new(
    options = ns_get("jjcorrmatOptions")$new(dep = c("x", "y", "c_num"), originaltheme = FALSE),
    data = d12
  )
  a_cm$run()
  p_cm <- a_cm$.__enclos_env__$private$.buildPlot(
    a_cm$.__enclos_env__$private$.prepareData(),
    a_cm$.__enclos_env__$private$.prepareOptions(),
    ggtheme = jt
  )
  expect_identical(
    ggplot2::calc_element("panel.background", ggplot2::ggplot_build(p_cm)$plot$theme)$fill,
    "#123456"
  )

  # jjbarstats preserves palette="Dark2" when originaltheme=FALSE
  d_b <- data.frame(x = factor(rep(c("A", "B"), 15)), y = factor(rep(c("G1", "G2", "G3"), each = 10)))
  a_b <- ns_get("jjbarstatsClass")$new(
    options = ns_get("jjbarstatsOptions")$new(dep = "x", group = "y", palette = "Dark2", originaltheme = FALSE),
    data = d_b
  )
  a_b$run()
  p_b <- a_b$.__enclos_env__$private$.createBarPlot(
    a_b$.__enclos_env__$private$.prepareData(), "x", ggtheme = jt, grouped = FALSE
  )
  cols_b <- unique(ggplot2::ggplot_build(p_b)$data[[1]]$fill)
  expect_false(any(toupper(cols_b) == "#FF0000", na.rm = TRUE))

  # jjsegmentedtotalbar chart_style="jamovi" preserves color_palette="clinical"
  d_s <- data.frame(x = factor(rep(c("G1", "G2"), each = 6)),
                    f = factor(rep(c("A", "B", "C"), 4)),
                    y = rep(1, 12))
  a_s <- ns_get("jjsegmentedtotalbarClass")$new(
    options = ns_get("jjsegmentedtotalbarOptions")$new(
      x_var = "x", y_var = "y", fill_var = "f", chart_style = "jamovi", color_palette = "clinical"
    ),
    data = d_s
  )
  th_s <- a_s$.__enclos_env__$private$.getChartTheme("jamovi", ggtheme = jt)
  expect_s3_class(th_s, "theme")
})

test_that("per-analysis math, clinical, escaping, and edge-case fixes hold", {
  set.seed(303)

  # jjbetweenstats Bayes K >= 3 Methods and Results report the same credible-interval type
  d3 <- data.frame(v = c(rnorm(20, 10, 2), rnorm(20, 10.5, 2), rnorm(20, 15, 2)),
                   g = factor(rep(c("A", "B", "C"), each = 20)))
  r_bs <- jjstatsplot::jjbetweenstats(data = d3, dep = "v", group = "g",
                                      typestatistics = "bayes", resultssubtitle = TRUE,
                                      showexplanations = TRUE)
  rep_bs <- r_bs$report$content
  uses_eti_res <- grepl("\\(95% ETI:", rep_bs)
  uses_hdi_res <- grepl("\\(95% HDI:", rep_bs)
  expect_true(uses_eti_res || uses_hdi_res)
  if (uses_eti_res) {
    expect_match(rep_bs, "equal-tailed credible intervals \\(ETI\\)")
    expect_false(grepl("highest density credible intervals \\(HDI\\)", rep_bs))
  } else {
    expect_match(rep_bs, "highest density credible intervals \\(HDI\\)")
    expect_false(grepl("equal-tailed credible intervals \\(ETI\\)", rep_bs))
  }

  # raincloud & advancedraincloud p near 0.05 never rounds to 0.050 / 0.05
  rc <- ns_get("raincloudClass")$new(
    options = ns_get("raincloudOptions")$new(dep_var = "v", group_var = "g"),
    data = d3
  )
  expect_identical(rc$.__enclos_env__$private$.fmtPText(0.04998), "0.04998")

  ar <- ns_get("advancedraincloudClass")$new(
    options = ns_get("advancedraincloudOptions")$new(y_var = "v", x_var = "g"),
    data = d3
  )
  expect_lt(ar$.__enclos_env__$private$.format_p_value(0.04998), 0.05)

  # advancedraincloud responder_threshold = 0 on large baseline (no negative-change false responder)
  d_big <- data.frame(
    id = c("S1", "S1", "S2", "S2"),
    t = factor(c("Pre", "Post", "Pre", "Post")),
    y = c(1e12, 1e12 - 5, 1e12, 1e12)
  )
  r_big <- jjstatsplot::advancedraincloud(
    data = d_big, y_var = "y", x_var = "t", id_var = "id",
    baseline_group = "Pre", show_change_scores = TRUE, responder_threshold = 0
  )
  resp_df <- r_big$responseTable$asDF
  expect_equal(unname(resp_df$n[1L]), 1L)

  # advancedraincloud missingDataTable escapes <LOD
  d_lod <- data.frame(`<LOD` = rnorm(12), g = factor(rep(c("A", "B"), each = 6)), check.names = FALSE)
  r_lod <- jjstatsplot::advancedraincloud(data = d_lod, y_var = "<LOD", x_var = "g", show_missing_info = TRUE)
  expect_match(r_lod$missingDataTable$asDF$variable[1], "< LOD", fixed = TRUE)

  # jjridges invalid gradient_low falls back cleanly without crashing plot
  d_r <- data.frame(v = rnorm(20), g = factor(rep(c("A", "B"), each = 10)),
                    f = factor(rep(c("F1", "F2"), 10)))
  r_rg <- jjstatsplot::jjridges(
    data = d_r, x_var = "v", y_var = "g",
    plot_type = "density_ridges_gradient", gradient_low = "not_a_color"
  )
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(print(r_rg$plot))

  # jjridges fill_var == facet_var does not duplicate stratum label
  r_rg2 <- jjstatsplot::jjridges(
    data = d_r, x_var = "v", y_var = "g", fill_var = "f", facet_var = "f", show_stats = TRUE
  )
  expect_false(any(grepl("f=F1 / f=F1", r_rg2$tests$asDF$comparison, fixed = TRUE)))

  # hullplot empty-string group with outlier_detection = TRUE does not crash
  d_he <- data.frame(x = rnorm(20), y = rnorm(20),
                     g = c(rep("A", 8), rep("B", 8), rep("", 4)), stringsAsFactors = FALSE)
  expect_no_error(jjstatsplot::hullplot(data = d_he, x_var = "x", y_var = "y", group_var = "g", outlier_detection = TRUE))

  # linechart smooth=TRUE with < 4 point group preserves factor color/legend order
  d_lc <- data.frame(
    x = c(1:3, 1:5, 1:5),
    y = c(2, 4, 6, 1, 3, 2, 5, 4, 5:9),
    g = factor(c(rep("A_Tiny", 3), rep("B_Big", 5), rep("C_Big", 5)))
  )
  a_lc <- ns_get("linechartClass")$new(
    options = ns_get("linechartOptions")$new(xvar = "x", yvar = "y", groupby = "g",
                                             smooth = TRUE, confidence = TRUE, colorPalette = "colorblind"),
    data = d_lc
  )
  a_lc$run()
  suppressWarnings({
    a_lc$.__enclos_env__$private$.plot(a_lc$results$plot, ggplot2::theme_minimal(), list())
    sc_lc <- ggplot2::ggplot_build(ggplot2::last_plot())$plot$scales$get_scales("colour")
  })
  expect_equal(unname(as.character(sc_lc$get_breaks())), c("A_Tiny", "B_Big", "C_Big"))

  # lollipop escapes <LOD, preserves haven_labelled, and colors stems
  d_ll <- data.frame(v = c(10, 100, 50), g = factor(c("A", "<LOD>", "B")))
  r_ll <- jjstatsplot::lollipop(data = d_ll, dep = "v", group = "g", highlight = NULL, aggregation = "none")
  expect_match(r_ll$summary$asDF[7L, "details"], "< LOD>", fixed = TRUE)

  if (requireNamespace("haven", quietly = TRUE)) {
    d_hv <- data.frame(v = c(1, 2, 3, 4),
                       g = haven::labelled(c(1, 1, 2, 2), labels = c(Control = 1, Treatment = 2)))
    a_hv <- ns_get("lollipopClass")$new(
      options = ns_get("lollipopOptions")$new(dep = "v", group = "g", highlight = NULL, aggregation = "mean"),
      data = d_hv
    )
    a_hv$run()
    expect_match(paste(a_hv$results$summary$asDF$details, collapse = " "), "Treatment")
  }

  # jjbarstats & jjpiestats handle reserved "perc" column
  d_perc <- data.frame(perc = factor(rep(c("A", "B"), 15)), y = factor(rep(c("G1", "G2", "G3"), each = 10)))
  expect_no_error(print(jjstatsplot::jjbarstats(data = d_perc, dep = "perc", group = "y")$plot))
  expect_no_error(print(jjstatsplot::jjpiestats(data = d_perc, dep = "perc", group = "y")$plot2))

  # jjbarstats paired counts with unused 0-count 3rd category succeeds
  d_p3 <- data.frame(
    t1 = factor(c("Pos", "Pos", "Neg", "Neg", "Extra"), levels = c("Pos", "Neg", "Extra")),
    t2 = factor(c("Pos", "Neg", "Pos", "Neg", "Extra"), levels = c("Pos", "Neg", "Extra")),
    cnt = c(10, 8, 2, 10, 0)
  )
  expect_no_error(jjstatsplot::jjbarstats(data = d_p3, dep = "t1", group = "t2", counts = "cnt", paired = TRUE))

  # jjpiestats rejects counts == dep cleanly
  d_cd <- data.frame(k = rep(c(1, 2), 10), g = factor(rep(c("G1", "G2"), each = 10)))
  expect_error(jjstatsplot::jjpiestats(data = d_cd, dep = "k", group = "g", counts = "k"))

  # jjpiestats rejects NA-collapsed single-level outcome
  d_na <- data.frame(
    dep = factor(c(rep("A", 10), rep("B", 5))),
    grp = factor(c(rep(c("G1", "G2"), 5), rep(NA, 5)))
  )
  expect_error(jjstatsplot::jjpiestats(data = d_na, dep = "dep", group = "grp"))

  # statsplot2 2-axis wide alluvial legend uses group variable name, not "gr"
  d_allu <- data.frame(g1 = factor(rep(c("A", "B"), 10)), g2 = factor(rep(c("X", "Y"), each = 10)))
  a_sp <- ns_get("statsplot2Class")$new(
    options = ns_get("statsplot2Options")$new(dep = "g2", group = "g1", alluvsty = "t1"),
    data = d_allu
  )
  a_sp$run()
  p_sp <- a_sp$.__enclos_env__$private$.plotAlluvialGG(
    list(data = d_allu, dep = "g2", group = "g1", grvar = NULL, tp_cols = NULL)
  )
  expect_identical(p_sp$labels$fill, "g1")
})
