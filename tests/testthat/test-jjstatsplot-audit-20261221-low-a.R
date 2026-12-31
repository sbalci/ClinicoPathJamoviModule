# Regression tests for the LOW findings of the module audit of 2026-12-21
# (docs/audit/MODULE_AUDIT_REPORT_20261221-2358.md), group A: advancedraincloud, hullplot,
# jjarcdiagram, lollipop, jwaffle. Each test fails on the code before the fix.

pkg <- "ClinicoPath"
ns_get <- function(nm) getFromNamespace(nm, pkg)
run_analysis <- function(fn, data, ...) {
  a <- ns_get(paste0(fn, "Class"))$new(options = ns_get(paste0(fn, "Options"))$new(...), data = data)
  a$init()
  a$run()
  a
}
visible_notices <- function(a) Filter(function(i) inherits(i, "Notice") && isTRUE(i$visible), a$results$items)
notice_text <- function(a) paste(vapply(visible_notices(a), function(i) i$content, character(1)), collapse = "\n")
notice_type_of <- function(a, pattern) {
  hit <- Filter(function(i) grepl(pattern, i$content, fixed = TRUE), visible_notices(a))
  if (length(hit) == 0L) return(NA_integer_)
  as.integer(hit[[1]]$.__enclos_env__$private$.type)
}
strip_html <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", x))
rendered_plot <- function(image) {
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf))
  image$saveAs(tf)
  ggplot2::last_plot()
}
arc_data <- function(n = 30) {
  set.seed(11)
  data.frame(id = factor(seq_len(n)), grp = factor(rep(c("A", "B"), length.out = n)),
             y = round(rnorm(n, 50, 10), 1))
}

# ---- advancedraincloud ---------------------------------------------------------

test_that("advancedraincloud: declarations and method notes are INFO, cautions stay WARNING", {
  d <- arc_data()
  d$y[1:3] <- 0
  a <- run_analysis("advancedraincloud", d, y_var = "y", x_var = "grp", population_type = "pp",
                    log_transform = TRUE, show_mcid = TRUE, mcid_value = 5)
  info <- as.integer(jmvcore::NoticeType$INFO)
  expect_equal(notice_type_of(a, "Population is declared as 'Per-Protocol'"), info)
  expect_equal(notice_type_of(a, "0.01 offset was added before log transformation"), info)
  expect_equal(notice_type_of(a, "The MCID band maps"), info)
  b <- run_analysis("advancedraincloud", d[d$grp == "A" | seq_len(nrow(d)) <= 4, ], y_var = "y", x_var = "grp",
                    show_comparisons = TRUE)
  expect_equal(notice_type_of(b, "Small group sample size"), as.integer(jmvcore::NoticeType$WARNING))
})

test_that("advancedraincloud: notices are not duplicated to the console with message()", {
  d <- arc_data()
  d$y[1:3] <- 0
  expect_no_message(run_analysis("advancedraincloud", d, y_var = "y", x_var = "grp", log_transform = TRUE))
  d$y <- 7
  expect_no_message(run_analysis("advancedraincloud", d, y_var = "y", x_var = "grp"))
})

test_that("advancedraincloud: effect-size panel carries no wall-clock timing", {
  run_body <- paste(deparse(ns_get("advancedraincloudClass")$private_methods$.run), collapse = "\n")
  expect_false(grepl("Computed in", run_body, fixed = TRUE))
  expect_false(grepl("Sys.time", run_body, fixed = TRUE))
})

test_that("advancedraincloud: relative-tolerance bands are labelled as % of mean, not CV", {
  a <- run_analysis("advancedraincloud", arc_data(), y_var = "y", x_var = "grp", show_cv_bands = TRUE,
                    cv_band_1 = 15, cv_band_2 = 20)
  p <- rendered_plot(a$results$plot)
  labels <- unlist(lapply(p$layers, function(l) l$aes_params$label))
  expect_true("\u00b115% of mean" %in% labels)
  expect_true("\u00b120% of mean" %in% labels)
  expect_false(any(grepl("^CV ", labels)))
})

test_that("advancedraincloud: withheld group comparisons explain the blank row in a table note", {
  d <- arc_data(20)
  d$id <- factor(rep(1:10, 2))
  a <- run_analysis("advancedraincloud", d, y_var = "y", x_var = "grp", id_var = "id", show_comparisons = TRUE)
  note <- a$results$comparisonTable$notes$withheld
  expect_false(is.null(note))
  expect_match(note$note, "repeated subject IDs", fixed = TRUE)
  b <- run_analysis("advancedraincloud", arc_data(), y_var = "y", x_var = "grp", show_comparisons = TRUE)
  expect_null(b$results$comparisonTable$notes$withheld)
})

test_that("advancedraincloud: log-scale clinical report states the scale in one sentence", {
  a <- run_analysis("advancedraincloud", arc_data(), y_var = "y", x_var = "grp", generate_report = TRUE,
                    log_transform = TRUE)
  expect_match(strip_html(a$results$clinical_report$content), "Overall mean (SD) on the log scale:", fixed = TRUE)
})

# ---- hullplot ------------------------------------------------------------------

test_that("hullplot: text says the hulls outline supplied groups, not discover them", {
  d <- data.frame(x = rnorm(30), y = rnorm(30), g = factor(rep(c("A", "B", "C"), 10)))
  welcome <- run_analysis("hullplot", d, x_var = "x", y_var = "y")$results$todo$content
  expect_false(grepl("natural groupings", welcome, fixed = TRUE))
  expect_match(welcome, "do not discover new ones", fixed = TRUE)
  a <- run_analysis("hullplot", d, x_var = "x", y_var = "y", group_var = "g", show_summary = TRUE)
  s <- strip_html(a$results$summary$content)
  expect_false(grepl("valuable for identifying patient subgroups", s, fixed = TRUE))
  expect_match(s, "they do not discover new groups", fixed = TRUE)
})

# ---- jjarcdiagram --------------------------------------------------------------

conflict_edges <- function(k = 12) {
  nodes <- paste0("n", seq_len(k))
  data.frame(source = c(nodes, rep("hub2", k)), target = c(rep("hub", k), nodes),
             grp = factor(c(rep("G1", k), rep("G2", k))))
}

test_that("jjarcdiagram: group conflicts are one notice with a count and at most 10 nodes", {
  a <- run_analysis("jjarcdiagram", conflict_edges(12), source = "source", target = "target", group = "grp")
  hits <- Filter(function(i) grepl("conflicting group labels", i$content, fixed = TRUE), visible_notices(a))
  expect_length(hits, 1L)
  txt <- hits[[1]]$content
  expect_match(txt, "12 node(s) have conflicting group labels; the first 10 are", fixed = TRUE)
  expect_equal(lengths(regmatches(txt, gregexpr("has groups", txt, fixed = TRUE))), 10L)
  b <- run_analysis("jjarcdiagram", conflict_edges(3), source = "source", target = "target", group = "grp")
  expect_match(notice_text(b), "3 node(s) have conflicting group labels: 'n1' has groups G1, G2", fixed = TRUE)
})

test_that("jjarcdiagram: a failed plot raises on the plot instead of a lost notice", {
  d <- data.frame(source = c("a", "b", "c"), target = c("b", "c", "a"))
  a <- run_analysis("jjarcdiagram", d, source = "source", target = "target")
  priv <- a$.__enclos_env__$private
  unlockBinding(".createArcPlot", priv)
  priv$.createArcPlot <- function(...) stop("boom")
  expect_error(priv$.plot(a$results$plot), "arc diagram could not be created: boom", fixed = TRUE)
})

test_that("jjarcdiagram: the highest degree names its node and unit without a stray space", {
  d <- data.frame(source = c("a", "a", "a", "b"), target = c("b", "c", "d", "c"))
  a <- run_analysis("jjarcdiagram", d, source = "source", target = "target", showStats = TRUE)
  cell <- function(col) a$results$networkStats$getCell(rowKey = "degree", col = col)$value
  expect_equal(cell("count"), 3)
  expect_identical(cell("details"), "a (connections)")
  expect_false(grepl("( ", a$results$networkInterpretation$content, fixed = TRUE))
})

# ---- lollipop ------------------------------------------------------------------

test_that("lollipop: the colour option says it sets one lollipop colour", {
  path <- testthat::test_path("..", "..", "jamovi", "lollipop.a.yaml")
  skip_if_not(file.exists(path), "jamovi/ sources are not in the installed-check layout")
  a <- yaml::read_yaml(path)
  opt <- Filter(function(o) identical(o$name, "colorScheme"), a$options)[[1]]
  expect_equal(opt$title, "Lollipop color")
  expect_setequal(vapply(opt$options, `[[`, "", "name"), c("default", "jamovi", "clinical", "viridis", "colorblind"))
})

# ---- jwaffle -------------------------------------------------------------------

test_that("jwaffle: weighted counts are rounded to at most 2 decimals", {
  d <- data.frame(g = factor(c("A", "B")), w = c(223.6122, 99.20864))
  a <- run_analysis("jwaffle", d, groups = "g", counts = "w", showSummaries = TRUE)
  s <- a$results$analysisSummary$content
  expect_match(s, "n=223.61", fixed = TRUE)
  expect_match(s, "n=99.21", fixed = TRUE)
  expect_false(grepl("223.6122", s, fixed = TRUE))
  fmt <- a$.__enclos_env__$private$.fmtCount
  expect_equal(fmt(c(12, 1523456, 0.1 + 0.2)), c("12", "1,523,456", "0.3"))
})

test_that("jwaffle: a user label containing braces is inserted verbatim", {
  d <- data.frame(g = factor(c(rep("{pct}", 6), rep("B", 4))))
  a <- run_analysis("jwaffle", d, groups = "g", showSummaries = TRUE)
  s <- a$results$analysisSummary$content
  expect_match(s, "{pct}: 60.0%", fixed = TRUE)
  expect_false(grepl("(pct)", s, fixed = TRUE))
})

test_that("jwaffle: default palette is qualitative for 4+ categories; >8 says it is no longer CVD safe", {
  d <- data.frame(g = factor(rep(LETTERS[1:9], each = 3)))
  a <- run_analysis("jwaffle", d, groups = "g")
  pal <- a$.__enclos_env__$private$.generateColorPalette(4)
  expect_equal(as.vector(pal), c("#56B4E9", "#E69F00", "#009E73", "#F0E442"))
  expect_match(notice_text(a), "9 categories exceed the 8 colors of the color-blind-safe palette", fixed = TRUE)
  b <- run_analysis("jwaffle", d[d$g %in% LETTERS[1:4], , drop = FALSE], groups = "g", color_palette = "colorblind")
  expect_false(grepl("exceed the 8 colors", notice_text(b), fixed = TRUE))
})
