# Module audit 2026-12-07 [LOW] follow-ups, group C: jjbetweenstats, jjdotplotstats,
# jjdotchart, jjwithinstats, jwaffle. One test_that() per finding class.

lowC_run <- function(name, data, ...) {
  a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  a
}
lowC_notices <- function(a) {
  paste(vapply(Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), a$results$items),
               function(n) as.character(n$content), ""), collapse = "\n")
}
lowC_text <- function(x) gsub("<[^>]*>", "", paste(x, collapse = ""))

# ---- jwaffle ----------------------------------------------------------------

test_that("jwaffle prints large counts with a thousands separator, never in scientific notation", {
  d <- data.frame(g = factor(c("A", "B", "C")), w = c(1523456, 300000, 176544))
  a <- lowC_run("jwaffle", d, groups = "g", counts = "w", showSummaries = TRUE)
  txt <- lowC_text(a$results$analysisSummary$content)
  expect_match(txt, "1,523,456", fixed = TRUE)
  expect_match(txt, "2,000,000", fixed = TRUE)
  expect_false(grepl("e+0", txt, fixed = TRUE))

  # faceted summary: the "Overall Sample" total went raw into .fmt() ("3e+05")
  df <- data.frame(g = factor(c("A", "B", "A", "B")), f = factor(c("X", "X", "Y", "Y")),
                   w = c(100000, 50000, 100000, 50000))
  af <- lowC_run("jwaffle", df, groups = "g", facet = "f", counts = "w", showSummaries = TRUE)
  tf <- lowC_text(af$results$analysisSummary$content)
  expect_match(tf, "300,000 weighted units", fixed = TRUE)
  expect_false(grepl("e+0", tf, fixed = TRUE))
})

test_that("jwaffle's faceted summary does not call a 34% plurality predominant", {
  d <- data.frame(g = factor(rep(c("A", "B", "C"), c(34, 33, 33))), f = factor(rep("X", 100)))
  a <- lowC_run("jwaffle", d, groups = "g", facet = "f", showSummaries = TRUE)
  txt <- lowC_text(a$results$analysisSummary$content)
  expect_false(grepl("predominates", txt, fixed = TRUE))
  expect_match(txt, "is the largest share (34.0%)", fixed = TRUE)
})

test_that("jwaffle notices: no dead accumulator state, and a failing notice is not swallowed", {
  a <- jwaffleClass$new(options = jwaffleOptions$new(groups = "g"),
                        data = data.frame(g = factor(c("A", "B"))))
  priv <- a$.__enclos_env__$private
  expect_false(any(c(".messages", ".max_severity") %in% names(priv)))
  unlockBinding(".addNotice", priv)
  priv$.addNotice <- function(...) stop("notice sink failed")
  expect_error(priv$.accumulateMessage("x", "STRONG_WARNING"), "notice sink failed")
})

# ---- jjdotchart -------------------------------------------------------------

test_that("jjdotchart's n = 1 notice says the group has no interval, not a zero-width one", {
  set.seed(5)
  d <- data.frame(v = c(rnorm(40, 10), rnorm(40, 12), rnorm(40, 11), 99),
                  g = factor(rep(c("A", "B", "C", "Solo"), c(40, 40, 40, 1))))
  n <- lowC_notices(lowC_run("jjdotchart", d, dep = "v", group = "g", testvalue = 10))
  expect_match(n, "shown without an interval, and its SD and CI are left blank", fixed = TRUE)
  expect_false(grepl("zero-width", n, fixed = TRUE))
})

test_that("jjdotchart at k = 2: no p-value caution, and the weighting table cells are blank", {
  set.seed(6)
  d <- data.frame(v = rnorm(60, 10), g = factor(rep(c("A", "B"), each = 30)))
  a <- lowC_run("jjdotchart", d, dep = "v", group = "g", testvalue = 10, showWeightedTable = TRUE)
  expect_false(grepl("treat the p-value", lowC_notices(a), fixed = TRUE))
  wt <- a$results$weightsensitivity
  for (col in c("estimate", "se", "ci_low", "ci_high", "vsref", "pvalue"))
    for (r in seq_len(wt$rowCount))
      expect_identical(wt$getCell(rowNo = r, col)$value, "", info = paste(col, r))

  # k = 3 keeps the caution (a p-value exists there)
  d3 <- data.frame(v = rnorm(90, 10), g = factor(rep(c("A", "B", "C"), each = 30)))
  expect_match(lowC_notices(lowC_run("jjdotchart", d3, dep = "v", group = "g", testvalue = 10)),
               "treat the p-value", fixed = TRUE)
})

test_that("jjdotchart's weighting note names the t-test behind the unweighted row", {
  set.seed(7)
  d <- data.frame(v = rnorm(200, 10, 2), g = factor(rep(paste0("L", 1:5), each = 40)))
  a <- lowC_run("jjdotchart", d, dep = "v", group = "g", testvalue = 10,
                typestatistics = "nonparametric", showWeightedTable = TRUE)
  note <- paste(vapply(a$results$weightsensitivity$notes, function(n) n$note, ""), collapse = " ")
  expect_match(note, "The unweighted row is a one-sample t-test", fixed = TRUE)
  expect_match(note, "can therefore differ from the Wilcoxon signed-rank test", fixed = TRUE)
})

test_that("jjdotchart group labels starting with '<' survive the table cell", {
  set.seed(8)
  d <- data.frame(v = rnorm(90, 10), g = factor(rep(c("<LOD", "Mid", "High"), each = 30)))
  a <- lowC_run("jjdotchart", d, dep = "v", group = "g", testvalue = 10, showSummaryTable = TRUE)
  t <- a$results$summary
  grps <- vapply(seq_len(t$rowCount), function(r) as.character(t$getCell(rowNo = r, "grp")$value), "")
  expect_true("< LOD" %in% grps)
  expect_false("<LOD" %in% grps)
})

# ---- jjdotplotstats ---------------------------------------------------------

test_that("jjdotplotstats: Methods sentence is one-sided for 3+ parametric groups, and the KW interval is not called BCa", {
  set.seed(9)
  d <- data.frame(y = rnorm(90, rep(c(10, 11, 12), each = 30)), g = factor(rep(c("a", "b", "c"), each = 30)))
  a <- lowC_run("jjdotplotstats", d, dep = "y", group = "g", typestatistics = "parametric",
                showexplanation = TRUE)
  txt <- lowC_text(a$results$explanation$content)
  expect_match(txt, "a one-sided 95 per cent confidence interval.", fixed = TRUE)
  expect_false(grepl("interval interval", txt, fixed = TRUE))

  k <- lowC_run("jjdotplotstats", d, dep = "y", group = "g", typestatistics = "nonparametric",
                showexplanation = TRUE)
  kt <- lowC_text(k$results$explanation$content)
  expect_false(grepl("two-sided bias-corrected and accelerated (BCa) bootstrap confidence interval", kt, fixed = TRUE))
  expect_match(kt, "kept at least at the percentile bound", fixed = TRUE)
})

test_that("jjdotplotstats: the effect-size fallback path does not claim the test failed", {
  set.seed(10)
  d <- data.frame(y = rnorm(60, rep(c(10, 11), each = 30)), g = factor(rep(c("a", "b"), each = 30)))
  a <- jjdotplotstatsClass$new(options = jjdotplotstatsOptions$new(dep = "y", group = "g"), data = d)
  priv <- a$.__enclos_env__$private
  priv$.subtitleUncomputable <- NULL
  priv$.subtitleFallback <- "effect size engine error"
  s <- priv$.plainResultSentence(d, list(typestatistics = "parametric", digits = 2L, conflevel = 0.95,
                                         dep = "y", group = "g"),
                                 2L, NULL, "Welch's t-test", "Hedges' g")
  expect_match(s, "was computed, but the selected effect size could not be", fixed = TRUE)
  expect_false(grepl("could not be evaluated", s, fixed = TRUE))
})

test_that("jjdotplotstats bfmessage description no longer limits the caption to two groups", {
  p <- file.path(testthat::test_path("..", ".."), "jamovi", "jjdotplotstats.a.yaml")
  skip_if_not(file.exists(p), "a.yaml not available in this layout")
  y <- yaml::read_yaml(p)
  skip_if(is.null(y$options), "a.yaml not available in this layout")
  bf <- Filter(function(o) identical(o$name, "bfmessage"), y$options)[[1]]
  expect_false(grepl("exactly two", bf$description$R, fixed = TRUE))
  expect_match(bf$description$R, "three or more", fixed = TRUE)
})

# ---- jjbetweenstats ---------------------------------------------------------

test_that("jjbetweenstats reports a one-sided interval for 3+ groups when inference is shown", {
  set.seed(12)
  d <- data.frame(y = rnorm(90, rep(c(10, 11, 12), each = 30)), g = factor(rep(c("a", "b", "c"), each = 30)))
  a <- lowC_run("jjbetweenstats", d, dep = "y", group = "g", typestatistics = "parametric",
                showexplanations = TRUE, resultssubtitle = TRUE)
  txt <- lowC_text(a$results$report$content)
  expect_match(txt, "the 95% confidence interval of the effect size is one-sided", fixed = TRUE)
  expect_match(txt, "one-sided 95% CI: [0-9.]+ to 1[.]00")

  a2 <- lowC_run("jjbetweenstats", d[d$g != "c", ], dep = "y", group = "g",
                 typestatistics = "parametric", showexplanations = TRUE, resultssubtitle = TRUE)
  t2 <- lowC_text(a2$results$report$content)
  expect_false(grepl("one-sided", t2, fixed = TRUE))
})

test_that("jjbetweenstats companion-panel note names tests, not R functions or option codes", {
  set.seed(13)
  d <- data.frame(y = rnorm(90), g = factor(rep(c("a", "b", "c"), each = 30)))
  a <- jjbetweenstatsClass$new(options = jjbetweenstatsOptions$new(dep = "y", group = "g",
                                                                    typestatistics = "robust"), data = d)
  note <- a$.__enclos_env__$private$.ggpubrStatLayer(3L)$note
  expect_match(note, "Kruskal-Wallis test", fixed = TRUE)
  expect_match(note, "no robust equivalent", fixed = TRUE)
  expect_false(grepl("kruskal.test", note, fixed = TRUE))
  ab <- jjbetweenstatsClass$new(options = jjbetweenstatsOptions$new(dep = "y", group = "g",
                                                                     typestatistics = "bayes"), data = d)
  nb <- ab$.__enclos_env__$private$.ggpubrStatLayer(2L)$note
  expect_match(nb, "Mann-Whitney U test", fixed = TRUE)
  expect_match(nb, "no Bayesian equivalent", fixed = TRUE)
})

test_that("jjbetweenstats Split By robust panels carry the main figure's (clamped) subtitle", {
  skip_if_not_installed("ggstatsplot")
  set.seed(14)
  d <- data.frame(y = rnorm(120, rep(c(10, 12, 14), 40)), g = factor(rep(c("a", "b", "c"), 40)),
                  s = factor(rep(c("S1", "S2"), each = 60)))
  a <- jjbetweenstatsClass$new(options = jjbetweenstatsOptions$new(
    dep = "y", group = "g", grvar = "s", typestatistics = "robust", resultssubtitle = TRUE), data = d)
  suppressWarnings(suppressMessages(a$init()))
  priv <- a$.__enclos_env__$private
  opts <- priv$.prepareOptions()
  gp <- suppressWarnings(suppressMessages(ggstatsplot::grouped_ggbetweenstats(
    data = d, x = g, y = y, grouping.var = s, type = "robust", pairwise.display = "none")))
  filled <- suppressWarnings(suppressMessages(priv$.fillGroupedBayesSubtitles(gp, "g", "y", opts)))
  for (i in seq_along(filled)) {
    want <- suppressWarnings(priv$.subtitleExpr(gp[[i]]$data, "g", "y", opts))
    expect_identical(deparse(filled[[i]]$labels$subtitle), deparse(want))
  }
})

# ---- jjwithinstats ----------------------------------------------------------

test_that("jjwithinstats: a failed robust 3+ AKP recomputation omits the subtitle instead of falling back", {
  set.seed(15)
  n <- 30
  d <- data.frame(pre = rnorm(n, 10), post = rnorm(n, 11), fu = rnorm(n, 12))
  testthat::local_mocked_bindings(fixRobustPairedAKP = function(...) stop("bootstrap draws were NaN"))
  a <- lowC_run("jjwithinstats", d, dep1 = "pre", dep2 = "post", dep3 = "fu",
                typestatistics = "robust", resultssubtitle = TRUE)
  priv <- a$.__enclos_env__$private
  expect_true(isTRUE(priv$.subtitleSuppressed))
  msgs <- lowC_notices(a)
  expect_match(msgs, "robust AKP effect size across three or more measurements could not be computed", fixed = TRUE)
  expect_false(grepl("'Effect size type' does not affect", msgs, fixed = TRUE))
})

test_that("jjwithinstats explains the robust 3+ effect size's direction and its interval level", {
  set.seed(16)
  d <- data.frame(pre = rnorm(30, 10), post = rnorm(30, 11), fu = rnorm(30, 12))
  a <- lowC_run("jjwithinstats", d, dep1 = "pre", dep2 = "post", dep3 = "fu",
                typestatistics = "robust", showExplanations = TRUE)
  txt <- lowC_text(a$results$explanations$content)
  expect_match(txt, "positive when values fall", fixed = TRUE)
  # jjstatsplot 1.2.1: the AKP interval is now drawn at the chosen Confidence level
  #   (it used to be a fixed 95%, which this test asserted).
  expect_match(txt, "2000-draw percentile bootstrap at the chosen confidence level", fixed = TRUE)
})
