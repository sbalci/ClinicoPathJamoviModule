# Module audit 2026-12-07 [LOW] follow-ups, group D: jjscatterstats, jjcorrmat, linechart,
# jjarcdiagram, jjsegmentedtotalbar, jjhistostats. One test_that per finding class.

lowd_run <- function(name, data, ...) {
  a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  a
}
lowd_notice_items <- function(a) {
  Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), a$results$items)
}
lowd_notices <- function(a) {
  vapply(lowd_notice_items(a), function(n) as.character(n$content), "")
}
lowd_notice_types <- function(a) {
  vapply(lowd_notice_items(a), function(n) as.integer(n$.__enclos_env__$private$.type), 0L)
}
lowd_priv <- function(name, ...) {
  a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...),
                                      data = data.frame(x = 1:3))
  a$.__enclos_env__$private
}
lowd_yaml <- function(file) {
  p <- testthat::test_path("..", "..", "jamovi", file)
  if (!file.exists(p)) testthat::skip("jamovi/ sources not available")
  yaml::read_yaml(p)
}

# C5: one correlation-strength convention (Mukaka 2012) in jjscatterstats, jjcorrmat and linechart.
# r = 0.25 was "weak-to-moderate" in jjcorrmat and "negligible" in jjscatterstats; r = 0.45 "moderate"
# vs "weak"; r = 0.92 "strong" vs "very strong". jjcorrmat cited Schober/Cohen for cut-points neither uses.
test_that("the same r gets the same strength word, cited to Mukaka 2012, in all three analyses", {
  skip_if_not(exists("jjscatterstatsClass") && exists("jjcorrmatClass") && exists("linechartClass"))
  sc <- lowd_priv("jjscatterstats")
  cm <- lowd_priv("jjcorrmat")
  lc <- lowd_priv("linechart")
  expect_match(sc$.summaryBandSentence(0.25), "negligible", fixed = TRUE)
  expect_match(cm$.interpretCorrelation(0.25, 0.01), "negligible", fixed = TRUE)
  expect_match(lc$.interpretEffectSize(0.25^2), "Strength: negligible", fixed = TRUE)
  expect_match(cm$.interpretCorrelation(0.45, 0.01), "weak positive association", fixed = TRUE)
  expect_match(cm$.interpretCorrelation(-0.92, 0.01), "very strong negative association", fixed = TRUE)
  expect_match(lc$.interpretEffectSize(0.92^2), "Strength: very strong", fixed = TRUE)
  expect_false(grepl("weak-to-moderate|moderate-to-strong", cm$.interpretCorrelation(0.25, 0.01)))
  # linechart has no private band function of its own any more
  expect_null(lc$.correlationBandKey)
  # whole sentences: no one-word band spliced into a template
  expect_false(grepl("{band}", paste(deparse(lc$.interpretEffectSize), collapse = ""), fixed = TRUE))

  set.seed(11)
  d <- data.frame(a = stats::rnorm(40), b = stats::rnorm(40), c = stats::rnorm(40))
  cmr <- lowd_run("jjcorrmat", d, dep = c("a", "b", "c"), showexplanations = TRUE)
  txt <- paste(cmr$results$about$content, cmr$results$assumptions$content, cmr$results$summary$content,
               cmr$results$interpretation$content)
  expect_match(txt, "Mukaka (2012)", fixed = TRUE)
  expect_false(grepl("Schober|Cohen, 1988", txt))

  ld <- data.frame(x = 1:30, y = 1:30 + stats::rnorm(30))
  lcr <- lowd_run("linechart", ld, xvar = "x", yvar = "y", trendline = TRUE)
  expect_match(lcr$results$assumptions$content, "0.90", fixed = TRUE)
  expect_false(grepl("0.10 to", lcr$results$assumptions$content, fixed = TRUE))

  for (f in c("jjscatterstats.r.yaml", "jjcorrmat.r.yaml", "linechart.r.yaml"))
    expect_true("Mukaka2012" %in% unlist(lowd_yaml(f)$refs), info = f)
})

# jjscatterstats: an exact p = 0 printed "p = 0.00" in the subtitle; a Bayes factor that could not
# be computed (NA) was read as "anecdotal" evidence.
test_that("jjscatterstats subtitle and Bayes summary do not misreport degenerate values", {
  skip_if_not(exists("jjscatterstatsClass"))
  sc <- lowd_priv("jjscatterstats")
  st <- list(valid = TRUE, type = "parametric", conf_level = 0.95, conf.low = 0.99, conf.high = 1,
             estimate = 1, n = 10, statistic = Inf, df = 8, p.value = 0)
  dep1 <- function(x) gsub("\\s+", " ", paste(deparse(x), collapse = " "))
  expr <- dep1(sc$.buildPlotmathExpr(st, digits = 2L))
  expect_match(expr, "italic(p) < \"0.001\"", fixed = TRUE)  # the Summary's floor, max(dp, 3) (audit 2026-12-21)
  expect_false(grepl("\"0.00\"", expr, fixed = TRUE))
  st$p.value <- 0.2
  expect_match(dep1(sc$.buildPlotmathExpr(st, digits = 2L)), "italic(p) == \"0.20\"", fixed = TRUE)

  bst <- list(valid = TRUE, type = "bayes", method = "Bayesian Pearson correlation", estimate = 0.4,
              log_bf01 = NA_real_, conf.low = 0.1, conf.high = 0.7, conf_level = 0.95, n = 20)
  txt <- sc$.formatSummarySentence(bst, "a", "b", 2L)
  expect_false(grepl("anecdotal", txt, fixed = TRUE))
  expect_match(txt, "could not be computed", fixed = TRUE)
})

# jjcorrmat: a Bayesian computation failure was silent and footnoted as "not estimable with these
# data"; it now has its own notice and footnote. Small-n notice under pairwise deletion said
# "complete cases" for the smallest pairwise N.
test_that("jjcorrmat reports a failed Bayesian computation as a failure", {
  skip_if_not(exists("jjcorrmatClass"))
  skip_if_not_installed("BayesFactor")
  real_bf <- BayesFactor::correlationBF
  n_calls <- 0L
  testthat::local_mocked_bindings(correlationBF = function(...) {
    n_calls <<- n_calls + 1L
    if (n_calls == 1L) stop("sampler failed")
    real_bf(...)
  }, .package = "BayesFactor")
  set.seed(12)
  d <- data.frame(a = stats::rnorm(30), b = stats::rnorm(30), c = stats::rnorm(30))
  a <- lowd_run("jjcorrmat", d, dep = c("a", "b", "c"), typestatistics = "bayes")
  expect_true(any(grepl("Bayesian computation failed for 1 variable pair", lowd_notices(a), fixed = TRUE)))
  tab <- a$results$table
  foot <- unlist(lapply(seq_len(tab$rowCount), function(i)
    unlist(lapply(c("r", "bf"), function(col) tab$getCell(rowNo = i, col)$footnotes))))
  expect_true(any(grepl("numerical failure", foot, fixed = TRUE)))

  n_calls <- 0L
  testthat::local_mocked_bindings(correlationBF = function(...) stop("sampler failed"),
                                  .package = "BayesFactor")
  expect_error(lowd_run("jjcorrmat", d, dep = c("a", "b"), typestatistics = "bayes"),
               "failed for every variable pair", fixed = TRUE)
})

test_that("jjcorrmat small-n notice names the smallest pairwise N under pairwise deletion", {
  skip_if_not(exists("jjcorrmatClass"))
  set.seed(13)
  d <- data.frame(a = stats::rnorm(25), b = stats::rnorm(25), c = stats::rnorm(25))
  d$a[1:10] <- NA
  a <- lowd_run("jjcorrmat", d, dep = c("a", "b", "c"), naHandling = "pairwise")
  txt <- lowd_notices(a)
  expect_true(any(grepl("fewest complete observations", txt, fixed = TRUE)))
  expect_false(any(grepl("complete cases)", txt, fixed = TRUE)))
})

# linechart: assumptions-panel STRONG_WARNINGs were inserted below the data-quality WARNINGs, and the
# repeated-X condition produced two notices (WARNING + STRONG_WARNING). Group and variable names went
# raw into table cells, so "<LOD" vanished.
test_that("linechart orders notices by severity and folds the repeated-X notices into one", {
  skip_if_not(exists("linechartClass"))
  set.seed(14)
  d <- data.frame(x = c(1, 1, 2, 3, 3, 5, 8, 9, 9, 12, 13, 13),
                  y = c(1, 2, 2, 4, 3, 6, 9, 8, 10, 13, 12, 15))
  a <- lowd_run("linechart", d, xvar = "x", yvar = "y", trendline = TRUE)
  txt <- lowd_notices(a)
  types <- lowd_notice_types(a)
  expect_equal(sum(grepl("same X value|per X value", txt)), 1L)
  expect_true(any(grepl("independent observations", txt[types == jmvcore::NoticeType$STRONG_WARNING])))
  top <- types[types != jmvcore::NoticeType$INFO]
  expect_false(is.unsorted(top))  # STRONG_WARNING (1) before WARNING (2)
})

test_that("linechart keeps '<' labels visible in table cells", {
  skip_if_not(exists("linechartClass"))
  set.seed(15)
  d <- data.frame(x = rep(1:10, 2), y = c(1:10, 10:1) + stats::rnorm(20, 0, 0.2),
                  g = factor(rep(c("<LOD", "Detected"), each = 10)))
  a <- lowd_run("linechart", d, xvar = "x", yvar = "y", groupby = "g", trendline = TRUE)
  cells <- unlist(a$results$correlation$asDF)
  expect_true(any(grepl("< LOD", cells, fixed = TRUE)))
  expect_false(any(grepl("<LOD", cells, fixed = TRUE)))
})

# jjarcdiagram: preset notice printed option codes; gray-node statement held only with colour by group;
# "Rows Excluded" counted rows before self-loop removal and aggregation; the disconnected clause said hub
# rankings reflect one component; the lost-node list had no cap.
test_that("jjarcdiagram notices are accurate and use option labels", {
  skip_if_not(exists("jjarcdiagramClass"))
  d <- data.frame(s = c("A", "A", "A", "B", "D", NA, "E", "G"),
                  t = c("B", "B", "C", "C", "F", "C", "E", "H"),
                  g = c("x", "x", "x", NA, "y", "x", "y", NA))
  a <- lowd_run("jjarcdiagram", d, source = "s", target = "t", group = "g",
                analysisPreset = "pathway_network", colorByGroup = FALSE, showSummary = TRUE)
  txt <- lowd_notices(a)
  expect_false(any(grepl("sortNodes =", txt, fixed = TRUE)))
  expect_true(any(grepl("Node order to 'By degree'", txt, fixed = TRUE)))
  expect_false(any(grepl("shown in gray", txt, fixed = TRUE)))
  # 8 rows - 1 missing - 1 self-loop = 6 rows, of which A-B is duplicated -> 5 distinct edges
  expect_true(any(grepl("remaining 5 edges", txt, fixed = TRUE)))
  expect_true(any(grepl("no group label", txt, fixed = TRUE)))
  rep_txt <- a$results$reportSentence$content
  expect_match(rep_txt, "betweenness values are not comparable", fixed = TRUE)
  expect_false(grepl("reflect a single component", rep_txt, fixed = TRUE))

  b <- lowd_run("jjarcdiagram", d, source = "s", target = "t", group = "g", colorByGroup = TRUE)
  expect_true(any(grepl("shown in gray", lowd_notices(b), fixed = TRUE)))

  loops <- data.frame(s = c("A", paste0("L", 1:15)), t = c("B", paste0("L", 1:15)))
  l <- lowd_run("jjarcdiagram", loops[c(1, 1, 1:16), ], source = "s", target = "t")
  ltxt <- paste(lowd_notices(l), collapse = " ")
  expect_match(ltxt, "The first 10 are", fixed = TRUE)
  expect_false(grepl("L15", ltxt, fixed = TRUE))
})

# jjsegmentedtotalbar: unticked "Values are counts" was told its values are "not numbers of cases";
# a 97.5% interval was labelled "98% CI"; narrative panels were reset with "" (skipped by the client).
test_that("jjsegmentedtotalbar notes, CI label and panel resets are accurate", {
  skip_if_not(exists("jjsegmentedtotalbarClass"))
  d <- data.frame(arm = factor(rep(c("A", "B"), each = 4)),
                  resp = factor(rep(c("Yes", "No"), 4)),
                  n = c(12, 3, 9, 6, 2, 13, 4, 11))
  a <- lowd_run("jjsegmentedtotalbar", d, x_var = "arm", y_var = "n", fill_var = "resp", y_is_count = FALSE)
  notes <- vapply(a$results$composition_table$notes, function(n) n$note, "")
  expect_false(any(grepl("not numbers of cases", notes, fixed = TRUE)))
  expect_true(any(grepl("only when that variable counts cases", notes, fixed = TRUE)))

  b <- lowd_run("jjsegmentedtotalbar", d, x_var = "arm", y_var = "n", fill_var = "resp",
                y_is_count = TRUE, show_statistical_tests = TRUE, fisher_exact = TRUE,
                confidence_level = 0.975)
  tests_txt <- paste(unlist(b$results$statistical_tests$asDF), collapse = " ")
  expect_match(tests_txt, "97.5% CI", fixed = TRUE)
  expect_false(grepl("98% CI", tests_txt, fixed = TRUE))

  e <- lowd_run("jjsegmentedtotalbar", d, x_var = "arm", y_var = "n",
                showInterpretation = TRUE, showSummary = TRUE)
  expect_true(nzchar(e$results$interpretation$content))
  expect_true(nzchar(e$results$clinical_summary$content))
})

# jjhistostats: "robust test cannot be computed" was shown at INFO; the colour notice fired for a
# disabled control and did not name the control.
test_that("jjhistostats robust-unavailable and colour notices have the right severity and scope", {
  skip_if_not(exists("jjhistostatsClass"))
  d <- data.frame(x = c(1, 2, 3, 4, 5))
  a <- lowd_run("jjhistostats", d, dep = "x", typestatistics = "robust", enableOneSampleTest = TRUE,
                resultssubtitle = TRUE, trimlevel = 0.4)
  txt <- lowd_notices(a)
  hit <- grepl("robust bootstrap-t test cannot be computed", txt, fixed = TRUE)
  expect_true(any(hit))
  expect_true(all(lowd_notice_types(a)[hit] == jmvcore::NoticeType$STRONG_WARNING))

  set.seed(16)
  d2 <- data.frame(x = stats::rnorm(40))
  off <- lowd_run("jjhistostats", d2, dep = "x", centralityline = FALSE, centralitylinecolor = "bluuue")
  expect_false(any(grepl("bluuue", lowd_notices(off), fixed = TRUE)))
  on <- lowd_run("jjhistostats", d2, dep = "x", centralityline = TRUE, centralitylinecolor = "bluuue")
  expect_true(any(grepl("'bluuue' entered for Centrality line color", lowd_notices(on), fixed = TRUE)))
})
