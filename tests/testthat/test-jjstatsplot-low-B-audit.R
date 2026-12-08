# Module audit 2026-12-07 [LOW] follow-ups, group B: jjridges, advancedraincloud, hullplot, raincloud,
# lollipop. One test_that() per finding class.

lowB_run <- function(name, data, ...) {
  a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  a
}
lowB_notices <- function(a) {
  vapply(Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), a$results$items),
         function(n) as.character(n$content), "")
}
lowB_cell <- function(table, col, row = 1L) {
  if (is.character(row)) table$getCell(col, rowKey = row)$value else table$getCell(col, rowNo = row)$value
}

# C4: a missing cell is "" (blank). Logical NA (jjridges Bayesian p, advancedraincloud Wilcoxon df) and a
# NULL cell (hullplot n = 1 SD) rendered "."; jjridges and raincloud left an n = 1 SD blank with no note.
test_that("missing cells are blank and a blank n = 1 SD is footnoted", {
  skip_if_not(exists("jjridgesClass") && exists("hullplotClass") && exists("advancedraincloudClass"))
  set.seed(1)
  d <- data.frame(x = c(stats::rnorm(20), stats::rnorm(20, 1), 5),
                  g = factor(c(rep(c("A", "B"), each = 20), "C")))
  r <- lowB_run("jjridges", d, x_var = "x", y_var = "g", show_stats = TRUE, test_type = "bayes")
  expect_identical(lowB_cell(r$results$tests, "p_value"), "")
  expect_identical(lowB_cell(r$results$statistics, "sd", 3L), "")
  expect_match(r$results$statistics$notes[["n1_sd"]]$note, "n = 1", fixed = TRUE)

  h <- lowB_run("hullplot", data.frame(x = c(1:9, 20), y = c(2:10, 4), g = factor(c(rep("A", 9), "solo"))),
                x_var = "x", y_var = "y", group_var = "g", show_statistics = TRUE)
  expect_identical(lowB_cell(h$results$statistics, "x_sd", "solo"), "")
  expect_identical(lowB_cell(h$results$statistics, "y_sd", "solo"), "")

  set.seed(2)
  ad <- data.frame(y = c(stats::rlnorm(10), stats::rlnorm(10, 1)), g = factor(rep(c("A", "B"), each = 10)),
                   id = paste0("s", 1:20))
  a <- lowB_run("advancedraincloud", ad, y_var = "y", x_var = "g", show_comparisons = TRUE,
                show_missing_info = TRUE, id_var = "id")
  expect_identical(lowB_cell(a$results$comparisonTable, "df"), "")
  # The ID row is filled (it was left at "." because only required variables were counted).
  expect_identical(lowB_cell(a$results$missingDataTable, "n", "id"), 0L)
  expect_match(a$results$missingDataTable$notes[["unused"]]$note, "excluded no rows", fixed = TRUE)

  rc <- lowB_run("raincloud", data.frame(y = c(stats::rnorm(10), 3), g = factor(c(rep("A", 10), "B"))),
                 dep_var = "y", group_var = "g", show_statistics = TRUE)
  expect_match(rc$results$statistics$notes[["definitions"]]$note, "requires n ≥ 2", fixed = TRUE)
})

# C3: the client parses cells and (super)titles as HTML, so a user level such as "<LOD" rendered blank.
test_that("user level and variable names in cells and titles cannot open an HTML tag", {
  skip_if_not(exists("hullplotClass") && exists("advancedraincloudClass") && exists("jjridgesClass"))
  d <- data.frame(x = c(1:9, 20, 3, 4), y = c(2:10, 4, 5, 6), g = factor(c(rep("<LOD", 9), rep("hi", 3))))
  names(d)[1] <- "<X"
  h <- lowB_run("hullplot", d, x_var = "<X", y_var = "y", group_var = "g", show_statistics = TRUE)
  expect_false(any(grepl("<L", h$results$statistics$asDF$group, fixed = TRUE)))
  expect_identical(h$results$statistics$getColumn("x_mean")$superTitle, "< X")

  set.seed(3)
  ad <- data.frame(y = c(stats::rlnorm(10), stats::rlnorm(10, 1)), g = factor(rep(c("<LOD", "B"), each = 10)))
  a <- lowB_run("advancedraincloud", ad, y_var = "y", x_var = "g", show_statistics = TRUE, show_effect_size = TRUE)
  expect_false(any(grepl("<L", a$results$summaryTable$asDF$group, fixed = TRUE)))
  expect_false(any(grepl("<L", a$results$effectSizeTable$asDF$comparison, fixed = TRUE)))

  set.seed(4)
  rd <- data.frame(x = stats::rnorm(30), g = factor(rep(c("<LOD", "B", "C"), 10)))
  r <- lowB_run("jjridges", rd, x_var = "x", y_var = "g", show_stats = TRUE)
  expect_false(any(grepl("<L", r$results$statistics$asDF$group, fixed = TRUE)))
  expect_false(any(grepl("<L", r$results$tests$asDF$comparison, fixed = TRUE)))
  # "<5" cannot open a tag and is left alone
  expect_identical(.safeCellText("<5"), "<5")
})

# C7: notices that contradicted the output (jjridges completion after a failed tests step, bandwidth
# fallback naming nrd0 while using nrd, a quantile warning with quantile lines off; advancedraincloud
# log-scale MCID note beside "MCID band not drawn"; lollipop "these two means differ" when they agree).
test_that("notices do not contradict the output they describe", {
  skip_if_not(exists("jjridgesClass") && exists("advancedraincloudClass") && exists("lollipopClass"))
  set.seed(5)
  d <- data.frame(x = c(stats::rnorm(20), stats::rnorm(20, 1)), g = factor(rep(c("A", "B"), each = 20)))

  f <- jjridgesClass$new(options = jjridgesOptions$new(x_var = "x", y_var = "g", show_stats = TRUE), data = d)
  pe <- f$.__enclos_env__$private
  unlockBinding(".generateTests", pe)
  pe$.generateTests <- function(...) stop("boom")
  suppressWarnings(suppressMessages({ f$init(); f$run() }))
  txt <- lowB_notices(f)
  expect_true(any(grepl("boom", txt, fixed = TRUE)))
  expect_false(any(grepl("Statistical tests: ", txt, fixed = TRUE)))
  expect_true(any(grepl("Statistical tests were not computed", txt, fixed = TRUE)))

  off <- lowB_run("jjridges", d, x_var = "x", y_var = "g", add_quantiles = FALSE, quantiles = "abc")
  expect_false(any(grepl("Non-numeric values detected in quantiles", lowB_notices(off), fixed = TRUE)))
  on <- lowB_run("jjridges", d, x_var = "x", y_var = "g", add_quantiles = TRUE, quantiles = "abc")
  expect_true(any(grepl("Non-numeric values detected in quantiles", lowB_notices(on), fixed = TRUE)))

  # bw.SJ() errors on this sample ("sample is too sparse to find TD"); the fallback is nrd0, as named.
  sj <- data.frame(x = c(rep(0, 30), 1, 2, stats::rnorm(32)), g = factor(rep(c("A", "B"), each = 32)))
  expect_error(stats::bw.SJ(sj$x[1:32]))
  b <- lowB_run("jjridges", sj, x_var = "x", y_var = "g", bandwidth = "SJ")
  expect_true(any(grepl("failed or yielded a non-positive bandwidth", lowB_notices(b), fixed = TRUE)))
  bw <- b$.__enclos_env__$private$.calculateBandwidth(b$.__enclos_env__$private$.prepareData(emit_notices = FALSE),
                                                      emit_notice = FALSE)
  expect_equal(bw, mean(c(stats::bw.nrd0(sj$x[1:32]), stats::bw.SJ(sj$x[33:64]))))

  set.seed(6)
  ad <- data.frame(y = c(stats::rlnorm(10), stats::rlnorm(10, 1)), g = factor(rep(c("A", "B"), each = 10)))
  m <- lowB_run("advancedraincloud", ad, y_var = "y", x_var = "g", show_mcid = TRUE, mcid_value = 0,
                log_transform = TRUE)
  mt <- lowB_notices(m)
  expect_true(any(grepl("MCID value is 0", mt, fixed = TRUE)))
  expect_false(any(grepl("geometric mean", mt, fixed = TRUE)))

  # Unbalanced (12 vs 2) but every value equal: the two means agree, so the notice must not say they differ.
  lp <- data.frame(v = rep(10, 14), grp = factor(c(rep("A", 12), rep("B", 2))))
  l <- lowB_run("lollipop", lp, dep = "v", group = "grp", aggregation = "mean", showMean = TRUE)
  lt <- lowB_notices(l)
  expect_true(any(grepl("agree to within 5%", lt, fixed = TRUE)))
  expect_false(any(grepl("these two means differ", lt, fixed = TRUE)))
})

# Labels: user variable names (not internal "facet="), option codes shown as words, UI labels quoted as
# the UI shows them, "to" in ranges, the advancedraincloud threshold-0 responder note.
test_that("labels name what the user sees", {
  skip_if_not(exists("jjridgesClass") && exists("lollipopClass") && exists("advancedraincloudClass"))
  set.seed(7)
  d <- data.frame(x = stats::rnorm(40), g = factor(rep(c("A", "B"), 20)), Sex = factor(rep(c("F", "F", "M", "M"), 10)))
  r <- lowB_run("jjridges", d, x_var = "x", y_var = "g", show_stats = TRUE, facet_var = "Sex")
  cmp <- r$results$tests$asDF$comparison
  expect_true(all(grepl("Sex=", cmp, fixed = TRUE)))
  expect_false(any(grepl("facet=", cmp, fixed = TRUE)))
  r2 <- lowB_run("jjridges", d, x_var = "x", y_var = "g", show_stats = FALSE, showAssumptions = TRUE)
  expect_false(grepl("Show Statistics", r2$results$assumptionsPanel$content, fixed = TRUE))

  lp <- data.frame(v = c(-5, -4, -3, -1, -2, -6), grp = factor(rep(c("A", "B", "C"), 2)))
  l <- lowB_run("lollipop", lp, dep = "v", group = "grp", aggregation = "median")
  expect_match(l$results$summary$notes[["aggregation"]]$note, "per-group medians", fixed = TRUE)
  expect_match(lowB_cell(l$results$summary, "details", "range"), " to ", fixed = TRUE)
  expect_identical(l$results$todo$title, "Clinical Summary")

  pre <- data.frame(id = rep(paste0("s", 1:8), 2), t = factor(rep(c("Pre", "Post"), each = 8), levels = c("Pre", "Post")),
                    y = c(10, 10, 10, 10, 12, 12, 12, 12, 10, 11, 9, 10, 12, 13, 11, 12))
  a <- lowB_run("advancedraincloud", pre, y_var = "y", x_var = "t", id_var = "id", show_change_scores = TRUE,
                baseline_group = "Pre", responder_threshold = 0)
  note <- a$results$responseTable$notes[["direction"]]$note
  expect_match(note, "unchanged values count as responders", fixed = TRUE)
  expect_false(grepl("at least 0%", note, fixed = TRUE))
})

# Option wiring: jjridges seed drives the point jitter, so it must clear the plot and be enabled with
# data points; lollipop table clearWith omits display toggles; the plot title matches its default.
test_that("seed and title wiring match what the options drive", {
  root <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(root))
  ry <- yaml::read_yaml(file.path(root, "jjridges.r.yaml"))
  plot <- Filter(function(it) identical(it$name, "plot"), ry$items)[[1]]
  expect_true("seed" %in% plot$clearWith)
  uy <- paste(readLines(file.path(root, "jjridges.u.yaml"), warn = FALSE), collapse = "\n")
  expect_match(uy, "enable: (add_points || (show_stats && effsize_type:cliff_delta))", fixed = TRUE)

  ly <- yaml::read_yaml(file.path(root, "lollipop.r.yaml"))
  summ <- Filter(function(it) identical(it$name, "summary"), ly$items)[[1]]
  expect_false(any(c("useHighlight", "highlight", "conditionalColor", "colorThreshold") %in% summ$clearWith))
  lplot <- Filter(function(it) identical(it$name, "plot"), ly$items)[[1]]
  expect_identical(lplot$title, "`Lollipop Chart: {dep} by {group}`")
})

# raincloud: a level that contains its own placeholder ("{groups}") made jmvcore::format() loop forever.
test_that("raincloud level names cannot hang the formatter", {
  skip_if_not(exists("raincloudClass"))
  d <- data.frame(y = c(stats::rnorm(10), 3), g = factor(c(rep("A", 10), "{groups}")))
  setTimeLimit(elapsed = 60, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  rc <- lowB_run("raincloud", d, dep_var = "y", group_var = "g", comparison_test = TRUE)
  expect_true(any(grepl("(groups)", lowB_notices(rc), fixed = TRUE)))
})
