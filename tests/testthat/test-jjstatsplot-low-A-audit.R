# Module audit 2026-12-07 [LOW] follow-ups for statsplot2, jjpiestats and jjbarstats (group A).
# One test_that per finding class.

lowA_run <- function(name, data, ...) {
  a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  a
}
lowA_notices <- function(a) {
  vapply(Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), a$results$items),
         function(n) as.character(n$content), "")
}
lowA_html <- function(item) paste(as.character(item$content), collapse = "")

# Sparse 2x2: expected counts below 5, no zero cell, so Fisher's OR is shown.
lowA_sparse <- function() data.frame(
  y = factor(c(rep("Pos", 6), rep("Neg", 1), rep("Pos", 2), rep("Neg", 5)), levels = c("Pos", "Neg")),
  g = factor(c(rep("A", 7), rep("B", 7)), levels = c("A", "B")))
lowA_direction <- "the odds of 'Pos' (rather than 'Neg') in 'A' relative to 'B'"

# C6: the Fisher OR is the conditional MLE, and "> 1 positive association" had no direction.
test_that("the Fisher odds ratio is named as the conditional MLE with the levels it compares", {
  skip_if_not(exists("jjbarstatsClass") && exists("jjpiestatsClass") && exists("statsplot2Class"))
  skip_if_not_installed("ggstatsplot")
  d <- lowA_sparse()

  bar <- lowA_run("jjbarstats", d, dep = "y", group = "g", showInterpretation = TRUE)
  txt <- lowA_html(bar$results$interpretation)
  expect_match(txt, "conditional maximum-likelihood", fixed = TRUE)
  expect_match(txt, lowA_direction, fixed = TRUE)
  expect_false(grepl("positive association", txt, fixed = TRUE))
  # no Fisher subtitle on an adequate table -> no OR line at all
  big <- d[rep(seq_len(nrow(d)), 4), ]
  bar2 <- lowA_run("jjbarstats", big, dep = "y", group = "g", showInterpretation = TRUE)
  expect_false(grepl("Odds ratio", lowA_html(bar2$results$interpretation), fixed = TRUE))

  pie <- lowA_run("jjpiestats", d, dep = "y", group = "g", resultssubtitle = TRUE,
                  typestatistics = "nonparametric", showInterpretation = TRUE)
  txt <- lowA_html(pie$results$interpretation)
  expect_match(txt, "conditional maximum-likelihood", fixed = TRUE)
  expect_match(txt, lowA_direction, fixed = TRUE)

  sp <- lowA_run("statsplot2", d, dep = "y", group = "g", showSummary = TRUE, showExplanations = TRUE)
  expect_match(lowA_html(sp$results$ExplanationMessage), lowA_direction, fixed = TRUE)
  expect_match(lowA_html(sp$results$summary), lowA_direction, fixed = TRUE)
})

# jjpiestats: the Interpretation sent the reader to an Assumptions p-value that is not printed when the
# subtitle already carries Fisher; the About panel still promised sensitivity and specificity.
test_that("jjpiestats Interpretation and About agree with the rest of the output", {
  skip_if_not(exists("jjpiestatsClass"))
  skip_if_not_installed("ggstatsplot")
  d <- lowA_sparse()
  for (type in c("parametric", "nonparametric")) {
    a <- lowA_run("jjpiestats", d, dep = "y", group = "g", resultssubtitle = TRUE,
                  typestatistics = type, showInterpretation = TRUE)
    txt <- lowA_html(a$results$interpretation)
    expect_false(grepl("reported in the Assumptions panel", txt, fixed = TRUE))
    expect_false(grepl("5.2, p = 0.023", txt, fixed = TRUE))
    expect_match(txt, "Fisher", fixed = TRUE)
  }
  ab <- lowA_run("jjpiestats", d, dep = "y", group = "g", showAbout = TRUE, clinicalpreset = "diagnostic")
  txt <- lowA_html(ab$results$about)
  expect_false(grepl("represent sensitivity", txt, fixed = TRUE))
  expect_match(txt, "does not compute sensitivity", fixed = TRUE)
  # no trailing space before </p> when the Bayes sentence has no group sentence after it
  by <- lowA_run("jjpiestats", d, dep = "y", typestatistics = "bayes", showInterpretation = TRUE)
  expect_false(grepl("no difference. </p>", lowA_html(by$results$interpretation), fixed = TRUE))
  # A sparse 3x2 table shows the exact fallback in Assumptions with an enabled subtitle.
  d3 <- rbind(d, data.frame(y = "Borderline", g = c("A", "B")))
  a4 <- lowA_run("jjpiestats", d3, dep = "y", group = "g", digits = 4,
                 showAssumptions = TRUE, resultssubtitle = TRUE)
  expect_match(lowA_html(a4$results$assumptions), "p = 0\\.[0-9]{4}</b>")
})

# jjbarstats: Credible level under Bayes; label code; empty error handler; balloon clearWith; C2 blanks.
test_that("jjbarstats labels, notices and panel resets", {
  skip_if_not(exists("jjbarstatsClass"))
  skip_if_not_installed("ggstatsplot")
  d <- lowA_sparse()
  b <- lowA_run("jjbarstats", d, dep = "y", group = "g", typestatistics = "bayes", showSummary = TRUE)
  expect_match(lowA_html(b$results$summary), "Credible Level:", fixed = TRUE)
  expect_false(grepl("Confidence Level:", lowA_html(b$results$summary), fixed = TRUE))

  l <- lowA_run("jjbarstats", d, dep = "y", group = "g", label = "counts")
  expect_match(lowA_html(l$results$todo), "Label display: Counts", fixed = TRUE)

  w <- lowA_run("jjbarstats", d, dep = "y", showSummary = TRUE, showInterpretation = TRUE)
  expect_identical(lowA_html(w$results$summary), "<div></div>")
  expect_identical(lowA_html(w$results$interpretation), "<div></div>")

  run_src <- paste(deparse(get("jjbarstatsClass")$private_methods$.run), collapse = "\n")
  expect_match(run_src, "Rare-category check not run", fixed = TRUE)

  ryaml <- test_path("..", "..", "jamovi", "jjbarstats.r.yaml")
  skip_if_not(file.exists(ryaml))
  items <- yaml::read_yaml(ryaml)$items
  balloon <- Filter(function(it) identical(it$name, "balloonPlot"), items)[[1]]
  expect_true("typestatistics" %in% balloon$clearWith)
})

# statsplot2 wording: plot-type label, "Many groups" for a bar chart, failed-test fallback subtitle,
# Fisher decided per Split By panel, subject units after the long-to-wide reshape.
test_that("statsplot2 describes what each panel actually ran", {
  skip_if_not(exists("statsplot2Class"))
  skip_if_not_installed("ggstatsplot")
  d <- lowA_sparse()
  a <- lowA_run("statsplot2", d, dep = "y", group = "g")
  txt <- paste(lowA_notices(a), collapse = "\n")
  expect_match(txt, "Plot type: bar chart", fixed = TRUE)
  expect_false(grepl("independent_factor_factor", txt, fixed = TRUE))

  set.seed(7)
  many <- data.frame(y = factor(sample(c("a", "b"), 60, TRUE)), g = factor(rep(sprintf("G%02d", 1:25), length.out = 60)))
  m <- lowA_run("statsplot2", many, dep = "y", group = "g")
  mt <- paste(lowA_notices(m), collapse = "\n")
  expect_match(mt, "has 25 levels", fixed = TRUE)
  expect_false(grepl("pairwise tests", mt, fixed = TRUE))

  priv <- a$.__enclos_env__$private
  info <- list(dep_type = "factor", group_type = "factor", plot_type = "independent_factor_factor")
  prep <- list(data = d, dep = "y", group = "g", grvar = NULL)
  expect_match(as.character(priv$.plotFallback(prep, info, failed = TRUE)$labels$subtitle), "could not be computed", fixed = TRUE)
  expect_match(as.character(priv$.plotFallback(prep, info)$labels$subtitle), "No statistical test is available", fixed = TRUE)

  # pooled table adequate; panel S1 is a sparse 2x2 (Fisher), panel S2 is not
  big <- d[rep(seq_len(nrow(d)), 4), ]
  sp <- rbind(cbind(d, s = "S1"), cbind(big, s = "S2"))
  sp$s <- factor(sp$s)
  s <- lowA_run("statsplot2", sp, dep = "y", group = "g", grvar = "s", showSummary = TRUE)
  st <- paste(lowA_notices(s), collapse = "\n")
  expect_match(st, "Fisher's exact test in split panel(s) 'S1'", fixed = TRUE)
  expect_match(st, "Panel(s) 'S1': the plot and the result sentence report Fisher", fixed = TRUE)

  # long-format repeated categorical data: 40 subjects x 3 timepoints (+ a row with no Subject ID)
  set.seed(11)
  lg <- data.frame(id = rep(1:40, each = 3), t = factor(rep(c("T1", "T2", "T3"), 40)),
                   r = factor(sample(c("CR", "PR", "PD"), 120, TRUE)))
  lg <- rbind(lg, data.frame(id = NA, t = factor("T1", levels = levels(lg$t)), r = factor("CR", levels = levels(lg$r))))
  rw <- lowA_run("statsplot2", lg, dep = "r", group = "t", subjectID = "id", direction = "repeated")
  rt <- paste(lowA_notices(rw), collapse = "\n")
  expect_match(rt, "Subjects used: 40 of 40", fixed = TRUE)
  expect_false(grepl("of 121 (", rt, fixed = TRUE))
})
