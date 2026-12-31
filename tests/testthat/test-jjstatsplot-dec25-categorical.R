# Exercise the exported analyses and native result lifecycle in either package.
.dec25_cat_ns <- function() {
  d <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(d)) read.dcf(d, fields = "Package")[[1L]] else
    testthat::testing_package()
  asNamespace(package)
}

.dec25_cat_notice <- function(results) {
  items <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), results$items)
  paste(vapply(items, function(x) x$content, ""), collapse = "\n")
}

.dec25_cat_plot <- function(image) {
  out <- tempfile(fileext = ".png")
  previous <- ggplot2::last_plot()
  on.exit({
    unlink(out)
    ggplot2::set_last_plot(previous)
  })
  ggplot2::set_last_plot(NULL)
  image$saveAs(out)
  expect_gt(file.info(out)$size, 1000)
  ggplot2::last_plot()
}

test_that("unrelated large distances cannot create or erase a shortest-path tie", {
  for (mode in c("distance", "strength")) {
    for (direct in c(1.9995, 2, 2.0005)) {
      d <- data.frame(src = c("A", "B", "A"), dst = c("B", "C", "C"), w = c(1, 1, direct))
      extra <- data.frame(src = c("D", "F", "H", "J"), dst = c("E", "G", "I", "K"), w = 1e7)
      # A to C is the only pair whose shortest paths could use B.
      expected <- if (direct < 2) 0 else if (direct == 2) 0.5 else 1
      for (input in list(d, rbind(d, extra))) {
        if (mode == "strength") input$w <- 1 / input$w
        r <- jjarcdiagram(input, source = "src", target = "dst", weight = "w",
                          weightMode = mode, showStats = TRUE)
        cell <- function(col) r$networkStats$getCell(rowKey = "betweenness", col = col)$value
        expect_equal(cell("value"), expected)
        expect_match(cell("details"), if (expected > 0) "^B$" else "^none")
      }
    }
  }
})

test_that("rejected frequency edits keep the prior HTML and recover on the same analysis", {
  d <- expand.grid(k = 0:10, j = 1:3)
  d <- transform(d, g = LETTERS[j], h = ifelse(k %% 2 == 1, "D", "E"),
                 n = 1 + (k + j) %% 3, bad = -1.5)
  expect_equal(sum(d$n), 66)
  for (name in c("jjbarstats", "jwaffle")) {
    bar <- name == "jjbarstats"
    args <- if (bar) list(dep = "h", group = "g", showSummary = TRUE,
                          showInterpretation = TRUE, showexplanations = TRUE) else
      list(groups = "g", showSummaries = TRUE, showExplanations = TRUE)
    outputs <- if (bar) c("summary", "interpretation", "report", "assumptions", "todo") else
      c("analysisSummary", "methodExplanation", "todo")
    new_analysis <- function(counts) {
      ns <- .dec25_cat_ns()
      opt <- do.call(get(paste0(name, "Options"), ns)$new, c(args, list(counts = counts)))
      get(paste0(name, "Class"), ns)$new(options = opt, data = d, datasetId = "cat25",
                                        analysisId = 1L)
    }
    contents <- function(a) vapply(outputs, function(id) {
      trimws(gsub("<[^>]*>", "", paste(a$results[[id]]$content, collapse = "")))
    }, "")
    a <- new_analysis("n")
    change <- function(to) {
      item <- a$options$option("counts")
      item$value <- to
      assign("counts", to, a$options$.__enclos_env__$private$.env)
      a$.__enclos_env__$private$.data <- d
      a$optionsChangedHandler("counts")
      a$run()
    }
    a$run()
    before <- contents(a)
    expect_match(before[1], "66")
    expect_error(change("bad"))
    expect_identical(contents(a), before)
    fresh <- new_analysis("bad")
    expect_error(fresh$run())
    change("n")
    expect_match(contents(a)[1], "66")
  }
})

test_that("the only displayed p-values test composition when the omnibus subtitle is off", {
  d <- expand.grid(y = c("N", "Y"), g = c("A", "B"))
  d$n <- c(90, 10, 90, 10)
  expect_equal(stats::chisq.test(matrix(d$n, 2), correct = FALSE)$p.value, 1)
  expected <- stats::pchisq(64, df = 1, lower.tail = FALSE)
  for (f in list(jjbarstats, jjpiestats)) {
    a <- f(d, dep = "y", group = "g", counts = "n", proportiontest = TRUE,
           resultssubtitle = FALSE, showInterpretation = TRUE, showSummary = TRUE)
    p <- .dec25_cat_plot(if (identical(f, jjbarstats)) a$plot else a$plot2)
    expect_equal(ggstatsplot::extract_stats(p)$one_sample_data$p.value / expected, c(1, 1))
    expect_match(a$summary$content, "Within-group goodness-of-fit", fixed = TRUE)
    expect_false(grepl("no test shown", a$summary$content, fixed = TRUE))
    expect_match(a$interpretation$content, "expected proportions", fixed = TRUE)
    expect_match(a$interpretation$content, "No between-group test", fixed = TRUE)
    expect_false(grepl("Significant association|no group difference", a$interpretation$content))
  }
})

test_that("blank split labels keep distinct bars and their original group totals", {
  d <- expand.grid(y = c("N", "Y"), g = c("A", "B"), site = c("", "East"))
  d$n <- c(90, 10, 90, 10, 45, 5, 45, 5)
  a <- jjbarstats(d, dep = "y", group = "g", counts = "n", grvar = "site",
                  resultssubtitle = TRUE, proportiontest = TRUE)
  panels <- .dec25_cat_plot(a$plot2)
  labels <- vapply(1:2, function(i) panels[[i]]$labels$title, "")
  expect_setequal(labels, c("(Blank)", "East"))
  n <- vapply(1:2, function(i) {
    sum(ggstatsplot::extract_stats(panels[[i]])$one_sample_data$counts)
  }, numeric(1))
  expect_equal(n[match(c("(Blank)", "East"), labels)], c(200, 100))
})

test_that("concordant pies report agreement and paired-only ratios are inactive", {
  d <- expand.grid(y = c("N", "Y"), g = c("N", "Y"))
  d$n <- c(100, 0, 0, 100)
  run <- function(d) jjpiestats(d, dep = "y", group = "g", counts = "n", paired = TRUE,
                                resultssubtitle = TRUE, proportiontest = FALSE, ratio = "95,5",
                                showReport = TRUE, showInterpretation = TRUE, showSummary = TRUE)
  a <- run(d)
  expect_match(a$report$content, "no discordant pairs", fixed = TRUE)
  expect_match(a$summary$content, "no discordant pairs", fixed = TRUE)
  expect_false(grepl("using McNemar|Enter the test statistic", a$report$content))
  d$n <- c(90, 10, 5, 95)
  b <- run(d)
  expect_match(b$report$content, "using McNemar", fixed = TRUE)
  expect_match(.dec25_cat_notice(b), "Expected proportions not used", fixed = TRUE)
  expect_false(grepl("Matched to the categories", .dec25_cat_notice(b), fixed = TRUE))
})

test_that("sparse stratified test copy retains the chosen method and caveat", {
  d <- expand.grid(x = c("A", "B"), y = c("N", "Y"), s = c("East", "West"))
  d$n <- rep(c(2, 0, 0, 2), 2)
  r <- jjsegmentedtotalbar(d, x_var = "x", fill_var = "y", y_var = "n", facet_var = "s",
                           y_is_count = TRUE, show_statistical_tests = TRUE,
                           fisher_exact = TRUE, showSummary = TRUE)
  table <- r$statistical_tests$asDF
  expect_equal(table$p_value, c(stats::pchisq(6, 1, lower.tail = FALSE),
                                  rep(c(stats::pchisq(4, 1, lower.tail = FALSE), 1 / 3), 2)))
  expect_equal(stats::mantelhaen.test(array(d$n, c(2, 2, 2)), exact = TRUE)$p.value, 2 / 36)
  expect_false(any(grepl("significant", table$interpretation[c(1, 2, 4)], ignore.case = TRUE)))
  expect_true(all(grepl("unreliable", table$interpretation[c(1, 2, 4)], fixed = TRUE)))
  text <- r$clinical_summary$content
  expect_match(text, "Cochran-Mantel-Haenszel", fixed = TRUE)
  expect_match(text, "p = 0.014", fixed = TRUE)
  expect_match(text, "8 of 8", fixed = TRUE)
  expect_match(text, "unreliable", fixed = TRUE)
  expect_false(grepl("indicated an association", text))
  d <- d[1:4, ]
  single <- jjsegmentedtotalbar(d, x_var = "x", fill_var = "y", y_var = "n",
                               y_is_count = TRUE, show_statistical_tests = TRUE, showSummary = TRUE)
  expect_match(single$clinical_summary$content, "unreliable", fixed = TRUE)
  expect_false(grepl("indicated an association", single$clinical_summary$content))
})

test_that("a nonempty minority prevents a claim of complete coverage", {
  d <- expand.grid(x = c("A", "B"), y = c("N", "Y"))
  d$n <- c(1, 100, 20000, 100)
  r <- jjsegmentedtotalbar(d, x_var = "x", fill_var = "y", y_var = "n",
                           y_is_count = TRUE, showInterpretation = TRUE, showSummary = TRUE)
  for (item in list(r$clinical_summary, r$interpretation)) {
    expect_match(item$content, "99.995", fixed = TRUE)
    expect_false(grepl("100[.]?0*%", item$content))
  }
  expect_equal(sort(r$composition_table$asDF$count), sort(d$n))
})

test_that("normalizing weights changes the total but leaves row count and proportions intact", {
  d <- data.frame(g = rep(c("A", "B"), each = 500), w = rep(c(.0004, .0016), each = 500))
  for (scale in c(1, 100)) {
    r <- jwaffle(transform(d, w = w * scale), groups = "g", counts = "w", showSummaries = TRUE)
    expect_match(r$analysisSummary$content, "1,000 rows", fixed = TRUE)
    expect_match(r$analysisSummary$content, paste(scale, "weighted units"), fixed = TRUE)
    expect_match(r$analysisSummary$content, "20.0%", fixed = TRUE)
    expect_false(grepl("Small Sample|weighted cases", .dec25_cat_notice(r)))
    expect_match(.dec25_cat_notice(r), "sample size", fixed = TRUE)
  }
})

test_that("lollipop thresholds, ties and labels distinguish consecutive large counts", {
  d <- data.frame(g = c("A", "B", "C"), y = 1e8 + 0:2)
  a <- lollipop(d, dep = "y", group = "g", highlight = NULL, showValues = TRUE,
                conditionalColor = TRUE, colorThreshold = 1e8)
  p <- .dec25_cat_plot(a$plot)
  expect_identical(as.character(p$data$color_category),
                   c("below_threshold", "above_threshold", "above_threshold"))
  expect_identical(as.numeric(ggplot2::ggplot_build(p)$data[[3]]$label), d$y)
  tab <- a$summary$asDF
  expect_identical(tab$details[tab$statistic == "Highest Value Group"], "C")
  expect_identical(tab$details[tab$statistic == "Lowest Value Group"], "A")
  expect_match(a$todo$content, "100000000 to 100000002", fixed = TRUE)
})

test_that("ordinary frequencies and a fractional sum retain their interpretation", {
  d <- data.frame(g = factor(c("A", "B", "C")), w = c(10, 7, 4))
  r <- jwaffle(d, groups = "g", counts = "w")
  expect_match(.dec25_cat_notice(r), "If the weights are case frequencies", fixed = TRUE)
  expect_match(.dec25_cat_notice(r), "n=21 weighted cases", fixed = TRUE)

  d <- data.frame(g = factor(c("A", "A", "B")), y = c(.1, .2, .3))
  r <- lollipop(d, dep = "y", group = "g", highlight = NULL, aggregation = "sum",
                conditionalColor = TRUE, colorThreshold = .3)
  p <- .dec25_cat_plot(r$plot)
  expect_true(all(p$data$color_category == "below_threshold"))
  tab <- r$summary$asDF
  expect_identical(tab$details[tab$statistic == "Highest Value Group"], "A, B")
})

test_that("the pie summary distinguishes the three displayed null hypotheses", {
  d <- expand.grid(y = c("N", "Y"), g = c("A", "B"))
  d$n <- c(90, 10, 90, 10)
  r <- jjpiestats(d, dep = "y", group = "g", counts = "n", resultssubtitle = TRUE,
                  proportiontest = TRUE, showSummary = TRUE, showInterpretation = TRUE)
  expect_match(r$summary$content, "test of independence", fixed = TRUE)
  expect_match(r$summary$content, "overall pie chart", fixed = TRUE)
  expect_match(r$summary$content, "Within-group goodness-of-fit", fixed = TRUE)
  expect_match(r$interpretation$content, "expected proportions", fixed = TRUE)
})
