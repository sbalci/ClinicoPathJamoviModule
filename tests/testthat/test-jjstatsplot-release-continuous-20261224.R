# Use the package being checked in either the umbrella or the distributed sibling.
continuous_release <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  if (length(package) != 1L || is.na(package) || !nzchar(package))
    stop("Cannot determine the package under test", call. = FALSE)
  get(name, envir = asNamespace(package), inherits = FALSE)
}

continuous_groups <- function() {
  x <- c(10, 12, 13, 20, 21, 23, 24, 28)
  data.frame(
    g = factor(rep(c("Z", "A", "D"), each = 8)),
    score = c(x, x + c(2, 1, 4, 1, 9, 2, 1, 2), x + c(5, 7, 9, 1, 3, 1, 2, 7))
  )
}

test_that("histogram JZS results are invariant to a common shift of data and benchmark", {
  skip_if_not_installed("BayesFactor")
  histogram <- continuous_release("jjhistostats")
  x <- c(-2, -2, -1, 0, 1, 2, 2)
  rendered <- function(mu, side, caption) {
    r <- histogram(
      data = data.frame(score = x + mu), dep = "score", seed = 42L,
      typestatistics = if (caption) "parametric" else "bayes",
      alternative = side, enableOneSampleTest = TRUE, testValue = mu,
      resultssubtitle = TRUE, bfMessage = caption, bfprior = .707, digits = 4L
    )
    file <- tempfile(fileext = ".png")
    on.exit(unlink(file))
    r$plot$saveAs(file)
    p <- ggplot2::last_plot()
    expect_equal(p$data$score, x + mu)
    expr <- if (caption) p$labels$caption else p$labels$subtitle
    if (is.expression(expr)) expr <- expr[[1]]
    if (identical(expr[[1]], as.name("atop"))) expr <- expr[[2]]
    if (side != "two.sided") expect_match(tail(as.list(expr), 1)[[1]], paste0(" ", mu, "$"))
    c(bf = as.numeric(expr[[2]][[3]]), median = as.numeric(expr[[3]][[3]]),
      low = as.numeric(expr[[4]][[3]][[3]]), high = as.numeric(expr[[5]][[2]]))
  }

  # At zero sample mean the JZS likelihood ratio conditional on standardized
  # effect d is exp(-n*d^2/2). Symmetry gives the same BF for either direction.
  marginal <- 2 * stats::integrate(function(d) {
    exp(-length(x) * d^2 / 2) * stats::dcauchy(d, scale = .707)
  }, 0, Inf)$value
  for (side in c("greater", "less", "two.sided")) {
    for (caption in c(FALSE, TRUE)) {
      zero <- rendered(0, side, caption)
      shifted <- rendered(20, side, caption)
      expect_true(all(is.finite(zero)))
      expect_equal(unname(zero["bf"]), round(-log(marginal), 4))
      expect_equal(shifted, zero)
    }
  }
})

test_that("repeated continuous outcomes retain all observed visits before exclusions", {
  automatic <- continuous_release("statsplot2")
  d <- continuous_groups()
  d$id <- factor(rep(1:8, 3))
  d$site <- factor(rep(c("East", "West"), 12))
  fit <- function(data, excl = FALSE, split = NULL) {
    do.call(automatic, list(data = data, dep = "score", group = "g", grvar = split,
                            direction = "repeated", subjectID = "id", excl = excl,
                            showSummary = TRUE))
  }
  lost <- d
  lost$score[lost$g == "D"] <- NA_real_
  for (exclude in c(FALSE, TRUE)) {
    expect_error(fit(lost, exclude), "condition.*D")
    expect_error(fit(lost, exclude, "site"), "condition.*D")
  }
  lost$score[lost$g == "D"] <- Inf
  expect_error(fit(lost), "condition.*D")
  partial <- d
  partial$score[partial$g == "D" & partial$site == "East"] <- NA_real_
  expect_error(fit(partial, split = "site"), "condition.*D.*East")
  expect_error(fit(partial, TRUE, "site"), "condition.*D.*East")
  two <- d[d$g != "D", ]
  expected <- fit(droplevels(two), split = "site")$summary$content
  expect_match(expected, "East")
  levels(two$id) <- c(levels(two$id), "unused")
  expect_identical(fit(two, split = "site")$summary$content, expected)
  two$score[two$id == "1"] <- NA_real_
  reduced <- droplevels(two[two$id != "1", ])
  expect_identical(fit(two, split = "site")$summary$content,
                   fit(reduced, split = "site")$summary$content)
  two$site[2] <- "East"
  expect_error(fit(two, split = "site"), "one split panel")
})

test_that("Bayesian brackets describe log Bayes factors without p-value adjustments", {
  skip_if_not_installed("BayesFactor")
  between <- continuous_release("jjbetweenstats")
  r <- between(
    data = continuous_groups(), dep = "score", group = "g", typestatistics = "bayes",
    resultssubtitle = TRUE, showexplanations = TRUE, pairwisecomparisons = TRUE,
    pairwisedisplay = "everything", padjustmethod = "holm", conflevel = .975
  )
  for (output in c(r$summary$content, r$report$content)) {
    expect_false(grepl("holm adjustment", output, ignore.case = TRUE))
    expect_match(output, "pairwise[^<.]*Bayes factors", ignore.case = TRUE)
    expect_match(output, "97.5%", fixed = TRUE)
    expect_false(grepl("98%", output, fixed = TRUE))
  }
})

test_that("fractional confidence percentages survive in results, methods and plots", {
  between <- continuous_release("jjbetweenstats")
  horizontal <- continuous_release("jjdotplotstats")
  d <- continuous_groups()
  for (level in c(.975, .999)) {
    label <- paste0(100 * level, "%")
    r <- between(data = d, dep = "score", group = "g", resultssubtitle = TRUE,
                 showexplanations = TRUE, conflevel = level)
    expect_match(r$report$content, paste(label, "CI"), fixed = TRUE)
    expect_match(r$report$content, paste(label, "confidence intervals"), fixed = TRUE)
    expect_false(grepl(paste0(round(100 * level), "%"), r$report$content, fixed = TRUE))
    h <- horizontal(data = d, dep = "score", group = "g", typestatistics = "nonparametric",
                    resultssubtitle = TRUE, showexplanation = TRUE, conflevel = level)
    expect_match(paste(deparse(h$plot$state$subtitle), collapse = " "), label, fixed = TRUE)
    expect_match(h$explanation$content, paste(100 * level, "per cent"), fixed = TRUE)
  }
})

test_that("Kruskal-Wallis retains the test but never invents an interval on failure", {
  horizontal <- continuous_release("jjdotplotstats")
  d <- continuous_groups()
  # Each group has just one distinct value. Every stratified resample is identical.
  d$score <- as.numeric(d$g)
  h <- horizontal(data = d, dep = "score", group = "g", typestatistics = "nonparametric",
                  resultssubtitle = TRUE, showexplanation = TRUE)
  txt <- paste(deparse(h$plot$state$subtitle), collapse = " ")
  expect_match(txt, "interval unavailable")
  expect_match(h$explanation$content, "chi-squared = 23.00", fixed = TRUE)
  expect_match(h$explanation$content, "interval unavailable")
  expect_false(grepl("1.00 to 1.00", h$explanation$content, fixed = TRUE))
  notices <- Filter(function(i) inherits(i, "Notice") && isTRUE(i$visible), h$items)
  expect_true(any(vapply(notices, function(i) grepl("interval unavailable", i$content),
                         logical(1))))

  # Invalid seed forces an exception at the start of the bootstrap only.
  pr <- h$plot$analysis$.__enclos_env__$private
  bad <- pr$.kruskalBcaSubtitle(continuous_groups(), "g", "score",
                                list(digits = 3L, conflevel = .95), NA_integer_)
  expect_match(paste(deparse(bad), collapse = " "), "interval unavailable")
})

test_that("histogram interpretation clears on empty and disabled reruns and stays on invalid ones", {
  histogram <- continuous_release("jjhistostats")
  r <- histogram(data = continuous_groups(), dep = "score", showInterpretation = TRUE)
  analysis <- r$plot$analysis
  dep <- analysis$options$option("dep")
  show <- analysis$options$option("showInterpretation")
  original <- r$interpretation$content
  expect_match(original, "score", fixed = TRUE)
  expect_true(r$interpretation$visible)
  blank <- function() {
    expect_false(r$interpretation$visible)
    expect_identical(r$interpretation$content, "<div></div>")
  }
  notices <- function() vapply(r$items, function(i) inherits(i, "Notice") && isTRUE(i$visible), logical(1))
  shown <- notices()
  for (input in list(character(), "missing")) {
    dep$value <- input
    if (length(input)) {
      expect_error(analysis$run(), "not present")
      expect_false(r$todo$visible)
      expect_true(r$interpretation$visible)
      expect_identical(r$interpretation$content, original)
      expect_identical(notices(), shown)
    } else {
      analysis$run()
      expect_true(r$todo$visible)
      expect_match(r$todo$content, "Getting started")
      blank()
      expect_false(any(notices()))
    }
    dep$value <- "score"
    analysis$run()
    expect_true(r$interpretation$visible)
    expect_identical(r$interpretation$content, original)
  }
  show$value <- FALSE
  analysis$run()
  blank()
})

test_that("between-group reports stay as they were when validation rejects changed inputs", {
  between <- continuous_release("jjbetweenstats")
  r <- between(data = continuous_groups(), dep = "score", group = "g",
               showexplanations = TRUE, resultssubtitle = TRUE)
  analysis <- r$plot$analysis
  dep <- analysis$options$option("dep")
  original <- r$report$content
  expect_match(original, "score", fixed = TRUE)
  panels <- function() lapply(c("clinicalSummary", "mecGuidance", "diagnostics", "about", "summary",
    "assumptions", "interpretation", "report"), function(panel) r[[panel]]$content)
  before <- panels()
  dep$value <- "missing"
  expect_error(analysis$run(), "not found")
  expect_identical(panels(), before)
  dep$value <- "score"
  analysis$run()
  expect_identical(r$report$content, original)
})

test_that("between-group point jitter follows the saved seed across fresh instances", {
  between <- continuous_release("jjbetweenstats")
  withr::local_preserve_seed()
  previous <- ggplot2::last_plot()
  on.exit(ggplot2::set_last_plot(previous), add = TRUE)
  positions <- function(seed, ambient) {
    set.seed(ambient)
    r <- between(data = continuous_groups(), dep = "score", group = "g", seed = seed,
                 pairwisecomparisons = FALSE, bfmessage = FALSE)
    file <- tempfile(fileext = ".png")
    on.exit(unlink(file))
    r$plot$saveAs(file)
    p <- ggplot2::last_plot()
    i <- which(vapply(p$layers, function(layer) {
      inherits(layer$position, "PositionJitterdodge")
    }, logical(1)))
    as.numeric(ggplot2::ggplot_build(p)$data[[i]]$x)
  }

  original <- positions(125L, 10L)
  expect_length(original, 24L)
  expect_identical(positions(125L, 20L), original)
  expect_false(identical(positions(15L, 20L), original))
})
