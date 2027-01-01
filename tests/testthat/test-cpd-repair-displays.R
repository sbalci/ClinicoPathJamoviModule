# Regression cases from the Descriptives 1.2.0 release review.
.cpd_display_instance <- function(name, data, ...) {
  ns <- environment(agepyramid)
  class <- get(paste0(name, "Class"), envir = ns)
  options <- get(paste0(name, "Options"), envir = ns)
  class$new(data = data, options = options$new(...))
}

.cpd_display_notices <- function(results) {
  paste(unlist(lapply(results$items, function(item) {
    if (inherits(item, "Notice") && isTRUE(item$visible)) item$content
  })), collapse = " ")
}

test_that("age pyramid keeps both tables, images and text when it rejects a rerun", {
  d <- data.frame(age = 20:39, sex = factor(rep(c("F", "M"), 10)))
  a <- .cpd_display_instance(
    "agepyramid", d, age = "age", gender = "sex", female = "F", male = "M",
    showSummary = TRUE, showExplanations = TRUE, enableGGCharts = TRUE
  )
  a$run()
  r <- a$results
  reference <- r$pyramidTable$asDF
  expect_gt(nrow(reference), 0L)
  shown <- function() list(r$pyramidTable$asDF, r$dataInfo$asDF, r$pyramidTable$notes$pct$note, r$plot$state,
                           r$plotGGCharts$state, r$summary$content, r$explanations$content)
  before <- shown()
  breaks <- a$options$option("custom_breaks")
  for (failure in c("range", "empty", "missing")) {
    a$.__enclos_env__$private$.data <- switch(failure,
      range = d, empty = d[0, ], missing = transform(d, age = NA_real_)
    )
    if (failure == "range") breaks$value <- "150,160"
    expect_error(a$run())
    expect_identical(shown(), before, info = failure)   # jamovi greys them under the error
    a$.__enclos_env__$private$.data <- d
    breaks$value <- ""
    a$run()
    expect_equal(r$pyramidTable$asDF, reference)
  }
})

test_that("GG Alluvial uses an explicit frequency column exactly once", {
  base <- data.frame(
    a = factor(c("Low", "High", "High")), b = factor(c("I", "I", "II")), w = 1:3
  )
  run <- function(d, weight = "w") {
    do.call(alluvial, list(data = d, vars = c("a", "b"), engine = "ggalluvial",
                           weight = weight, showFlowTable = TRUE, condensationvar = "a"))
  }
  d <- base
  attr(d, "jmv-weights") <- as.numeric(d$w)
  attr(d, "jmv-weights-name") <- "w"
  single <- run(base)
  both <- run(d)
  expect_equal(single$flowTable$asDF$w, c(3, 2, 1))
  expect_equal(both$flowTable$asDF, single$flowTable$asDF)
  expect_equal(both$flowTable$asDF$wpct, c(3, 2, 1) / 6)
  expect_equal(sum(both$plot$state$data$w), 6)
  expect_equal(both$plot2$state$cond_data$value[2], 100)
  expect_match(.cpd_display_notices(both), "Weight Applied Once")
  expect_equal(sum(run(d, NULL)$flowTable$asDF$n), 6)
  for (conflict in c("name", "values")) {
    bad <- d
    if (conflict == "name")
      attr(bad, "jmv-weights-name") <- "another"
    else
      attr(bad, "jmv-weights") <- c(3, 2, 1)
    expect_error(run(bad), "Conflicting Weights")
  }
})

.cpd_display_tree <- function(d, ...) {
  vartree(data = d, vars = c("a", "b"), showInterpretation = TRUE,
          percvarLevel = NULL, pruneLevel1 = NULL, pruneLevel2 = NULL,
          followLevel1 = NULL, followLevel2 = NULL, ...)
}

test_that("weighted diagrams restart from the same source rows when options change", {
  d <- data.frame(
    a = factor(c("L", "H", "H")), b = factor(c("I", "I", "II")),
    w = 1:3, alternate = 3:1, unused = NA_real_
  )
  attr(d, "jmv-weights") <- d$w
  attr(d, "jmv-weights-name") <- "w"
  f <- .cpd_display_instance("alluvial", d, vars = c("a", "b"), engine = "ggalluvial",
                             condensationvar = "a", showFlowTable = TRUE)
  f$init()
  weight <- f$options$option("weight")
  weights <- function() vapply(f$results$flowTable$getColumn("w")$cells, function(cell) as.numeric(cell$value), 1)
  for (source in list(NULL, "w", "alternate", "w", NULL, NULL)) {
    weight$value <- source
    before <- list(f$results$plot$state, f$results$plot2$state, f$results$flowTable$asDF)
    if (identical(source, "alternate"))
      expect_error(f$run(), "Conflicting Weights")
    else
      f$run()
    expect_identical(f$data, d)
    if (is.null(source)) {
      expect_equal(sum(f$results$flowTable$asDF$n), 6)
      expect_equal(f$results$plot2$state$cond_data$value[2], 50)
      expect_match(.cpd_display_notices(f$results), "expands the dataset frequencies")
    } else if (source == "w") {
      expect_equal(sum(f$results$flowTable$asDF$n), 3)
      expect_equal(sum(weights()), 6)
      expect_equal(f$results$plot2$state$cond_data$value[2], 100)
    } else {
      expect_identical(list(f$results$plot$state, f$results$plot2$state, f$results$flowTable$asDF), before)
    }
  }
  tree <- .cpd_display_instance("vartree", d, vars = c("a", "b"), pattern = TRUE,
                                ptable = TRUE, excl = TRUE)
  tree$init()
  for (i in 1:2) {
    tree$run()
    expect_identical(tree$data, d)
    expect_equal(sort(tree$results$text2$asDF$n), 1:3)
  }
})

test_that("blank split labels remain distinct from missing and recorded categories", {
  d <- data.frame(a = factor(c("", "", "(Blank)", NA)), b = factor(c("A", "B", "B", "B")))
  plain <- .cpd_display_tree(d)
  expect_match(plain$text1$content, "Blank")
  table <- .cpd_display_tree(d, pattern = TRUE, ptable = TRUE)$text2$asDF
  expect_equal(sum(table$n), 4)
  expect_equal(length(unique(table$a)), 3L)
  expect_true(all(nzchar(table$a)))
})

test_that("tree reports separate observed combinations from visible combinations", {
  d <- data.frame(a = factor(c("X", "X", "X", "Y")), b = factor(c("A", "A", "B", "A")))
  for (pattern in c(TRUE, FALSE)) {
    for (threshold in c(2L, 3L)) {
      r <- .cpd_display_tree(d, pattern = pattern, sequence = !pattern, ptable = pattern,
                             useprunesmaller = TRUE, prunesmaller = threshold)
      shown <- if (threshold == 2L) 1L else 0L
      expect_match(r$reportSentence$content, paste("displayed", shown, "of 3"))
      if (pattern) expect_equal(nrow(r$text2$asDF), shown)
      expect_false(grepl("Displays each unique", .cpd_display_notices(r)))
    }
  }
})

test_that("tree summaries distinguish no finite values from small finite counts", {
  d <- data.frame(a = factor(rep(c("X", "Y"), each = 3)), b = factor(rep("A", 6)),
                  value = NA_real_)
  for (pattern in c(TRUE, FALSE)) {
    r <- .cpd_display_tree(d, pattern = pattern, ptable = pattern, summaryvar = "value")
    expect_match(r$reportSentence$content, "No finite values")
    expect_match(r$interpretation$content, "No finite values")
    expect_match(.cpd_display_notices(r), "Unavailable Continuous Summaries")
    expect_false(grepl("Very Small Subgroups.*for 'value'", .cpd_display_notices(r)))
  }
  d$value[1] <- 4
  r <- .cpd_display_tree(d, pattern = TRUE, ptable = TRUE, summaryvar = "value")
  expect_match(.cpd_display_notices(r), "Unavailable Continuous Summaries")
  expect_match(.cpd_display_notices(r), "Mean Shown for Very Small Subgroups")
  expect_false(any(grepl("SD=", r$text2$asDF$value)))
})

test_that("tree re-selection restores the requested results and serialized visibility", {
  protobuf <- requireNamespace("RProtoBuf", quietly = TRUE)
  if (protobuf) {
    if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore"))) {
      testthat::local_mocked_bindings(
        RProtoBuf_new = RProtoBuf::new,
        RProtoBuf_serialize = RProtoBuf::serialize,
        RProtoBuf_read = RProtoBuf::read,
        .package = "jmvcore"
      )
    }
    getFromNamespace("initProtoBuf", "jmvcore")()
  }
  d <- data.frame(a = factor(rep(c("X", "Y"), each = 2)), b = factor(rep(c("A", "B"), 2)))
  a <- .cpd_display_instance("vartree", d, vars = c("a", "b"), pattern = TRUE,
                             ptable = TRUE, showInterpretation = TRUE)
  selection <- a$options$option("vars")
  for (value in list(c("a", "b"), NULL, c("a", "b"))) {
    selection$value <- value
    a$.__enclos_env__$private$.data <- d
    a$run()
    # The options alone show or hide text2 (its `visible:`), read when jamovi builds the analysis for them.
    built <- .cpd_display_instance("vartree", d, vars = value, pattern = TRUE,
                                   ptable = TRUE, showInterpretation = TRUE)
    built$init()
    for (id in c("text1", "text2", "reportSentence", "interpretation")) {
      item <- (if (id == "text2") built else a)$results[[id]]
      expect_identical(item$visible, !is.null(value))
      if (protobuf) expect_equal(item$asProtoBuf()$visible %in% c(1L, 3L), is.null(value))  # hidden by the options, or by code
    }
    expect_equal(a$results$text2$rowCount, if (is.null(value)) 0L else 4L)
  }
})

test_that("Venn excludes numeric NaN and retains the label NaN for every positive level", {
  run <- function(x, level) {
    d <- data.frame(A = x, B = factor(c("N", "N", "Y", "Y", "Y", "N")))
    venn(d, "A", level, "B", "Y", var3true = NULL, var4true = NULL,
         var5true = NULL, var6true = NULL, var7true = NULL, showMembershipTable = TRUE)
  }
  labels <- c("Y", "N", "N", "Y", "NaN", NA)
  for (x in list(labels, factor(labels), addNA(factor(labels)))) {
    for (level in c("Y", "NaN")) {
      r <- run(x, level)
      expect_equal(r$summary$asDF$totalCount, c(5, 5))
      expect_equal(r$summary$asDF$trueCount, c(sum(labels == level, na.rm = TRUE), 3))
      expect_equal(r$membershipTable$asDF$Row, 1:5)
    }
  }
  codes <- c(1, 0, 1, NaN, 0, NA)
  expect_equal(run(codes, "1")$membershipTable$asDF$Row, c(1, 2, 3, 5))
  expect_error(run(codes, "NaN"), "not found")
})
