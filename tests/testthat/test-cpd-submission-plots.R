# Public calls and repeated R6 runs on deterministic synthetic inputs.
.cpd_plot_instance <- function(name, data, ...) {
  ns <- environment(agepyramid)
  cls <- get(paste0(name, "Class"), envir = ns)
  opts <- get(paste0(name, "Options"), envir = ns)
  cls$new(data = data, options = opts$new(...))
}

.cpd_set_plot_option <- function(a, key, value) {
  opt <- a$options$option(key)
  opt$value <- value
}

test_that("age summary distinguishes the weight denominator from observation counts", {
  d <- data.frame(age = c(20, 21, 31, 32), sex = factor(c("F", "M", "F", "M")))
  weighted <- function(w) {
    attr(d, "jmv-weights") <- w
    agepyramid(d, "age", "sex", "F", "M", pct_base = "total", showSummary = TRUE)
  }
  one <- weighted(c(0.5, 0, 0, 0))
  expect_match(one$summary$content, "total weight 0.5", fixed = TRUE)
  r <- weighted(c(0.5, 0.25, 0.1, 0.15))
  expect_match(r$summary$content, "60%", fixed = TRUE)
  expect_match(r$summary$content, "40%", fixed = TRUE)
  expect_false(grepl("shares of all analyzed observations", r$summary$content, fixed = TRUE))
  rare <- weighted(c(1, 3000, 1, 3000))
  expect_equal(tail(rare$pyramidTable$asDF$Female_Pct, 1), 2 / 6002)
  expect_false(grepl("(0%)", rare$summary$content, fixed = TRUE))
  expect_false(grepl("(100%)", rare$summary$content, fixed = TRUE))
  expect_error(weighted(rep(1e308, 4)), "total weight")
})

test_that("indistinguishable age break labels cannot combine distinct bins", {
  ages <- 1 + (1:4) * 1e-15
  breaks <- c(0, ages, Inf)
  expect_identical(cut(ages, breaks, right = FALSE, labels = FALSE), 2:5)
  d <- data.frame(age = ages, sex = factor(c("F", "M", "F", "M")))
  cb <- paste(c("0", sprintf("%.17g", ages)), collapse = ",")
  expect_error(agepyramid(d, "age", "sex", "F", "M", custom_breaks = cb), "too close")
})

test_that("alluvial validates the plotted total and isolates optional panel failures", {
  d <- data.frame(x = factor(c("a", "a", "b", "b")), y = factor(c("a", "b", "a", "b")),
                  w = rep(1e308, 4), z = c(1, 2, Inf, 4))
  expect_error(alluvial(d, vars = c("x", "y"), engine = "ggalluvial", weight = "w"),
               "total weight")
  d$w <- rep(1e306, 4)
  r <- alluvial(d, vars = c("x", "y"), engine = "ggalluvial", weight = "w",
                condensationvar = "z", showFlowTable = TRUE)
  expect_equal(r$flowTable$asDF$wpct, rep(0.25, 4))
  expect_false(is.null(r$plot$state))
  expect_null(r$plot2$state)
})

test_that("alluvial condensation responds to the row basis and survives configured errors", {
  d <- data.frame(x = factor(c("a", "a", "b", "b")), y = factor(c("a", "b", "a", "b")),
                  w = c(32L, 18L, 23L, 27L))
  attr(d, "jmv-weights") <- d$w
  attr(d, "jmv-weights-name") <- "w"
  a <- .cpd_plot_instance("alluvial", d, vars = c("x", "y"), condensationvar = "x",
                          engine = "ggalluvial", showFlowTable = TRUE)
  for (i in 1:3) {
    if (i == 2) .cpd_set_plot_option(a, "weight", "w")
    if (i == 3) .cpd_set_plot_option(a, "engine", "easyalluvial")
    a$run()
    n <- if (i == 2) nrow(d) else sum(d$w)
    expect_equal(a$results$plot2$state$n_rows, n)
    expect_equal(a$results$plot2$state$cond_data$value[2], 100 * 4 / n)
  }
  before <- list(a$results$plot$state, a$results$plot2$state, a$results$flowTable$asDF)
  .cpd_set_plot_option(a, "vars", c("x", "x"))
  expect_error(a$run(), "Duplicate Variables")
  expect_identical(list(a$results$plot$state, a$results$plot2$state, a$results$flowTable$asDF), before)
  .cpd_set_plot_option(a, "vars", "x")
  expect_error(a$run(), NA)
  .cpd_set_plot_option(a, "vars", c("x", "y"))
  a$run()
  expect_equal(a$results$flowTable$rowCount, 4)
})

test_that("variable trees preserve caller decimal conventions and numeric percentages", {
  d <- data.frame(x = factor(c("X", "X", "Y")), y = factor(c("a", "a", "b")))
  old <- options(OutDec = ",")
  on.exit(options(old), add = TRUE)
  a <- .cpd_plot_instance("vartree", d, vars = c("x", "y"), pctdigits = 1,
                          pattern = TRUE, ptable = TRUE, pct = TRUE)
  expect_warning(a$run(), NA)
  expect_identical(getOption("OutDec"), ",")
  expect_match(a$results$text1$content, "<svg", fixed = TRUE)
  expect_equal(a$results$text2$asDF$pct, c(66.7, 33.3))
  p <- a$.__enclos_env__$private
  t <- p$.buildPatternTable(d, names(d), c(x = "x", y = "y"), pctdigits = 1)
  expect_equal(t$pct, c(66.7, 33.3))
})

test_that("variable tree node and table SD tolerate large and small units", {
  for (magnitude in c(1e-200, 1e200)) {
    d <- data.frame(x = factor(c("X", "X", "Y")), y = factor(c("a", "a", "b")),
                    v = c(-magnitude, magnitude, 1))
    a <- .cpd_plot_instance("vartree", d, vars = c("x", "y"), summaryvar = "v",
                            pattern = TRUE, ptable = TRUE)
    a$run()
    expected <- formatC(sqrt(2) * magnitude, digits = 3L, format = "g")
    expect_match(a$results$text2$asDF$v[1], expected, fixed = TRUE)
    svg <- gsub("&#45;", "-", a$results$text1$content, fixed = TRUE)
    expect_match(svg, expected, fixed = TRUE)
  }
})

.cpd_submission_venn <- function(d) {
  .cpd_plot_instance("venn", d, var1 = "A", var1true = "Y", var2 = "B", var2true = "Y",
                     var3 = "C", var3true = "Y", showMembershipTable = TRUE,
                     explanatory = TRUE, showSetCalculations = TRUE)
}

test_that("Venn clinical and report sentences preserve rare and nearly universal shares", {
  for (n in c(1L, 2499L)) {
    f <- factor(rep(c("Y", "N"), c(n, 2500L - n)))
    a <- .cpd_submission_venn(data.frame(A = f, B = f, C = f))
    a$run()
    expect_equal(a$results$summary$asDF$truePercentage[1], n / 2500)
    for (nm in c("clinicalSummary", "reportSentences"))
      expect_match(a$results[[nm]]$content, paste0(n / 25, "%"), fixed = TRUE)
  }
})

test_that("Venn reuses membership output only while its input selections match", {
  d <- data.frame(A = factor(c("Y", "Y", "N", "N")), B = factor(c("Y", "N", "Y", "N")),
                  C = factor(c("N", "N", "Y", "N")))
  a <- .cpd_submission_venn(d)
  opts <- a$options
  opts$.__enclos_env__$private$..membershipGroups$value <- list(value = TRUE)
  r <- a$results
  values <- function() unlist(r$membershipGroups$.__enclos_env__$private$.values, use.names = FALSE)
  a$run()
  expect_equal(values(), c("A & B", "A", "B & C", "None"))
  .cpd_set_plot_option(a, "var1true", "N")
  a$run()
  expect_equal(values(), c("B", "None", "A & B & C", "A"))
  .cpd_set_plot_option(a, "var3", NULL)
  .cpd_set_plot_option(a, "var3true", NULL)
  a$run()
  expect_equal(values(), c("B", "None", "A & B", "A"))
  expect_equal(r$summary$rowCount, 2)
  expect_false(isTRUE(r$membershipTable$getColumn("C")$visible))
  .cpd_set_plot_option(a, "var2true", NULL)
  a$run()
  expect_equal(r$membershipTable$rowCount, 0)
  expect_false(any(!is.na(values())))
  .cpd_set_plot_option(a, "var2true", "Y")
  a$run()
  expect_equal(values(), c("B", "None", "A & B", "A"))
})

test_that("serialized condensation state is discarded after engine or weight changes", {
  skip_if_not_installed("RProtoBuf")
  if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore"))) {
    testthat::local_mocked_bindings(
      RProtoBuf_new = RProtoBuf::new, RProtoBuf_serialize = RProtoBuf::serialize,
      RProtoBuf_read = RProtoBuf::read, .package = "jmvcore"
    )
  }
  getFromNamespace("initProtoBuf", "jmvcore")()
  d <- data.frame(x = factor(c("a", "a", "b", "b")), y = factor(c("a", "b", "a", "b")),
                  w = c(32L, 18L, 23L, 27L))
  attr(d, "jmv-weights") <- d$w
  attr(d, "jmv-weights-name") <- "w"
  make <- function(engine = "ggalluvial", weight = "w") {
    a <- .cpd_plot_instance("alluvial", d, vars = c("x", "y"), condensationvar = "x",
                            engine = engine, weight = weight)
    a$init()
    a
  }
  a <- make()
  a$run()
  saved <- a$results$plot2$asProtoBuf(
    status = RProtoBuf::P("jamovi.coms.AnalysisStatus")$ANALYSIS_COMPLETE
  )
  encoded <- RProtoBuf::serialize(saved, NULL)
  restored <- RProtoBuf::read(RProtoBuf::P("jamovi.coms.ResultsElement"), encoded)
  same <- make()
  same$results$plot2$fromProtoBuf(restored, oChanges = character(), vChanges = character())
  expect_equal(same$results$plot2$state$n_rows, 4)
  for (key in c("weight", "engine")) {
    a <- if (key == "weight") make(weight = NULL) else make(engine = "easyalluvial")
    a$results$plot2$fromProtoBuf(restored, oChanges = key, vChanges = character())
    expect_null(a$results$plot2$state)
    a$run()
    expect_equal(a$results$plot2$state$n_rows, 100)
    expect_equal(a$results$plot2$state$cond_data$value[2], 4)
  }
})
