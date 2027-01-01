# Resolve classes only in the package to which this test belongs.
.sub_table_api <- local({
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(desc)) read.dcf(desc, "Package")[1L] else testthat::testing_package()
  stopifnot(is.character(pkg), length(pkg) == 1L, nzchar(pkg))
  function(name) get(name, envir = asNamespace(pkg), inherits = FALSE)
})

.sub_table_text <- function(x) {
  s <- gsub("<[^>]+>|&nbsp;", " ", as.character(x))
  trimws(gsub("[[:space:]]+", " ", s))
}

.sub_table_notices <- function(r) {
  banners <- Filter(function(x) inherits(x, "Notice") && !isFALSE(x$visible), r$items)
  paste(vapply(banners, function(x) x$content, character(1)), collapse = " ")
}

test_that("Cross Tables keeps a real Overall stratum separate in every tangram style", {
  d <- data.frame(g = factor(rep(c("Overall", "Treated"), c(11, 19))),
                  dose = c(101:111, 1:19),
                  stage = factor(rep(c("I", "II", "I", "II"), c(1, 10, 16, 3))))
  for (sty in c("nejm", "lancet", "hmisc")) {
    for (idx in list(1:30, 30:1)) {
      r <- .sub_table_api("crosstable")(d[idx, ], c("dose", "stage"), "g", sty = sty, styledTable = TRUE)
      table <- r$tangramTable
      expect_identical(c(table$getColumn("g1")$title, table$getColumn("g2")$title), c("Overall", "Treated"))
      cells <- function(label) unlist(table$asDF[table$asDF$label %in% label, c("g1", "g2")], use.names = FALSE)
      expect_identical(cells("dose"), c("103.2 / 106.0 / 108.8", "5.2 / 10.0 / 14.8"))
      expect_identical(cells("stage"), c("0.909 (10/11)", "0.158 (3/19)"))
      expect_identical(cells("N"), c("11", "19"))
      txt <- .sub_table_text(r$tablestyle4$content)
      expect_match(txt, "Overall Treated", fixed = TRUE)
      expect_match(txt, "103.2 106.0 108.8 5.2 10.0 14.8", fixed = TRUE)
      expect_match(txt, "10 / 11")
      expect_false(grepl("7.9 15.5 104.1", txt, fixed = TRUE))
    }
  }
})

test_that("Aggregate and real group labels stay distinct across table styles", {
  d <- data.frame(g = factor(rep(c("All groups", "Total", "Overall"), each = 20)),
                  x = 1:60, f = factor(rep(c("Yes", "No"), 30)))
  cross <- .sub_table_api("crosstable")
  r <- cross(d, c("x", "f"), "g", sty = "arsenal", styledTable = TRUE)
  tab <- r$arsenalTable$asDF
  at <- c("g1", "g2", "g3", "total")
  titles <- vapply(r$arsenalTable$columns, function(x) x$title, character(1))
  expect_identical(anyDuplicated(titles[at]), 0L)
  expect_setequal(titles[at[1:3]], levels(d$g))
  expect_identical(unlist(tab[tab$label %in% "x", at], use.names = FALSE),
                   c("10.5 (5.9)", "50.5 (5.9)", "30.5 (5.9)", "30.5 (17.5)"))
  expect_identical(unlist(tab[tab$label %in% "f", at], use.names = FALSE),
                   c("10 (50.0%)", "10 (50.0%)", "10 (50.0%)", "30 (50.0%)"))
  txt <- .sub_table_text(r$tablestyle1$content)
  expect_match(txt, "10.5 (5.9) 50.5 (5.9) 30.5 (5.9) 30.5 (17.5)", fixed = TRUE)
  expect_match(txt, "10 (50.0%) 10 (50.0%) 10 (50.0%) 30 (50.0%)", fixed = TRUE)
  r <- cross(d, "x", "g", sty = "finalfit")
  titles <- vapply(r$finalfitTable$columns, function(x) x$title, character(1))
  expect_identical(anyDuplicated(titles), 0L)
  r <- cross(d, "x", "g", sty = "gtsummary", styledTable = TRUE)
  titles <- vapply(r$gtsummaryTable$columns, function(x) x$title, character(1))
  expect_identical(anyDuplicated(titles[at]), 0L)
  sizes <- unlist(r$gtsummaryTable$asDF[1, at])
  expect_match(sizes[[names(which(titles[at] == "All groups"))]], "^20 ")
  expect_match(sizes[["total"]], "^60 ")
  txt <- .sub_table_text(r$tablestyle3$content)
  expect_false(grepl("All groups N = 60", txt, fixed = TRUE))
  expect_match(txt, "All groups N = 20", fixed = TRUE)
})

test_that("Unestimable ordinary ANOVA keeps descriptive rows and other tests", {
  d <- data.frame(g = factor(rep(c("A", "B"), each = 30)),
                  flat = rep(c(0.1, 0.2), each = 30), varied = 1:60)
  cross <- .sub_table_api("crosstable")
  for (sty in c("arsenal", "finalfit")) {
    r <- cross(d, c("flat", "varied"), "g", sty = sty, showSummary = TRUE, styledTable = TRUE)
    expect_match(.sub_table_notices(r), "within-group")
    expect_false(grepl("flat (p", r$summary$content, fixed = TRUE))
    expect_match(r$summary$content, "varied (p", fixed = TRUE)
    if (sty == "finalfit") {
      tab <- r$finalfitTable$asDF
      expect_true(is.na(tab$p[tab$label == "flat"]))
      expect_equal(tab$p[tab$label == "varied"], stats::pf(13500 / 77.5, 1, 58,
                                                          lower.tail = FALSE))
    } else {
      tab <- r$arsenalTable$asDF
      expect_identical(unlist(tab[tab$label %in% "flat", c("g1", "g2")], use.names = FALSE), c("0.1 (0.0)", "0.2 (0.0)"))
      expect_true(is.na(tab$p[tab$label == "flat"]))
      expect_equal(tab$p[tab$label == "varied"], stats::pf(13500 / 77.5, 1, 58, lower.tail = FALSE))
      expect_match(.sub_table_text(r$tablestyle1$content), "0.1 (0.0) 0.2 (0.0)", fixed = TRUE)
    }
    r <- cross(d, "flat", "g", sty = sty, showSummary = TRUE)
    expect_false(grepl("differed between", r$summary$content, fixed = TRUE))
    rank <- cross(d, "flat", "g", sty = sty, cont = "median", showSummary = TRUE)
    expect_match(rank$summary$content, "flat (p", fixed = TRUE)
  }
})

test_that("Missingness captions and denominators distinguish recorded observations", {
  d <- data.frame(g = factor(rep(c("A", "B"), each = 20)),
                  x = factor(rep(c("N-Miss", "No", NA, "N-Miss", "No"), c(8, 2, 10, 10, 10))))
  cross <- .sub_table_api("crosstable")
  r <- cross(d, "x", "g", sty = "arsenal", styledTable = TRUE)
  tab <- r$arsenalTable$asDF
  cells <- function(level) unlist(tab[tab$levels %in% level, c("g1", "g2", "total")], use.names = FALSE)
  expect_identical(cells("Missing (NA)"), c("10", "0", "10"))
  expect_identical(cells("N-Miss")[1], "8 (80.0%)")
  expect_identical(r$arsenalTable$notes$missing$note, "Missing (NA) is the number of missing values.")
  txt <- .sub_table_text(r$tablestyle1$content)
  expect_match(txt, "Missing (NA) 10 0 10", fixed = TRUE)
  expect_match(txt, "N-Miss 8 (80.0%)", fixed = TRUE)
  r <- cross(d, "x", "g", sty = "nejm", styledTable = TRUE)
  expect_match(r$tangramTable$asDF$g1[r$tangramTable$asDF$label == "x"], "(2/10)", fixed = TRUE)
  expect_match(r$tangramTable$notes$cells$note, "non-missing observations in that group", fixed = TRUE)
  txt <- .sub_table_text(r$tablestyle4$content)
  expect_match(txt, "2 / 10", fixed = TRUE)
  expect_match(txt, "non-missing observations in that group", fixed = TRUE)
})

test_that("Configured failures reject while welcome and partial selections still guide", {
  cross <- .sub_table_api("crosstable")
  one <- .sub_table_api("tableone")
  d <- data.frame(x = 1:20, g = factor(rep(c("A", "B"), each = 10)))
  expect_error(cross(d[0, ], "x", "g"), "no rows")
  expect_error(cross(d[1:10, ], "x", "g"), "Only one group")
  expect_error(cross(d, c("x", "g"), "g"), "Grouping variable also selected")
  expect_error(cross(transform(d, x = NA_real_), "x", "g"), "Nothing left")
  expect_true(cross(d, "x")$todo$visible)
  expect_error(one(d[0, ], "x"), "no rows")
  expect_error(one(transform(d, x = NA_real_), "x"), "Nothing to summarize")
  expect_error(one(d, "x", sty = "t4"), "No selected categorical")
  expect_equal(one(d, c("x", "g"), sty = "t4")$frequencyTable$rowCount, 3)
  expect_true(one(d)$todo$visible)
})

test_that("Categorical tables treat Unicode blanks as missing and reset truncation notes", {
  withr::local_options(list(sass.cache = FALSE))
  x <- c("A", "B", "\u00a0", "\u202f", "\t", " ")
  for (v in list(x, factor(x))) {
    r <- .sub_table_api("reportcat")(data.frame(x = v), "x")
    expect_equal(r$frequencies$asDF$rows, c(1, 1, 4))
    expect_equal(r$frequencies$asDF$validPercent, c(.5, .5, NA_real_))
    expect_match(.sub_table_notices(r), "whitespace")
  }
  d <- data.frame(x = factor(1:102), y = factor(rep(1:2, 51)))
  o <- .sub_table_api("reportcatOptions")$new(vars = c("x", "y"))
  a <- .sub_table_api("reportcatClass")$new(o, data = d)
  a$run()
  expect_true("omitted:x" %in% names(a$results$frequencies$notes))
  selection <- o$option("vars")
  selection$value <- "y"
  a$run()
  fresh <- .sub_table_api("reportcat")(d, "y")
  expect_equal(a$results$frequencies$asDF, fresh$frequencies$asDF)
  expect_identical(names(a$results$frequencies$notes), names(fresh$frequencies$notes))
})

test_that("Continuous tie guard states the observed fraction and does not predict flags", {
  withr::local_options(list(sass.cache = FALSE))
  r <- .sub_table_api("summarydata")(data.frame(x = rep(c(0, 10), c(7, 3))), "x",
                                     outliers = TRUE)
  for (txt in c(.sub_table_notices(r), as.character(r$outlierReport$content))) {
    expect_match(txt, "7 of 10", fixed = TRUE)
    expect_false(grepl("would flag", txt, fixed = TRUE))
  }
})

test_that("Missing percentages retain non-zero tails in all summary panels", {
  withr::local_options(list(sass.cache = FALSE))
  s <- .sub_table_api("summarydata")
  for (n in c(1, 2500)) {
    r <- s(data.frame(x = c(seq_len(n), rep(NA_real_, 2501 - n))), "x", show_guidance = TRUE, styledTable = TRUE)
    for (txt in c(as.character(r$text1$content), as.character(r$clinicalInterpretation$content),
                  if (n == 1) .sub_table_notices(r))) {
      expect_match(txt, if (n == 1) "99.960%" else "0.040%", fixed = TRUE)
    }
    expect_equal(r$statistics$asDF$missing, 2501 - n)
  }
  expect_warning(r <- s(data.frame(x = c(1:9, 1e11)), "x", styledTable = TRUE), NA)
  expect_match(.sub_table_notices(r), "histogram")
  expect_false(grepl("NA bars", .sub_table_notices(r), fixed = TRUE))
})

test_that("Table One summary describes the correct style-specific missing measure", {
  one <- .sub_table_api("tableone")
  d <- data.frame(x = c(1:10, NA))
  for (sty in c("t1", "t2", "t3")) {
    r <- one(d, "x", sty = sty, showSummary = TRUE, styledTable = TRUE)
    tab <- r[[c(t1 = "standardTable", t2 = "publicationTable", t3 = "comprehensiveTable")[[sty]]]]$asDF
    row <- match("x", tab$variable)
    expect_equal(c(tab$missing[row], tab$missingPercent[row]), c(1, 1 / 11), info = sty)
    txt <- .sub_table_text(r$summary$content)
    expect_match(txt, if (sty == "t1") "missing percentage" else "missing count")
    if (sty == "t1") expect_match(r$tablestyle1$content, "9.1", fixed = TRUE)
  }
})

test_that("Table One rejects total frequency failure and keeps other completed columns", {
  skip_if_not_installed("janitor")
  original <- janitor::adorn_totals
  testthat::local_mocked_bindings(
    adorn_totals = function(dat, ...) {
      if ("X" %in% dat[[1]]) stop("totals unavailable")
      original(dat, ...)
    },
    .package = "janitor"
  )
  one <- .sub_table_api("tableone")
  d <- data.frame(site = factor(c("A", "B", "B")), code = factor(c("X", "Y", "X")))
  expect_error(one(d, "code", sty = "t4"), "totals unavailable")
  r <- one(d, c("code", "site"), sty = "t4", showSummary = TRUE,
           showReportSentence = TRUE)
  expect_equal(r$frequencyTable$asDF$n, c(1, 2, 3))
  expect_identical(unique(r$frequencyTable$asDF$variable), "site")
  expect_match(.sub_table_notices(r), "output is incomplete")
  expect_identical(r$summary$content, "<div></div>")
  expect_identical(r$reportSentence$content, "<div></div>")
})
