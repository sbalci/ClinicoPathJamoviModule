# Regression cover for the defects found during the checkdata release review.
# Each block fails against the pre-review backend.

library(testthat)

cd_outliers <- function(x, ...) {
  checkdata(data = data.frame(lab = x), var = "lab", showOutliers = TRUE, ...)$outliers$asDF
}

test_that("the modified Z-score matches Iglewicz & Hoaglin", {
  # The scale correction was applied twice: R's mad() already multiplies by
  # constant = 1.4826, and the code multiplied by 0.6745 = 1/1.4826 again. Every
  # modified Z came out 1.4826x too small, turning the >3.5 cut-off into an
  # effective >5.19 and making the method labelled "most robust" the least
  # sensitive of the three.
  ns <- asNamespace("ClinicoPath")
  obj <- get("checkdataClass", ns)$new(
    options = get("checkdataOptions", ns)$new(var = "lab", outlierTransform = "none"),
    data = data.frame(lab = rnorm(50)))
  detect <- obj$.__enclos_env__$private$.advancedOutlierDetection

  set.seed(1)
  x <- c(rnorm(100, 5, 0.5), 7.3, 7.4, 7.2)
  res <- detect(x)

  med <- median(x)
  # NIST e-Handbook 1.3.5.17 / Iglewicz & Hoaglin (1993)
  expected <- 0.6745 * (x - med) / median(abs(x - med))

  got <- res$all_methods$mad
  expect_false(is.null(got))
  # The published constant 0.6745 is a 4-dp rounding of 1/1.4826 = 0.674490...,
  # so the textbook form and the mad(constant = 1.4826) form agree to ~1.5e-5,
  # not exactly. The implementation uses the exact form; assert against the
  # published one loosely and against the exact equivalent tightly below.
  expect_equal(unname(got$scores), unname(expected[got$indices]), tolerance = 1e-4)

  # and the equivalent single-correction form
  expect_equal(unname(got$scores),
               unname(((x - med) / mad(x, constant = 1.4826))[got$indices]),
               tolerance = 1e-8)
})

test_that("moderate outliers are no longer missed by the MAD method", {
  # At 3.5 SD from the mean the old formula flagged 0 of 900 contaminants across
  # 300 replicates; the correct one flags a substantial fraction.
  set.seed(42)
  x <- c(rnorm(100, 5, 0.5), 7.3, 7.35, 7.25)

  ns <- asNamespace("ClinicoPath")
  obj <- get("checkdataClass", ns)$new(
    options = get("checkdataOptions", ns)$new(var = "lab"),
    data = data.frame(lab = x))
  res <- obj$.__enclos_env__$private$.advancedOutlierDetection(x)

  expect_true(all(101:103 %in% res$all_methods$mad$indices))
  # all three methods should agree on contaminants this far out
  expect_true(all(101:103 %in% res$outlier_indices))
})

test_that("the per-method flag columns say which method fired", {
  # ifelse(flagged, "", " - ") was inverted: a method that DID detect the point
  # rendered as an empty cell and one that did not rendered as a dash, so a row
  # whose severity read "3/3 methods" showed three blank method columns.
  set.seed(1)
  df <- cd_outliers(c(rnorm(100, 5, 0.5), 7.3, 7.4, 7.2))

  expect_gt(nrow(df), 0)
  expect_true(all(df$zscoreFlag %in% c("Yes", "-")))
  expect_true(all(df$iqrFlag %in% c("Yes", "-")))
  expect_true(all(df$madFlag %in% c("Yes", "-", "N/A")))

  # a row reporting 3 methods must show three "Yes"
  three <- grepl("3 (of|/) 3 methods", df$severity)
  expect_true(any(three))
  expect_true(all(df$zscoreFlag[three] == "Yes"))
  expect_true(all(df$iqrFlag[three] == "Yes"))
  expect_true(all(df$madFlag[three] == "Yes"))

  # the count in the severity label must equal the number of "Yes" flags
  for (i in seq_len(nrow(df))) {
    n_yes <- sum(c(df$zscoreFlag[i], df$iqrFlag[i], df$madFlag[i]) == "Yes")
    n_lab <- as.integer(sub(".*(?:\\(|flagged by )([0-9]+)(?:/| of ).*", "\\1", df$severity[i]))
    expect_equal(n_yes, n_lab, info = df$severity[i])
  }
})

test_that("the MCAR option produces output instead of doing nothing", {
  # The block was guarded on `!is.null(data_context)`, and both call sites pass
  # only `variable`, so it was unreachable: ticking the box did nothing while the
  # option's description promised "a formal test vs. heuristic assessment".
  set.seed(3)
  d <- data.frame(lab = c(rnorm(60, 5, 1), rep(NA, 25)))

  on_df <- checkdata(data = d, var = "lab", showPatterns = TRUE, mcarTest = TRUE)$patterns$asDF
  off_df <- checkdata(data = d, var = "lab", showPatterns = TRUE, mcarTest = FALSE)$patterns$asDF

  expect_true(any(grepl("Mcar|MCAR", on_df$pattern)))
  expect_false(any(grepl("Mcar|MCAR", off_df$pattern)))

  msg <- on_df$description[grepl("Mcar|MCAR", on_df$pattern)]
  # it must say the test is not computable here, not claim to have run one
  expect_match(msg, "multivariate")
  expect_match(msg, "cannot be computed")
  expect_false(grepl("p\\s*=", msg))
})

test_that("the runs test matches the Wald-Wolfowitz formulas", {
  ns <- asNamespace("ClinicoPath")
  obj <- get("checkdataClass", ns)$new(
    options = get("checkdataOptions", ns)$new(var = "lab"),
    data = data.frame(lab = rnorm(30)))
  analyze <- obj$.__enclos_env__$private$.analyzeMissingPatterns

  # Small min(n_miss, n_comp) <= 20 uses exact Swed & Eisenhart (1943) discrete p-value
  # (VAL-checkdata-11 remediation: prevents Type I error inflation at small n).
  set.seed(5)
  v_small <- rnorm(60); v_small[c(2, 9, 14, 27, 33, 41, 52, 58)] <- NA
  p_small <- analyze(v_small)
  txt_small <- paste(unlist(p_small), collapse = " ")
  expect_match(txt_small, "exact runs test")
  expect_match(txt_small, "p=0.333", fixed = TRUE)

  # Large min(n_miss, n_comp) > 20 uses asymptotic Wald-Wolfowitz normal approximation.
  set.seed(5)
  v <- rnorm(60); v[sample.int(60, 25)] <- NA
  p <- analyze(v)

  n_miss <- sum(is.na(v)); n_comp <- sum(!is.na(v)); n <- length(v)
  n_runs <- length(rle(is.na(v))$lengths)
  expected_runs <- 2 * n_miss * n_comp / n + 1
  runs_var <- (2 * n_miss * n_comp * (2 * n_miss * n_comp - n)) / (n^2 * (n - 1))
  z <- (n_runs - expected_runs) / sqrt(runs_var)
  p_expected <- 2 * pnorm(-abs(z))

  txt <- paste(unlist(p), collapse = " ")
  expect_match(txt, "runs test")
  expect_match(txt, sprintf("p=%.3f", p_expected), fixed = TRUE)
})

test_that("skewness matches the population moment coefficient g1", {
  ns <- asNamespace("ClinicoPath")
  obj <- get("checkdataClass", ns)$new(
    options = get("checkdataOptions", ns)$new(var = "lab"),
    data = data.frame(lab = rnorm(30)))
  skew <- obj$.__enclos_env__$private$.computeSkewness

  set.seed(8)
  x <- rexp(200, 0.5)
  mu <- mean(x)
  g1 <- (sum((x - mu)^3) / length(x)) / (sum((x - mu)^2) / length(x))^1.5

  expect_equal(skew(x), g1, tolerance = 1e-10)
  expect_equal(skew(c(1, 2)), 0)             # n < 3 (any 2 distinct points are symmetric)
  expect_true(is.na(skew(rep(4, 20))))       # zero variance: 0/0 is undefined (VAL-checkdata-16)
})

# ---------------------------------------------------------------------------
# User-facing notes for the heuristic clinical checks.
#
# clinicalValidation defaults to TRUE while showCaveats defaults to FALSE, so by
# default the analysis lowers the headline quality grade using hard-coded
# reference ranges, a possibly-guessed unit system and name pattern-matching,
# with nothing on screen to say so. These notes close that gap.
# ---------------------------------------------------------------------------

cd_clinical <- function(...) {
  set.seed(2)
  d <- data.frame(age = c(rnorm(80, 55, 12), 250, -4, 190))   # name triggers checks
  checkdata(data = d, var = "age", showPatterns = TRUE, ...)
}

table_note <- function(tbl, key) {
  e <- tbl$.__enclos_env__$private$.notes[[key]]
  if (is.null(e)) return(NA_character_)
  get("note", e)
}

test_that("the quality score explains the clinical penalty it just applied", {
  qt <- as.character(cd_clinical()$qualityText$content)

  expect_match(qt, "Note on the clinical penalty")
  expect_match(qt, "not validated reference ranges")
  expect_match(qt, "matching the variable name")
  expect_match(qt, "Confirm each flag against your study protocol")
  # it must name the actual cost, not a generic warning
  expect_match(qt, "This component cost [0-9]+ points")

  # and it must sit AFTER the grade, not split the component breakdown
  expect_lt(regexpr("Heuristic grade", qt, fixed = TRUE), regexpr("Note on the clinical penalty", qt))
})

test_that("the note says units were inferred from the data median", {
  qt <- as.character(cd_clinical()$qualityText$content)
  expect_match(qt, "inferred from the data\\s+median")
})

test_that("no clinical note appears when no clinical penalty was applied", {
  # a variable whose name triggers nothing, with unremarkable values
  set.seed(4)
  d <- data.frame(widget_count = rnorm(80, 50, 5))
  qt <- as.character(checkdata(data = d, var = "widget_count",
                               showPatterns = TRUE)$qualityText$content)
  expect_false(grepl("Note on the clinical penalty", qt))
})

test_that("clinical validation rows carry a footnote on the patterns table", {
  res <- cd_clinical()
  df <- res$patterns$asDF
  expect_true(any(grepl("Clinical Validation", df$pattern)))

  note <- table_note(res$patterns, "clinicalHeuristic")
  expect_false(is.na(note))
  expect_match(note, "heuristic screening flags, not clinical judgements")
  expect_match(note, "pattern-matching the variable name")
  expect_match(note, "misread unit")
  # setNote allows only i/em/b/strong/sub/sup - no other markup may leak in
  tags <- unlist(regmatches(note, gregexpr("</?([a-zA-Z]+)", note)))
  tags <- unique(gsub("</?", "", tags))
  expect_true(all(tags %in% c("i", "em", "b", "strong", "sub", "sup")))
})

test_that("the caveats panel warns about mixed scales under a transform", {
  set.seed(6)
  d <- data.frame(lab = c(rlnorm(100, 1, 0.5), 90, 95))
  html <- as.character(checkdata(data = d, var = "lab", outlierTransform = "log",
                                 showCaveats = TRUE)$caveatsAssumptions$content)
  expect_match(html, "Mixed scales when a transform is applied")
  expect_match(html, "transformed scale")
})

# ---- 2026-09-03 release review: imperial removal and the four follow-up fixes ----

test_that("the unit-system option is gone and clinical checks assume kg / cm / m", {
  expect_false("unitSystem" %in% names(formals(checkdata)))
  pats <- function(d, v) do.call(checkdata, list(data = d, var = v, showPatterns = TRUE))$patterns$asDF$description
  set.seed(3)
  expect_match(paste(pats(data.frame(weight = c(rnorm(50, 75, 10), 260)), "weight"), collapse = " "),
               "Weight >200 kg")
  expect_match(paste(pats(data.frame(height = c(rnorm(50, 1.7, 0.08), 3.1)), "height"), collapse = " "),
               "outside 0.5-2.5 m")
  expect_false(any(grepl("plausibility", ignore.case = TRUE, pats(data.frame(height = rnorm(50, 170, 8)), "height"))))
  expect_false(any(grepl("auto-detect", pats(data.frame(height = rnorm(50, 170, 8)), "height"))))
})

test_that("a constant variable fills every Distribution cell", {
  d <- checkdata(data = data.frame(x = rep(5, 30)), var = "x", showDistribution = TRUE)$distribution$asDF
  expect_false(any(is.na(d$interpretation)))
  expect_match(d$interpretation[d$metric == "Median"], "constant")
  expect_match(d$interpretation[grepl("Coefficient", d$metric)], "No variability")
})

test_that("the Data Patterns rare-category rule follows rareCategoryThreshold", {
  g <- data.frame(g = factor(c(rep("A", 120), rep("B", 70), rep("C", 8), rep("D", 2))))
  at5 <- checkdata(data = g, var = "g", showPatterns = TRUE, rareCategoryThreshold = 5)$patterns$asDF$description
  at1 <- checkdata(data = g, var = "g", showPatterns = TRUE, rareCategoryThreshold = 1)$patterns$asDF$description
  expect_match(grep("Rare categories", at5, value = TRUE), "below 5.0%.*C, D")
  expect_false(any(grepl("Rare categories", at1)))
})

test_that("a capped duplicates list says so in a footnote", {
  set.seed(1)
  many <- checkdata(data = data.frame(k = factor(sample(letters[1:25], 300, TRUE))),
                    var = "k", showDuplicates = TRUE)$duplicates
  expect_equal(nrow(many$asDF), 20)
  expect_match(many$notes$truncated$note, "20 most frequent of 25 categories")
  few <- checkdata(data = data.frame(v = rep(1:5, each = 3)), var = "v", showDuplicates = TRUE)$duplicates
  expect_equal(nrow(few$asDF), 5)
  expect_null(few$notes$truncated)
})

test_that("outlier flags and consensus rows match an independent computation", {
  set.seed(11)
  x <- c(round(rnorm(60, 100, 10), 1), 160, 175, 40)
  r <- checkdata(data = data.frame(lab = x), var = "lab", showDistribution = TRUE)
  ms <- r$outlierMethodSummary$asDF; ot <- r$outliers$asDF; ds <- r$distribution$asDF

  z_flag   <- which(abs(scale(x)[, 1]) > 3)
  q        <- quantile(x, c(.25, .75)); iqr <- diff(q)
  iqr_flag <- which(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
  mz       <- 0.6745 * (x - median(x)) / median(abs(x - median(x)))   # Iglewicz & Hoaglin
  mad_flag <- which(abs(mz) > 3.5)
  all_flags <- c(z_flag, iqr_flag, mad_flag)
  consensus <- sort(unique(all_flags[duplicated(all_flags)]))

  expect_equal(ms$outliers_detected, c(length(z_flag), length(iqr_flag), length(mad_flag)))
  expect_equal(ot$rowNumber, consensus)
  expect_equal(ot$zscore, round(scale(x)[consensus, 1], 3), tolerance = 1e-6)
  expect_equal(ds$value[ds$metric == "Skewness"], round(moments::skewness(x), 3))
  expect_equal(ds$value[grepl("MAD", ds$metric)], round(mad(x), 4))
  expect_equal(ds$value[grepl("Interquartile", ds$metric)], round(unname(iqr), 4))
})

test_that("the runs test and dropout interval match hand computation", {
  set.seed(5)
  y <- rnorm(120); y[sample(120, 30)] <- NA; y[100:120] <- NA
  desc <- checkdata(data = data.frame(v = y), var = "v", showPatterns = TRUE)$patterns$asDF$description
  m <- is.na(y); n1 <- sum(m); n2 <- sum(!m); N <- n1 + n2
  R <- length(rle(m)$lengths); ER <- 2 * n1 * n2 / N + 1
  expect_match(grep("runs test", desc, value = TRUE), sprintf("%d vs %.1f expected", R, ER))
  lq <- round(N * 0.75); q_rows <- N - lq; k <- sum(which(m) > lq)
  w <- Hmisc::binconf(k, q_rows, method = "wilson")
  expect_match(grep("dropout", desc, value = TRUE),
               sprintf("%.1f%% of missing values.*last-quarter missing rate %.1f%%, 95%% CI: %.1f%%-%.1f%%.*one-sided exact hypergeometric",
                       100 * k / n1, 100 * k / q_rows, 100 * w[2], 100 * w[3]))
})

test_that("untestable table cells serialize as blank, never double NA or ProtoBuf d: nan", {
  # 1. Parsed static guard: no NA_real_ or NaN literal inside addRow/setRow/setCell
  src_file <- file.path("..", "..", "R", "checkdata.b.R")
  if (file.exists(src_file)) {
    pd <- utils::getParseData(parse(src_file, keep.source = TRUE), includeText = TRUE)
    calls <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% c("addRow", "setRow", "setCell"), ]
    na_hits <- character()
    for (k in seq_len(nrow(calls))) {
      call_id <- pd$parent[pd$id == pd$parent[pd$id == calls$id[k]]]
      cl <- pd[pd$id == call_id, ]
      inside <- pd[pd$line1 >= cl$line1 & pd$line2 <= cl$line2 &
                   (pd$line1 > cl$line1 | pd$col1 >= cl$col1) &
                   (pd$line2 < cl$line2 | pd$col2 <= cl$col2), ]
      if (any(inside$token == "NUM_CONST" & inside$text %in% c("NA_real_", "NaN")))
        na_hits <- c(na_hits, paste0("checkdata.b.R:", calls$line1[k]))
    }
    expect_identical(na_hits, character())
  }

  # 2. Runtime visible-cell & ProtoBuf wire-format sweep across untestable fixtures
  local_jamovi_protobuf()
  # Positive control: confirm a raw double NA_real_ indeed serializes as `d: nan`
  ctrl_tbl <- jmvcore::Table$new(
    options = jmvcore::Options$new(), name = "ctrl", title = "Control",
    columns = list(list(name = "v", type = "number"))
  )
  ctrl_tbl$addRow(rowKey = "1", values = list(v = NA_real_))
  expect_true(grepl("d: nan", as.character(ctrl_tbl$asProtoBuf()), fixed = TRUE))

  fixtures <- list(
    const_num  = data.frame(x = rep(5, 20)),
    zero_mean  = data.frame(x = c(-2, -1, 0, 1, 2, -2, -1, 0, 1, 2)),
    const_cat  = data.frame(x = factor(rep("A", 20))),
    n1_num     = data.frame(x = 42),
    all_na_num = data.frame(x = rep(NA_real_, 10)),
    date_col   = data.frame(x = seq.Date(as.Date("2025-01-01"), by = "day", length.out = 10)),
    n10_mad0   = data.frame(x = c(1, 1, 1, 1, 1, 1, 2, 2, 2, 100))
  )
  table_names <- c("missingVals", "outliers", "outlierMethodSummary",
                   "distribution", "duplicates", "patterns")
  for (nm in names(fixtures)) {
    res <- checkdata(data = fixtures[[nm]], var = "x",
                     showOutliers = TRUE, showDistribution = TRUE,
                     showDuplicates = TRUE, showPatterns = TRUE)
    for (tn in table_names) {
      tb <- res[[tn]]
      if (!isTRUE(tb$visible) || tb$rowCount == 0L) next
      for (col in tb$columns) {
        if (!isTRUE(col$visible)) next
        for (i in seq_len(tb$rowCount)) {
          v <- tb$getCell(col$name, rowNo = i)$value
          expect_false(is.double(v) && length(v) == 1L && is.na(v),
                       info = paste(nm, tn, col$name, i))
        }
      }
      expect_false(grepl("d: nan", as.character(tb$asProtoBuf()), fixed = TRUE),
                   info = paste(nm, tn, "ProtoBuf d: nan"))
    }
  }
})

test_that("A -> B ProtoBuf engine restoration matches fresh B identically across transitions", {
  local_jamovi_protobuf()
  d <- data.frame(
    Age = c(20, 25, 30, 30, 35, 40, 45, 50, 55, 60, 65, 250, NA, NA, NA, NA),
    Grade = factor(c(rep("G1", 6), rep("G2", 5), rep("G3", 3), "G4", NA))
  )
  check_ab <- function(optsA, optsB, oChanges, label) {
    aA <- checkdataClass$new(options = do.call(checkdataOptions$new, optsA), data = d)
    aA$init(); aA$run()
    saved <- aA$results$asProtoBuf()
    expect_gt(length(RProtoBuf::serialize(saved, NULL)), 0L)

    aB <- checkdataClass$new(options = do.call(checkdataOptions$new, optsB), data = d)
    aB$init(); aB$run()

    aAB <- checkdataClass$new(options = do.call(checkdataOptions$new, optsB), data = d)
    aAB$init()
    aAB$results$fromProtoBuf(saved, oChanges, character())
    aAB$run()

    expect_identical(aAB$results$qualityText$content, aB$results$qualityText$content, info = label)
    expect_identical(aAB$results$missingVals$asDF, aB$results$missingVals$asDF, info = label)
    expect_identical(aAB$results$outliers$asDF, aB$results$outliers$asDF, info = label)
    expect_identical(aAB$results$outlierMethodSummary$asDF, aB$results$outlierMethodSummary$asDF, info = label)
    expect_identical(aAB$results$distribution$asDF, aB$results$distribution$asDF, info = label)
    expect_identical(aAB$results$duplicates$asDF, aB$results$duplicates$asDF, info = label)
    expect_identical(aAB$results$patterns$asDF, aB$results$patterns$asDF, info = label)
    expect_identical(.native_notice_text(aAB$results), .native_notice_text(aB$results), info = label)
    expect_identical(aAB$results$noOutliers$content, aB$results$noOutliers$content, info = label)
    expect_identical(aAB$results$naturalSummary$content, aB$results$naturalSummary$content, info = label)
  }

  check_ab(
    list(var = "Age", showOutliers = TRUE, showDistribution = TRUE, showDuplicates = TRUE,
         showPatterns = TRUE, clinicalValidation = TRUE, mcarTest = TRUE, showSummary = TRUE),
    list(var = "Age", showOutliers = FALSE, showDistribution = TRUE, showDuplicates = FALSE,
         showPatterns = TRUE, clinicalValidation = FALSE, mcarTest = FALSE, showSummary = TRUE),
    c("showOutliers", "showDuplicates", "clinicalValidation", "mcarTest"),
    "Age toggles"
  )
  check_ab(
    list(var = "Age", showOutliers = TRUE, showDistribution = TRUE, showPatterns = TRUE,
         outlierTransform = "none", showSummary = TRUE),
    list(var = "Age", showOutliers = TRUE, showDistribution = TRUE, showPatterns = TRUE,
         outlierTransform = "log", showSummary = TRUE),
    c("outlierTransform"),
    "Age none -> log"
  )
  check_ab(
    list(var = "Age", showOutliers = TRUE, showDistribution = TRUE, showDuplicates = TRUE,
         showPatterns = TRUE, showSummary = TRUE),
    list(var = "Grade", showOutliers = TRUE, showDistribution = TRUE, showDuplicates = TRUE,
         showPatterns = TRUE, rareCategoryThreshold = 10, showSummary = TRUE),
    c("var", "rareCategoryThreshold"),
    "Age -> Grade"
  )
  check_ab(
    list(var = "Age", showOutliers = TRUE, showDistribution = TRUE, showSummary = TRUE),
    list(var = NULL, showOutliers = TRUE, showDistribution = TRUE, showSummary = TRUE),
    c("var"),
    "Age -> NULL"
  )
})

test_that("syntax export escapes all options, column names, lists, and undeclared names", {
  skip_if_not_installed("jmvcore")

  d <- data.frame(x = seq_len(12))

  # 1. Non-syntactic and adversarial dataset column names in var (OptionVariable)
  col_payloads <- c(
    "Age (years)",
    'x); stop("PWN"); #',
    'x, showDistribution = { stop("PWN"); TRUE }',
    'a"b\\c\nd',
    '<b>XSS</b>'
  )
  for (col_nm in col_payloads) {
    dm <- stats::setNames(data.frame(seq_len(12)), col_nm)
    an <- checkdataClass$new(options = checkdataOptions$new(var = col_nm), data = dm)
    an$init()
    src <- an$asSource()
    ex <- parse(text = src)
    expect_length(ex, 1L)
    mc <- match.call(checkdata, ex[[1]])
    args <- as.list(mc)[-1]
    expect_setequal(names(args), c("data", "var"))
    expect_identical(args$var, col_nm)
    expect_false(any(vapply(args, is.call, logical(1))))
  }

  # Round-trip execution of benign non-syntactic column name from exported syntax
  d_unit <- stats::setNames(data.frame(c(45, 52, 60, 65, 70, 55, 48, 62, 58, 67, 51, 59)), "Age (years)")
  an_unit <- checkdataClass$new(
    options = checkdataOptions$new(var = "Age (years)", showDistribution = TRUE),
    data = d_unit
  )
  an_unit$init()
  res_rt <- eval(parse(text = an_unit$asSource()), envir = list(data = d_unit), enclos = asNamespace("ClinicoPath"))
  expect_true(inherits(res_rt, "checkdataResults"))
  expect_identical(res_rt$missingVals$asDF$value[1], "12")

  # 2. Quote-breaking, trailing-backslash, and newline strings across all 13 options
  payloads <- list(
    quote_break = 'none", showDistribution = { stop("PWN"); TRUE }, showDuplicates = "',
    trailing_bs = 'none\\',
    newline     = 'none\nstop("PWN")\n#'
  )
  opt_names <- c(
    "var", "showOutliers", "showDistribution", "showDuplicates",
    "showPatterns", "rareCategoryThreshold", "clinicalValidation",
    "outlierTransform", "mcarTest", "cvMinMean",
    "showSummary", "showAbout", "showCaveats"
  )
  for (nm in opt_names) {
    for (pname in names(payloads)) {
      an <- checkdataClass$new(options = checkdataOptions$new(var = "x"), data = d)
      o <- an$options$option(nm)
      o$value <- payloads[[pname]]
      src <- an$asSource()
      ex <- parse(text = src)
      expect_length(ex, 1L)
      mc <- match.call(checkdata, ex[[1]])
      args <- as.list(mc)[-1]
      expected_names <- unique(c("data", "var", nm))
      expect_setequal(names(args), expected_names)
      expect_identical(args[[nm]], payloads[[pname]])
      expect_false(any(vapply(args, is.call, logical(1))))
    }
  }

  # 3. Undeclared option name, list value, non-finite numeric, fake "data" Option
  an_u <- checkdataClass$new(options = checkdataOptions$new(var = "x"), data = d)
  an_u$options$.addOption(jmvcore:::Option$new(
    'outlierTransform = "none", showDistribution = { stop("PWN"); TRUE }, showDuplicates',
    FALSE
  ))
  an_u$options$.addOption(jmvcore:::Option$new(
    "data",
    'data", showDistribution = { stop("PWN"); TRUE }, showDuplicates = "'
  ))
  o_list <- an_u$options$option("rareCategoryThreshold")
  o_list$value <- list('a=1), showDistribution = { stop("PWN"); TRUE }, showDuplicates = list(b' = 1)
  o_inf <- an_u$options$option("cvMinMean")
  o_inf$value <- Inf
  src_u <- an_u$asSource()
  ex_u <- parse(text = src_u)
  expect_length(ex_u, 1L)
  mc_u <- match.call(checkdata, ex_u[[1]])
  args_u <- as.list(mc_u)[-1]
  expect_setequal(names(args_u), c("data", "var"))
  expect_identical(args_u$var, "x")
  expect_false(any(vapply(args_u, is.call, logical(1))))
})

test_that("backend option backstops reject malformed options under run(noThrow = TRUE)", {
  skip_if_not_installed("jmvcore")

  d <- data.frame(
    num = c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100, 110, 120),
    cat = factor(c(rep("A", 10), "B", "C"))
  )

  bad_cases <- list(
    list(var = "num", opt = "outlierTransform", val = "evil"),
    list(var = "num", opt = "outlierTransform", val = 123),
    list(var = "num", opt = "cvMinMean", val = -5),
    list(var = "num", opt = "cvMinMean", val = 999),
    list(var = "num", opt = "cvMinMean", val = NA_real_),
    list(var = "num", opt = "cvMinMean", val = "bad"),
    list(var = "cat", opt = "rareCategoryThreshold", val = -5),
    list(var = "cat", opt = "rareCategoryThreshold", val = 150),
    list(var = "cat", opt = "rareCategoryThreshold", val = "bad"),
    list(var = "num", opt = "showOutliers", val = "yes"),
    list(var = "num", opt = "showDistribution", val = NA),
    list(var = "num", opt = "clinicalValidation", val = "yes"),
    list(var = "num", opt = "var", val = 123)
  )

  for (tc in bad_cases) {
    an <- checkdataClass$new(
      options = checkdataOptions$new(
        var = tc$var,
        showOutliers = TRUE, showDistribution = TRUE,
        showDuplicates = TRUE, showPatterns = TRUE
      ),
      data = d
    )
    an$init()
    o <- an$options$option(tc$opt)
    o$value <- tc$val
    an$run(noThrow = TRUE)
    expect_identical(an$status, "error", info = paste(tc$opt, "=", paste(tc$val, collapse = ",")))
  }

  # HTML sinks must never emit raw tags from column names or factor levels
  xss <- '<img src=x onerror=alert(1)>'
  d_xss <- stats::setNames(
    data.frame(factor(c(rep(xss, 10), "<script>alert(2)</script>", "ok")), check.names = FALSE),
    xss
  )
  an_x <- checkdataClass$new(
    options = checkdataOptions$new(
      var = xss, showOutliers = TRUE, showDistribution = TRUE,
      showDuplicates = TRUE, showPatterns = TRUE, clinicalValidation = TRUE,
      mcarTest = TRUE, showSummary = TRUE, showAbout = TRUE, showCaveats = TRUE
    ),
    data = d_xss
  )
  an_x$run()
  expect_identical(an_x$status, "complete")
  for (html_nm in c("todo", "noOutliers", "naturalSummary", "aboutAnalysis", "caveatsAssumptions")) {
    content <- an_x$results[[html_nm]]$content
    expect_false(grepl("<img |<script>", content), info = html_nm)
  }
  expect_false(grepl("<img |<script>", .native_notice_text(an_x)), info = "native_notices")
  expect_true(grepl("&lt;img ", an_x$results$naturalSummary$content, fixed = TRUE))
})
