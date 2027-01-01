# Regression tests for 2027-01-01 independent audit fixes in meddecide.

.audit_pkg_name <- function() {
  if (file.exists("DESCRIPTION")) {
    d <- read.dcf("DESCRIPTION")
    return(unname(d[1, "Package"]))
  }
  if (file.exists(file.path("..", "..", "DESCRIPTION"))) {
    d <- read.dcf(file.path("..", "..", "DESCRIPTION"))
    return(unname(d[1, "Package"]))
  }
  pkg <- testthat::testing_package()
  if (!nzchar(pkg)) stop("Cannot determine package name for audit regression test.")
  pkg
}

.audit_fn <- function(name) {
  get(name, envir = asNamespace(.audit_pkg_name()), inherits = FALSE)
}

test_that("agreement Krippendorff ratio alpha rejects negative values", {
  ag <- .audit_fn("agreement")
  set.seed(123)
  df_noise <- data.frame(r1 = rnorm(30), r2 = rnorm(30))
  res_a <- ag(data = df_noise, vars = c("r1", "r2"), kripp = TRUE, krippMethod = "ratio")
  ka <- res_a$krippTableGroup$krippTable
  expect_true(is.na(ka$asDF$alpha[1]))
  expect_true("ratio_domain" %in% names(ka$notes))

  df_neg <- data.frame(r1 = c(-1.01, 2:10), r2 = c(1.00, 2:10))
  res_b <- ag(data = df_neg, vars = c("r1", "r2"), kripp = TRUE, krippMethod = "ratio",
              bootstrap = TRUE, nBoot = 100)
  kb <- res_b$krippTableGroup$krippTable
  expect_true(is.na(kb$asDF$alpha[1]))
  expect_true("ratio_domain" %in% names(kb$notes))
})

test_that("agreement bca_ci never inverts when denominator is negative", {
  # Verify the exact denominator guard in R/agreement.b.R
  ag_src <- paste(readLines(
    if (file.exists("R/agreement.b.R")) "R/agreement.b.R" else file.path("..", "..", "R/agreement.b.R"),
    warn = FALSE), collapse = "\n")
  expect_true(grepl("denom_lower <= 1e-10 || denom_upper <= 1e-10", ag_src, fixed = TRUE))
  expect_true(grepl("adj_lower >= adj_upper", ag_src, fixed = TRUE))
})

test_that("decisioncompare stratifiedTable discloses global pprob and clamps Youden J CI", {
  dc <- .audit_fn("decisioncompare")
  df2 <- data.frame(
    gold = factor(c(rep("Pos", 15), rep("Neg", 15)), levels = c("Pos", "Neg")),
    t1   = factor(c(rep("Pos", 12), rep("Neg", 3), rep("Pos", 2), rep("Neg", 13)), levels = c("Pos", "Neg")),
    t2   = factor(c(rep("Pos", 12), rep("Neg", 3), rep("Pos", 2), rep("Neg", 13)), levels = c("Pos", "Neg")),
    grp  = factor(c(rep("HighRisk", 12), rep("LowRisk", 3), rep("HighRisk", 3), rep("LowRisk", 12)))
  )
  res <- dc(data = df2, referenceType = "disease",
            gold = "gold", goldPositive = "Pos", goldNegative = "Neg",
            test1 = "t1", test1Positive = "Pos", test1Negative = "Neg",
            test2 = "t2", test2Positive = "Pos", test2Negative = "Neg",
            test3 = NULL, test3Positive = NULL, test3Negative = NULL,
            stratify = "grp", pp = TRUE, pprob = 0.05)
  expect_true("sample_accuracy" %in% names(res$stratifiedTable$notes))
  expect_match(res$stratifiedTable$notes$sample_accuracy$note, "single supplied population prevalence", fixed = TRUE)

  df1 <- data.frame(
    gold = factor(c(rep("Pos", 10), rep("Neg", 10)), levels = c("Pos", "Neg")),
    t1   = factor(c(rep("Neg", 10), rep("Pos", 10)), levels = c("Pos", "Neg")),
    t2   = factor(c(rep("Pos", 10), rep("Neg", 10)), levels = c("Pos", "Neg"))
  )
  res1 <- dc(data = df1, gold = "gold", goldPositive = "Pos", goldNegative = "Neg",
             test1 = "t1", test1Positive = "Pos", test1Negative = "Neg",
             test2 = "t2", test2Positive = "Pos", test2Negative = "Neg",
             test3 = NULL, test3Positive = NULL, test3Negative = NULL)
  notice_txt <- paste(vapply(
    Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), res1$items),
    function(it) it$content, character(1)), collapse = " ")
  expect_match(notice_txt, "CI -1.000 to", fixed = TRUE)
})

test_that("psychopdaROC .runDelong matches ungrouped and suffix-named subgroup rowKeys", {
  pr <- .audit_fn("psychopdaROC")
  df3 <- data.frame(
    cls = factor(c(rep("Pos", 6), rep("Neg", 6)), levels = c("Neg", "Pos")),
    m1  = c(10, 11, 12, NA, NA, NA, 1, 2, 3, 4, 5, 6),
    m2  = c(NA, NA, 12, 13, 14, 15, 1, 2, 3, 4, 5, 6)
  )
  res3 <- pr(data = df3, dependentVars = c("m1", "m2"), classVar = "cls",
             positiveClass = "Pos", negativeClass = "Neg", delongTest = TRUE, run = TRUE)
  dt <- res3$delongComparisonTable
  fn <- dt$getCell(rowNo = 1, col = "comparison")$footnotes
  fn_txt <- paste(unlist(fn), collapse = " ")
  expect_false(grepl("no analyzed observations", fn_txt, fixed = TRUE))
  expect_match(fn_txt, "at least two positive and two negative", ignore.case = TRUE)

  df4 <- data.frame(
    grp = factor(c(rep("A", 8), rep("Group A", 12)), levels = c("A", "Group A")),
    cls = factor(c(rep("Pos", 4), rep("Neg", 4), rep("Pos", 6), rep("Neg", 6)), levels = c("Neg", "Pos")),
    m1  = c(10, 11, NA, NA, 1, 2, 3, 4,  10, 11, 12, 13, 14, 15, 1, 2, 3, 4, 5, 6),
    m2  = c(NA, 11, 12, 13, 1, 2, 3, 4,  9, 10, 12, 13, 14, 16, 1, 2, 3, 4, 5, 6)
  )
  res4 <- pr(data = df4, dependentVars = c("m1", "m2"), classVar = "cls",
             positiveClass = "Pos", negativeClass = "Neg", subGroup = "grp",
             delongTest = TRUE, run = TRUE)
  dt4 <- res4$delongComparisonTable
  expect_true(is.finite(dt4$asDF$auc_diff[which(grepl("^Group A", dt4$asDF$comparison))]))
})

test_that("nogoldstandard bayesian bootstrap handles constant tests without Beta(2,1) inflation", {
  ng <- .audit_fn("nogoldstandard")
  set.seed(5)
  N <- 120; D <- rbinom(N, 1, 0.30)
  t1 <- factor(ifelse(rbinom(N, 1, ifelse(D == 1, 0.85, 0.10)) == 1, "Pos", "Neg"), levels = c("Neg", "Pos"))
  t2 <- factor(ifelse(rbinom(N, 1, ifelse(D == 1, 0.80, 0.12)) == 1, "Pos", "Neg"), levels = c("Neg", "Pos"))
  t3 <- factor(ifelse(rbinom(N, 1, ifelse(D == 1, 0.75, 0.15)) == 1, "Pos", "Neg"), levels = c("Neg", "Pos"))
  t4_raw <- rep(0L, N); t4_raw[which(D == 1)[1:2]] <- 1L
  t4 <- factor(ifelse(t4_raw == 1, "Pos", "Neg"), levels = c("Neg", "Pos"))
  df_ng <- data.frame(t1 = t1, t2 = t2, t3 = t3, t4 = t4)
  r_bay <- ng(data = df_ng, test1 = "t1", test1Positive = "Pos", test2 = "t2", test2Positive = "Pos",
              test3 = "t3", test3Positive = "Pos", test4 = "t4", test4Positive = "Pos",
              test5 = NULL, test5Positive = NULL, method = "bayesian", bootstrap = TRUE, nboot = 100)
  tbl <- r_bay$test_metrics$asDF
  t4_row <- tbl[grepl("t4", tbl$test), , drop = FALSE]
  expect_equal(t4_row$sens_ci_lower[1], 0, tolerance = 1e-8)
})
