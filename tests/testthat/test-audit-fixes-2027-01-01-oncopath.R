# Regression tests for 2027-01-01 independent audit fixes in OncoPath.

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

test_that("pathagreement diagnosticAccuracyTable stores [0, 1] proportions for format: pc", {
  pa <- .audit_fn("pathagreement")
  n <- 40
  gold <- factor(rep(c("Benign", "Atypical", "Malignant"), length.out = n))
  r1 <- gold; r1[1:4] <- "Benign"
  r2 <- gold; r2[5:10] <- "Malignant"
  r3 <- gold; r3[11:14] <- "Atypical"
  df <- data.frame(R1 = r1, R2 = r2, R3 = r3, Gold = gold)
  res <- pa(data = df, vars = c("R1", "R2", "R3"),
            pathologyContext = TRUE, referenceStandard = "Gold")
  acc_df <- res$diagnosticAccuracyTable$asDF
  expect_equal(acc_df$accuracy[1], mean(r1 == gold), tolerance = 1e-8)
  expect_true(all(acc_df$accuracy >= 0 & acc_df$accuracy <= 1))
  expect_true(all(acc_df$sensitivity >= 0 & acc_df$sensitivity <= 1))
  expect_true(all(acc_df$specificity >= 0 & acc_df$specificity <= 1))
  expect_true(all(acc_df$ppv >= 0 & acc_df$ppv <= 1))
  expect_true(all(acc_df$npv >= 0 & acc_df$npv <= 1))
})

test_that("pathagreement characteristicAssociations drops all-NA cluster columns", {
  pa <- .audit_fn("pathagreement")
  meta_df2 <- data.frame(
    cid = c("META_institution", paste0("Case", 1:20)),
    R1 = factor(c("Acad", rep(c("Benign", "Malignant"), 10))),
    R2 = factor(c("Comm", rep(c("Benign", "Malignant"), 10))),
    R3 = factor(c(NA,     rep(c("Malignant", "Benign"), 10)))
  )
  r_m2 <- pa(data = meta_df2, vars = c("R1", "R2", "R3"), caseID = "cid",
             useMetadataRows = TRUE, performClustering = TRUE,
             nStyleGroups = 2, autoSelectGroups = FALSE,
             raterCharacteristics = TRUE)
  assoc2 <- r_m2$characteristicAssociations$asDF
  expect_true(all(is.na(assoc2$p_value)))
  expect_true(all(is.na(assoc2$effect_size)))

  meta_df3 <- data.frame(
    cid = c("META_institution", paste0("Case", 1:20)),
    R1 = factor(c("Acad", rep(c("Benign", "Malignant"), 10))),
    R2 = factor(c("Acad", rep(c("Benign", "Malignant"), 9), "Malignant", "Malignant")),
    R3 = factor(c("Comm", rep(c("Benign", "Malignant"), 8), "Malignant", "Benign", "Malignant", "Benign")),
    R4 = factor(c(NA,     rep(c("Benign", "Malignant"), 7), "Malignant", "Benign", "Malignant", "Benign", "Malignant", "Benign"))
  )
  r_m3 <- pa(data = meta_df3, vars = c("R1", "R2", "R3", "R4"), caseID = "cid",
             useMetadataRows = TRUE, performClustering = TRUE,
             raterCharacteristics = TRUE)
  assoc3 <- r_m3$characteristicAssociations$asDF
  expect_true(is.finite(assoc3$effect_size[1]))
  expect_equal(assoc3$effect_size[1], 1, tolerance = 1e-8)
})
