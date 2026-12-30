.audit_roc_data <- function(pos = 20, neg = 20) {
  withr::local_seed(1227)
  d <- data.frame(y = factor(rep(c("P", "N"), each = 20)), x = rnorm(40),
                  z = rnorm(40), w = rnorm(40))
  for (idx in list(seq_len(20), 20 + seq_len(20))) {
    n <- if (idx[1] == 1) pos else neg
    if (n == 20) next
    d$x[idx[11:20]] <- NA
    d$z[idx[seq_len(10 - n)]] <- NA
  }
  d
}

.audit_roc <- function(d, vars = c("x", "z"), ...) {
  suppressMessages(do.call(psychopdaROC, list(data = d, dependentVars = vars, classVar = "y",
    positiveClass = "P", negativeClass = "N", delongTest = length(vars) > 1, run = TRUE, ...)))
}

.audit_roc_notices <- function(r) {
  paste(vapply(r$items, function(x) if (inherits(x, "Notice")) x$content else "", ""),
        collapse = " ")
}

test_that("insufficient common class counts omit only the unsupported paired test", {
  for (counts in list(c(20, 0), c(0, 20), c(1, 20), c(20, 1), c(1, 1))) {
    r <- .audit_roc(.audit_roc_data(counts[1], counts[2]))
    expect_equal(nrow(r$aucSummaryTable$asDF), 2L)
    expect_true(all(is.na(r$delongComparisonTable$asDF$p)))   # the pair keeps its row, blank
    expect_match(r$delongComparisonTable$notes$subgroup_skipped$note,
      sprintf("%d positive, %d negative", counts[1], counts[2]))
    expect_equal(unique(r$delongAUCTable$asDF$positive), counts[1])
    expect_true(all(is.na(r$delongAUCTable$asDF$auc)))
    expect_match(.audit_roc_notices(r), "Paired DeLong")
    expect_false(grepl("fallback", .audit_roc_notices(r)))
  }
})

test_that("paired eligibility is specific to the subgroup and recovers on rerun", {
  d <- rbind(transform(.audit_roc_data(20, 1), site = "thin"),
             transform(.audit_roc_data(), site = "full"))
  d$site <- factor(d$site)
  r <- .audit_roc(d, c("x", "z", "w"), subGroup = "site")
  expect_equal(nrow(r$aucSummaryTable$asDF), 6L)
  pairs <- r$delongComparisonTable$asDF
  expect_equal(nrow(pairs), 6L)
  expect_equal(grepl("full", pairs$comparison), !is.na(pairs$p))   # only the usable stratum is tested
  expect_match(r$delongAUCTable$notes$subgroup_skipped$note, "thin (20 positive, 1 negative)", fixed = TRUE)
  option <- r$analysis$options$option("dependentVars")
  option$value <- c("x", "w")
  suppressMessages(r$analysis$run())
  expect_equal(nrow(r$delongComparisonTable$asDF), 2L)
  expect_false(grepl("Paired DeLong", .audit_roc_notices(r)))
  expect_null(r$delongAUCTable$notes$subgroup_skipped)
  expect_false(anyNA(r$delongAUCTable$asDF$auc))
})

test_that("failed full and partial AUC intervals retain points and identify the failure", {
  testthat::local_mocked_bindings(ci.auc = function(...) stop("synthetic failure"),
                                 .package = "pROC")
  d <- .audit_roc_data()
  r <- .audit_roc(d, "x", bootstrapCI = TRUE, partialAUC = TRUE, bootstrapReps = 100)
  tab <- r$bootstrapCITable$asDF
  full <- tab[tab$parameter == "auc", ]
  expect_equal(nrow(full), 1L)
  expect_equal(full$estimate, r$aucSummaryTable$asDF$auc)
  expect_true(all(is.na(c(full$ci_lower, full$ci_upper))))
  expect_true(any(is.finite(tab$ci_lower[tab$parameter != "auc"])))
  part <- r$partialAUCTable$asDF
  expect_true(is.finite(part$pAUC))
  expect_true(all(is.na(c(part$ci_lower, part$ci_upper))))
  expect_match(.audit_roc_notices(r), "full AUC.*x.*synthetic failure")
  expect_match(.audit_roc_notices(r), "raw partial AUC.*x.*synthetic failure")
  off <- .audit_roc(d, "x", partialAUC = TRUE)
  expect_false(grepl("synthetic failure", .audit_roc_notices(off)))
})

test_that("ROC notices show comparisons without markup", {
  r <- .audit_roc(.audit_roc_data(), "x")
  pr <- r$analysis$.__enclos_env__$private
  pr$.setNotice("audit", "Ki<5 and p < 0.05\n<b>marker</b> <LOD")
  expect_identical(r$items$psychopdaROC_audit$content, "Ki<5 and p < 0.05 marker < LOD")
})
