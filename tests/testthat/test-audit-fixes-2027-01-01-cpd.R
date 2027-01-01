# Regression tests for 2027-01-01 independent audit fixes in ClinicoPathDescriptives.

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

test_that("checkdata distribution table does not duplicate dynamic rows on rerun", {
  opt_cls <- .audit_fn("checkdataOptions")
  ana_cls <- .audit_fn("checkdataClass")
  df_cd <- data.frame(cat = factor(c(rep("A", 95), rep("B", 3), rep("C", 2))))
  opts <- opt_cls$new(var = "cat", showDistribution = TRUE, showPatterns = FALSE)
  an <- ana_cls$new(options = opts, data = df_cd)
  an$init(); an$run()
  expect_equal(an$results$distribution$rowCount, 5L)

  an$run()
  expect_equal(an$results$distribution$rowCount, 5L)
  expect_no_error(df <- an$results$distribution$asDF)
  expect_equal(nrow(df), 5L)
})

test_that("vartree handles summaryvar named Pattern or Sequence in pattern/sequence mode", {
  vt <- .audit_fn("vartree")
  df_vt <- data.frame(
    Grade = factor(c("G1", "G1", "G2", "G2", "G1", "G2")),
    Sex = factor(c("M", "F", "M", "F", "M", "F")),
    Pattern = c(10, 20, 30, 40, 50, 60),
    Sequence = c(1, 2, 3, 4, 5, 6)
  )
  expect_no_error(vt(
    data = df_vt, vars = c("Grade", "Sex"), summaryvar = "Pattern",
    pattern = TRUE,
    percvarLevel = NULL, pruneLevel1 = NULL, pruneLevel2 = NULL,
    followLevel1 = NULL, followLevel2 = NULL
  ))
  expect_no_error(vt(
    data = df_vt, vars = c("Grade", "Sex"), summaryvar = "Sequence",
    sequence = TRUE,
    percvarLevel = NULL, pruneLevel1 = NULL, pruneLevel2 = NULL,
    followLevel1 = NULL, followLevel2 = NULL
  ))
})
