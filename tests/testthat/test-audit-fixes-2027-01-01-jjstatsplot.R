# Regression tests for 2027-01-01 independent audit fixes in jjstatsplot.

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

test_that("statsplot2 withholds rank-biserial sign flip on constant negative paired differences", {
  sp2 <- .audit_fn("statsplot2")
  dD <- data.frame(
    id   = factor(rep(1:15, each = 2)),
    time = factor(rep(c("Pre", "Post"), 15), levels = c("Pre", "Post")),
    val  = c(rbind(1:15, (1:15) + 5))
  )
  res <- sp2(data = dD, dep = "val", group = "time",
             direction = "repeated", subjectID = "id",
             distribution = "np", showSummary = TRUE)
  summary_txt <- gsub("<[^>]+>", " ", res$summary$content)
  expect_false(grepl("r \\(rank biserial\\) = 1", summary_txt))
})

test_that("statsplot2 does not double-adjust Games-Howell pairwise p-values", {
  sp2_opt <- .audit_fn("statsplot2Options")
  sp2_cls <- .audit_fn("statsplot2Class")
  set.seed(42)
  d3 <- data.frame(
    g = factor(rep(c("A", "B", "C"), each = 20)),
    y = c(rnorm(20, 0, 1), rnorm(20, 2, 1), rnorm(20, 4, 1))
  )
  o <- sp2_opt$new(dep = "y", group = "g", distribution = "p")
  a <- sp2_cls$new(options = o, data = d3)
  a$init(); a$run()
  p <- a$.__enclos_env__$private$.cached_plot
  expect_true(inherits(p, "gg"))
  sig_idx <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomSignif"), logical(1)))
  expect_true(length(sig_idx) >= 1L)
  ann <- paste(p$layers[[sig_idx[1]]]$stat_params$annotations, collapse = " ")
  expect_true(grepl("GH-adj.", ann, fixed = TRUE))
  expect_false(grepl("Holm-adj", ann, fixed = TRUE))
})

test_that("statsplot2 grouped repeated nonparametric drops unused factor subject levels", {
  sp2 <- .audit_fn("statsplot2")
  set.seed(3)
  d_rg <- data.frame(
    id    = factor(rep(1:20, each = 3)),
    visit = factor(rep(c("V1", "V2", "V3"), 20), levels = c("V1", "V2", "V3")),
    arm   = factor(rep(c("Drug", "Placebo"), each = 30)),
    val   = rnorm(60, 10, 2) + rep(c(0, 2, 4), 20)
  )
  res <- sp2(data = d_rg, dep = "val", group = "visit", grvar = "arm",
             direction = "repeated", subjectID = "id",
             distribution = "np", showSummary = TRUE)
  summary_txt <- gsub("<[^>]+>", " ", res$summary$content)
  expect_true(grepl("Friedman", summary_txt, ignore.case = TRUE))
  expect_false(grepl("could not be computed", summary_txt, fixed = TRUE))
})

test_that("statsplot2 clamps Wilcox-Tian xi CI to [0, 1]", {
  sp2 <- .audit_fn("statsplot2")
  set.seed(2)
  d_xi <- data.frame(
    g = factor(rep(c("A", "B", "C"), c(10, 10, 10))),
    y = c(rnorm(10, 0, 1), rnorm(10, 3, 1), rnorm(10, 7, 1))
  )
  res <- sp2(data = d_xi, dep = "y", group = "g",
             distribution = "r", showSummary = TRUE)
  summary_txt <- gsub("<[^>]+>", " ", res$summary$content)
  expect_false(grepl("to 1\\.0[1-9]|to 1\\.[1-9]", summary_txt))
})

test_that("statsplot2 recovers valid Friedman test when Kendall W equals 1", {
  sp2 <- .audit_fn("statsplot2")
  dS3 <- data.frame(
    id    = factor(rep(1:10, each = 3)),
    visit = factor(rep(c("V1", "V2", "V3"), 10), levels = c("V1", "V2", "V3")),
    val   = c(rbind(1:10, (1:10) + 2, (1:10) + 5))
  )
  res <- sp2(data = dS3, dep = "val", group = "visit",
             direction = "repeated", subjectID = "id",
             distribution = "np", showSummary = TRUE)
  summary_txt <- gsub("<[^>]+>", " ", res$summary$content)
  expect_true(grepl("Friedman", summary_txt, ignore.case = TRUE))
  expect_true(grepl("20", summary_txt, fixed = TRUE))
  expect_false(grepl("could not be computed", summary_txt, fixed = TRUE))
})

test_that("jjwithinstats never falls back to 95% NA CI on tied paired differences", {
  jjw_opt <- .audit_fn("jjwithinstatsOptions")
  jjw_cls <- .audit_fn("jjwithinstatsClass")
  dC <- data.frame(
    T1 = c(1,1,1,1,1,1,1,2,3,4,5,6),
    T2 = c(1,1,1,1,1,1,1,1,2,3,4,5)
  )
  o <- jjw_opt$new(dep1 = "T1", dep2 = "T2", typestatistics = "robust",
                   conflevel = 0.90, resultssubtitle = TRUE)
  a <- jjw_cls$new(options = o, data = dC)
  a$init(); a$run()
  cache <- a$.__enclos_env__$private$.subtitle_cache
  sub_txt <- if (is.null(cache$expr)) "" else paste(deparse(cache$expr), collapse = " ")
  expect_false(grepl('"95%"', sub_txt, fixed = TRUE) && grepl('"NA"', sub_txt, fixed = TRUE))
})
