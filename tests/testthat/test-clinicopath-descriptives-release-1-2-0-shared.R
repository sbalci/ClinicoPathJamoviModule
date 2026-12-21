# Release 1.2.0: defects in code shared by several analyses.
# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)
.rel_notices <- function(results) {
  items <- results$.__enclos_env__$private$.items
  paste(unlist(lapply(items, function(i) if (inherits(i, "Notice")) i$content)), collapse = "\n")
}

test_that(".fmt fills placeholders whose names contain an underscore", {
  fmt <- .rel_get(".fmt")
  # jmvcore::format() leaves "{min_mean}" in the text as typed; .fmt must not.
  expect_identical(fmt("|mean| < {min_mean}", min_mean = "0.010"), "|mean| < 0.010")
  expect_identical(fmt("{n_out} of {total} and {n_out} again", n_out = 3, total = 10), "3 of 10 and 3 again")
  # a value that looks like another placeholder is display text, not markup
  expect_identical(fmt("a {x_y} b {z}", x_y = "{z}", z = 2), "a (z) b 2")
  # underscore-free calls are unchanged
  expect_identical(fmt("{a} and {b}", a = "x", b = "y"), jmvcore::format("{a} and {b}", a = "x", b = "y"))
})

test_that("no shipped sentence shows a raw {under_score} placeholder", {
  set.seed(11)
  # checkdata: small-mean variable (CV suppressed) and the CV note under Distribution
  cd <- function(data, var, ...) {
    a <- .rel_get("checkdataClass")$new(options = .rel_get("checkdataOptions")$new(var = var, ...), data = data)
    a$run(); a$results
  }
  small <- cd(data.frame(VAF = runif(80, 0, 0.012)), "VAF")$qualityText$content
  expect_match(small, "CV suppressed: |mean| < 0.010", fixed = TRUE)
  age <- cd(data.frame(Age = round(rnorm(80, 60, 10))), "Age", showDistribution = TRUE)$qualityText$content
  expect_match(age, "Suppressed when |mean| < 0.010", fixed = TRUE)
  expect_false(grepl("\\{[a-z]+_[a-z_]+\\}", paste(small, age)))

  # alluvial: rows missing both a plotted variable and the weight
  d <- data.frame(a = factor(sample(c("x", "y"), 60, TRUE)), b = factor(sample(c("p", "q"), 60, TRUE)), w = runif(60, 1, 2))
  d$w[1:4] <- NA; d$a[c(1, 2, 10)] <- NA
  r <- .rel_get("alluvial")(data = d, vars = c("a", "b"), weight = "w", engine = "ggalluvial")
  txt <- paste(unlist(lapply(r$.__enclos_env__$private$.items, function(i)
    if (inherits(i, c("Html", "Preformatted", "Notice"))) i$content)), collapse = "\n")
  expect_false(grepl("\\{[a-z]+_[a-z_]+\\}", txt))
  expect_match(txt, "Rows removed for having no value for the weight variable 'w': 4 (also missing a plotted variable: 2)", fixed = TRUE)
})
