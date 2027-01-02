test_that("tiny odds ratios are distinguished from ordinary limits rounded to zero", {
  path <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(path)) read.dcf(path, fields = "Package")[1, 1] else
    testthat::testing_package()
  if (length(package) != 1L || is.na(package) || !nzchar(package)) stop("Missing package context")
  run <- getExportedValue(package, "oddsratio")

  set.seed(151)
  d <- data.frame(frac = runif(300, 0, 0.1), age = rnorm(300))
  d$y <- factor(rbinom(300, 1, plogis(3 - 60 * d$frac)))
  fit <- stats::glm(y ~ frac + age, data = d, family = stats::binomial())
  ci <- exp(suppressMessages(stats::confint(fit, parm = "frac")))
  expect_lt(max(ci), 1e-12)
  expect_gt(min(ci)^(1 / 10), 1e-12)
  expect_lt(max(ci)^(1 / 10), 0.005)
  analyse <- function(x, firth = FALSE) {
    run(data = x, outcome = "y", explanatory = c("frac", "age"),
        outcomeLevel = "1", outcomeNegativeLevel = "0", predictorLevel = NULL,
        predictorNegativeLevel = NULL, usePenalized = firth, combinedText = TRUE)
  }

  for (firth in c(FALSE, TRUE)) {
    extreme <- analyse(d, firth)
    ordinary <- analyse(transform(d, frac = 10 * frac), firth)
    for (col in c("OR_univariable", "OR_multivariable")) {
      expect_identical(extreme$fittedTable$asDF[[col]][1], "too extreme to print")
      expect_false(ordinary$fittedTable$asDF[[col]][1] == "too extreme to print")
      expect_identical(extreme$fittedTable$asDF[[col]][2], ordinary$fittedTable$asDF[[col]][2])
    }
    for (col in c("uni_or", "uni_lower", "uni_upper", "multi_or", "multi_lower", "multi_upper")) {
      expect_identical(extreme$fittedTable$getCell(rowNo = 1, col = col)$value, "")
      expect_true(is.finite(ordinary$fittedTable$asDF[[col]][1]))
    }
    if (!firth) {
      expect_identical(extreme$plot$state$excludedFitIds, jmvcore::toB64("frac"))
      expect_identical(extreme$plot$state$extremeLabels, "frac")
      expect_length(ordinary$plot$state$excludedFitIds, 0L)
    }
  }
})
