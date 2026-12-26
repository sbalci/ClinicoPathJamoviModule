local({
  pkg <- if (file.exists("../../DESCRIPTION")) {
    read.dcf("../../DESCRIPTION", "Package")[[1]]
  } else if (file.exists("DESCRIPTION")) {
    read.dcf("DESCRIPTION", "Package")[[1]]
  } else {
    testthat::testing_package()
  }
  pa <- get("pathagreement", envir = asNamespace(pkg), inherits = FALSE)

  ratings <- function(labels) {
    grade <- function(x) ordered(labels[x], levels = labels)
    data.frame(
      x = grade(c(1, 1, 1, 2, 2, 2, 3, 3, 3, 3)),
      y = grade(c(1, 1, 2, 2, 2, 3, 3, 3, 3, 1)),
      z = grade(c(1, 1, 1, 2, 2, 2, 3, 3, 2, 1))
    )
  }

  test_that("agreement coefficients and intervals preserve exact labels", {
    run <- function(labels, exact) {
      pa(ratings(labels), vars = c("x", "y", "z"), gwetAC = TRUE, pabak = TRUE,
         fleissCI = TRUE, exct = exact)
    }
    for (exact in c(FALSE, TRUE)) {
      control <- run(c("X", "Y", "Z"), exact)
      for (labels in list(c("A", "a", "B"), c("A", "B ", "C"))) {
        result <- run(labels, exact)
        # 22 of 30 pairs agree, with 10 ratings per category. Both AC1 and
        # Brennan-Prediger have chance agreement of 1/3 on this balanced grid.
        expect_equal(result$pabakTable$asDF$value, 22 / 30)
        expect_equal(result$pabakTable$asDF$adjusted_kappa, 0.6)
        expect_equal(result$gwetACTable$asDF$value, c(0.60, 0.64))
        expect_equal(result$gwetACTable$asDF, control$gwetACTable$asDF)
        expect_equal(result$kappaTable$asDF, control$kappaTable$asDF)
      }
    }
  })

  test_that("a tied overall mode cannot resolve individual ties", {
    d <- data.frame(a = factor(c("Y", "N", "Y", "N")), b = factor(c("Y", "N", "N", "Y")),
                    c = factor(c("N", "Y", "Y", "N")), d = factor(c("N", "Y", "N", "Y")))
    run <- function(d) {
      pa(d, vars = names(d), consensus = TRUE, tie_breaking = "global_mode",
         show_consensus_table = TRUE)
    }
    expect_equal(run(d)$consensusTable$asDF$agreement_level, rep("Tie", 4))
    d[1, ] <- "Y"
    expect_equal(run(d)$consensusTable$asDF$consensus_score, rep("Y", 4))
  })

  test_that("the same reader cannot be selected twice for standard agreement", {
    d <- ratings(c("A", "B", "C"))
    expect_error(pa(d, vars = c("x", "x")), "distinct reader columns")
  })

  test_that("binary macro notes respect the observed reader labels and reference role", {
    d <- ratings(c("Negative", "Positive", "Indeterminate"))
    d$ref <- factor(rep(c("Negative", "Positive"), c(3, 7)))
    run <- function(d, role) {
      pa(d, vars = c("x", "y", "z"), referenceStandard = "ref", referenceType = role,
         pathologyContext = TRUE)$diagnosticAccuracyTable
    }
    other <- run(d, "consensus")
    expect_false(isTRUE(all.equal(other$asDF$sensitivity, other$asDF$specificity)))
    expect_match(other$notes$binary_macro$note, "outside the two reference categories")
    expect_false(grepl("balanced accuracy", other$notes$binary_macro$note))
    for (v in c("x", "y", "z")) d[[v]][d[[v]] == "Indeterminate"] <- "Positive"
    comparator <- run(d, "consensus")
    expect_equal(comparator$asDF$sensitivity, comparator$asDF$specificity)
    expect_match(comparator$notes$binary_macro$note, "PPA")
    expect_match(run(d, "disease")$notes$binary_macro$note, "balanced accuracy")
  })

  test_that("pairwise agreement may equal unanimity with three raters", {
    d <- ratings(c("A", "B", "C"))
    d$z <- d$y <- d$x
    res <- pa(d, vars = names(d), pabak = TRUE)
    expect_equal(res$overviewTable$asDF$overall_agreement / 100, res$pabakTable$asDF$value)
    expect_false(grepl("is higher whenever", res$overviewTable$notes$complete$note))
  })

  test_that("alpha compares within-case disagreements to distinct pooled ratings", {
    # Independent pair enumeration on a small panel. A case with m readings
    # contributes weight m. A singleton contributes no pair and no marginal.
    expected <- function(d, method) {
      m <- sapply(d, as.integer)
      m <- m[rowSums(!is.na(m)) >= 2, , drop = FALSE]
      pool <- as.numeric(stats::na.omit(as.vector(m)))
      counts <- tabulate(pool)
      mids <- cumsum(counts) - counts / 2
      loss <- function(x) {
        pairs <- utils::combn(x[!is.na(x)], 2)
        a <- pairs[1, ]
        b <- pairs[2, ]
        mean(switch(method,
          nominal = a != b,
          ordinal = (mids[a] - mids[b])^2,
          interval = (a - b)^2,
          ratio = ((a - b) / (a + b))^2
        ))
      }
      1 - stats::weighted.mean(apply(m, 1, loss), rowSums(!is.na(m))) / loss(pool)
    }
    run <- function(d, method) {
      pa(d, vars = c("x", "y", "z"), kripp = TRUE, multiraterMethod = "krippendorff",
         krippMethod = method)
    }
    full <- partial <- ratings(as.character(1:3))
    partial$z[c(1, 5)] <- NA
    partial$y[1] <- NA
    for (d in list(full, partial)) {
      for (method in c("nominal", "ordinal", "interval", "ratio")) {
        res <- run(d, method)
        truth <- expected(d, method)
        expect_equal(res$krippTable$asDF$alpha, truth, tolerance = 1e-10)
        expect_equal(res$kappaTable$asDF$kappa, truth, tolerance = 1e-10)
      }
    }
    full$z <- full$y <- full$x
    expect_equal(run(full, "ordinal")$krippTable$asDF$alpha, 1)
    # A second grade occurs only on a singleton. Chance disagreement is zero.
    full[2:10, ] <- "1"
    full[1, ] <- c("2", NA, NA)
    expect_true(is.na(run(full, "nominal")$krippTable$asDF$alpha))
  })

  test_that("explicit NA levels count as missing ratings and references", {
    d <- ratings(c("Negative", "Positive", "NA"))
    d$ref <- d$x
    d[1, ] <- NA
    d$y[3] <- d$ref[4] <- NA
    run <- function(d) {
      pa(d, vars = c("x", "y", "z"), referenceStandard = "ref", kripp = TRUE,
         krippMethod = "ordinal", gwetAC = TRUE, pabak = TRUE, pairwiseAnalysis = TRUE,
         pathologyContext = TRUE, consensus = TRUE, show_consensus_table = TRUE)
    }
    control <- run(d)
    restored <- run(data.frame(lapply(d, addNA)))
    expect_equal(restored$overviewTable$asDF$cases, 8)
    expect_equal(restored$overviewTable$asDF$categories, 3)
    for (item in c("overviewTable", "krippTable", "kappaTable", "gwetACTable", "pabakTable",
                   "pairwiseTable", "diagnosticAccuracyTable", "consensusTable"))
      expect_equal(restored[[item]]$asDF, control[[item]]$asDF)
  })
})
