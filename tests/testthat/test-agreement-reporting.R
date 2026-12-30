# Coverage differs between the observed and chance terms of generalized kappa.
agreement_sparse_panel <- function() {
  # Observed agreement is 1/3. Across all cases the positive share is 1/15.
  # 1 - (1 - 1/3) / (2 * (1/15) * (14/15)) = -4.357... .
  data.frame(
    A = factor(c(rep(c(1, 0, 0), 4), rep(0, 48))),
    B = factor(c(rep(c(0, 1, 0), 4), rep(NA, 48))),
    C = factor(c(rep(c(0, 0, 1), 4), rep(NA, 48)))
  )
}

test_that("incompatible rater coverage cannot produce a reversed interval or clinical verdict", {
  d <- agreement_sparse_panel()
  a <- agreement_run(d, vars = names(d), showSummary = TRUE)
  tbl <- a$results$irrtable
  x <- tbl$asDF
  expect_equal(x$subjects, 60)
  expect_equal(x$peragree, 0)
  expect_true(all(is.na(x[c("kappa", "ci_lower", "ci_upper", "z", "p")])))
  expect_match(agreement_notes(tbl)["coverage"], "outside", fixed = TRUE)
  expect_false("ci_method" %in% names(tbl$notes))
  expect_false(grepl("worse than chance|put that range", a$results$summary$content))
  # A complete-case subset still has a legitimate negative kappa.
  pr <- a$.__enclos_env__$private
  pr$.data <- d[1:12, ]
  pr$.run()
  expect_equal(tbl$asDF$kappa, -0.5, tolerance = 1e-10)
  expect_false("coverage" %in% names(tbl$notes))
  pr$.data <- d
  pr$.run()
  expect_true(is.na(tbl$asDF$kappa))
  expect_true("coverage" %in% names(tbl$notes))
})

test_that("subgroup and institution calculations distinguish coverage from constant ratings", {
  d <- agreement_sparse_panel()
  d <- rbind(d, d[1:12, ])
  d$site <- factor(rep(c("Sparse", "Full"), c(60, 12)))
  res <- agreement_run(d, vars = c("A", "B", "C"),
    agreementBySubgroup = TRUE, subgroupVariable = "site",
    hierarchicalKappa = TRUE, clusterVariable = "site")$results
  sub <- res$subgroupAgreementTable
  cl <- res$hierarchicalGroup$clusterSpecificTable
  expect_true(is.na(sub$asDF$agreement_stat[sub$asDF$subgroup == "Sparse"]))
  expect_true(is.na(cl$asDF$kappa[cl$asDF$cluster == "Sparse"]))
  expect_equal(sub$asDF$agreement_stat[sub$asDF$subgroup == "Full"], -0.5)
  expect_equal(cl$asDF$kappa[cl$asDF$cluster == "Full"], -0.5)
  expect_true("coverage" %in% names(sub$notes))
  expect_true("coverage" %in% names(cl$notes))
  expect_false("one_category" %in% names(sub$notes))
  expect_false("undefined" %in% names(cl$notes))
  expect_true(is.na(res$hierarchicalGroup$hierarchicalOverallTable$asDF$overall_kappa))
})

test_that("a negative sample kappa alone does not establish systematic disagreement", {
  d <- data.frame(A = factor(rep(0:1, each = 100)),
                  B = factor(rep(c(0, 1, 0, 1), c(49, 51, 51, 49))))
  res <- agreement_run(d, vars = names(d), showSummary = TRUE)$results
  expect_equal(res$irrtable$asDF$kappa, -0.02)
  expect_gt(res$irrtable$asDF$p, 0.7)
  expect_gt(res$irrtable$asDF$ci_upper, 0)
  expect_false(grepl("their disagreements are systematic", res$summary$content, fixed = TRUE))
  expect_match(res$summary$content, "sampling variation", fixed = TRUE)
})

test_that("omitting an unused middle grade can lower weighted kappa", {
  ord <- function(z) ordered(rep(z, c(40, 10, 10, 20, 20)), levels = LETTERS[1:4])
  d <- data.frame(A = ord(c("A", "C", "D", "C", "D")), B = ord(c("A", "C", "D", "D", "C")))
  tab <- agreement_run(d, vars = names(d), wght = "equal", kappaCIMethod = "fisherz")$results$irrtable
  # Linear-weighted kappa = 1 - observed distance / independent-pair distance.
  expect_equal(tab$asDF$kappa, 1 - 0.4 / 0.90)
  expect_lt(tab$asDF$kappa, 1 - 0.4 / 1.38)
  expect_match(agreement_notes(tab)[["weight_scale"]], "higher or lower")
  expect_match(agreement_notes(tab)[["ci_method"]], "inverse hyperbolic tangent")
})

test_that("a repeated variable cannot act as another rater within a panel", {
  d <- data.frame(A = factor(rep(0:1, 10)), B = factor(rep(c(0, 0, 1, 1), 5)))
  expect_error(agreement_run(d, vars = c("A", "A")), "only once")
  expect_error(agreement_run(d, vars = c("A", "B", "A")), "only once")
  res <- agreement_run(d, vars = names(d), pairedAgreementTest = TRUE,
    conditionBVars = c("B", "B"), pairedBootN = 500L)$results
  expect_equal(res$irrtable$asDF$kappa, 0)
  tbl <- res$pairedAgreementGroup$pairedAgreementTable
  expect_equal(tbl$rowCount, 0)
  expect_match(agreement_subanalysis_notice(tbl), "only once")
})

test_that("the two-rater null test retains a small representable tail probability", {
  d <- data.frame(A = factor(rep(0:1, 50)), B = factor(rep(0:1, 50)))
  x <- agreement_run(d, vars = names(d))$results$irrtable$asDF
  expect_equal(x$z, 10)
  expect_gt(x$p, 0)
  expect_equal(x$p / stats::pchisq(100, df = 1, lower.tail = FALSE), 1)
})

test_that("bootstrap cannot reintroduce a withheld kappa", {
  d <- agreement_sparse_panel()
  a <- agreement_run(d, vars = names(d), bootstrapCI = TRUE, nBoot = 100L, seed = 97L)
  tbl <- a$results$advancedGroup$bootstrapCITable
  expect_true("coverage" %in% names(tbl$notes))
  expect_true(agreement_blank_row(tbl, "kappa", "metric"))   # the row stays, without a value
  expect_match(paste(tbl$getCell(rowKey = "kappa", "estimate")$footnotes, collapse = " "), "see the note")
  expect_true("pct_agreement" %in% unlist(tbl$rowKeys))
})
