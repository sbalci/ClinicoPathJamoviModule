test_that("decisioncombine reports observed minority classes in both prevalence messages", {
  for (positive in c(1L, 2499L)) {
    d <- data.frame(
      ref = factor(rep(c("Y", "N"), c(positive, 2500L - positive))),
      assay = factor(rep(c("Y", "N"), 1250L))
    )
    fit <- decisioncombine(
      data = d, gold = "ref", goldPositive = "Y", test1 = "assay",
      test1Positive = "Y", test2Positive = NULL, test3Positive = NULL
    )
    expect_equal(fit$combinationTable$asDF$prevalence, positive / 2500)
    shown <- if (positive == 1L) "0.04" else "99.96"
    expect_match(.native_notice_text(fit), paste0("analysis: ", shown, "%"), fixed = TRUE)
    expect_match(fit$combinationTable$notes$ppv_npv$note,
                 paste0("prevalence of ", shown, "%"), fixed = TRUE)
  }
})
