test_that("Co-testing separates rare discordances from impossible ones", {
  # With equal marginals q, each discordance has probability q(1-q)(1-phi).
  # The common factor cancels, leaving .009 / (.009 + .144).
  run <- function(phi_d, phi_n = phi_d) {
    cotest(test1_sens = .9, test2_sens = .9, test1_spec = .8, test2_spec = .8,
           prevalence = .1, indep = FALSE, cond_dep_pos = phi_d, cond_dep_neg = phi_n)
  }
  for (phi in c(.5, 1 - 1e-10, 1 - .Machine$double.eps)) {
    result <- run(phi)
    expect_equal(result$cotestResultsTable$asDF$postProb[2:3], rep(1 / 17, 2),
                 tolerance = 1e-12)
    expect_false(.native_notice_has(result, pattern = "is undefined"))
  }
  expect_true(.native_notice_has(run(1 - 1e-10), pattern = "unrounded"))
  exact <- run(1)
  expect_true(all(is.na(exact$cotestResultsTable$asDF$postProb[2:3])))
  expect_true(.native_notice_has(exact, pattern = "is undefined"))
  expect_equal(run(1, .5)$cotestResultsTable$asDF$postProb[2:3], c(0, 0))
  expect_equal(run(.5, 1)$cotestResultsTable$asDF$postProb[2:3], c(1, 1))
})

test_that("Co-testing remains stable near the lower joint probability bound", {
  # Complementary marginal probabilities make both concordant outcomes vanish
  # at phi = -1. Above that bound the same factor cancels in their posteriors.
  run <- function(phi) {
    cotest(test1_sens = .75, test2_sens = .25, test1_spec = .5, test2_spec = .5,
           prevalence = .25, indep = FALSE, cond_dep_pos = phi, cond_dep_neg = phi)
  }
  near <- run(-1 + 1e-10)$cotestResultsTable$asDF
  expect_equal(near$postProb[4:5], c(.2, .2), tolerance = 1e-12)
  expect_true(all(is.na(run(-1)$cotestResultsTable$asDF$postProb[4:5])))
  # With unequal margins, the attainable correlation ends at 1/3.
  bound <- cotest(test1_sens = .75, test2_sens = .25, test1_spec = .25, test2_spec = .75,
                  indep = FALSE, cond_dep_pos = 1 / 3, cond_dep_neg = 1 / 3)
  expect_true(is.na(bound$cotestResultsTable$asDF$postProb[3]))
})
