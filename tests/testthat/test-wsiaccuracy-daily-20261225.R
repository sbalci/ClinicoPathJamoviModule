run_daily_wsi <- function(d, ...) {
  do.call(ClinicoPath::wsiaccuracy, c(list(data = d, truth = 'truth', predicted = c('m1', 'm2')), list(...)))
}
daily_wsi_fixture <- function() {
  # Model 1 observes an 80:20 cohort, model 2 a 50:20 cohort after missing predictions.
  data.frame(truth = factor(c(rep('A', 80), rep('B', 20))),
             m1 = factor(c(rep('A', 70), rep('B', 10), rep('B', 20))),
             m2 = factor(c(rep(NA, 30), rep('A', 40), rep('B', 10), rep('B', 20))),
             slide = factor(rep(seq_len(20), each = 5)))
}
testthat::test_that('daily plot benchmarks use each model complete-case cohort', {
  d <- daily_wsi_fixture()
  r <- run_daily_wsi(d, benchmarkPlot = TRUE)
  expected <- r$metrics$asDF$maj_baseline
  st <- r$benchmarkPlot$state
  observed <- if (is.null(st$baselines)) rep(st$maj_ref, 2) else st$baselines$maj_baseline
  testthat::expect_equal(expected, c(0.8, 5/7), tolerance = 1e-12)
  testthat::expect_equal(observed, expected, tolerance = 1e-12)
  testthat::expect_equal(st$baselines$model, c('m1','m2'))
  testthat::expect_equal(st$baselines$rnd_baseline, c(0.5,0.5))
})
testthat::test_that('daily clustered rows disclose that NIR p values remain unadjusted', {
  d <- daily_wsi_fixture()
  r <- run_daily_wsi(d, clusterVar = 'slide', bootstrapCI = TRUE, bootstrapSamples = 100)
  testthat::expect_match(r$notices$content, 'NIR test assumes independent observations', fixed = TRUE)
  testthat::expect_match(r$notices$content, 'Do not interpret', fixed = TRUE)
  testthat::expect_match(r$notices$content, 'cluster bootstrap does not adjust', fixed = TRUE)
  r_off <- run_daily_wsi(d, clusterVar = 'slide', nirTest = FALSE)
  testthat::expect_false(grepl('NIR test assumes independent observations', r_off$notices$content, fixed=TRUE))
  d$slide <- factor(seq_len(nrow(d)))
  r_unique <- run_daily_wsi(d, clusterVar = 'slide')
  testthat::expect_false(grepl('NIR test assumes independent observations', r_unique$notices$content, fixed=TRUE))
})
testthat::test_that('daily single-class baseline explanation includes out-of-set prediction exception', {
  d <- data.frame(truth=factor(c('A','A','B','B')), pred=factor(rep('C',4)))
  r <- do.call(ClinicoPath::wsiaccuracy,list(data=d,truth='truth',predicted='pred',showExplanations=TRUE))
  testthat::expect_equal(r$metrics$asDF$bacc, 0)
  testthat::expect_match(r$explanations$content, 'observed reference classes scores exactly 1/K', fixed=TRUE)
  testthat::expect_match(r$explanations$content, 'outside the reference classes scores 0', fixed=TRUE)
})
