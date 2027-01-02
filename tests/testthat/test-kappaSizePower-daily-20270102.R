# Rational Dirichlet-multinomial cell probabilities and normal-tail inversion give
# unrounded N = 4395262927.94662; both category orders must round up to 4395262928.
# Exact expected fraction is retained in the daily rational-adjudication artifact.
test_that('KP02 close kappa alternatives preserve exact integer rounding under category reversal', {
  for (props in c('0.97,0.02,0.01', '0.01,0.02,0.97')) {
    r <- ClinicoPath::kappaSizePower(outcome='3', props=props, raters='4',
      kappa0=.4, kappa1=.4001, alpha=.01, power=.9)
    expect_equal(as.numeric(r$resultTable$asDF$n), 4395262928, tolerance=0)
  }
})
