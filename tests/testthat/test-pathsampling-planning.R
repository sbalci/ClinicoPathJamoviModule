# Artificial equal-frequency positions yield geometric q = 1/2.
ps_plan_fixture <- function() {
  data.frame(first = rep(1:3, each = 8L), total = 6L)
}

ps_plan_run <- function(d, method = "geometric", ...) {
  pathsampling(data = d, totalSamples = "total", firstDetection = "first",
    analysisContext = "general", estimationMethod = method,
    showBinomialModel = TRUE, showBootstrap = FALSE, maxSamples = 10L, ...)
}

test_that("observed and fitted cumulative distributions remain distinct", {
  r <- ps_plan_run(ps_plan_fixture(), showObsPred = TRUE)
  op <- as.data.frame(r$obsPredTable)
  op <- op[match(1:3, op$nSamples), ]
  expect_equal(op$observed, (1:3) / 3)
  expect_equal(op$predicted, stats::pgeom(0:2, 0.5))
  expect_match(r$notices$content, "not validated population sensitivity")
})

test_that("planning and threshold tables return the smallest adequate integer", {
  targets <- c(.80, .90, .95, .99)
  expected <- c(3, 4, 5, 7)
  for (i in seq_along(targets)) {
    r <- ps_plan_run(ps_plan_fixture(), showSampleSizePlanning = TRUE,
      planningTargetProb = targets[i], planningAssumedQ = 0.5)
    rec <- as.data.frame(r$recommendTable)
    expect_equal(rec$minSamples[match(targets, rec$confidence)], expected)
    plan <- as.data.frame(r$sampleSizePlanningTable)
    n <- expected[i]
    expect_equal(plan$assumedQ, rep(0.5, 2))
    expect_equal(plan$nSamples, rep(n, 2))
    expect_equal(plan$achievedProb, rep(stats::pgeom(n - 1, 0.5), 2))
    b <- as.data.frame(r$binomialTable)
    p <- b$cumProb[match(1:7, b$nSamples)]
    expect_equal(p, stats::pgeom(0:6, 0.5))
    expect_lt(p[n - 1], targets[i])
    expect_gte(p[n], targets[i])
  }
})

test_that("extra follow-up and nondetections do not enter detected-only q", {
  d <- ps_plan_fixture()
  d$total <- d$total + 10L
  d <- rbind(d, data.frame(first = NA_integer_, total = c(3L, 30L)))
  for (method in c("geometric", "auto")) {
    b <- as.data.frame(ps_plan_run(d, method)$binomialTable)
    expect_equal(b$cumProb[b$nSamples == 1], 0.5)
  }
})

test_that("general auto with counts uses the pooled positive fraction", {
  d <- ps_plan_fixture()
  d$positive <- 1L
  for (method in c("auto", "empirical", "geometric")) {
    b <- as.data.frame(ps_plan_run(d, method, positiveCount = "positive")$binomialTable)
    expected <- if (method == "geometric") 0.5 else 1/6
    expect_equal(b$cumProb[b$nSamples == 1], expected)
  }
})
