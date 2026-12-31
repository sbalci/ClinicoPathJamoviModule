# A refused run leaves the previous results in place (review guide section 5), for the unpublished
# analyses, which exist only in this repository. The published ones are covered by the
# test-<module>-refused-run-audit.R files, whose helper functions are reused here.
for (e in parse(testthat::test_path("test-jsurvival-refused-run-audit.R")))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && startsWith(as.character(e[[2]]), "refused_run_")) eval(e)

# `good` must show something; every entry of `refused` is list(message, data = , <changed options>).
check_refused <- function(name, data, good, refused, packages = character()) {
  for (p in packages) testthat::skip_if_not_installed(p)
  a <- do.call(refused_run_class(name), c(list(data), good))
  before <- refused_run_snapshot(a$results)
  testthat::expect_gt(refused_run_filled(a), 0, label = paste(name, "results after a good run"))
  for (case in refused) {
    msg <- case[[1]]; case <- case[-1]
    d <- if (is.null(case$data)) data else case$data
    case$data <- NULL
    testthat::expect_error(do.call(refused_run_again, c(list(a, d), case)), msg, info = paste(name, msg))
    testthat::expect_identical(refused_run_snapshot(a$results), before, info = paste(name, msg))
  }
  invisible(a)
}

set.seed(11)
n <- 120
d <- data.frame(id = seq_len(n), g = factor(rep(c("A", "B"), n / 2)), g3 = factor(rep(c("x", "y", "z"), n / 3)),
                y = stats::rnorm(n, 10, 2), x1 = stats::rnorm(n), x2 = stats::rnorm(n), x3 = stats::rnorm(n))
d$time <- round(stats::rexp(n, .05 * exp(.6 * d$x1)) + .2, 2)
d$event <- as.numeric(d$time < stats::quantile(d$time, .7))
none <- d[0, ]
rows <- "no (\\(complete\\) |complete )?rows"

test_that("refused plots keep the previous results", {
  # Two groups and a missing one are two groups.
  check_refused("advancedbarplot", transform(d, g = replace(g, 1, NA)), list(x_var = "g", y_var = "y",
                add_statistics = TRUE, stat_method = "ttest"), list(
    list(rows, data = none),
    list("exactly 2 groups", x_var = "g3", add_statistics = TRUE, stat_method = "ttest")))
  check_refused("basegraphics", d, list(x_var = "x1", y_var = "y"), list(list(rows, data = none)), c("janitor", "labelled"))
  check_refused("economistplots", d, list(y_var = "y", x_var = "g", facet_var = NULL, color_var = NULL),
                list(list(rows, data = none)), c("ggeconodist", "moments"))
  gaps <- d; gaps$y[gaps$g == "A"] <- NA; gaps$g[gaps$g == "B"] <- NA
  check_refused("ggprism", d, list(x_var = "g", y_var = "y"), list(
    list(rows, data = none), list("No complete cases", data = gaps)), "ggprism")
  few <- d; few$x1[-(1:2)] <- NA
  check_refused("jjsyndromicplot", d, list(vars = c("x1", "x2", "x3")), list(
    list(rows, data = none), list("at least 3 complete", data = few)))
  a <- check_refused("variablebiplot", d, list(groupVar = "g", features = c("x1", "x2", "x3"), showLoadings = TRUE,
                     showVarianceExplained = TRUE, showSummary = TRUE), list(
    list("Insufficient complete cases", data = d[1:6, ]), list("unordered factor", features = c("x1", "g3"))), "factoextra")
  refused_run_again(a, d, groupVar = NULL)
  expect_match(a$results$todo$content, "please select")
})

test_that("refused tables and summaries keep the previous results", {
  check_refused("autoeda", d, list(vars = c("y", "g")), list(list(rows, data = none)), "DataExplorer")
  check_refused("desctools", d, list(effect_size_analysis = TRUE, group_var = "g", continuous_var = "y"),
                list(list(rows, data = none)), "DescTools")
  check_refused("enhancedcrosstable", d, list(vars = "g3", by_var = "g"), list(list(rows, data = none)),
                c("crosstable", "janitor", "labelled"))
  check_refused("enhancedtables", d, list(vars = "y", group_var = "g", strata_var = NULL),
                list(list(rows, data = none)), "gt")
  check_refused("missingdata", transform(d, y = replace(y, 1:9, NA)), list(analysis_vars = c("y", "x1")),
                list(list(rows, data = none)), "mice")
  check_refused("reportcat2", d, list(vars = "g"), list(list(rows, data = none)), "gt")
  gone <- transform(d, y = NA_real_)
  a <- check_refused("tinytable", d, list(vars = "y", group_var = NULL), list(
    list(rows, data = none), list("No data available", data = gone)), "tinytable")
  expect_false(a$results$todo$visible)
  check_refused("toolssummary", d, list(vars = c("y", "g"), useSummarytools = FALSE), list(list(rows, data = none)))
  irs <- data.frame(grade = c(0, 2, 3), pct = c(0, 40, 51))
  a <- check_refused("ihcirs", irs, list(intensity = "grade", percent = "pct"),
                     list(list("different columns", percent = "grade")))
  refused_run_again(a, irs, percent = NULL)       # nothing selected: ends normally, so the table is emptied
  expect_equal(a$results$scores$rowCount, 0)
})

test_that("refused models keep the previous results", {
  # The fixed-effect model needs no Stan compilation.
  m <- data.frame(study = letters[1:8], es = c(.2, .3, .1, .5, .4, .25, .35, .15), se = seq(.1, .24, length.out = 8))
  a <- check_refused("bayesianmetaanalysis", m[1:4, ], list(effectSize = "es", standardError = "se", studyId = "study",
                     covariates = NULL, modelType = "fixed_effects", posteriorPredictive = FALSE), list(
    list("Missing values", data = transform(m, es = replace(es, 2, NA))),
    list("must be positive", data = transform(m, se = replace(se, 2, 0)))))
  expect_match(a$results$notices$content, "Few studies")
  refused_run_again(a, m)                         # enough studies: the warning goes away
  expect_false(a$results$notices$visible)
  expect_false(grepl("Few studies", a$results$notices$content))

  lm4 <- data.frame(y = stats::rnorm(80), f = factor(rep(c("a", "b"), 40)), s = factor(rep(1:10, each = 8)))
  lm4$y <- lm4$y + as.numeric(lm4$s) / 3
  a <- check_refused("mixedmodelanova", lm4, list(dependent = "y", fixed_factors = "f", random_factors = "s", covariates = NULL),
    list(list("at least two observed levels", data = transform(lm4, f = factor("a"))),
         list("at least two grouping variables", model_type = "crossed"),
         list("Model fitting failed", data = transform(lm4, y = NA_real_))), c("lme4", "lmerTest"))
  refused_run_again(a, lm4, dependent = NULL)
  expect_equal(a$results$fixed_effects$rowCount, 0)

  check_refused("coxdiagnostics", d, list(time = "time", event = "event", covariates = c("x1", "x2")),
                list(list(rows, data = none)), c("survminer", "janitor", "labelled", "car"))
  late <- transform(d, time = time + .5)
  check_refused("comparingSurvival", d, list(times = "time", status = "event", groups = "g", landmarkTime = 1), list(
    list(rows, data = none), list("must be numeric", times = "g"), list("binary", status = "id"),
    list("negative", data = transform(d, time = -time)), list("at least 2 levels", data = transform(d, g = factor("A"))),
    list("after landmark", data = transform(d, event = 1), landmarkTime = 1000)))
  check_refused("groupedforest", d, list(time_var = "time", event_var = "event", treatment_var = "g", grouping_var = "g3"),
    list(list(rows, data = none), list("No complete cases", data = transform(d, time = NA_real_)),
         list("No valid Cox", data = d[1:9, ])))
  check_refused("adaptivelasso", d, list(time = "time", event = "event", event_level = "1", censor_level = "0",
                predictors = c("x1", "x2", "x3"), cv_folds = 5), list(
    list("must be > 0", lambda_sequence = "single", lambda_single = 0),
    list("lambda_max > lambda_min", lambda_sequence = "custom", lambda_custom_max = .001, lambda_custom_min = 1)), "glmnet")
  set.seed(5); k <- 150
  r <- data.frame(t = stats::runif(k, .5, 9), s = rep(c(1, 0, 1), k / 3), age = stats::runif(k, 50, 80),
                  sex = rep(c("male", "female"), k / 2), yr = 2000)
  check_refused("relativesurvival", r, list(time = "t", status = "s", age = "age", sex = "sex", year = "yr"), list(
    list("minimum of 30", data = r[1:20, ]), list("between 0 and 120", data = transform(r, age = 200)),
    list("Could not map sex", data = transform(r, sex = "?")), list("at least 10 events", data = transform(r, s = 0)),
    list("survexp.fr", ratetable = "fr")), "relsurv")
  st <- transform(d, old = factor(rep(c("I", "II", "III"), n / 3)), new = factor(rep(c("I", "II", "II", "III"), n / 4)))
  a <- check_refused("stagemigration", st, list(oldStage = "old", newStage = "new", survivalTime = "time", event = "event",
                     eventLevel = "1", analysisType = "basic"), list(
    list("validation failed", data = st[0, ]), list("validation failed", data = transform(st, time = -5), enableGuidedMode = TRUE)))
  expect_match(a$results$notices$content, "Analysis complete")
})

test_that("refused calculators keep the previous results", {
  check_refused("classicalSurvivalPower", data.frame(), list(show_formulas = TRUE), list(
    list("shorter than the accrual", study_duration = 5), list("cannot perform", calculation_type = "events")), "gsDesign")
  a <- check_refused("clinicaltrialdesign", data.frame(), list(), list(
    list("McNemar planning is unavailable", test_type = "mcnemar"),
    list("one continuous", test_type = "paired_ttest", interim_analyses = 2)), "pwr")
  refused_run_again(a, data.frame(), test_type = "paired_ttest")     # an accepted paired plan replaces them
  expect_equal(a$results$power_results$rowCount, 2)
  s <- data.frame(t = seq(0, 599.9, .1)); s$abp <- 90 + 10 * sin(s$t); s$mcav <- 60 + 5 * sin(s$t); s$txt <- "a"
  check_refused("clinmon", s, list(time_var = "t", abp = "abp", mcav = "mcav", freq = 10, show_detailed = TRUE), list(
    list(rows, data = s[0, ]), list("must be numeric", time_var = "txt"), list("not numeric", abp = "txt")), "clintools")
})
