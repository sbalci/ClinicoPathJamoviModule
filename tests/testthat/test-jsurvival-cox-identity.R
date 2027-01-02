.cox_identity_ns <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  stopifnot(length(package) == 1L, !is.na(package), nzchar(package))
  asNamespace(package)
}

.cox_identity_data <- function() {
  withr::local_seed(731)
  n <- 300L
  stage <- factor(sample(1:3, n, TRUE))
  stage2 <- stats::rnorm(n)
  bio <- stats::rnorm(n)
  time <- stats::rexp(n, .02 * exp((stage == 2) * .8 - .95 * stage2 + .1 * bio))
  status <- stats::rbinom(n, 1, .7)
  data.frame(stage, stage2, bio, time, status)
}

.cox_identity_fit <- function(d, continuous, terms = NULL) {
  fit <- get("multisurvival", .cox_identity_ns(), inherits = FALSE)
  do.call(fit, list(
    data = d, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL, explanatory = "stage",
    contexpl = continuous, interactions = terms, ac = TRUE, adjexplanatory = "stage",
    ac_summary = TRUE, showSummaries = TRUE, combinedText = TRUE
  ))
}

test_that("factor contrast and continuous variable with the same coefficient name stay distinct", {
  d <- .cox_identity_data()
  reference <- survival::coxph(survival::Surv(time, status) ~ stage + stage2 + bio, d)
  interval <- function(fit, i) {
    ci <- summary(fit)$conf.int[i, c(1, 3, 4)]
    sprintf("%.2f (%.2f-%.2f", ci[1], ci[2], ci[3])
  }
  single <- survival::coxph(survival::Surv(time, status) ~ stage2, d)
  expect_identical(names(stats::coef(reference))[c(1, 3)], c("stage2", "stage2"))
  for (x in list(c("stage2", "bio"), c("bio", "stage2"))) {
    result <- .cox_identity_fit(d, x)
    tab <- result$fittedTable$asDF
    expect_equal(nrow(tab), 5)
    i <- which(tab$variable == "stage2")
    expect_length(i, 1)
    expect_true(all(startsWith(tab$HR_univariable[i], interval(single, 1))))
    expect_true(all(startsWith(tab$HR_multivariable[i], interval(reference, 3))))
    expect_true(startsWith(tab$HR_multivariable[2], interval(reference, 1)))
    adj <- result$adjustedCoxTable$asDF
    expect_true(startsWith(adj$HR[startsWith(adj$Variable, "stage2 ")], interval(reference, 3)))
  }
  result <- .cox_identity_fit(d, c("stage2", "bio"), list(c("stage", "bio")))
  tab <- result$fittedTable$asDF
  expect_equal(nrow(tab), 7)
  labels <- tab$variable[which(tab$level == "Interaction")]
  expect_length(labels, 2)
  expect_true(all(grepl("stage", labels) & grepl("bio", labels)))
  expect_true(all(grepl("stage", result$interactionTest$asDF$term)))
})

test_that("interaction components preserve literal labels and never resolve to internal columns", {
  d <- .cox_identity_data()
  names(d)[2] <- "marker"
  ref <- survival::coxph(survival::Surv(time, status) ~ stage + marker + bio + marker:bio, d)
  expected <- unname(summary(ref)$coefficients[5, c("exp(coef)", "Pr(>|z|)")])
  for (label in c("~myoutcome", " myoutcome", "~mytime", "row_names")) {
    names(d)[2] <- label
    result <- .cox_identity_fit(d, c(label, "bio"), list(c("bio", label)))
    terms <- result$interactionTest$asDF
    expect_equal(c(terms$hr, terms$p), expected, tolerance = 1e-9)
    expect_match(terms$term, label, fixed = TRUE)
    expect_match(tail(result$fittedTable$asDF$variable, 1), label, fixed = TRUE)
  }
  names(d)[2] <- "marker"
  formula_fit <- .cox_identity_fit(d, c("marker", "bio"), ~bio:marker)
  expect_equal(formula_fit$interactionTest$asDF$hr, expected[1], tolerance = 1e-9)
  for (bad in c("myoutcome", "mytime", "row_names", "status", "time")) {
    expect_error(.cox_identity_fit(d, c("marker", "bio"), list(c("bio", bad))),
                 "selected explanatory variables")
  }
})

test_that("collision-safe coefficient IDs remain internal in PH and forest plots", {
  ns <- .cox_identity_ns()
  d <- .cox_identity_data()
  opts <- ns$multisurvivalOptions$new(
    elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    explanatory = "stage", contexpl = c("stage2", "bio"),
    ph_cox = TRUE, hr = TRUE, sty = "t3"
  )
  m <- ns$multisurvivalClass$new(options = opts, data = d)
  m$init()
  m$run()
  expect_identical(colnames(m$results$plot8$state$y), c("stage", "stage2", "bio"))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  private <- m$.__enclos_env__$private
  expect_true(private$.plot3(m$results$plot3, ggplot2::theme_minimal(), list(palette = "jmv")))
  # ggforest() is a finished drawing: read the text it shows, one vector per column.
  texts <- list()
  walk <- function(grob) {
    if (!is.null(grob$label)) texts[[length(texts) + 1L]] <<- as.character(grob$label)
    for (part in c("grobs", "children")) for (child in grob[[part]]) walk(child)
  }
  walk(ggplot2::last_plot()$layers[[1]]$geom_params$grob)
  variable <- Find(function(x) "stage2" %in% x, texts)
  estimate <- Find(function(x) "reference" %in% x, texts)
  ref <- survival::coxph(survival::Surv(time, status) ~ stage + stage2 + bio, d)
  expect_setequal(variable, c("stage", "", "stage2", "bio"))
  expect_equal(as.numeric(estimate[match(c("stage2", "bio"), variable)]),
               unname(exp(stats::coef(ref)[3:4])), tolerance = 0.01)   # by position: "stage2" is also a level of stage
})

test_that("ties go to the lower risk group and only displayed group names are translated", {
  ns <- .cox_identity_ns()
  d <- .cox_identity_data()
  run <- function(count, translate = FALSE) {
    opts <- ns$multisurvivalOptions$new(
      elapsedtime = "time", outcome = "status", outcomeLevel = "1",
      explanatory = "stage", calculateRiskScore = TRUE, plotRiskGroups = TRUE,
      numRiskGroups = count, showSummaries = TRUE
    )
    if (translate) {
      opts$.__enclos_env__$private$.translator <- list(translate = function(text, ...) {
        if (identical(text, "Low Risk")) return("LOW")
        if (identical(text, "High Risk")) return("HIGH")
        text
      })
    }
    m <- ns$multisurvivalClass$new(options = opts, data = d)
    m$init()
    m$run()
    m$results
  }
  result <- run("two")
  scores <- result$addRiskScore$.__enclos_env__$private$.values[[1]]
  groups <- result$riskGroupPlot$state$risk_group
  expect_true(sum(scores == stats::median(scores)) > 1)
  expect_equal(groups == "Low Risk", scores <= stats::median(scores))
  expect_match(result$risk_score_analysis2$content, "at or below the median")
  translated <- run("two", TRUE)
  expect_identical(translated$riskGroupPlot$state$risk_group, groups)
  expect_equal(as.character(translated$riskScoreTable$asDF$group), c("LOW", "HIGH"))
  expect_match(translated$riskScoreSummary$content, "LOW")
  expect_match(translated$riskScoreSummary$content, "HIGH")
  expect_identical(translated$addRiskGroup$.__enclos_env__$private$.values,
                   result$addRiskGroup$.__enclos_env__$private$.values)
})
