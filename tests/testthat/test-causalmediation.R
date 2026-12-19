make_causalmediation_data <- function() {
  set.seed(123)
  treatment <- rep(c(0, 1), each = 60)
  mediator <- 0.8 * treatment + rnorm(120)
  outcome <- 0.4 * treatment + 0.6 * mediator + rnorm(120)
  data.frame(treatment = treatment, mediator = mediator, outcome = outcome)
}

expect_empty_causalmediation_tables <- function(results) {
  for (name in c("effectsTable", "proportionMediated", "sensitivityTable")) {
    expect_equal(results[[name]]$rowCount, 0)
    expect_equal(nrow(results[[name]]$asDF), 0L)
  }
  expect_match(results$modelInfo$content, "No estimates were computed", fixed = TRUE)
}

test_that("Basic Mediation emits only a diagnostic when mediation is unavailable", {
  testthat::local_mocked_bindings(
    .causalmediation_has_dependency = function() FALSE,
    .package = "ClinicoPath"
  )
  results <- causalmediation(
    data = make_causalmediation_data(), outcome = "outcome",
    treatment = "treatment", mediator = "mediator", mediation_tier = "basic"
  )
  expect_empty_causalmediation_tables(results)
})

test_that("Basic Mediation clears previously populated results on dependency failure", {
  testthat::local_mocked_bindings(
    .causalmediation_has_dependency = function() FALSE,
    .package = "ClinicoPath"
  )
  options <- causalmediationOptions$new(
    outcome = "outcome", treatment = "treatment", mediator = "mediator",
    mediation_tier = "basic"
  )
  analysis <- causalmediationClass$new(options = options, data = make_causalmediation_data())
  results <- analysis$results
  # Seed the output state directly to test clearing on the same object without
  # depending on a live model fit or a framework reset between runs.
  results$effectsTable$addRow(rowKey = "acme", values = list(estimate = 0.25))
  results$proportionMediated$addRow(rowKey = "prop", values = list(value = 0.5))
  results$sensitivityTable$addRow(rowKey = "rho", values = list(rho = 0.1))
  backend <- analysis$.__enclos_env__$private
  backend$.mediation_results <- list(d.avg = 0.25)

  backend$.runBasicMediation()

  expect_empty_causalmediation_tables(results)
  expect_null(backend$.mediation_results)
})

test_that("Basic Mediation still produces fitted estimates when available", {
  skip_if_not_installed("mediation")
  results <- causalmediation(
    data = make_causalmediation_data(), outcome = "outcome",
    treatment = "treatment", mediator = "mediator", mediation_tier = "basic",
    boot_samples = 100
  )

  effects <- results$effectsTable$asDF
  expect_equal(nrow(effects), 3L)
  expect_true(all(is.finite(effects$estimate)))
  expect_equal(nrow(results$proportionMediated$asDF), 1L)
  expect_false(grepl("unavailable|Error", results$modelInfo$content))
})
