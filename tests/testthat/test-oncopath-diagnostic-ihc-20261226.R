local({
  ns <- asNamespace("ClinicoPath")
  load_example <- function(name) {
    env <- new.env(parent = emptyenv())
    utils::data(list = name, package = "ClinicoPath", envir = env)
    as.data.frame(get(name, envir = env, inherits = FALSE))
  }
  diag_data <- load_example("diagnosticmeta_test_categorical")
  fields <- list(
    study = "study", true_positives = "true_positives", false_positives = "false_positives",
    false_negatives = "false_negatives", true_negatives = "true_negatives",
    covariate = "imaging_modality", meta_regression = TRUE
  )

  test_that("diagnosticmeta clears stale notes across edits, and keeps the previous results on rejection", {
    d <- diag_data
    d$false_negatives[1] <- 0
    d$imaging_modality[1] <- NA
    opts <- do.call(get("diagnosticmetaOptions", ns, inherits = FALSE)$new, c(fields, list(
      heterogeneity_analysis = TRUE, publication_bias = TRUE, hsroc_analysis = TRUE,
      show_interpretation = TRUE, show_analysis_summary = TRUE, show_individual_studies = TRUE,
      forest_plot = TRUE, sroc_plot = TRUE, funnel_plot = TRUE
    )))
    analysis <- get("diagnosticmetaClass", ns, inherits = FALSE)$new(options = opts, data = d)
    analysis$init()
    p <- analysis$.__enclos_env__$private
    r <- analysis$results
    p$.run()
    expect_true("zero_cell" %in% names(r$bivariateresults$notes))
    expect_true("covariate_missing" %in% names(r$metaregression$notes))
    p$.data <- diag_data
    p$.run()
    expect_false("zero_cell" %in% names(r$bivariateresults$notes))
    expect_false("zero_cell" %in% names(r$heterogeneity$notes))
    expect_false("covariate_missing" %in% names(r$metaregression$notes))
    targets <- c("bivariateresults", "heterogeneity", "hsrocresults", "metaregression",
                 "individualstudies", "predictiveValues", "publicationbias")
    plots <- c("srocplot", "forestplot", "funnelplot")
    before <- lapply(targets, function(n) r[[n]]$asDF)
    expect_true(all(vapply(plots, function(n) !is.null(r[[n]]$state), logical(1))))
    notes <- lapply(targets, function(n) r[[n]]$notes)
    states <- lapply(plots, function(n) r[[n]]$state)
    summary_text <- r$summary$content
    expect_gt(nchar(summary_text), 0)
    p$.data$false_negatives[1] <- Inf
    expect_error(p$.run(), "Infinite diagnostic counts")
    # A refused run leaves the previous results for jamovi to grey.
    expect_identical(lapply(targets, function(n) r[[n]]$asDF), before)
    expect_identical(lapply(targets, function(n) r[[n]]$notes), notes)
    expect_identical(lapply(plots, function(n) r[[n]]$state), states)
    expect_identical(r$summary$content, summary_text)
    p$.data <- diag_data
    p$.run()
    expect_equal(lapply(targets, function(n) r[[n]]$asDF), before)
    expect_true(all(vapply(plots, function(n) !is.null(r[[n]]$state), logical(1))))
  })

  test_that("diagnosticmeta sparse-level notes follow the actual treatment contrasts", {
    d <- diag_data
    d$imaging_modality <- factor(rep(c("CT", "MR", "US"), c(1, 9, 10)))
    contrasts(d$imaging_modality) <- stats::contr.treatment(levels(d$imaging_modality), base = 2)
    fit <- do.call(ClinicoPath::diagnosticmeta, c(list(data = d), fields))
    notes <- vapply(fit$metaregression$notes, function(n) n$note, "")
    expect_match(notes[["scale"]], "reference level 'MR'", fixed = TRUE)
    expect_match(notes[["sparse_level_sens"]], "CT (1)", fixed = TRUE)
    expect_false(any(grepl("CT is the reference", notes, fixed = TRUE)))
    contrasts(d$imaging_modality) <- stats::contr.sum(3)
    fit <- do.call(ClinicoPath::diagnosticmeta, c(list(data = d), fields))
    notes <- vapply(fit$metaregression$notes, function(n) n$note, "")
    expect_match(notes[["sparse_level_spec"]], "CT (1)", fixed = TRUE)
    expect_false(any(grepl("CT is the reference", notes, fixed = TRUE)))
  })

  test_that("ordinal IHC scores cannot trigger quantitative compartment conclusions", {
    d <- data.frame(ref = rep(1:3, 10), a = c(rep(1:3, 5), rep(3:1, 5)),
                    group = rep(c("X", "Y"), each = 15))
    r <- ClinicoPath::ihcheterogeneity(d, wholesection = "ref", biopsy1 = "a",
      spatial_id = "group", compareCompartments = TRUE, compartmentTests = TRUE)
    expect_match(.native_notice_text(r), "Ordinal score")
    # The three test rows stay, blank, with the reason as a footnote (2026-12-31).
    expect_true(all(is.na(r$compartmentTests$asDF$p_value)))
    expect_match(.footnotes(r$compartmentTests), "ordinal")
    expect_false("cv_bands" %in% names(r$compartmentComparison$notes))
    expect_false("cv_bands" %in% names(r$spatialanalysistable$notes))
  })

  test_that("IHC comparisons describe only compartments with estimable statistics", {
    d <- load_example("ihcheterogeneity_test")
    d[d$spatial_id == "Central", 2:6] <- 0
    r <- ClinicoPath::ihcheterogeneity(d, wholesection = "wholesection", biopsy1 = "biopsy1",
      biopsy2 = "biopsy2", biopsy3 = "biopsy3", biopsy4 = "biopsy4", spatial_id = "spatial_id",
      compareCompartments = TRUE, compartmentTests = TRUE)
    comp <- r$compartmentComparison$asDF
    expect_false(any(grepl("every other compartment", comp$comparison, fixed = TRUE)))
    expect_true(any(grepl("95% CI", comp$comparison, fixed = TRUE)))
    expect_true(any(grepl("CV band", comp$comparison, fixed = TRUE)))
    expect_equal(r$compartmentTests$asDF$df1, c(1, 1, 2))
  })
})
