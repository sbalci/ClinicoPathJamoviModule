# Preprocessing contract tests: source the local backend without loading the umbrella package.
# JJSTATSPLOT_ROLE_BACKEND permits the same frozen fixtures to check an original backend.
jj_roles_source <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      root <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
      backend <- Sys.getenv("JJSTATSPLOT_ROLE_BACKEND", unset = "")
      if (!nzchar(backend)) backend <- file.path(root, "R", "raincloud.b.R")
      header <- file.path(root, "R", "raincloud.h.R")
      if (!file.exists(header) || !file.exists(backend))
        testthat::skip("These regressions require the package's source backends.")
      env <- new.env(parent = globalenv())
      env$. <- jmvcore::`.`
      sys.source(file.path(root, "R", "utils-ggstatsplot.R"), envir = env)
      sys.source(header, envir = env)
      sys.source(backend, envir = env)
      cached <<- env  # assign only after sourcing succeeds, so a failure is not cached
    }
    cached
  }
})

jj_roles_prepare <- function(data, roles, outputs) {
  env <- jj_roles_source()
  args <- utils::modifyList(list(
    dep_var = "score", group_var = "group",
    show_statistics = outputs, show_outliers = outputs,
    normality_test = outputs, comparison_test = outputs, effect_size = outputs
  ), roles)
  options <- do.call(env$raincloudOptions$new, args)
  analysis <- env$raincloudClass$new(options = options, data = data)
  analysis$.__enclos_env__$private$.prepare_data()
}

# check-module 2026-11-28 F3: categorical roles must not coerce the numeric outcome.
test_that("raincloud rejects outcome reuse before categorical coercion", {
  data <- data.frame(
    score = c(2, 4, 6, 8, 12, 14, 16, 18),
    group = factor(rep(c("A", "B"), each = 4))
  )
  original <- data
  message <- "The dependent variable cannot be the grouping, facet, or color variable."

  for (role in c("group_var", "facet_var", "color_var")) {
    for (outputs in c(FALSE, TRUE)) {
      error_message <- tryCatch({
        jj_roles_prepare(data, stats::setNames(list("score"), role), outputs)
        ""
      }, error = conditionMessage)
      expect_identical(
        error_message, message,
        info = paste(role, "optional outputs", outputs)
      )
    }
  }
  expect_identical(data, original)
})

test_that("raincloud retains valid reuse among categorical roles", {
  data <- data.frame(
    score = c(2, 4, 6, 8, 12, 14, 16, 18),
    group = factor(rep(c("A", "B"), each = 4))
  )
  original <- data
  cases <- list(
    list(facet_var = "group"),
    list(color_var = "group"),
    list(facet_var = "group", color_var = "group")
  )

  for (outputs in c(FALSE, TRUE)) {
    baseline <- jj_roles_prepare(data, list(), outputs)
    for (roles in cases) {
      prepared <- jj_roles_prepare(data, roles, outputs)
      expect_identical(prepared$stats_data, baseline$stats_data)
      expect_identical(prepared$plot_data, baseline$plot_data)
      expect_identical(prepared$stats_data$score, data$score)
      expect_identical(prepared$plot_data$score, data$score)
      expect_identical(prepared$n_missing_rows, 0L)
    }
  }
  expect_identical(data, original)
})
