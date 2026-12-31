# Focused module-audit regressions. Normal runs retrieve only the package under test.
# An explicit source root runs the same helper fixtures against frozen originals.
jjb_root <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
jjb_description <- file.path(jjb_root, "DESCRIPTION")
jjb_package <- if (file.exists(jjb_description)) {
  read.dcf(jjb_description, fields = "Package")[1L, 1L]
} else {
  testthat::testing_package()
}
if (length(jjb_package) != 1L || is.na(jjb_package) || !nzchar(jjb_package))
  stop("The package under test could not be identified.")
jjb_source_root <- Sys.getenv("JJSTATSPLOT_AUDIT_B_SOURCE_ROOT", unset = "")
jjb_assets <- if (nzchar(jjb_source_root)) jjb_source_root else jjb_root

jjb_private_expression <- function(name) {
  walk <- function(x) {
    if (!is.call(x) && !is.expression(x) && !is.pairlist(x)) return(NULL)
    xs <- as.list(x)
    if ("private" %in% names(xs) && is.call(xs$private) &&
        identical(xs$private[[1L]], as.name("list"))) return(xs$private)
    for (v in xs) { found <- walk(v); if (!is.null(found)) return(found) }
    NULL
  }
  walk(parse(file.path(jjb_source_root, "R", paste0(name, ".b.R"))))
}

jjb_output <- function() {
  out <- new.env(parent = emptyenv())
  out$content <- ""; out$visible <- FALSE; out$state <- NULL
  out$setContent <- function(x) { out$content <- x; invisible(NULL) }
  out$setVisible <- function(visible) { out$visible <- visible; invisible(NULL) }
  out$setState <- function(x) { out$state <- x; invisible(NULL) }
  out$setSize <- function(...) invisible(NULL)
  out$setTitle <- function(...) invisible(NULL)
  out$deleteRows <- function(...) invisible(NULL)
  out$setNote <- function(...) invisible(NULL)
  out
}

jjb_model <- function(name, data = data.frame(), options = list(), translate = identity) {
  ns <- if (nzchar(jjb_source_root)) NULL else asNamespace(jjb_package)
  env <- new.env(parent = if (!is.null(ns)) ns else asNamespace("stats"))
  env$. <- translate
  # dot-prefixed formal, as in the real .fmt(.format_string, ...): a plain `text` formal is
  # partially matched by a `{t}` placeholder passed as `t = ...` (release review 2026-12-06)
  env$.fmt <- function(.text, ...) as.character(glue::glue(.text, ..., .envir = parent.frame()))
  env$`%||%` <- function(x, y) if (is.null(x)) y else x
  env$xtabs <- stats::xtabs
  env$private <- new.env(parent = emptyenv())
  if (nzchar(jjb_source_root)) {
    for (src in c("utils.R", "utils-ggstatsplot.R")) {
      path <- file.path(jjb_source_root, "R", src)
      if (file.exists(path)) sys.source(path, envir = env)
    }
    correlations <- file.path(jjb_source_root, "R", "utils-jj-correlations.R")
    if (file.exists(correlations)) sys.source(correlations, envir = env)
    entries <- as.list(jjb_private_expression(name))[-1L]
    schema <- yaml::read_yaml(file.path(jjb_source_root, "jamovi", paste0(name, ".a.yaml")))
    defaults <- stats::setNames(lapply(schema$options, function(x) x$default),
                               vapply(schema$options, `[[`, "", "name"))
    for (nm in names(entries)) env$private[[nm]] <- eval(entries[[nm]], env)
  } else {
    generator <- get(paste0(name, "Class"), ns, inherits = FALSE)
    defaults_object <- get(paste0(name, "Options"), ns, inherits = FALSE)$new()
    defaults <- stats::setNames(lapply(defaults_object$options, function(x) x$default),
                               vapply(defaults_object$options, function(x) x$name, ""))
    for (nm in names(generator$private_fields)) env$private[[nm]] <- generator$private_fields[[nm]]
    for (nm in names(generator$private_methods)) {
      fn <- generator$private_methods[[nm]]; environment(fn) <- env
      env$private[[nm]] <- fn
    }
  }
  values <- utils::modifyList(defaults, options, keep.null = TRUE)
  opts <- list2env(values, parent = emptyenv())
  # Shared helpers call the package translator via self$options.
  opts$translate <- function(text, n = NULL) translate(text)
  opts$option <- function(nm) {
    if (!exists(nm, opts, inherits = FALSE)) return(NULL)
    list(name = nm, value = opts[[nm]], default = defaults[[nm]])
  }
  results <- new.env(parent = emptyenv())
  for (nm in c("todo", "notices", "explanation", "warnings", "summary", "weightsensitivity",
               "about", "assumptions", "interpretation", "report", "clinicalSummary",
               "reportSummary", "instructions", "statistics", "tests", "aboutPanel", "assumptionsPanel", "plot", "plot1", "plot2"))
    results[[nm]] <- jjb_output()
  env$self <- list(options = opts, data = data, results = results)
  env$private$.checkpoint <- function(...) invisible(NULL)
  list(env = env, private = env$private, self = env$self)
}

# Independent distinct-permutation reference for a two-level tied margin.
jjb_tied_reference <- function(x, y) {
  lo <- min(y); hi <- max(y)
  arrangements <- combn(length(y), sum(y == lo), FUN = function(idx) {
    v <- rep(hi, length(y)); v[idx] <- lo; v
  })
  observed <- abs(stats::cor(x, y, method = "spearman"))
  mean(abs(apply(arrangements, 2L, function(v) stats::cor(x, v, method = "spearman"))) >=
         observed - 1e-12)
}

test_that("B02 perfect tied Spearman p-values respect the fixed tied margins", {
  model <- jjb_model("jjscatterstats")
  for (n in c(3L, 4L, 6L, 8L, 10L)) {
    x <- if (n == 3L) c(1, 1, 2) else rep(c(1, 2), each = n / 2)
    for (y in list(x, 3 - x)) {
      result <- model$private$.computeCorrStats(x, y, type = "nonparametric")
      expect_equal(result$p.value, jjb_tied_reference(x, y), tolerance = 1e-12,
                   info = paste("n", n, "rho", stats::cor(x, y)))
    }
  }
  x <- c(1, 2, 4, 5, 8, 9); y <- c(3, 1, 8, 4, 2, 7)
  expect_equal(model$private$.computeCorrStats(x, y, "nonparametric")$p.value,
               stats::cor.test(x, y, method = "spearman", exact = TRUE)$p.value)
})

test_that("B01 donut renderers treat selected column names as names", {
  for (dep in c("Outcome+value", "I(1+1)", "count", ".category")) {
    data <- data.frame(n = c(4, 1, 1, 4), check.names = FALSE)
    data[[dep]] <- factor(c("No", "Yes", "No", "Yes"))
    data[["Treatment+group"]] <- factor(c("A", "A", "B", "B"))
    original <- data
    m <- jjb_model("jjpiestats", data,
                   list(dep = dep, group = "Treatment+group", counts = "n", addGGPubrDonut = TRUE))
    m$private$.getCachedData <- function(...) data
    m$private$.prepareOptions <- function(...) list(dep = dep, group = "Treatment+group",
                                                   counts = "n", ggpubrDonutPalette = "jco")
    captured <- NULL
    m$env$print <- function(x, ...) { captured <<- x; invisible(x) }
    expect_error(suppressWarnings(m$private$.plotDonut(NULL, ggplot2::theme_grey(), list())),
                 NA, info = dep)
    if (is.null(captured)) next
    built <- NULL
    expect_error(built <- suppressWarnings(ggplot2::ggplot_build(captured)), NA,
                 info = dep)
    if (!is.null(built)) {
      labels <- unlist(lapply(built$data, function(d) if ("label" %in% names(d))
        as.character(d$label) else character()))
      expect_setequal(labels, c("No", "Yes"))
      expect_identical(captured$labels$fill, dep)
    }
    expect_identical(data, original)
  }
})

test_that("B05 configured fatal inputs reject rather than return after an error card", {
  m <- jjb_model("jjdotchart", options = list(dep = "value", group = "group"))
  expect_error(m$private$.validate(list(data = data.frame())), "No rows remain")
  m <- jjb_model("jjdotchart", data.frame(value = 1:3), list(dep = "value", group = "value"))
  for (nm in c(".clearTableRows", ".resetWeightedTable", ".syncTableTitles", ".syncPlotSizes",
               ".publishValidity")) m$private[[nm]] <- function(...) invisible(NULL)
  expect_error(m$private$.run(), "must be distinct")
  m <- jjb_model("jjdotplotstats", options = list(dep = "value", group = "group"))
  expect_error(m$private$.validateInputs(), "no complete rows")
  m <- jjb_model("jjdotplotstats", data.frame(value = 1:3, group = c("A", "B", "C")),
                 list(dep = "value", group = "group"))
  m$private$.publishRenderState <- function(...) invisible(NULL)
  m$private$.prepareData <- function(...) stop("fixture preparation failed")
  expect_error(m$private$.run(), "fixture preparation failed")
})

test_that("B07 verbose pie and ridge narratives require explicit opt-in", {
  data <- data.frame(y = 1:8, g = rep(c("A", "B"), each = 4))
  for (enabled in c(FALSE, TRUE)) {
    pie <- jjb_model("jjpiestats", data, list(dep = "g", showAbout = enabled, showReport = enabled))
    calls <- c(about = 0L, report = 0L)
    pie$private$.generateAboutContent <- function(...) { calls["about"] <<- calls["about"] + 1L; "about" }
    pie$private$.generateReportContent <- function(...) { calls["report"] <<- calls["report"] + 1L; "report" }
    pie$private$.generateClinicalPanels(data)
    expect_equal(unname(calls), rep(as.integer(enabled), 2L))
    ridge <- jjb_model("jjridges", data,
                      list(x_var = "y", y_var = "g", show_stats = FALSE,
                           showClinicalSummary = enabled, showReportSummary = enabled,
                           showInterpretation = enabled))
    for (nm in c(".applyClinicalPreset", ".applyAutoLegendOverride", ".generateStatistics",
                 ".renderNotices")) ridge$private[[nm]] <- function(...) invisible(NULL)
    ridge$private$.validateInputs <- function(...) character()
    ridge$private$.validateData <- function(...) character()
    ridge$private$.prepareData <- function(...) data.frame(x = data$y, y = factor(data$g))
    ridge$private$.createPlot <- function(...) NULL
    ridge$private$.addNotice <- function(...) invisible(NULL)
    called <- c(clinical = 0L, report = 0L, interpretation = 0L)
    ridge$private$.generateClinicalSummary <- function(...) { called["clinical"] <<- called["clinical"] + 1L; "clinical" }
    ridge$private$.generateReportSummary <- function(...) { called["report"] <<- called["report"] + 1L; "report" }
    ridge$private$.generateInterpretation <- function(...) { called["interpretation"] <<- called["interpretation"] + 1L; invisible(NULL) }
    ridge$private$.run()
    expect_equal(unname(called), rep(as.integer(enabled), 3L))
  }
})

test_that("B08 positive observations are not described as guaranteeing significance", {
  data <- data.frame(value = c(.001, .001, 100))
  m <- jjb_model("jjhistostats", data, list(dep = "value", resultssubtitle = TRUE))
  text <- paste(m$private$.generateClinicalWarnings(data, "value"), collapse = " ")
  expect_false(grepl("guaranteed to be significant", text, fixed = TRUE))
  expect_match(text, "testing against zero", fixed = TRUE)
  expect_gt(stats::t.test(data$value, mu = 0)$p.value, .05)
})

test_that("B06 ridge reports and data/test warnings pass complete templates to translation", {
  translate <- function(text) paste0("TRANSLATED[", text, "]")
  data <- data.frame(value = c(1, 2, 3, 4, 5, 6),
                     group = factor(rep(c("A", "B"), each = 3)))
  m <- jjb_model("jjridges", data, list(x_var = "value", y_var = "group"), translate)
  for (nm in c("%>%", "group_by", "across", "all_of", "summarise", "n"))
    m$env[[nm]] <- getExportedValue("dplyr", nm)
  report <- m$private$.generateReportSummary(data.frame(x = data$value, y = data$group))
  expect_match(report, "TRANSLATED[Copy-Ready Report Summary]", fixed = TRUE)
  expect_match(report, "TRANSLATED[Ridge plot analysis]", fixed = TRUE)
  expect_match(report, "TRANSLATED[Descriptive statistics by group:]", fixed = TRUE)
  expect_match(report, "TRANSLATED[Variable: value by group]", fixed = TRUE)
  expect_match(report, "TRANSLATED[A (n=3): Mean=2.00", fixed = TRUE)
  expect_match(report, "TRANSLATED[Generated by jjstatsplot", fixed = TRUE)

  failed <- m$private$.performSingleTest(1, 2:3, "A", "B")
  expect_match(failed$warning, "TRANSLATED[Insufficient observations for comparison A vs B", fixed = TRUE)
  expect_match(failed$test_method, "TRANSLATED[not testable", fixed = TRUE)
  effect <- m$private$.calculateEffectSizeWithCI(1, 2:3)
  expect_match(effect$warning, "TRANSLATED[Insufficient sample size for effect size", fixed = TRUE)

  notices <- list()
  m$private$.addNotice <- function(type, title, content)
    notices[[length(notices) + 1L]] <<- list(type = type, title = title, content = content)
  m$env$self$data$value[1:2] <- c(NA, Inf)
  prepared <- m$private$.prepareData()
  expect_equal(nrow(prepared), 4L)
  expect_match(notices[[1L]]$title, "TRANSLATED[Missing values excluded]", fixed = TRUE)
  expect_match(notices[[1L]]$content, "TRANSLATED[One row with missing values", fixed = TRUE)
  expect_match(notices[[2L]]$title, "TRANSLATED[Non-finite values removed]", fixed = TRUE)
  expect_match(notices[[2L]]$content, "TRANSLATED[One row with an infinite value", fixed = TRUE)
})

test_that("B09 copy-ready split methods disclose the sparse-table Fisher route", {
  data <- data.frame(outcome = factor(rep(c("No", "Yes", "No", "Yes"), 2)),
                     group = factor(rep(c("A", "A", "B", "B"), 2)),
                     split = factor(rep(c("P", "Q"), each = 4)), n = rep(c(4, 1, 1, 4), 2))
  m <- jjb_model("jjpiestats", data, list(dep = "outcome", group = "group", grvar = "split",
                                         counts = "n", resultssubtitle = TRUE))
  text <- m$private$.generateReportContent(data)
  expect_match(text, "Fisher", fixed = TRUE)
  expect_false(grepl("split panels use Pearson's chi-squared test", text, fixed = TRUE))
  for (lv in levels(data$split))
    expect_false(is.null(m$private$.exactSubtitle(data[data$split == lv, ], "outcome", "group", "n")))
})

# Replace only the dependency call with an argument recorder. No plot/statistical
# calculation is substituted: this fixture ends at that boundary on both sources.
jjb_record_grouped <- function(fn, env) {
  rewrite <- function(x) {
    if (!is.call(x)) return(x)
    if (identical(x[[1L]], quote(ggstatsplot::grouped_ggbetweenstats)))
      x[[1L]] <- as.name("record_grouped")
    for (i in seq_along(x)[-1L]) if (is.call(x[[i]])) x[[i]] <- rewrite(x[[i]])
    x
  }
  body(fn) <- rewrite(body(fn)); environment(fn) <- env; fn
}

test_that("C-01 dotplot aliases preserve split variables with reserved-looking names", {
  for (split in c(".jj_group", ".jj_dep")) {
    data <- data.frame(check.names = FALSE, "Tumor size" = 1:16,
                       Treatment = factor(rep(c("A", "B"), each = 8)))
    data[[split]] <- factor(rep(c("P", "Q"), 8))
    m <- jjb_model("jjdotplotstats", data,
                   list(dep = "Tumor size", group = "Treatment", grvar = split,
                        pairwisedisplay = "none"))
    m$private$.renderState <- function(...) list(valid = TRUE, splitValid = TRUE)
    m$private$.prepareData <- function(...) data
    m$private$.prepareSplitData <- function(d, ...) d
    m$private$.withBaseFormulaChar <- function(expr) force(expr)
    m$private$.plotFailure <- function(...) TRUE
    captured <- NULL
    m$env$record_grouped <- function(data, ...) { captured <<- data; stop("recorded plot boundary") }
    fn <- jjb_record_grouped(m$private$.plot2, m$env)
    fn(NULL, ggplot2::theme_grey(), list())
    expect_false(is.null(captured))
    expect_identical(captured[[split]], data[[split]])
    expect_identical(captured[["Tumor size"]], data[["Tumor size"]])
    expect_identical(captured$Treatment, data$Treatment)
  }
})

jjb_client_sequence <- function(name, preset, option, manual) {
  ui_file <- file.path(jjb_assets, "jamovi", paste0(name, ".u.yaml"))
  skip_if_not(file.exists(ui_file), "Source UI assets are unavailable in this installed-check layout.")
  node <- Sys.which("node")
  skip_if(!nzchar(node), "Node is required for the event-handler contract fixture.")
  schema <- yaml::read_yaml(file.path(jjb_assets, "jamovi", paste0(name, ".a.yaml")))
  defaults <- stats::setNames(lapply(schema$options, function(x) x$default),
                             vapply(schema$options, `[[`, "", "name"))
  handlers <- list()
  walk <- function(xs) for (x in xs) {
    if (!is.null(x$name) && !is.null(x$events$change))
      handlers[[x$name]] <<- sub(".*::", "", x$events$change)
    if (!is.null(x$children)) walk(x$children)
  }
  walk(yaml::read_yaml(ui_file)$children)
  payload <- list(defaults = defaults, handlers = handlers, preset = preset,
                  option = option, manual = manual,
                  events = file.path(jjb_assets, "jamovi", "js", paste0(name, ".events.js")))
  input <- tempfile(fileext = ".json"); script <- tempfile(fileext = ".js")
  on.exit(unlink(c(input, script)), add = TRUE)
  jsonlite::write_json(payload, input, auto_unbox = TRUE, null = "null")
  writeLines(c(
    "const fs = require('fs'); const vm = require('vm');",
    "const cfg = JSON.parse(fs.readFileSync(process.argv[2], 'utf8'));",
    "const box = {module:{exports:{}}};",
    "if (fs.existsSync(cfg.events)) vm.runInNewContext(fs.readFileSync(cfg.events,'utf8'),box);",
    "const events=box.module.exports; const values=cfg.defaults; const ui={}; let depth=0;",
    "for (const name of Object.keys(values)) ui[name]={value:()=>values[name],setValue:v=>{",
    " if (JSON.stringify(values[name])===JSON.stringify(v)) return; values[name]=v;",
    " const handler=cfg.handlers[name]; if (handler && typeof events[handler]==='function') {",
    "  if (++depth>50) throw Error('event recursion'); events[handler](ui); --depth; } }};",
    "ui.clinicalPreset.setValue(cfg.preset);",
    "const initial=JSON.parse(JSON.stringify(values));",
    "ui[cfg.option].setValue(cfg.manual);",
    "console.log(JSON.stringify({initial,final:values}));"
  ), script)
  result <- system2(node, c(shQuote(script), shQuote(input)), stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(result, "status"))) stop(paste(result, collapse = "\n"))
  jsonlite::fromJSON(paste(result, collapse = "\n"), simplifyVector = FALSE)
}

test_that("B03/B04 preset initialization survives and manual default choices select Custom", {
  cases <- list(
    list("jjscatterstats", "biomarker_correlation", "typestatistics", "parametric", "nonparametric"),
    list("jjscatterstats", "treatment_response_analysis", "marginal", FALSE, TRUE),
    list("jjscatterstats", "publication_ready", "originaltheme", FALSE, TRUE),
    list("jjhistostats", "biomarkers", "typestatistics", "parametric", "nonparametric"),
    list("jjhistostats", "lab_values", "centralityline", FALSE, TRUE),
    list("jjhistostats", "pathology_scores", "binwidth", 1.1, 1),
    list("jjridges", "biomarker_distribution", "test_type", "parametric", "nonparametric"),
    list("jjridges", "biomarker_distribution", "show_stats", FALSE, TRUE),
    list("jjridges", "biomarker_distribution", "add_boxplot", FALSE, TRUE)
  )
  for (x in cases) {
    value <- jjb_client_sequence(x[[1]], x[[2]], x[[3]], x[[4]])
    expect_identical(value$initial$clinicalPreset, x[[2]])
    expect_equal(value$initial[[x[[3]]]], x[[5]])
    expect_identical(value$final$clinicalPreset, "custom")
    expect_equal(value$final[[x[[3]]]], x[[4]])
  }
  # Explicit R presets retain their existing semantics; use Custom for manual R settings.
  m <- jjb_model("jjscatterstats", options = list(clinicalPreset = "biomarker_correlation",
                                                typestatistics = "parametric"))
  expect_identical(m$private$.option("typestatistics"), "nonparametric")
  m$self$options$clinicalPreset <- "custom"
  expect_identical(m$private$.option("typestatistics"), "parametric")
})

test_that("B05 valid-invalid-valid dotchart runs keep validity and rows through the refusal", {
  data <- data.frame(value = 1:8, group = factor(rep(c("A", "B"), each = 4)))
  m <- jjb_model("jjdotchart", data,
                 list(dep = "value", group = "group", resultssubtitle = FALSE))
  for (nm in c(".syncTableTitles", ".syncPlotSizes", ".validateSplitBy", ".layoutSummary"))
    m$private[[nm]] <- function(...) invisible(NULL)
  m$private$.clearTableRows <- function(table) { table$rows <- 0L; invisible(NULL) }
  m$private$.resetWeightedTable <- function(...) { m$self$results$weightsensitivity$rows <- 0L }
  m$private$.groupTable <- function(d) data.frame(grp = c("A", "B"), n = c(4L, 4L),
                                                value = c(2.5, 6.5), sd = 1, se_est = .5)
  m$private$.fillTable <- function(tab) { m$self$results$summary$rows <- nrow(tab) }
  m$private$.fillWeightedTable <- function(tab) { m$self$results$weightsensitivity$rows <- 3L }
  m$private$.run()
  expect_true(m$self$results$plot$state)
  expect_true(m$self$results$plot2$state)
  expect_identical(m$self$results$summary$rows, 2L)
  m$env$self$data <- data[FALSE, ]
  expect_error(m$private$.run(), "no rows")
  expect_true(m$self$results$plot$state)
  expect_true(m$self$results$plot2$state)
  expect_identical(m$self$results$summary$rows, 2L)
  expect_identical(m$self$results$weightsensitivity$rows, 3L)
  m$env$self$data <- data
  m$private$.run()
  expect_true(m$self$results$plot$state)
  expect_identical(m$self$results$summary$rows, 2L)
})
