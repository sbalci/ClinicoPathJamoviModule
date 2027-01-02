# A parked analysis (T/P/D menuGroup) is deleted from the generated module, and a maintainer's
# checkout can be mid-removal. So each test audits the analyses present and ends with a skip that
# names the rest: an absent file only says "cannot open the connection", and gating a whole test on
# one analysis hides the others. The helpers below are the ones in test-meddecide-library-audit.R.

# Which of `names` lack a file here; `files` are sprintf() templates relative to `root`. Matched
# against list.files(), not file.exists(): macOS disks ignore case, so file.exists() finds a
# misspelt name there and Linux CI does not.
audit_absent <- function(root, names, files = "R/%s.b.R") {
  on_disk <- function(path) basename(path) %in% list.files(file.path(root, dirname(path)))
  Filter(function(name) !all(vapply(sprintf(files, name), on_disk, logical(1))), names)
}

# Resolve helpers only from the package named by this checkout DESCRIPTION.
jsurvival_test_ns <- function() {
  pkg <- local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
      read.dcf(description, fields = "Package")[1, 1]
    } else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(package))
      stop("The package under test could not be determined.")
    package
  })
  asNamespace(pkg)
}

# Runtime tests inspect only definitions in the package under test.
audit_loaded <- function(analyses) {
  ns <- jsurvival_test_ns()
  Filter(function(a) exists(paste0(a, "Class"), envir = ns, inherits = FALSE), analyses)
}

# Ends a test that could not reach `absent` with a skip naming them, and `note` if given. Given the
# umbrella's `root` it errors instead: the umbrella keeps every analysis, parked or not, so a missing
# name is a typo.
audit_skip_absent <- function(absent, root = NULL, note = NULL) {
  if (length(absent) == 0) return(invisible())
  absent <- paste(absent, collapse = ", ")
  if (!is.null(root) &&
      identical(unname(read.dcf(file.path(root, "DESCRIPTION"))[1, "Package"]), "ClinicoPath"))
    stop("the umbrella keeps every analysis, parked or not, yet lacks: ", absent, call. = FALSE)
  testthat::skip(paste(c(paste0("not in this module (parked or not shipped): ", absent), note), collapse = "; "))
}

# Ends a runtime test with a skip naming each of `wanted` whose class is not loaded, and why: its files
# are absent from this tree, or present while the package is not (the file was run on its own). R CMD
# check has no source tree; there the loaded namespace is the module, so a missing class is absent.
audit_skip_unloaded <- function(wanted) {
  unloaded <- setdiff(wanted, audit_loaded(wanted))
  if (length(unloaded) == 0) return(invisible())
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
  if (!file.exists(file.path(root, "DESCRIPTION"))) audit_skip_absent(unloaded)
  absent <- audit_absent(root, unloaded)
  not_loaded <- paste0("class not loaded (package not loaded in this run): ",
                       paste(setdiff(unloaded, absent), collapse = ", "))
  audit_skip_absent(absent, root, if (length(absent) < length(unloaded)) not_loaded)
  testthat::skip(not_loaded)
}

# Every analysis on the production Survival menu (the ones the updater ships to
# jsurvival), read from the .a.yaml files so a routing change cannot leave this stale,
# and from jamovi/0000.yaml, which still lists one whose files a checkout mid-removal
# has already deleted (the updater drops the entry together with the files).
jsurvival_audit_analyses <- local({
  jamovi <- testthat::test_path("..", "..", "jamovi")
  files <- list.files(jamovi, "\\.a\\.yaml$", full.names = TRUE)
  group <- vapply(files, function(f) {
    g <- grep("^menuGroup:", readLines(f, warn = FALSE), value = TRUE)
    if (length(g)) trimws(sub("^menuGroup:", "", g[1])) else ""
  }, "")
  manifest <- file.path(jamovi, "0000.yaml")
  listed <- if (file.exists(manifest)) {
    Filter(function(a) identical(a$menuGroup, "Survival"), yaml::read_yaml(manifest)$analyses)
  }
  sort(unique(c(
    sub("\\.a\\.yaml$", "", basename(files[group == "Survival"])),
    vapply(listed, function(a) as.character(a$name), "")
  )))
})

jsurvival_audit_root <- normalizePath(
  testthat::test_path("..", ".."),
  winslash = "/",
  mustWork = TRUE
)

jsurvival_source_available <- dir.exists(file.path(jsurvival_audit_root, "jamovi")) &&
  dir.exists(file.path(jsurvival_audit_root, "R")) &&
  file.exists(file.path(jsurvival_audit_root, "DESCRIPTION"))

# The audited analyses this tree lacks a file for, and the ones it has.
jsurvival_absent <- audit_absent(
  jsurvival_audit_root,
  jsurvival_audit_analyses,
  c("jamovi/%s.a.yaml", "jamovi/%s.r.yaml", "jamovi/%s.u.yaml", "R/%s.b.R")
)
jsurvival_present <- setdiff(jsurvival_audit_analyses, jsurvival_absent)

read_jsurvival_definition <- function(analysis, kind) {
  yaml::read_yaml(file.path(
    jsurvival_audit_root,
    "jamovi",
    paste0(analysis, ".", kind, ".yaml")
  ))
}

collect_jsurvival_nodes <- function(value) {
  found <- list()
  visit <- function(node) {
    if (!is.list(node)) return()
    if (!is.null(node$name)) found[[length(found) + 1L]] <<- node
    for (child in node) visit(child)
  }
  visit(value)
  found
}

collect_jsurvival_values <- function(value, key) {
  found <- character()
  visit <- function(node) {
    if (!is.list(node)) return()
    if (!is.null(names(node))) {
      for (i in seq_along(node)) {
        if (identical(names(node)[i], key)) {
          found <<- c(found, unlist(node[[i]], use.names = FALSE))
        } else {
          visit(node[[i]])
        }
      }
    } else {
      for (child in node) visit(child)
    }
  }
  visit(value)
  unique(as.character(found))
}

read_jsurvival_source <- function(analysis) {
  paste(
    readLines(
      file.path(jsurvival_audit_root, "R", paste0(analysis, ".b.R")),
      warn = FALSE
    ),
    collapse = "\n"
  )
}

test_that("jsurvival schema references remain internally consistent", {
  skip_if_not(jsurvival_source_available, "package source tree not available")

  for (analysis in jsurvival_present) {
    analysis_def <- read_jsurvival_definition(analysis, "a")
    result_def <- read_jsurvival_definition(analysis, "r")
    ui_def <- read_jsurvival_definition(analysis, "u")
    source <- read_jsurvival_source(analysis)

    option_names <- vapply(analysis_def$options, `[[`, character(1), "name")
    option_controls <- Filter(
      function(node) {
        !is.null(node$type) && node$type %in% c(
          "CheckBox", "ComboBox", "TextBox", "VariableTargetListBox",
          "LevelSelector", "Output"
        )
      },
      collect_jsurvival_nodes(ui_def$children)
    )
    ui_names <- vapply(
      option_controls,
      function(node) as.character(node$name),
      character(1)
    )
    result_nodes <- collect_jsurvival_nodes(result_def$items)
    clear_with <- unique(unlist(lapply(result_nodes, `[[`, "clearWith")))

    expect_true(
      all(ui_names %in% option_names),
      info = paste(analysis, "contains a UI name without a matching option")
    )
    expect_true(
      all(clear_with %in% option_names),
      info = paste(analysis, "contains an invalid clearWith entry")
    )

    for (render_fun in collect_jsurvival_values(result_def, "renderFun")) {
      pattern <- paste0(
        gsub("[.]", "\\\\.", render_fun),
        "\\s*=\\s*function\\s*\\("
      )
      expect_match(
        source,
        pattern,
        perl = TRUE,
        info = paste(analysis, "does not implement", render_fun)
      )
    }
  }
  audit_skip_absent(jsurvival_absent, jsurvival_audit_root)
})

test_that("jsurvival release and citation versions are synchronized", {
  skip_if_not(jsurvival_source_available, "package source tree not available")

  description <- read.dcf(file.path(jsurvival_audit_root, "DESCRIPTION"))
  module_meta <- yaml::read_yaml(file.path(jsurvival_audit_root, "jamovi", "0000.yaml"))
  citation <- yaml::read_yaml(file.path(jsurvival_audit_root, "CITATION.cff"))
  version <- unname(description[1, "Version"])

  expect_gte(utils::compareVersion(version, "1.0.0"), 0)
  expect_equal(as.character(module_meta$version), version)
  expect_equal(as.character(citation$version), version)
  expect_equal(as.character(citation$`date-released`), unname(description[1, "Date"]))
})

test_that("jsurvival citation catalog contains exactly the required standalone keys", {
  skip_if_not(jsurvival_source_available, "package source tree not available")

  # as.character(): with every analysis absent unlist() gives NULL, which expect_setequal() rejects
  referenced <- unique(as.character(unlist(lapply(jsurvival_present, function(analysis) {
    collect_jsurvival_values(read_jsurvival_definition(analysis, "r"), "refs")
  }))))
  defined <- names(yaml::read_yaml(
    file.path(jsurvival_audit_root, "jamovi", "00refs.yaml")
  )$refs)
  package_name <- unname(read.dcf(
    file.path(jsurvival_audit_root, "DESCRIPTION"),
    fields = "Package"
  )[1, 1])

  expect_setequal(intersect(referenced, defined), referenced)
  if (identical(package_name, "jsurvival")) {
    # An absent analysis's citations stay until the updater rewrites 00refs.yaml: routing, not dead
    # keys. The skip lists them, so a key no absent analysis explains is still in view.
    extra <- setdiff(defined, referenced)
    if (length(extra))
      audit_skip_absent(jsurvival_absent, jsurvival_audit_root,
                        paste("keys no present analysis cites:", paste(extra, collapse = ", ")))
    expect_setequal(defined, referenced)
  }
})

test_that("oddsratio validation rejects cleanly on both audited error paths", {
  description_path <- file.path(jsurvival_audit_root, "DESCRIPTION")
  package_name <- if (file.exists(description_path)) {
    unname(read.dcf(description_path, fields = "Package")[1, 1])
  } else {
    "jsurvival"
  }
  skip_if_not(
    identical(package_name, "jsurvival"),
    "runtime error paths are exercised in the standalone distribution"
  )
  # the class loaded here, not whatever jsurvival is installed: that may be older, or still hold a
  # parked oddsratio
  audit_skip_unloaded("oddsratio")
  oddsratio <- getExportedValue(package_name, "oddsratio")

  empty_data <- data.frame(
    outcome = factor(character(), levels = c("no", "yes")),
    predictor = numeric()
  )
  # Both outcome levels are required (outcomeNegativeLevel, added 2026-10-28); with
  # the negative level unset the analysis shows guidance instead of reaching validation.
  expect_error(
    oddsratio(
      data = empty_data,
      explanatory = "predictor",
      outcome = "outcome",
      outcomeLevel = "yes",
      outcomeNegativeLevel = "no",
      predictorLevel = NULL,
      predictorNegativeLevel = NULL
    ),
    "No data available for analysis",
    fixed = TRUE
  )

  invalid_data <- data.frame(
    outcome = factor(rep("yes", 20), levels = c("no", "yes")),
    predictor = seq_len(20)
  )
  expect_error(
    oddsratio(
      data = invalid_data,
      explanatory = "predictor",
      outcome = "outcome",
      outcomeLevel = "yes",
      outcomeNegativeLevel = "no",
      predictorLevel = NULL,
      predictorNegativeLevel = NULL
    ),
    "Outcome variable must have at least 2 different values for logistic regression",
    fixed = TRUE
  )
})

test_that("symbol entities and fragmented translation calls are absent", {
  skip_if_not(jsurvival_source_available, "package source tree not available")

  sources <- vapply(
    jsurvival_present,
    read_jsurvival_source,
    character(1)
  )
  expect_false(any(grepl("&(mdash|times|ndash|beta|ge);", sources, perl = TRUE)))

  translated <- c("survival", "singlearm")
  absent <- audit_absent(jsurvival_audit_root, translated)
  translation_sources <- vapply(setdiff(translated, absent), read_jsurvival_source, character(1))
  active_lines <- unlist(lapply(strsplit(translation_sources, "\n", fixed = TRUE), function(lines) {
    lines[!grepl("^\\s*#", lines)]
  }))
  expect_false(any(grepl("paste0?\\(\\.\\(", active_lines, perl = TRUE)))
  audit_skip_absent(union(jsurvival_absent, absent), jsurvival_audit_root)
})

test_that("audited backends use selective namespace imports", {
  skip_if_not(jsurvival_source_available, "package source tree not available")

  sources <- vapply(
    jsurvival_present,
    read_jsurvival_source,
    character(1)
  )
  broad_packages <- paste(
    c("dplyr", "finalfit", "glue", "jmvcore", "lubridate", "magrittr", "survival", "survminer"),
    collapse = "|"
  )
  expect_false(any(grepl(
    paste0("#'\\s+@import\\s+(", broad_packages, ")\\b"),
    sources,
    perl = TRUE
  )))
  expect_false(any(grepl("@rawNamespace\\s+import\\(", sources, perl = TRUE)))

  package_name <- unname(read.dcf(
    file.path(jsurvival_audit_root, "DESCRIPTION"),
    fields = "Package"
  )[1, 1])
  if (identical(package_name, "jsurvival")) {
    namespace <- readLines(file.path(jsurvival_audit_root, "NAMESPACE"), warn = FALSE)
    expect_false(any(grepl(
      paste0("^import\\((", broad_packages, ")(,|\\))"),
      namespace,
      perl = TRUE
    )))
    expect_true(any(grepl('^importFrom\\(jmvcore,("[.]"|[.])\\)$', namespace)))
  }
  audit_skip_absent(jsurvival_absent, jsurvival_audit_root)
})

test_that("checkbox labels use noun phrases", {
  skip_if_not(jsurvival_source_available, "package source tree not available")

  action_pattern <- paste0(
    "^(Show|Display|Enable|Use|Include|Perform|Calculate|Find|Extract|Test|",
    "Stratify|Add|Remove)( |$)"
  )

  for (analysis in jsurvival_present) {
    analysis_def <- read_jsurvival_definition(analysis, "a")
    ui_def <- read_jsurvival_definition(analysis, "u")
    option_titles <- setNames(
      vapply(analysis_def$options, function(option) {
        if (is.null(option$title)) "" else as.character(option$title)
      }, character(1)),
      vapply(analysis_def$options, `[[`, character(1), "name")
    )
    checkboxes <- Filter(
      function(node) identical(node$type, "CheckBox"),
      collect_jsurvival_nodes(ui_def$children)
    )

    for (checkbox in checkboxes) {
      # timeinterval's two row-dropping filters keep the verb on purpose: the
      # label must say rows are deleted from every statistic, person-time
      # included (rationale in jamovi/timeinterval.u.yaml, 2026-09-01).
      if (analysis == "timeinterval" &&
          checkbox$name %in% c("remove_negative", "remove_extreme")) next
      label <- checkbox$label
      if (is.null(label) || !nzchar(label)) label <- option_titles[[checkbox$name]]
      expect_false(
        grepl(action_pattern, label),
        info = paste(analysis, checkbox$name, "uses an action-style checkbox label")
      )
    }
  }
  audit_skip_absent(jsurvival_absent, jsurvival_audit_root)
})

test_that("disabled survival-tree scaffolding is not exposed in the UI", {
  skip_if_not(jsurvival_source_available, "package source tree not available")
  audit_skip_absent(
    audit_absent(jsurvival_audit_root, "multisurvival", c("jamovi/%s.a.yaml", "jamovi/%s.u.yaml")),
    jsurvival_audit_root
  )

  analysis_def <- read_jsurvival_definition("multisurvival", "a")
  ui_def <- read_jsurvival_definition("multisurvival", "u")
  option_names <- vapply(analysis_def$options, `[[`, character(1), "name")
  ui_names <- vapply(
    collect_jsurvival_nodes(ui_def$children),
    function(node) as.character(node$name),
    character(1)
  )
  tree_names <- c("use_tree", "min_node", "complexity", "max_depth", "show_terminal_nodes")

  expect_length(intersect(option_names, tree_names), 0L)
  expect_length(intersect(ui_names, tree_names), 0L)
})

test_that("survivalPower support is shipped only where the analysis exists", {
  skip_if_not(jsurvival_source_available, "package source tree not available")

  description <- read.dcf(file.path(jsurvival_audit_root, "DESCRIPTION"))
  module_meta <- yaml::read_yaml(file.path(jsurvival_audit_root, "jamovi", "0000.yaml"))
  analysis_names <- vapply(module_meta$analyses, `[[`, character(1), "name")

  if (identical(unname(description[1, "Package"]), "jsurvival")) {
    expect_false(file.exists(file.path(
      jsurvival_audit_root,
      "R",
      "survivalPower_distributions.R"
    )))
    expect_false(file.exists(file.path(
      jsurvival_audit_root,
      "jamovi",
      "js",
      "survivalPower.events.js"
    )))
  } else {
    expect_true("survivalPower" %in% analysis_names)
  }
})

test_that("audited backends contain no direct code-execution calls", {
  skip_if_not(jsurvival_source_available, "package source tree not available")

  forbidden <- c("eval", "parse", "system", "system2", "shell", "source")
  for (analysis in jsurvival_present) {
    parsed <- parse(
      file.path(jsurvival_audit_root, "R", paste0(analysis, ".b.R")),
      keep.source = TRUE
    )
    parse_data <- getParseData(parsed)
    calls <- parse_data$text[parse_data$token == "SYMBOL_FUNCTION_CALL"]
    expect_equal(
      sort(intersect(calls, forbidden)),
      character(),
      info = paste(analysis, "contains a forbidden execution call")
    )
  }
  audit_skip_absent(jsurvival_absent, jsurvival_audit_root)
})

# A result that changes with the random seed names that seed next to it (Random seed option).
test_that("seed-dependent jsurvival results show the seed that drew them", {
  wanted <- c("survival", "multisurvival", "lassocox")
  loaded <- audit_loaded(wanted)
  skip_if_not_installed("glmnet")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  shown <- "Random seed: 777"
  notes <- function(table) unname(vapply(table$notes, function(n) n$note, ""))
  run <- function(name, data, ...) {
    a <- get(paste0(name, "Class"), envir = jsurvival_test_ns(), inherits = FALSE)$new(options = get(paste0(name, "Options"), envir = jsurvival_test_ns(), inherits = FALSE)$new(...), data = data)
    quiet(a$init())
    quiet(a$run())
    a
  }
  set.seed(9)
  n <- 160
  d <- data.frame(x1 = stats::rnorm(n), x2 = stats::rnorm(n), x3 = stats::rnorm(n), x4 = stats::rnorm(n),
                  age = stats::rnorm(n, 60, 10), trt = factor(sample(c("A", "B"), n, TRUE)))
  d$time <- stats::rexp(n, exp(0.6 * d$x1 + 0.4 * (d$trt == "B")) / 24)
  d$status <- stats::rbinom(n, 1, 0.75)
  d$event <- factor(ifelse(d$status == 1, "Yes", "No"))

  if ("survival" %in% loaded) {
    sv <- run("survival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "1", explanatory = "trt",
              bootstrapValidation = TRUE, bootstrapValN = 50, seed = 777)
    expect_true(shown %in% notes(sv$results$bootstrapValidationTable))
  }

  if ("multisurvival" %in% loaded) {
    ms <- run("multisurvival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
              explanatory = "trt", contexpl = "age", ci_optimism = TRUE, ci_optimism_boot = 50, seed = 777)
    expect_true(shown %in% notes(ms$results$cindexValidation))
  }

  if ("lassocox" %in% loaded) {
    lc <- run("lassocox", d, elapsedtime = "time", outcome = "event", outcomeLevel = "Yes", censorLevel = "No",
              explanatory = c("x1", "x2", "x3", "x4", "age"), random_seed = 777,
              cv_plot = FALSE, coef_plot = FALSE, survival_plot = FALSE)
    expect_true(shown %in% notes(lc$results$modelSummary))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-09-16 meddecide [LOW] DONE (same class): tables whose row set is fixed by the code or by
#   an option have their rows before .run(); a statistic that cannot be computed stays as a blank row
#   rather than vanishing, so "not estimable" is distinguishable from "never tried"
test_that("fixed-row jsurvival tables are scaffolded before .run()", {
  wanted <- c("survival", "singlearm", "multisurvival")
  loaded <- audit_loaded(wanted)
  after_init <- function(name, data, ...) {
    a <- get(paste0(name, "Class"), envir = jsurvival_test_ns(), inherits = FALSE)$new(options = get(paste0(name, "Options"), envir = jsurvival_test_ns(), inherits = FALSE)$new(...), data = data)
    suppressWarnings(suppressMessages(a$init()))
    function(table) unlist(a$results[[table]]$rowKeys)
  }
  set.seed(10)
  n <- 80
  d <- data.frame(time = round(stats::rexp(n, 0.025) + 1, 2), status = stats::rbinom(n, 1, 0.7),
                  trt = factor(sample(c("A", "B"), n, TRUE)), age = stats::rnorm(n, 60, 10))
  if ("survival" %in% loaded) {
    sv <- after_init("survival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "1", explanatory = "trt",
                     calibration_curves = TRUE, use_parametric = TRUE, compare_distributions = TRUE)
    expect_identical(sv("calibrationTable"), c("slope", "meancal", "mae", "cindex"))
    expect_identical(sv("parametricModelComparison"),
                     c("exp", "weibull", "lnorm", "llogis", "gamma", "gengamma", "gompertz"))
  }
  if ("singlearm" %in% loaded) {
    sa <- after_init("singlearm", d, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
                     advancedDiagnostics = TRUE)
    expect_identical(sa("dataQualityTable"),
                     c("n_total", "n_events", "event_rate", "followup_min", "followup_max", "median_followup",
                       "time_complete", "outcome_complete"))
  }
  if ("multisurvival" %in% loaded) {
    ms <- after_init("multisurvival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
                     explanatory = "trt", contexpl = "age", ci_optimism = TRUE)
    expect_identical(ms("cindexValidation"), c("apparent", "optimism", "corrected"))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-09-15 jsurvival [LOW] DONE: image state holds what is drawn, never patient rows
# or a model fit; the nomogram stores its rms::nomogram object (guide §17)
test_that("jsurvival image states hold drawing data, not patient rows", {
  wanted <- "oddsratio"
  if ("oddsratio" %in% audit_loaded(wanted)) {
    set.seed(3)
    n <- 200
    d <- data.frame(grp = factor(sample(c("A", "B"), n, TRUE)), age = round(stats::rnorm(n, 60, 10)))
    risk <- stats::plogis(-1 + 0.8 * (d$grp == "B") + 0.02 * (d$age - 60))
    d$y <- factor(ifelse(stats::runif(n) < risk, "Dead", "Alive"))
    a <- get("oddsratioClass", envir = jsurvival_test_ns(), inherits = FALSE)$new(
      options = get("oddsratioOptions", envir = jsurvival_test_ns(), inherits = FALSE)$new(explanatory = c("grp", "age"), outcome = "y",
                                            outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                                            showNomogram = TRUE),
      data = d)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    st <- a$results$plot_nomogram$state
    expect_identical(names(st), "nom")
    expect_s3_class(st$nom, "nomogram")
    has_rows <- function(x) is.data.frame(x) || (is.list(x) && any(vapply(x, has_rows, logical(1))))
    expect_false(has_rows(st))
    # what a reopened .omv has: no private cache, only the saved state
    a$.__enclos_env__$private$.nom_object <- NULL
    f <- tempfile(fileext = ".png")
    a$results$plot_nomogram$saveAs(f)
    expect_gt(file.size(f), 5000)
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-09-15 jsurvival [LOW] DONE: cleaning and suitability delegate their
#   coding/design and collinearity/PH phases without changing the fitted inputs.
test_that("lassocox extracted outcome-coding, design-matrix, and suitability helpers match .cleanData()", {
  wanted <- "lassocox"
  skip_if_not_installed("glmnet")
  if ("lassocox" %in% audit_loaded(wanted)) {
    set.seed(42)
    n <- 80
    d <- data.frame(
      time = round(stats::rexp(n, 0.05) + 0.5, 2),
      event = factor(ifelse(stats::rbinom(n, 1, 0.6) == 1, "Event", "Censored")),
      x1 = stats::rnorm(n),
      x2 = stats::rnorm(n),
      grp = factor(sample(c("Ref", "Alt"), n, replace = TRUE), levels = c("Ref", "Alt"))
    )
    a <- get("lassocoxClass", envir = jsurvival_test_ns(), inherits = FALSE)$new(
      options = get("lassocoxOptions", envir = jsurvival_test_ns(), inherits = FALSE)$new(
        elapsedtime = "time",
        outcome = "event",
        outcomeLevel = "Event",
        censorLevel = "Censored",
        explanatory = c("x1", "x2", "grp"),
        suitabilityCheck = TRUE,
        cv_plot = FALSE,
        coef_plot = FALSE,
        survival_plot = FALSE
      ),
      data = d
    )
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    priv <- a$.__enclos_env__$private

    cleaned <- suppressWarnings(priv$.cleanData())
    enc <- priv$.encodeOutcome(d$event)
    expect_identical(enc$status, cleaned$status)
    expect_identical(enc$event_level_used, "Event")
    expect_identical(enc$censor_level_used, "Censored")

    dm <- suppressWarnings(priv$.buildDesignMatrix(
      d[c("x1", "x2", "grp")],
      !is.na(d$time) & !is.na(enc$status),
      rep(TRUE, n),
      sum(enc$status == 1)
    ))
    expect_identical(dm$X, cleaned$X)
    expect_identical(dm$encoding, cleaned$encoding)

    col_check <- priv$.assessCollinearity(cleaned)
    expect_true(col_check$color %in% c("green", "yellow", "red"))
    ph_check <- priv$.assessPhAssumption(cleaned, c(1L, 2L))
    expect_true(ph_check$color %in% c("green", "yellow", "red"))
  }
  audit_skip_unloaded(wanted)
})

test_that("pre-release mathematical and clinical edge cases remain guarded", {
  wanted <- c("outcomeorganizer", "datetimeconverter", "survival", "survivalcont")
  loaded <- audit_loaded(wanted)
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  run <- function(name, data, ...) {
    a <- get(paste0(name, "Class"), envir = jsurvival_test_ns(), inherits = FALSE)$new(options = get(paste0(name, "Options"), envir = jsurvival_test_ns(), inherits = FALSE)$new(...), data = data)
    quiet(a$init())
    quiet(a$run())
    a
  }

  if ("outcomeorganizer" %in% loaded) {
    d_oo <- data.frame(
      id = c("P1", "P1", "P1"),
      time = c(5, 10, 15),
      status = factor(c("Alive", "Dead", NA), levels = c("Alive", "Dead"))
    )
    oo <- run("outcomeorganizer", d_oo, outcome = "status", outcomeLevel = "Dead",
              patientID = "id", followupTime = "time", useHierarchy = TRUE, eventPriority = 1)
    oo_priv <- oo$.__enclos_env__$private
    cleaned <- quiet(oo_priv$.organizeOutcomes(oo_priv$.getData()))
    expect_identical(as.integer(cleaned$mydata$myoutcome), c(0L, 1L, NA_integer_))
  }

  if ("datetimeconverter" %in% loaded) {
    d_dt <- data.frame(dt = as.Date(c("2023-06-15", "2023-12-01")))
    dtc <- run("datetimeconverter", d_dt, datetime_var = "dt", timezone = "America/New_York",
               extract_day = TRUE)
    prep <- quiet(dtc$.__enclos_env__$private$.prepareDatetimeInput(d_dt$dt))
    expect_identical(as.integer(lubridate::day(prep$parsed_dates)), c(15L, 1L))
  }

  if ("survival" %in% loaded) {
    set.seed(11)
    d_sv <- data.frame(
      time = c(rep(10, 8), seq(12, 30, length.out = 22)),
      status = c(rep(1, 15), rep(0, 15)),
      grp = factor(rep(c("A", "B"), each = 15))
    )
    sv <- run("survival", d_sv, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
              explanatory = "grp", rmst_analysis = TRUE, rmst_tau = 5)
    rmst_df <- sv$results$rmstTable$asDF
    expect_equal(nrow(rmst_df), 2L)
    expect_equal(as.numeric(rmst_df$rmst), c(5, 5))
    expect_equal(as.numeric(rmst_df$se), c(0, 0))
  }

  if ("survivalcont" %in% loaded) {
    set.seed(12)
    d_sc <- data.frame(
      time = seq(1, 40, length.out = 40),
      status = c(rep(1, 12), rep(0, 28)),
      marker = seq(10, 50, length.out = 40)
    )
    sc <- run("survivalcont", d_sc, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
              contexpl = "marker", findcut = TRUE, showSummaries = TRUE)
    med_txt <- as.character(sc$results$medianSummary$content)
    expect_false(grepl("NA \\[NA - NA", med_txt))
  }

  audit_skip_unloaded(wanted)
})

# library-audit 2026-09-15 jsurvival [LOW] DONE: reviewed entry points delegate phases;
#   endpoint coding and optional censoring must not grow back into one orchestration body.
test_that("reviewed survival orchestration methods remain readable phase entry points", {
  sites <- list(
    timeinterval = ".run", oddsratio = ".run",
    outcomeorganizer = c(".run", ".organizeOutcomes"),
    datetimeconverter = ".run", survivalcont = ".run",
    lassocox = c(".cleanData", ".assessSuitability")
  )
  for (name in audit_loaded(names(sites))) {
    methods <- get(paste0(name, "Class"), envir = jsurvival_test_ns(), inherits = FALSE)$private_methods
    for (method in sites[[name]]) {
      # Deparse measures executable structure independently of comment density.
      expect_true(length(deparse(body(methods[[method]]), width.cutoff = 100L)) <= 200L,
        info = paste(name, method))
    }
  }
  audit_skip_unloaded(names(sites))
})


# R1: compare the rendered probabilities with an independent baseline-hazard oracle.
.sac_ns <- function() {
  for (p in local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
      read.dcf(description, fields = "Package")[1, 1]
    } else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(package))
      stop("The package under test could not be determined.")
    package
  }))
    if (p %in% loadedNamespaces()) return(asNamespace(p))
  stop("Load the analysis namespace before running this regression")
}
.sac_data <- function() {
  set.seed(1893); n <- 360
  site <- factor(sample(c("low", "high"), n, TRUE))
  group <- factor(ifelse(runif(n) < ifelse(site == "high", .85, .15), "B", "A"))
  age <- runif(n, 35, 85)
  data.frame(time = rexp(n, .02 * ifelse(site == "high", 6, 1) * exp(.025 * (age - 60))),
             event = rbinom(n, 1, .8), group = group, age = age, site = site)
}
.sac_run <- function(d, mode = "none", ...) {
  opts <- list(elapsedtime = "time", outcome = "event", outcomeLevel = "1",
    explanatory = "group", dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    age_adjustment = TRUE, age_variable = "age", adjusted_curves = TRUE, cutp = "6,12")
  if (mode %in% c("site", "cross"))
    opts <- c(opts, list(stratified_cox = TRUE, strata_variable = "site"))
  if (mode %in% c("age", "cross")) opts$age_stratified_cox <- TRUE
  opts <- utils::modifyList(opts, list(...), keep.null = TRUE)
  ns <- .sac_ns()
  a <- get("survivalClass", ns, inherits = FALSE)$new(options = do.call(get("survivalOptions", ns, inherits = FALSE)$new, opts), data = d)
  a$init(); suppressMessages(a$run())
  a
}
.sac_plot <- function(a) {
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  p <- a$.__enclos_env__$private
  ok <- p$.plotAdjustedCurves(a$results$adjustedCurvesPlot, ggplot2::theme_minimal(), list(palette = "jmv"))
  testthat::expect_true(isTRUE(ok))
  ggplot2::last_plot()$data
}
.sac_oracle <- function(d, mode, times) {
  age_strata <- mode %in% c("age", "cross")
  site_strata <- mode %in% c("site", "cross")
  d <- d[stats::complete.cases(d[, c("time", "event", "group", "age",
    if (site_strata) "site")]), , drop = FALSE]
  d$band <- cut(d$age, c(-Inf, 50, 65, 75, Inf), include.lowest = TRUE)
  d$stratum <- if (age_strata && site_strata) interaction(d$site, d$band, drop = TRUE)
    else if (age_strata) d$band else if (site_strata) d$site else factor("all")
  rhs <- c("group", if (!age_strata) "age", if (age_strata || site_strata) "strata(stratum)")
  f <- stats::as.formula(paste("survival::Surv(time,event) ~", paste(rhs, collapse = " + ")))
  fit <- survival::coxph(f, d, model = TRUE)
  bh <- survival::basehaz(fit, centered = FALSE)
  rows <- lapply(levels(d$group), function(g) {
    nd <- d; nd$group <- factor(g, levels = levels(d$group))
    risk <- exp(stats::predict(fit, nd, type = "lp", reference = "zero"))
    s <- vapply(times, function(t) {
      h <- vapply(as.character(nd$stratum), function(k) {
        use <- bh$time <= t
        if ("strata" %in% names(bh)) use <- use & as.character(bh$strata) == k
        if (any(use)) tail(bh$hazard[use], 1) else 0
      }, 0)
      mean(exp(-h * risk))
    }, numeric(1))
    data.frame(group = g, time = times, surv = s)
  })
  list(curves = do.call(rbind, rows), fit = fit, data = d)
}
.sac_at <- function(curves, groups, times) {
  key <- if ("group" %in% names(curves)) "group" else "variable"
  unlist(lapply(groups, function(g) vapply(times, function(t) {
    rows <- curves[as.character(curves[[key]]) == g & curves$time <= t, , drop = FALSE]
    if (nrow(rows)) tail(rows$surv, 1) else 1
  }, 0)), use.names = FALSE)
}

testthat::test_that("adjusted curves honor baseline, age and crossed stratification", {
  d <- .sac_data(); times <- c(1, 3, 6)
  for (mode in c("none", "site", "age", "cross")) {
    a <- .sac_run(d, mode); actual <- .sac_plot(a)
    ref <- .sac_oracle(d, mode, times)
    testthat::expect_equal(.sac_at(actual, levels(d$group), times), ref$curves$surv,
                          tolerance = 1e-8, info = mode)
    testthat::expect_equal(a$results$ageAdjustedCoxTable$asDF$multi_hr[1],
      unname(exp(stats::coef(ref$fit)["groupB"])), info = mode)
  }
})

testthat::test_that("standardized curves stop at common stratum follow-up and retain source exclusions", {
  d <- .sac_data(); d$time[d$site == "high"] <- pmin(d$time[d$site == "high"], 8)
  d$event[d$site == "high" & d$time == 8] <- 0
  d$age[c(2, 11)] <- NA; d$site[4] <- NA
  rownames(d) <- as.character(seq_len(nrow(d)) * 3L)
  a <- .sac_run(d, "site", uselandmark = TRUE, landmark = 1)
  actual <- .sac_plot(a)
  use <- d[d$time > 1, , drop = FALSE]; use$time <- use$time - 1
  ref <- .sac_oracle(use, "site", c(1, 3, 6))
  testthat::expect_equal(.sac_at(actual, levels(d$group), c(1, 3, 6)), ref$curves$surv,
                        tolerance = 1e-8)
  testthat::expect_lte(max(actual$time), min(tapply(ref$data$time, ref$data$site, max)))
})

testthat::test_that("adjusted curve state holds coordinates and renders after dataset-free restoration", {
  a <- .sac_run(.sac_data(), "cross")
  state <- a$results$adjustedCurvesPlot$state
  testthat::expect_false("plot_data" %in% names(state))
  restored <- .sac_run(.sac_data(), "cross")
  restored$results$adjustedCurvesPlot$setState(unserialize(serialize(state, NULL)))
  restored$.__enclos_env__$private$.data <- NULL
  testthat::expect_equal(.sac_plot(restored), .sac_plot(a))
})

testthat::test_that("adjusted curves invalidate on every stratification control", {
  ns <- .sac_ns(); result <- get("survivalResults", ns, inherits = FALSE)$new(get("survivalOptions", ns, inherits = FALSE)$new())
  clear <- result$adjustedCurvesPlot$.__enclos_env__$private$.clearWith
  testthat::expect_true(all(c("stratified_cox", "strata_variable", "age_stratified_cox",
                             "age_group_cutpoints") %in% clear))
})


.fr_ns <- function() {
  for(p in local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
      read.dcf(description, fields = "Package")[1, 1]
    } else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(package))
      stop("The package under test could not be determined.")
    package
  })) if(p %in% loadedNamespaces()) return(asNamespace(p))
  stop('Load the analysis namespace first')
}
.fr_data <- function() {
  set.seed(2811);n<-350
  d<-data.frame(arm=factor(sample(c('Control','Treated'),n,TRUE)),
    age=runif(n,40,80),stage=factor(sample(c('I','II','III'),n,TRUE)),marker=rnorm(n))
  d$time<-rexp(n,.02*exp(.3*(d$arm=='Treated')+.02*(d$age-60)+.15*d$marker))+.1
  d$event<-rbinom(n,1,.8);d
}
.fr_run <- function(d,style,interactions=list(c('arm','age'))) {
  ns<-.fr_ns();o<-get('multisurvivalOptions',ns, inherits = FALSE)$new(elapsedtime='time',outcome='event',
    outcomeLevel='1',explanatory=c('arm','stage'),contexpl=c('age','marker'),
    dod=NULL,dooc=NULL,awd=NULL,awod=NULL,hr=TRUE,sty=style,interactions=interactions)
  a<-get('multisurvivalClass',ns, inherits = FALSE)$new(options=o,data=d);a$init();suppressWarnings(suppressMessages(a$run()));a
}
.fr_render <- function(a,style) {
  grDevices::pdf(NULL);on.exit(grDevices::dev.off(),add=TRUE)
  p<-a$.__enclos_env__$private;im<-a$results[[if(style=='t1')'plot' else 'plot3']]
  ok<-suppressWarnings(suppressMessages(if(style=='t1')p$.plot(im,ggplot2::theme_minimal(),list(palette='jmv')) else p$.plot3(im,ggplot2::theme_minimal(),list(palette='jmv'))))
  testthat::expect_true(isTRUE(ok));ggplot2::last_plot()
}

# A coefficient name as multisurvival's model spells it: "armB" -> toB64("arm") with "B".
rows_audit_term <- function(term, vars = c("arm", "stage", "sex", "site", "age", "marker")) {
  one <- function(part) {
    var <- vars[startsWith(part, vars)]
    paste0(jmvcore::toB64(var), substring(part, nchar(var) + 1L))
  }
  vapply(strsplit(term, ":", fixed = TRUE), function(x) paste(vapply(x, one, ""), collapse = ":"), "")
}

testthat::test_that('both interaction forest styles retain conditional rows and ratio-of-HR meaning',{
  d<-.fr_data()
  for(style in c('t1','t3')) {
    a<-.fr_run(d,style);p<-.fr_render(a,style)
    caption<-gsub('[[:space:]]+',' ',paste(p$labels$caption,collapse=' '))
    testthat::expect_match(caption,'age = 0',fixed=TRUE,info=style)
    testthat::expect_match(caption,'outside the observed range',fixed=TRUE,info=style)
    testthat::expect_match(caption,'ratios of hazard ratios',fixed=TRUE,info=style)
    wanted<-c('term','estimate','lower','upper','label','estimable')
    has<-is.data.frame(p$data)&&all(wanted %in% names(p$data))
    testthat::expect_true(has,info=paste(style,'each fitted coefficient must have its own labelled row'))
    if(!has)next
    fit<-survival::coxph(survival::Surv(time,event)~arm+stage+age+marker+arm:age,d)
    cf<-stats::coef(fit);se<-sqrt(diag(stats::vcov(fit)));z<-stats::qnorm(.975)
    testthat::expect_equal(p$data$term,rows_audit_term(names(cf)),info=style)
    testthat::expect_equal(p$data$estimate,unname(exp(cf)),tolerance=1e-10,info=style)
    testthat::expect_equal(p$data$lower,unname(exp(cf-z*se)),tolerance=1e-10,info=style)
    testthat::expect_equal(p$data$upper,unname(exp(cf+z*se)),tolerance=1e-10,info=style)
    testthat::expect_match(p$data$label[match(rows_audit_term('armTreated'),p$data$term)],'age = 0',fixed=TRUE)
    testthat::expect_match(p$data$label[match(rows_audit_term('age'),p$data$term)],'arm = Control',fixed=TRUE)
    testthat::expect_match(p$data$label[match(rows_audit_term('armTreated:age'),p$data$term)],'ratio of hazard ratios',fixed=TRUE)
  }
})

testthat::test_that('multi-level and higher-order forest interactions retain all design-matrix rows',{
  d<-.fr_data()
  for(terms in list(list(c('stage','arm')),list(c('stage','arm','age')))) {
    a<-.fr_run(d,'t1',terms);p<-.fr_render(a,'t1');fit<-a$.__enclos_env__$private$.cox_model()
    has<-is.data.frame(p$data)&&all(c('term','label')%in%names(p$data))
    testthat::expect_true(has)
    if(has) {
      testthat::expect_equal(p$data$term,names(stats::coef(fit)))
      testthat::expect_equal(length(unique(p$data$label)),length(stats::coef(fit)))
    }
  }
})

testthat::test_that('non-interaction models keep their existing forest rendering',{
  a<-.fr_run(.fr_data(),'t1',list());p<-.fr_render(a,'t1')
  testthat::expect_null(p$labels$caption)
})

testthat::test_that('restored interaction forests reserve the complete caption layout', {
  for (style in c('t1', 't3')) {
    a <- .fr_run(.fr_data(), style)
    im <- a$results[[if (style == 't1') 'plot' else 'plot3']]
    testthat::expect_setequal(names(im$state), c('has_competing', 'forest_size'))
    size <- im$state$forest_size
    testthat::expect_length(size, 4L)
    im$setSize2(600, 450)
    # The native lifecycle calls postInit after loading the previous drawing state.
    a$.__enclos_env__$private$.postInit()
    ip <- im$.__enclos_env__$private
    if (length(size) == 4L) for (i in seq_along(size))
      testthat::expect_equal(ip[[c('.widthM', '.heightM', '.widthB', '.heightB')[i]]], size[i])
  }
})

# library-audit 2026-11-20 jsurvival [HIGH] DONE: computed values are rows of a Table -- no HTML
# cell that splices a value, no printed model object, in any analysis or the event-indicator helper
test_that("jsurvival computed values are Table rows, not HTML grids or printed text", {
  helper <- file.path(jsurvival_audit_root, "R", "utils-eventindicator.R")
  skip_if_not(file.exists(helper), "package source tree not available")
  code_of <- function(path) {
    lines <- readLines(path, warn = FALSE)
    paste(lines[!grepl("^\\s*#", lines)], collapse = "\n")
  }
  sources <- c(
    vapply(file.path(jsurvival_audit_root, "R", paste0(jsurvival_present, ".b.R")), code_of, ""),
    code_of(helper))
  names(sources) <- c(jsurvival_present, "utils-eventindicator")

  # A printed object pushed into a result, and a table cell that splices anything but a
  # translated literal (help tables splice .() / .fmt() only).
  printed <- "setContent\\(\\s*paste0?\\(\\s*(utils::)?capture\\.output\\(\\s*print\\("
  data_cell <- "<t[dh]\\b[^>]*>\\s*\\\\?[\"']\\s*,\\s*(?!\\s|\\.\\(|\\.fmt\\(|jmvcore::format\\(|[\"'])"
  for (name in names(sources)) {
    expect_false(grepl(printed, sources[[name]], perl = TRUE), info = paste(name, "prints an object into a result"))
    expect_false(grepl(data_cell, sources[[name]], perl = TRUE), info = paste(name, "splices a value into an HTML cell"))
  }
  expect_false(grepl("<table|<tr", sources[["utils-eventindicator"]]))

  tables <- list(
    survival = c("eventRecodeTable", "cox_phTable"),
    multisurvival = c("eventRecodeTable", "cox_phTable", "adjustedCoxPHTable", "nomogramPoints", "nomogramRisk"),
    singlearm = "eventRecodeTable", survivalcont = "eventRecodeTable",
    outcomeorganizer = "eventRecodeTable", datetimeconverter = "qualityCounts")
  for (analysis in intersect(names(tables), jsurvival_present)) {
    items <- read_jsurvival_definition(analysis, "r")$items
    types <- stats::setNames(vapply(items, function(i) i$type, ""), vapply(items, function(i) i$name, ""))
    expect_identical(unname(types[tables[[analysis]]]), rep("Table", length(tables[[analysis]])), info = analysis)
  }

  wanted <- c("survival", "multisurvival")
  set.seed(20261120)
  n <- 240
  d <- data.frame(
    time = round(stats::rexp(n, 0.05) + 0.5, 2),
    status = factor(sample(c("Alive", "Dead"), n, TRUE, prob = c(0.4, 0.6))),
    arm = factor(sample(c("A", "B"), n, TRUE)),
    grade = factor(sample(c("G1", "G2", "G3"), n, TRUE)),
    age = round(stats::rnorm(n, 60, 10)))
  d$status[1:6] <- NA
  run <- function(analysis, ...) {
    a <- get(paste0(analysis, "Class"), envir = jsurvival_test_ns(), inherits = FALSE)$new(
      options = get(paste0(analysis, "Options"), envir = jsurvival_test_ns(), inherits = FALSE)$new(
        elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", ph_cox = TRUE, ...),
      data = d)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a$results
  }
  zph_rows <- function(fit) {
    tab <- survival::cox.zph(fit)$table
    data.frame(term = rownames(tab), chisq = unname(tab[, "chisq"]),
               df = as.integer(round(tab[, "df"])), p = unname(tab[, "p"]))
  }
  ok <- d[!is.na(d$status), ]
  ok$event <- as.integer(ok$status == "Dead")
  recode_n <- c(sum(ok$event == 1), sum(ok$event == 0), sum(is.na(d$status)))

  if ("survival" %in% audit_loaded(wanted)) {
    r <- run("survival", explanatory = "arm")
    expect_equal(r$eventRecodeTable$asDF$n, recode_n)
    expect_match(r$eventRecodeTable$asDF$levels[1], "Dead", fixed = TRUE)
    expect_false(grepl("<table|<tr", r$eventRecodeInfo$content))
    got <- r$cox_phTable$asDF
    want <- zph_rows(survival::coxph(survival::Surv(time, event) ~ arm, data = ok))
    expect_equal(got$term, want$term)
    expect_equal(got$chisq, want$chisq, tolerance = 1e-6)
    expect_equal(got$df, want$df)
    expect_equal(got$p, want$p, tolerance = 1e-6)
  }
  if ("multisurvival" %in% audit_loaded(wanted)) {
    r <- run("multisurvival", explanatory = c("arm", "grade"), contexpl = "age",
             ac = TRUE, adjexplanatory = "arm", ac_summary = TRUE, showNomogram = TRUE, cutp = "12, 24")
    expect_equal(r$eventRecodeTable$asDF$n, recode_n)
    adj <- r$adjustedCoxPHTable$asDF
    expect_gt(nrow(adj), 1)
    expect_identical(adj$term[nrow(adj)], "GLOBAL")
    expect_true(all(adj$p >= 0 & adj$p <= 1))
    expect_false(isTRUE(r$adjustedCoxPH$visible))
    pts <- r$nomogramPoints$asDF
    expect_true(all(c("arm", "grade", "age") %in% pts$variable))
    expect_true(is.numeric(pts$points) && max(pts$points) == 100)
    risk <- r$nomogramRisk$asDF
    expect_gt(nrow(risk), 1)
    expect_true(all(risk$risk > 0 & risk$risk < 1))
    expect_false(grepl("<table|<tr", r$nomogram_display$content))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-11-20 jsurvival [LOW] PARTIAL: the recode caveats and every explanation panel
# reach the translator as whole paragraphs; sentences built around values in other methods are
# listed by release_gate.py check_untranslated_prose and are converted method by method
test_that("jsurvival explanation panels and recode caveats go through the translator", {
  # Pseudo-translate: every .() string comes back in guillemets, so English left outside them is
  # text the catalogue never sees, and a nested mark is a translated fragment spliced into another.
  mark <- function(text, n = 1) paste0("«", text, "»")
  untranslated <- function(html) {
    text <- gsub("<style.*?</style>", " ", paste(html, collapse = " "), perl = TRUE)
    text <- gsub("«[^»]*»", " ", text)
    text <- gsub("\\s+", " ", gsub("<[^>]*>", " ", text))
    regmatches(text, gregexpr("[A-Za-z][A-Za-z'/-]*(?: [A-Za-z(][A-Za-z'/().,;:-]*){3,}", text, perl = TRUE))[[1]]
  }
  panels <- function(analysis, data, ...) {
    options <- get(paste0(analysis, "Options"), envir = jsurvival_test_ns(), inherits = FALSE)$new(showExplanations = TRUE, ...)
    assign(".translator", list(translate = mark), envir = options$.__enclos_env__$private)
    a <- get(paste0(analysis, "Class"), envir = jsurvival_test_ns(), inherits = FALSE)$new(options = options, data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    items <- a$results$items
    keep <- vapply(items, function(i) inherits(i, "Html") &&
                     (grepl("Explanation$", i$name) || identical(i$name, "eventRecodeInfo")), logical(1))
    content <- lapply(items[keep], function(i) i$content)
    names(content) <- vapply(items[keep], function(i) i$name, "")
    content[nzchar(gsub("<[^>]*>|\\s", "", unlist(content)))]
  }

  set.seed(20261120)
  n <- 200
  d <- data.frame(
    time = round(stats::rexp(n, 0.05) + 0.5, 2),
    status = factor(sample(c("Alive", "Dead"), n, TRUE, prob = c(0.4, 0.6))),
    arm = factor(sample(c("A", "B"), n, TRUE)),
    age = round(stats::rnorm(n, 60, 10)))
  runs <- list(
    singlearm = function() panels("singlearm", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
                                  person_time = TRUE, baseline_hazard = TRUE),
    survival = function() panels("survival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
                                 explanatory = "arm", person_time = TRUE, rmst_analysis = TRUE,
                                 residual_diagnostics = TRUE, ph_cox = TRUE),
    survivalcont = function() panels("survivalcont", d, elapsedtime = "time", outcome = "status",
                                     outcomeLevel = "Dead", contexpl = "age", findcut = TRUE))
  wanted <- names(runs)
  for (analysis in audit_loaded(wanted)) {
    shown <- runs[[analysis]]()
    expect_gte(length(shown), 3L)
    expect_true("eventRecodeInfo" %in% names(shown), info = analysis)
    for (name in names(shown)) {
      expect_identical(untranslated(shown[[name]]), character(0), info = paste(analysis, name))
      expect_false(grepl("«[^»]*«", shown[[name]]), info = paste(analysis, name, "nests"))
    }
  }

  # The zero-event and disease-free caveats, through the file-level helper's caller translator.
  helpers <- intersect(local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
      read.dcf(description, fields = "Package")[1, 1]
    } else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(package))
      stop("The package under test could not be determined.")
    package
  }), loadedNamespaces())
  if (length(helpers) > 0) {
    ns <- asNamespace(helpers[1])
    define <- get(".defineEventIndicator", envir = ns, inherits = FALSE)
    describe <- get(".describeEventIndicator", envir = ns, inherits = FALSE)
    caller <- function(res) { self <- list(options = list(translate = mark)); describe(res, "Outcome") }
    zero <- define(factor(c("Alive", "Alive", "Alive"), levels = c("Alive", "Dead")), outcomeLevel = "Dead")
    dfs <- define(factor(rep(c("DOD", "DOOC", "AWOD"), 5)), multievent = TRUE, analysistype = "dfs",
                  dod = "DOD", dooc = "DOOC", awd = "AWD", awod = "AWOD", outcome_name = "Outcome")
    for (res in list(zero, dfs)) {
      expect_null(res$error)
      html <- caller(res)
      expect_match(html, "«")
      expect_identical(untranslated(html), character(0))
    }
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-11-20 jsurvival [LOW] DONE: one route per plot - a curve image draws from the
#   rows and labels in its own state and never loads the dataset, and the rows go only to the
#   images that are switched on (guide section 17)
test_that("jsurvival curve images draw from state alone and only switched-on images hold rows", {
  has_rows <- function(x) is.data.frame(x) || (is.list(x) && any(vapply(x, has_rows, logical(1))))
  set.seed(20261120)
  n <- 160
  d <- data.frame(
    time = round(stats::rexp(n, 0.05) + 0.5, 2),
    status = factor(sample(c("Alive", "Dead"), n, TRUE, prob = c(0.4, 0.6))),
    cause = factor(sample(c("AWOD", "AWD", "DOD", "DOOC"), n, TRUE)),
    age = round(stats::rnorm(n, 60, 10)))
  d[["Treatment Arm"]] <- factor(sample(c("A", "B"), n, TRUE))
  run <- function(analysis, ...) {
    a <- get(paste0(analysis, "Class"), envir = jsurvival_test_ns(), inherits = FALSE)$new(options = get(paste0(analysis, "Options"), envir = jsurvival_test_ns(), inherits = FALSE)$new(...), data = d)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a
  }
  state <- function(a, name) a$results$get(name)$state
  # What a resize, an export and a reopened .omv have: no dataset and no per-run cache.
  redraws <- function(a, name) {
    p <- a$.__enclos_env__$private
    for (field in intersect(c(".data", ".cachedGetData"), names(p))) assign(field, NULL, envir = p)
    f <- tempfile(fileext = ".png")
    ok <- tryCatch({ suppressWarnings(suppressMessages(a$results$get(name)$saveAs(f))); TRUE },
                   error = function(e) FALSE)
    ok && file.exists(f) && file.size(f) > 5000
  }
  wanted <- c("survival", "singlearm", "survivalcont")
  loaded <- audit_loaded(wanted)

  if ("survival" %in% loaded) {
    km <- c("plot", "plot2", "plot3", "plot6", "plot7")
    a <- run("survival", elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
             explanatory = "Treatment Arm", sc = TRUE, ce = FALSE, ch = FALSE, kmunicate = FALSE,
             loglog = FALSE)
    for (name in km) expect_false(a$results$get(name)$requiresData, info = name)
    expect_identical(ncol(state(a, "plot")$cleanData), 3L)   # time, status, group: no bookkeeping columns
    expect_identical(state(a, "plot")$title2, "Treatment Arm")
    for (name in setdiff(km, "plot")) expect_null(state(a, name), info = paste("survival", name))
    expect_true(redraws(a, "plot"))
    all_on <- run("survival", elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
                  explanatory = "Treatment Arm", sc = TRUE, ce = TRUE, ch = TRUE, kmunicate = TRUE,
                  loglog = TRUE)
    for (name in km) expect_true(redraws(all_on, name), info = paste("survival", name))
  }

  if ("singlearm" %in% loaded) {
    others <- c("plot2", "plot3", "plot6", "baselineHazardPlot", "smoothedHazardPlot")
    a <- run("singlearm", elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", sc = TRUE)
    expect_identical(ncol(state(a, "plot")$cleanData), 3L)
    expect_null(state(a, "plot_cif"))
    for (name in others) expect_null(state(a, name), info = paste("singlearm", name))
    all_on <- run("singlearm", elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", sc = TRUE,
                  ce = TRUE, ch = TRUE, kmunicate = TRUE, baseline_hazard = TRUE, hazard_smoothing = TRUE)
    for (name in c("plot", others)) expect_true(redraws(all_on, name), info = paste("singlearm", name))
    cr <- run("singlearm", elapsedtime = "time", outcome = "cause", outcomeLevel = "DOD", sc = TRUE,
              multievent = TRUE, analysistype = "compete", dod = "DOD", dooc = "DOOC", awd = "AWD",
              awod = "AWOD")
    expect_null(state(cr, "plot"))
    expect_true(has_rows(state(cr, "plot_cif")))
    expect_true(redraws(cr, "plot_cif"))
    # Competing risks can also arrive in the data: a pre-recoded outcome with multievent off.
    d$recoded <- factor(c("Censored", "Event", "Competing")[1 + (seq_len(n) %% 3)],
                        levels = c("Censored", "Event", "Competing"))
    handoff <- run("singlearm", elapsedtime = "time", outcome = "recoded", outcomeLevel = "Event", sc = TRUE)
    expect_null(state(handoff, "plot"))
    expect_true(has_rows(state(handoff, "plot_cif")))
  }

  if ("survivalcont" %in% loaded) {
    a <- run("survivalcont", elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
             contexpl = "age", findcut = TRUE, sc = TRUE, ce = FALSE, ch = FALSE, kmunicate = FALSE,
             loglog = FALSE)
    expect_identical(ncol(state(a, "plot5")$cutoffdata), 3L)
    for (name in c("plot2", "plot3", "plot6", "plot7")) expect_null(state(a, name), info = paste("survivalcont", name))
    all_on <- run("survivalcont", elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
                  contexpl = "age", findcut = TRUE, sc = TRUE, ce = TRUE, ch = TRUE, kmunicate = TRUE,
                  loglog = TRUE)
    for (name in c("plot5", "plot2", "plot3", "plot6", "plot7"))
      expect_true(redraws(all_on, name), info = paste("survivalcont", name))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-11-20 jsurvival [INFO] PARTIAL: the counting-process and interval branches of
#   .buildSurvivalFormula() are kept on purpose; an unknown type is named in its message
test_that("the survival formula builder keeps its counting-process branch and names an unknown type", {
  ns <- intersect(local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
      read.dcf(description, fields = "Package")[1, 1]
    } else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(package))
      stop("The package under test could not be determined.")
    package
  }), loadedNamespaces())
  ns <- Filter(function(p) exists(".buildSurvivalFormula", envir = asNamespace(p), inherits = FALSE), ns)
  if (length(ns) == 0) audit_skip_unloaded("multisurvival")
  skip_if(length(ns) == 0, "formula builder not in a loaded namespace")
  build <- get(".buildSurvivalFormula", envir = asNamespace(ns[1]), inherits = FALSE)
  counting <- build("t0", "event", "arm", survival_type = "counting", start_var = "t0", stop_var = "t1")
  expect_identical(paste(deparse(counting), collapse = ""), "survival::Surv(t0, t1, event) ~ arm")
  expect_error(build("t0", "event", "arm", survival_type = "counting"), "Start and stop")
  expect_error(build("t0", "event", "arm", survival_type = "bogus"), "bogus")
})

# Shared test files run in the umbrella and in the module. Where the umbrella package is also
# installed, a preamble that tries requireNamespace("ClinicoPath") first tests that installed build
# in place of the module's tree (2026-11-22: 8 of 27 files did, and three failures carried as the
# module's were the installed build's).
test_that("shared tests resolve the package under test, never an installed umbrella copy", {
  files <- list.files(testthat::test_path(), pattern = "^test-.*\\.R$", full.names = TRUE)
  bare <- Filter(function(f) any(grepl("for \\(\\.p in c\\(", readLines(f, warn = FALSE))), files)
  expect_identical(basename(bare), character(0))
  under_test <- Sys.getenv("TESTTHAT_PKG")
  if (nzchar(under_test) && !identical(under_test, "ClinicoPath"))
    expect_false("ClinicoPath" %in% loadedNamespaces())
})

# library-audit 2026-11-20 jsurvival [LOW] DONE: a sentence built around a value is one template,
#   .pasteT(.("... {value} ..."), value = x), so summaries, messages and welcome texts reach the
#   translator whole (guide section 9)
test_that("jsurvival summaries and messages built around values go through the translator", {
  mark <- function(text, n = 1) paste0("«", text, "»")
  outside <- function(text) {                      # English runs left outside balanced marks
    ch <- strsplit(gsub("<style.*?</style>", " ", text, perl = TRUE), "")[[1]]
    depth <- 0L; keep <- logical(length(ch))
    for (i in seq_along(ch)) {
      if (ch[i] == "«") depth <- depth + 1L
      keep[i] <- depth == 0L
      if (ch[i] == "»") depth <- max(0L, depth - 1L)
    }
    t <- gsub("\\s+", " ", gsub("<[^>]*>", " ", paste(ifelse(keep, ch, " "), collapse = "")))
    m <- regmatches(t, gregexpr("[A-Za-z][A-Za-z'/-]*(?: [A-Za-z(][A-Za-z'/().,;:-]*){3,}", t, perl = TRUE))[[1]]
    m[!grepl("Number in dataframe", m, fixed = TRUE)]   # finalfit's own model-metrics line
  }
  set.seed(20261122)
  n <- 160
  d <- data.frame(
    time = round(stats::rexp(n, 0.05) + 0.5, 2),
    status = factor(sample(c("Alive", "Dead"), n, TRUE, prob = c(0.4, 0.6))),
    arm = factor(sample(c("A", "B"), n, TRUE)), age = round(stats::rnorm(n, 60, 10)),
    cause = factor(sample(c("AWOD", "AWD", "DOD", "DOOC"), n, TRUE)),
    dx = format(as.Date("2018-01-01") + sample(0:700, n, TRUE)), stringsAsFactors = FALSE)
  d$fu <- format(as.Date(d$dx) + sample(30:900, n, TRUE))
  shown <- function(analysis, ...) {
    options <- get(paste0(analysis, "Options"), envir = jsurvival_test_ns(), inherits = FALSE)$new(...)
    assign(".translator", list(translate = mark), envir = options$.__enclos_env__$private)
    a <- get(paste0(analysis, "Class"), envir = jsurvival_test_ns(), inherits = FALSE)$new(options = options, data = d)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    keep <- Filter(function(i) inherits(i, c("Html", "Preformatted")), a$results$items)
    stats::setNames(lapply(keep, function(i) paste(i$content, collapse = "\n")), vapply(keep, function(i) i$name, ""))
  }
  S <- list(elapsedtime = "time", outcome = "status", outcomeLevel = "Dead")
  runs <- list(
    singlearm = function() do.call(shown, c(list("singlearm"), S, list(showSummaries = TRUE, person_time = TRUE, baseline_hazard = TRUE))),
    survival = function() do.call(shown, c(list("survival"), S, list(explanatory = "arm", showSummaries = TRUE, person_time = TRUE, pw = TRUE, ph_cox = TRUE, rmst_analysis = TRUE))),
    survivalcont = function() do.call(shown, c(list("survivalcont"), S, list(contexpl = "age", findcut = TRUE, showSummaries = TRUE, person_time = TRUE, rmst_analysis = TRUE))),
    multisurvival = function() do.call(shown, c(list("multisurvival"), S, list(explanatory = "arm", contexpl = "age", showSummaries = TRUE))),
    oddsratio = function() shown("oddsratio", explanatory = c("arm", "age"), outcome = "status", outcomeLevel = "Dead", outcomeNegativeLevel = "Alive", showExplanations = TRUE),
    outcomeorganizer = function() shown("outcomeorganizer", outcome = "cause", multievent = TRUE, analysistype = "compete", dod = "DOD", dooc = "DOOC", awd = "AWD", awod = "AWOD", showNaturalSummary = TRUE, showGlossary = TRUE),
    datetimeconverter = function() shown("datetimeconverter", datetime_var = "dx", show_summary = TRUE, show_explanations = TRUE, show_glossary = TRUE),
    timeinterval = function() shown("timeinterval", dx_date = "dx", fu_date = "fu", use_landmark = TRUE, landmark_time = 3, show_summary = TRUE, show_glossary = TRUE))
  wanted <- names(runs)
  for (analysis in audit_loaded(wanted)) {
    items <- runs[[analysis]]()
    expect_gte(length(items), 3L)
    for (name in names(items))
      expect_identical(outside(items[[name]]), character(0), info = paste(analysis, name))
  }
  audit_skip_unloaded(wanted)
})

# Release-profile check 2026-11-23: with no complete row left, the message has to name that, not a
# symptom further down (multisurvival blamed the explanatory variable, lassocox the predictors).
test_that("an entirely missing time column is reported as missing data", {
  set.seed(7)
  n <- 80
  d <- data.frame(time = NA_real_, status = factor(sample(c("Alive", "Dead"), n, TRUE)),
                  arm = factor(sample(c("A", "B"), n, TRUE)), age = round(stats::rnorm(n, 60, 10)),
                  marker = stats::rnorm(n))
  failure <- function(analysis, ...) {
    a <- get(paste0(analysis, "Class"), envir = jsurvival_test_ns(), inherits = FALSE)$new(options = get(paste0(analysis, "Options"), envir = jsurvival_test_ns(), inherits = FALSE)$new(...), data = d)
    tryCatch({ suppressWarnings(suppressMessages({ a$init(); a$run() })); "" }, error = function(e) conditionMessage(e))
  }
  wanted <- c("survival", "multisurvival", "lassocox")
  loaded <- audit_loaded(wanted)
  if ("survival" %in% loaded) {
    msg <- failure("survival", elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", explanatory = "arm")
    expect_match(msg, "No complete records remain")
    # The horizon a reader sees is the horizon the estimate used (it was shown to one decimal).
    d$time <- round(stats::rexp(n, 0.05) + 0.513, 3)
    a <- get("survivalClass", envir = jsurvival_test_ns(), inherits = FALSE)$new(options = get("survivalOptions", envir = jsurvival_test_ns(), inherits = FALSE)$new(
      elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", explanatory = "arm", rmst_analysis = TRUE), data = d)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    shown <- a$results$rmstTable$asDF
    fit <- survival::survfit(survival::Surv(time, status == "Dead") ~ arm, data = d)
    # Unrounded since the 2026-11-23 audit: the table formats the number, the backend does not round it.
    expect_equal(shown$rmst, unname(summary(fit, rmean = shown$tau[1], extend = TRUE)$table[, "rmean"]), tolerance = 1e-8)
    notes <- paste(vapply(a$results$rmstTable$notes, function(x) x$note, ""), collapse = " ")
    expect_match(notes, base::format(signif(shown$tau[1], 6), trim = TRUE), fixed = TRUE)
    d$time <- NA_real_
  }
  if ("multisurvival" %in% loaded) {
    msg <- failure("multisurvival", elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
                   explanatory = "arm", contexpl = "age")
    expect_match(msg, "No complete records remain")
    expect_no_match(msg, "has only one value")
  }
  if ("lassocox" %in% loaded) {
    msg <- failure("lassocox", elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
                   explanatory = c("age", "marker", "arm"))
    expect_match(msg, "Too few complete cases")
    expect_no_match(msg, "constant predictors")
  }
  audit_skip_unloaded(wanted)
})

# Shared by the survival blocks below: one analysis object that is run again with other options or data, as in jamovi.
survival_audit_object <- function(data, ...) {
  ns <- jsurvival_test_ns()
  args <- utils::modifyList(list(elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", explanatory = "arm"),
                            list(...), keep.null = TRUE)
  a <- get("survivalClass", ns, inherits = FALSE)$new(data = data,
    options = do.call(get("survivalOptions", ns, inherits = FALSE)$new, args))
  a$init()
  a
}
survival_audit_run <- function(a, data = NULL, ...) {
  p <- a$.__enclos_env__$private
  if (!is.null(data)) p$.data <- data
  vals <- list(...); env <- a$options$.__enclos_env__$private$.env
  old <- stats::setNames(lapply(names(vals), function(n) env[[n]]), names(vals))
  set <- function(v) for (n in names(v)) { opt <- a$options$option(n); opt$value <- v[[n]]; assign(n, v[[n]], envir = env) }
  on.exit(set(old))
  set(vals)
  utils::capture.output(suppressWarnings(suppressMessages(p$.run())))
  invisible(a)
}
# What a reader sees of a result: banners, visibility, cells, notes, text and plot state.
survival_audit_seen <- function(a) c(.native_notice_text(a), Filter(Negate(is.null), lapply(a$results$items, function(x) {
  if (inherits(x, "Table")) list(x$visible, x$rowKeys, if (length(x$notes)) lapply(x$notes, function(n) n$note),
    lapply(x$columns, function(k) lapply(k$cells, function(z) list(z$value, z$footnotes))))
  else if (inherits(x, "Image")) list(x$visible, x$state)
  else if (inherits(x, "Html") || inherits(x, "Preformatted")) list(x$visible, x$content)
})))
survival_audit_data <- function(n = 160) {
  set.seed(5)
  arm <- factor(rep(c("A", "B", "C", "D"), length.out = n)); time <- stats::rexp(n, .03 * exp(.3 * as.integer(arm)))
  data.frame(time = round(pmin(time, 50), 2) + .1, status = factor(ifelse(time < 50, "Dead", "Alive")), arm = arm,
             age = round(stats::runif(n, 35, 85)))
}

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): every reject() comes before the first write
test_that("a refused survival run leaves the previous tables and plots in place", {
  audit_skip_unloaded("survival")
  d <- survival_audit_data()
  a <- survival_audit_object(d, sc = TRUE, ph_cox = TRUE, person_time = TRUE, showSummaries = TRUE, uselandmark = FALSE)
  survival_audit_run(a, d)
  before <- survival_audit_seen(a)
  expect_equal(a$results$medianTable$rowCount, 4)
  expect_false(is.null(a$results$plot$state))
  refused <- function(message, data = d, ...) {
    expect_error(survival_audit_run(a, data, ...), message)
    expect_identical(survival_audit_seen(a), before, info = message)
  }
  refused("must use a different variable", elapsedtime = "status")
  refused("negative survival times", transform(d, time = replace(time, 3, -5)))
  refused("beyond all observed follow-up", uselandmark = TRUE, landmark = 500)
  refused("No complete records", transform(d, arm = replace(arm, TRUE, NA)))                  # the last check
  # The messages of a refused run are dropped, those of a good one are shown.
  survival_audit_run(a, transform(d, time = replace(time, 1:3, NA)))
  expect_match(.native_notice_text(a), "3 with missing time", fixed = TRUE)
  survival_audit_run(a, d)
  expect_identical(survival_audit_seen(a), before)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): visible: decides from the options; code follows only
#   an outcome that arrives in the data with competing risks, and shows the table again when it changes back
test_that("survival never hides the cumulative incidence table on a refused run", {
  audit_skip_unloaded("survival")
  d <- survival_audit_data()
  d$end <- factor(rep(c("DOD", "DOOC", "AWD", "AWOD", "DOD"), length.out = nrow(d)))
  a <- survival_audit_object(d, outcome = "end", outcomeLevel = NULL, multievent = TRUE, analysistype = "compete",
                             dod = "DOD", dooc = "DOOC", awd = "AWD", awod = "AWOD", cif_all_causes = TRUE)
  expect_true(a$results$cifTable$visible)                                # before .run(), so also after a refusal
  expect_false(a$results$survTable$visible)
  expect_error(survival_audit_run(a, transform(d, time = -time)), "negative survival times")
  expect_true(a$results$cifTable$visible)

  # Competing risks in the data: Censored / Event / Competing, with no multiple-event option set.
  hand <- transform(d, status = factor(rep(c("Censored", "Event", "Competing"), length.out = nrow(d)),
                                       levels = c("Censored", "Event", "Competing")))
  plain <- transform(hand, status = factor(ifelse(status == "Event", "Event", "Censored")))
  b <- survival_audit_object(hand[0, ], outcomeLevel = "Event", cif_all_causes = TRUE)
  shown <- function() c(cif = b$results$cifTable$visible, km = b$results$survTable$visible)
  expect_identical(shown(), c(cif = TRUE, km = FALSE))                   # known from the levels, before .run()
  survival_audit_run(b, hand)
  expect_identical(shown(), c(cif = TRUE, km = FALSE))
  rows <- b$results$cifTable$rowCount
  expect_gt(rows, 0)
  expect_error(survival_audit_run(b, transform(plain, time = -time)), "negative survival times")
  expect_identical(shown(), c(cif = TRUE, km = FALSE))
  expect_equal(b$results$cifTable$rowCount, rows)
  survival_audit_run(b, plain)
  expect_identical(shown(), c(cif = FALSE, km = TRUE))
  expect_gt(b$results$survTable$rowCount, 0)
  survival_audit_run(b, hand)
  expect_identical(shown(), c(cif = TRUE, km = FALSE))
  expect_equal(b$results$cifTable$rowCount, rows)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): rows known from the options and the factor levels are
#   laid out in .init(); a group without patients keeps its row, blank with a footnote
test_that("survival lays out its group, interval, risk group and parameter rows before .run()", {
  audit_skip_unloaded("survival")
  d <- survival_audit_data()
  args <- list(person_time = TRUE, time_intervals = "10, 20", age_adjustment = TRUE, age_variable = "age",
               age_standardization = TRUE, calibration_curves = TRUE, use_parametric = TRUE,
               parametric_distribution = "weibull", parametric_covariates = TRUE)
  tables <- c("personTimeTable", "ageStandardizationTable", "calibrationGroupTable", "parametricModelSummary")
  keys <- function(a) lapply(stats::setNames(tables, tables), function(t) as.character(unlist(a$results[[t]]$rowKeys)))
  a <- do.call(survival_audit_object, c(list(d[0, ]), args))             # jamovi: no rows in .init(), only levels
  laid_out <- keys(a)
  expect_length(laid_out$personTimeTable, 1 + 4 + 3)
  expect_identical(laid_out$ageStandardizationTable, LETTERS[1:4])
  expect_identical(laid_out$calibrationGroupTable, paste0("Q", 1:5))
  expect_length(laid_out$parametricModelSummary, 2 + 3)
  survival_audit_run(a, d)
  expect_identical(keys(a), laid_out)
  cell <- function(t, key, col) a$results[[t]]$getCell(rowKey = key, col = col)
  expect_equal(cell("ageStandardizationTable", "C", "observed")$value, sum(d$status == "Dead" & d$arm == "C"))
  expect_equal(sum(a$results$calibrationGroupTable$asDF$n), nrow(d))

  # No patient left in B: the rows stay, B's cells are blank (never NA) and say why; no row is doubled.
  survival_audit_run(a, transform(d, arm = replace(arm, arm == "B", NA)))
  expect_identical(keys(a), laid_out)
  for (at in list(c("personTimeTable", "group:B", "events"), c("ageStandardizationTable", "B", "observed"),
                  c("parametricModelSummary", ".grpB", "estimate"))) {
    expect_identical(cell(at[1], at[2], at[3])$value, "", info = at[1])
    expect_match(cell(at[1], at[2], at[3])$footnotes, "No patients remain", fixed = TRUE, info = at[1])
  }
  # A model that cannot be fitted leaves blank rows with the reason under the table.
  few <- d; few$status[which(few$status == "Dead")[-(1:6)]] <- "Alive"
  survival_audit_run(a, few)
  expect_identical(keys(a), laid_out)
  for (t in c("calibrationGroupTable", "parametricModelSummary")) {
    expect_true(all(is.na(a$results[[t]]$asDF[-1])), info = t)
    expect_true("lowevents" %in% names(a$results[[t]]$notes), info = t)
  }
  # A risk group of 3 patients shows its counts, not an estimate.
  small <- transform(d, arm = factor(c(rep("A", 3), rep(c("B", "C", "D"), length.out = nrow(d) - 3)), levels = levels(arm)))
  survival_audit_run(a, small, age_adjustment = FALSE)
  counts <- a$results$calibrationGroupTable$asDF$n
  expect_true(3 %in% counts)
  tiny <- paste0("Q", which(counts == 3))
  expect_identical(cell("calibrationGroupTable", tiny, "predicted")$value, "")
  expect_match(cell("calibrationGroupTable", tiny, "predicted")$footnotes, "Fewer than 5 patients", fixed = TRUE)
  # A bound beyond the longest follow-up gives no interval.
  survival_audit_run(a, d, time_intervals = "10, 900")
  expect_identical(utils::tail(as.character(a$results$personTimeTable$asDF$interval), 2),
                   c("0-10", paste0("10-", max(d$time))))
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): long methods are split along their phases
test_that("the survival Cox and explanation methods stay short enough to check", {
  audit_skip_unloaded("survival")
  methods <- get("survivalClass", envir = jsurvival_test_ns(), inherits = FALSE)$private_methods
  size <- vapply(methods[c(".cox", ".populateExplanations", grep("Explanation$|Cox(Input|Table|Rows|Metrics|Convergence|Summary|Diagnostics|Narrative)$|^\\.publish(PhTest|Residuals)$",
    names(methods), value = TRUE))], function(f) length(deparse(body(f), width.cutoff = 100L)), 0L)
  expect_gt(length(size), 15)
  expect_lte(max(size), 150L)
})
# Shared by the blocks below for oddsratio, multisurvival, singlearm and outcomeorganizer: one
# analysis object that is run again with other options or data, as in jamovi.
rerun_audit_object <- function(name, data, ...) {
  ns <- jsurvival_test_ns()
  a <- get(paste0(name, "Class"), ns, inherits = FALSE)$new(data = data,
    options = get(paste0(name, "Options"), ns, inherits = FALSE)$new(...))
  a$init()
  a
}
rerun_audit_run <- function(a, data, ...) {
  p <- a$.__enclos_env__$private
  p$.data <- data
  vals <- list(...); env <- a$options$.__enclos_env__$private$.env
  old <- stats::setNames(lapply(names(vals), function(n) env[[n]]), names(vals))
  set <- function(v) for (n in names(v)) { opt <- a$options$option(n); opt$value <- v[[n]]; assign(n, v[[n]], envir = env) }
  on.exit(set(old))
  set(vals)
  utils::capture.output(suppressWarnings(suppressMessages(p$.run())))
  invisible(a)
}
# What a reader sees: visibility, cells, notes, text and plot state.
rerun_audit_seen <- function(a) lapply({
  items <- Filter(function(x) !inherits(x, "Notice") || x$visible, a$results$items)
  stats::setNames(items, vapply(items, function(x) x$name, ""))
}, function(x) {
  if (inherits(x, "Table")) list(x$visible, x$rowKeys, if (length(x$notes)) lapply(x$notes, function(n) n$note),
    lapply(x$columns, function(k) lapply(k$cells, function(z) list(z$value, z$footnotes))))
  else if (inherits(x, "Image")) list(x$visible, x$state)
  else if (inherits(x, "Html") || inherits(x, "Preformatted") || inherits(x, "Notice")) list(x$visible, x$content)
})
rerun_audit_refused <- function(a, message, data, ...) {
  before <- rerun_audit_seen(a)
  expect_error(rerun_audit_run(a, data, ...), message)
  expect_identical(rerun_audit_seen(a), before, info = message)
}
# Visibility from the .r.yaml alone, before any code of the analysis has run.
rerun_audit_declared <- function(a, name, item) {
  results <- get(paste0(name, "Results"), jsurvival_test_ns(), inherits = FALSE)$new(options = a$options)
  results$.update()
  results[[item]]$visible
}
rerun_audit_cell <- function(table, key, col) table$getCell(rowKey = key, col = col)$value
rerun_audit_data <- function(n = 200) {
  set.seed(9)
  arm <- factor(rep(c("A", "B"), length.out = n))
  time <- stats::rexp(n, .03 * exp(.6 * (arm == "B")))
  data.frame(time = round(pmin(time, 50), 2) + .1, status = factor(ifelse(time < 50, "Dead", "Alive")), arm = arm,
             site = factor(sample(c("N", "S", "W"), n, TRUE)), age = round(stats::runif(n, 35, 85)),
             code = factor(sample(0:2, n, TRUE), 0:2, c("Censored", "Event", "Competing")))
}

# library-audit 2026-12-29 jjstatsplot [HIGH] DONE (same class): results are emptied after the last input check
test_that("a refused odds-ratio run leaves the previous tables and plots in place", {
  audit_skip_unloaded("oddsratio")
  d <- rerun_audit_data()
  a <- rerun_audit_object("oddsratio", d, outcome = "status", outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
    explanatory = c("arm", "age"), showNomogram = TRUE, diagnosticPredictor = "arm", predictorLevel = "B",
    predictorNegativeLevel = "A", showExplanations = TRUE)
  rerun_audit_run(a, d)
  r <- a$results
  expect_gt(r$fittedTable$rowCount, 1)
  for (name in c("fittedTable", "plot", "plot_nomogram", "diagnosticContingency", "diagnosticMetrics"))
    expect_true(r[[name]]$visible, info = name)
  expect_false(is.null(r$plot$state)); expect_false(is.null(r$plot_nomogram$state))
  rerun_audit_refused(a, ".", d, outcomeNegativeLevel = "Dead")
  rerun_audit_refused(a, ".", d[0, ])
  # An incomplete request is not refused: it empties the results, and a complete one brings them back.
  before <- rerun_audit_seen(a)
  rerun_audit_run(a, d, outcomeLevel = NULL)
  expect_equal(r$fittedTable$rowCount, 0); expect_null(r$plot$state)
  rerun_audit_run(a, d)
  expect_identical(rerun_audit_seen(a), before)
})

# library-audit 2026-12-29 jjstatsplot [HIGH] DONE (same class): a table that cannot be filled stays, blank, with the reason
test_that("the odds-ratio 2x2 table stays, blank and explained, when it cannot be formed", {
  audit_skip_unloaded("oddsratio")
  d <- rerun_audit_data()
  a <- rerun_audit_object("oddsratio", d, outcome = "status", outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
    explanatory = c("arm", "age"), showNomogram = TRUE, diagnosticPredictor = "arm", predictorLevel = "B",
    predictorNegativeLevel = "A")
  rerun_audit_run(a, d)
  tbl <- a$results$diagnosticContingency
  counts <- function() c(rerun_audit_cell(tbl, "1", "outcome_positive"), rerun_audit_cell(tbl, "2", "outcome_negative"))
  observed <- c(sum(d$arm == "B" & d$status == "Dead"), sum(d$arm == "A" & d$status == "Alive"))
  expect_equal(as.numeric(counts()), observed)
  expect_length(Filter(Negate(is.null), tbl$notes), 0)
  rerun_audit_run(a, d, diagnosticPredictor = "age")
  expect_true(tbl$visible); expect_equal(tbl$rowCount, 2)
  expect_identical(counts(), c("", ""))
  expect_match(paste(vapply(tbl$notes, function(x) x$note, ""), collapse = " "), "valid paired")
  rerun_audit_run(a, d)
  expect_true(tbl$visible); expect_equal(as.numeric(counts()), observed); expect_equal(tbl$rowCount, 2)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): a warning is a message, not an amber box in a result
test_that("a sparse 2x2 table is reported in one odds-ratio warning only", {
  audit_skip_unloaded("oddsratio")
  d <- rerun_audit_data()
  d$test <- factor(ifelse(d$status == "Dead", "pos", "neg"))
  a <- rerun_audit_object("oddsratio", d, outcome = "status", outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
    explanatory = "age", showNomogram = TRUE, diagnosticPredictor = "test", predictorLevel = "pos", predictorNegativeLevel = "neg")
  for (i in 1:2) {
    rerun_audit_run(a, d)
    expect_length(gregexpr("Zero cells detected", .native_notice_text(a))[[1]], 1)
    expect_true(.native_notice_has(a, "WARNING", "Zero cells detected"))
    expect_no_match(a$results$diagnosticMetrics$content, "Zero cells detected")
    expect_equal(rerun_audit_cell(a$results$diagnosticTable, "sensitivity", "est"), 1)
  }
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): a long method is split along its phases
test_that("no method of the four analyses is longer than 350 lines", {
  wanted <- c("oddsratio", "multisurvival", "singlearm", "outcomeorganizer")
  for (name in audit_loaded(wanted)) {
    methods <- get(paste0(name, "Class"), jsurvival_test_ns(), inherits = FALSE)$private_methods
    lines <- vapply(methods, function(f) {
      ref <- utils::getSrcref(f)
      if (is.null(ref)) length(deparse(f)) else sum(nzchar(trimws(sub("^\\s*#.*$", "", as.character(ref)))))
    }, 1)
    expect_identical(names(lines)[lines > 350], character(0), info = name)
    if (name == "oddsratio") expect_lte(lines[[".publishOddsDiagnostics"]], 150)
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-12-29 jjstatsplot [HIGH] DONE (same class): results are emptied after the last input check
test_that("a refused single-arm run leaves the previous tables and plots in place", {
  audit_skip_unloaded("singlearm")
  d <- rerun_audit_data()
  a <- rerun_audit_object("singlearm", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", sc = TRUE, ce = TRUE,
    person_time = TRUE, baseline_hazard = TRUE, showExplanations = TRUE, showSummaries = TRUE, cutp = "6, 12")
  rerun_audit_run(a, d)
  r <- a$results
  for (name in c("medianTable", "survTable", "eventRecodeTable", "baselineHazardTable")) {
    expect_true(r[[name]]$visible, info = name); expect_gt(r[[name]]$rowCount, 0)
  }
  expect_true(r$plot$visible); expect_false(is.null(r$plot$state)); expect_match(.native_notice_text(r), "Analysis completed")
  rerun_audit_refused(a, "must be different variables", d, elapsedtime = "status")
  rerun_audit_refused(a, "infinite", transform(d, time = replace(time, 3, Inf)))
  rerun_audit_refused(a, "only missing values", transform(d, status = factor(NA, levels = c("Alive", "Dead"))))
  rerun_audit_refused(a, "No subjects remain after the landmark", d, uselandmark = TRUE, landmark = 100)
  before <- rerun_audit_seen(a)
  rerun_audit_run(a, d, outcome = NULL)                      # incomplete: nothing old may stay
  expect_equal(r$medianTable$rowCount, 0); expect_null(r$plot$state); expect_true(r$todo$visible)
  for (name in c("plot", "plot_cif", "cifTable", "eventRecodeTable")) expect_false(r[[name]]$visible, info = name)
  rerun_audit_run(a, d)
  expect_identical(rerun_audit_seen(a), before)
})

# library-audit 2026-12-29 jjstatsplot [HIGH] DONE (same class): only the data decide between the curves, both ways
test_that("the single-arm curves and hazard section follow the outcome values in both directions", {
  audit_skip_unloaded("singlearm")
  d <- rerun_audit_data()
  km <- c("plot", "plot2", "plot3", "plot6", "baselineHazardTable", "baselineHazardPlot", "smoothedHazardPlot")
  cif <- c("plot_cif", "cifTable")
  binary <- transform(d, code = factor(ifelse(code == "Event", "Event", "Censored")))
  a <- rerun_audit_object("singlearm", binary, elapsedtime = "time", outcome = "code", outcomeLevel = "Event", sc = TRUE, ce = TRUE,
    ch = TRUE, kmunicate = TRUE, baseline_hazard = TRUE, hazard_smoothing = TRUE, cif_all_causes = TRUE)
  shown <- function(names) vapply(names, function(n) a$results[[n]]$visible, NA)
  rerun_audit_run(a, binary)
  expect_true(all(shown(km))); expect_false(any(shown(cif)))
  rerun_audit_run(a, d)                                      # as handed over by outcomeorganizer, multievent off
  expect_false(any(shown(km))); expect_true(all(shown(cif)))
  expect_gt(a$results$cifTable$rowCount, 0); expect_false(is.null(a$results$plot_cif$state))
  rerun_audit_refused(a, "infinite", transform(d, time = replace(time, 3, Inf)))
  rerun_audit_run(a, binary)
  expect_true(all(shown(km))); expect_false(any(shown(cif)))
  expect_false(is.null(a$results$plot$state)); expect_gt(a$results$baselineHazardTable$rowCount, 0)
})

# library-audit 2026-12-29 jjstatsplot [HIGH] DONE (same class): the options hide the recode table, no code does
test_that("the outcome recode table follows the analysis type before and after a run", {
  audit_skip_unloaded("outcomeorganizer")
  set.seed(2)
  d <- data.frame(cause = factor(sample(c("AWOD", "DOD", "DOOC", "AWD"), 80, TRUE)))
  make <- function(type) rerun_audit_object("outcomeorganizer", d, outcome = "cause", multievent = TRUE, analysistype = type,
    dod = "DOD", dooc = "DOOC", awd = "AWD", awod = "AWOD")
  for (type in c("compete", "multistate")) {
    a <- make(type)
    expect_true(rerun_audit_declared(a, "outcomeorganizer", "eventRecodeTable"))
    expect_true(a$results$eventRecodeTable$visible)
    keys <- if (type == "compete") c("event", "censored", "competing", "excluded") else as.character(0:3)
    expect_identical(unlist(a$results$eventRecodeTable$rowKeys), keys)
    rerun_audit_run(a, d)
    expect_true(a$results$eventRecodeTable$visible)
    expect_identical(unlist(a$results$eventRecodeTable$rowKeys), keys)
  }
  a <- make("compete")
  rerun_audit_run(a, d)
  expect_equal(sum(as.numeric(unlist(a$results$eventRecodeTable$asDF$n)), na.rm = TRUE), 80)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): one row per level laid out in .init()
test_that("the person-time table of the Cox model has its group rows before the run", {
  audit_skip_unloaded("multisurvival")
  d <- rerun_audit_data()
  d$site <- factor(as.character(d$site), levels = c("S", "none", "N", "W"))
  a <- rerun_audit_object("multisurvival", d[0, ], elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
    explanatory = c("arm", "site"), contexpl = "age", person_time = TRUE, time_intervals = "12, 24")
  tbl <- a$results$personTimeTable
  labels <- function() vapply(tbl$rowKeys, function(k) rerun_audit_cell(tbl, k, "interval"), "")
  laid_out <- labels(); keys <- unlist(tbl$rowKeys)
  expect_identical(laid_out[-1], c("arm: A", "arm: B", "site: S", "site: none", "site: N", "site: W", "0-12", "12-24"))
  rerun_audit_run(a, d)
  expect_identical(labels()[seq_along(laid_out)], laid_out)
  expect_identical(unlist(tbl$rowKeys), c(keys, "int_4"))   # only the last interval needs the longest follow-up
  for (key in c("grp_2", "grp_4", "grp_6")) {
    group <- strsplit(rerun_audit_cell(tbl, key, "interval"), ": ")[[1]]
    rows <- d[[group[1]]] == group[2]
    expect_equal(rerun_audit_cell(tbl, key, "events"), sum(d$status[rows] == "Dead"))
    expect_equal(rerun_audit_cell(tbl, key, "person_time"), round(sum(d$time[rows]), 2))
    expect_equal(rerun_audit_cell(tbl, key, "rate"), 100 * sum(d$status[rows] == "Dead") / sum(d$time[rows]), tolerance = 1e-10)
  }
  # A level without patients keeps its row: blank, never "NaN", with a footnote.
  for (col in c("events", "person_time", "rate", "rate_ci_lower", "rate_ci_upper"))
    expect_identical(rerun_audit_cell(tbl, "grp_5", col), "", info = col)
  expect_match(unlist(tbl$getCell(rowKey = "grp_5", col = "events")$footnotes), "No patients remain in this group")
  first <- rerun_audit_seen(a)$personTimeTable
  rerun_audit_run(a, d)
  expect_identical(rerun_audit_seen(a)$personTimeTable, first)   # no second set of rows or notes
  rerun_audit_run(a, transform(d, status = factor("Alive", levels = c("Alive", "Dead"))))   # no model
  expect_identical(labels(), laid_out)
  expect_identical(rerun_audit_cell(tbl, "grp_2", "events"), "")
  expect_match(tbl$notes[["unavailable"]]$note, "unavailable")
})

# library-audit 2026-12-29 jjstatsplot [HIGH] DONE (same class): the options hide the stratified-model outputs, no code does
test_that("a stratified Cox model hides its pooled plots by option and shows them again", {
  audit_skip_unloaded("multisurvival")
  d <- rerun_audit_data()
  pooled <- c("survMetricsPlot", "survMetricsSummary", "plot_nomogram", "nomogram_display", "nomogramExplanation",
              "nomogramPoints", "nomogramRisk")
  make <- function(strat) rerun_audit_object("multisurvival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
    explanatory = "arm", contexpl = "age", use_stratify = strat, stratvar = "site", show_survmetrics = TRUE,
    survmetrics_show_plots = TRUE, showNomogram = TRUE, showSummaries = TRUE, showExplanations = TRUE)
  for (strat in c(TRUE, FALSE)) {
    a <- make(strat)
    before <- vapply(pooled, function(n) a$results[[n]]$visible, NA)
    expect_identical(unname(before), rep(!strat, length(pooled)))       # already decided before the run
    rerun_audit_run(a, d)
    expect_identical(vapply(pooled, function(n) a$results[[n]]$visible, NA), before)
    for (n in pooled) expect_identical(rerun_audit_declared(a, "multisurvival", n), !strat, info = n)
    expect_identical(is.null(a$results$survMetricsPlot$state), strat)
  }
})

# library-audit 2026-12-29 jjstatsplot [HIGH] DONE (same class): an adjusted table that cannot be filled stays, blank, with the reason
test_that("adjusted tables stay, blank and explained, and come back filled", {
  audit_skip_unloaded("multisurvival")
  d <- rerun_audit_data()
  a <- rerun_audit_object("multisurvival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", explanatory = "arm",
    contexpl = "age", ac = TRUE, adjexplanatory = "arm", ac_summary = TRUE, ph_cox = TRUE, cutp = "6, 12")
  tables <- c("adjustedSurvTable", "adjustedMedianTable", "adjustedCoxTable", "adjustedCoxPHTable")
  rerun_audit_run(a, d)
  filled <- rerun_audit_seen(a)
  for (n in tables) { expect_true(a$results[[n]]$visible, info = n); expect_gt(a$results[[n]]$rowCount, 1) }
  expect_false(is.null(a$results$plot_adj$state$curves)); expect_false(a$results$adjustedCoxPH$visible)
  rerun_audit_refused(a, "must be different variables", d, elapsedtime = "status")
  blank <- function(why) for (n in tables) {
    tbl <- a$results[[n]]
    expect_true(tbl$visible, info = n); expect_gt(tbl$rowCount, 0)
    expect_identical(shown_values(tbl, c("strata", "time", "factor", "Variable", "term")), character(), info = n)
    expect_match(tbl$notes[["unavailable"]]$note, why, info = n)
  }
  rerun_audit_run(a, d, adjexplanatory = "site")
  blank("not in the model"); expect_true(a$results$plot_adj$visible)
  rerun_audit_run(a, transform(d, status = factor("Alive", levels = c("Alive", "Dead"))))
  blank("unavailable")
  rerun_audit_run(a, d)
  expect_identical(rerun_audit_seen(a), filled)
  incomplete <- rerun_audit_object("multisurvival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
    explanatory = "arm", ac = TRUE, ac_summary = TRUE)
  for (n in c(tables, "plot_adj")) expect_false(incomplete$results[[n]]$visible, info = n)   # no grouping variable
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): a list shows choices in words; the value R
#   receives stays in `name:`
test_that("the survival option lists show choices, not R argument values", {
  skip_if_not_installed("yaml")
  dir <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(dir), "requires source tree")
  values <- list(timetypedata = c("ymdhms", "ymd", "ydm", "mdy", "myd", "dmy", "dym"),
                 timetypeoutput = c("days", "weeks", "months", "years"), medianline = c("none", "h", "v", "hv"),
                 padjustmethod = c("holm", "hochberg", "hommel", "bonferroni", "BH", "BY", "fdr", "none"))
  for (name in c("singlearm", "survival", "survivalcont", "multisurvival")) {
    file <- file.path(dir, paste0(name, ".a.yaml"))
    if (!file.exists(file)) next
    for (o in yaml::read_yaml(file)$options) if (o$name %in% names(values)) {
      expect_identical(vapply(o$options, function(x) x$name, ""), values[[o$name]], info = paste(name, o$name))
      titles <- vapply(o$options, function(x) x$title, "")
      expect_false(any(titles %in% values[[o$name]]), info = paste(name, o$name))
      expect_match(titles, "^[A-Z]", info = paste(name, o$name))
    }
  }
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): zto is for a quantity between 0 and 1; it fixes the
#   decimals, so a small or a large value of anything else is shown badly
test_that("quantities that can exceed 1 do not use the zto format", {
  skip_if_not_installed("yaml")
  dir <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(dir), "requires source tree")
  free <- list(
    lassocox = c("coefficients.coefficient", "coefficients.hazardRatio", "coefficients.importance",
      "variableImportance.importance_score", "modelComparison.aic", "modelComparison.log_likelihood"),
    multisurvival = c("personTimeTable.person_time", "cox_phTable.chisq", "adjustedCoxPHTable.chisq"),
    singlearm = c("cifTable.time", "survTable.time", "personTimeTable.person_time", "baselineHazardTable.time"),
    survival = c("cifTable.time", "ageInteractionTable.coef", "ageInteractionTable.hr", "ageInteractionTable.se",
      "ageInteractionTable.z", "ageTimeScaleTable.hr", "ageTimeScaleTable.ci_lower",
      "ageTimeScaleTable.ci_upper", "ageStandardizationTable.expected", "cox_phTable.chisq",
      "personTimeTable.person_time", "rmstTable.rmst", "rmstTable.se", "rmstTable.ci_lower",
      "rmstTable.ci_upper", "rmstTable.tau", "residualsTable.lp", "residualsTable.martingale",
      "residualsTable.deviance", "residualsTable.score", "parametricModelComparison.aic",
      "parametricModelComparison.bic", "parametricModelComparison.loglik"),
    survivalcont = c("stratifiedCoxTable.hr", "stratifiedCoxTable.ci_lower", "stratifiedCoxTable.ci_upper",
      "personTimeTable.person_time", "personTimeTable.rate_ci_lower", "personTimeTable.rate_ci_upper",
      "rmstTable.rmst", "rmstTable.se", "rmstTable.ci_lower", "rmstTable.ci_upper", "rmstTable.tau",
      "residualsTable.martingale", "residualsTable.deviance", "residualsTable.score",
      "schoenfeldResidualsTable.event_time", "schoenfeldResidualsTable.residual", "survTable.time",
      "multipleSurvTable.time_point"))
  for (name in names(free)) {
    file <- file.path(dir, paste0(name, ".r.yaml"))
    if (!file.exists(file)) next
    formats <- list()
    visit <- function(item) {
      for (col in item$columns) formats[[paste(item$name, col$name, sep = ".")]] <<- paste0("", col$format)
      if (!is.null(item$template)) visit(item$template)
      if (is.null(names(item$items))) for (child in item$items) if (is.list(child)) visit(child)
    }
    visit(yaml::read_yaml(file))
    expect_true(all(free[[name]] %in% names(formats)), info = name)
    expect_false(any(grepl("zto", unlist(formats[free[[name]]]))), info = name)
  }
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): a Label heads a group of controls; it never repeats
#   a single one. A Label that ends with a period is a sentence of guidance.
test_that("no panel label repeats its only control", {
  skip_if_not_installed("yaml")
  dir <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(dir), "requires source tree")
  words <- function(x) setdiff(sub("s$", "", regmatches(tolower(x), gregexpr("[a-z]+", tolower(x)))[[1]]),
                               c("a", "add", "an", "and", "by", "for", "in", "of", "option", "or", "plot", "selection", "setting", "show", "the", "to", "type"))
  for (name in c("datetimeconverter", "lassocox", "multisurvival", "singlearm", "survival", "survivalcont")) {
    file <- file.path(dir, paste0(name, ".u.yaml"))
    if (!file.exists(file)) next
    options <- yaml::read_yaml(sub(".u.yaml", ".a.yaml", file, fixed = TRUE))$options
    titles <- stats::setNames(lapply(options, function(o) o$title), vapply(options, function(o) o$name, ""))
    controls <- function(node) c(
      if (isTRUE(node$type %in% c("CheckBox", "TextBox", "ComboBox", "RadioButton", "LevelSelector", "Output"))) list(node),
      unlist(lapply(node$children, controls), recursive = FALSE))
    visit <- function(node) {
      inside <- controls(node)
      if (identical(node$type, "Label") && length(inside) == 1L && !grepl("[.]$", node$label)) {
        shown <- inside[[1]]$label
        if (is.null(shown)) shown <- titles[[inside[[1]]$name]]
        expect_length(intersect(words(node$label), words(paste0("", shown))), 0L)
      }
      for (child in node$children) visit(child)
    }
    visit(yaml::read_yaml(file))
  }
  succeed()
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): one row per group, group and time point, pair of
#   groups or model term is laid out in .init(); a level without patients keeps its row, blank with a footnote
test_that("survival lays out its result rows before .run()", {
  audit_skip_unloaded("survival")
  set.seed(5)
  n <- 160
  arm <- factor(rep(c("A", "B", "C"), length.out = n), levels = c("A", "B", "None", "C"))
  time <- stats::rexp(n, .03 * exp(.3 * as.integer(arm)))
  d <- data.frame(time = round(pmin(time, 50), 2) + .1, status = factor(ifelse(time < 50, "Dead", "Alive")),
                  arm = arm, age = round(stats::runif(n, 35, 85)))
  tables <- c("medianTable", "coxTable", "survTable", "rmstTable", "pairwiseTable", "cox_phTable", "ageAdjustedCoxTable",
              "ageInteractionTable", "ageTimeScaleTable", "remarkItems", "eventRecodeTable")
  args <- list(elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", explanatory = "arm",
               cutp = "6, 12, 900", pw = TRUE, ph_cox = TRUE, rmst_analysis = TRUE, age_adjustment = TRUE,
               age_variable = "age", age_interaction = TRUE, age_time_scale = TRUE, remark_checklist = TRUE)
  make <- function(data, ...) do.call(rerun_audit_object, c(list("survival", data), utils::modifyList(args, list(...))))
  keys <- function(a, which = tables) lapply(stats::setNames(which, which), function(t) a$results[[t]]$rowKeys)
  cell <- function(a, t, key, col) a$results[[t]]$getCell(rowKey = key, col = col)

  a <- make(d[0, ])                                        # jamovi: no rows in .init(), only levels
  laid_out <- keys(a)
  expect_identical(laid_out$medianTable, as.list(levels(arm)))
  expect_length(laid_out$survTable, 4 * 3)
  expect_length(laid_out$pairwiseTable, 6)
  expect_length(laid_out$ageInteractionTable, 3 + 1 + 3)
  expect_identical(cell(a, "coxTable", "A", "Explanatory")$value, "arm")
  rerun_audit_run(a, d)
  expect_identical(keys(a), laid_out)

  # The values belong to the row they are in.
  expect_equal(cell(a, "medianTable", "C", "records")$value, sum(d$arm == "C"))
  fit <- survival::survfit(survival::Surv(time, status == "Dead") ~ 1, data = d[d$arm == "B", ])
  expect_equal(cell(a, "survTable", "B|12", "surv")$value, summary(fit, times = 12)$surv)
  pair <- droplevels(d[d$arm %in% c("A", "C"), ])
  expect_equal(cell(a, "pairwiseTable", "C|A", "value")$value, stats::p.adjust(vapply(list(c("A", "B"), c("A", "C"), c("B", "C")),
    function(g) survival::survdiff(survival::Surv(time, status == "Dead") ~ arm, data = droplevels(d[d$arm %in% g, ]))$pvalue, 0),
    a$options$padjustmethod)[2])

  # A level nobody has, and a time point nobody was followed to: blank cells, never NA, with the reason.
  for (at in list(c("medianTable", "None", "records"), c("coxTable", "None", "all"), c("survTable", "None|12", "surv"),
                  c("rmstTable", "None", "rmst"), c("pairwiseTable", "None|A", "value"),
                  c("ageAdjustedCoxTable", "group:None", "uni_hr"), c("ageTimeScaleTable", "group:None", "hr"),
                  c("ageInteractionTable", "group:None:age", "coef"))) {
    expect_identical(cell(a, at[1], at[2], at[3])$value, "", info = at[1])
    expect_match(cell(a, at[1], at[2], at[3])$footnotes, "No patients remain", fixed = TRUE, info = at[1])
  }
  expect_identical(cell(a, "survTable", "B|900", "surv")$value, "")
  expect_match(cell(a, "survTable", "B|900", "surv")$footnotes, "Beyond the observed follow-up", fixed = TRUE)

  # The first level emptied: the next one is the reference, so its row says that.
  no_a <- transform(d, arm = replace(arm, arm == "A", NA))
  rerun_audit_run(a, no_a)
  expect_identical(keys(a), laid_out)
  expect_match(cell(a, "ageAdjustedCoxTable", "group:B", "uni_hr")$footnotes, "reference after exclusions", fixed = TRUE)
  fresh <- make(no_a)
  rerun_audit_run(fresh, no_a)
  expect_identical(rerun_audit_seen(a)[tables], rerun_audit_seen(fresh)[tables])   # nothing left of the first run

  # Too few events for a model: the blank rows are not reported as results.
  few <- d
  few$status[which(few$status == "Dead")[-(1:6)]] <- "Alive"
  rerun_audit_run(a, few)
  expect_identical(keys(a), laid_out)
  expect_true(all(is.na(a$results$cox_phTable$asDF$p)))
  expect_true("lowevents" %in% names(a$results$cox_phTable$notes))
  note <- function(i) tail(vapply(a$results$remarkItems$columns, function(k) as.character(k$cells[[i]]$value), ""), 1)
  expect_no_match(note(10), "Cox regression", fixed = TRUE)
  expect_match(note(18), "No such investigation", fixed = TRUE)

  # Competing risks: group x time point x event type.
  cr <- transform(d, status = factor(ifelse(status == "Alive", "Censored", ifelse(seq_len(n) %% 3 == 0, "Competing", "Event")),
                                     levels = c("Censored", "Event", "Competing")))
  b <- make(cr[0, ], outcomeLevel = "Event", cif_all_causes = TRUE)
  cif <- c("medianTable", "cifTable", "eventRecodeTable")
  laid_out <- keys(b, cif)
  expect_length(laid_out$cifTable, 4 * 3 * 3)
  expect_equal(b$results$coxTable$rowCount, 0)
  rerun_audit_run(b, cr)
  expect_identical(keys(b, cif), laid_out)
  expect_identical(cell(b, "cifTable", "None|12|Event-free", "estimate")$value, "")

  # A text column has no levels, so its groups are known only from the values.
  txt <- transform(d, arm = as.character(arm))
  x <- make(txt[0, ])
  expect_equal(x$results$medianTable$rowCount, 0)
  rerun_audit_run(x, txt)
  expect_identical(x$results$medianTable$rowKeys, list("A", "B", "C"))
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the low and high groups, the time points and the
#   requested number of cut-offs are options, so their rows are laid out in .init()
test_that("survivalcont lays out its result rows before .run()", {
  audit_skip_unloaded("survivalcont")
  set.seed(8)
  n <- 180
  marker <- round(stats::rgamma(n, 4, .2), 1)
  time <- stats::rexp(n, .03 * exp(.05 * (marker - 20)))
  d <- data.frame(time = round(pmin(time, 50), 2) + .1, status = factor(ifelse(time < 50, "Dead", "Alive")),
                  marker = marker, sex = factor(rep(c("F", "M"), length.out = n)))
  args <- list(elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", contexpl = "marker", cutp = "6, 12, 900",
               findcut = TRUE, multiple_cutoffs = TRUE, num_cutoffs = "three", cutoff_method = "quantile",
               person_time = TRUE, time_intervals = "10, 20", rmst_analysis = TRUE, stratified_cox = TRUE, strata_variable = "sex")
  tables <- c("coxTable", "stratifiedCoxTable", "personTimeTable", "rmstTable", "rescutTable", "medianTable", "survTable",
              "multipleCutTable", "multipleMedianTable", "multipleSurvTable")
  make <- function(data, ...) do.call(rerun_audit_object, c(list("survivalcont", data), utils::modifyList(args, list(...))))
  keys <- function(a) lapply(stats::setNames(tables, tables), function(t) a$results[[t]]$rowKeys)
  cell <- function(a, t, key, col) a$results[[t]]$getCell(rowKey = key, col = col)

  a <- make(d[0, ])
  laid_out <- keys(a)
  expect_equal(lengths(laid_out), c(coxTable = 1, stratifiedCoxTable = 1, personTimeTable = 4, rmstTable = 2, rescutTable = 1,
    medianTable = 2, survTable = 6, multipleCutTable = 3, multipleMedianTable = 4, multipleSurvTable = 12))
  rerun_audit_run(a, d)
  expect_identical(keys(a), laid_out)
  cut <- cell(a, "rescutTable", "cutoff", "cutpoint")$value
  expect_equal(cell(a, "medianTable", "low", "records")$value, sum(d$marker <= cut))
  expect_equal(cell(a, "medianTable", "high", "records")$value, sum(d$marker > cut))
  expect_equal(cell(a, "multipleCutTable", "2", "cutpoint_value")$value, stats::median(d$marker))
  expect_identical(cell(a, "survTable", "low|900", "surv")$value, "")
  expect_match(cell(a, "survTable", "low|900", "surv")$footnotes, "Beyond the observed follow-up", fixed = TRUE)

  # No cut-off is searched for with so few events: the rows stay blank and say so.
  few <- d
  few$status[which(few$status == "Dead")[-(1:6)]] <- "Alive"
  rerun_audit_run(a, few)
  for (at in list(c("rescutTable", "cutoff", "cutpoint"), c("medianTable", "high", "records"), c("survTable", "low|12", "surv"),
                  c("rmstTable", "high", "rmst"), c("multipleCutTable", "1", "cutpoint_value"),
                  c("multipleMedianTable", "Lowest marker", "n_patients"),
                  c("multipleSurvTable", "Lowest marker_12", "survival_prob"))) {
    expect_identical(cell(a, at[1], at[2], at[3])$value, "", info = at[1])
    expect_match(cell(a, at[1], at[2], at[3])$footnotes, "fewer than 10 events", fixed = TRUE, info = at[1])
  }
  expect_true(cell(a, "rmstTable", "Overall", "rmst")$value > 0)        # the whole cohort instead

  # A constant marker: a blank Cox row is not a completed Cox regression.
  flat <- transform(d, marker = 5)
  rerun_audit_run(a, flat)
  expect_identical(cell(a, "coxTable", "predictor", "all")$value, "")
  expect_match(cell(a, "coxTable", "predictor", "all")$footnotes, "constant", fixed = TRUE)
  expect_no_match(.native_notice_text(a), "Cox regression\\b[^.]*\\. Results are displayed")

  # The next run starts from the laid-out rows again.
  rerun_audit_run(a, d)
  fresh <- make(d)
  rerun_audit_run(fresh, d)
  expect_identical(keys(a), laid_out)
  expect_identical(rerun_audit_seen(a)[tables], rerun_audit_seen(fresh)[tables])
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): rows that follow from the options, the variables and
#   their levels are laid out in .init(); a level without patients or a time beyond follow-up keeps its row, blank with a footnote
rows_audit_keys <- function(a, tables) lapply(stats::setNames(tables, tables), function(t) a$results[[t]]$rowKeys)
rows_audit_cell <- function(a, t, key, col) a$results[[t]]$getCell(rowKey = key, col = col)
rows_audit_blank <- function(a, t, key, col, reason) {
  expect_identical(rows_audit_cell(a, t, key, col)$value, "", info = paste(t, key))
  expect_match(rows_audit_cell(a, t, key, col)$footnotes, reason, fixed = TRUE, info = paste(t, key))
}

test_that("multisurvival lays out its result rows before .run()", {
  audit_skip_unloaded("multisurvival")
  set.seed(5)
  n <- 180
  arm <- factor(rep(c("A", "B", "C"), length.out = n), levels = c("A", "B", "None", "C"))
  time <- stats::rexp(n, .03 * exp(.3 * as.integer(arm)))
  d <- data.frame(time = round(pmin(time, 50), 2) + .1, status = factor(ifelse(time < 50, "Dead", "Alive")),
                  arm = arm, sex = factor(rep(c("F", "M", "M", "F"), length.out = n)), age = round(stats::runif(n, 35, 85)))
  args <- list(elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", explanatory = c("sex", "arm"), contexpl = "age",
               ph_cox = TRUE, calculateRiskScore = TRUE, ac = TRUE, ac_summary = TRUE, adjexplanatory = "arm", cutp = "6, 12, 900",
               compare_models = TRUE, person_time = TRUE, time_intervals = "10, 20, 900", show_survmetrics = TRUE,
               survmetrics_timepoints = "6, 12, 900")
  tables <- c("fittedTable", "survMetricsTable", "personTimeTable", "cox_phTable", "riskScoreTable", "adjustedSurvTable",
              "adjustedMedianTable", "adjustedCoxTable", "adjustedCoxPHTable", "modelContributionTable")
  make <- function(data, ...) do.call(rerun_audit_object, c(list("multisurvival", data), utils::modifyList(args, list(...))))

  a <- make(d[0, ])                                        # jamovi: no rows in .init(), only levels
  laid_out <- rows_audit_keys(a, tables)
  expect_equal(lengths(laid_out), c(fittedTable = 2 + 4 + 1, survMetricsTable = 1 + 3 * 2 + 1, personTimeTable = 1 + 6 + 3,
    cox_phTable = 4, riskScoreTable = 4, adjustedSurvTable = 4 * 3, adjustedMedianTable = 4, adjustedCoxTable = 1 + 3 + 1,
    adjustedCoxPHTable = 4, modelContributionTable = 3))
  expect_identical(rows_audit_cell(a, "adjustedCoxTable", rows_audit_term("armB"), "Variable")$value, "arm: B (vs A)")
  rerun_audit_run(a, d)
  expect_identical(rows_audit_keys(a, tables), laid_out)

  # The values belong to the row they are in.
  fit <- survival::coxph(survival::Surv(time, status == "Dead") ~ sex + arm + age, data = droplevels(d))
  expect_equal(rows_audit_cell(a, "adjustedCoxTable", rows_audit_term("armC"), "hr")$value, exp(stats::coef(fit)[["armC"]]))
  expect_equal(rows_audit_cell(a, "fittedTable", "6", "multi_hr")$value, exp(stats::coef(fit)[["armC"]]))
  expect_equal(rows_audit_cell(a, "adjustedMedianTable", "C", "records")$value, sum(d$arm == "C"))
  expect_equal(rows_audit_cell(a, "modelContributionTable", rows_audit_term("arm"), "aic")$value,
               stats::AIC(survival::coxph(survival::Surv(time, status == "Dead") ~ sex + age, data = d)))
  expect_equal(rows_audit_cell(a, "survMetricsTable", "c", "value")$value, unname(summary(fit)$concordance[1]))

  # A level nobody has, and a time nobody was followed to: blank cells, never NA, with the reason.
  rows_audit_blank(a, "fittedTable", "5", "multi_hr", "No patients remain")
  rows_audit_blank(a, "adjustedCoxTable", rows_audit_term("armNone"), "hr", "No patients remain")
  rows_audit_blank(a, "adjustedMedianTable", "None", "records", "No patients remain")
  rows_audit_blank(a, "adjustedSurvTable", "None|6", "surv", "No patients remain")
  rows_audit_blank(a, "adjustedSurvTable", "B|900", "surv", "Beyond the observed follow-up")
  rows_audit_blank(a, "survMetricsTable", "auc|900", "value", "Beyond the observed follow-up")

  # The first level emptied: the next one is the reference, and nothing is left of the first run.
  no_a <- transform(d, arm = replace(arm, arm == "A", NA))
  rerun_audit_run(a, no_a)
  expect_equal(lengths(rows_audit_keys(a, tables)), lengths(laid_out))
  expect_identical(rows_audit_cell(a, "adjustedCoxTable", rows_audit_term("armA"), "Variable")$value, "arm: A (vs B)")
  rows_audit_blank(a, "adjustedCoxTable", rows_audit_term("armA"), "hr", "No patients remain")
  fresh <- make(no_a)
  rerun_audit_run(fresh, no_a)
  expect_identical(rerun_audit_seen(a)[tables], rerun_audit_seen(fresh)[tables])

  # No model at all: the rows stay, blank, and the table or the cell says why.
  none <- transform(d, status = factor("Alive", levels = levels(d$status)))
  rerun_audit_run(a, none)
  expect_identical(rows_audit_keys(a, tables), laid_out)
  expect_identical(rows_audit_cell(a, "adjustedSurvTable", "B|6", "surv")$value, "")
  expect_true("unavailable" %in% names(a$results$adjustedSurvTable$notes))
  rows_audit_blank(a, "cox_phTable", 1L, "chisq", "Not calculated")

  # A text column has no levels, so its rows are known only from the fitted model.
  txt <- transform(d, arm = as.character(arm))
  x <- make(txt[0, ])
  expect_equal(x$results$adjustedCoxTable$rowCount, 0)
  rerun_audit_run(x, txt)
  expect_identical(x$results$adjustedCoxTable$rowKeys, as.list(rows_audit_term(names(stats::coef(fit)))))
})

test_that("multisurvival lays out interaction, Fine-Gray and nomogram rows before .run()", {
  audit_skip_unloaded("multisurvival")
  skip_if_not_installed("rms")
  set.seed(6)
  n <- 240
  arm <- factor(rep(c("A", "B", "C"), length.out = n), levels = c("A", "B", "None", "C"))
  time <- stats::rexp(n, .04 * exp(.2 * as.integer(arm)))
  d <- data.frame(time = round(pmin(time, 50), 2) + .1, status = factor(ifelse(time < 50, "Dead", "Alive")),
                  arm = arm, sex = factor(sample(c("F", "M"), n, TRUE)), age = round(stats::runif(n, 35, 85)))
  args <- list(elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", explanatory = c("sex", "arm"), contexpl = "age")
  make <- function(data, ...) do.call(rerun_audit_object, c(list("multisurvival", data), utils::modifyList(args, list(...))))

  a <- make(d[0, ], interactions = list(c("sex", "arm")))
  tables <- c("fittedTable", "interactionTest", "subgroupHR")
  laid_out <- rows_audit_keys(a, tables)
  expect_equal(lengths(laid_out), c(fittedTable = 7 + 3, interactionTest = 3, subgroupHR = 4))
  rerun_audit_run(a, d)
  expect_identical(rows_audit_keys(a, tables), laid_out)
  rows_audit_blank(a, "interactionTest", rows_audit_term("sexM:armNone"), "hr", "No patients remain")
  rows_audit_blank(a, "subgroupHR", paste0(rows_audit_term("sex"), "|", rows_audit_term("arm"), "|None|M"), "hr", "No patients remain")
  fit <- survival::coxph(survival::Surv(time, status == "Dead") ~ sex * arm + age, data = droplevels(d))
  expect_equal(rows_audit_cell(a, "interactionTest", rows_audit_term("sexM:armC"), "hr")$value, exp(stats::coef(fit)[["sexM:armC"]]))
  expect_equal(rows_audit_cell(a, "subgroupHR", paste0(rows_audit_term("sex"), "|", rows_audit_term("arm"), "|A|M"), "hr")$value, exp(stats::coef(fit)[["sexM"]]))

  cr <- transform(d, status = factor(ifelse(status == "Alive", "Censored", ifelse(seq_len(n) %% 4 == 0, "Competing", "Event")),
                                     levels = c("Censored", "Event", "Competing")))
  b <- make(cr[0, ], outcomeLevel = "Event", compare_models = TRUE)
  tables <- c("fittedTable", "eventRecodeTable", "modelContributionTable")
  laid_out <- rows_audit_keys(b, tables)
  expect_equal(lengths(laid_out), c(fittedTable = 5, eventRecodeTable = 4, modelContributionTable = 0))
  rerun_audit_run(b, cr)
  expect_identical(rows_audit_keys(b, tables), laid_out)
  rows_audit_blank(b, "fittedTable", "3", "multi_hr", "No patients remain")

  # The scale of a numeric variable is chosen by the fit; the levels of a factor are not.
  m <- make(d[0, ], showNomogram = TRUE)
  laid_out <- m$results$nomogramPoints$rowKeys
  expect_length(laid_out, 2 + 4)
  rerun_audit_run(m, d)
  expect_identical(utils::head(m$results$nomogramPoints$rowKeys, 6), laid_out)
  expect_gt(m$results$nomogramPoints$rowCount, 6)
  rows_audit_blank(m, "nomogramPoints", "arm|None", "points", "No patients remain")
})

test_that("singlearm lays out its result rows before .run()", {
  audit_skip_unloaded("singlearm")
  set.seed(7)
  time <- stats::rexp(120, .05)
  d <- data.frame(time = round(pmin(time, 40), 2) + .1, status = factor(ifelse(time < 40, "Dead", "Alive")))
  args <- list(elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", cutp = "6, 12, 900",
               person_time = TRUE, time_intervals = "10, 20, 900")
  tables <- c("medianTable", "survTable", "personTimeTable")
  make <- function(data, ...) do.call(rerun_audit_object, c(list("singlearm", data), utils::modifyList(args, list(...))))
  a <- make(d[0, , drop = FALSE])
  laid_out <- rows_audit_keys(a, tables)
  expect_equal(lengths(laid_out), c(medianTable = 1, survTable = 3, personTimeTable = 1 + 4))
  rerun_audit_run(a, d)
  expect_identical(rows_audit_keys(a, tables), laid_out)
  fit <- survival::survfit(survival::Surv(time, status == "Dead") ~ 1, data = d)
  expect_equal(rows_audit_cell(a, "survTable", 2L, "surv")$value, summary(fit, times = 12)$surv)
  rows_audit_blank(a, "survTable", 3L, "surv", "Beyond the observed follow-up")
  rows_audit_blank(a, "personTimeTable", 5L, "rate", "does not cover this interval")

  cr <- transform(d, status = factor(ifelse(status == "Alive", "Censored", ifelse(seq_len(120) %% 3 == 0, "Competing", "Event")),
                                     levels = c("Censored", "Event", "Competing")))
  b <- make(cr[0, ], outcomeLevel = "Event", cif_all_causes = TRUE)
  laid_out <- rows_audit_keys(b, c("cifTable", "eventRecodeTable"))
  expect_equal(lengths(laid_out), c(cifTable = 3 * 3, eventRecodeTable = 4))
  rerun_audit_run(b, cr)
  expect_identical(rows_audit_keys(b, c("cifTable", "eventRecodeTable")), laid_out)
  rows_audit_blank(b, "cifTable", "Overall|900|Event-free", "estimate", "Beyond the observed follow-up")
})

test_that("outcomeorganizer lays out its codes and checks before .run()", {
  audit_skip_unloaded("outcomeorganizer")
  d <- data.frame(status = factor(rep(c("Censored", "Event"), 20), levels = c("Censored", "Event", "Competing")))
  tables <- c("outputTable", "diagnosticsTable", "eventRecodeTable")
  a <- rerun_audit_object("outcomeorganizer", d[0, , drop = FALSE], outcome = "status", outcomeLevel = "Event",
                          outputTable = TRUE, diagnostics = TRUE)
  laid_out <- rows_audit_keys(a, tables)
  expect_identical(laid_out$outputTable, list("0", "1", "2"))
  expect_length(laid_out$diagnosticsTable, 1)
  rerun_audit_run(a, d)
  expect_identical(rows_audit_keys(a, tables), laid_out)
  expect_equal(unname(rows_audit_cell(a, "outputTable", "1", "count")$value), 20)
  rows_audit_blank(a, "outputTable", "2", "count", "No record has this outcome code")
})

test_that("lassocox lays out its fixed rows before .run()", {
  audit_skip_unloaded("lassocox")
  skip_if_not_installed("glmnet")
  set.seed(9)
  n <- 160
  d <- data.frame(arm = factor(rep(c("A", "B", "C"), length.out = n), levels = c("A", "B", "None", "C")),
                  sex = factor(sample(c("F", "M"), n, TRUE)), age = round(stats::runif(n, 35, 85)), size = stats::rnorm(n))
  time <- stats::rexp(n, .04 * exp(1.2 * (d$arm == "C") + .8 * d$size))
  d$time <- pmin(time, 40) + .1
  d$status <- factor(ifelse(time < 40, "Dead", "Alive"))
  tables <- c("suitabilityChecks", "encoding", "reproducibility")
  a <- rerun_audit_object("lassocox", d[0, ], elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", censorLevel = "Alive",
    explanatory = c("arm", "sex", "age", "size"), nfolds = 5, suitabilityCheck = TRUE, showEncoding = TRUE, showReproducibility = TRUE)
  laid_out <- rows_audit_keys(a, tables)
  expect_equal(lengths(laid_out), c(suitabilityChecks = 7, encoding = 3 + 1 + 1 + 1, reproducibility = 13 + 5))
  rerun_audit_run(a, d)
  expect_identical(rows_audit_keys(a, tables), laid_out)
  level <- vapply(laid_out$encoding, function(k) rows_audit_cell(a, "encoding", k, "level")$value, "")
  rows_audit_blank(a, "encoding", laid_out$encoding[[which(level == "None")]], "selected", "no patients in the rows analyzed")
  expect_true(rows_audit_cell(a, "encoding", laid_out$encoding[[which(level == "C")]], "selected")$value %in% c("Yes", "No"))
})

# finalfit splits its row names at ":" and stopped the whole analysis on a category such as "ratio 1:2".
test_that("a category name with a colon gives the same regression table as any other name", {
  skip_if_not_installed("finalfit")
  d <- rerun_audit_data()
  d$arm <- factor(ifelse(d$arm == "A", "ratio 1:2", "ratio 2:1"))
  plain <- transform(d, arm = factor(sub(":", ";", arm)))
  table_of <- function(name, data, ...) {
    a <- rerun_audit_run(rerun_audit_object(name, data, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", ...), data)
    items <- Filter(function(x) inherits(x, "Table") && x$rowCount > 0, a$results$items)
    lapply(items[grepl("cox|fitted", names(items), ignore.case = TRUE)], function(x) unname(as.matrix(x$asDF)))
  }
  args <- list(multisurvival = list(explanatory = c("arm", "site")), survival = list(explanatory = "arm"))
  for (name in intersect(names(args), audit_loaded(names(args)))) {
    colon <- do.call(table_of, c(list(name, d), args[[name]]))
    expect_true(any(grepl("ratio 2:1", unlist(colon), fixed = TRUE)), info = name)
    expect_equal(lapply(colon, function(x) gsub(":", ";", x)),
                 lapply(do.call(table_of, c(list(name, plain), args[[name]])), function(x) gsub(":", ";", x)), info = name)
  }
  audit_skip_unloaded(names(args))
})

test_that("multisurvival gives person-time when a group has a missing level", {
  audit_skip_unloaded("multisurvival")
  d <- rerun_audit_data()
  d$arm[1:20] <- NA
  levels_kept <- levels(d$arm)
  d$arm <- addNA(d$arm)
  a <- rerun_audit_object("multisurvival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
                          explanatory = c("arm", "site"), person_time = TRUE, time_intervals = "10, 20")
  rerun_audit_run(a, d)
  shown <- a$results$personTimeTable$asDF
  expect_false(anyNA(shown$interval))
  for (g in levels_kept) expect_equal(sum(grepl(paste0("\\b", g, "$"), shown$interval)), 1, info = g)
})

# The input checks used to run after the results had been emptied.
test_that("a refused survivalcont run leaves the previous results in place", {
  audit_skip_unloaded("survivalcont")
  d <- rerun_audit_data()
  a <- rerun_audit_object("survivalcont", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", contexpl = "age",
                          findcut = TRUE, person_time = TRUE)
  rerun_audit_run(a, d)
  expect_gt(a$results$personTimeTable$rowCount, 0)
  expect_match(rerun_audit_cell(a$results$coxTable, a$results$coxTable$rowKeys[[1]], "HR_univariable"), "[0-9]")
  rerun_audit_refused(a, "zero|positive", transform(d, time = 0))
  rerun_audit_refused(a, "infinite", transform(d, age = replace(age, 1, Inf)))
})

test_that("survival prints the last person-time interval rounded and forgets an old age adjustment", {
  audit_skip_unloaded("survival")
  d <- rerun_audit_data()
  d$time[1] <- 60.7562548974409
  a <- rerun_audit_object("survival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", explanatory = "arm",
                          person_time = TRUE, time_intervals = "10, 20")
  a$results$ageAdjustedExplanation$setContent("from an earlier run")
  rerun_audit_run(a, d)
  expect_true("20-60.8" %in% a$results$personTimeTable$asDF$interval)
  expect_false(identical(a$results$ageAdjustedExplanation$content, "from an earlier run"))
})

# 2026-12-29 ClinicoPathDescriptives [LOW], same class: explanation stood above every result.
test_that("timeinterval explains itself only when asked, and its start-up help leaves with the first result", {
  audit_skip_unloaded("timeinterval")
  d <- data.frame(from = rep("2020-01-01", 30), to = format(as.Date("2020-06-01") + 20 * 1:30))
  shown <- function(...) {
    a <- timeintervalClass$new(options = timeintervalOptions$new(...), data = d)
    suppressWarnings(suppressMessages(a$run()))
    vapply(c("todo", "aboutPanel", "personTimeInfo", "summary"), function(i) a$results[[i]]$visible, logical(1), USE.NAMES = FALSE)
  }
  expect_identical(shown(dx_date = "from", fu_date = "to"), c(FALSE, FALSE, FALSE, TRUE))
  expect_identical(shown(dx_date = "from", fu_date = "to", show_explanations = TRUE), c(FALSE, TRUE, TRUE, TRUE))
  expect_identical(shown(show_explanations = TRUE)[1:3], c(TRUE, FALSE, FALSE))
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: the Cox table of multisurvival holds numbers; the text columns are an option
test_that("the multisurvival table shows model numbers, and the text columns only on request", {
  audit_skip_unloaded("multisurvival")
  d <- rerun_audit_data()
  make <- function(...) rerun_audit_run(rerun_audit_object("multisurvival", d, elapsedtime = "time", outcome = "status",
    outcomeLevel = "Dead", explanatory = c("arm", "site"), contexpl = "age", ...), d)
  a <- make()
  tab <- a$results$fittedTable
  numbers <- function(table, pre) unname(vapply(c("_hr", "_lower", "_upper", "_p"), function(col) {
    value <- rerun_audit_cell(table, "4", paste0(pre, col)); expect_type(value, "double"); value }, 0))
  oracle <- function(terms, term) {
    fit <- summary(survival::coxph(stats::reformulate(terms, "survival::Surv(time, status == 'Dead')"), data = d))
    unname(c(fit$conf.int[term, c(1, 3, 4)], fit$coefficients[term, 5]))
  }
  expect_identical(c(rerun_audit_cell(tab, "4", "variable"), rerun_audit_cell(tab, "4", "level")), c("", "S"))
  expect_equal(numbers(tab, "multi"), oracle(c("arm", "site", "age"), "siteS"), tolerance = 1e-10)
  expect_equal(numbers(tab, "uni"), oracle("site", "siteS"), tolerance = 1e-10)
  for (col in c("uni_hr", "multi_hr")) rows_audit_blank(a, "fittedTable", "1", col, "Reference level")
  expect_identical(rerun_audit_cell(tab, "1", "multi_p"), "")
  expect_match(tab$getColumn("variable")$title, "^Dependent: Surv\\(")

  text <- c("HR_univariable", "HR_multivariable")
  shown <- function(table, cols) vapply(cols, function(col) isTRUE(table$getColumn(col)$visible), NA, USE.NAMES = FALSE)
  expect_identical(shown(tab, text), c(FALSE, FALSE))
  both <- make(combinedText = TRUE)$results$fittedTable
  expect_identical(shown(both, c(text, "multi_hr")), c(TRUE, TRUE, TRUE))
  ref <- oracle(c("arm", "site", "age"), "siteS")
  expect_match(rerun_audit_cell(both, "4", "HR_multivariable"), sprintf("%.2f (%.2f-%.2f, p", ref[1], ref[2], ref[3]), fixed = TRUE)
  expect_identical(rerun_audit_cell(both, "1", "HR_multivariable"), "-")
  expect_identical(numbers(both, "multi"), numbers(tab, "multi"))
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: a number that the model does not give is blank and says why
test_that("interaction, stratified and aliased rows of the multisurvival table give the reason for a blank number", {
  audit_skip_unloaded("multisurvival")
  d <- rerun_audit_data()
  d$arm2 <- factor(ifelse(d$arm == "B", "y", "x"))
  make <- function(...) rerun_audit_run(rerun_audit_object("multisurvival", d, elapsedtime = "time", outcome = "status",
    outcomeLevel = "Dead", contexpl = "age", ...), d)
  row <- function(a, label, level = NULL) {
    cells <- function(col) vapply(a$results$fittedTable$rowKeys, function(k) paste(rerun_audit_cell(a$results$fittedTable, k, col)), "")
    unlist(a$results$fittedTable$rowKeys)[if (is.null(level)) grepl(label, cells("variable"), fixed = TRUE) else cells("level") == level]
  }
  crossed <- make(explanatory = c("arm", "site"), interactions = list(c("arm", "site")))
  key <- row(crossed, "arm: B * site: N"); if (!length(key)) key <- row(crossed, "arm: B * site: S")
  rows_audit_blank(crossed, "fittedTable", key[1], "uni_hr", "multivariable model only")
  expect_type(rerun_audit_cell(crossed$results$fittedTable, key[1], "multi_hr"), "double")

  strata <- make(explanatory = c("arm", "site"), use_stratify = TRUE, stratvar = "site")
  rows_audit_blank(strata, "fittedTable", row(strata, level = "W"), "multi_hr", "Stratification variable")
  expect_type(rerun_audit_cell(strata$results$fittedTable, row(strata, level = "W"), "uni_hr"), "double")
  fit <- survival::coxph(survival::Surv(time, status == "Dead") ~ arm + age + survival::strata(site), data = d)
  expect_equal(rerun_audit_cell(strata$results$fittedTable, row(strata, level = "B"), "multi_hr"), exp(stats::coef(fit)[["armB"]]), tolerance = 1e-10)

  twice <- make(explanatory = c("arm", "arm2"))
  rows_audit_blank(twice, "fittedTable", row(twice, level = "y"), "multi_hr", "aliased")
  expect_type(rerun_audit_cell(twice$results$fittedTable, row(twice, level = "y"), "uni_hr"), "double")
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: adjusted probabilities and hazard ratios are numbers, not formatted text
test_that("the adjusted multisurvival tables hold numbers", {
  audit_skip_unloaded("multisurvival")
  d <- rerun_audit_data()
  a <- rerun_audit_run(rerun_audit_object("multisurvival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
    explanatory = "arm", contexpl = "age", ac = TRUE, ac_summary = TRUE, adjexplanatory = "arm", cutp = "12"), d)
  fit <- survival::coxph(survival::Surv(time, status == "Dead") ~ arm + age, data = d)
  average <- mean(summary(survival::survfit(fit, newdata = transform(d, arm = factor("B", levels(arm)))), times = 12)$surv)
  expect_equal(rerun_audit_cell(a$results$adjustedSurvTable, "B|12", "surv"), average, tolerance = 1e-8)
  cox <- a$results$adjustedCoxTable
  expect_equal(vapply(c("hr", "lower", "upper"), function(col) rerun_audit_cell(cox, rows_audit_term("armB"), col), 0, USE.NAMES = FALSE),
               unname(summary(fit)$conf.int["armB", c(1, 3, 4)]), tolerance = 1e-10)
  expect_false(cox$getColumn("HR")$visible)
  expect_match(rerun_audit_cell(cox, rows_audit_term("armB"), "HR"), sprintf("%.2f (", exp(stats::coef(fit)[["armB"]])), fixed = TRUE)
  expect_identical(cox$getColumn("hr")$title, "HR")
  fine_gray <- rerun_audit_object("multisurvival", d, elapsedtime = "time", outcome = "code", outcomeLevel = "Event",
    explanatory = "arm", contexpl = "age", ac = TRUE, ac_summary = TRUE, adjexplanatory = "arm")$results
  expect_identical(c(fine_gray$adjustedCoxTable$getColumn("hr")$title, fine_gray$fittedTable$getColumn("multi_hr")$title), c("sHR", "sHR"))
})

# library-audit 2027-01-01 jsurvival [LOW] DONE: messages are native notices of their own run
test_that("multisurvival messages are banners that a later or refused run treats correctly", {
  audit_skip_unloaded("multisurvival")
  d <- rerun_audit_data()
  few <- transform(d, status = factor(ifelse(seq_along(time) <= 7, "Dead", "Alive"), levels = levels(status)))
  a <- rerun_audit_object("multisurvival", few, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
                          explanatory = "arm", contexpl = "age")
  expect_identical(.native_notice_text(a), "")
  rerun_audit_run(a, few)
  expect_true(.native_notice_has(a, "STRONG_WARNING", "event"))
  many <- .native_notice_text(a)
  rerun_audit_refused(a, "must be different variables", few, elapsedtime = "status")   # the earlier table and banners stay
  expect_identical(.native_notice_text(a), many)
  rerun_audit_run(a, d)
  fresh <- rerun_audit_run(rerun_audit_object("multisurvival", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
                                              explanatory = "arm", contexpl = "age"), d)
  expect_lt(nchar(.native_notice_text(a)), nchar(many))
  expect_identical(.native_notice_text(a), .native_notice_text(fresh))
  expect_no_match(.native_notice_text(a), "</?[a-z]+[ >]|&lt;")
})

# library-audit 2027-01-01 jsurvival [LOW] DONE: a control that the run would ignore is disabled
test_that("the elapsed-time box of multisurvival is off while dates give the time", {
  skip_if_not(jsurvival_source_available, "package source tree not available")
  nodes <- collect_jsurvival_nodes(read_jsurvival_definition("multisurvival", "u")$children)
  enabled <- unlist(lapply(nodes, function(node) if (identical(as.character(node$name), "elapsedtime")) node$enable))
  expect_identical(enabled, "(!tint)")
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: the hazard ratio, its limits and the p-value are number columns,
#   unrounded from the model; the combined text is a column behind a checkbox
test_that("the survival Cox table gives its estimates as numbers and the combined text on request", {
  audit_skip_unloaded("survival")
  d <- survival_audit_data()
  d$sex <- factor(rep(c("F", "M"), c(70, 90)))
  numbers <- c("hr", "lower", "upper", "p")
  row <- function(a, key, cols = numbers) vapply(cols, function(col) a$results$coxTable$getCell(rowKey = key, col = col)$value, 0)
  expected <- function(fit, term) { s <- summary(fit); unname(c(s$conf.int[term, c(1, 3, 4)], s$coefficients[term, 5])) }
  title <- function(a, col) a$results$coxTable$getColumn(col)$title

  a <- survival_audit_object(d, combinedText = FALSE)
  survival_audit_run(a)
  table <- a$results$coxTable
  fit <- survival::coxph(survival::Surv(time, status == "Dead") ~ arm, data = d)
  for (key in c("B", "C", "D")) expect_equal(unname(row(a, key)), expected(fit, paste0("arm", key)), info = key)
  expect_true(all(vapply(numbers, function(col) table$getColumn(col)$visible && table$getColumn(col)$type == "number", NA)))
  expect_false(table$getColumn("HR_univariable")$visible)

  # The reference level is blank and says so, once, also after a second run.
  survival_audit_run(a)
  for (col in numbers) expect_identical(table$getCell(rowKey = "A", col = col)$value, "", info = col)
  expect_identical(as.character(table$getCell(rowKey = "A", col = "hr")$footnotes), "Reference level")

  on <- survival_audit_object(d, combinedText = TRUE)
  survival_audit_run(on)
  expect_true(on$results$coxTable$getColumn("HR_univariable")$visible)
  expect_match(on$results$coxTable$getCell(rowKey = "B", col = "HR_univariable")$value,
               sprintf("%.2f (%.2f-%.2f, p", row(on, "B")[1], row(on, "B")[2], row(on, "B")[3]), fixed = TRUE)

  # A stratified model replaces the numbers as well, and both titles say so.
  strata <- survival::strata
  by_sex <- survival_audit_object(d, stratified_cox = TRUE, strata_variable = "sex")
  survival_audit_run(by_sex)
  fit <- survival::coxph(survival::Surv(time, status == "Dead") ~ arm + strata(sex), data = d)
  expect_equal(unname(row(by_sex, "C")), expected(fit, "armC"))
  expect_identical(c(title(by_sex, "hr"), title(by_sex, "HR_univariable")), rep("HR (stratified)", 2))
  expect_identical(title(a, "hr"), "HR")

  # No event in one group: its cells are blank and the note names it; the other groups keep their numbers.
  none <- transform(d, status = replace(status, arm == "D", "Alive"))
  a <- survival_audit_object(none)
  survival_audit_run(a)
  for (col in numbers) expect_identical(a$results$coxTable$getCell(rowKey = "D", col = col)$value, "", info = col)
  expect_match(a$results$coxTable$notes$not_estimable$note, "not estimable for D", fixed = TRUE)
  expect_true(all(is.finite(row(a, "B"))))
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: the age-adjusted table has one set of number columns per model
test_that("the survival age-adjusted table gives both models as numbers", {
  audit_skip_unloaded("survival")
  d <- survival_audit_data()
  cells <- c("hr", "lower", "upper", "p")
  cell <- function(a, key, col) a$results$ageAdjustedCoxTable$getCell(rowKey = key, col = col)
  row <- function(a, key, set) vapply(paste0(set, cells), function(col) cell(a, key, col)$value, 0, USE.NAMES = FALSE)
  expected <- function(fit, term) { s <- summary(fit); unname(c(s$conf.int[term, c(1, 3, 4)], s$coefficients[term, 5])) }
  text <- c("hr_unadjusted", "hr_age_adjusted")

  a <- survival_audit_object(d, age_adjustment = TRUE, age_variable = "age")
  survival_audit_run(a)
  plain <- survival::coxph(survival::Surv(time, status == "Dead") ~ arm, data = d)
  adjusted <- survival::coxph(survival::Surv(time, status == "Dead") ~ arm + age, data = d)
  for (level in c("B", "C", "D")) {
    expect_equal(row(a, paste0("group:", level), "uni_"), expected(plain, paste0("arm", level)), info = level)
    expect_equal(row(a, paste0("group:", level), "multi_"), expected(adjusted, paste0("arm", level)), info = level)
  }
  # The p-value of age is in its column, not inside the level name; the unadjusted model has no age.
  expect_equal(row(a, "age", "multi_"), expected(adjusted, "age"))
  expect_identical(cell(a, "age", "levels")$value, "per unit")
  for (col in paste0("uni_", cells)) expect_identical(cell(a, "age", col)$value, "", info = col)
  expect_match(cell(a, "age", "uni_hr")$footnotes, "not in the unadjusted model", fixed = TRUE)
  shown <- function(a) vapply(text, function(col) a$results$ageAdjustedCoxTable$getColumn(col)$visible, NA, USE.NAMES = FALSE)
  expect_identical(shown(a), c(FALSE, FALSE))
  expect_identical(shown(survival_audit_object(d, age_adjustment = TRUE, age_variable = "age", combinedText = TRUE)), c(TRUE, TRUE))

  none <- transform(d, status = replace(status, arm == "D", "Alive"))
  a <- survival_audit_object(none, age_adjustment = TRUE, age_variable = "age")
  survival_audit_run(a)
  for (col in paste0(rep(c("uni_", "multi_"), each = 4), cells))
    expect_identical(cell(a, "group:D", col)$value, "", info = col)
  expect_match(a$results$ageAdjustedCoxTable$notes$not_estimable$note, "not estimable", fixed = TRUE)
})

# library-audit 2027-01-01 jsurvival [LOW] DONE: messages are native notices, and a refused run leaves the earlier ones
test_that("survival reports its messages as native notices", {
  audit_skip_unloaded("survival")
  d <- survival_audit_data()
  a <- survival_audit_object(d)
  expect_false(any(c("strongWarnings", "warnings", "infoMessages") %in% names(a$results$items)))
  survival_audit_run(a, transform(d, time = replace(time, 1:3, NA), status = replace(status, arm == "D", "Alive")))
  expect_true(.native_notice_has(a, "WARNING", "3 with missing time"))
  expect_true(.native_notice_has(a, "WARNING", "Group(s) with zero events: D"))
  expect_true(.native_notice_has(a, "INFO", "Survival analysis completed on 157 observations"))

  # A refused run: same banners, same table.
  seen <- function() list(.native_notice_text(a), lapply(a$results$coxTable$columns, function(k) lapply(k$cells, function(z) z$value)))
  before <- seen()
  expect_error(survival_audit_run(a, transform(d, time = replace(time, 3, -5))), "negative survival times")
  expect_identical(seen(), before)

  # A run with fewer messages hides the banners it has no use for.
  survival_audit_run(a, d)
  expect_false(.native_notice_has(a, pattern = "missing time"))
  expect_false(.native_notice_has(a, pattern = "zero events"))
  expect_length(.native_notices(a), 1)

  # Plain text: a level named "<LOD" is readable, not "&lt;LOD".
  named <- transform(d, arm = factor(arm, labels = c("A & E", "B", "C", "<LOD")), status = replace(status, arm == "D", "Alive"))
  a <- survival_audit_object(named)
  survival_audit_run(a)
  expect_match(.native_notice_text(a), "zero events: < LOD", fixed = TRUE)
  expect_no_match(.native_notice_text(a), "&lt;|&amp;|<[a-zA-Z/]")
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: every column is declared in the .r.yaml under a plain name
test_that("the survival REMARK table has named columns from the start", {
  audit_skip_unloaded("survival")
  d <- survival_audit_data()
  columns <- c("number", "section", "item", "status", "note")
  a <- survival_audit_object(d, remark_checklist = TRUE)
  expect_identical(names(a$results$remarkItems$columns), columns)
  expect_equal(a$results$remarkItems$rowCount, 20)
  survival_audit_run(a)
  survival_audit_run(a)
  shown <- a$results$remarkItems$asDF
  expect_named(shown, columns)
  expect_identical(shown$number, 1:20)
  expect_true(all(nzchar(shown$status)))
  expect_match(shown$note[1], "Variable analyzed here: arm", fixed = TRUE)
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: ratio, limits and p are number columns; the combined text is opt-in
test_that("survivalcont shows the hazard ratio as numbers and the combined text only on request", {
  audit_skip_unloaded("survivalcont")
  d <- rerun_audit_data()
  d$tiny <- d$age / 1e6
  d$wide <- d$age * 5000
  make <- function(marker, ...) {
    a <- rerun_audit_object("survivalcont", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", contexpl = marker, ...)
    rerun_audit_run(a, d)
  }
  fit <- function(marker) summary(survival::coxph(survival::Surv(d$time, d$status == "Dead") ~ d[[marker]]))
  cell <- function(a, col) rerun_audit_cell(a$results$coxTable, "predictor", col)
  numbers <- c("hr", "lower", "upper")
  shown <- function(a, col) a$results$coxTable$columns[[col]]$visible

  off <- make("age"); on <- make("age", combinedText = TRUE)
  for (a in list(off, on)) {
    expect_equal(vapply(numbers, function(x) cell(a, x), 1), fit("age")$conf.int[1, c(1, 3, 4)], ignore_attr = TRUE)
    expect_equal(cell(a, "p"), fit("age")$coefficients[1, 5])
    expect_true(all(vapply(c(numbers, "p"), function(x) shown(a, x), TRUE)))
  }
  text <- c("HR_univariable", "HR_multivariable")
  expect_identical(vapply(text, function(x) shown(off, x), TRUE, USE.NAMES = FALSE), c(FALSE, FALSE))
  expect_identical(vapply(text, function(x) shown(on, x), TRUE, USE.NAMES = FALSE), c(TRUE, TRUE))
  for (x in text) expect_match(cell(on, x), "^[0-9.]+ \\([0-9.]+-[0-9.]+, p[=<][0-9.]+\\)$")

  # A limit that cannot be written as a number: blank cells with the reason; the p-value stands.
  out <- make("tiny")
  for (x in numbers) rows_audit_blank(out, "coxTable", "predictor", x, "outside the numeric range")
  expect_equal(cell(out, "p"), fit("tiny")$coefficients[1, 5])

  # No model: every cell is blank, and the row says why.
  d$flat <- 5
  none <- make("flat")
  for (x in c(numbers, "p", text)) expect_identical(cell(none, x), "")
  rows_audit_blank(none, "coxTable", "predictor", "all", "constant")

  # A per-unit ratio the cells can only print as 1.00 is written out below the table.
  expect_null(off$results$coxTable$notes$precision)
  expect_match(make("wide")$results$coxTable$notes$precision$note, sprintf("the hazard ratio is %.8g", fit("wide")$conf.int[1, 1]), fixed = TRUE)
})

# library-audit 2027-01-01 jsurvival [LOW] DONE: messages are native notices; no Html item carries them
test_that("survivalcont and lassocox give their messages as native notices", {
  audit_skip_unloaded(c("survivalcont", "lassocox"))
  skip_if_not_installed("glmnet")
  gone <- c("errors", "strongWarnings", "warnings", "infoMessages", "clinicalWarnings", "info", "notices", "messages")
  banners <- function(a) stats::setNames(vapply(.native_notices(a), function(n) n$content, ""), .native_notice_types(a))

  d <- rerun_audit_data()
  few <- d[1:30, ]
  few$status[which(few$status == "Dead")[-(1:6)]] <- "Alive"
  few$time <- few$time / 40
  a <- rerun_audit_object("survivalcont", few, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", contexpl = "age")
  expect_false(any(gone %in% names(a$results$items)))
  rerun_audit_run(a, few)
  many <- banners(a)
  expect_true(any(grepl("^Only 6 event\\(s\\) detected", many[names(many) == "STRONG_WARNING"])))
  expect_true(any(grepl("^Short median follow-up", many[names(many) == "WARNING"])))   # was the clinicalWarnings box
  expect_false(any(grepl("<[a-z/]|&[a-z#0-9]+;", many)))
  expect_false(is.unsorted(match(names(many), c("ERROR", "STRONG_WARNING", "WARNING", "INFO"))))

  # A refused run leaves the table and its banners; a clean one hides the banners it no longer raises.
  before <- rerun_audit_cell(a$results$coxTable, "predictor", "hr")
  expect_error(rerun_audit_run(a, transform(few, time = -1)), "negative")
  expect_identical(rerun_audit_cell(a$results$coxTable, "predictor", "hr"), before)
  expect_identical(banners(a), many)
  rerun_audit_run(a, d)
  expect_lt(length(banners(a)), length(many))
  expect_false(any(grepl("Only 6 event|Short median", banners(a))))

  # A Cox model that cannot be fitted is an error banner, not a box in the metrics panel.
  rerun_audit_run(a, transform(d, age = 5))
  expect_match(banners(a)[["ERROR"]], "Cox regression analysis failed.*is constant")
  expect_identical(a$results$tCoxtext2$content, "<div></div>")

  set.seed(3)
  n <- 120
  l <- data.frame(time = stats::rexp(n, .05) + .1, status = factor(ifelse(stats::runif(n) < .6, "Dead", "Alive")),
                  x = stats::rnorm(n), y = stats::rnorm(n), z = stats::rnorm(n))
  gaps <- l
  gaps$x[1:15] <- NA
  gaps$status[which(gaps$status == "Dead")[-(1:20)]] <- "Alive"
  gaps$status[which(!is.na(gaps$x) & gaps$status == "Dead")[-(1:8)]] <- "Alive"
  b <- rerun_audit_object("lassocox", l, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", censorLevel = "Alive",
                          explanatory = c("x", "y", "z"), nfolds = 3)
  expect_false(any(gone %in% names(b$results$items)))
  rerun_audit_run(b, gaps)
  many <- banners(b)
  expect_match(many[["STRONG_WARNING"]], "^Only 8 events")
  expect_true(any(grepl("^Excluded 15 row", many[names(many) == "WARNING"])))
  expect_identical(b$results$todo$content, "<div></div>")
  expect_error(rerun_audit_run(b, transform(gaps, time = -1)), "negative")
  expect_identical(banners(b), many)
  rerun_audit_run(b, l)
  expect_false(any(grepl("Only 8 events|Excluded 15", banners(b))))
  # An empty cohort is a banner; the welcome text stays in its panel.
  rerun_audit_run(b, l[0, ])
  expect_match(banners(b), "no rows", fixed = TRUE)
  start <- rerun_audit_object("lassocox", l)
  expect_match(start$results$todo$content, "Welcome")
  expect_length(banners(start), 0)
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: the suitability checks are a table with declared columns
test_that("lassocox declares the columns of its suitability table", {
  audit_skip_unloaded("lassocox")
  skip_if_not_installed("glmnet")
  declared <- get("lassocoxResults", jsurvival_test_ns(), inherits = FALSE)$new(
    options = get("lassocoxOptions", jsurvival_test_ns(), inherits = FALSE)$new())
  expect_identical(names(declared$suitabilityChecks$columns), c("status", "check", "value", "detail"))
  set.seed(4)
  n <- 100
  d <- data.frame(time = stats::rexp(n, .05) + .1, status = factor(rep(c("Dead", "Alive"), n / 2)),
                  x = stats::rnorm(n), y = stats::rnorm(n))
  a <- rerun_audit_object("lassocox", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", censorLevel = "Alive",
                          explanatory = c("x", "y"), nfolds = 3, suitabilityCheck = TRUE)
  checks <- a$results$suitabilityChecks$asDF$check
  expect_length(checks, 7)
  for (i in 1:2) rerun_audit_run(a, d)
  shown <- a$results$suitabilityChecks$asDF
  expect_identical(shown$check, checks)                       # the rows laid out before the run, filled once
  expect_identical(shown$value[checks == "Events-Per-Variable"], "25.0 (nEvents=50, p=2)")
  expect_true(all(nzchar(shown$status)) && all(nzchar(shown$detail)))

  # A verdict that asks for attention is a banner; the panel keeps the all-clear and the recommendations.
  overall <- function(few) {
    d$status <- factor(ifelse(seq_len(n) %% 2 == 1 & seq_len(n) <= 2 * few, "Dead", "Alive"))
    b <- rerun_audit_run(a, d)
    expect_no_match(b$results$suitabilityReport$content, "Some issues require attention|Data is usable")
    Filter(function(x) startsWith(x$content, "Data Suitability Assessment: "), .native_notices(b))
  }
  verdict <- overall(6)
  expect_length(verdict, 1)
  expect_match(verdict[[1]]$content, "Some issues require attention", fixed = TRUE)
  expect_true(.native_notice_has(a, "WARNING", verdict[[1]]$content))
})

# library-audit 2027-01-01 jsurvival [LOW] DONE: a choice the analysis refuses says so in the list
test_that("survivalcont labels competing risks as not available and refuses it", {
  audit_skip_unloaded("survivalcont")
  files <- file.path(jsurvival_audit_root, "jamovi", "survivalcont.a.yaml")
  for (file in files[file.exists(files)]) {
    type <- Filter(function(o) identical(o$name, "analysistype"), yaml::read_yaml(file)$options)[[1]]
    titles <- vapply(type$options, function(o) o$title, "")
    names(titles) <- vapply(type$options, function(o) o$name, "")
    expect_identical(titles[["compete"]], "Competing Risks (not available here)")
  }
  d <- rerun_audit_data()
  a <- rerun_audit_object("survivalcont", d, elapsedtime = "time", outcome = "code", contexpl = "age", multievent = TRUE,
                          analysistype = "compete", dod = "Event", dooc = "Competing", awod = "Censored")
  expect_error(rerun_audit_run(a, d), "does not support competing risks")
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: ratio, limits and p are number columns; the combined text is opt-in
test_that("oddsratio shows both odds ratios as numbers and the combined text only on request", {
  audit_skip_unloaded("oddsratio")
  skip_if_not_installed("logistf")
  d <- rerun_audit_data()
  make <- function(...) {
    a <- rerun_audit_object("oddsratio", d, outcome = "status", outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                            explanatory = c("arm", "age"), ...)
    # The levels decide the rows, so the table is laid out before any model is fitted.
    expect_identical(a$results$fittedTable$asDF$level, c("A", "B", "Mean (SD)"))
    rerun_audit_run(a, d)
  }
  d$event <- as.integer(d$status == "Dead")
  ml <- function(terms) {
    fit <- stats::glm(stats::reformulate(terms, "event"), stats::binomial(), d)
    cbind(exp(cbind(stats::coef(fit), suppressMessages(stats::confint(fit)))), summary(fit)$coefficients[, 4])[-1, , drop = FALSE]
  }
  firth <- function(terms) {
    fit <- logistf::logistf(stats::reformulate(terms, "event"), d)
    cbind(exp(cbind(fit$coefficients, fit$ci.lower, fit$ci.upper)), fit$prob)[-1, , drop = FALSE]
  }
  shown <- function(a, model) unname(as.matrix(a$results$fittedTable$asDF[2:3, paste0(model, c("_or", "_lower", "_upper", "_p"))]))
  text <- c("OR_univariable", "OR_multivariable")
  for (penalized in c(FALSE, TRUE)) {
    fit <- if (penalized) firth else ml
    off <- make(usePenalized = penalized)
    on <- make(usePenalized = penalized, combinedText = TRUE)
    for (a in list(off, on)) {
      expect_equal(shown(a, "uni"), unname(rbind(fit("arm"), fit("age"))), tolerance = 1e-6)
      expect_equal(shown(a, "multi"), unname(fit(c("arm", "age"))), tolerance = 1e-6)
      for (col in c("uni_or", "multi_or")) {
        reference <- a$results$fittedTable$getCell(rowKey = "1", col = col)
        expect_identical(reference$value, "")
        expect_match(reference$footnotes, "Reference level")
      }
    }
    expect_false(any(text %in% names(off$results$fittedTable$asDF)))
    expect_true(all(text %in% names(on$results$fittedTable$asDF)))
    expect_match(rerun_audit_cell(on$results$fittedTable, "2", "OR_multivariable"), "^[0-9.]+ \\([0-9.]+-[0-9.]+, p[=<][0-9.]+\\)$")
    firth_title <- grepl("Firth", on$results$fittedTable$getColumn("multi_or")$superTitle)
    expect_identical(firth_title, penalized)
  }
  # The counts stand under the outcome level they belong to.
  counts <- table(d$arm, d$status)
  for (level in c("Alive", "Dead")) {
    column <- Filter(function(x) identical(x$title, level), off$results$fittedTable$columns)[[1]]
    expect_match(rerun_audit_cell(off$results$fittedTable, "2", column$name), paste0("^", counts["B", level], " "))
  }
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: a withheld odds ratio is a blank cell with one reason
test_that("oddsratio leaves the cells of a withheld odds ratio blank and says why", {
  audit_skip_unloaded("oddsratio")
  skip_if_not_installed("logistf")
  make <- function(d, v, ...) rerun_audit_run(rerun_audit_object("oddsratio", d, outcome = "y", outcomeLevel = "yes",
    outcomeNegativeLevel = "no", explanatory = v, combinedText = TRUE, ...), d)
  blank <- function(a, row, models, reason) for (model in models) {
    for (col in c("or", "lower", "upper", "p"))
      expect_identical(rerun_audit_cell(a$results$fittedTable, row, paste0(model, "_", col)), "", info = paste(model, col))
    notes <- a$results$fittedTable$getCell(rowKey = row, col = paste0(model, "_or"))$footnotes
    expect_length(notes, 1L)
    expect_match(notes, reason, fixed = TRUE)
  }
  both <- c("uni", "multi")
  d <- data.frame(y = factor(rep(c("no", "yes", "no"), c(50, 50, 100))), g = factor(rep(c("a", "b"), each = 100)))
  blank(make(d, "g"), "2", both, "no finite odds ratio exists")
  expect_gt(rerun_audit_cell(make(d, "g", usePenalized = TRUE)$results$fittedTable, "2", "multi_or"), 0)

  # A real estimate that no cell can print is not called separation.
  set.seed(5)
  x <- stats::rnorm(400, .002, .001)
  tiny <- data.frame(x = x, y = factor(ifelse(stats::runif(400) < stats::plogis(-2 + 1000 * (x - .002)), "yes", "no")))
  blank(make(tiny, "x"), "1", both, "This is not separation")
  expect_identical(rerun_audit_cell(make(tiny, "x")$results$fittedTable, "1", "OR_multivariable"), "too extreme to print")

  # One univariable Firth model that fails leaves only its own cells empty.
  set.seed(6)
  two <- data.frame(y = factor(sample(c("no", "yes"), 80, TRUE)), x = stats::rnorm(80), z = stats::rnorm(80))
  real <- logistf::logistf
  testthat::local_mocked_bindings(logistf = function(formula, ...)
    if (identical(all.vars(formula)[-1], jmvcore::toB64("z"))) stop("planted") else real(formula, ...), .package = "logistf")
  a <- make(two, c("x", "z"), usePenalized = TRUE)
  blank(a, "2", "uni", "The univariable Firth model could not be fitted")
  expect_true(all(is.finite(unlist(a$results$fittedTable$asDF[2, c("multi_or", "multi_lower", "multi_upper", "multi_p")]))))
  expect_true(is.finite(a$results$fittedTable$asDF$uni_or[1]))
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: the diagnostic estimates are a table, not a text panel
test_that("oddsratio gives the four diagnostic measures as unrounded numbers with their intervals", {
  audit_skip_unloaded("oddsratio")
  d <- rerun_audit_data()
  d$d <- d$status == "Dead"
  a <- rerun_audit_object("oddsratio", d, outcome = "status", outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
    explanatory = "age", showNomogram = TRUE, diagnosticPredictor = "arm", predictorLevel = "B", predictorNegativeLevel = "A")
  measures <- a$results$diagnosticTable; counts <- a$results$diagnosticContingency
  expect_identical(unlist(measures$rowKeys), c("sensitivity", "specificity", "positive_lr", "negative_lr"))
  rerun_audit_run(a, d)

  n <- c(tp = sum(d$arm == "B" & d$d), fp = sum(d$arm == "B" & !d$d), fn = sum(d$arm == "A" & d$d), tn = sum(d$arm == "A" & !d$d))
  expect_equal(unlist(lapply(c("1", "2"), function(row) lapply(c("outcome_positive", "outcome_negative"), function(col)
    rerun_audit_cell(counts, row, col)))), unname(n))
  expect_true(is.integer(rerun_audit_cell(counts, "1", "outcome_positive")))
  expect_match(counts$getColumn("outcome_positive")$title, "Dead", fixed = TRUE)
  expect_match(counts$getColumn("outcome_negative")$title, "Alive", fixed = TRUE)

  pos <- n[["tp"]] + n[["fn"]]; neg <- n[["fp"]] + n[["tn"]]
  se <- stats::binom.test(n[["tp"]], pos); sp <- stats::binom.test(n[["tn"]], neg)
  ratio <- function(x, y) {
    lr <- (x / pos) / (y / neg)
    lr * exp(c(0, -1, 1) * stats::qnorm(.975) * sqrt(1 / x - 1 / pos + 1 / y - 1 / neg))
  }
  expected <- rbind(c(se$estimate, se$conf.int), c(sp$estimate, sp$conf.int), ratio(n[["tp"]], n[["fp"]]), ratio(n[["fn"]], n[["tn"]]))
  expect_equal(unname(as.matrix(measures$asDF[c("est", "lower", "upper")])), unname(expected), tolerance = 1e-8)
  expect_match(measures$notes$method$note, "Clopper-Pearson")
  expect_no_match(a$results$diagnosticMetrics$content, "Sensitivity: [0-9]")

  # No false positive: the ratio is infinite, so the cell is blank with the reason.
  d$test <- factor(ifelse(d$d & seq_len(nrow(d)) %% 3 > 0, "pos", "neg"))
  rerun_audit_run(a, d, diagnosticPredictor = "test", predictorLevel = "pos", predictorNegativeLevel = "neg")
  expect_equal(rerun_audit_cell(measures, "specificity", "est"), 1)
  cell <- measures$getCell(rowKey = "positive_lr", col = "est")
  expect_identical(cell$value, "")
  expect_match(cell$footnotes, "infinite (no false positives)", fixed = TRUE)
  expect_identical(rerun_audit_cell(measures, "positive_lr", "lower"), "")

  # Nothing to compute: four named rows without numbers, and the reason.
  rerun_audit_run(a, d, predictorLevel = "absent")
  expect_equal(measures$rowCount, 4)
  expect_true(all(is.na(measures$asDF$est)))
  expect_match(measures$notes$pending$note, "positive predictor level 'absent'", fixed = TRUE)
  rerun_audit_run(a, d)
  expect_equal(measures$asDF$est, expected[, 1], tolerance = 1e-8)
  expect_null(measures$notes$pending)
  expect_length(unlist(lapply(unlist(measures$rowKeys), function(k) measures$getCell(rowKey = k, col = "est")$footnotes)), 0)
})

# library-audit 2027-01-01 jsurvival [LOW] DONE: messages are native notices; no Html item carries them
test_that("oddsratio gives its messages as native notices and a later run drops the old ones", {
  audit_skip_unloaded("oddsratio")
  d <- rerun_audit_data()
  d$sep <- factor(ifelse(d$status == "Dead" & d$arm == "B", "hi", "lo"))
  d$arm <- factor(d$arm, labels = c("A<1>", "B&2"))
  a <- rerun_audit_object("oddsratio", d, outcome = "status", outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                          explanatory = c("sep", "age"))
  expect_false(any(c("errors", "strongWarnings", "warnings", "infoMessages") %in% names(a$results$items)))
  banners <- function() stats::setNames(vapply(.native_notices(a), function(n) n$content, ""), .native_notice_types(a))
  rerun_audit_run(a, d)
  many <- banners()
  expect_length(grep("could not be estimated for: sep", many[names(many) == "STRONG_WARNING"], fixed = TRUE), 1L)
  expect_false(any(grepl("<[a-z/]|&[a-z#0-9]+;", many)))

  rerun_audit_run(a, d)
  expect_identical(banners(), many)
  rerun_audit_run(a, d, explanatory = "age")
  expect_no_match(.native_notice_text(a), "could not be estimated")
  expect_lt(length(banners()), length(many))

  # A refused choice keeps the earlier table and its messages, and adds none of its own.
  rerun_audit_run(a, d)
  table <- a$results$fittedTable$asDF
  expect_error(rerun_audit_run(a, d, outcomeNegativeLevel = "Dead"), "different")
  expect_identical(a$results$fittedTable$asDF, table)
  expect_identical(banners(), many)
  rerun_audit_refused(a, "different", d, outcomeNegativeLevel = "Dead")
})

# library-audit 2027-01-01 jsurvival [HIGH] DONE: the main numbers of Time Interval are table cells, unrounded, not lines of text
test_that("the Time Interval summary table equals an independent calculation, with and without a landmark", {
  audit_skip_unloaded("timeinterval")
  days <- c(20, 45, 70, 110, 150, 151, 203, 260, 311, 400, 502, 613, NA, NA)
  d <- data.frame(from = rep("2020-01-01", 14), to = as.character(as.Date("2020-01-01") + days))
  a <- rerun_audit_object("timeinterval", d, dx_date = "from", fu_date = "to", time_format = "ymd", output_unit = "months",
    time_basis = "standardized", use_landmark = TRUE, landmark_time = 3, confidence_level = 90)
  tbl <- a$results$summaryTable
  cell <- function(key, col = if (key %in% c("n", "missing")) "count" else "value") rerun_audit_cell(tbl, key, col)
  expect_identical(unlist(tbl$rowKeys), c("n", "person_time", "mean", "median", "q1", "q3", "sd", "min", "max", "missing"))
  expect_identical(tbl$getColumn("lower")$superTitle, "90% Confidence Interval")
  expect_match(tbl$title, "measured from the 3-month landmark", fixed = TRUE)
  expect_match(cell("person_time", "statistic"), "post-landmark person-time (from 3 months onward), person-months", fixed = TRUE)
  check <- function(x, level, missing) {
    quart <- unname(stats::quantile(x, c(.25, .75)))
    expect_equal(vapply(unlist(tbl$rowKeys), cell, 0, USE.NAMES = FALSE),
      c(length(x), sum(x), mean(x), stats::median(x), quart, stats::sd(x), min(x), max(x), missing))
    expect_equal(c(cell("mean", "lower"), cell("mean", "upper")), as.numeric(stats::t.test(x, conf.level = level)$conf.int))
    expect_identical(c(cell("sd", "lower"), cell("n", "upper")), c("", ""))
  }
  months <- stats::na.omit(days) / 30.4375
  for (i in 1:2) rerun_audit_run(a, d)                       # a rerun adds no row and no second footnote
  check(months[months > 3] - 3, .90, 2)
  expect_length(tbl$getCell(rowKey = "missing", col = "count")$footnotes, 1)
  expect_no_match(a$results$summary$content, "Number of observations|Mean post-landmark time")
  expect_match(a$results$summary$content, "Filters applied")

  plain <- rerun_audit_object("timeinterval", d, dx_date = "from", fu_date = "to", time_format = "ymd", output_unit = "days")
  rerun_audit_run(plain, d)
  tbl <- plain$results$summaryTable
  check(as.numeric(stats::na.omit(days)), .95, 2)
  expect_identical(cell("person_time", "statistic"), "Total person-time, person-days")
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: a statistic that cannot be estimated is a blank cell with its reason
test_that("Time Interval leaves what it cannot estimate blank and says why", {
  audit_skip_unloaded("timeinterval")
  d <- data.frame(from = "2020-01-01", to = as.character(as.Date("2020-01-01") + c(10, 20, 30)))
  a <- rerun_audit_object("timeinterval", d, dx_date = "from", fu_date = "to", time_format = "ymd", output_unit = "days")
  tbl <- a$results$summaryTable
  shown <- function() list(sd = rerun_audit_cell(tbl, "sd", "value"), lower = rerun_audit_cell(tbl, "mean", "lower"),
    upper = rerun_audit_cell(tbl, "mean", "upper"), mean = rerun_audit_cell(tbl, "mean", "value"))
  rerun_audit_run(a, transform(d, to = c(to[1], NA, NA)))
  expect_identical(shown(), list(sd = "", lower = "", upper = "", mean = 10))
  expect_match(tbl$getCell(rowKey = "sd", col = "value")$footnotes, "single observation", fixed = TRUE)
  rerun_audit_run(a, transform(d, to = replace(to, 3, NA)), use_landmark = TRUE, landmark_time = 50)   # longer than every interval
  expect_identical(shown(), list(sd = "", lower = "", upper = "", mean = ""))
  expect_equal(c(rerun_audit_cell(tbl, "n", "count"), rerun_audit_cell(tbl, "missing", "count")), c(0, 1))
  expect_match(tbl$notes[["reason"]]$note, "Landmark analysis excluded every participant", fixed = TRUE)
  expect_match(.native_notice_text(a), tbl$notes[["reason"]]$note, fixed = TRUE)
  rerun_audit_run(a, d)
  expect_equal(shown()[c("sd", "mean")], list(sd = 10, mean = 20))
  expect_length(tbl$notes, 0)
  expect_length(tbl$getCell(rowKey = "sd", col = "value")$footnotes, 0)
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: Time Interval messages are native notices that leave with their cause; a refused run changes nothing
test_that("Time Interval banners are native, never pile up, and survive a refused run", {
  audit_skip_unloaded("timeinterval")
  d <- data.frame(from = "2020-01-01", to = as.character(as.Date("2020-01-01") + 20 * 1:30))
  a <- rerun_audit_object("timeinterval", d, dx_date = "from", fu_date = "to", time_format = "ymd", output_unit = "days",
    include_quality_metrics = TRUE)
  expect_false("messages" %in% names(a$results$items))
  few <- transform(d, to = replace(to, 1:22, NA))
  for (i in 1:2) {
    rerun_audit_run(a, few)
    expect_length(gregexpr("Critically small sample", .native_notice_text(a), fixed = TRUE)[[1]], 1)
    expect_match(.native_notice_text(a), "Critically small sample (n=8)", fixed = TRUE)
  }
  rerun_audit_run(a, d)
  expect_identical(.native_notice_types(a), "INFO")
  expect_no_match(.native_notice_text(a), "Critically small sample")
  before <- .native_notice_text(a)
  rerun_audit_refused(a, "Negative time intervals", transform(d, to = replace(to, 3, "2019-05-05")))
  expect_identical(.native_notice_text(a), before)
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: table columns have names, percentages are proportions, rows stand before the run
test_that("the count tables of the two date analyses declare their columns and hold proportions", {
  audit_skip_unloaded(c("timeinterval", "datetimeconverter"))
  d <- data.frame(from = "2020-01-01", to = as.character(as.Date("2020-01-01") + c(0, 20, 40, NA)),
                  seen = c("2020-03-01 10:20:30", "2020-04-02 11:00:00", "no date", NA))
  counts <- function(a, n) {
    tbl <- a$results$qualityCounts
    expect_identical(names(tbl$columns), c("metric", "count", "percentage"))
    expect_identical(c(tbl$getColumn("count")$type, tbl$getColumn("percentage")$format), c("integer", "pc"))
    rows <- tbl$rowCount
    for (i in 1:2) rerun_audit_run(a, d)
    expect_equal(tbl$rowCount, rows)
    expect_equal(as.numeric(tbl$asDF$count), n)
    expect_equal(as.numeric(tbl$asDF$percentage), n / nrow(d))
  }
  counts(rerun_audit_object("timeinterval", d, dx_date = "from", fu_date = "to", time_format = "ymd",
    include_quality_metrics = TRUE), c(4, 1, 0, 1, 0, 1, 0))
  b <- rerun_audit_object("datetimeconverter", d, datetime_var = "seen", datetime_format = "ymdhms",
    show_quality_metrics = TRUE, extract_year = TRUE, extract_second = TRUE)
  counts(b, c(4, 1, 2, 1))
  expect_identical(names(b$results$conversionRows$asDF), c("row", "original", "converted", "status"))
  parts <- b$results$componentRows
  expect_identical(names(parts$asDF), c("row", "year", "second"))
  expect_equal(c(parts$asDF$year[1:2], parts$asDF$second[1:2]), c(2020, 2020, 30, 0))
  expect_identical(rerun_audit_cell(parts, "3", "year"), "")
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: DateTime Converter messages are native plain-text notices; a refused run keeps the earlier rows
test_that("DateTime Converter banners leave with their cause and a refused column changes nothing", {
  audit_skip_unloaded("datetimeconverter")
  d <- data.frame(seen = c("2020-01-01", "<b>no</b> & date", "2020-03-01", "2020-03-02"))
  a <- rerun_audit_object("datetimeconverter", d, datetime_var = "seen", datetime_format = "ymd", show_quality_metrics = TRUE)
  expect_false("notices" %in% names(a$results$items))
  for (i in 1:2) rerun_audit_run(a, d)
  faulty <- .native_notice_table(a)$title
  expect_gt(length(faulty), 1)
  expect_no_match(.native_notice_text(a), "&lt;|&amp;|<b>|\u2022")
  clean <- transform(d, seen = replace(seen, 2, "2020-02-01"))
  rerun_audit_run(a, clean)
  expect_identical(.native_notice_table(a)$title, "Conversion Completed")
  expect_equal(a$results$conversionRows$rowCount, 4)
  rerun_audit_refused(a, "are missing", transform(d, seen = NA_character_))
  expect_identical(.native_notice_table(a)$title, "Conversion Completed")
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: single-arm messages are native notices that never pile up and leave with their cause
test_that("single-arm messages are native banners, and a rerun or a refusal leaves the right ones", {
  audit_skip_unloaded("singlearm")
  d <- rerun_audit_data()
  a <- rerun_audit_object("singlearm", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead")
  expect_length(intersect(c("errors", "warnings", "info", "notices"), names(a$results$items)), 0)
  gap <- transform(d, time = replace(time, 1:3, NA))
  for (i in 1:2) {
    rerun_audit_run(a, gap)
    said <- .native_notice_text(a)
    expect_length(gregexpr("contains 3 missing value(s)", said, fixed = TRUE)[[1]], 1)
    expect_match(said, "contains 3 missing value(s)", fixed = TRUE)
    expect_match(said, "Analysis completed")
  }
  rerun_audit_run(a, d)
  expect_no_match(.native_notice_text(a), "missing value")
  before <- list(rerun_audit_seen(a), .native_notice_text(a))
  expect_error(rerun_audit_run(a, transform(d, time = replace(time, 3, -1))), "1 time value\\(s\\) are negative")
  expect_identical(list(rerun_audit_seen(a), .native_notice_text(a)), before)
  rerun_audit_run(a, d, outcome = NULL)
  expect_identical(.native_notice_text(a), "")
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: the severity of a single-arm message is the type of its banner
test_that("a single-arm run without events is a strong warning in plain text", {
  audit_skip_unloaded("singlearm")
  d <- rerun_audit_data()
  d$status <- factor(rep("<b>Alive & well</b>", nrow(d)), levels = c("<b>Alive & well</b>", "<LOD>"))
  a <- rerun_audit_object("singlearm", d, elapsedtime = "time", outcome = "status", outcomeLevel = "<LOD>")
  rerun_audit_run(a, d)
  said <- Filter(function(n) grepl("No events of interest were observed among", n$content), .native_notices(a))
  expect_length(said, 1)
  expect_true("STRONG_WARNING" %in% .native_notice_types(a))
  expect_no_match(said[[1]]$content, "&lt;|&amp;|<b>")
  expect_match(said[[1]]$content, "LOD>", fixed = TRUE)
})

# library-audit 2027-01-01 jsurvival [HIGH] DONE: a data-quality row holds a number in the column of its kind, not formatted text
test_that("single-arm data quality gives counts, proportions and times as numbers", {
  audit_skip_unloaded("singlearm")
  d <- rerun_audit_data()
  d$time[1:20] <- NA
  a <- rerun_audit_object("singlearm", d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
    advancedDiagnostics = TRUE, timetypeoutput = "years")
  tbl <- a$results$dataQualityTable
  expect_identical(tbl$getColumn("time")$title, "Time (years)")
  expect_identical(rerun_audit_cell(tbl, "n_total", "count"), "")
  for (i in 1:2) {
    rerun_audit_run(a, d)
    ok <- d[!is.na(d$time), ]
    cell <- function(key, col) rerun_audit_cell(tbl, key, col)
    expect_equal(cell("n_total", "count"), nrow(ok))
    expect_equal(cell("n_events", "count"), sum(ok$status == "Dead"))
    expect_equal(cell("event_rate", "percentage"), mean(ok$status == "Dead"))
    expect_equal(cell("time_complete", "percentage"), 0.9)
    expect_equal(c(cell("followup_min", "time"), cell("followup_max", "time")), range(ok$time))
    reverse <- survival::survfit(survival::Surv(time, status != "Dead") ~ 1, data = ok)
    expect_equal(cell("median_followup", "time"), unname(summary(reverse)$table[["median"]]))
    expect_identical(c(cell("n_total", "percentage"), cell("n_total", "time"), cell("event_rate", "count")), c("", "", ""))
    expect_match(tbl$notes$memory$note, "^Memory used by the analyzed data: .+\\.$")
  }
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE: outcome-organizer messages are native notices, and its caution texts are not hidden in a panel
test_that("outcome-organizer messages are native banners that leave with their cause", {
  audit_skip_unloaded("outcomeorganizer")
  set.seed(4)
  d <- data.frame(cause = factor(sample(c("AWOD", "DOD", "DOOC", "AWD"), 80, TRUE)), rec = factor(rep(c("No", "Yes"), 40)))
  a <- rerun_audit_object("outcomeorganizer", d, outcome = "cause", multievent = TRUE, analysistype = "dfs",
    dod = "DOD", dooc = "DOOC", awd = "AWD", awod = "AWOD")
  expect_length(intersect(c("errors", "strongWarnings", "warnings", "infoMessages"), names(a$results$items)), 0)
  for (i in 1:2) {
    rerun_audit_run(a, d)
    expect_length(gregexpr("it is placed at whatever time", .native_notice_text(a), fixed = TRUE)[[1]], 1)
    expect_match(.native_notice_text(a), "it is placed at whatever time")
    expect_no_match(a$results$eventRecodeInfo$content, "it is placed at whatever time")
  }
  expect_true(any(c("WARNING", "STRONG_WARNING") %in% .native_notice_types(a)))
  before <- list(rerun_audit_seen(a), .native_notice_text(a))
  expect_error(rerun_audit_run(a, d[0, , drop = FALSE]))
  expect_identical(list(rerun_audit_seen(a), .native_notice_text(a)), before)
  rerun_audit_run(a, d, analysistype = "os")
  expect_no_match(.native_notice_text(a), "it is placed at whatever time")
})

# library-audit 2027-01-01 jsurvival [HIGH] DONE: multistate counts are rows of the recode table, not lines of text
test_that("the multistate recode counts are table rows laid out before the run", {
  audit_skip_unloaded("outcomeorganizer")
  set.seed(4)
  d <- data.frame(cause = factor(sample(c("AWOD", "DOD", "DOOC", "AWD"), 80, TRUE)))
  a <- rerun_audit_object("outcomeorganizer", d, outcome = "cause", multievent = TRUE, analysistype = "multistate",
    dod = "DOD", dooc = "DOOC", awd = "AWD", awod = "AWOD")
  tbl <- a$results$eventRecodeTable
  expect_identical(unlist(tbl$rowKeys), as.character(0:3))
  expect_identical(rerun_audit_cell(tbl, "0", "n"), "")
  for (i in 1:2) rerun_audit_run(a, d)
  states <- c("0" = "AWOD", "1" = "AWD", "2" = "DOD", "3" = "DOOC")
  for (key in names(states)) {
    expect_equal(as.numeric(rerun_audit_cell(tbl, key, "n")), sum(d$cause == states[[key]]), info = key)
    expect_match(rerun_audit_cell(tbl, key, "levels"), states[[key]], fixed = TRUE, info = key)
  }
  expect_identical(unlist(tbl$rowKeys), as.character(0:3))
  expect_no_match(a$results$eventRecodeInfo$content, "AWOD")
})
