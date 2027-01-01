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
                     c("n_total", "n_events", "event_rate", "followup_range", "median_followup", "memory",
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
    hr <- a$results$ageAdjustedCoxTable$asDF$hr_age_adjusted[1]
    testthat::expect_equal(as.numeric(sub(" .*", "", hr)),
      unname(exp(stats::coef(ref$fit)["groupB"])), tolerance = .0051, info = mode)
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
    testthat::expect_equal(p$data$term,names(cf),info=style)
    testthat::expect_equal(p$data$estimate,unname(exp(cf)),tolerance=1e-10,info=style)
    testthat::expect_equal(p$data$lower,unname(exp(cf-z*se)),tolerance=1e-10,info=style)
    testthat::expect_equal(p$data$upper,unname(exp(cf+z*se)),tolerance=1e-10,info=style)
    testthat::expect_match(p$data$label[match('armTreated',p$data$term)],'age = 0',fixed=TRUE)
    testthat::expect_match(p$data$label[match('age',p$data$term)],'arm = Control',fixed=TRUE)
    testthat::expect_match(p$data$label[match('armTreated:age',p$data$term)],'ratio of hazard ratios',fixed=TRUE)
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
# What a reader sees of a result: visibility, cells, notes, text and plot state.
survival_audit_seen <- function(a) lapply(a$results$items, function(x) {
  if (inherits(x, "Table")) list(x$visible, x$rowKeys, if (length(x$notes)) lapply(x$notes, function(n) n$note),
    lapply(x$columns, function(k) lapply(k$cells, function(z) list(z$value, z$footnotes))))
  else if (inherits(x, "Image")) list(x$visible, x$state)
  else if (inherits(x, "Html") || inherits(x, "Preformatted")) list(x$visible, x$content)
})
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
  expect_match(a$results$warnings$content, "3 with missing time", fixed = TRUE)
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
rerun_audit_seen <- function(a) lapply(stats::setNames(a$results$items, vapply(a$results$items, function(x) x$name, "")), function(x) {
  if (inherits(x, "Table")) list(x$visible, x$rowKeys, if (length(x$notes)) lapply(x$notes, function(n) n$note),
    lapply(x$columns, function(k) lapply(k$cells, function(z) list(z$value, z$footnotes))))
  else if (inherits(x, "Image")) list(x$visible, x$state)
  else if (inherits(x, "Html") || inherits(x, "Preformatted")) list(x$visible, x$content)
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
  counts <- function() c(rerun_audit_cell(tbl, "1", "column2"), rerun_audit_cell(tbl, "2", "column3"))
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
test_that("a sparse 2x2 table is reported in the odds-ratio Warnings panel only", {
  audit_skip_unloaded("oddsratio")
  d <- rerun_audit_data()
  d$test <- factor(ifelse(d$status == "Dead", "pos", "neg"))
  a <- rerun_audit_object("oddsratio", d, outcome = "status", outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
    explanatory = "age", showNomogram = TRUE, diagnosticPredictor = "test", predictorLevel = "pos", predictorNegativeLevel = "neg")
  for (i in 1:2) {
    rerun_audit_run(a, d)
    expect_length(gregexpr("Zero cells detected", a$results$warnings$content)[[1]], 1)
    expect_match(a$results$warnings$content, "Zero cells detected")
    expect_true(a$results$warnings$visible)
    expect_no_match(a$results$diagnosticMetrics$content, "Zero cells detected")
    expect_match(a$results$diagnosticMetrics$content, "Sensitivity: 100.0%", fixed = TRUE)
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
  expect_true(r$plot$visible); expect_false(is.null(r$plot$state)); expect_true(r$info$visible)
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
    expect_identical(rerun_audit_declared(a, "outcomeorganizer", "eventRecodeTable"), type == "compete")
    expect_identical(a$results$eventRecodeTable$visible, type == "compete")
    rerun_audit_run(a, d)
    expect_identical(a$results$eventRecodeTable$visible, type == "compete")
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
                  c("ageAdjustedCoxTable", "group:None", "hr_unadjusted"), c("ageTimeScaleTable", "group:None", "hr"),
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
  expect_match(cell(a, "ageAdjustedCoxTable", "group:B", "hr_unadjusted")$footnotes, "reference after exclusions", fixed = TRUE)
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
  expect_no_match(a$results$infoMessages$content, "Cox regression\\b[^.]*\\. Results are displayed")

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
  expect_identical(rows_audit_cell(a, "adjustedCoxTable", "armB", "Variable")$value, "arm: B (vs A)")
  rerun_audit_run(a, d)
  expect_identical(rows_audit_keys(a, tables), laid_out)

  # The values belong to the row they are in.
  fit <- survival::coxph(survival::Surv(time, status == "Dead") ~ sex + arm + age, data = droplevels(d))
  expect_match(rows_audit_cell(a, "adjustedCoxTable", "armC", "HR")$value, sprintf("%.2f (", exp(stats::coef(fit)[["armC"]])), fixed = TRUE)
  expect_match(rows_audit_cell(a, "fittedTable", "6", "column5")$value, sprintf("%.2f (", exp(stats::coef(fit)[["armC"]])), fixed = TRUE)
  expect_equal(rows_audit_cell(a, "adjustedMedianTable", "C", "records")$value, sum(d$arm == "C"))
  expect_equal(rows_audit_cell(a, "modelContributionTable", "arm", "aic")$value,
               stats::AIC(survival::coxph(survival::Surv(time, status == "Dead") ~ sex + age, data = d)))
  expect_equal(rows_audit_cell(a, "survMetricsTable", "c", "value")$value, unname(summary(fit)$concordance[1]))

  # A level nobody has, and a time nobody was followed to: blank cells, never NA, with the reason.
  rows_audit_blank(a, "fittedTable", "5", "column3", "No patients remain")
  rows_audit_blank(a, "adjustedCoxTable", "armNone", "HR", "No patients remain")
  rows_audit_blank(a, "adjustedMedianTable", "None", "records", "No patients remain")
  rows_audit_blank(a, "adjustedSurvTable", "None|6", "surv", "No patients remain")
  rows_audit_blank(a, "adjustedSurvTable", "B|900", "surv", "Beyond the observed follow-up")
  rows_audit_blank(a, "survMetricsTable", "auc|900", "value", "Beyond the observed follow-up")

  # The first level emptied: the next one is the reference, and nothing is left of the first run.
  no_a <- transform(d, arm = replace(arm, arm == "A", NA))
  rerun_audit_run(a, no_a)
  expect_equal(lengths(rows_audit_keys(a, tables)), lengths(laid_out))
  expect_identical(rows_audit_cell(a, "adjustedCoxTable", "armA", "Variable")$value, "arm: A (vs B)")
  rows_audit_blank(a, "adjustedCoxTable", "armA", "HR", "No patients remain")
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
  expect_identical(x$results$adjustedCoxTable$rowKeys, as.list(names(stats::coef(fit))))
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
  rows_audit_blank(a, "interactionTest", "sexM:armNone", "hr", "No patients remain")
  rows_audit_blank(a, "subgroupHR", "sex|arm|None|M", "hr", "No patients remain")
  fit <- survival::coxph(survival::Surv(time, status == "Dead") ~ sex * arm + age, data = droplevels(d))
  expect_equal(rows_audit_cell(a, "interactionTest", "sexM:armC", "hr")$value, exp(stats::coef(fit)[["sexM:armC"]]))
  expect_equal(rows_audit_cell(a, "subgroupHR", "sex|arm|A|M", "hr")$value, exp(stats::coef(fit)[["sexM"]]))

  cr <- transform(d, status = factor(ifelse(status == "Alive", "Censored", ifelse(seq_len(n) %% 4 == 0, "Competing", "Event")),
                                     levels = c("Censored", "Event", "Competing")))
  b <- make(cr[0, ], outcomeLevel = "Event", compare_models = TRUE)
  tables <- c("fittedTable", "eventRecodeTable", "modelContributionTable")
  laid_out <- rows_audit_keys(b, tables)
  expect_equal(lengths(laid_out), c(fittedTable = 5, eventRecodeTable = 4, modelContributionTable = 0))
  rerun_audit_run(b, cr)
  expect_identical(rows_audit_keys(b, tables), laid_out)
  rows_audit_blank(b, "fittedTable", "3", "column2", "No patients remain")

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
