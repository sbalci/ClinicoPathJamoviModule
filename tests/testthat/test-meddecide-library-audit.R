audit_source_root <- function() {
  root <- normalizePath(
    file.path(testthat::test_path(), "..", ".."),
    mustWork = FALSE
  )
  testthat::skip_if_not(
    file.exists(file.path(root, "DESCRIPTION")),
    "package source tree not available in the installed test context"
  )
  root
}

# The analyses this audit covers. The umbrella keeps all of them; a parked one (T/P/D menuGroup) is
# deleted from the generated module, and a maintainer's checkout can be mid-removal. So each test
# audits the ones present and ends with a skip that names the rest: an absent file only says "cannot
# open the connection", and gating a whole test on one analysis hides the others.
audit_analyses <- c(
  "agreement", "cotest", "decision", "decisioncalculator", "decisioncombine",
  "decisioncompare", "decisioncurve", "enhancedROC", "kappaSizeCI", "kappaSizeFixedN",
  "kappaSizePower", "lassologistic", "nogoldstandard", "psychopdaROC", "sequentialtests"
)

# Which of `names` lack a file here; `files` are sprintf() templates relative to `root`. Matched
# against list.files(), not file.exists(): macOS disks ignore case, so file.exists() finds
# "R/psychopdaroc.b.R" there and Linux CI does not.
audit_absent <- function(root, names, files = "R/%s.b.R") {
  on_disk <- function(path) basename(path) %in% list.files(file.path(root, dirname(path)))
  Filter(function(name) !all(vapply(sprintf(files, name), on_disk, logical(1))), names)
}

# Runtime tests: which of `analyses` have their class loaded (the namespace under R CMD check,
# load_all() in development).
audit_loaded <- function(analyses) Filter(function(a) exists(paste0(a, "Class")), analyses)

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

test_that("meddecide release metadata is synchronized", {
  root <- audit_source_root()
  desc <- read.dcf(file.path(root, "DESCRIPTION"))
  description_version <- unname(desc[1, "Version"])

  module_lines <- readLines(file.path(root, "jamovi", "0000.yaml"), warn = FALSE)
  module_version <- unname(trimws(sub(
    "^version:[[:space:]]*",
    "",
    grep("^version:", module_lines, value = TRUE)[1]
  )))

  expect_gte(package_version(description_version), package_version("1.0.0"))
  expect_identical(module_version, description_version)

  if (identical(desc[1, "Package"], "meddecide")) {
    citation_lines <- readLines(file.path(root, "CITATION.cff"), warn = FALSE)
    citation_version <- gsub(
      '["\' ]',
      "",
      trimws(sub(
        "^version:[[:space:]]*",
        "",
        grep("^version:", citation_lines, value = TRUE)[1]
      ))
    )
    expect_identical(citation_version, description_version)
  }
})

test_that("free-text sequential test names are compared literally", {
  root <- audit_source_root()
  audit_skip_absent(audit_absent(root, "sequentialtests"), root)
  source_lines <- readLines(
    file.path(root, "R", "sequentialtests.b.R"),
    warn = FALSE
  )
  # The comparison now runs through a small similar_name() helper (both directions, 2026-10-08), so
  # check every agrepl() call in code rather than one exact assignment line.
  code <- source_lines[!grepl("^\\s*#", source_lines)]
  call_lines <- grep("agrepl(", code, value = TRUE, fixed = TRUE)

  expect_gte(length(call_lines), 1L)
  for (line in call_lines) expect_match(line, "fixed = TRUE", fixed = TRUE)
})

test_that("AUC summary invalidation matches its fixed DeLong calculation", {
  root <- audit_source_root()
  audit_skip_absent(audit_absent(root, "psychopdaROC", "jamovi/%s.r.yaml"), root)
  result_lines <- readLines(
    file.path(root, "jamovi", "psychopdaROC.r.yaml"),
    warn = FALSE
  )
  start <- grep("^    - name: aucSummaryTable$", result_lines)
  next_item <- grep("^    - name:", result_lines)
  end <- next_item[next_item > start][1] - 1L
  block <- result_lines[start:end]
  clear_with <- sub(
    "^[[:space:]]*-[[:space:]]*",
    "",
    grep("^          - ", block, value = TRUE)
  )

  # Every entry changes the AUC summary: patientID/analysisUnit aggregate rows to patients,
  # negativeClass decides which rows are negatives, aucInference picks the interval (psychopdaROC
  # refactor 2026-10-10). Bootstrap and display options must stay out.
  expect_identical(
    clear_with,
    c("dependentVars", "patientID", "analysisUnit", "classVar", "positiveClass",
      "negativeClass", "subGroup", "direction", "aucInference")
  )
})

test_that("audit-sensitive output strings remain export-safe", {
  root <- audit_source_root()
  absent <- audit_absent(root, c("agreement", "psychopdaROC", "nogoldstandard"))
  output_files <- file.path(
    root,
    "R",
    sprintf("%s.b.R", setdiff(c("agreement", "psychopdaROC"), absent))
  )
  output_text <- paste(
    unlist(lapply(output_files, readLines, warn = FALSE)),
    collapse = "\n"
  )
  unsafe_entities <- paste0(
    "&(",
    paste(
      c(
        "plusmn", "times", "ge", "le", "minus", "alpha", "rarr",
        "check", "cross", "nbsp", "ldquo", "rdquo"
      ),
      collapse = "|"
    ),
    ");"
  )

  expect_false(grepl(unsafe_entities, output_text, perl = TRUE))

  if (!"nogoldstandard" %in% absent) {
    no_gold_text <- paste(
      readLines(file.path(root, "R", "nogoldstandard.b.R"), warn = FALSE),
      collapse = "\n"
    )
    # Audit 2026-07-13 [LOW]: a translatable fragment glued to e$message,
    # message(.("Error in plot: "), e$message). Test the pattern, not one string: the
    # "Error in plot" base-graphics renderer was dead (reachable only without ggplot2,
    # an Import) and was deleted on 2026-10-05, which broke the old exact-string match.
    expect_false(grepl('\\.\\("[^"\n]*[:;,] "\\)', no_gold_text))
    expect_match(
      no_gold_text,
      '.fmt(.("Error in ggplot: {msg}")',
      fixed = TRUE
    )
  }
  audit_skip_absent(absent, root)
})

test_that("agreement has no declared-but-unpopulated audit headings", {
  root <- audit_source_root()
  audit_skip_absent(audit_absent(root, "agreement", "jamovi/%s.r.yaml"), root)
  results_text <- paste(
    readLines(file.path(root, "jamovi", "agreement.r.yaml"), warn = FALSE),
    collapse = "\n"
  )

  expect_false(grepl("name: allPairsKappaHeading", results_text, fixed = TRUE))
  expect_false(grepl("name: itemModalAgreementHeading", results_text, fixed = TRUE))
})

test_that("meddecide updater manifest includes all translation catalogs", {
  root <- audit_source_root()
  config_path <- file.path(root, "_updateModules_config.yaml")
  if (!file.exists(config_path)) {
    config_path <- file.path(root, "..", "ClinicoPathJamoviModule", "_updateModules_config.yaml")
  }
  testthat::skip_if_not(
    file.exists(config_path),
    "updater config not available"
  )
  config <- yaml::read_yaml(config_path)

  expect_setequal(
    unlist(config$modules$meddecide$i18n_files, use.names = FALSE),
    c("catalog.pot", "en.po", "tr.po")
  )
  # The `modes: copy_i18n_files` gate was removed once the copy became unconditional
  # in _updateModules_plan.R, so asserting the flag tested a key that no longer exists
  # (isTRUE(NULL) is FALSE). Assert the actual guarantee: the plan copies i18n_files
  # for every module, with no mode to switch it off.
  expect_null(config$modes$copy_i18n_files)
  # config_path is already resolved to the umbrella, which is the only tree that
  # holds the updater sources -- the generated module has neither file.
  plan_src <- readLines(file.path(dirname(config_path), "_updateModules_plan.R"), warn = FALSE)
  expect_true(any(grepl("for (f in unlist(m$i18n_files))", plan_src, fixed = TRUE)))
})

test_that("meddecide Boolean controls use state labels rather than action labels", {
  root <- audit_source_root()
  absent <- audit_absent(root, audit_analyses, c("jamovi/%s.a.yaml", "jamovi/%s.u.yaml"))
  action_label <- paste0(
    "^(Show|Enable|Include|Export|Generate|Calculate|Highlight|Detect|Use|",
    "Apply|Add|Create|Perform)\\b"
  )

  option_violations <- character(0)
  ui_violations <- character(0)
  inspect_ui <- function(node, analysis) {
    if (!is.list(node))
      return(invisible(NULL))
    if (
      identical(node$type, "CheckBox") &&
      !is.null(node$label) &&
      grepl(action_label, node$label)
    ) {
      ui_violations <<- c(
        ui_violations,
        paste(analysis, node$name, node$label, sep = ": ")
      )
    }
    invisible(lapply(node, inspect_ui, analysis = analysis))
  }

  for (analysis in setdiff(audit_analyses, absent)) {
    options <- yaml::read_yaml(
      file.path(root, "jamovi", paste0(analysis, ".a.yaml"))
    )$options
    for (option in options) {
      if (
        identical(option$type, "Bool") &&
        grepl(action_label, option$title)
      ) {
        option_violations <- c(
          option_violations,
          paste(analysis, option$name, option$title, sep = ": ")
        )
      }
    }

    ui <- yaml::read_yaml(
      file.path(root, "jamovi", paste0(analysis, ".u.yaml"))
    )
    inspect_ui(ui, analysis)
  }

  expect_identical(option_violations, character(0))
  expect_identical(ui_violations, character(0))
  audit_skip_absent(absent, root)
})

test_that("IDI and NRI consolidate unstable calibration warnings", {
  # raw_to_prob() and the bootstrap helpers live in R/psychopdaROC-nri-idi.R and ship with it
  audit_skip_unloaded("psychopdaROC")
  actual <- rep(c(0, 1), each = 20)
  reference <- c(seq(-20, -1), seq(1, 20))
  candidate <- reference + seq_along(reference) / 100

  raw <- expect_silent(raw_to_prob(reference, actual, warn = FALSE))
  expect_gt(length(attr(raw, "fit_warnings")), 0L)

  idi_warnings <- character(0)
  set.seed(1708)
  idi <- withCallingHandlers(
    bootstrapIDI(candidate, reference, actual, n_boot = 30),
    warning = function(w) {
      idi_warnings <<- c(idi_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_lte(length(idi_warnings), 2L)
  expect_true(any(grepl("Logistic calibration", idi_warnings, fixed = TRUE)))
  expect_true(isTRUE(idi$fit_warning))
  expect_equal(idi$fit_warning_boots, 30L)

  nri_warnings <- character(0)
  set.seed(1708)
  nri <- withCallingHandlers(
    bootstrapNRI(candidate, reference, actual, n_boot = 30),
    warning = function(w) {
      nri_warnings <<- c(nri_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(nri_warnings, 1L)
  expect_match(nri_warnings, "Logistic calibration", fixed = TRUE)
  expect_true(isTRUE(nri$fit_warning))
  expect_equal(nri$fit_warning_boots, 30L)
})

test_that("meddecide sources do not request whole dependency namespaces", {
  root <- audit_source_root()
  sources <- c(
    "decision.b.R",
    "decisioncombine.b.R",
    "enhancedROC.b.R",
    "psychopdaROC.b.R",
    "utils-nomogrammer.R"
  )
  absent <- audit_absent(root, sources, "R/%s")
  source_files <- file.path(root, "R", setdiff(sources, absent))
  source_text <- paste(
    unlist(lapply(source_files, readLines, warn = FALSE)),
    collapse = "\n"
  )

  expect_false(grepl(
    "(?m)^#' @import (boot|cutpointr|dplyr|ggplot2|magrittr|pROC|scales)[[:space:]]*$",
    source_text,
    perl = TRUE
  ))
  audit_skip_absent(absent, root)
})

test_that("redundant utility definitions do not override canonical helpers", {
  root <- audit_source_root()
  desc <- read.dcf(file.path(root, "DESCRIPTION"))
  absent <- audit_absent(root, "nogoldstandard")
  if (length(absent) == 0) {
    no_gold_text <- readLines(
      file.path(root, "R", "nogoldstandard.b.R"),
      warn = FALSE
    )

    expect_false(any(grepl("^.escapeVariableNames <-", no_gold_text)))
  }

  if (identical(desc[1, "Package"], "meddecide")) {
    redundant_files <- file.path(
      root,
      "R",
      c("basic_metrics.R", "diagnostic_metrics.R", "stats_utils.R")
    )
    expect_false(any(file.exists(redundant_files)))
  }
  audit_skip_absent(absent, root)
})

test_that("fixed decision tables are populated without changing row structure", {
  wanted <- c("decision", "decisioncombine")
  loaded <- audit_loaded(wanted)
  data <- data.frame(
    gold = factor(c("pos", "pos", "neg", "neg", "pos", "neg")),
    test1 = factor(c("pos", "neg", "pos", "neg", "pos", "neg")),
    test2 = factor(c("pos", "pos", "neg", "neg", "neg", "neg"))
  )

  if ("decision" %in% loaded) {
    decision_result <- decision(
      data = data,
      gold = "gold",
      goldPositive = "pos",
      newtest = "test1",
      testPositive = "pos",
      goldNegative = "neg",
      testNegative = "neg",
      showMisclassified = TRUE
    )
    summary <- decision_result$confusionMatrixSummary$asDF
    expect_identical(
      as.character(summary$classification),
      c("True Positive", "False Positive", "False Negative", "True Negative")
    )
    expect_equal(summary$count, c(2, 1, 1, 2))
  }

  if ("decisioncombine" %in% loaded) {
    combined_result <- decisioncombine(
      data = data,
      gold = "gold",
      goldPositive = "pos",
      test1 = "test1",
      test1Positive = "pos",
      test2 = "test2",
      test2Positive = "pos",
      test3 = NULL,
      test3Positive = NULL,
      showIndividual = TRUE
    )
    contingency <- combined_result$individualTest1$test1Contingency$asDF
    statistics <- combined_result$individualTest1$test1Stats$asDF

    expect_identical(
      as.character(contingency$testResult),
      c("Test Positive", "Test Negative", "Total")
    )
    expect_identical(
      as.character(statistics$statistic),
      c("Sensitivity", "Specificity", "PPV", "NPV")
    )

    pattern_result <- decisioncombine(
      data = data,
      gold = "gold",
      goldPositive = "pos",
      test1 = "test1",
      test1Positive = "pos",
      test2 = "test2",
      test2Positive = "pos",
      test3 = NULL,
      test3Positive = NULL
    )
    # isFilled() alone is what masked the original defect: the backend stored the values, so
    # this passed, while jmvcore's Output$enabled resolved through options$get("addedPattern")
    # -- an option that did not exist -- and jamovi never wrote the column. `enabled` is
    # driven by the Output control in the GUI and cannot be set through the R wrapper (a
    # `type: Output` option is not a wrapper argument), so the schema half of that check
    # lives in test-decisioncombine-release-review.R instead.
    expect_true(pattern_result$addedPattern$isFilled())
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-09-16 meddecide [HIGH] DONE: renderers draw from image$state; export and .omv reopen
#   rebuild the analysis without .run(), so private$ fields filled there are NULL (guide section 15).
# Since the 2026-10-10 refactor psychopdaROC refuses this meta-analysis outright: markers measured on
# the same cohort are not independent studies, so there is no pooled AUC and no forest plot to redraw.
# The test now pins the refusal (and that nothing is drawn or shown in its place).
test_that("psychopdaROC refuses a meta-analysis of markers from one cohort and draws no forest plot", {
  audit_skip_unloaded("psychopdaROC")
  skip_if_not_installed("pROC")
  set.seed(20260916)
  n <- 160
  cls <- factor(rep(c("Disease", "Healthy"), each = n / 2))
  d <- data.frame(
    marker1 = rnorm(n, ifelse(cls == "Disease", 1.2, 0)),
    marker2 = rnorm(n, ifelse(cls == "Disease", 0.9, 0)),
    marker3 = rnorm(n, ifelse(cls == "Disease", 0.6, 0)),
    status = cls
  )
  ran <- suppressWarnings(psychopdaROC(
    data = d, dependentVars = c("marker1", "marker2", "marker3"), classVar = "status",
    positiveClass = "Disease", negativeClass = "Healthy", refVar = NULL, metaAnalysis = TRUE, forestPlot = TRUE,
    overrideMetaAnalysisWarning = TRUE
  ))
  expect_length(ran$metaAnalysisForestPlot$itemKeys, 0L)
  expect_false(ran$metaAnalysisForestPlot$visible)
  expect_false(ran$metaAnalysisTable$visible)
  expect_true(all(is.na(ran$metaAnalysisTable$asDF$pooled_auc)))
  expect_true(.native_notice_has(ran, "STRONG_WARNING",
                                 "markers from the same cohort are not independent studies"))
  expect_null(ran$analysis$results$items[["metaAnalysisWarning"]])
})

# library-audit 2026-09-16 meddecide [MEDIUM] DONE: ROC overlays (smoothed curve, confidence bands,
#   quantile CIs) are drawn from image$state, so an export shows what the live plot shows
test_that("psychopdaROC overlays survive a redraw without .run()", {
  audit_skip_unloaded("psychopdaROC")
  skip_if_not_installed("pROC")
  set.seed(20260917)
  n <- 160
  cls <- factor(rep(c("Disease", "Healthy"), each = n / 2))
  d <- data.frame(
    marker1 = rnorm(n, ifelse(cls == "Disease", 1.2, 0)),
    marker2 = rnorm(n, ifelse(cls == "Disease", 0.7, 0)),
    status = cls
  )
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  ran <- quiet(psychopdaROC(
    data = d, dependentVars = c("marker1", "marker2"), classVar = "status",
    positiveClass = "Disease", negativeClass = "Healthy", refVar = NULL, plotROC = TRUE, combinePlots = FALSE,
    showConfidenceBands = TRUE, quantileCIs = TRUE, rocSmoothingMethod = "binormal",
    run = TRUE   # smoothing is an intensive option: it waits for the Run action (refactor 2026-10-10)
  ))
  analysis <- ran$.__enclos_env__$private$.parent

  # Count the ggplot layers the renderer hands to print(): the overlays are extra layers.
  layers <- NULL
  suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                         tracer = bquote(assign("n", length(plot$layers), envir = .(environment())))))
  on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
  draw <- function(obj, image) {
    n <<- NA_integer_
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    quiet(obj$.createImage(image$.__enclos_env__$private$.renderFun, image))
    n
  }
  n <- NA_integer_
  live_image <- analysis$results$plotROC$get(key = "marker1")
  live <- draw(analysis, live_image)

  fresh <- psychopdaROCClass$new(options = analysis$options, data = NULL)
  fresh$.setReadDatasetHeaderSource(function(vars) d[0, intersect(unlist(vars), names(d)), drop = FALSE])
  quiet(fresh$init())
  plots <- fresh$results$plotROC
  image <- if ("marker1" %in% plots$itemKeys) plots$get(key = "marker1") else plots$addItem(key = "marker1")
  image$setState(live_image$state)
  exported <- draw(fresh, image)

  expect_true(is.finite(live) && live > 1)
  expect_identical(exported, live)

  # "Distribution fitting" is pROC's MASS::fitdistr smoother, which fails silently (try) when MASS is
  # missing; meddecide imports MASS for it (R CMD check 2026-10-17).
  fitted <- analysis$.__enclos_env__$private$.createSmoothedROC(d$marker1, d$status, "Disease", "fitdistr")
  expect_true(is.finite(as.numeric(fitted$auc)))
})

# library-audit 2026-09-16 meddecide [LOW] DONE: requiresData: true only where the renderer, or a
#   private$ helper it calls, reads self$data (guide section 15)
test_that("meddecide images declare requiresData exactly when their renderer reads self$data", {
  root <- audit_source_root()
  # jmvcore nulls the data once .run() returns and re-reads it for a redraw or export only for an
  # Image that asks. Missing flag: the plot errors on resize/.omv reopen/export. Surplus flag: the
  # whole dataset is re-read before every redraw and export for a plot drawn from image$state.
  absent <- audit_absent(root, audit_analyses, c("R/%s.b.R", "jamovi/%s.r.yaml"))
  images <- 0
  mismatches <- character()
  for (name in setdiff(audit_analyses, absent)) {
    src <- sub("#.*$", "", readLines(file.path(root, "R", paste0(name, ".b.R")), warn = FALSE))
    heads <- grep("^\\s*\\.[A-Za-z_][A-Za-z0-9_.]*\\s*=\\s*function\\s*\\(", src)
    ends <- c(heads[-1] - 1, length(src))
    body <- stats::setNames(
      lapply(seq_along(heads), function(i) paste(src[heads[i]:ends[i]], collapse = "\n")),
      sub("^\\s*(\\.[A-Za-z_][A-Za-z0-9_.]*).*$", "\\1", src[heads])
    )
    walk <- function(x, label = NULL) {
      if (!is.list(x)) return(invisible())
      if (!is.null(x[["name"]])) label <- x[["name"]]
      if (identical(x[["type"]], "Image") && !is.null(x[["renderFun"]])) {
        images <<- images + 1
        todo <- x[["renderFun"]]
        seen <- character()
        reads <- FALSE
        while (length(todo) && !reads) {
          f <- todo[1]
          todo <- todo[-1]
          if (f %in% seen || !f %in% names(body)) next
          seen <- c(seen, f)
          reads <- grepl("self\\$data\\b|self\\$readDataset|private\\$\\.data\\b", body[[f]], perl = TRUE)
          calls <- regmatches(body[[f]], gregexpr("private\\$\\.[A-Za-z_][A-Za-z0-9_.]*(?=\\s*\\()",
                                                  body[[f]], perl = TRUE))[[1]]
          todo <- c(todo, sub("^private\\$", "", calls))
        }
        if (reads != isTRUE(x[["requiresData"]]))
          mismatches <<- c(mismatches, sprintf("%s:%s (requiresData %s, renderer %s self$data)",
                                               name, label, isTRUE(x[["requiresData"]]),
                                               if (reads) "reads" else "never reads"))
      }
      for (item in x) walk(item, label)
    }
    walk(yaml::read_yaml(file.path(root, "jamovi", paste0(name, ".r.yaml"))))
  }
  # The floor proves the walk found the images, without which no mismatch could show. It is the full
  # set's: a parked analysis takes its images with it (psychopdaROC and enhancedROC hold 12 each), so
  # a partial set is held to the mismatch check alone and the skip below names what is missing.
  if (length(absent) == 0) expect_gt(images, 30)
  expect_equal(mismatches, character(0))
  audit_skip_absent(absent, root)
})

# library-audit 2026-09-16 meddecide [LOW] DONE: seeded resampling uses withr::local_seed(); an analysis
#   leaves the session's random-number stream as it found it (every analysis shares one R process)
test_that("seeded meddecide analyses leave the caller's RNG stream untouched", {
  root <- audit_source_root()
  # Static: no set.seed() call in any meddecide backend (strings and comments do not count).
  absent <- audit_absent(root, audit_analyses)
  bare <- character()
  for (name in setdiff(audit_analyses, absent)) {
    pd <- utils::getParseData(parse(file.path(root, "R", paste0(name, ".b.R")), keep.source = TRUE))
    hit <- pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "set.seed"
    bare <- c(bare, sprintf("%s.b.R:%d", name, pd$line1[hit]))
  }
  expect_equal(bare, character(0))

  # Behaviour: the stream after a seeded run equals the stream without it.
  wanted <- c("agreement", "lassologistic")
  loaded <- audit_loaded(wanted)
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(1)
  n <- 60
  base <- rnorm(n, 50, 10)
  raters <- data.frame(r1 = base + rnorm(n, 0, 3), r2 = base + rnorm(n, 0, 3), r3 = base + rnorm(n, 0, 3))
  X <- as.data.frame(matrix(rnorm(n * 5), n, 5, dimnames = list(NULL, paste0("x", 1:5))))
  X$y <- factor(ifelse(X$x1 + rnorm(n) > 0, "Yes", "No"))
  stream_after <- function(analysis) {
    set.seed(99)
    quiet(analysis$run())
    stats::runif(3)
  }
  set.seed(99)
  untouched <- stats::runif(3)
  if ("agreement" %in% loaded) {
    agree <- agreementClass$new(options = agreementOptions$new(
      vars = c("r1", "r2", "r3"), kripp = TRUE, bootstrap = TRUE, nBoot = 100, robinsonA = TRUE, tdi = TRUE),
      data = raters)
    quiet(agree$init())
    expect_identical(stream_after(agree), untouched)
  }
  if ("lassologistic" %in% loaded) {
    lasso <- lassologisticClass$new(options = lassologisticOptions$new(
      outcome = "y", outcomeLevel = "Yes", explanatory = paste0("x", 1:5), nfolds = 3), data = X)
    quiet(lasso$init())
    expect_identical(stream_after(lasso), untouched)
  }
  audit_skip_absent(absent, root)
  audit_skip_unloaded(wanted)
})

# Found while proving the requiresData removals (2026-09-16 meddecide): with as many clusters as raters
# (3 raters, the default nClusters of 3) every rater was its own cluster and the dendrogram renderer
# stopped in rect.hclust() with "k must be between 2 and 2". The same held for cases.
test_that("rater and case clustering cap k below the number of units, and dendrograms draw", {
  audit_skip_unloaded("agreement")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(7)
  base <- rnorm(30, 50, 10)
  raters <- data.frame(r1 = base + rnorm(30, 0, 2), r2 = base + rnorm(30, 0, 4), r3 = base + rnorm(30, 0, 8))
  draw <- function(analysis, image) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    tryCatch(isTRUE(quiet(analysis$.createImage(image$.__enclos_env__$private$.renderFun, image))),
             error = function(e) conditionMessage(e))
  }

  rc <- agreementClass$new(options = agreementOptions$new(
    vars = c("r1", "r2", "r3"), raterClustering = TRUE, clusterMethod = "hierarchical",
    showDendrogram = TRUE, nClusters = 3), data = raters)
  quiet(rc$init()); quiet(rc$run())
  expect_identical(draw(rc, rc$results$raterClusterGroup$raterDendrogram), TRUE)
  expect_true("k_capped" %in% names(rc$results$raterClusterGroup$raterClusterTable$notes))
  expect_equal(length(unique(rc$results$raterClusterGroup$raterDendrogram$state$cluster_labels[[1]])), 2)

  cases <- raters[1:3, ]
  cc <- agreementClass$new(options = agreementOptions$new(
    vars = c("r1", "r2", "r3"), caseClustering = TRUE, caseClusterMethod = "hierarchical",
    showCaseDendrogram = TRUE, nCaseClusters = 3), data = cases)
  quiet(cc$init()); quiet(cc$run())
  expect_identical(draw(cc, cc$results$raterClusterGroup$caseDendrogram), TRUE)
  expect_true("k_capped" %in% names(cc$results$raterClusterGroup$caseClusterTable$notes))
})

# library-audit 2026-09-16 meddecide [LOW] DONE: every Imports package is used by the code; unused ones
#   (ggraph, igraph, Matrix, glue, htmlTable) installed with every copy of the module. rlang stays: `.data`.
test_that("meddecide declares no dependency its code never uses", {
  root <- audit_source_root()
  attached <- c("base", "stats", "utils", "graphics", "grDevices", "methods", "datasets")
  absent <- audit_absent(root, audit_analyses)
  desc <- read.dcf(file.path(root, "DESCRIPTION"))
  if (identical(unname(desc[1, "Package"]), "meddecide")) {
    # The module: DESCRIPTION Imports against every shipped R file and the NAMESPACE.
    files <- setdiff(list.files(file.path(root, "R"), "\\.[Rr]$", full.names = TRUE),
                     file.path(root, "R", "00jmv.R"))
    declared <- trimws(sub("\\(.*", "", strsplit(unname(desc[1, "Imports"]), ",")[[1]]))
    ns <- parseNamespaceFile(basename(root), dirname(root))$imports
    whole <- vapply(Filter(function(x) length(x) == 1, ns), function(x) x[[1]], "")
    from <- Filter(function(x) length(x) == 2, ns)
    imported <- split(unlist(lapply(from, function(x) unname(x[[2]]))),
                      rep(vapply(from, function(x) x[[1]], ""), lengths(lapply(from, `[[`, 2))))
  } else {
    # The umbrella: the packages the meddecide backends' own @importFrom tags pull into the module.
    files <- file.path(root, "R", sprintf("%s.b.R", setdiff(audit_analyses, absent)))
    tags <- regmatches(unlist(lapply(files, readLines, warn = FALSE)),
                       regexpr("^#' @importFrom [[:alnum:].]+ .*$", unlist(lapply(files, readLines, warn = FALSE))))
    parts <- strsplit(sub("^#' @importFrom ", "", tags), "[[:space:]]+")
    declared <- unique(vapply(parts, `[`, "", 1))
    imported <- tapply(unlist(lapply(parts, `[`, -1)), rep(vapply(parts, `[`, "", 1), lengths(parts) - 1),
                       function(x) unique(x), simplify = FALSE)
    whole <- character()
  }
  declared <- setdiff(declared[nzchar(declared)], attached)
  pd <- do.call(rbind, lapply(files, function(f) {
    d <- utils::getParseData(parse(f, keep.source = TRUE))
    d <- d[d$terminal, c("line1", "col1", "token", "text")]
    d[order(d$line1, d$col1), ]
  }))
  loaders <- which(pd$token == "SYMBOL_FUNCTION_CALL" &
                     pd$text %in% c("requireNamespace", "loadNamespace", "library", "require"))
  loaded <- gsub("[\"'`]", "", pd$text[pmin(loaders + 2, nrow(pd))])
  symbols <- pd$text[pd$token %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SPECIAL")]
  strings <- pd$text[pd$token == "STR_CONST"]
  used <- vapply(declared, function(pkg) {
    pkg %in% c(pd$text[pd$token == "SYMBOL_PACKAGE"], whole, loaded) ||
      any(grepl(paste0(pkg, "::"), strings, fixed = TRUE)) ||
      any(gsub("`", "", imported[[pkg]]) %in% symbols)
  }, logical(1))
  # A parked analysis leaves its packages in Imports, where they read as unused: that is routing, not
  # dead weight, so skip and never prune on it (a prune_imports entry is a standing delete order). The
  # skip lists them, so a package no parked analysis explains is still in view.
  if (!all(used))
    audit_skip_absent(absent, root, paste("Imports unused here:", paste(declared[!used], collapse = ", ")))
  expect_equal(declared[!used], character(0), info = paste(declared[!used], collapse = ", "))
})

# A result that changes with the random seed names that seed next to it, so a reader can see which
# resamples produced it and change them (Random seed option). Deterministic outputs show no seed.
test_that("every seed-dependent meddecide result shows the seed that drew it", {
  wanted <- c("agreement", "decisioncurve", "enhancedROC", "lassologistic", "nogoldstandard", "psychopdaROC")
  loaded <- audit_loaded(wanted)
  skip_if_not_installed("pROC")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  shown <- "Random seed: 777"
  notes <- function(table) unname(vapply(table$notes, function(n) n$note, ""))
  run <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    quiet(a$init())
    quiet(a$run())
    a
  }
  set.seed(11)
  n <- 120
  truth <- factor(ifelse(stats::runif(n) < 0.4, "Yes", "No"), levels = c("No", "Yes"))
  m1 <- stats::rnorm(n, ifelse(truth == "Yes", 1.2, 0))
  m2 <- stats::rnorm(n, ifelse(truth == "Yes", 0.6, 0))
  d <- data.frame(truth, m1, m2, m3 = stats::rnorm(n), m4 = stats::rnorm(n), p = stats::plogis(m1 - 0.5))
  test <- function(sens, spec) factor(ifelse(ifelse(truth == "Yes", stats::runif(n) < sens, stats::runif(n) > spec),
                                             "Positive", "Negative"), levels = c("Negative", "Positive"))
  d$t1 <- test(0.85, 0.90); d$t2 <- test(0.75, 0.85); d$t3 <- test(0.80, 0.80)

  if ("agreement" %in% loaded) {
    # agreement: Krippendorff bootstrap and k-means rater and case clustering. Interval alpha: the
    # ratings are measurements, and Nominal alpha on measurements is refused (no bootstrap runs).
    ag <- run("agreement", data.frame(r1 = m1, r2 = m1 + stats::rnorm(n, 0, 0.3), r3 = m1 + stats::rnorm(n, 0, 0.6)),
              vars = c("r1", "r2", "r3"), seed = 777, kripp = TRUE, krippMethod = "interval",
              bootstrap = TRUE, nBoot = 100, tdi = TRUE,
              raterClustering = TRUE, clusterMethod = "kmeans", nClusters = 2,
              caseClustering = TRUE, caseClusterMethod = "kmeans", nCaseClusters = 2)
    for (t in c("krippTable", "raterClusterTable", "caseClusterTable"))
      expect_true(shown %in% notes(agreement_item(ag$results, t)), info = paste("agreement", t))
    # TDI's interval is a distribution-free order-statistic bound: nothing is resampled, so no seed
    expect_false(shown %in% notes(ag$results$iccGroup$tdiTable))
    nominal <- run("agreement", data.frame(r1 = m1, r2 = m1 + 0.2, r3 = m1 - 0.2)[1:30, ],
                   vars = c("r1", "r2", "r3"), seed = 777, kripp = TRUE, bootstrap = TRUE, nBoot = 100)
    expect_false(shown %in% notes(nominal$results$krippTableGroup$krippTable))
    hier <- run("agreement", data.frame(r1 = m1, r2 = m1 + 0.1, r3 = m1 - 0.1)[1:30, ],
                vars = c("r1", "r2", "r3"), seed = 777, raterClustering = TRUE, clusterMethod = "hierarchical")
    expect_false(shown %in% notes(hier$results$raterClusterGroup$raterClusterTable))
  }

  if ("decisioncurve" %in% loaded) {
    # decisioncurve: the bootstrap bands are named in the plot caption
    dc <- run("decisioncurve", d, outcome = "truth", outcomePositive = "Yes", models = "p",
              confidenceIntervals = TRUE, bootReps = 100, seed = 777)
    caption <- NULL
    suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                           tracer = bquote(assign("caption", plot$labels$caption, envir = .(environment())))))
    on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
    grDevices::pdf(NULL)
    quiet(dc$.__enclos_env__$private$.plotDCA(dc$results$dcaPlot, ggplot2::theme_grey(), list()))
    grDevices::dev.off()
    expect_match(caption %||% "", shown, fixed = TRUE)
  }

  if ("enhancedROC" %in% loaded) {
    # enhancedROC: bootstrap AUC intervals, bootstrap comparisons, internal validation
    er <- run("enhancedROC", d, outcome = "truth", positiveClass = "Yes", predictors = c("m1", "m2"),
              useBootstrap = TRUE, bootstrapSamples = 100, analysisType = "comparative",
              pairwiseComparisons = TRUE, statisticalComparison = TRUE,
              comparisonMethod = "bootstrap", internalValidation = TRUE, validationMethod = "bootstrap", seed = 777)
    for (t in c("aucSummary", "rocComparisons", "statisticalSummary"))
      expect_true(shown %in% notes(er$results$results[[t]]), info = paste("enhancedROC", t))
    expect_match(er$results$results$analysisSummary$content, shown, fixed = TRUE)
  }

  if ("lassologistic" %in% loaded) {
    # lassologistic: the cross-validation folds (model summary) and the bootstrap validation
    ll <- run("lassologistic", d, outcome = "truth", outcomeLevel = "Yes", explanatory = c("m1", "m2", "m3", "m4"),
              nfolds = 3, random_seed = 777, bootstrapValidation = TRUE, bootstrapN = 50)
    ms <- ll$results$modelSummary$asDF
    expect_identical(as.character(ms$value[ms$statistic == "Random seed"]), "777")
    expect_true(shown %in% notes(ll$results$validationTable))
  }

  if ("nogoldstandard" %in% loaded) {
    # nogoldstandard: latent-class random starts
    skip_if_not_installed("poLCA")
    ng <- run("nogoldstandard", d, test1 = "t1", test1Positive = "Positive", test2 = "t2", test2Positive = "Positive",
              test3 = "t3", test3Positive = "Positive", method = "latent_class", seed = 777)
    for (t in c("prevalence", "test_metrics"))
      expect_true(shown %in% notes(ng$results[[t]]), info = paste("nogoldstandard", t))
  }

  if ("psychopdaROC" %in% loaded) {
    # psychopdaROC: bootstrap cutpoint, bootstrap and partial-AUC intervals, IDI/NRI, bootstrap "Bayesian" ROC
    # an explicit negative class and the Run action are required since the 2026-10-10 refactor
    pr <- run("psychopdaROC", d, dependentVars = c("m1", "m2"), classVar = "truth", positiveClass = "Yes",
              negativeClass = "No", method = "maximize_boot_metric", seed = 777, bootstrapCI = TRUE,
              bootstrapReps = 100, partialAUC = TRUE, calculateIDI = TRUE, calculateNRI = TRUE,
              idiNriBootRuns = 100, bayesianAnalysis = TRUE, run = TRUE)
    expect_true(shown %in% notes(pr$results$resultsTable$get(key = "m1")))
    for (t in c("bootstrapCITable", "partialAUCTable", "idiTable", "nriTable", "bayesianROCTable"))
      expect_true(shown %in% notes(pr$results[[t]]), info = paste("psychopdaROC", t))
  }
  audit_skip_unloaded(wanted)
})

# The ROC confidence bands are drawn by pROC::ci.coords(), a stratified bootstrap with no analytic
# alternative, and it runs in the RENDERER - after .run()'s seed has been restored. Unseeded, the
# bands moved on every resize, reopen and export, and the seed option could not reach them.
test_that("enhancedROC confidence bands are seeded in the renderer and name their seed", {
  audit_skip_unloaded("enhancedROC")
  skip_if_not_installed("pROC")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(12)
  n <- 120
  truth <- factor(ifelse(stats::runif(n) < 0.4, "Yes", "No"), levels = c("No", "Yes"))
  d <- data.frame(truth, m1 = stats::rnorm(n, ifelse(truth == "Yes", 1.1, 0)))
  analysis <- enhancedROCClass$new(options = enhancedROCOptions$new(
    outcome = "truth", positiveClass = "Yes", predictors = "m1",
    rocCurve = TRUE, showConfidenceBands = TRUE, seed = 777), data = d)
  quiet(analysis$init())
  quiet(analysis$run())

  # capture the ribbon the renderer builds, and the caption it draws
  band <- NULL
  caption <- NULL
  suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                         tracer = bquote({
                           .env <- .(environment())
                           assign("caption", as.character(plot$labels$caption), envir = .env)
                           .rib <- Filter(function(l) inherits(l$geom, "GeomRibbon"), plot$layers)
                           if (length(.rib)) assign("band", .rib[[1]]$data, envir = .env)
                         })))
  on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
  draw <- function() {
    band <<- NULL
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    quiet(analysis$.createImage(
      analysis$results$results$rocCurvePlot$.__enclos_env__$private$.renderFun,
      analysis$results$results$rocCurvePlot))
    band
  }
  first <- draw()
  skip_if(is.null(first), "no confidence band was drawn")
  second <- draw()
  # same seed, same bootstrap: a redraw reproduces the band exactly
  expect_equal(second, first)
  expect_true(any(grepl("Random seed: 777", caption, fixed = TRUE)))
})

# library-audit 2026-09-16 meddecide [LOW] DONE: the epiR tables have a row set that is fixed before any
#   data is seen, so their rows are scaffolded in .init() and .run() only fills values with setRow();
#   footnotes attach by rowKey, which is what kept LR+ from being described as the diagnostic odds ratio
test_that("fixed epiR rows are scaffolded in .init() and footnotes follow their row", {
  wanted <- c("decision", "decisioncompare", "decisioncalculator")
  loaded <- audit_loaded(wanted)
  skip_if_not_installed("epiR")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  ratio_keys <- c("se", "sp", "pv.pos", "pv.neg")
  number_keys <- c("lr.pos", "lr.neg", "diag.or", "youden", "nndx")

  set.seed(5)
  n <- 200
  gold <- factor(rep(c("Positive", "Negative"), each = n / 2), levels = c("Negative", "Positive"))
  test <- factor(ifelse(stats::runif(n) < ifelse(gold == "Positive", 0.85, 0.2), "Positive", "Negative"),
                 levels = c("Negative", "Positive"))
  d <- data.frame(gold, test)

  if ("decision" %in% loaded) {
    dec <- decisionClass$new(options = decisionOptions$new(
      gold = "gold", goldPositive = "Positive", newtest = "test", testPositive = "Positive",
      ci = TRUE, fnote = TRUE), data = d)
    quiet(dec$init())
    # before any computation the tables already have their rows
    expect_identical(dec$results$epirTable_ratio$rowKeys, as.list(ratio_keys))
    expect_identical(dec$results$epirTable_number$rowKeys, as.list(number_keys))
    quiet(dec$run())
    ratio <- dec$results$epirTable_ratio$asDF
    expect_identical(nrow(ratio), length(ratio_keys))
    expect_true(all(is.finite(ratio$est)))
    number <- dec$results$epirTable_number$asDF
    expect_identical(nrow(number), length(number_keys))
    # each footnote sits on its own statistic's row, whatever order epiR returns them in
    note_of <- function(key) dec$results$epirTable_number$getCell(rowKey = key, col = "statsnames")$footnotes
    expect_match(note_of("lr.pos"), "positive result", fixed = TRUE)
    expect_match(note_of("lr.neg"), "negative result", fixed = TRUE)
    # 2026-09-25 (decision VAL-decision-09): the DOR and NNDx notes now give the Glas et al.
    # (2003) and Linn & Grunau (2006) definitions; the old epiR-help wording was wrong.
    expect_match(note_of("diag.or"), "odds of a positive test in patients with the disease", fixed = TRUE)
    expect_match(note_of("nndx"), "one more true-positive than false-positive", fixed = TRUE)
  }

  if ("decisioncompare" %in% loaded) {
    # decisioncompare shows one epiR table per test, all with the same fixed statistic set
    d2 <- d
    d2$test2 <- factor(ifelse(stats::runif(nrow(d2)) < ifelse(d2$gold == "Positive", 0.7, 0.25),
                              "Positive", "Negative"), levels = c("Negative", "Positive"))
    # decisioncompare 1.1.0 requires an explicit negative level for every selected variable.
    cmp <- decisioncompareClass$new(options = decisioncompareOptions$new(
      gold = "gold", goldPositive = "Positive", goldNegative = "Negative",
      test1 = "test", test1Positive = "Positive", test1Negative = "Negative",
      test2 = "test2", test2Positive = "Positive", test2Negative = "Negative", ci = TRUE), data = d2)
    quiet(cmp$init())
    expect_true(all(c("se", "sp", "pv.pos") %in% unlist(cmp$results$epirTable1$rowKeys)))
    expect_identical(cmp$results$epirTable2$rowKeys, cmp$results$epirTable1$rowKeys)
    quiet(cmp$run())
    expect_identical(cmp$results$epirTable1$rowKeys, cmp$results$epirTable2$rowKeys)
    expect_true(any(is.finite(cmp$results$epirTable1$asDF$est)))
  }

  if ("decisioncalculator" %in% loaded) {
    # decisioncalculator takes no variables, so it runs through its wrapper rather than the class
    # (a no-variable calculator cannot be constructed with data = NULL). The row keys it ends up with
    # are the scaffold's, in .init() order, because .run() only fills them.
    calc <- quiet(decisioncalculator(TP = 90, TN = 80, FP = 20, FN = 10, ci = TRUE))
    expect_identical(calc$epirTable_number$rowKeys, as.list(number_keys))
    expect_true(all(c("se", "sp") %in% unlist(calc$epirTable_ratio$rowKeys)))
    # Balanced accuracy and F1 have no interval, so they left this interval table (their limits printed
    # "NaN", 2026-10-08) and are shown in advancedMetricsTable instead.
    expect_false(any(c("bal.acc", "f1.score") %in% unlist(calc$epirTable_ratio$rowKeys)))
    expect_true(all(is.finite(unlist(calc$advancedMetricsTable$asDF[c("balancedAccuracy", "f1Score")]))))
    expect_true(all(is.finite(calc$epirTable_number$asDF$est)))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-09-16 meddecide [LOW] DONE (same class): the sweep behind the epiR finding - every other
#   meddecide table whose row set is fixed by the code or by an option has its rows before .run() starts,
#   under stable named keys, so it never renders as an empty header that then restructures
test_that("fixed-row tables across meddecide are scaffolded before .run()", {
  wanted <- c("agreement", "lassologistic", "psychopdaROC", "decision")
  loaded <- audit_loaded(wanted)
  after_init <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    suppressWarnings(suppressMessages(a$init()))
    function(table) unlist(agreement_item(a$results, table)$rowKeys)
  }
  set.seed(8)
  n <- 40
  r <- data.frame(r1 = stats::rnorm(n), r2 = stats::rnorm(n), r3 = stats::rnorm(n))

  if ("agreement" %in% loaded) {
    ag <- after_init("agreement", r, vars = c("r1", "r2", "r3"), hierarchicalKappa = TRUE,
                     varianceDecomposition = TRUE, iccHierarchical = TRUE, mixedEffectsComparison = TRUE,
                     multiAnnotatorConcordance = TRUE, agreementSampleSize = TRUE)
    expect_identical(ag("varianceDecompositionTable"), c("case", "rater", "cluster", "residual", "total"))
    expect_identical(ag("hierarchicalICCTable"), c("icc1", "icc2"))
    expect_identical(ag("mixedEffectsVarianceTable"), c("case", "rater", "residual"))
    expect_identical(ag("concordanceF1Table"), c("conc_acc", "strict_acc", "annotator_agree", "n_info"))
    expect_identical(ag("agreementSampleSizeTable"),
                     c("metric", "n_required", "n_raters", "n_cat", "kappa_null", "kappa_alt", "alpha", "power", "total_reads"))
    # an option-decided row: the number of categories does not apply to an ICC design
    icc <- after_init("agreement", r, vars = c("r1", "r2", "r3"), agreementSampleSize = TRUE, ssMetric = "icc")
    expect_false("n_cat" %in% icc("agreementSampleSizeTable"))
  }

  if ("lassologistic" %in% loaded) {
    y <- factor(ifelse(stats::rnorm(n) > 0, "Yes", "No"))
    ll <- after_init("lassologistic", data.frame(y, x1 = stats::rnorm(n), x2 = stats::rnorm(n), x3 = stats::rnorm(n)),
                     outcome = "y", outcomeLevel = "Yes", explanatory = c("x1", "x2", "x3"),
                     scoringSystem = TRUE, scoringMethod = "compare", bootstrapValidation = TRUE)
    expect_identical(ll("performance"),
                     c("auc", "threshold", "accuracy", "sensitivity", "specificity", "precision", "f1", "brier"))
    expect_identical(ll("scoringPerformance"),
                     c("method", "auc", "cutoff", "accuracy", "sensitivity", "specificity", "precision", "f1",
                       "mean_pos", "mean_neg", "range"))
    expect_identical(ll("validationTable"), c("auc", "brier", "slope"))
    # "smallest", not "schneeweiss": divide-by-smallest is a Sullivan-type scale; Schneeweiss 2003 is
    # +1 point per 0.3 ln(OR) (lassologistic key renamed 2026-10-12).
    expect_identical(ll("methodComparison"), c("beta10", "smallest", "maxscaled", "full"))
  }

  if ("psychopdaROC" %in% loaded) {
    cls <- factor(ifelse(stats::rnorm(n) > 0, "Positive", "Negative"))
    pr <- after_init("psychopdaROC", data.frame(cls, m1 = stats::rnorm(n), m2 = stats::rnorm(n)),
                     dependentVars = c("m1", "m2"), classVar = "cls", positiveClass = "Positive", refVar = NULL,
                     metaAnalysis = TRUE, overrideMetaAnalysisWarning = TRUE, metaAnalysisMethod = "both")
    # one row per test variable and pooled model since cohort pooling (2026-12-19)
    expect_identical(pr("metaAnalysisTable"),
                     c("m1 ::: fixed", "m1 ::: random", "m2 ::: fixed", "m2 ::: random"))
  }

  if ("decision" %in% loaded) {
    dd <- data.frame(gold = factor(sample(c("Present", "Absent"), n, TRUE)),
                     test = factor(sample(c("Positive", "Negative"), n, TRUE)))
    dc <- after_init("decision", dd, gold = "gold", goldPositive = "Present", newtest = "test",
                     testPositive = "Positive", od = TRUE)
    expect_identical(dc("rawContingency"), c("test_pos", "test_neg", "total"))
  }
  audit_skip_unloaded(wanted)
})


# library-audit 2026-09-16 meddecide [LOW] PARTIAL: the fragment/whitespace finding named six sites -
#   three severity prefixes ("ERROR: "), a leading-space NNT sentence and two leading-comma clauses.
#   All six are fixed, and the sweep behind them covers three adjacent classes that are invisible in
#   English and to every behaviour test: a braced \u{XXXX} inside a .() (the compiler stores the escape
#   literally, so the msgid can never match), a msgid containing " [..]" (jmvcore's Translator cuts the
#   string off there when untranslated), and a template with two or more sprintf conversions and no %n$
#   (unreorderable, and the shape that made sprintf() raise in Turkish). This asserts the class, not the
#   six sites, so a later edit cannot reintroduce it under a different name.
test_that("no meddecide msgid is a fragment, carries padding, or cannot be reordered", {
  root <- audit_source_root()
  absent <- audit_absent(root, audit_analyses)
  # sprintf(), not paste0(): paste0(character(0), ".b.R") is ".b.R", a file that is never there
  files <- file.path(root, "R", sprintf("%s.b.R", setdiff(audit_analyses, absent)))

  pad <- ctx <- braced <- unordered <- character(0)

  for (f in files) {
    src <- readLines(f, warn = FALSE)
    code <- src[!grepl("^\\s*#", src)]
    tag <- basename(f)

    # a separator inside the msgid: leading space/comma/semicolon/colon, or a trailing space
    hit <- grep('\\.\\(\\s*"(?:[\\s,;:])', code, perl = TRUE)
    if (length(hit)) pad <- c(pad, paste0(tag, ":", hit))
    hit <- grep('\\.\\(\\s*"[^"\n]*\\s"\\s*[,)]', code)
    if (length(hit)) pad <- c(pad, paste0(tag, ":", hit))

    # " [..]" anywhere in a msgid - the Translator splits on it and drops the remainder
    hit <- grep('\\.\\(\\s*"(?:[^"\\\\]|\\\\.)* \\[[^"]*\\]', code, perl = TRUE)
    if (length(hit)) ctx <- c(ctx, paste0(tag, ":", hit))

    # \u{XXXX} inside a .() - resolved by R at parse time, stored literally in the catalog
    hit <- grep('\\.\\(\\s*"[^"]*\\\\u\\{', code)
    if (length(hit)) braced <- c(braced, paste0(tag, ":", hit))

    # two or more sprintf conversions with no positional markers
    lits <- regmatches(code, gregexpr('\\.\\(\\s*"(?:[^"\\\\]|\\\\.)*"', code, perl = TRUE))
    for (i in seq_along(lits)) {
      for (lit in lits[[i]]) {
        body <- sub('^\\.\\(\\s*"', "", sub('"$', "", lit))
        segs <- strsplit(body, "%%", fixed = TRUE)[[1]]
        convs <- unlist(regmatches(
          segs,
          # no space flag: in prose "95% interval" would read as the conversion "% i"; no meddecide
          # msgid uses a space-flag conversion
          gregexpr("%(\\d+\\$)?[-+0#]*(\\*|\\d+)?(\\.\\d+)?[sdifeEgGxX]", segs, perl = TRUE)
        ))
        if (length(convs) >= 2 && !any(grepl("\\$", convs))) {
          unordered <- c(unordered, paste0(tag, ":", i))
        }
      }
    }
  }

  expect_equal(pad, character(0))
  expect_equal(ctx, character(0))
  expect_equal(braced, character(0))
  expect_equal(unordered, character(0))
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [HIGH] DONE: results that are tables are Table elements - an HTML
#   <table> loses the number format, Copy as a grid, Copy Latex and screen readers (guide section 26).
test_that("confusion matrices, cross-tabs and check lists are Tables, not HTML", {
  wanted <- c("psychopdaROC", "decisioncalculator", "decisioncompare", "lassologistic", "agreement")
  loaded <- audit_loaded(wanted)
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))

  if ("psychopdaROC" %in% loaded) {
    set.seed(11)
    cls <- factor(rep(c("H", "D"), c(60, 40)), levels = c("H", "D"))
    d <- data.frame(m = stats::rnorm(100, ifelse(cls == "D", 1.2, 0)), cls = cls)
    a <- psychopdaROCClass$new(options = psychopdaROCOptions$new(
      dependentVars = "m", classVar = "cls", positiveClass = "D", negativeClass = "H",
      sensSpecTable = TRUE, run = TRUE), data = d)
    quiet(a$init())
    t <- a$results$sensSpecTable$get(key = "m")
    expect_true(inherits(t, "Table"))
    expect_identical(t$rowKeys, list("1_pos", "1_neg"))          # scaffolded before .run()
    quiet(a$run())
    cm <- t$asDF
    expect_equal(sum(cm$pos[1:2]), 40)                            # criterion columns hold the classes
    expect_equal(sum(cm$neg[1:2]), 60)
    sens <- a$results$resultsTable$get(key = "m")$asDF$sensitivity[1]
    expect_equal(cm$pos[1] / 40, sens, tolerance = 1e-8)          # TP / (TP + FN)
    expect_identical(t$getColumn("pos")$title, "Positive (D)")
  }
  if ("agreement" %in% loaded) {
    set.seed(8)
    r1 <- factor(sample(c("a", "b"), 40, TRUE))
    r2 <- factor(ifelse(stats::runif(40) < 0.8, as.character(r1), "a"), levels = c("a", "b"))
    ag <- agreementClass$new(options = agreementOptions$new(vars = c("r1", "r2"), showSummary = TRUE),
                             data = data.frame(r1, r2))
    quiet(ag$init()); quiet(ag$run())
    expect_true(nzchar(ag$results$summary$content))
    expect_false(grepl("<table", ag$results$summary$content, fixed = TRUE))
  }
  if ("decisioncalculator" %in% loaded) {
    dc <- decisioncalculatorClass$new(options = decisioncalculatorOptions$new(
      TP = 90, FP = 30, FN = 20, TN = 80, showSummary = TRUE), data = data.frame())
    quiet(dc$init()); quiet(dc$run())
    expect_true(nzchar(dc$results$summary$content))
    expect_false(grepl("<table", dc$results$summary$content, fixed = TRUE))
  }
  if ("decisioncompare" %in% loaded) {
    v <- c("v1", "v2", "v3")
    d <- data.frame(gold = factor(rep(v, c(5, 7, 3))), a = factor(rep(c("v1", "v2"), c(9, 6))),
                    b = factor(rep(c("v2", "v1"), c(4, 11))))
    cmp <- decisioncompareClass$new(options = decisioncompareOptions$new(
      gold = "gold", goldPositive = "v1", goldNegative = "v2",
      test1 = "a", test1Positive = "v1", test1Negative = "v2",
      test2 = "b", test2Positive = "v1", test2Negative = "v2", excludeIndeterminate = TRUE,
      od = TRUE), data = d)
    quiet(cmp$init()); quiet(cmp$run())
    gf <- cmp$results$goldFrequency$asDF
    used <- droplevels(cmp$.__enclos_env__$private$.cached_processed_data$data)
    expect_equal(gf$n, as.vector(table(used$gold)))
    ct <- cmp$results$originalCrossTab$asDF
    oracle <- table(used$a, used$gold)
    got <- as.matrix(ct[ct$test == "a", grep("^gold_", names(ct))])
    expect_equal(unname(got), unname(matrix(as.integer(oracle), nrow(oracle))))
  }
  if ("lassologistic" %in% loaded && requireNamespace("glmnet", quietly = TRUE)) {
    set.seed(3)
    X <- as.data.frame(matrix(stats::rnorm(120 * 5), 120, dimnames = list(NULL, paste0("x", 1:5))))
    X$y <- factor(ifelse(X$x1 + stats::rnorm(120) > 0, "Yes", "No"))
    lasso <- lassologisticClass$new(options = lassologisticOptions$new(
      outcome = "y", outcomeLevel = "Yes", explanatory = paste0("x", 1:5), nfolds = 3,
      suitabilityCheck = TRUE), data = X)
    quiet(lasso$init()); quiet(lasso$run())
    s <- lasso$results$suitabilityReport
    expect_true(inherits(s, "Table"))
    expect_identical(unlist(s$rowKeys), c("epv", "n", "balance", "p", "collinearity"))
    expect_true(all(s$asDF$status %in% c("No concern", "Marginal", "Major concern")))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-10-23 meddecide [MEDIUM] DONE: a failure path neither hides results nor blanks them
#   before reject(): jmvcore never restores visibility between runs, and jamovi greys an errored
#   analysis with its results in place. Html is cleared with "<div></div>" before a normal early
#   return (the client skips ""), never by an on.exit() hide (guide section 5).
test_that("validation failures leave results in place for jamovi's error presentation", {
  root <- audit_source_root()
  files <- c("decisioncombine", "decisioncalculator", "enhancedROC", "psychopdaROC",
             "kappaSizeCI", "kappaSizeFixedN", "kappaSizePower")
  absent <- audit_absent(root, files)
  for (name in setdiff(files, absent)) {
    src <- paste(readLines(file.path(root, "R", paste0(name, ".b.R")), warn = FALSE), collapse = "\n")
    src <- gsub("(?m)^[ \t]*#[^\n]*", "", src, perl = TRUE)
    # the on.exit() call's own argument, balanced parentheses
    calls <- regmatches(src, gregexpr("on\\.exit(\\((?:[^()]++|(?1))*\\))", src, perl = TRUE))[[1]]
    expect_false(any(grepl("setVisible", calls, fixed = TRUE)), label = paste(name, "on.exit hide"))
    run <- sub("(?s).*?\\n\\s*\\.run = function\\(\\) \\{", "", src, perl = TRUE)
    first_reject <- regexpr("reject\\(", run)
    first_blank <- regexpr("setContent\\(\\s*\"(<div></div>)?\"\\s*\\)", run)
    if (name %in% c("kappaSizeCI", "kappaSizeFixedN", "kappaSizePower"))
      expect_true(first_blank < 0 || first_blank > first_reject, label = paste(name, "blank before reject"))
  }
  if ("decisioncombine" %in% audit_loaded("decisioncombine")) {
    src <- paste(readLines(file.path(root, "R", "decisioncombine.b.R"), warn = FALSE), collapse = "\n")
    for (tbl in c("crossTabTable", "recommendationTable", "pairedComparisonTable", "paired", "recTable", "crossTable"))
      expect_false(grepl(paste0("\\b", tbl, "\\$setVisible\\("), src), label = paste("decisioncombine", tbl))
  }
  if ("kappaSizeCI" %in% audit_loaded("kappaSizeCI")) {
    a <- kappaSizeCIClass$new(options = kappaSizeCIOptions$new(props = "0.5, 0.6"), data = data.frame())
    a$init()
    a$results$text1$setContent("previous n")
    expect_error(suppressWarnings(a$run()))
    expect_identical(a$results$text1$content, "previous n")
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [MEDIUM] DONE: a table whose rows follow from the options has
#   them after .init(), and .run() fills those same rows - it never appears empty and then
#   restructures (guide section 6). Keys are compared, so a row added or dropped by .run() fails.
test_that("option-fixed rows exist after .init() and .run() keeps the same keys", {
  wanted <- c("decisioncompare", "decisioncombine", "decisioncalculator")
  loaded <- audit_loaded(wanted)
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  same_rows <- function(a, tables) {
    before <- lapply(tables, function(t) unlist(a$results[[t]]$rowKeys))
    quiet(a$run())
    expect_identical(a$status, "complete")
    for (i in seq_along(tables)) {
      expect_gt(length(before[[i]]), 0, label = paste(tables[i], "rows after .init()"))
      expect_identical(unlist(a$results[[tables[i]]]$rowKeys), before[[i]], label = tables[i])
    }
  }
  set.seed(4)
  n <- 300
  gold <- sample(c("pos", "neg"), n, TRUE, c(0.4, 0.6))
  mk <- function(se, sp) factor(ifelse(gold == "pos", sample(c("pos", "neg"), n, TRUE, c(se, 1 - se)),
                                       sample(c("neg", "pos"), n, TRUE, c(sp, 1 - sp))), levels = c("neg", "pos"))
  d <- data.frame(gold = factor(gold, levels = c("neg", "pos")), t1 = mk(.8, .85), t2 = mk(.7, .9), t3 = mk(.9, .6))

  if ("decisioncompare" %in% loaded) {
    a <- decisioncompareClass$new(options = decisioncompareOptions$new(
      gold = "gold", goldPositive = "pos", goldNegative = "neg",
      test1 = "t1", test1Positive = "pos", test1Negative = "neg",
      test2 = "t2", test2Positive = "pos", test2Negative = "neg",
      test3 = "t3", test3Positive = "pos", test3Negative = "neg",
      opa = TRUE, statComp = TRUE), data = d)
    quiet(a$init())
    same_rows(a, c("comparisonTable", "opaTable", "mcnemarTable", "diffTable"))
  }
  if ("decisioncombine" %in% loaded) {
    for (t3 in list(NULL, "t3")) {
      a <- decisioncombineClass$new(options = decisioncombineOptions$new(
        gold = "gold", goldPositive = "pos", test1 = "t1", test1Positive = "pos",
        test2 = "t2", test2Positive = "pos", test3 = t3, test3Positive = if (!is.null(t3)) "pos"),
        data = d)
      quiet(a$init())
      same_rows(a, c("combinationTable", "combinationTableCI", "combinationTableCIRatios"))
    }
  }
  if ("decisioncalculator" %in% loaded) {
    a <- decisioncalculatorClass$new(options = decisioncalculatorOptions$new(
      TP = 90, FP = 30, FN = 20, TN = 80, showWorkload = TRUE, prevalenceScenarios = "0.01,0.05",
      pp = TRUE, pprob = 0.2), data = data.frame())
    quiet(a$init())
    same_rows(a, "screeningWorkload")
    expect_length(a$results$screeningWorkload$rowKeys, 4)   # observed + 0.2, 0.01, 0.05
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-10-23 meddecide [MEDIUM] DONE: every variable role sits in the panel's first,
#   top-level VariableSupplier (optional roles greyed with enable:), as jmv's linreg does - never a
#   second supplier inside a collapsed box, never another control above the variables.
test_that("variable boxes come first, all in one top-level supplier", {
  root <- audit_source_root()
  skip_if_not_installed("yaml")
  absent <- audit_absent(root, audit_analyses, "jamovi/%s.u.yaml")
  suppliers_below <- function(node, depth = 0L) {
    if (!is.list(node)) return(0L)
    here <- if (identical(node$type, "VariableSupplier") && depth > 0L) 1L else 0L
    here + sum(vapply(node$children %||% list(), suppliers_below, integer(1), depth = depth + 1L))
  }
  for (name in setdiff(audit_analyses, absent)) {
    top <- yaml::read_yaml(file.path(root, "jamovi", paste0(name, ".u.yaml")))$children
    types <- vapply(top, function(x) x$type %||% "", "")
    if (!"VariableSupplier" %in% types) next   # calculators take no variables
    expect_identical(types[1], "VariableSupplier", label = paste(name, "first control"))
    expect_identical(sum(vapply(top, suppliers_below, integer(1))), 0L, label = paste(name, "nested suppliers"))
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [MEDIUM] DONE: enhancedROC's negative reference level is a Level
#   (LevelSelector) bound to the outcome, so it lists the levels instead of matching typed text; an unset
#   one is written as NULL in the syntax, because a Level is a required argument of the R function.
test_that("enhancedROC's negative reference level is chosen from the outcome's levels", {
  wanted <- "enhancedROC"
  if ("enhancedROC" %in% audit_loaded(wanted)) {
    opts <- enhancedROCOptions$new(outcome = "y", positiveClass = "pos", predictors = "s")
    # jmvcore's OptionLevel is its OptionString class, so read the schema instead
    root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
    if (file.exists(file.path(root, "jamovi", "enhancedROC.a.yaml"))) {
      a_yaml <- yaml::read_yaml(file.path(root, "jamovi", "enhancedROC.a.yaml"))$options
      vn <- Filter(function(o) identical(o$name, "validationNegative"), a_yaml)[[1]]
      expect_identical(c(vn$type, vn$variable), c("Level", "(outcome)"))
    }
    expect_null(opts$validationNegative)
    set.seed(9)
    d <- data.frame(y = factor(rep(c("neg", "pos"), each = 30)), s = c(stats::rnorm(30), stats::rnorm(30, 1)))
    a <- enhancedROCClass$new(options = opts, data = d)
    src <- a$asSource()
    expect_match(src, "validationNegative = NULL", fixed = TRUE)
    call <- str2lang(src)
    call[[1]] <- quote(enhancedROC)
    res <- suppressWarnings(eval(call, envir = list2env(list(data = d), parent = environment())))
    expect_true(inherits(res, "enhancedROCResults"))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-10-23 meddecide [MEDIUM] DONE: a fixed number of numbers is Number options, whose
#   boxes check their own input (enhancedROC partialAucFrom/To, psychopdaROC treatmentThresholdMin/Max/Step);
#   a String holding a number list must say why it stays one (`# number-list:` above its option).
test_that("fixed number ranges are Number options; number-list Strings are marked", {
  root <- audit_source_root()
  absent <- audit_absent(root, audit_analyses, "jamovi/%s.a.yaml")
  for (name in setdiff(audit_analyses, absent)) {
    lines <- readLines(file.path(root, "jamovi", paste0(name, ".a.yaml")), warn = FALSE)
    opts <- yaml::read_yaml(file.path(root, "jamovi", paste0(name, ".a.yaml")))$options
    for (o in opts) {
      d <- as.character(o$default %||% "")
      if (!identical(o$type, "String") || !grepl("^\\s*-?[0-9.]+(\\s*[,;]\\s*-?[0-9.]+){1,5}\\s*$", d)) next
      at <- grep(paste0("^\\s*- name: ", o$name, "\\s*$"), lines)[1]
      expect_true(any(grepl("number-list:", lines[max(1, at - 3):(at - 1)], fixed = TRUE)),
                  label = paste(name, o$name, "marked"))
    }
  }
  if ("enhancedROC" %in% audit_loaded("enhancedROC")) {
    o <- enhancedROCOptions$new(outcome = "y", positiveClass = "p", predictors = "s")
    expect_identical(c(o$partialAucFrom, o$partialAucTo), c(0.8, 1))
  }
  if ("psychopdaROC" %in% audit_loaded("psychopdaROC")) {
    o <- psychopdaROCOptions$new()
    expect_identical(c(o$treatmentThresholdMin, o$treatmentThresholdMax, o$treatmentThresholdStep), c(0.05, 0.5, 0.05))
    expect_identical(.psychopdaThresholdGrid(0.1, 0.3, 0.1)$values, c(0.1, 0.2, 0.3))
    expect_true(.psychopdaThresholdGrid(0.4, 0.2, 0.1)$fallback)   # reversed: default grid + note
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [MEDIUM] DONE: a clinical preset greys the controls it overrides,
#   so the panel never shows a value the analysis is not using as if it were in force.
test_that("enhancedROC presets grey the controls they override", {
  root <- audit_source_root()
  absent <- audit_absent(root, "enhancedROC", "jamovi/%s.u.yaml")
  if (!length(absent)) {
    u <- yaml::read_yaml(file.path(root, "jamovi", "enhancedROC.u.yaml"))
    enable_of <- function(node, name) {
      if (!is.list(node)) return(NULL)
      if (identical(node$name, name)) return(node$enable %||% "")
      for (child in c(node$children, if (is.null(names(node))) node)) {
        hit <- enable_of(child, name)
        if (!is.null(hit)) return(hit)
      }
      NULL
    }
    expect_identical(enable_of(u$children, "youdenOptimization"), "(clinicalPresets:custom)")
    for (box in c("sensitivityThreshold", "specificityThreshold"))
      expect_identical(enable_of(u$children, box),
                       "(clinicalPresets:custom || clinicalPresets:research_comprehensive)", label = box)
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [LOW] PARTIAL: the notice panels stay Html until jamovi's Notice takes
#   a title and a body, but each states its severity in words, an error is reported once (by reject()),
#   and no comment still gives the retracted "Notice cannot be serialized" reason (guide section 13).
test_that("notice panels name their severity, errors are reported once, no stale Notice reason", {
  root <- audit_source_root()
  absent <- audit_absent(root, audit_analyses)
  for (name in setdiff(audit_analyses, absent)) {
    raw <- readLines(file.path(root, "R", paste0(name, ".b.R")), warn = FALSE)
    code <- raw[!grepl("^\\s*#", raw)]
    expect_false(any(grepl('icon = ""', code, fixed = TRUE)), label = paste(name, "empty severity icon"))
    expect_false(any(grepl("alert-danger", code, fixed = TRUE)), label = paste(name, "red banner"))
    expect_false(any(grepl("<b>Error:</b>", code, fixed = TRUE)), label = paste(name, "summary error line"))
    for (i in grep("seriali[sz]", raw, ignore.case = TRUE)) {
      near <- paste(raw[max(1, i - 2):min(length(raw), i + 2)], collapse = " ")
      if (grepl("^\\s*#", raw[i]) && grepl("Notice", near))
        expect_match(near, "retract|corrected|fine|not about|never existed|fails identically",
                     label = paste0(name, ".b.R:", i))
    }
  }
  if ("lassologistic" %in% audit_loaded("lassologistic") && requireNamespace("glmnet", quietly = TRUE)) {
    d <- data.frame(y = factor(rep(c("a", "b"), 3)), x1 = 1:6, x2 = c(2, 1, 4, 3, 6, 5))  # far too few rows
    a <- lassologisticClass$new(options = lassologisticOptions$new(outcome = "y", outcomeLevel = "b",
                                                                   explanatory = c("x1", "x2")), data = d)
    suppressWarnings(a$init()); suppressWarnings(a$run(noThrow = TRUE))
    if (identical(a$status, "error")) {
      expect_false(grepl("alert-danger", a$results$todo$content, fixed = TRUE))
      expect_false(grepl("Data Error", .native_notice_text(a$results), fixed = TRUE))
    }
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [LOW] DONE: help sits in the empty state - cotest's guidance is off
#   by default (it has no empty state) and enhancedROC's instructions show only until inputs are chosen.
test_that("instructional panels do not sit above every result", {
  wanted <- c("cotest", "enhancedROC")
  loaded <- audit_loaded(wanted)
  if ("cotest" %in% loaded) expect_false(cotestOptions$new()$showGuidance)
  if ("enhancedROC" %in% loaded) {
    set.seed(2)
    d <- data.frame(y = factor(rep(c("neg", "pos"), each = 20)), s = c(stats::rnorm(20), stats::rnorm(20, 1)))
    # outcome chosen, no predictor yet: still the empty state (no variables at all trips jmvcore's select())
    empty <- enhancedROCClass$new(options = enhancedROCOptions$new(outcome = "y"), data = d)
    suppressWarnings(empty$init())
    expect_true(empty$results$results$instructions$visible)
    full <- enhancedROCClass$new(options = enhancedROCOptions$new(outcome = "y", positiveClass = "pos",
                                                                  predictors = "s"), data = d)
    suppressWarnings(full$init())
    expect_false(full$results$results$instructions$visible)
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-10-23 meddecide [LOW] PARTIAL: image state holds what the plot draws. The rater
#   profile's bars keep counts, not every rating; the dot plot keeps one value and class flag per
#   analyzed patient (its points) with the threshold, direction and labels once. Old saved states render.
test_that("plot states hold drawing data, and old saved states still render", {
  wanted <- c("psychopdaROC", "agreement")
  loaded <- audit_loaded(wanted)
  draw <- function(img) { f <- tempfile(fileext = ".png"); on.exit(unlink(f)); img$saveAs(f); file.exists(f) }
  if ("psychopdaROC" %in% loaded) {
    set.seed(12)
    cls <- factor(rep(c("H", "D"), c(50, 30)), levels = c("H", "D"))
    d <- data.frame(m = stats::rnorm(80, ifelse(cls == "D", 1, 0)), cls = cls)
    a <- psychopdaROCClass$new(options = psychopdaROCOptions$new(dependentVars = "m", classVar = "cls",
      positiveClass = "D", negativeClass = "H", showDotPlot = TRUE, run = TRUE), data = d)
    suppressWarnings({ a$init(); a$run() })
    img <- a$results$dotPlot$get(key = "m")
    st <- img$state
    expect_false(is.data.frame(st))
    expect_identical(lengths(st[c("value", "positive")]), c(value = 80L, positive = 80L))
    expect_length(st$threshold, 1L)
    expect_true(draw(img))
    img$setState(data.frame(value = d$m, class = ifelse(cls == "D", "Positive", "Negative"),
                            threshold = 0.5, direction = ">=", stringsAsFactors = FALSE))   # pre-2026-10-25 shape
    expect_true(draw(img))
  }
  if ("agreement" %in% loaded) {
    set.seed(13)
    lv <- c("Benign", "Atypical", "Malignant")
    d <- as.data.frame(replicate(4, factor(sample(lv, 120, TRUE), lv), simplify = FALSE))
    names(d) <- paste0("R", 1:4)
    a <- agreementClass$new(options = agreementOptions$new(vars = names(d), raterProfiles = TRUE), data = d)
    suppressWarnings({ a$init(); a$run() })
    img <- a$results$raterProfilePlot
    expect_identical(nrow(img$state$plot_data), 4L * 3L)        # raters x categories, not 480 ratings
    expect_equal(sum(img$state$plot_data$n), 480)
    expect_true(draw(img))
  }
  audit_skip_unloaded(wanted)
})

# 2026-10-23 meddecide [LOW], not applicable as raised: every table named there already lists its own
#   clearWith (placed after columns:), and no display-only toggle is in it, so ticking one restores the
#   cells instead of clearing them. This keeps it that way (and guards the 2026-09-16 fix).
test_that("display-only toggles are not in the clearWith of the result tables", {
  root <- audit_source_root()
  skip_if_not_installed("yaml")
  named <- list(decision = c("cTable", "nTable", "ratioTable"),
                lassologistic = c("modelSummary", "coefficients", "performance"),
                agreement = c("irrtable", "krippTable"))
  absent <- audit_absent(root, names(named), "jamovi/%s.r.yaml")
  find <- function(n, name) {
    if (!is.list(n)) return(NULL)
    if (identical(n$name, name)) return(n)
    for (x in n) { hit <- find(x, name); if (!is.null(hit)) return(hit) }
    NULL
  }
  for (a in setdiff(names(named), absent)) {
    r <- yaml::read_yaml(file.path(root, "jamovi", paste0(a, ".r.yaml")))
    opts <- vapply(yaml::read_yaml(file.path(root, "jamovi", paste0(a, ".a.yaml")))$options,
                   function(o) o$name %||% "", "")
    toggles <- grep("^show|Guide$|Explanations$|Guidance$|Methodology|NaturalLanguage|ReportTemplate|AboutAnalysis",
                    opts, value = TRUE)
    for (t in named[[a]]) {
      cw <- find(r$items, t)$clearWith
      expect_gt(length(cw), 0L, label = paste(a, t, "has clearWith"))
      expect_identical(intersect(toggles, unlist(cw)), character(0), label = paste(a, t))
    }
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [LOW] DONE: an optional agreement sub-analysis that cannot run raises
#   a WARNING notice naming it, not an "error" footnote on a table whose cells stay empty.
test_that("agreement reports a failed sub-analysis as a named warning notice", {
  root <- audit_source_root()
  absent <- audit_absent(root, "agreement")
  if (!length(absent)) {
    src <- readLines(file.path(root, "R", "agreement.b.R"), warn = FALSE)
    code <- paste(src[!grepl("^\\s*#", src)], collapse = "\n")
    expect_false(grepl('setNote\\(\\s*"error"\\s*,(?!\\s*NULL)', code, perl = TRUE))
  }
  if ("agreement" %in% audit_loaded("agreement")) {
    set.seed(21)
    d <- data.frame(r1 = factor(sample(c("a", "b"), 30, TRUE)), r2 = factor(sample(c("a", "b"), 30, TRUE)))
    a <- agreementClass$new(options = agreementOptions$new(vars = c("r1", "r2"), raterClustering = TRUE), data = d)
    suppressWarnings({ a$init(); a$run() })
    notices <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), a$results$items)
    expect_true(any(vapply(notices, function(x) grepl("3 raters", x$content, fixed = TRUE), logical(1))))
    expect_false("error" %in% names(a$results$raterClusterGroup$raterClusterTable$notes))
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-12-29 meddecide [LOW] DONE: three of the validation-context boxes are menus and
#   modelVersion is gone; all are greyed with "Show validation context" off.
test_that("the validation-context boxes are greyed until their table is shown", {
  root <- audit_source_root()
  pair <- c("decision", "decisioncompare")
  absent <- audit_absent(root, pair, "jamovi/%s.u.yaml")
  boxes <- c("cohortRole", "samplingDesign", "thresholdSource", "analysisUnit")
  for (name in setdiff(pair, absent)) {
    nodes <- list()
    walk <- function(node) {
      if (!is.list(node)) return()
      if (!is.null(node$name)) nodes[[node$name]] <<- node
      for (child in c(node$children, if (is.null(names(node))) node)) walk(child)
    }
    walk(yaml::read_yaml(file.path(root, "jamovi", paste0(name, ".u.yaml")))$children)
    for (box in boxes)
      expect_identical(nodes[[box]]$enable, "(showValidationContext)", label = paste(name, box))
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [LOW] DONE: panels are grouped by the question asked, each
#   heading wraps the controls under it, and a control sits beside the option that enables it.
test_that("panels group controls by question and keep dependants beside their option", {
  root <- audit_source_root()
  panels <- c("agreement", "cotest", "decisioncombine", "decisioncompare", "psychopdaROC", "nogoldstandard")
  absent <- audit_absent(root, panels, "jamovi/%s.u.yaml")
  # Every node, with the name or label of each container above it.
  flatten <- function(analysis) {
    out <- list()
    walk <- function(node, path) {
      if (!is.list(node)) return()
      if (!is.null(node$type)) out[[length(out) + 1]] <<- list(node = node, path = path)
      here <- c(path, node$name %||% node$label %||% "")
      for (child in c(node$children, if (is.null(names(node))) node)) walk(child, here)
    }
    walk(yaml::read_yaml(file.path(root, "jamovi", paste0(analysis, ".u.yaml")))$children, character())
    out
  }
  find <- function(nodes, name) Filter(function(x) identical(x$node$name, name), nodes)[[1]]
  box_of <- function(nodes, name) find(nodes, name)$path[2]  # the top-level container
  parent_of <- function(nodes, name) utils::tail(find(nodes, name)$path, 1)
  for (name in setdiff(panels, absent)) {
    nodes <- flatten(name)
    childless <- Filter(function(x) identical(x$node$type, "Label") && !length(x$node$children), nodes)
    if (name == "nogoldstandard") {
      # These are method instructions, not headings. Require both in order beside
      # the method selector, and continue to reject any other detached label.
      expect_identical(vapply(childless, function(x) x$node$label, character(1)),
                       c("Minimum tests for latent class or penalized EM: 3",
                         "Minimum tests for reference rules: 2"))
      method <- find(nodes, "method")
      expect_identical(box_of(nodes, "method"), "Analysis Options")
      for (hint in childless) expect_identical(hint$path, method$path)
    } else {
      expect_length(childless, 0)
    }
    if (name == "agreement") {
      top <- yaml::read_yaml(file.path(root, "jamovi", "agreement.u.yaml"))$children
      expect_lte(sum(vapply(top, function(n) identical(n$type, "CollapseBox"), logical(1))), 10)
      expect_identical(parent_of(nodes, "nBoot"), parent_of(nodes, "bootstrapCI"))
      for (shared in c("exct", "multipleTestCorrection"))
        expect_identical(box_of(nodes, shared), "General Options", label = shared)
    }
    if (name == "psychopdaROC") {
      # 2026-12-19: metaAnalysis is in the panel again because it computes again. It pools each
      #   test variable across the levels of the group variable (independent cohorts). The
      #   2026-10-23 round removed the control because all it did then was show a refusal.
      #   It needs the group variable, and its two dependants sit beside it.
      expect_identical(find(nodes, "metaAnalysis")$node$enable, "(subGroup)")
      for (dependant in c("metaAnalysisMethod", "forestPlot")) {
        expect_identical(parent_of(nodes, dependant), parent_of(nodes, "metaAnalysis"))
        expect_identical(find(nodes, dependant)$node$enable, "(subGroup && metaAnalysis)")
      }
      opts <- yaml::read_yaml(file.path(root, "jamovi", "psychopdaROC.a.yaml"))$options
      # the two options that still do nothing stay out of the panel
      for (legacy in c("heterogeneityTest", "overrideMetaAnalysisWarning")) {
        expect_true(isTRUE(Filter(function(o) o$name == legacy, opts)[[1]]$hidden), label = legacy)
        expect_false(any(vapply(nodes, function(x) identical(x$node$name, legacy), logical(1))), label = legacy)
      }
      expect_identical(parent_of(nodes, "costratioFP"), parent_of(nodes, "method"))
    }
    if (name == "decisioncombine")
      expect_identical(box_of(nodes, "filterStatistic"), box_of(nodes, "showBarPlot"))
    if (name == "cotest") {
      display <- Filter(function(x) identical(x$node$label, "Display Options"), nodes)[[1]]$node
      expect_identical(display$type, "CollapseBox")
      expect_true(isTRUE(display$collapsed))
    }
    if (name == "nogoldstandard")
      expect_null(find(nodes, "method")$node$options)
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [LOW] PARTIAL: agreement's section headings are result Groups
#   (no empty Preformatted), iotaStandardize is hidden, and the prediction column is a named variable.
#   The test-retest separator stays.
test_that("agreement sections are Groups and the prediction rater is a variable", {
  root <- audit_source_root()
  absent <- audit_absent(root, "agreement", c("jamovi/%s.r.yaml", "jamovi/%s.a.yaml", "jamovi/%s.u.yaml"))
  if (!length(absent)) {
    items <- yaml::read_yaml(file.path(root, "jamovi", "agreement.r.yaml"))$items
    types <- vapply(items, function(i) i$type, "")
    expect_false(any(grepl("Heading$", vapply(items, function(i) i$name, ""))))
    expect_gte(sum(types == "Group"), 10)
    expect_false(any(types == "Preformatted"))
    opts <- yaml::read_yaml(file.path(root, "jamovi", "agreement.a.yaml"))$options
    opt <- function(n) Filter(function(o) o$name == n, opts)
    expect_length(opt("predictionColumn"), 0)
    expect_identical(opt("predictionRater")[[1]]$type, "Variable")
    expect_true(isTRUE(opt("iotaStandardize")[[1]]$hidden))
    ui <- paste(readLines(file.path(root, "jamovi", "agreement.u.yaml")), collapse = "\n")
    expect_false(grepl("name: iotaStandardize", ui, fixed = TRUE))
  }
  if (length(audit_loaded("agreement"))) {
    set.seed(4)
    cls <- c("A", "B", "C")
    ann <- replicate(3, sample(cls, 40, TRUE))
    d <- data.frame(P1 = factor(ann[, 1], cls), AI = factor(ann[, 2], cls), P2 = factor(ann[, 3], cls))
    # Literal arguments: the generated wrapper reads a Variable argument by NSE, so a symbol
    # passed through a helper's formals would be taken for a column name.
    first <- agreement(data = d, vars = c("AI", "P1", "P2"), multiAnnotatorConcordance = TRUE,
                       predictionRater = "AI")$advancedGroup$concordanceF1Table$asDF
    middle <- agreement(data = d, vars = c("P1", "AI", "P2"), multiAnnotatorConcordance = TRUE,
                        predictionRater = "AI")$advancedGroup$concordanceF1Table$asDF
    expect_gt(nrow(first), 0)
    expect_equal(middle$value, first$value)
    unset <- agreement(data = d, vars = c("P1", "AI", "P2"), multiAnnotatorConcordance = TRUE)
    expect_match(agreement_subanalysis_notice(unset$advancedGroup$concordanceF1Table),
                 "Select the prediction rater", fixed = TRUE)
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [LOW] PARTIAL: enhancedROC's plots follow jamovi's theme by
#   default; Classic, Modern and Clinical remain as explicit overrides.
test_that("enhancedROC plots follow the jamovi theme unless a theme is chosen", {
  root <- audit_source_root()
  absent <- audit_absent(root, "enhancedROC", "jamovi/%s.a.yaml")
  if (!length(absent)) {
    opts <- yaml::read_yaml(file.path(root, "jamovi", "enhancedROC.a.yaml"))$options
    theme <- Filter(function(o) o$name == "plotTheme", opts)[[1]]
    expect_identical(theme$default, "jamovi")
    expect_identical(theme$options[[1]]$name, "jamovi")
  }
  if (length(audit_loaded("enhancedROC"))) {
    added <- function(...) {
      a <- enhancedROCClass$new(options = enhancedROCOptions$new(...), data = data.frame(y = factor(c("a", "b"))))
      a$.__enclos_env__$private$.plotThemeFor()
    }
    expect_null(added())
    expect_null(added(plotTheme = "jamovi"))
    for (choice in c("classic", "modern", "clinical"))
      expect_s3_class(added(plotTheme = choice), "theme")
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [LOW] DONE: one label convention - variable boxes and headings in
#   Title Case, controls and list items in sentence case - one name per statistic, no two different
#   options with one title, and a percent box that says so.
test_that("labels follow one convention and name each thing once", {
  root <- audit_source_root()
  analyses <- c("decision", "decisioncalculator", "decisioncombine", "decisioncompare", "decisioncurve",
                "enhancedROC", "psychopdaROC", "agreement", "kappaSizeCI", "kappaSizeFixedN",
                "kappaSizePower", "sequentialtests", "cotest", "nogoldstandard", "lassologistic")
  absent <- audit_absent(root, analyses, c("jamovi/%s.a.yaml", "jamovi/%s.u.yaml", "jamovi/%s.r.yaml"))
  small <- c("a", "an", "and", "as", "at", "by", "for", "from", "in", "of", "on", "or", "per", "the",
             "to", "via", "vs", "with", "is", "e.g.")
  nodes <- function(x) {
    if (!is.list(x)) return(list())
    c(if (!is.null(x$type)) list(x), unlist(lapply(x, nodes), recursive = FALSE))
  }
  read <- function(name, kind) yaml::read_yaml(file.path(root, "jamovi", sprintf("%s.%s.yaml", name, kind)))
  for (name in setdiff(analyses, absent)) {
    boxes <- Filter(function(n) identical(n$type, "TargetLayoutBox") && is.character(n$label),
                    nodes(read(name, "u")$children))
    for (b in boxes) {
      words <- regmatches(b$label, gregexpr("[A-Za-z][A-Za-z.'-]*", b$label))[[1]]
      lower <- words[substr(words, 1, 1) %in% letters & !(words %in% small)]
      expect_length(lower, 0)
    }
    yaml_text <- paste(unlist(lapply(file.path(root, "jamovi", paste0(name, c(".a.yaml", ".r.yaml", ".u.yaml"))),
                                     readLines)), collapse = "\n")
    expect_false(grepl("title: ['\"]?Youden [Ii]ndex", yaml_text), label = paste(name, "Youden"))
  }
  # Two different things that shared one title (parallel controls under their own headings may).
  title_of <- function(name, option) Filter(function(o) o$name == option, read(name, "a")$options)[[1]]$title
  if (!("decisioncompare" %in% absent))
    expect_false(identical(title_of("decisioncompare", "pp"), title_of("decisioncompare", "pprob")))
  if (!("agreement" %in% absent))
    expect_false(identical(title_of("agreement", "bootstrap"), title_of("agreement", "bootstrapCI")))
  ci <- vapply(intersect(c("decision", "decisioncalculator", "decisioncompare"), setdiff(analyses, absent)),
               function(name) Filter(function(o) o$name == "ci", read(name, "a")$options)[[1]]$title, "")
  expect_length(unique(ci), 1)
  if (!("agreement" %in% absent)) {
    percent <- Filter(function(n) identical(n$name, "tdiCoverage") || identical(n$name, "simpleThreshold"),
                      nodes(read("agreement", "u")$children))
    expect_length(percent, 2)
    for (n in percent) expect_identical(n$suffix, "%")
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [LOW] DONE: agreement's sample-size values are numbers in a
#   number column, so the user's number format applies; the metric is named in its parameter cell.
test_that("agreement's sample-size table holds numbers, not formatted text", {
  root <- audit_source_root()
  absent <- audit_absent(root, "agreement", "jamovi/%s.r.yaml")
  if (!length(absent)) {
    items <- yaml::read_yaml(file.path(root, "jamovi", "agreement.r.yaml"))$items
    flat <- unlist(lapply(items, function(i) if (identical(i$type, "Group")) i$items else list(i)), recursive = FALSE)
    table <- Filter(function(i) identical(i$name, "agreementSampleSizeTable"), flat)[[1]]
    value <- Filter(function(c) c$name == "value", table$columns)[[1]]
    expect_identical(value$type, "number")
  }
  if (length(audit_loaded("agreement"))) {
    d <- data.frame(A = factor(rep(c("x", "y"), 10)), B = factor(rep(c("x", "y", "y", "x"), 5)))
    df <- agreement(data = d, vars = c("A", "B"), agreementSampleSize = TRUE, ssMetric = "kappa",
                    ssKappaNull = 0.4, ssKappaAlt = 0.7, ssNRaters = 2)$pairedAgreementGroup$agreementSampleSizeTable$asDF
    expect_true(is.numeric(df$value))
    rows <- stats::setNames(df$value, c("metric", "n_required", "n_raters", "n_cat", "kappa_null",
                                        "kappa_alt", "alpha", "power", "total_reads"))
    expect_equal(rows[["kappa_null"]], 0.4)
    expect_equal(rows[["total_reads"]], rows[["n_required"]] * 2)
    expect_match(df$parameter[1], "Agreement metric: Cohen's", fixed = TRUE)
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-10-23 meddecide [INFO] DONE (the enhancedROC TODO): a table cell is parsed as HTML,
#   so a predictor named "<LOD flag" reached 18 tables as a blank. Each name cell is .rocLabel()-safe.
test_that("enhancedROC shows a predictor whose name starts with < in its table cells", {
  skip_if(!length(audit_loaded("enhancedROC")), "enhancedROC not loaded")
  set.seed(2)
  y <- factor(rep(c("neg", "pos"), each = 60), levels = c("neg", "pos"))
  lod <- "<LOD flag"
  d <- data.frame(y = y, a = rnorm(120, ifelse(y == "pos", 1.2, 0)), b = rnorm(120, ifelse(y == "pos", 0.5, 0)))
  names(d)[2] <- lod
  a <- enhancedROCClass$new(options = enhancedROCOptions$new(outcome = "y", positiveClass = "pos",
                                                             predictors = c(lod, "b"),
                                                             analysisType = "comparative",
                                                             pairwiseComparisons = TRUE),
                            data = d)
  suppressWarnings(a$run())
  r <- a$results$results
  shown <- "< LOD flag"
  expect_true(shown %in% r$aucSummary$asDF$predictor)
  expect_false(lod %in% r$aucSummary$asDF$predictor)
  expect_true(shown %in% c(r$rocComparisons$asDF$predictor1, r$rocComparisons$asDF$predictor2))
})

# library-audit 2026-10-23 meddecide [INFO] DONE (decisioncalculator palette note): the three Fagan
#   nomograms follow jamovi's palette by default and name their lines in a legend; "classic" keeps
#   red for positive and blue for negative.
test_that("Fagan nomogram lines follow the jamovi palette and carry a legend", {
  wanted <- c("decision", "decisioncalculator", "cotest")
  loaded <- audit_loaded(wanted)
  skip_if(!length(loaded), "none of the Fagan analyses is loaded")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  d <- data.frame(g = factor(rep(c("D", "H"), c(40, 60))),
                  t = factor(c(rep(c("P", "N"), c(30, 10)), rep(c("P", "N"), c(12, 48)))))
  build <- function(name, colors) {
    opts <- switch(name,
      decision = decisionOptions$new(gold = "g", goldPositive = "D", newtest = "t", testPositive = "P",
                                     fagan = TRUE, faganColors = colors),
      decisioncalculator = decisioncalculatorOptions$new(TP = 30, FP = 12, TN = 48, FN = 10,
                                                         fagan = TRUE, faganColors = colors),
      cotest = cotestOptions$new(fagan = TRUE, faganColors = colors))
    a <- get(paste0(name, "Class"))$new(options = opts, data = if (name == "decision") d else data.frame())
    suppressWarnings(suppressMessages(a$run()))
    a$results$plot1$saveAs(tempfile(fileext = ".png"))
    p <- ggplot2::last_plot()
    list(colours = unique(ggplot2::layer_data(p, 1)$colour), legend = p$theme$legend.position)
  }
  global <- unname(jmvcore::colorPalette(2, "jmv", type = "color"))
  for (name in loaded) {
    follow <- build(name, "jamovi")
    expect_setequal(follow$colours, global)
    expect_identical(follow$legend, "bottom")
    expect_setequal(build(name, "classic")$colours, c("red", "blue"))
  }
})

# library-audit 2026-10-23 meddecide [INFO] DONE (decisioncombine wording note): when the reference
#   was obtained only after a positive test, the caution keeps sensitivity, specificity and the
#   pooled rows' predictive values, and exempts an exact result pattern's predictive values.
test_that("decisioncombine's verification caution exempts exact result patterns", {
  skip_if(!length(audit_loaded("decisioncombine")), "decisioncombine not loaded")
  set.seed(3)
  n <- 240
  t1 <- factor(sample(c("pos", "neg"), n, TRUE), c("pos", "neg"))
  t2 <- factor(sample(c("pos", "neg"), n, TRUE), c("pos", "neg"))
  gold <- factor(ifelse(runif(n) < ifelse(t1 == "pos" | t2 == "pos", 0.6, 0.1), "D", "N"), c("D", "N"))
  gold[t1 == "neg" & t2 == "neg" & runif(n) < 0.9] <- NA   # verified mostly after a positive test
  a <- decisioncombineClass$new(options = decisioncombineOptions$new(
    gold = "gold", goldPositive = "D", test1 = "t1", test1Positive = "pos", test2 = "t2",
    test2Positive = "pos", test3 = NULL, test3Positive = NULL), data = data.frame(gold, t1, t2))
  suppressWarnings(suppressMessages(a$run()))
  html <- .native_notice_text(a$results)
  expect_match(html, "predictive values of an exact result pattern", fixed = TRUE)
  expect_false(grepl("specificity and the predictive values can all be biased", html, fixed = TRUE))
})

# library-audit 2026-10-23 meddecide [INFO] DONE (cotest preset-name note): a worked example's test
#   names are shown translated even though events.js fills the boxes in English; a name the user
#   typed still wins.
test_that("cotest shows a worked example's test names translated, unless the user typed one", {
  skip_if(!length(audit_loaded("cotest")), "cotest not loaded")
  turkish <- list(locale_data = list(messages = list(
    `Rectal examination` = list("Rektal muayene"), PSA = list("PSA"))))
  cells <- function(test1_name, test2_name, translate) {
    a <- cotestClass$new(options = cotestOptions$new(preset = "psa_dre", test1_name = test1_name,
                                                     test2_name = test2_name), data = data.frame())
    if (translate) {
      options <- a$options   # an active binding: assign through the object, not through a$options
      options$.__enclos_env__$private$.translator <- jmvcore:::Translator$new(turkish)
    }
    suppressWarnings(suppressMessages(a$run()))
    tables <- Filter(function(x) inherits(x, "Table"), a$results$items)
    unlist(lapply(tables, function(t) Filter(is.character, as.list(t$asDF))))
  }
  # What the panel writes into the boxes for this example, in English.
  expect_true("Rektal muayene" %in% cells("PSA", "Rectal examination", translate = TRUE))
  expect_false("Rectal examination" %in% cells("PSA", "Rectal examination", translate = TRUE))
  expect_true("Rectal examination" %in% cells("PSA", "Rectal examination", translate = FALSE))
  # A name the user typed is kept as typed.
  expect_true("DRE" %in% cells("PSA", "DRE", translate = TRUE))
})

# release-gate advisory 2026-12-18 (untranslated sentences, review guide section 9): a sentence is one
#   translatable string. Three agreement panels held the first half of ~25 sentences in .() and the
#   rest as a bare literal, so a Turkish reader got half a sentence and a translator could not
#   reorder it. The check marks every translated string and asserts no English prose is left
#   outside the marks; published citations are the one thing that stays as written.
audit_mark_translations <- function(analysis) {
  options <- analysis$options   # an active binding: assign through the object
  options$.__enclos_env__$private$.translator <-
    list(translate = function(text, n = 1) paste0("~~", text, "~~"))
  analysis
}
audit_unmarked_prose <- function(html) {
  html <- gsub('<p style="font-size: 0.9em;">.*?</p>', " ", html, perl = TRUE)   # references
  text <- gsub("<[^>]+>", " ", gsub("~~[^~]*~~", " ", html))
  regmatches(text, gregexpr("[A-Za-z][A-Za-z'/-]*( [A-Za-z(][A-Za-z'/().,;:-]*){3,}", text))[[1]]
}

test_that("agreement's explanation panels, weight guide and level table leave no English outside the translator", {
  skip_if(!length(audit_loaded("agreement")), "agreement not loaded")
  set.seed(3)
  grades <- c("G1", "G2", "G3")
  truth <- sample(grades, 60, TRUE)
  second <- truth; second[1:12] <- rev(truth)[1:12]
  ratings <- data.frame(r1 = factor(truth, grades, ordered = TRUE), r2 = factor(second, grades, ordered = TRUE),
                        m1 = rnorm(60, 50, 10))
  ratings$m2 <- ratings$m1 + rnorm(60, 0, 3)
  run <- function(...) {
    a <- audit_mark_translations(agreementClass$new(options = agreementOptions$new(...), data = ratings))
    suppressWarnings(suppressMessages(a$run()))
    a
  }
  cat_run <- run(vars = c("r1", "r2"), specificAgreement = TRUE, showSpecificAgreementGuide = TRUE,
                 agreementHeatmap = TRUE, showAgreementHeatmapGuide = TRUE, showLevelInfo = TRUE)
  num_run <- run(vars = c("m1", "m2"), tdi = TRUE, showTDIGuide = TRUE)
  find <- function(a, name) {
    hit <- NULL
    walk <- function(el) {
      if (identical(el$name, name)) hit <<- el
      else if (inherits(el, "Group")) for (item in el$items) walk(item)
    }
    walk(a$results)
    hit
  }
  for (panel in list(find(cat_run, "specificAgreementExplanation"), find(cat_run, "agreementHeatmapExplanation"),
                     find(num_run, "tdiExplanation"))) {
    expect_true(nzchar(panel$content), info = panel$name)
    expect_identical(audit_unmarked_prose(panel$content), character(0), info = panel$name)
    # the citations are still there, unmarked
    expect_match(panel$content, "<em>[A-Za-z .]+</em> [0-9]{4}", info = panel$name)
  }
  private <- cat_run$.__enclos_env__$private
  for (weights in c("equal", "squared"))
    expect_identical(audit_unmarked_prose(private$.createWeightedKappaGuide(weights)), character(0), info = weights)
  levels <- find(cat_run, "levelInfoTable")$asDF
  expect_true(all(startsWith(as.character(levels$data_type), "~~")))
  expect_true(all(startsWith(as.character(levels$note), "~~")))
  # the cell used to start with a stray space
  english <- agreementClass$new(options = agreementOptions$new(vars = c("r1", "r2"), showLevelInfo = TRUE), data = ratings)
  suppressWarnings(suppressMessages(english$run()))
  expect_identical(unique(as.character(find(english, "levelInfoTable")$asDF$note)), "Suitable for weighted kappa")
})

# Same advisory, helpers outside the R6 class: a file-level function cannot call .() (it has no
#   `self`), so psychopdaROC's NRI/IDI cautions and enhancedROC's data check reached the table notes
#   and the error notice in English. They take the analysis's translator as an argument now.
test_that("file-level helpers of psychopdaROC and enhancedROC speak through the analysis's translator", {
  skip_if(!length(audit_loaded(c("psychopdaROC", "enhancedROC"))) == 2, "psychopdaROC / enhancedROC not loaded")
  mark <- function(text, n = 1) paste0("~~", text, "~~")
  set.seed(5)
  outcome <- rep(0:1, each = 30)
  new <- rnorm(60, outcome); old <- rnorm(60, outcome * 0.5)
  cautions <- character(0)
  withCallingHandlers(
    bootstrapIDI(new, old, outcome, n_boot = 20, translate = mark),
    warning = function(w) { cautions <<- c(cautions, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_true("~~Low number of bootstrap iterations may produce unreliable results~~" %in% cautions)
  expect_error(bootstrapNRI(new, old, c(outcome[-1], 2), translate = mark), "^~~Actual values must be binary")
  # untranslated for a direct R caller, as before
  expect_error(bootstrapNRI(new, old, c(outcome[-1], 2)), "^Actual values must be binary")

  checked <- validate_clinical_data(data.frame(), required_vars = "marker", translate = mark)
  expect_false(checked$valid)
  expect_true(all(startsWith(checked$errors, "~~")))
  expect_identical(validate_clinical_data(data.frame())$errors[1], "Data contains no observations")

  roc <- data.frame(d = factor(ifelse(outcome == 1, "D", "H")), a = new, b = old)
  empty <- audit_mark_translations(enhancedROCClass$new(
    options = enhancedROCOptions$new(outcome = "d", positiveClass = "D", validationNegative = "H", predictors = "a"),
    data = roc[0, ]))
  shown <- tryCatch({ suppressWarnings(empty$run()); "no error" }, error = conditionMessage)
  expect_match(shown, "~~Data contains no observations~~", fixed = TRUE)
  # a frozen-evaluation message the lookup did not know came through in English
  frozen <- audit_mark_translations(enhancedROCClass$new(
    options = enhancedROCOptions$new(outcome = "d", predictors = "a"), data = roc))$.__enclos_env__$private$.frozenError
  expect_identical(frozen("Scores must be numeric."), "~~Scores must be numeric.~~")
  expect_identical(frozen("Cluster IDs must be complete."), "~~Cluster IDs must be complete.~~")
  expect_identical(frozen("not one of the fixed messages"), "not one of the fixed messages")

  titled <- audit_mark_translations(psychopdaROCClass$new(
    options = psychopdaROCOptions$new(dependentVars = c("a", "b"), classVar = "d", positiveClass = "D",
                                      negativeClass = "H", showCriterionPlot = TRUE, showPrevalencePlot = TRUE),
    data = roc))
  suppressWarnings(suppressMessages(titled$run()))
  expect_identical(titled$results$criterionPlot$get(key = "a")$title, "~~Sensitivity and Specificity vs. Threshold: a~~")
  expect_identical(titled$results$prevalencePlot$get(key = "b")$title, "~~Predictive Values vs. Prevalence: b~~")
})

# Same advisory: citations are not translated, so each list lives in a method of its own that says
#   so, and the gate keeps reading the prose around it. The latent-class log line is translated.
test_that("nogoldstandard keeps its citations as published and translates the latent-class log line", {
  skip_if(!length(audit_loaded("nogoldstandard")), "nogoldstandard not loaded")
  set.seed(9)
  latent <- rbinom(120, 1, .35)
  result <- function(se, sp) factor(ifelse(rbinom(120, 1, ifelse(latent == 1, se, 1 - sp)) == 1, "pos", "neg"), c("neg", "pos"))
  tests <- data.frame(t1 = result(.9, .9), t2 = result(.85, .92), t3 = result(.8, .95))
  a <- audit_mark_translations(nogoldstandardClass$new(
    options = nogoldstandardOptions$new(test1 = "t1", test1Positive = "pos", test2 = "t2", test2Positive = "pos",
                                        test3 = "t3", test3Positive = "pos", method = "latent_class",
                                        verbose = TRUE, showMethodGuide = TRUE),
    data = tests))
  suppressWarnings(suppressMessages(a$run()))
  private <- a$.__enclos_env__$private
  expect_length(private$.methodCitations("latent_class"), 4)
  expect_identical(private$.methodCitations("all_positive"), character(0))
  expect_match(private$.getMethodSpecificContent()$references, "<li>Linzer DA, Lewis JB. poLCA", fixed = TRUE)
  expect_match(a$results$diagnostics$content, "LCA             : ~~[0-9]+ random start\\(s\\) used of [0-9]+ allowed")
})

# library-audit 2026-12-29 meddecide [HIGH] DONE: every DeLong number sits in a Table cell; no printed console text
#   (number format, Copy, Copy Latex, screen readers). The AUCs are the paired ones, not aucSummaryTable's.
test_that("psychopdaROC shows the paired AUCs, their SEs and the overall DeLong test as tables", {
  audit_skip_unloaded("psychopdaROC")
  skip_if_not_installed("pROC")
  set.seed(1229)
  y <- rep(0:1, each = 40)
  d <- data.frame(status = factor(ifelse(y == 1, "case", "control")), site = factor(rep(c("s1", "s2"), 40)),
                  a = rnorm(80, y), b = rnorm(80, y * 0.6), c = rnorm(80, y * 0.2))
  d$b[c(1:6, 41:43)] <- NA
  vars <- c("a", "b", "c")
  make <- function(data = d, ...) psychopdaROCClass$new(
    options = psychopdaROCOptions$new(dependentVars = vars, classVar = "status", positiveClass = "case",
                                      negativeClass = "control", delongTest = TRUE, run = TRUE, ...), data = data)
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  shown <- function(a) { quiet(a$run()); a$results }

  r <- shown(make())
  kinds <- vapply(r$items, function(item) class(item)[1], "")
  expect_false("Preformatted" %in% kinds)

  # independent oracle: pROC on the complete rows only
  complete <- d[stats::complete.cases(d[vars]), ]
  rocs <- lapply(vars, function(v) pROC::roc(complete$status, complete[[v]], levels = c("control", "case"),
                                             direction = "<", quiet = TRUE))
  auc <- vapply(rocs, function(x) as.numeric(pROC::auc(x)), 0)
  paired <- r$delongAUCTable$asDF
  expect_equal(paired$auc, auc, tolerance = 1e-12)
  expect_equal(paired$se, vapply(rocs, function(x) sqrt(pROC::var(x)), 0), tolerance = 1e-12)
  expect_equal(unique(paired$positive), sum(complete$status == "case"))
  expect_equal(unique(paired$negative), sum(complete$status == "control"))
  # why these are not a column of aucSummaryTable: that table uses each marker's own complete rows
  expect_false(isTRUE(all.equal(paired$auc, r$aucSummaryTable$asDF$auc)))

  S <- outer(1:3, 1:3, Vectorize(function(i, j)
    if (i == j) pROC::var(rocs[[i]]) else pROC::cov(rocs[[i]], rocs[[j]])))
  L <- rbind(c(1, -1, 0), c(1, 0, -1))
  chisq <- drop(t(L %*% auc) %*% solve(L %*% S %*% t(L)) %*% (L %*% auc))
  overall <- r$delongOverallTable$asDF
  expect_equal(overall$chisq, chisq, tolerance = 1e-8)
  expect_equal(overall$df, 2)
  expect_equal(overall$p, stats::pchisq(chisq, 2, lower.tail = FALSE), tolerance = 1e-8)
  expect_equal(r$delongComparisonTable$asDF$correlation, stats::cov2cor(S)[cbind(c(1, 1, 2), c(2, 3, 3))],
               tolerance = 1e-10)

  # rows come from the options, before any data is read (.init() sees a zero-row frame in jamovi)
  for (group in list(NULL, "site")) {
    a <- make(d[0, ], subGroup = group)
    a$init()
    expect_equal(a$results$delongAUCTable$rowCount, if (is.null(group)) 3 else 6)
    expect_equal(a$results$delongOverallTable$rowCount, if (is.null(group)) 1 else 2)
  }

  # a level whose markers share only one case keeps its rows: counts, blank statistics (never NaN), the reason
  thin <- d
  cases <- which(thin$status == "case" & thin$site == "s2")
  thin$b[cases[1:9]] <- NA
  thin$a[cases[11:20]] <- NA
  g <- shown(make(thin, subGroup = "site"))
  tab <- g$delongAUCTable
  expect_equal(tab$rowCount, 6)
  row <- tab$rowKeys[[which(tab$asDF$group == "s2")[1]]]
  expect_equal(tab$getCell(rowKey = row, col = "positive")$value, 1)
  expect_identical(tab$getCell(rowKey = row, col = "auc")$value, "")
  expect_identical(g$delongOverallTable$getCell(rowKey = "s2", col = "p")$value, "")
  expect_match(tab$notes[["subgroup_skipped"]]$note, "s2 (1 positive", fixed = TRUE)
  # a numeric NA cell is drawn as "NaN"
  for (item in list(tab, g$delongOverallTable)) for (key in item$rowKeys) for (col in names(item$columns)) {
    value <- item$getCell(rowKey = key, col = col)$value
    expect_false(is.numeric(value) && is.na(value), info = paste(key, col))
  }

  # identical markers: the overall test is blank and says so
  same <- transform(d, b = a, c = a)
  s <- shown(make(same))$delongOverallTable
  expect_identical(s$getCell(rowKey = "all", col = "p")$value, "")
  expect_match(s$notes[["unavailable"]]$note, "Overall test: unavailable", fixed = TRUE)
})

# library-audit 2026-12-29 meddecide [MEDIUM] DONE: each kappa planner puts its answer in a Table cell, and the
#   kappaSize package's own English printout waits for showSummary.
test_that("the kappa planners answer in a table, with the package printout on request", {
  wanted <- c("kappaSizePower", "kappaSizeCI", "kappaSizeFixedN")
  loaded <- audit_loaded(wanted)
  run <- function(analysis, ...) {
    a <- get(paste0(analysis, "Class"))$new(options = get(paste0(analysis, "Options"))$new(...), data = data.frame())
    a$init(); a$run(); a$results
  }
  cell <- function(r, col) r$resultTable$getCell(rowNo = 1, col)$value
  if ("kappaSizePower" %in% loaded) {
    # Hand calculation: cells .574/.252/.174 against .616/.168/.216, Sigma .0412111, lambda 7.8489 -> 190.46
    r <- run("kappaSizePower", outcome = "2", kappa0 = 0.4, kappa1 = 0.6, props = "0.3", raters = "2")
    expect_equal(cell(r, "n"), 191)
    expect_identical(cell(r, "props"), "0.3, 0.7")
    expect_false(r$resultTable$getColumn("n_sim")$visible)
    expect_false(r$text1$visible || r$text_summary$visible)
    expect_identical(c(r$text1$content, r$text_summary$content), c("", ""))
    on <- run("kappaSizePower", outcome = "2", kappa0 = 0.4, kappa1 = 0.6, props = "0.3", raters = "2",
              showSummary = TRUE)
    expect_true(on$text1$visible && on$text_summary$visible)
    expect_match(on$text1$content, "191 subjects", fixed = TRUE)
    # Six raters and a 5 in 100 finding: the simulation asks for more than the formula, and says so in a cell.
    s <- run("kappaSizePower", outcome = "2", kappa0 = 0.4, kappa1 = 0.6, props = "0.05", raters = "6")
    expect_true(s$resultTable$getColumn("n_sim")$visible)
    expect_gt(cell(s, "n_sim"), cell(s, "n"))
  }
  if ("kappaSizeCI" %in% loaded) {
    r <- run("kappaSizeCI", outcome = "2", kappa0 = 0.6, kappaL = 0.4, kappaU = 0.8, props = "0.3, 0.7", raters = "2")
    expect_match(r$text1$content, paste0("\\b", cell(r, "n"), "\\b"))
    expect_true(r$resultTable$getColumn("kappaU")$visible)
    one <- run("kappaSizeCI", outcome = "2", kappa0 = 0.6, kappaL = 0.4, props = "0.3, 0.7", raters = "2",
               citype = "one_sided")
    expect_false(one$resultTable$getColumn("kappaU")$visible)
    expect_identical(cell(one, "kappaU"), "")
  }
  if ("kappaSizeFixedN" %in% loaded) {
    r <- run("kappaSizeFixedN", outcome = "2", kappa0 = 0.6, props = "0.3, 0.7", raters = "2", n = 100)
    # Same figure as the sentence, which rounds the limit down.
    expect_match(r$text1$content, as.character(cell(r, "lower")), fixed = TRUE)
    expect_lt(cell(r, "lower"), 0.6)
  }
  audit_skip_absent(setdiff(wanted, loaded), audit_source_root())
})

# library-audit 2026-12-29 meddecide [LOW] DONE: the calculators' caveats are native notices, not boxed Html.
test_that("no kappa planner draws a boxed note in its method panel", {
  wanted <- c("kappaSizePower", "kappaSizeCI", "kappaSizeFixedN")
  loaded <- audit_loaded(wanted)
  for (name in loaded) {
    opts <- get(paste0(name, "Options"))$new(props = "0.3, 0.7")
    a <- get(paste0(name, "Class"))$new(options = opts, data = data.frame())
    a$init(); a$run()
    html <- a$results$methodology$content
    expect_false(grepl("border-left|background|Note:", html), label = paste(name, "boxed note"))
    if (name != "kappaSizePower")
      expect_true(any(grepl("This is a planning expectation, not a guarantee.",
                            vapply(Filter(function(i) inherits(i, "Notice") && i$visible, a$results$items),
                                   function(i) i$content, ""), fixed = TRUE)), label = paste(name, "notice"))
  }
  audit_skip_absent(setdiff(wanted, loaded), audit_source_root())
})

# library-audit 2026-12-29 meddecide [MEDIUM] DONE: tables with one row per test (or pair, or test by subgroup
#   level) have those rows after .init(); .run() fills them, and a row it cannot compute keeps its
#   place with a footnote.
test_that("psychopdaROC lays its per-test rows in .init() and explains the ones it cannot fill", {
  if (!"psychopdaROC" %in% audit_loaded("psychopdaROC")) audit_skip_absent("psychopdaROC", audit_source_root())
  set.seed(7)
  d <- data.frame(y = factor(rep(c("pos", "neg"), each = 24)), g = factor(rep(c("A", "B"), 24), levels = c("A", "B", "unused")))
  d$a <- (d$y == "pos") + rnorm(48); d$b <- .5 * (d$y == "pos") + rnorm(48)
  # c overlaps a in one positive case only, so the pairs with c cannot be computed
  d$c <- d$a + rnorm(48); d$c[1:23] <- NA; d$a[24] <- d$a[24]; d$a[c(24)] <- NA; d$c[1:2] <- c(.4, .6); d$a[1] <- NA
  tables <- c("aucSummaryTable", "clinicalInterpretationTable", "fixedSensSpecTable", "partialAUCTable",
    "bootstrapCITable", "rocComparisonTable", "delongComparisonTable", "effectSizeTable", "powerAnalysisTable",
    "bayesianROCTable", "clinicalUtilityTable", "decisionCurveTable", "idiTable", "nriTable")
  args <- list(dependentVars = c("a", "b", "c"), classVar = "y", positiveClass = "pos", negativeClass = "neg", run = TRUE,
    showExplanations = TRUE, fixedSensSpecAnalysis = TRUE, partialAUC = TRUE, bootstrapCI = TRUE, bootstrapReps = 100,
    compareClassifiers = TRUE, effectSizeAnalysis = TRUE, powerAnalysis = TRUE, bayesianAnalysis = TRUE,
    clinicalUtilityAnalysis = TRUE, calculateIDI = TRUE, calculateNRI = TRUE, idiNriBootRuns = 100)
  build <- function(...) psychopdaROCClass$new(data = d,
    options = do.call(psychopdaROCOptions$new, utils::modifyList(args, list(...))))
  keys <- function(a) lapply(stats::setNames(tables, tables), function(n) unlist(a$results[[n]]$rowKeys))

  a <- build(); a$init(); before <- keys(a)
  expect_length(before$aucSummaryTable, 3)
  expect_length(before$bootstrapCITable, 12)
  expect_length(before$effectSizeTable, 3)
  expect_length(before$idiTable, 2)
  suppressWarnings(a$run())
  expect_identical(keys(a), before)
  # a and c share one positive case: the pair keeps its row, blank, with the reason as a footnote
  row <- a$results$effectSizeTable$getCell(rowKey = "pair_1_3", "cohens_d")$value
  expect_identical(row, "")
  expect_match(paste(a$results$effectSizeTable$getCell(rowKey = "pair_1_3", "comparison")$footnotes, collapse = " "),
    "fewer than two cases")
  expect_true(is.numeric(a$results$effectSizeTable$getCell(rowKey = "pair_1_2", "cohens_d")$value))

  # Test by subgroup level, from the factor's levels; a level nobody has keeps a footnoted row.
  s <- build(dependentVars = c("a", "b"), subGroup = "g", delongTest = TRUE); s$init(); before <- keys(s)
  expect_identical(before$aucSummaryTable,
    c("a ::: A", "b ::: A", "a ::: B", "b ::: B", "a ::: unused", "b ::: unused"))
  expect_length(before$delongComparisonTable, 3)
  suppressWarnings(s$run())
  expect_identical(keys(s), before)
  auc <- s$results$aucSummaryTable
  expect_true(is.numeric(auc$getCell(rowKey = "a ::: B", "auc")$value))
  expect_identical(auc$getCell(rowKey = "a ::: unused", "auc")$value, "")
  expect_match(paste(auc$getCell(rowKey = "a ::: unused", "variable")$footnotes, collapse = " "), "no analyzed observations")
  # no numeric NA, which jamovi prints as NaN
  for (n in tables) for (col in s$results[[n]]$columns) for (cell in col$cells)
    expect_false(is.double(cell$value) && is.na(cell$value), label = paste(n, col$name))
})

# library-audit 2026-12-29 meddecide [MEDIUM] DONE: validation comes before any clearing, so a refused run
#   leaves the previous results in place for jamovi to grey.
test_that("a refused psychopdaROC run leaves the previous results untouched", {
  if (!"psychopdaROC" %in% audit_loaded("psychopdaROC")) audit_skip_absent("psychopdaROC", audit_source_root())
  set.seed(8)
  d <- data.frame(y = factor(rep(c("pos", "neg"), each = 20)), thin = factor(c("L", rep("K", 39))), id = rep(1:20, 2))
  d$a <- (d$y == "pos") + rnorm(40); d$b <- rnorm(40)
  a <- psychopdaROCClass$new(data = d, options = psychopdaROCOptions$new(dependentVars = c("a", "b"), classVar = "y",
    positiveClass = "pos", negativeClass = "neg", run = TRUE, delongTest = TRUE, plotROC = TRUE))
  a$init(); suppressWarnings(a$run())
  snapshot <- function() list(auc = a$results$aucSummaryTable$asDF, delong = a$results$delongComparisonTable$asDF,
    keys = a$results$plotROC$itemKeys, plot = a$results$plotROC$get(key = "a")$state,
    results = a$results$resultsTable$get(key = "a")$asDF, summary = a$results$runSummary$content)
  before <- snapshot()
  expect_gt(length(unlist(before$plot)), 2)
  refuse <- function(...) {
    o <- a$options; vals <- list(...); env <- o$.__enclos_env__$private$.env; old <- mget(names(vals), envir = env)
    for (n in names(vals)) { opt <- o$option(n); opt$value <- vals[[n]]; assign(n, vals[[n]], envir = env) }
    on.exit(for (n in names(old)) { opt <- o$option(n); opt$value <- old[[n]]; assign(n, old[[n]], envir = env) })
    p <- a$.__enclos_env__$private; p$.data <- d   # the first run kept only its own columns
    p$.run()
  }
  expect_error(refuse(positiveClass = "neg"), "different observed levels")
  expect_identical(snapshot(), before)
  expect_error(refuse(partialAUC = TRUE, partialAUCfrom = .9, partialAUCto = .5), "smaller than the To value")
  expect_identical(snapshot(), before)
  expect_error(refuse(patientID = "id"), "conflicting outcome levels")
  expect_identical(snapshot(), before)
  expect_error(refuse(subGroup = "thin"), "Subgroup L")
  expect_identical(snapshot(), before)
})

# library-audit 2026-12-29 meddecide [LOW] DONE: each psychopdaROC status message is said once, natively.
test_that("psychopdaROC says 'choose classes' and 'previous run' once, as notices", {
  if (!"psychopdaROC" %in% audit_loaded("psychopdaROC")) audit_skip_absent("psychopdaROC", audit_source_root())
  d <- data.frame(y = factor(rep(c("p", "n"), each = 12)), a = c(1:12, 5:16))
  shown <- function(a) Filter(function(i) inherits(i, "Notice") && i$visible, a$results$items)
  text <- function(a) c(a$results$runSummary$content, unlist(a$results$outcomeCoding$notes))
  a <- psychopdaROCClass$new(data = d, options = psychopdaROCOptions$new(dependentVars = "a", classVar = "y",
    positiveClass = NULL, negativeClass = NULL))
  a$init(); a$run()
  expect_equal(sum(grepl("Positive Class and Negative Class", vapply(shown(a), function(n) n$content, ""))), 1)
  expect_false(any(grepl("[Cc]hoose", unlist(text(a)))))
  g <- psychopdaROCClass$new(data = d, options = psychopdaROCOptions$new(dependentVars = "a", classVar = "y",
    positiveClass = "p", negativeClass = "n", manualRun = TRUE, run = FALSE))
  g$init(); g$run()
  stale <- Filter(function(n) grepl("previous run", n$content), shown(g))
  expect_length(stale, 1)
  expect_identical(stale[[1]]$.__enclos_env__$private$.type, jmvcore::NoticeType$WARNING)
  expect_false(any(grepl("previous run", unlist(text(g)))))
})

# library-audit 2026-12-29 meddecide: enhancedROC (F3, F4, F6, F8, F12, F13).
audit_roc_1229 <- function(..., run = TRUE, data = NULL) {
  if (is.null(data)) {
    set.seed(1)
    y <- factor(rep(c("neg", "pos"), c(60, 40)))
    data <- data.frame(y = y, m1 = round(rnorm(100) + 1.2 * (y == "pos"), 2), m2 = round(rnorm(100) + 0.6 * (y == "pos"), 2),
                       k = 5, g = factor(rep(c("A", "B", "C", "A"), 25)))
  }
  package <- if (file.exists(testthat::test_path("..", "..", "DESCRIPTION")))
    read.dcf(testthat::test_path("..", "..", "DESCRIPTION"), fields = "Package")[[1L]] else testthat::testing_package()
  ns <- asNamespace(package)
  args <- utils::modifyList(list(outcome = "y", positiveClass = "pos", validationNegative = NULL, showTableNotes = TRUE), list(...), keep.null = TRUE)
  a <- get("enhancedROCClass", ns, inherits = FALSE)$new(
    options = do.call(get("enhancedROCOptions", ns, inherits = FALSE)$new, args), data = data)
  if (run) suppressWarnings(suppressMessages(utils::capture.output(a$run()))) else a$init()
  a
}
# Every option-driven table on; a shown table's rows depend on the options alone.
audit_roc_tables_1229 <- list(cutoffTable = FALSE, clinicalMetrics = TRUE, partialAuc = TRUE, crocAnalysis = TRUE, convexHull = TRUE,
  detectImbalance = TRUE, calibrationAnalysis = TRUE, calibrationMetrics = TRUE, brierScore = TRUE, hosmerLemeshow = TRUE,
  comprehensive_output = TRUE, clinicalImpact = TRUE, decisionImpactTable = TRUE, impactCutoffs = "0.3,0.5", prevalenceScenarios = "0.05",
  analysisType = "comparative", pairwiseComparisons = TRUE, showMetricsDiff = TRUE, statisticalComparison = TRUE)
audit_roc_shown_1229 <- function(a) Filter(function(i) inherits(i, "Table") && isTRUE(i$visible), a$results$results$items)

test_that("enhancedROC lays every option-driven row in .init(), and .run() fills those rows in place", {
  audit_skip_unloaded("enhancedROC")
  args <- c(list(predictors = c("m1", "m2")), audit_roc_tables_1229)
  before <- audit_roc_shown_1229(do.call(audit_roc_1229, c(args, run = FALSE)))
  after <- audit_roc_shown_1229(do.call(audit_roc_1229, args))
  tables <- c("precisionRecallTable", "aucSummary", "optimalCutoffSummary", "diagnosticPerformance", "clinicalApplicationMetrics",
              "convexHullTable", "calibrationSummary", "hosmerLemeshowTable", "crocAnalysisTable", "partialAucAnalysis",
              "comprehensiveAnalysisSummary", "rocComparisons", "detailedComparison", "statisticalSummary",
              "clinicalImpactTable", "decisionImpactSummary", "screeningWorkload")
  names(before) <- vapply(before, `[[`, "", "name")
  names(after) <- vapply(after, `[[`, "", "name")
  expect_identical(setdiff(tables, names(after)), character(0))
  for (nm in tables) {
    expect_gt(before[[nm]]$rowCount, 0L, label = paste(nm, "rows after .init()"))
    expect_identical(unlist(before[[nm]]$rowKeys), unlist(after[[nm]]$rowKeys), info = nm)
    # the first column names the row before anything is computed, with the text it keeps
    col <- names(before[[nm]]$columns)[1]
    label <- function(t) lapply(seq_len(t$rowCount), function(i) t$getCell(rowNo = i, col = col)$value)
    expect_false(any(vapply(label(before[[nm]]), is.null, NA)), info = nm)
    expect_identical(label(before[[nm]]), label(after[[nm]]), info = nm)
  }
})

test_that("an enhancedROC predictor that cannot be computed keeps a blank row that says why", {
  audit_skip_unloaded("enhancedROC")
  check <- function(a, bad, why) {
    for (t in audit_roc_shown_1229(a)) for (i in seq_len(t$rowCount)) for (col in names(t$columns)) {
      if (!isTRUE(t$columns[[col]]$visible)) next
      v <- t$getCell(rowNo = i, col = col)$value       # an unset cell prints "." and a numeric NA "NaN"
      expect_false(is.null(v) || (is.numeric(v) && is.na(v)), info = paste(bad, t$name, t$rowKeys[[i]], col))
    }
    cuts <- a$results$results$optimalCutoffSummary
    expect_identical(unlist(cuts$rowKeys), c("m1", "k", "m2"))
    cell <- cuts$getCell(rowKey = bad, col = "optimal_cutoff")
    expect_identical(cell$value, "")
    expect_match(paste(unlist(cell$footnotes), collapse = " "), why, fixed = TRUE)
    expect_true(is.numeric(cuts$getCell(rowKey = "m1", col = "optimal_cutoff")$value))
  }
  args <- c(list(predictors = c("m1", "k", "m2")), audit_roc_tables_1229)
  check(do.call(audit_roc_1229, args), "k", "same value in every analyzed row")

  # a predictor whose ROC analysis fails
  a <- do.call(audit_roc_1229, c(args, run = FALSE))
  p <- a$.__enclos_env__$private
  cutoffs <- p$.evaluateCustomCutoffs
  unlockBinding(".evaluateCustomCutoffs", p)
  p$.evaluateCustomCutoffs <- function(roc_obj, data, predictor)
    if (predictor == "m2") stop("simulated failure") else cutoffs(roc_obj, data, predictor)
  suppressWarnings(suppressMessages(utils::capture.output(a$run())))
  check(a, "m2", "simulated failure")
})

test_that("an enhancedROC run that stops at validation leaves the earlier results in place", {
  audit_skip_unloaded("enhancedROC")
  a <- do.call(audit_roc_1229, c(list(predictors = c("m1", "m2"), showClinicalReport = TRUE), audit_roc_tables_1229))
  r <- a$results$results
  seen <- function() list(report = r$clinicalReport$content, methods = r$methodsExplanation$content,
                          plot = r$rocCurvePlot$state, auc = r$aucSummary$asDF, impact = r$clinicalImpactTable$asDF)
  before <- seen()
  expect_match(before$report, "sensitivity", fixed = TRUE)
  expect_false(is.null(before$plot))
  p <- a$.__enclos_env__$private
  predictors <- a$options$option("predictors")
  predictors$value <- "y"                             # the outcome as its own predictor: validation stops the run
  expect_error(suppressWarnings(p$.run()))
  expect_identical(seen(), before)
})

test_that("enhancedROC controls are greyed exactly while no shown output reads them", {
  root <- audit_source_root()
  audit_skip_absent(audit_absent(root, "enhancedROC", "jamovi/%s.u.yaml"), root)
  enable <- list()
  walk <- function(node) {
    if (!is.list(node)) return(invisible())
    if (!is.null(node$name) && !is.null(node$enable)) enable[[node$name]] <<- node$enable
    for (child in node) walk(child)
  }
  walk(yaml::read_yaml(file.path(root, "jamovi", "enhancedROC.u.yaml")))
  want <- list(
    "(analysisType:comparative)" = c("pairwiseComparisons", "showMetricsDiff", "statisticalComparison"),
    "(analysisType:comparative && (pairwiseComparisons || showMetricsDiff || statisticalComparison))" = "comparisonMethod",
    "(detectImbalance)" = c("imbalanceThreshold", "showImbalanceWarning", "recommendPRC"),
    "(clinicalImpact || validationPanel)" = c("impactCutoffs", "analysisUnit"),
    "(clinicalImpact)" = c("utilityThreshold", "workloadPopulationSize", "prevalenceScenarios"),
    "(validationPanel)" = c("siteID", "referenceDescription", "modelVersion", "cohortRole", "samplingDesign", "thresholdSource", "validationBootstrap"),
    "(validationPanel && patientID)" = "partitionID",
    "(validationPanel && validationBootstrap)" = "validationDraws")
  for (rule in names(want)) for (nm in want[[rule]]) expect_identical(enable[[nm]], rule, info = nm)
})

test_that("enhancedROC says why it withheld the report once, as a notice in one whole sentence", {
  audit_skip_unloaded("enhancedROC")
  a <- audit_roc_1229(predictors = "m1", direction = "lower", showClinicalReport = TRUE)
  expect_identical(trimws(gsub("<[^>]*>", "", a$results$results$clinicalReport$content)), "")
  text <- .native_notice_text(a$results)
  expect_match(text, "were not generated because the best AUC is 0\\.[0-9]+, below 0\\.5: Positive class may name the wrong level", perl = TRUE)
  expect_identical(lengths(regmatches(text, gregexpr("report sentences were not generated", text, fixed = TRUE))), 1L)
  expect_no_match(text, "{auc}", fixed = TRUE)
})

test_that("enhancedROC writes Youden's index and cutoff one way", {
  root <- audit_source_root()
  audit_skip_absent(audit_absent(root, "enhancedROC"), root)
  strings <- unlist(lapply(getParseData(parse(file.path(root, "R", "enhancedROC.b.R"), keep.source = TRUE))$text,
                           function(t) if (grepl("^[\"']", t)) t))
  strings <- grep("Fluss R, Faraggi", strings, value = TRUE, invert = TRUE)   # a cited title keeps its own spelling
  expect_identical(grep("Youden [Ii]ndex|the Youden's|[Cc]ut-off", strings, value = TRUE), character(0))
  yaml_text <- unlist(lapply(c("a", "r", "u"), function(e) {
    x <- yaml::read_yaml(file.path(root, "jamovi", paste0("enhancedROC.", e, ".yaml")))
    unlist(x)[grepl("(^|\\.)(title|label|description)(\\.|$)", names(unlist(x)))]
  }))
  expect_gt(length(yaml_text), 100L)
  expect_identical(unname(grep("Youden [Ii]ndex|[Cc]ut-off|Cross-Validation", yaml_text, value = TRUE)), character(0))
})

# ---- agreement: rows in .init(), blank uncomputable rows, reject before clearing (2026-12-29) ----

audit_agreement_item <- function(results, name) {
  if (!is.null(results$items[[name]])) return(results$items[[name]])
  for (group in results$items)
    if (inherits(group, "Group") && !is.null(group$items[[name]])) return(group$items[[name]])
  NULL
}
audit_agreement_new <- function(data, ...) agreementClass$new(options = agreementOptions$new(...), data = data)
audit_agreement_run <- function(analysis) suppressWarnings(suppressMessages(analysis$run()))
audit_agreement_text <- function(cell) {
  v <- cell$value
  if (is.null(v)) "<unset>" else as.character(v)
}

test_that("2026-12-29 [MEDIUM] agreement lays every row the options fix in .init(), before any data", {
  audit_skip_unloaded("agreement")
  set.seed(1)
  grade <- function() factor(sample(c("G1", "G2", "G3"), 24, TRUE), levels = c("G1", "G2", "G3"), ordered = TRUE)
  raters <- data.frame(PA_1 = grade(), PA_2 = grade(), PB_1 = grade(), PB_2 = grade(), Ref = grade())
  base <- rnorm(24, 50, 10)
  meas <- as.data.frame(lapply(stats::setNames(1:4, names(raters)[1:4]), function(i) base + rnorm(24)))
  vars <- names(raters)[1:4]
  pairs <- c("1_2", "1_3", "1_4", "2_3", "2_4", "3_4")
  expected <- list(
    linCCCTable = list(meas, list(linCCC = TRUE), pairs, "comparison"),
    tdiTable = list(meas, list(tdi = TRUE), pairs, "comparison"),
    allPairsKappaTable = list(raters, list(allPairsKappa = TRUE), pairs, c("rater_a", "rater_b")),
    pairwiseKappaTable = list(raters, list(pairwiseKappa = TRUE, referenceRater = "Ref"), vars, "rater"),
    pathologistTable = list(raters, list(perPathologist = TRUE), paste0("r", 1:4), "pathologist"),
    categoryDistributionTable = list(raters, list(gradingDesign = TRUE), c(paste0("r", 1:4), "all"), "pathologist"),
    levelInfoTable = list(raters, list(showLevelInfo = TRUE), as.character(1:4), "variable"),
    raterClusterTable = list(raters, list(raterClustering = TRUE), vars, "rater"),
    interIntraRaterIntraTable = list(raters, list(interIntraRater = TRUE), c("PA", "PB"), "rater"),
    loaTable = list(raters, list(loaVariable = TRUE), c("Absolute", "High", "Moderate", "Low", "Poor"), "loa_category"),
    pairedAgreementTable = list(raters, list(pairedAgreementTest = TRUE, pairedBootN = 500,
      conditionBVars = rev(vars)), c("pct_agree", "kappa"), "metric"))

  for (name in names(expected)) {
    spec <- expected[[name]]
    # jamovi's .init() sees the columns without any rows
    before <- do.call(audit_agreement_new, c(list(spec[[1]][0, ]), list(vars = vars), spec[[2]]))
    before$init()
    tbl <- audit_agreement_item(before$results, name)
    expect_identical(as.character(unlist(tbl$rowKeys)), spec[[3]], info = paste(name, "rows in .init()"))
    if (tbl$rowCount == 0) next
    for (i in seq_len(tbl$rowCount)) for (col in spec[[4]])
      expect_true(nzchar(audit_agreement_text(tbl$getCell(rowNo = i, col))), info = paste(name, col, i))
    labels <- tbl$asDF[spec[[4]]]

    after <- do.call(audit_agreement_new, c(list(spec[[1]]), list(vars = vars), spec[[2]]))
    audit_agreement_run(after)
    tbl <- audit_agreement_item(after$results, name)
    expect_identical(as.character(unlist(tbl$rowKeys)), spec[[3]], info = paste(name, "rows after .run()"))
    expect_equal(tbl$asDF[spec[[4]]], labels, info = paste(name, "labels do not move"))
  }

  # Ranked by kappa, the order is a result: .run() lays it
  ranked <- audit_agreement_new(raters, vars = vars, pairwiseKappa = TRUE, referenceRater = "Ref", rankRaters = TRUE)
  ranked$init()
  expect_equal(ranked$results$pairwiseKappaTable$rowCount, 0L)
  audit_agreement_run(ranked)
  ranked <- ranked$results$pairwiseKappaTable$asDF
  expect_equal(ranked$kappa, sort(ranked$kappa, decreasing = TRUE))
  expect_equal(ranked$rank, 1:4)
})

test_that("2026-12-29 [MEDIUM] an agreement row that cannot be computed stays, blank, with the reason", {
  audit_skip_unloaded("agreement")
  blank_with_reason <- function(tbl, key, cols, reason) for (col in cols) {
    cell <- tbl$getCell(rowKey = key, col)
    expect_identical(cell$value, "", info = paste(tbl$name, key, col))
    expect_match(paste(unlist(cell$footnotes), collapse = " "), reason, info = paste(tbl$name, key, col))
  }
  set.seed(2)
  base <- rnorm(30, 50, 10)
  few <- data.frame(m1 = base, m2 = base + rnorm(30), m3 = replace(base + rnorm(30), 8:30, NA))
  cont <- audit_agreement_new(few, vars = names(few), linCCC = TRUE, tdi = TRUE)
  audit_agreement_run(cont)
  for (name in c("linCCCTable", "tdiTable")) {
    tbl <- audit_agreement_item(cont$results, name)
    expect_identical(as.character(unlist(tbl$rowKeys)), c("1_2", "1_3", "2_3"), info = name)
    est <- if (name == "tdiTable") "tdi_estimate" else "ccc"
    for (key in c("1_3", "2_3")) {
      blank_with_reason(tbl, key, c(est, "ci_lower", "ci_upper"), "Fewer than 10 paired observations")
      expect_equal(tbl$getCell(rowKey = key, "subjects")$value, 7)
    }
    expect_true(is.finite(tbl$getCell(rowKey = "1_2", est)$value), info = name)
  }

  # A rater without two cases in common with the reference keeps its place
  g <- c("G1", "G2", "G3")
  lab <- function(x) factor(x, levels = g, ordered = TRUE)
  truth <- sample(g, 30, TRUE)
  cats <- data.frame(a = lab(truth), b = lab(replace(truth, 2:30, NA)), c = lab(rev(truth)), ref = lab(truth))
  pw <- audit_agreement_new(cats, vars = c("a", "b", "c"), pairwiseKappa = TRUE, referenceRater = "ref")
  audit_agreement_run(pw)
  tbl <- pw$results$pairwiseKappaTable
  expect_identical(as.character(unlist(tbl$rowKeys)), c("a", "b", "c"))
  blank_with_reason(tbl, "b", c("kappa", "z", "p"), "Fewer than 2 cases")
  expect_equal(tbl$getCell(rowKey = "b", "subjects")$value, 1)

  # Bootstrap table: kappa and alpha do not exist when every rating is one category
  one <- as.data.frame(lapply(c(a = 1, b = 1, c = 1), function(i) factor(rep("x", 20))))
  boot <- audit_agreement_new(one, vars = names(one), bootstrapCI = TRUE, nBoot = 100)
  audit_agreement_run(boot)
  tbl <- audit_agreement_item(boot$results, "bootstrapCITable")
  expect_identical(as.character(unlist(tbl$rowKeys)), c("pct_agreement", "kappa", "kripp_alpha"))
  blank_with_reason(tbl, "kappa", c("estimate", "ci_lower", "ci_upper"), "undefined|note below")
  blank_with_reason(tbl, "kripp_alpha", c("estimate", "ci_lower", "ci_upper"), "not defined")
  for (key in c("kappa", "kripp_alpha")) expect_identical(tbl$getCell(rowKey = key, "ci_method")$value, "")
})

test_that("2026-12-29 [MEDIUM] a rejected agreement run leaves the last results as they were", {
  audit_skip_unloaded("agreement")
  set.seed(3)
  base <- rnorm(30, 50, 10)
  d <- data.frame(a = base, b = base + rnorm(30), g = factor(rep(c("x", "y"), 15)), h = factor(rep(c("x", "y", "y"), 10)))
  snapshot <- function(results) {
    out <- list()
    for (item in unlist(lapply(results$items, function(i) if (inherits(i, "Group")) i$items else list(i))))
      out[[item$name]] <- if (inherits(item, "Table")) list(item$asDF, vapply(item$notes, function(n) n$note, ""))
        else if (inherits(item, "Html")) item$content
    out
  }
  rejected <- list(
    list("vars", c("g", "g"), "only once"),
    list("baConfidenceLevel", 2, "finite proportion"))
  for (case in rejected) {
    a <- audit_agreement_new(d, vars = if (case[[1]] == "vars") c("g", "h") else c("a", "b"),
                             showSummary = TRUE, blandAltmanPlot = TRUE, icc = TRUE)
    audit_agreement_run(a)
    before <- snapshot(a$results)
    expect_true(nzchar(before$summary))
    # the option value is set past its own check, as a saved file or a script can
    option <- a$options$option(case[[1]])$.__enclos_env__$private
    option$.value <- case[[2]]
    expect_error(suppressWarnings(a$.__enclos_env__$private$.run()), case[[3]])
    expect_identical(snapshot(a$results), before, info = case[[1]])
  }
})

test_that("2026-12-29 [LOW] agreement's run method is a sequence of steps, not one body", {
  audit_skip_unloaded("agreement")
  methods <- agreementClass$private_methods
  size <- function(f) length(deparse(f))
  expect_lt(size(methods$.run), 150)
  steps <- grep("private\\$\\.[A-Za-z]+\\(", deparse(methods$.run), value = TRUE)
  called <- setdiff(unique(sub(".*private\\$(\\.[A-Za-z]+)\\(.*", "\\1", steps)), ".checkpoint")
  expect_gt(length(called), 15)
  expect_true(all(called %in% names(methods)))
  for (step in called) expect_lt(size(methods[[step]]), 300)
})

test_that("2026-12-29 [LOW] agreement states units, sentence case and one spelling of cutoff", {
  root <- audit_source_root()
  audit_skip_absent(audit_absent(root, "agreement", c("R/%s.b.R", "jamovi/%s.a.yaml")), root)
  options <- yaml::read_yaml(file.path(root, "jamovi", "agreement.a.yaml"))$options
  names(options) <- vapply(options, `[[`, "", "name")
  for (name in c("baConfidenceLevel", "confLevel")) {
    o <- options[[name]]
    expect_match(o$title, sprintf("(proportion, %.2f to %.2f)", o$min, o$max), fixed = TRUE)
  }
  for (name in c("tdiCoverage", "simpleThreshold", "loaHighThreshold", "loaLowThreshold"))
    expect_match(options[[name]]$title, "percent", info = name)
  items <- unlist(lapply(options, function(o) if (identical(o$type, "List")) vapply(o$options, `[[`, "", "title")))
  expect_identical(grep("^[^(]*[a-z]+[' -][A-Z][a-z]+ ?(\\(|$|-)", setdiff(items, c("Benjamini-Hochberg (FDR)", "Approximate Wilson (legacy)")),
                        value = TRUE), character())
  code <- parse(file.path(root, "R", "agreement.b.R"), keep.source = TRUE)
  tokens <- utils::getParseData(code)
  strings <- tokens$text[tokens$token == "STR_CONST"]
  expect_identical(grep("cut[- ]?point|cut-off", strings[!strings %in% "\"cutpoints\""], ignore.case = TRUE, value = TRUE), character())
})


# --- 2026-12-29 report: decision, decisioncompare, decisioncalculator, decisioncurve,
# --- sequentialtests, lassologistic

# What a user sees in a results tree, without the notice banners: cell values, notes, Html, plot state.
audit_results_snapshot <- function(results) {
  out <- list()
  for (item in results$items) {
    name <- item$name
    if (inherits(item, "Table"))
      out[[name]] <- list(values = item$asDF, notes = lapply(item$notes, function(n) n$note))
    else if (inherits(item, "Html") || inherits(item, "Preformatted")) out[[name]] <- item$content
    else if (inherits(item, "Image")) out[[name]] <- !is.null(item$state)
    else if (inherits(item, "Group") && !inherits(item, "Notice")) out[[name]] <- audit_results_snapshot(item)
  }
  out
}

audit_diagnostic_data <- function() data.frame(
  gold = factor(rep(c("P", "N"), c(40, 60)), levels = c("N", "P")),
  a = factor(c(rep("P", 34), rep("N", 6), rep("P", 9), rep("N", 51)), levels = c("N", "P")),
  b = factor(c(rep("P", 30), rep("N", 10), rep("P", 4), rep("N", 56)), levels = c("N", "P")))

audit_decision_args <- function(analysis, ...) utils::modifyList(
  if (analysis == "decision")
    list(gold = "gold", goldPositive = "P", goldNegative = "N", newtest = "a", testPositive = "P", testNegative = "N")
  else
    list(gold = "gold", goldPositive = "P", goldNegative = "N", test1 = "a", test1Positive = "P",
         test1Negative = "N", test2 = "b", test2Positive = "P", test2Negative = "N",
         test3 = NULL, test3Positive = NULL, test3Negative = NULL, stratify = NULL),
  list(...), keep.null = TRUE)

audit_new_analysis <- function(analysis, args, data, ...) get(paste0(analysis, "Class"))$new(
  options = do.call(get(paste0(analysis, "Options"))$new, args), data = data, ...)

# library-audit 2026-12-29 meddecide [MEDIUM] DONE: jamovi greys the previous results under an error
#   message, so a refusal must leave them as they were instead of emptying them first.
test_that("a refused input leaves the previous results in place", {
  wanted <- c("decision", "decisioncompare", "decisioncurve", "lassologistic")
  loaded <- audit_loaded(wanted)
  set.seed(1229)
  n <- 120
  x <- data.frame(x1 = stats::rnorm(n), x2 = stats::rnorm(n), x3 = stats::rnorm(n))
  x$y <- factor(ifelse(x$x1 + stats::rnorm(n) > 0, "Yes", "No"), levels = c("No", "Yes"))
  x$p <- stats::plogis(x$x1)
  refused <- list(  # a good run, then the option that makes the next one a refusal
    decision = list(audit_decision_args("decision", showNaturalLanguage = TRUE), audit_diagnostic_data(),
                    "testNegative", "P"),
    decisioncompare = list(audit_decision_args("decisioncompare", statComp = TRUE, plot = TRUE),
                           audit_diagnostic_data(), "test1Negative", "P"),
    decisioncurve = list(list(outcome = "y", outcomePositive = "Yes", models = "p", decisionRuleVar = NULL,
                              decisionRulePositive = NULL), x, "models", c("p", "p")),
    lassologistic = list(list(outcome = "y", outcomeLevel = "Yes", explanatory = c("x1", "x2", "x3")), x,
                         "explanatory", c("x1", "x1", "x2")))
  if (!requireNamespace("glmnet", quietly = TRUE)) loaded <- setdiff(loaded, "lassologistic")
  for (name in loaded) {
    case <- refused[[name]]
    a <- audit_new_analysis(name, case[[1]], case[[2]])
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    before <- audit_results_snapshot(a$results)
    expect_true(any(nzchar(unlist(before))), label = paste(name, "filled something"))
    option <- a$options$option(case[[3]])
    option$value <- case[[4]]
    expect_error(suppressWarnings(suppressMessages(a$run())), label = paste(name, "refuses"))
    expect_identical(audit_results_snapshot(a$results), before, label = paste(name, "results after the refusal"))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-12-29 meddecide [LOW] DONE: the error itself says what to change, once.
test_that("a refusal states its reason in the error and does not repeat it in a banner", {
  wanted <- c("decisioncompare", "decisioncurve")
  loaded <- audit_loaded(wanted)
  d <- audit_diagnostic_data()
  cases <- list()
  compare <- function(..., data = d) list("decisioncompare", audit_decision_args("decisioncompare", ...), data)
  if ("decisioncompare" %in% loaded) cases <- c(cases, list(
    "Level Mapping Problem" = compare(test1Negative = "P"),
    "Duplicate Test Variables" = compare(test2 = "a"),
    "Reference Reused as a Test" = compare(test2 = "gold"),
    "Stratifier Reused" = compare(stratify = "a"),
    "The positive level \"absent\" is not available" = compare(test1Positive = "absent"),
    "No Determinate Cases" = compare(excludeIndeterminate = TRUE,
      data = transform(d, a = factor(rep("M", nrow(d)), levels = c("N", "P", "M"))))))
  if ("decisioncurve" %in% loaded) {
    p <- data.frame(y = d$gold, p = seq(.05, .95, length.out = nrow(d)))
    curve <- function(...) list("decisioncurve", list(outcome = "y", outcomePositive = "P", models = "p",
      decisionRuleVar = NULL, decisionRulePositive = NULL, thresholdRange = "custom", ...), p)
    cases <- c(cases, list("must be less than maximum threshold" = curve(thresholdMin = .6, thresholdMax = .2)))
  }
  for (reason in names(cases)) {
    a <- do.call(audit_new_analysis, cases[[reason]])
    a$init()
    message <- tryCatch({ suppressWarnings(a$run()); "" }, error = conditionMessage)
    expect_match(message, reason, fixed = TRUE)
    expect_false(grepl("Validation failed", message, fixed = TRUE), label = reason)
    expect_false("ERROR" %in% .native_notice_types(a$results), label = paste(reason, "banner"))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-12-29 meddecide [LOW] DONE: the free-text validation context became menus.
test_that("the validation context menus offer the enhancedROC choices and claim nothing by default", {
  root <- audit_source_root()
  pair <- c("decision", "decisioncompare")
  absent <- audit_absent(root, c(pair, "enhancedROC"), "jamovi/%s.a.yaml")
  options_of <- function(name) {
    opts <- yaml::read_yaml(file.path(root, "jamovi", paste0(name, ".a.yaml")))$options
    stats::setNames(opts, vapply(opts, function(o) o$name, ""))
  }
  choices <- function(option) vapply(option$options, function(o) paste(o$name, o$title), "")
  menus <- c("cohortRole", "samplingDesign", "thresholdSource")
  for (name in setdiff(pair, absent)) {
    opts <- options_of(name)
    expect_length(intersect(names(opts), c("modelVersion", "referenceDescription", "targetDefinition")), 0)
    for (menu in menus) {
      expect_identical(opts[[menu]]$type, "List", label = paste(name, menu))
      expect_identical(opts[[menu]]$default, "unspecified")
      if (!("enhancedROC" %in% absent))
        expect_identical(choices(opts[[menu]]), c("unspecified Not specified", choices(options_of("enhancedROC")[[menu]])))
    }
  }
  audit_skip_absent(absent, root)
})

# jamovi passes a saved file's option values to the engine unchecked: '' was the old default, the
# boxes took any text, and the three removed options still arrive by name.
test_that("a file saved with the old free-text context still runs and says what to choose", {
  wanted <- c("decision", "decisioncompare")
  for (name in audit_loaded(wanted)) for (typed in c("", "Prospective cohort")) {
    options <- do.call(get(paste0(name, "Options"))$new, audit_decision_args(name, showValidationContext = TRUE))
    for (menu in c("cohortRole", "samplingDesign", "thresholdSource")) {
      option <- options$option(menu)
      option$value <- typed
      options$.addOption(option)
    }
    for (retired in c("modelVersion", "referenceDescription", "targetDefinition"))
      options$.addOption(asNamespace("jmvcore")$Option$new(retired, "v 1.0"))
    a <- get(paste0(name, "Class"))$new(options = options, data = audit_diagnostic_data(), analysisId = 1)
    expect_no_error(suppressWarnings({ a$init(); a$run() }))
    context <- a$results$validationContext$asDF
    expect_identical(context$value[context$setting %in% c("Cohort role", "Sampling design", "Threshold source")],
                     rep("Not specified", 3))
    expect_identical(.native_notice_has(a$results, pattern = "Prospective cohort"), nzchar(typed),
                     label = paste(name, "typed text is shown once more"))
    call <- parse(text = a$asSource())[[1]]
    expect_length(intersect(names(call), c("modelVersion", "referenceDescription", "targetDefinition")), 0)
  }
  # an R caller's unknown value is still an error
  for (name in audit_loaded(wanted))
    expect_error(audit_new_analysis(name, audit_decision_args(name, cohortRole = "external"), audit_diagnostic_data())$init(),
                 "cohortRole")
  audit_skip_unloaded(wanted)
})

# library-audit 2026-12-29 meddecide [LOW] DONE: every table has a title of its own, and one spelling
#   each for "cutoff" and Youden's index.
test_that("result tables are titled and the module spells cutoff and Youden's index one way", {
  root <- audit_source_root()
  absent <- audit_absent(root, audit_analyses, "jamovi/%s.r.yaml")
  spelled <- c("decision", "decisioncompare", "decisioncalculator", "decisioncurve", "sequentialtests", "lassologistic")
  for (name in setdiff(audit_analyses, absent)) {
    titles <- character()
    walk <- function(items) for (item in items) {
      if (identical(item$type, "Table")) titles[[item$name]] <<- paste0(item$title, "")
      if (identical(item$type, "Group")) walk(item$items)
    }
    walk(yaml::read_yaml(file.path(root, "jamovi", paste0(name, ".r.yaml")))$items)
    expect_identical(names(titles)[!nzchar(titles)], character(0), label = paste(name, "untitled tables"))
    yaml_text <- unlist(lapply(c("a", "r", "u"), function(x)
      readLines(file.path(root, "jamovi", paste0(name, ".", x, ".yaml")), warn = FALSE)))
    parsed <- utils::getParseData(parse(file.path(root, "R", paste0(name, ".b.R")), keep.source = TRUE), includeText = TRUE)
    strings <- c(yaml_text[!grepl("^\\s*#", yaml_text)], parsed$text[parsed$token == "STR_CONST"])
    expect_identical(grep("cut-off", strings, ignore.case = TRUE, value = TRUE), character(0), label = paste(name, "cut-off"))
    if (name %in% spelled)
      expect_identical(grep("Youden (index|J)\\b", strings, value = TRUE), character(0), label = paste(name, "Youden"))
  }
  audit_skip_absent(absent, root)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the rows and reference columns of
#   decisioncompare's original-data tables are laid out in .init() from the factor levels
test_that("decisioncompare lays out the original-data tables before any row is read", {
  testthat::skip_if_not("decisioncompare" %in% audit_loaded("decisioncompare"), "decisioncompare not in this module")
  d <- data.frame(
    gold = factor(rep(c("Dis", "Ok"), each = 20), levels = c("Ok", "Dis", "Unk")),
    a = factor(rep(c("Pos", "Neg", "Pos", "Neg"), c(16, 4, 3, 17)), levels = c("Neg", "Eq", "Pos")),
    b = factor(rep(c("Pos", "Neg", "Pos", "Neg"), c(14, 6, 5, 15)), levels = c("Neg", "Pos")))
  make <- function(data, gold_neg = "Ok") decisioncompareClass$new(options = decisioncompareOptions$new(
    gold = "gold", goldPositive = "Dis", goldNegative = gold_neg,
    test1 = "a", test1Positive = "Pos", test1Negative = "Neg",
    test2 = "b", test2Positive = "Pos", test2Negative = "Neg", excludeIndeterminate = TRUE, od = TRUE), data = data)

  empty <- make(d[0, ])   # what .init() gets in jamovi: levels, no rows
  empty$init()
  cross <- empty$results$originalCrossTab
  keys <- c("1_1", "1_2", "1_3", "2_1", "2_2")
  expect_identical(as.character(unlist(cross$rowKeys)), keys)
  expect_identical(cross$getCell(rowKey = "1_2", col = "level")$value, "Eq")
  expect_identical(vapply(cross$columns[c("gold_1", "gold_2", "gold_3")], function(x) x$title, ""),
                   c(gold_1 = "Ok", gold_2 = "Dis", gold_3 = "Unk"))
  expect_equal(empty$results$goldFrequency$rowCount, 3)

  full <- make(d)
  for (i in 1:2) { full$init(); full$run() }   # a rerun adds nothing
  cross <- full$results$originalCrossTab
  expect_identical(as.character(unlist(cross$rowKeys)), keys)
  expect_equal(cross$getCell(rowKey = "1_3", col = "gold_2")$value, 16L)
  expect_equal(cross$getCell(rowKey = "1_2", col = "gold_2")$value, 0L)   # an unused level keeps its row
  expect_equal(full$results$goldFrequency$getCell(rowKey = 2L, col = "n")$value, 20L)

  # A refused run leaves the filled table on screen.
  refused <- full$options$option("goldNegative")
  refused$value <- "Dis"
  expect_error(full$run())
  expect_true(cross$visible)
  expect_equal(cross$getCell(rowKey = "1_3", col = "gold_2")$value, 16L)

  # A variable that is not a factor has its levels in its values: rows in .run().
  text <- d; text[] <- lapply(d, as.character)
  text <- make(text); text$init()
  expect_equal(text$results$originalCrossTab$rowCount, 0)
  text$run()
  expect_equal(text$results$originalCrossTab$rowCount, 4)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): n tests give 2^n result patterns, so
#   nogoldstandard's cross-tabulation has its rows from .init()
test_that("nogoldstandard lays out the test cross-tabulation in .init()", {
  testthat::skip_if_not("nogoldstandard" %in% audit_loaded("nogoldstandard"), "nogoldstandard not in this module")
  yn <- function(x) factor(x, levels = c("Neg", "Pos"))
  d <- data.frame(a = yn(rep(c("Pos", "Neg"), c(18, 22))), b = yn(rep(c("Pos", "Neg"), c(15, 25))),
                  c = yn(rep(c("Neg", "Pos", "Neg"), c(4, 12, 24))))
  make <- function(data) nogoldstandardClass$new(options = nogoldstandardOptions$new(
    test1 = "a", test1Positive = "Pos", test2 = "b", test2Positive = "Pos", test3 = "c", test3Positive = "Pos",
    method = "all_positive"), data = data)
  keys <- paste0("pattern_", 1:8)

  empty <- make(d[0, ]); empty$init()
  expect_identical(as.character(unlist(empty$results$crosstab$rowKeys)), keys)
  expect_identical(empty$results$crosstab$getCell(rowKey = "pattern_1", col = "test_combination")$value, "")

  full <- make(d)
  for (i in 1:2) { full$init(); full$run() }
  tab <- full$results$crosstab
  expect_identical(as.character(unlist(tab$rowKeys)), keys)
  n <- vapply(keys, function(k) as.numeric(tab$getCell(rowKey = k, col = "count")$value), 0)
  expect_equal(sum(n), 40)
  expect_false(is.unsorted(rev(n)))   # still ordered by count
  expect_identical(tab$getCell(rowKey = "pattern_1", col = "test_combination")$value, "a-, b-, c-")
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): a warning is a native notice, not an
#   amber or red panel in decisioncompare's report, decisioncalculator's assumptions or cotest's welcome
test_that("decisioncompare, decisioncalculator and cotest draw no warning as a coloured panel", {
  wanted <- c("decisioncompare", "decisioncalculator", "cotest")
  alarm <- "rgba\\((255, ?202, ?33|216, ?33, ?50|220, ?53, ?69|255, ?88, ?88|255, ?169, ?33|255, ?203, ?33)\\b|#c00"
  done <- function(analysis) { analysis$init(); analysis$run(); analysis$results }

  if ("decisioncompare" %in% audit_loaded(wanted)) {
    yn <- function(...) factor(rep(c("Pos", "Neg", "Pos", "Neg", "Pos", "Neg"), c(...)), levels = c("Neg", "Pos"))
    compare <- function(gold, a, b) done(decisioncompareClass$new(options = decisioncompareOptions$new(
      gold = "gold", goldPositive = "Dis", goldNegative = "Ok",
      test1 = "a<b", test1Positive = "Pos", test1Negative = "Neg",
      test2 = "b", test2Positive = "Pos", test2Negative = "Neg", excludeIndeterminate = TRUE,
      statComp = TRUE, showDescriptiveReport = TRUE, showExplanations = TRUE),
      data = stats::setNames(data.frame(factor(gold), a, b), c("gold", "a<b", "b"))))
    even <- rep(c("Dis", "Ok"), each = 30)
    cases <- list(
      "Tests Not Shown to Differ" = compare(even, yn(27, 3, 3, 27, 0, 0), yn(26, 4, 4, 26, 0, 0)),
      "Tests Not Compared" = compare(even, yn(27, 3, 3, 27, 0, 0), yn(27, 3, 3, 27, 0, 0)),
      # a finds every diseased case, b misses half but makes far fewer errors overall
      "Ranking and Overall Accuracy Disagree" =
        compare(rep(c("Dis", "Ok"), c(10, 190)), yn(10, 0, 40, 150, 0, 0), yn(5, 195, 0, 0, 0, 0)))
    for (title in names(cases)) {
      res <- cases[[title]]
      expect_true(.native_notice_has(res, "WARNING", title), info = title)
      expect_equal(sum(vapply(names(cases), function(t) .native_notice_has(res, "WARNING", t), logical(1))), 1, info = title)
      expect_no_match(res$clinicalReport$content, "Caution:", fixed = TRUE, info = title)
      expect_no_match(res$clinicalReport$content, alarm, info = title)
      expect_no_match(res$aboutAnalysis$content, alarm, info = title)
    }
  }

  if ("decisioncalculator" %in% audit_loaded(wanted)) {
    calc <- function(TP, FP, TN, FN) done(decisioncalculatorClass$new(options = decisioncalculatorOptions$new(
      TP = TP, FP = FP, TN = TN, FN = FN, showAbout = TRUE, fagan = TRUE), data = data.frame()))
    few <- calc(90, 3, 97, 10); zero <- calc(45, 0, 50, 5); none <- calc(90, 20, 80, 10); inverted <- calc(20, 90, 30, 80)
    expect_true(.native_notice_has(few, "WARNING", "Sparse cells: Very few errors were observed."))
    expect_true(.native_notice_has(zero, "WARNING", "Estimates pinned at 0% or 100%"))
    expect_false(.native_notice_has(none, "WARNING", "Sparse cells"))
    expect_match(none$assumptions$content, "No obvious sparse-cell warning.", fixed = TRUE)
    for (res in list(few, zero, none, inverted)) {
      expect_no_match(res$assumptions$content, alarm)
      expect_no_match(res$faganSummary$content, alarm)
    }
    for (res in list(few, zero)) expect_no_match(res$assumptions$content, "sparse-cell|Very few errors|zero cell")
  }

  if ("cotest" %in% audit_loaded(wanted)) {
    res <- done(cotestClass$new(options = cotestOptions$new(preset = "hpv_pap"), data = data.frame()))
    expect_match(res$instructions$content, "The worked examples are for demonstration only.", fixed = TRUE)
    expect_no_match(res$instructions$content, alarm)
    expect_true(.native_notice_has(res, "INFO", "Worked example in use"))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): agreement's heatmap guide is one helper
#   per section, and no method of it is over 350 lines
test_that("agreement's heatmap guide keeps its sections in order and in helpers of its own", {
  testthat::skip_if_not("agreement" %in% audit_loaded("agreement"), "agreement not in this module")
  size <- vapply(agreementClass$private_methods, function(f) length(deparse(f)), integer(1))
  expect_lt(size[[".populateAgreementHeatmapExplanation"]], 60)
  d <- data.frame(r1 = factor(rep(c("A", "B"), 10)), r2 = factor(rep(c("A", "B", "B", "A"), 5)))
  a <- agreementClass$new(options = agreementOptions$new(vars = c("r1", "r2"), showAgreementHeatmapGuide = TRUE), data = d)
  a$init(); a$run()
  html <- a$results$agreementHeatmapExplanation$content
  heads <- regmatches(html, gregexpr("(?<=<h3>)[^<]+", html, perl = TRUE))[[1]]
  expect_identical(heads, c("What is an Agreement Heatmap?", "Key Features", "How to Read the Heatmap",
    "Pathology Examples", "When to Use Agreement Heatmap", "Choosing Color Schemes", "Technical Details", "References"))
  count <- function(tag) lengths(regmatches(html, gregexpr(tag, html)))
  for (tag in c("div", "ul", "li", "p", "table"))
    expect_equal(count(paste0("<", tag, "[ >]")), count(paste0("</", tag, ">")), info = tag)
})


# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): zto is for a quantity between 0 and 1; it fixes the
#   decimals, so a small or a large value of anything else is shown badly
test_that("quantities that can exceed 1 do not use the zto format", {
  skip_if_not_installed("yaml")
  dir <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(dir), "requires source tree")
  free <- list(
    lassologistic = c("variableImportance.importance_score"))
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
  for (name in c("cotest", "decisioncalculator", "decisioncompare", "kappaSizeCI", "kappaSizeFixedN", "kappaSizePower", "lassologistic", "sequentialtests")) {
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
  title <- function(name, opt) {
    file <- file.path(dir, paste0(name, ".a.yaml"))
    if (file.exists(file)) Filter(function(o) identical(o$name, opt), yaml::read_yaml(file)$options)[[1]]$title
  }
  # the same checkbox has the same name in every analysis
  for (name in c("decisioncompare", "kappaSizeCI", "kappaSizeFixedN", "lassologistic", "psychopdaROC"))
    expect_true(is.null(title(name, "showExplanations")) || title(name, "showExplanations") == "Explanations", info = name)
  for (name in c("agreement", "decisioncalculator", "decisioncompare", "lassologistic", "nogoldstandard"))
    expect_true(is.null(title(name, "showSummary")) || title(name, "showSummary") == "Plain-language summary", info = name)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the Multi-Class ROC Summary has one row per
#   class or pair of classes from .init(), and a level without an analyzed case keeps its row, blank and explained
test_that("enhancedROC lays out the multi-class rows from the outcome's levels", {
  audit_skip_unloaded("enhancedROC")
  set.seed(7)
  d <- data.frame(grade = factor(rep(c("Low", "Mid", "High"), each = 20), levels = c("Low", "Mid", "Never", "High")),
                  marker = rep(c(1, 2, 3), each = 20) + rnorm(60), other = rnorm(60))
  make <- function(data, ...) {
    op <- utils::modifyList(list(outcome = "grade", predictors = c("marker", "other"), multiClassROC = TRUE), list(...))
    enhancedROCClass$new(options = do.call(enhancedROCOptions$new, op), data = data)
  }
  table_of <- function(a) a$results$results$multiClassAUC
  cell <- function(a, row, col) table_of(a)$getCell(rowNo = row, col = col)
  column <- function(a, col) vapply(seq_len(table_of(a)$rowCount), function(i) as.character(cell(a, i, col)$value), "")

  empty <- make(d[0, ]); empty$init()   # what .init() gets in jamovi: levels, no rows
  labels <- paste0(rep(c("marker: ", "other: "), each = 4), c("Low", "Mid", "Never", "High"))
  expect_identical(column(empty, "class"), labels)
  pairs <- make(d[0, ], multiClassStrategy = "ovo", predictors = "marker"); pairs$init()
  expect_identical(column(pairs, "class"),
    c("Low vs Mid", "Low vs Never", "Low vs High", "Mid vs Never", "Mid vs High", "Never vs High"))
  keys <- table_of(pairs)$rowKeys
  pairs <- make(d, multiClassStrategy = "ovo", predictors = "marker"); pairs$init(); pairs$run()
  expect_identical(table_of(pairs)$rowKeys, keys)
  expect_equal(cell(pairs, 1, "auc")$value,
    as.numeric(pROC::auc(droplevels(d$grade[1:40]), d$marker[1:40], direction = "<", quiet = TRUE)))
  expect_identical(cell(pairs, 2, "auc")$value, "")

  full <- make(d)
  for (i in 1:2) { full$init(); full$run() }   # a rerun adds nothing
  expect_identical(column(full, "class"), labels)
  expect_equal(cell(full, 1, "n_positive")$value, 20)
  for (col in c("auc", "auc_lower", "auc_upper", "n_positive", "n_negative"))
    expect_identical(cell(full, 3, col)$value, "")
  expect_match(cell(full, 3, "auc")$footnotes, "no analyzed cases")
  expect_length(cell(full, 4, "auc")$footnotes, 0)

  # A refused run leaves the filled table on screen.
  positive <- full$options$option("positiveClass"); positive$value <- "Never"
  expect_error(full$run())
  expect_identical(column(full, "class"), labels)
  expect_equal(cell(full, 1, "n_positive")$value, 20)

  # Rows of a run that cannot compare three classes stay, with the reason.
  d$marker[d$grade == "High"] <- NA
  two <- make(d, predictors = "marker", positiveClass = "Low"); two$init(); two$run()
  expect_identical(column(two, "class"), c("Low", "Mid", "Never", "High"))
  expect_identical(unique(column(two, "auc")), "")
  expect_match(cell(two, 1, "auc")$footnotes, "3 or more levels")

  # An outcome that is not a factor has its levels in its values: rows in .run().
  d <- transform(d, marker = other, grade = as.character(grade))
  text <- make(d, predictors = "marker"); text$.__enclos_env__$private$.data$grade <- d$grade
  text$init(); expect_equal(table_of(text)$rowCount, 0)
  text$run(); expect_equal(table_of(text)$rowCount, 3)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the Outcome Coding table lists the levels of
#   the outcome from .init(); .run() adds the count and role of each
test_that("enhancedROC and psychopdaROC list the outcome levels before any row is read", {
  wanted <- c("enhancedROC", "psychopdaROC")
  d <- data.frame(status = factor(rep(c("No", "Yes"), each = 20), levels = c("No", "Yes")),
                  marker = c(1:20, 11:30) + 0.5)
  options <- list(
    enhancedROC = list(outcome = "status", positiveClass = "Yes", predictors = "marker"),
    psychopdaROC = list(classVar = "status", positiveClass = "Yes", negativeClass = "No", dependentVars = "marker"))
  for (analysis in audit_loaded(wanted)) {
    make <- function(data) get(paste0(analysis, "Class"))$new(
      options = do.call(get(paste0(analysis, "Options"))$new, options[[analysis]]), data = data)
    coding <- function(a) if (analysis == "enhancedROC") a$results$results$outcomeCoding else a$results$outcomeCoding
    empty <- make(d[0, ]); empty$init()
    expect_equal(coding(empty)$rowCount, 2, info = analysis)
    expect_identical(coding(empty)$getCell(rowNo = 2, col = "level")$value, "Yes", info = analysis)
    full <- make(d)
    for (i in 1:2) { full$init(); full$run() }
    expect_identical(coding(full)$rowKeys, coding(empty)$rowKeys, info = analysis)
    expect_equal(coding(full)$getCell(rowNo = 2, col = "n")$value, 20, info = analysis)
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): no phase of decisioncurve's and enhancedROC's
#   .run(), and no layer of psychopdaROC's ROC plot, is hidden in one long method
test_that("decisioncurve, enhancedROC and psychopdaROC run and draw as a sequence of steps", {
  wanted <- c(decisioncurve = ".run", enhancedROC = ".run", psychopdaROC = ".plotROC")
  for (analysis in audit_loaded(names(wanted))) {
    methods <- get(paste0(analysis, "Class"))$private_methods
    size <- function(f) length(deparse(f))
    entry <- methods[[wanted[[analysis]]]]
    expect_lt(size(entry), 150)
    steps <- unlist(regmatches(deparse(entry), gregexpr("private\\$\\.[A-Za-z]+(?=\\()", deparse(entry), perl = TRUE)))
    called <- setdiff(unique(sub("private$", "", steps, fixed = TRUE)), ".checkpoint")
    expect_gt(length(called), 7)
    expect_true(all(called %in% names(methods)), info = analysis)
  }
  audit_skip_unloaded(names(wanted))
})

test_that("2026-12-31 [MEDIUM] agreement lays the rows of categories, subgroups and institutions in .init()", {
  audit_skip_unloaded("agreement")
  skip_if_not_installed("lme4")
  set.seed(7)
  n <- 90
  truth <- sample(1:3, n, TRUE)
  # nobody uses G0, no case comes from S0 or subgroup "none", and subgroup "tiny" has 4 cases
  grades <- c("G0", "G1", "G2", "G3")
  grade <- function() factor(grades[1 + ifelse(runif(n) < .8, truth, sample(1:3, n, TRUE))], levels = grades, ordered = TRUE)
  d <- data.frame(R1 = grade(), R2 = grade(), R3 = grade(),
    site = factor(rep(c("S1", "S2", "S3"), length.out = n), levels = c("S0", "S1", "S2", "S3")),
    grp = factor(c(rep("tiny", 4), rep(c("a", "b"), length.out = n - 4)), levels = c("none", "a", "b", "tiny")),
    cond = factor(rep(c("Manual", "AI"), length.out = n), levels = c("Manual", "Zero", "AI")))
  for (i in 1:3) d[[paste0("M", i)]] <- 10 * truth + rnorm(n, 0, 3) + 2 * (d$cond == "AI")
  r3 <- c("R1", "R2", "R3")
  pairs3 <- c("1_2", "1_3", "2_3")
  by <- function(x, y) as.character(t(outer(x, y, paste, sep = "_")))
  run <- function(data, vars, opts, consensus) {
    a <- do.call(audit_agreement_new, c(list(data, vars = vars), opts))
    # an Output option only takes its value from jamovi's own format
    if (consensus) {
      output <- a$options$option("consensusVar")
      output$value <- list(value = TRUE, synced = FALSE)
    }
    a
  }

  # table = list(raters, options, rows, label columns, rows without a value)
  expected <- list(
    contingencyTable = list(r3[1:2], list(sft = TRUE), c(1:4, "total"), "rater1", character(0)),
    itemModalAgreementTable = list(r3, list(itemModalCategoryAgreement = TRUE), grades, "category", "G0"),
    consensusTable = list(r3, list(), grades, "category", "G0"),
    specificAgreementTable = list(r3, list(specificAgreement = TRUE), NULL, c("rater_pair", "category"), NULL),
    boundaryTable = list(r3, list(perPathologist = TRUE), NULL, c("pathologist", "boundary"), NULL),
    confusionMatrixTable = list(r3[1:2], list(confusionMatrix = TRUE), by(1:4, 1:4),
      c("reference_class", "predicted_class"), c("1_1", paste0("1_", 2:4), paste0(2:4, "_1"))),
    perClassMetricsTable = list(r3[1:2], list(confusionMatrix = TRUE), c(grades, "macro_avg"), "class_label", "G0"),
    concordanceF1PerClassTable = list(r3, list(multiAnnotatorConcordance = TRUE, predictionRater = "R2"),
      grades, "class_label", "G0"),
    bootstrapCITable = list(r3, list(bootstrapCI = TRUE, nBoot = 100),
      c("pct_agreement", "kappa", "kripp_alpha"), "metric", character(0)),
    subgroupAgreementTable = list(r3, list(agreementBySubgroup = TRUE, subgroupVariable = "grp"),
      c("none", "a", "b", "tiny"), "subgroup", c("none", "tiny")),
    clusterSpecificTable = list(r3, list(hierarchicalKappa = TRUE, clusterVariable = "site", clusterSpecificKappa = TRUE),
      c("S0", "S1", "S2", "S3"), "cluster", "S0"),
    mixedEffectsTable = list(c("M1", "M2", "M3"), list(mixedEffectsComparison = TRUE, conditionVariable = "cond"),
      c("(Intercept)", "conditionZero", "conditionAI"), "term", "conditionZero"))

  for (name in names(expected)) {
    spec <- expected[[name]]
    consensus <- name == "consensusTable"
    # jamovi's .init() sees the columns without any rows
    before <- run(d[0, ], spec[[1]], spec[[2]], consensus)
    before$init()
    tbl <- audit_agreement_item(before$results, name)
    keys <- as.character(unlist(tbl$rowKeys))
    expect_gt(length(keys), 0, label = paste(name, "row count after .init()"))
    if (length(keys) == 0) next
    if (!is.null(spec[[3]])) expect_identical(keys, spec[[3]], info = paste(name, "rows in .init()"))
    labels <- function(t) lapply(spec[[4]], function(col) vapply(seq_len(t$rowCount),
      function(i) audit_agreement_text(t$getCell(rowNo = i, col)), ""))
    laid <- labels(tbl)
    expect_true(all(nzchar(unlist(laid))), info = paste(name, "labels in .init()"))

    after <- run(d, spec[[1]], spec[[2]], consensus)
    audit_agreement_run(after)
    tbl <- audit_agreement_item(after$results, name)
    expect_identical(as.character(unlist(tbl$rowKeys)), keys, info = paste(name, "rows after .run()"))
    expect_identical(labels(tbl), laid, info = paste(name, "labels after .run()"))

    # a row without a value is blank, never NA, and a footnote says why
    values <- setdiff(names(tbl$columns), spec[[4]])
    blank <- vapply(seq_len(tbl$rowCount), function(i) all(vapply(values, function(col)
      audit_agreement_text(tbl$getCell(rowNo = i, col)) == "", NA)), NA)
    noted <- vapply(seq_len(tbl$rowCount), function(i) any(vapply(names(tbl$columns), function(col)
      length(tbl$getCell(rowNo = i, col)$footnotes) > 0, NA)), NA)
    if (!is.null(spec[[5]])) expect_setequal(keys[blank], spec[[5]])
    else expect_true(any(blank), info = paste(name, "keeps a row for the unused grade"))
    expect_true(all(noted[blank]), info = paste(name, "footnotes on blank rows"))
  }
})

test_that("2026-12-31 [MEDIUM] agreement subgroups follow the levels and a second run leaves no stale rows", {
  audit_skip_unloaded("agreement")
  set.seed(3)
  n <- 60
  truth <- sample(c("G1", "G2"), n, TRUE)
  grade <- function() factor(ifelse(runif(n) < .8, truth, "G1"), levels = c("G1", "G2"))
  d <- data.frame(R1 = grade(), R2 = grade(), R3 = grade(), grp = factor(rep(c("b", "a", "c"), 20), levels = c("b", "a", "c")))
  new <- function(data) audit_agreement_new(data, vars = c("R1", "R2", "R3"), agreementBySubgroup = TRUE, subgroupVariable = "grp",
    specificAgreement = TRUE)
  rows <- function(a, name) as.character(unlist(audit_agreement_item(a$results, name)$rowKeys))

  a <- new(d)
  audit_agreement_run(a)
  expect_identical(rows(a, "subgroupAgreementTable"), c("b", "a", "c"))
  first <- audit_agreement_item(a$results, "subgroupAgreementTable")$asDF

  # fewer levels, then a text column, which has no levels before the run
  other <- d
  other$grp <- factor(ifelse(d$grp == "b", "z", "a"), levels = c("a", "z"))
  p <- a$.__enclos_env__$private
  p$.data <- other
  suppressWarnings(suppressMessages(p$.run()))
  expect_identical(rows(a, "subgroupAgreementTable"), c("a", "z"))
  other$grp <- as.character(d$grp)
  p$.data <- other
  suppressWarnings(suppressMessages(p$.run()))
  expect_setequal(rows(a, "subgroupAgreementTable"), c("a", "b", "c"))
  p$.data <- d
  suppressWarnings(suppressMessages(p$.run()))
  expect_equal(audit_agreement_item(a$results, "subgroupAgreementTable")$asDF, first)

  # too few ratings: the rows stay and say why
  few <- new(d[1:8, ])
  audit_agreement_run(few)
  sa <- audit_agreement_item(few$results, "specificAgreementTable")
  expect_equal(sa$rowCount, 6)
  expect_identical(audit_agreement_text(sa$getCell(rowNo = 1, "specific_agreement")), "")
  expect_match(unlist(sa$getCell(rowNo = 1, "rater_pair")$footnotes), "Fewer than 10 paired", fixed = TRUE)
})

# Row keys of one table after .init() on the columns alone (what jamovi has then), and the table after .run().
audit_rows <- function(analysis, data, args, at) {
  make <- function(d) get(paste0(analysis, "Class"))$new(
    options = do.call(get(paste0(analysis, "Options"))$new, args), data = d)
  find <- function(a) Reduce(function(x, k) if (inherits(x, "Array")) x$get(key = k) else x[[k]], at, a$results)
  before <- make(data[0, , drop = FALSE])
  before$init()
  after <- make(data)
  suppressWarnings(suppressMessages({ after$init(); after$run() }))
  list(init = tryCatch(as.character(unlist(find(before)$rowKeys)), error = function(e) character(0)), table = find(after))
}

# The rows are there before the run and stay; the rows named in `blank` hold no value and say why.
audit_expect_rows <- function(x, keys, info, blank = character(0),
                              note = "Not computed: no analyzed observations for this row.") {
  expect_identical(x$init, keys, info = paste(info, "after .init()"))
  expect_identical(as.character(unlist(x$table$rowKeys)), keys, info = paste(info, "after .run()"))
  for (key in intersect(blank, as.character(unlist(x$table$rowKeys)))) {
    cells <- lapply(names(x$table$columns), function(col) x$table$getCell(rowKey = key, col))
    expect_true(any(vapply(cells, function(cell) identical(cell$value, ""), NA)), info = paste(info, key))
    expect_false(any(vapply(cells, function(cell) length(cell$value) == 1 && is.na(cell$value), NA)), info = paste(info, key))
    expect_true(note %in% unlist(lapply(cells, `[[`, "footnotes")), info = paste(info, key))
  }
}

audit_rows_data <- function(n = 160) {
  set.seed(11)
  sick <- rep(c(TRUE, FALSE), length.out = n)
  call <- function(p) factor(ifelse(xor(sick, stats::runif(n) < p), "Pos", "Neg"), levels = c("Neg", "Pos"))
  data.frame(gold = factor(ifelse(sick, "Disease", "Healthy"), levels = c("Healthy", "Disease")),
    # nobody is Unknown, and no case comes from the site Closed
    gold3 = factor(ifelse(sick, "Disease", "Healthy"), levels = c("Healthy", "Disease", "Unknown")),
    site = factor(rep(c("A", "A", "B", "B"), length.out = n), levels = c("A", "Closed", "B")),
    t1 = call(.15), t2 = call(.2), t3 = call(.3),
    perfect = factor(ifelse(sick, "Pos", "Neg"), levels = c("Neg", "Pos")),
    m1 = sick + stats::rnorm(n), m2 = .7 * sick + stats::rnorm(n), reversed = -5 * sick + stats::runif(n), noise = stats::rnorm(n))
}

test_that("2026-12-31 [MEDIUM] decision lays out its count, reference and comparator rows in .init()", {
  audit_skip_unloaded("decision")
  d <- audit_rows_data()
  args <- list(gold = "gold", goldPositive = "Disease", newtest = "perfect", testPositive = "Pos",
    od = TRUE, showValidationContext = TRUE)
  raw <- audit_rows("decision", d, args, "rawCounts")
  audit_expect_rows(raw, paste0("row_", 1:4), "rawCounts")
  # a combination nobody has is a count of zero, not a missing row
  expect_equal(sort(vapply(1:4, function(i) as.numeric(raw$table$getCell(rowNo = i, "count")$value), 1)), c(0, 0, 80, 80))
  for (name in c("referenceDefinition", "validationContext")) {
    x <- audit_rows("decision", d, args, name)
    expect_gt(length(x$init), 0, label = name)
    audit_expect_rows(x, x$init, name)
  }
  args <- utils::modifyList(args, list(newtest = "t1", referenceType = "consensus"))
  for (name in c("comparatorMetrics", "comparatorCounts", "comparatorPopulation")) {
    x <- audit_rows("decision", d, args, name)
    expect_gt(length(x$init), 0, label = name)
    audit_expect_rows(x, x$init, name)
  }
})

test_that("2026-12-31 [MEDIUM] decisioncombine lays out its frequency and pattern rows in .init()", {
  audit_skip_unloaded("decisioncombine")
  args <- list(gold = "gold", goldPositive = "Disease", test1 = "t1", test1Positive = "Pos",
    test2 = "t2", test2Positive = "Pos", showFrequency = TRUE, showIndividual = TRUE)
  audit_expect_rows(audit_rows("decisioncombine", audit_rows_data(), args, "goldFreqTable"),
    c("Positive", "Negative"), "goldFreqTable")
  x <- audit_rows("decisioncombine", audit_rows_data(), args, "crossTabTable")
  expect_length(x$init, 4)
  audit_expect_rows(x, x$init, "crossTabTable")
})

test_that("2026-12-31 [MEDIUM] decisioncompare lays out its level, comparator and stratum rows in .init()", {
  audit_skip_unloaded("decisioncompare")
  args <- list(gold = "gold", goldPositive = "Disease", goldNegative = "Healthy", test1 = "t1", test1Positive = "Pos",
    test1Negative = "Neg", test2 = "t2", test2Positive = "Pos", test2Negative = "Neg", stratify = "site", statComp = TRUE)
  audit_expect_rows(audit_rows("decisioncompare", audit_rows_data(), args, "levelMapping"),
    c("1", "2", "3"), "levelMapping")
  x <- audit_rows("decisioncompare", audit_rows_data(), args, "stratifiedTable")
  expect_length(x$init, 6)   # three sites by two tests
  audit_expect_rows(x, x$init, "stratifiedTable", blank = x$init[3:4])
  args$referenceType <- "consensus"
  for (name in c("comparatorMetrics", "comparatorCounts", "comparatorPopulation", "comparatorDifferences")) {
    x <- audit_rows("decisioncompare", audit_rows_data(), args, name)
    expect_gt(length(x$init), 0, label = name)
    audit_expect_rows(x, x$init, name)
  }
  x <- audit_rows("decisioncompare", audit_rows_data(), args, "comparatorStrata")
  expect_length(x$init, 42)   # three sites by two tests by seven measures
  audit_expect_rows(x, x$init, "comparatorStrata", blank = x$init[15:28])

  # a level box still empty: nothing is laid out that the run would never fill
  args$test1Negative <- NULL
  expect_length(audit_rows("decisioncompare", audit_rows_data(), args, "levelMapping")$init, 0)
})

test_that("2026-12-31 [MEDIUM] enhancedROC keeps an outcome level nobody has as a blank row", {
  audit_skip_unloaded("enhancedROC")
  x <- audit_rows("enhancedROC", audit_rows_data(), list(outcome = "gold3", positiveClass = "Disease",
    predictors = "m1"), c("results", "outcomeCoding"))
  audit_expect_rows(x, paste0("lvl:", c("Healthy", "Disease", "Unknown")), "outcomeCoding", blank = "lvl:Unknown")
})

test_that("2026-12-31 [MEDIUM] psychopdaROC lays out the levels, cutoffs and confusion matrices in .init()", {
  audit_skip_unloaded("psychopdaROC")
  args <- list(run = TRUE, dependentVars = c("m1", "reversed"), classVar = "gold3", positiveClass = "Disease",
    negativeClass = "Healthy", sensSpecTable = TRUE)
  audit_expect_rows(audit_rows("psychopdaROC", audit_rows_data(), args, "outcomeCoding"),
    paste0("lvl:", c("Healthy", "Disease", "Unknown")), "outcomeCoding", blank = "lvl:Unknown")
  none <- "No usable cutoff was found for this row."
  audit_expect_rows(audit_rows("psychopdaROC", audit_rows_data(), args, c("resultsTable", "m1")), "cutpoint_1", "cutoff")
  audit_expect_rows(audit_rows("psychopdaROC", audit_rows_data(), args, c("resultsTable", "reversed")),
    "cutpoint_1", "no cutoff", blank = "cutpoint_1", note = none)
  audit_expect_rows(audit_rows("psychopdaROC", audit_rows_data(), args, c("sensSpecTable", "reversed")),
    c("1_pos", "1_neg"), "no matrix", blank = c("1_pos", "1_neg"), note = none)
  args <- utils::modifyList(args, list(dependentVars = "m1", subGroup = "site"))
  for (level in c("A", "Closed", "B")) {
    empty <- level == "Closed"
    audit_expect_rows(audit_rows("psychopdaROC", audit_rows_data(), args, c("resultsTable", paste("m1 :::", level))),
      "cutpoint_1", level, blank = if (empty) "cutpoint_1" else character(0))
    audit_expect_rows(audit_rows("psychopdaROC", audit_rows_data(), args, c("sensSpecTable", paste("m1 :::", level))),
      c("1_pos", "1_neg"), level, blank = if (empty) c("1_pos", "1_neg") else character(0))
  }
})

test_that("2026-12-31 [MEDIUM] lassologistic lays out its summary, intercept and comparison rows in .init()", {
  audit_skip_unloaded("lassologistic")
  skip_if_not_installed("glmnet")
  d <- audit_rows_data()
  args <- list(outcome = "gold", outcomeLevel = "Disease", explanatory = c("m1", "m2"), nfolds = 5, showModelComparison = TRUE)
  x <- audit_rows("lassologistic", d, args, "modelSummary")
  expect_length(x$init, 13)
  audit_expect_rows(x, x$init, "modelSummary")
  audit_expect_rows(audit_rows("lassologistic", d, args, "modelComparison"), c("penalized", "retained", "all"), "modelComparison")
  x <- audit_rows("lassologistic", d, args, "coefficients")
  expect_identical(x$init, "intercept")
  expect_identical(utils::tail(as.character(unlist(x$table$rowKeys)), 1), "intercept")

  # nothing retained: the refit row stays and says so
  set.seed(3)
  d$gold <- factor(sample(c("Healthy", "Disease"), nrow(d), TRUE), levels = c("Healthy", "Disease"))
  args <- utils::modifyList(args, list(explanatory = c("noise", "m2"), lambda = "lambda.1se"))
  audit_expect_rows(audit_rows("lassologistic", d, args, "modelComparison"), c("penalized", "retained", "all"),
    "nothing retained", blank = "retained", note = "Not computed: the penalized model retained no terms to refit.")

  # the exclusion causes are the only summary rows the data decide
  d$m2[1:5] <- NA
  x <- audit_rows("lassologistic", d, args, "modelSummary")
  expect_identical(setdiff(as.character(unlist(x$table$rowKeys)), x$init), "cause_predictor")
})

test_that("agreement shows no empty table before two raters are selected, and says why a ticked one stays empty", {
  audit_skip_unloaded("agreement")
  # User decision 2026-12-31.
  tables <- function(item) {
    if (!isTRUE(item$visible)) return(list())
    if (inherits(item, "Group")) return(unlist(lapply(item$items, tables), recursive = FALSE))
    if (inherits(item, "Table") || inherits(item, "Image")) list(item) else list()
  }
  rating <- function(shift) factor(c("Low", "Mid", "High")[1 + (0:29 + shift) %% 3], levels = c("Low", "Mid", "High"))
  d <- data.frame(a = rating(0), b = replace(rating(0), 1:4, "Mid"))
  build <- function(...) agreementClass$new(options = agreementOptions$new(...), data = d)
  run <- function(a) suppressWarnings(suppressMessages({ a$init(); a$run() }))
  one <- build(vars = "a", icc = TRUE, hierarchicalKappa = TRUE, varianceDecomposition = TRUE)
  one$init()
  expect_length(tables(one$results), 0)
  run(one)
  expect_length(tables(one$results), 0)
  two <- build(vars = c("a", "b"), icc = TRUE, hierarchicalKappa = TRUE, varianceDecomposition = TRUE)
  run(two)
  shown <- Filter(function(x) inherits(x, "Table"), tables(two$results))
  names(shown) <- vapply(shown, function(x) x$name, "")
  for (name in c("iccTable", "hierarchicalOverallTable", "varianceDecompositionTable")) {
    expect_true(name %in% names(shown), info = name)
    notes <- unlist(lapply(shown[[name]]$notes, function(x) x$note))
    expect_match(paste(notes, collapse = " "), "numeric|cluster", info = name)
  }
  # A run that can fill the table drops the reason.
  numeric <- agreementClass$new(options = agreementOptions$new(vars = c("a", "b"), icc = TRUE),
    data = data.frame(a = 1:30 + 0.5, b = 1:30 + rep(c(0.2, 0.9), 15)))
  run(numeric)
  expect_null(numeric$results$iccGroup$iccTable$notes$not_calculated)
})

test_that("psychopdaROC accepts a text variable as the subgroup", {
  audit_skip_unloaded("psychopdaROC")
  set.seed(2)
  y <- rep(0:1, each = 40)
  d <- data.frame(dx = factor(ifelse(y == 1, "P", "N")), m = rnorm(80, y), m2 = rnorm(80, y / 2), site = rep(c("A", "B"), 40))
  run <- function(data) {
    a <- psychopdaROCClass$new(options = psychopdaROCOptions$new(dependentVars = c("m", "m2"), classVar = "dx",
      positiveClass = "P", negativeClass = "N", subGroup = "site", bootstrapCI = TRUE, bootstrapReps = 200, run = TRUE), data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    list(a$results$aucSummaryTable$asDF, a$results$bootstrapCITable$asDF)
  }
  text <- run(d)
  expect_gt(nrow(text[[2]]), 0)
  expect_equal(text, run(transform(d, site = factor(site))))
})

# contr.poly names its terms .L and .Q; they were printed as if they were the second and third condition.
test_that("agreement compares every level of an ordered condition with the first", {
  audit_skip_unloaded("agreement")
  skip_if_not_installed("lme4")
  set.seed(3)
  base <- rnorm(60, 50, 10)
  cond <- factor(rep(c("low", "mid", "high"), 20), levels = c("low", "mid", "high"))
  d <- data.frame(R1 = base + rnorm(60, 0, 2), R2 = base + rnorm(60, 1, 2), R3 = base + rnorm(60, 0, 3)) + 2 * as.integer(cond)
  shown <- lapply(list(cond, factor(cond, ordered = TRUE)), function(x) {
    data <- cbind(d, cond = x)
    a <- agreementClass$new(options = agreementOptions$new(vars = c("R1", "R2", "R3"), mixedEffectsComparison = TRUE,
                                                           conditionVariable = "cond"), data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a$results$advancedGroup$mixedEffectsTable$asDF
  })
  expect_equal(shown[[2]], shown[[1]])
  expect_true(any(grepl("high", unlist(shown[[2]]))))
})

test_that("a refused decisioncombine run leaves the previous results in place", {
  audit_skip_unloaded("decisioncombine")
  set.seed(4)
  call <- function() factor(sample(c("neg", "pos"), 60, TRUE))
  d <- data.frame(gold = call(), t1 = call(), t2 = call())
  a <- decisioncombineClass$new(options = decisioncombineOptions$new(gold = "gold", goldPositive = "pos", test1 = "t1",
    test1Positive = "pos", test2 = "t2", test2Positive = "pos", showIndividual = TRUE), data = d)
  run <- function(data) {
    a$.__enclos_env__$private$.data <- data
    suppressWarnings(suppressMessages(a$.__enclos_env__$private$.run()))
  }
  suppressWarnings(suppressMessages(a$init()))
  run(d)
  seen <- function() list(a$results$combinationTable$asDF, a$results$combinationTableCI$asDF, a$results$individualTest1$visible,
                          a$results$individualTest1$test1Contingency$asDF)
  before <- seen()
  expect_true(any(unlist(lapply(before[[1]], is.numeric))))
  for (bad in list(d[0, ], transform(d, gold = replace(gold, seq_along(gold), NA)))) {
    expect_error(run(bad))
    expect_identical(seen(), before)
  }
})

# 2026-12-29 ClinicoPathDescriptives [LOW], same class: method text stood beside every result.
test_that("explanations wait for their checkbox and the cautions do not", {
  audit_skip_unloaded(c("cotest", "kappaSizeCI", "kappaSizePower"))
  run <- function(name, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data.frame())
    suppressWarnings(suppressMessages(a$run()))
    a$results
  }
  banners <- function(r) vapply(Filter(function(i) inherits(i, "Notice") && i$visible, r$items), function(i) i$content, character(1))
  panels <- list(cotest = "explanation", kappaSizeCI = c("methodology", "text2"), kappaSizePower = c("methodology", "text2"))
  for (name in names(panels)) {
    switch_on <- if (name == "cotest") list(showGuidance = TRUE) else list(showExplanations = TRUE)
    off <- run(name); on <- do.call(run, c(name, switch_on))
    for (item in panels[[name]]) {
      expect_false(off[[item]]$visible, info = paste(name, item))
      expect_true(on[[item]]$visible, info = paste(name, item))
      expect_gt(nchar(on[[item]]$content), 200)
    }
    expect_identical(banners(off), banners(on), info = name)
  }
  expect_match(paste(banners(run("kappaSizeCI")), collapse = " "), "not a guarantee", fixed = TRUE)
  # a design whose simulated power falls short says so with the explanations off
  short <- run("kappaSizePower", outcome = "2", kappa0 = 0.4, kappa1 = 0.6, props = "0.05, 0.95", raters = "5", alpha = 0.05, power = 0.8)
  expect_false(short$methodology$visible)
  expect_gt(length(banners(short)), 0)
})

# The same option has the same name in every analysis that offers it. A name that differs on purpose is not listed.
test_that("options shared by several analyses have one name", {
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "jamovi")), "source tree not available")
  shown <- function(analysis, option) {
    options <- yaml::read_yaml(file.path(root, "jamovi", paste0(analysis, ".a.yaml")))$options
    title <- Filter(function(o) identical(o$name, option), options)[[1]]$title
    walk <- function(x) {
      if (!is.list(x)) return()
      if (identical(x$name, option) && !is.null(x$label) && !identical(x$type, "RadioButton")) title <<- x$label
      for (child in x) walk(child)
    }
    walk(yaml::read_yaml(file.path(root, "jamovi", paste0(analysis, ".u.yaml"))))
    title
  }
  same <- list(
    fagan = c("Fagan nomogram", "cotest", "decision", "decisioncalculator"),
    fnote = c("Explanatory footnotes", "cotest", "decision", "decisioncalculator", "decisioncompare"),
    kappa0 = c("Anticipated kappa (\u03ba\u2080)", "kappaSizeCI", "kappaSizeFixedN"),
    pprob = c("Disease prevalence (between 0 and 1)", "decision", "decisioncalculator", "decisioncompare"),
    prevalence = c("Disease prevalence (between 0 and 1)", "cotest", "enhancedROC", "sequentialtests")
  )
  for (option in names(same)) for (analysis in same[[option]][-1]) {
    expect_identical(shown(analysis, option), same[[option]][1], info = paste(analysis, option))
  }
})
