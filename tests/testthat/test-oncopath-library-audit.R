find_oncopath_audit_root <- function() {
  candidates <- c(".", "..", "../..")
  for (candidate in candidates) {
    description <- file.path(candidate, "DESCRIPTION")
    if (!file.exists(description)) {
      next
    }
    package <- read.dcf(description, fields = "Package")[[1]]
    if (package %in% c("ClinicoPath", "OncoPath")) {
      return(normalizePath(candidate))
    }
  }
  NA_character_
}

oncopath_root <- find_oncopath_audit_root()
oncopath_file <- function(...) file.path(oncopath_root, ...)
read_oncopath <- function(...) {
  paste(readLines(oncopath_file(...), warn = FALSE), collapse = "\n")
}
skip_if_no_oncopath_source <- function() {
  skip_if(
    is.na(oncopath_root),
    "package source tree not available in the installed test context"
  )
}

# The analyses this audit covers. The umbrella keeps all of them; a parked one (T/P/D menuGroup) is
# deleted from the generated module, and a maintainer's checkout can be mid-removal. So each test
# audits the ones present and ends with a skip that names the rest: an absent file only says "cannot
# open the connection", and gating a whole test on one analysis hides the others. The helpers below
# are the ones in test-meddecide-library-audit.R.
# pathagreement (new after the v1.1.4 tag) joined 2026-11-27, once it met the same conventions.
audit_analyses <- c("diagnosticmeta", "ihcheterogeneity", "pathagreement", "swimmerplot", "waterfall")

# Which of `names` lack a file here; `files` are sprintf() templates relative to `root`. Matched
# against list.files(), not file.exists(): macOS disks ignore case, so file.exists() finds a
# misspelt name there and Linux CI does not.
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

test_that("OncoPath analyses and manifest use library-ready versions", {
  skip_if_no_oncopath_source()
  pkg_name <- unname(read.dcf(oncopath_file("DESCRIPTION"), fields = "Package")[[1]])
  skip_if(pkg_name != "OncoPath", "analysis version verification belongs to OncoPath")
  absent <- audit_absent(oncopath_root, audit_analyses, "jamovi/%s.a.yaml")
  analysis_files <- file.path(
    oncopath_root,
    "jamovi",
    sprintf("%s.a.yaml", setdiff(audit_analyses, absent))
  )

  # The invariant is that every manifest agrees with DESCRIPTION -- not that the
  # version is any particular literal. Pinning "1.0.0" here broke on every release.
  pkg_version <- unname(read.dcf(oncopath_file("DESCRIPTION"), fields = "Version")[[1]])
  # jamovi requires the analysis version to be x.y.z, so _updateModules.R writes the
  # first THREE components of the package version (1.0.53.01 -> 1.0.53) into .a.yaml.
  analysis_version <- paste(strsplit(pkg_version, ".", fixed = TRUE)[[1]][1:3], collapse = ".")
  for (analysis_file in analysis_files) {
    schema <- paste(readLines(analysis_file, warn = FALSE), collapse = "\n")
    expect_match(schema, paste0("version: '", analysis_version, "'"), fixed = TRUE)
  }
  expect_match(read_oncopath("jamovi", "0000.yaml"),
               paste0("version: ", pkg_version), fixed = TRUE)
  audit_skip_absent(absent, oncopath_root)
})

test_that("disabled clinical presets and orphan stage migration files stay removed", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, c("swimmerplot", "waterfall"), c("jamovi/%s.a.yaml", "R/%s.b.R"))
  if (!"swimmerplot" %in% absent) {
    swimmer_schema <- read_oncopath("jamovi", "swimmerplot.a.yaml")
    swimmer_source <- read_oncopath("R", "swimmerplot.b.R")
    expect_false(grepl("clinicalPreset", swimmer_schema, fixed = TRUE))
    expect_false(grepl("clinicalPreset", swimmer_source, fixed = TRUE))
  }
  if (!"waterfall" %in% absent) {
    waterfall_schema <- read_oncopath("jamovi", "waterfall.a.yaml")
    waterfall_source <- read_oncopath("R", "waterfall.b.R")
    expect_false(grepl("clinicalPreset", waterfall_schema, fixed = TRUE))
    expect_false(grepl("clinicalPreset", waterfall_source, fixed = TRUE))
    expect_false(grepl("Clinical Presets", waterfall_source, fixed = TRUE))
  }

  orphan_names <- c(
    "stagemigration.a.yaml",
    "stagemigration.r.yaml",
    "stagemigration.u.yaml"
  )
  stage_schema_exists <- file.exists(file.path(oncopath_root, "jamovi", orphan_names))
  stage_source_exists <- file.exists(file.path(
    oncopath_root,
    "R",
    c("stagemigration.b.R", "stagemigration.h.R")
  ))
  package <- read.dcf(oncopath_file("DESCRIPTION"), fields = "Package")[[1]]
  if (package == "OncoPath") {
    expect_false(any(stage_schema_exists))
    expect_false(any(stage_source_exists))
  } else {
    expect_true(all(stage_schema_exists))
    expect_true(all(stage_source_exists))
  }
  audit_skip_absent(absent, oncopath_root)
})

test_that("umbrella updater keeps the production OncoPath helper boundary minimal", {
  skip_if_no_oncopath_source()
  package <- read.dcf(oncopath_file("DESCRIPTION"), fields = "Package")[[1]]
  skip_if(package == "OncoPath", "updater configuration belongs to the umbrella")
  config_path <- oncopath_file("_updateModules_config.yaml")
  plan_path <- oncopath_file("_updateModules_plan.R")
  skip_if_not(file.exists(config_path) && file.exists(plan_path), "updater unavailable")

  # Helpers are computed from what OncoPath's analyses use, not listed by hand.
  planner <- new.env(parent = globalenv())
  sys.source(plan_path, envir = planner)
  cfg <- yaml::read_yaml(config_path)
  routes <- planner$route_analyses(oncopath_root, cfg$modules, unlist(cfg$umbrella_only_suffixes))
  analyses <- routes$analysis[routes$module %in% "OncoPath"]
  # Nothing unexpected ships. An audited analysis routed elsewhere is parked (T/P/D) and takes its
  # helpers with it, so the exact helper set holds for the full set only; the skip at the end names it.
  expect_equal(setdiff(analyses, audit_analyses), character(0))
  parked <- setdiff(audit_analyses, analyses)
  # sprintf(), not paste0(): paste0(character(0), ".b.R") is ".b.R", a file that is never there
  helpers <- planner$resolve_helpers(planner$index_r_sources(oncopath_root),
                                     sprintf("%s.b.R", analyses), ignore = character())
  expect_equal(helpers$errors, character(0))
  # swimmerplot needs only the follow-up estimator; the RECIST and IHC engines,
  # the survival formula and event-coding helpers must not leak into OncoPath.
  # utils-native-notices.R: the notice renderer all five analyses share (library-audit 2026-12-29 OncoPath [LOW])
  # utils-eventindicator.R: .callerTranslator(), which the follow-up estimator (utils-followup.R) calls.
  # pathagreement-*.R, utils-reader-resampling.R, utils-diagnostic-comparator.R: pathagreement's own engine.
  allowed <- c("utils.R", "utils-followup.R", "utils-patient-ids.R", "swimmerplot-html.R", "utils-native-notices.R",
               "utils-eventindicator.R", "utils-reader-resampling.R", "utils-diagnostic-comparator.R",
               sprintf("pathagreement-%s.R", c("bootstrap", "reader-data", "reader-long", "reader-metrics",
                                               "reader-report", "reader-status", "reader-transitions")))
  expect_equal(setdiff(helpers$files, allowed), character(0))
  if (length(parked) == 0) expect_setequal(helpers$files, allowed)

  # zzz_imports.R is hand-maintained in OncoPath: never written or deleted.
  expect_true(grepl(planner$.PLAN_KEEP_R, "zzz_imports.R"))

  # The invariant is that nothing OncoPath ships still needs a pruned package -- not that the
  # list is any particular literal. Pinning c("cluster", "tidyr") went stale the moment psych
  # and stringr were added, the same way pinning "1.0.0" above broke on every release.
  utils_path <- oncopath_file("_updateModules_utils.R")
  skip_if_not(file.exists(utils_path), "updater utils unavailable")
  sys.source(utils_path, envir = planner)
  shipped <- file.path(oncopath_root, "R", c(sprintf("%s.b.R", analyses), helpers$files))
  expect_equal(planner$prune_conflicts(cfg$modules$OncoPath$prune_imports, shipped), character(0))

  # The one literal worth pinning. `%>%` is used bare in waterfall.b.R and swimmerplot.b.R,
  # so no source scan can tie it to magrittr -- pruning it is what left `waterfall` unable to
  # run in jamovi at all (2026-09-16, CRITICAL).
  expect_false("magrittr" %in% unlist(cfg$modules$OncoPath$prune_imports, use.names = FALSE))
  if (length(parked))
    testthat::skip(paste0("not routed to OncoPath (parked): ", paste(parked, collapse = ", ")))
})

test_that("swimmer controls and errors follow jamovi UI and i18n conventions", {
  skip_if_no_oncopath_source()
  audit_skip_absent(audit_absent(oncopath_root, "swimmerplot", c("jamovi/%s.a.yaml", "R/%s.b.R")), oncopath_root)
  schema <- read_oncopath("jamovi", "swimmerplot.a.yaml")
  source <- read_oncopath("R", "swimmerplot.b.R")

  expect_match(schema, 'title: "Person-time analysis"', fixed = TRUE)
  expect_match(schema, 'title: "Response analysis"', fixed = TRUE)
  expect_false(grepl('title: "Include ', schema, fixed = TRUE))
  expect_false(grepl('.("Error:")', source, fixed = TRUE))
  # jamovi's error banner shows the message; the panel does not repeat it in a red box.
  expect_false(grepl("<strong>Error:</strong>", source, fixed = TRUE))
})

test_that("diagnostic SROC labels match the implemented mada model", {
  skip_if_no_oncopath_source()
  audit_skip_absent(audit_absent(oncopath_root, "diagnosticmeta",
                                 c("jamovi/%s.a.yaml", "jamovi/%s.r.yaml", "R/%s.b.R")), oncopath_root)
  analysis_schema <- read_oncopath("jamovi", "diagnosticmeta.a.yaml")
  result_schema <- read_oncopath("jamovi", "diagnosticmeta.r.yaml")
  source <- read_oncopath("R", "diagnosticmeta.b.R")

  expect_match(analysis_schema, "Proportional-hazards SROC analysis", fixed = TRUE)
  expect_match(result_schema, "Proportional-Hazards SROC Model Results", fixed = TRUE)
  expect_match(source, "mada::phm(mada_data, correction = 0.5", fixed = TRUE)
  expect_match(source, "Diagnostic accuracy parameter (theta)", fixed = TRUE)
  expect_match(source, "Between-study variance (tau^2)", fixed = TRUE)
  expect_false(grepl("HSROC Threshold", source, fixed = TRUE))
  expect_false(grepl("HSROC Accuracy", source, fixed = TRUE))
})

test_that("auxiliary meta-analysis honors options and guards infinite values", {
  skip_if_no_oncopath_source()
  audit_skip_absent(audit_absent(oncopath_root, "diagnosticmeta"), oncopath_root)
  source <- read_oncopath("R", "diagnosticmeta.b.R")

  expect_match(source, ".metaforMethod = function", fixed = TRUE)
  expect_match(source, ".metaforLevel = function", fixed = TRUE)
  expect_match(source, "level = rma_level", fixed = TRUE)
  expect_match(source, "method = rma_method", fixed = TRUE)
  expect_match(source, "is.finite(analysis_data$var_logit_sens)", fixed = TRUE)
  expect_match(source, "is.finite(analysis_data$var_logit_spec)", fixed = TRUE)
  expect_match(source, "were kept by adding 0.5 to all four of their cells", fixed = TRUE)
})

test_that("diagnostic source remains ASCII-clean and renders real symbols", {
  skip_if_no_oncopath_source()
  audit_skip_absent(audit_absent(oncopath_root, "diagnosticmeta"), oncopath_root)
  path <- oncopath_file("R", "diagnosticmeta.b.R")
  bytes <- readBin(path, what = "raw", n = file.info(path)$size)

  expect_false(any(as.integer(bytes) > 127L))
  source <- rawToChar(bytes)
  code <- paste(
    strsplit(source, "\n", fixed = TRUE)[[1]][
      !grepl("^\\s*#", strsplit(source, "\n", fixed = TRUE)[[1]])
    ],
    collapse = "\n"
  )
  # &lt; &gt; &amp; are REQUIRED to keep the HTML well-formed; what must not appear is
  # an entity standing in for a symbol, which is what [[GE]]/[[TIMES]] exist for.
  expect_false(grepl("&(?!lt;|gt;|amp;)[A-Za-z]+;", code, perl = TRUE))
  expect_false(grepl("&#[0-9A-Fa-fxX]+;", code))
  expect_match(source, '"[[GE]]" = intToUtf8(0x2265)', fixed = TRUE)
  expect_match(source, '"[[TIMES]]" = intToUtf8(0x00D7)', fixed = TRUE)
  expect_match(source, "private$.renderSymbols(html)", fixed = TRUE)
})

test_that("ggswim is selectively imported from a reproducible revision", {
  skip_if_no_oncopath_source()
  audit_skip_absent(audit_absent(oncopath_root, "swimmerplot"), oncopath_root)
  description <- read_oncopath("DESCRIPTION")
  swimmer_source <- read_oncopath("R", "swimmerplot.b.R")

  expect_match(
    description,
    "CHOP-CGTInformatics/ggswim@b3c67a0796a850624745a439cac33d981d83e1dc",
    fixed = TRUE
  )
  expect_match(swimmer_source, "@importFrom ggswim", fixed = TRUE)
  expect_false(grepl("@import ggswim", swimmer_source, fixed = TRUE))
})

test_that("the jmvcore .() translator is imported by the file set that uses it", {
  skip_if_no_oncopath_source()
  # `.` resolves only from the module's own namespace or its imports -- Imports:
  # jmvcore puts nothing in scope, exactly like `%>%`. The umbrella hides it: some
  # other .b.R always carries the tag. OncoPath does not, since waterfall (which did
  # carry it) moved to JamoviTest and left swimmerplot alone in the module.
  audit_skip_absent(audit_absent(oncopath_root, "swimmerplot", c("R/%s.b.R", "R/%s-html.R")), oncopath_root)
  sources <- c(read_oncopath("R", "swimmerplot.b.R"),
               read_oncopath("R", "swimmerplot-html.R"))
  expect_true(any(grepl("(^|[^A-Za-z0-9._$@])\\.\\(", sources)))
  expect_true(any(grepl("@importFrom jmvcore\\b[^\n]*(\\s|,)\\.(\\s|$)", sources)))
})

test_that("standalone OncoPath metadata is internally consistent", {
  skip_if_no_oncopath_source()
  package <- read.dcf(oncopath_file("DESCRIPTION"), fields = "Package")[[1]]
  skip_if(package != "OncoPath")

  description <- read.dcf(oncopath_file("DESCRIPTION"))
  citation <- read_oncopath("CITATION.cff")

  pkg_version <- unname(description[1, "Version"])
  # any version R itself accepts -- the repo ships 4-component dev versions (1.0.53.01)
  expect_false(is.na(numeric_version(pkg_version, strict = FALSE)))
  expect_match(citation, 'title: "OncoPath:', fixed = TRUE)
  expect_match(citation, paste0('version: "', pkg_version, '"'), fixed = TRUE)
  expect_match(citation, "https://github.com/sbalci/OncoPath/", fixed = TRUE)

  removed_imports <- c("boot", "cmprsk", "haven", "Hmisc", "maxstat", "survminer", "survRM2")
  imports <- trimws(strsplit(description[1, "Imports"], ",", fixed = TRUE)[[1]])
  expect_false(any(removed_imports %in% imports))
})

test_that("diagnostic models honor estimator choices and zero-cell guards", {
  audit_skip_unloaded("diagnosticmeta")

  data <- data.frame(
    study = paste0("S", seq_len(8)),
    tp = c(45, 38, 52, 41, 33, 47, 50, 44),
    fp = c(5, 8, 6, 9, 7, 4, 10, 6),
    fn = c(7, 10, 5, 8, 11, 6, 9, 7),
    tn = c(93, 84, 87, 82, 89, 95, 81, 90),
    covariate = seq_len(8)
  )

  result <- diagnosticmeta(
    data = data,
    study = "study",
    true_positives = "tp",
    false_positives = "fp",
    false_negatives = "fn",
    true_negatives = "tn",
    covariate = "covariate",
    bivariate_analysis = TRUE,
    hsroc_analysis = TRUE,
    heterogeneity_analysis = TRUE,
    meta_regression = TRUE,
    confidence_level = 90,
    method = "fixed",
    zero_cell_correction = "none",
    # These three panels are only built when their own option is ticked
    # (2026-09-20: they used to be built unconditionally, about 31 KB of HTML
    # written into every .omv whether or not anyone could see it). The symbol
    # assertions below read their content, so the boxes have to be ticked.
    show_interpretation = TRUE,
    show_methodology = TRUE,
    show_plot_explanations = TRUE
  )

  phm <- as.data.frame(result$hsrocresults)
  bivariate <- as.data.frame(result$bivariateresults)
  heterogeneity <- as.data.frame(result$heterogeneity)
  expect_identical(
    phm$parameter[1:2],
    c(
      "Diagnostic accuracy parameter (theta)",
      "Between-study variance (tau^2)"
    )
  )
  expect_equal(nrow(bivariate), 5)
  expect_true(all(is.finite(bivariate$estimate)))
  expect_true(all(is.finite(bivariate$ci_lower)))
  expect_true(all(is.finite(bivariate$ci_upper)))
  expect_equal(heterogeneity$tau_squared, c(0, 0))

  symbol_outputs <- c(
    result$interpretation$content,
    result$about$content,
    result$funnelplot_explanation$content
  )
  # Assert the panels are populated BEFORE asserting what is in them: an option-gated
  # panel returns "", which silently satisfies the "&#" check and turns the two symbol
  # checks into cryptic failures that name the symbol rather than the empty panel.
  expect_true(all(nzchar(symbol_outputs)))
  expect_true(any(grepl(intToUtf8(0x2265), symbol_outputs, fixed = TRUE)))
  expect_true(any(grepl(intToUtf8(0x00D7), symbol_outputs, fixed = TRUE)))
  expect_false(any(grepl("&#", symbol_outputs, fixed = TRUE)))

  zero_data <- data
  zero_data$tp[1] <- 0
  zero_data$fn[2] <- 0
  zero_data$tn[3] <- 0
  zero_result <- diagnosticmeta(
    data = zero_data,
    study = "study",
    true_positives = "tp",
    false_positives = "fp",
    false_negatives = "fn",
    true_negatives = "tn",
    bivariate_analysis = FALSE,
    hsroc_analysis = FALSE,
    heterogeneity_analysis = TRUE,
    method = "reml",
    zero_cell_correction = "none"
  )
  zero_heterogeneity <- as.data.frame(zero_result$heterogeneity)
  expect_equal(nrow(zero_heterogeneity), 2)
  expect_true(all(is.finite(zero_heterogeneity$q_statistic)))
})

# library-audit 2026-09-16 OncoPath [MEDIUM] DONE: catalogs hold only this module's strings
#   (_updateModules build_module() runs jmvtools::i18nUpdate() after copying the umbrella catalog)
test_that("translation catalog references only this module's sources", {
  skip_if_no_oncopath_source()
  # i18nUpdate() rewrites every "#: <source>" line, so a reference to an R file or analysis
  # this package does not have means the catalog was inherited, not extracted from here.
  pot <- readLines(oncopath_file("jamovi", "i18n", "catalog.pot"), warn = FALSE)
  refs <- unlist(strsplit(sub("^#: ", "", grep("^#: ", pot, value = TRUE)), " ", fixed = TRUE))
  refs <- sub(":[0-9]+$", "", refs)
  # jamovi/js/<name>.events.js strings are extracted too; keep their path, as for R/ files.
  owners <- unique(ifelse(startsWith(refs, "R/") | startsWith(refs, "jamovi/js/"), refs, sub("[/.].*$", "", refs)))
  analyses <- sub("\\.a\\.yaml$", "", list.files(oncopath_file("jamovi"), "\\.a\\.yaml$"))
  known <- c(file.path("R", list.files(oncopath_file("R"))),
             file.path("jamovi", "js", list.files(oncopath_file("jamovi", "js"))), analyses, "package")
  expect_gt(length(owners), 0)
  # A parked analysis keeps its strings until the next i18nUpdate(): a reference to an audited
  # analysis absent here, or to an R file named for it, is that, not an inherited catalog.
  unknown <- setdiff(owners, known)
  parked <- unknown[sub("^R/([^.-]+).*$", "\\1", unknown) %in% audit_absent(oncopath_root, audit_analyses)]
  expect_equal(setdiff(unknown, parked), character(0))
  audit_skip_absent(unique(sub("^R/([^.-]+).*$", "\\1", parked)), oncopath_root,
                    paste("the catalog still cites", paste(parked, collapse = ", ")))
})

# library-audit 2026-09-16 OncoPath [LOW] DONE: requiresData: true only where the renderer, or a
#   private$ helper it calls, reads self$data (guide section 15)
test_that("images declare requiresData exactly when their renderer reads self$data", {
  skip_if_no_oncopath_source()
  # jmvcore nulls the data once .run() returns and re-reads it for a redraw or export only
  # for an Image that asks. Missing flag: the plot errors on resize/.omv reopen/export.
  # Surplus flag: the whole dataset is re-read for a plot drawn from image$state.
  absent <- audit_absent(oncopath_root, audit_analyses, c("R/%s.b.R", "jamovi/%s.r.yaml"))
  images <- 0
  mismatches <- character()
  for (name in setdiff(audit_analyses, absent)) {
    src <- sub("#.*$", "", readLines(oncopath_file("R", paste0(name, ".b.R")), warn = FALSE))
    heads <- grep("^\\s*\\.[A-Za-z_][A-Za-z0-9_.]*\\s*=\\s*function\\s*\\(", src)
    ends <- c(heads[-1] - 1, length(src))
    body <- stats::setNames(
      lapply(seq_along(heads), function(i) paste(src[heads[i]:ends[i]], collapse = "\n")),
      sub("^\\s*(\\.[A-Za-z_][A-Za-z0-9_.]*).*$", "\\1", src[heads])
    )
    walk <- function(x) {
      if (!is.list(x)) return(invisible())
      if (identical(x[["type"]], "Image") && !is.null(x[["renderFun"]])) {
        images <<- images + 1
        rf <- x[["renderFun"]]
        # Restore guard (same rule as release_gate.py check_requires_data): a helper that opens with
        # `if (private$.flag ...) return(...)`, where the renderer first calls a method setting
        # `private$.flag <- TRUE`, answers from saved state and never reaches its self$data reads.
        rf_calls <- sub("^private\\$", "", regmatches(body[[rf]] %||% "", gregexpr(
          "private\\$\\.[A-Za-z_][A-Za-z0-9_.]*(?=\\s*\\()", body[[rf]] %||% "", perl = TRUE))[[1]])
        restored <- unique(unlist(lapply(intersect(rf_calls, names(body)), function(g)
          sub("^private\\$(\\S+?)\\s*<-.*$", "\\1", regmatches(body[[g]], gregexpr(
            "private\\$\\.[A-Za-z_][A-Za-z0-9_.]*\\s*<-\\s*TRUE\\b", body[[g]], perl = TRUE))[[1]]))))
        guard <- "^[^{]*\\{\\s*if\\s*\\(\\s*private\\$(\\.[A-Za-z_][A-Za-z0-9_.]*)\\b.*?\\)\\s*return\\s*\\("
        todo <- rf
        seen <- character()
        reads <- FALSE
        while (length(todo) && !reads) {
          f <- todo[1]
          todo <- todo[-1]
          if (f %in% seen || !f %in% names(body)) next
          seen <- c(seen, f)
          if (f != rf) {
            g <- regmatches(body[[f]], regexec(guard, body[[f]], perl = TRUE))[[1]]
            if (length(g) && g[2] %in% restored) next
          }
          reads <- grepl("self\\$data\\b|self\\$readDataset|private\\$\\.data\\b", body[[f]], perl = TRUE)
          calls <- regmatches(body[[f]], gregexpr("private\\$\\.[A-Za-z_][A-Za-z0-9_.]*(?=\\s*\\()",
                                                  body[[f]], perl = TRUE))[[1]]
          todo <- c(todo, sub("^private\\$", "", calls))
        }
        if (reads != isTRUE(x[["requiresData"]]))
          mismatches <<- c(mismatches, sprintf("%s:%s (requiresData %s, renderer %s self$data)",
                                               name, x[["name"]], isTRUE(x[["requiresData"]]),
                                               if (reads) "reads" else "never reads"))
      }
      for (item in x) walk(item)
    }
    walk(yaml::read_yaml(oncopath_file("jamovi", paste0(name, ".r.yaml"))))
  }
  # The floor proves the walk found the images, without which no mismatch could show. A parked
  # analysis takes its images with it, so it holds for the full set; the skip names what is missing.
  if (length(absent) == 0) expect_gt(images, 0)
  expect_equal(mismatches, character(0))
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-09-16 OncoPath [LOW] PARTIAL: no .() padding anywhere, and the report-sentence builders
#   splice nothing; DEFERRED noun phrases spliced elsewhere (ihcheterogeneity, swimmerplot, .methodTitle);
#   revisit when those sentences are next rewritten or translated (guide section 9)
test_that("report sentences translate as whole sentences", {
  skip_if_no_oncopath_source()
  # Separators belong to the joining code: a translator cannot see a trailing space.
  lead <- "\\.\\(\\s*\"(?:[\\s,;:]|\\.(?!\\.\\.))"
  trail <- "\\.\\(\\s*\"[^\"\\n]*\\s\"\\s*[,)]"
  absent <- audit_absent(oncopath_root, audit_analyses)
  padded <- character()
  for (name in setdiff(audit_analyses, absent)) {
    src <- readLines(oncopath_file("R", paste0(name, ".b.R")), warn = FALSE)
    hit <- !grepl("^\\s*#", src) & (grepl(lead, src, perl = TRUE) | grepl(trail, src, perl = TRUE))
    padded <- c(padded, sprintf("%s.b.R:%d", name, which(hit)))
  }
  expect_equal(padded, character(0))

  # Pseudo-translate every .() string as \u00ab...\u00bb. A translated word spliced into a
  # translated sentence then nests, padding shows inside the marks, and logic that compares
  # a translated word with English breaks (LR+ not estimable printed "Inf" in Turkish).
  # Each analysis runs when its class is loaded, so one that is parked leaves the other covered.
  wanted <- c("diagnosticmeta", "ihcheterogeneity")
  loaded <- audit_loaded(setdiff(wanted, absent))
  if (length(loaded) == 0) {
    audit_skip_absent(absent, oncopath_root)
    audit_skip_unloaded(wanted)
  }
  literals <- character()
  collect <- function(e) {
    if (is.call(e) && identical(e[[1]], as.name(".")) && length(e) >= 2 && is.character(e[[2]]))
      literals <<- c(literals, e[[2]])
    if (is.call(e) || is.expression(e) || is.pairlist(e) || is.list(e))
      for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) collect(e[[i]])
  }
  for (name in setdiff(wanted, absent))
    collect(parse(oncopath_file("R", paste0(name, ".b.R")), keep.source = FALSE, encoding = "UTF-8"))
  messages <- lapply(unique(literals), function(s) list(paste0("\u00ab", s, "\u00bb")))
  names(messages) <- unique(literals)

  pkg <- get(paste0(loaded[1], "Options"))$new()$.__enclos_env__$private$.package
  cache <- get(".i18n", envir = asNamespace("jmvcore"))
  old_pkg <- if (pkg %in% names(cache)) cache[[pkg]] else NULL
  cache[[pkg]] <- new.env()
  cache[[pkg]][["xx"]] <- list(locale_data = list(messages = messages))
  old_lang <- Sys.getenv("LANGUAGE")
  Sys.setenv(LANGUAGE = "xx")
  on.exit({
    Sys.setenv(LANGUAGE = old_lang)
    if (is.null(old_pkg)) rm(list = pkg, envir = cache) else cache[[pkg]] <- old_pkg
  }, add = TRUE)
  # Options fix their language when constructed, so build the analyses after LANGUAGE is set.
  outputs <- character()
  if ("diagnosticmeta" %in% loaded) {
    dm <- diagnosticmetaClass$new(options = diagnosticmetaOptions$new(), data = data.frame())
    dp <- dm$.__enclos_env__$private
    outputs <- c(
      outputs,
      dp$.getInterpretationText(95, 96, 24, 0.05, c(91, 97), c(80, 99)),
      dp$.getInterpretationText(85, 92, 10.6, 0.16),
      dp$.getInterpretationText(75, 70, 3, 0.4),
      dp$.getInterpretationText(60, 100, Inf, 0.8),
      dp$.getInterpretationText(96, 50, 1.9, NaN)
    )
  }
  if ("ihcheterogeneity" %in% loaded) {
    ih <- ihcheterogeneityClass$new(options = ihcheterogeneityOptions$new(), data = data.frame())
    ip <- ih$.__enclos_env__$private
    # A partial metrics list (as before) and full ones that reach the per-region,
    # material-bias, equivalence and ICC branches of the copy-ready builder.
    bias_row <- function(name, pooled, rel, material, equivalent, constant = FALSE)
      list(name = name, pooled = pooled, mean_diff = rel / 2, rel = rel, ci = c(rel / 2 - 1, rel / 2 + 1),
           rel_ci = c(rel - 2, rel + 2), rel_ci90 = c(rel - 1.5, rel + 1.5), loa = c(-8, 9), p_holm = 0.002,
           rel_ci_material = c(rel - 2.5, rel + 2.5), level_material = 1 - 0.10 / 3,
           adjusted = TRUE, material = material, equivalent = equivalent, constant = constant,
           comparator = "reference")
    # without a reference the rows are pairs of regions (2026-10-19)
    pair_row <- function(name, comparator, rel, material, equivalent)
      modifyList(bias_row(name, FALSE, rel, material, equivalent), list(comparator = comparator))
    pair_sets <- list(
      list(pair_row("B", "A", 0.2, FALSE, TRUE), pair_row("C", "A", 7, TRUE, FALSE), pair_row("C", "B", 6.8, TRUE, FALSE)),
      list(pair_row("B", "A", 6, TRUE, FALSE), pair_row("C", "A", 1, FALSE, FALSE), pair_row("C", "B", -5.5, TRUE, FALSE)))
    # a difference shown to change with the level (proportional bias), material or not
    level_row <- function(name, material)
      modifyList(bias_row(name, FALSE, 1, material, FALSE),
                 list(prop_shown = TRUE, material_ok = TRUE, mean_material = FALSE, margin_abs = 2.5, ref_mean = 50,
                      prop = list(fit = c(3, -4), ends = c(25, 75), slope = -0.14, p = 0.001),
                      end_ci90 = rbind(c(1, 5), c(-6, -2))))
    for (ref in c(TRUE, FALSE)) for (r in c(0.95, 0.82, 0.72, 0.4)) {
      m <- list(has_reference = ref, overall_corr = r, within_cv = 12, bias_p = 0.2,
                n_cases = 30, n_biopsies = 4)
      outputs <- c(outputs, ip$.generateReportSentences(m, 20, 0.90))
      for (rows in list(
        list(bias_row("b1", FALSE, -12, TRUE, FALSE), bias_row("b2", FALSE, 9, TRUE, FALSE), bias_row(NA, TRUE, -1, FALSE, FALSE)),
        list(bias_row(NA, TRUE, 7, TRUE, FALSE, constant = TRUE)),
        list(bias_row("b1", FALSE, 1, FALSE, TRUE), bias_row("b2", FALSE, 2, FALSE, FALSE)),
        list(level_row("b3", TRUE), bias_row("b1", FALSE, -12, TRUE, FALSE)),
        list(level_row("b3", FALSE), bias_row("b1", FALSE, 1, FALSE, TRUE)))) {
        full <- c(m, list(icc = 0.81, icc_lower = 0.7, icc_upper = 0.9, icc_method = "icc", icc_n = 28,
                          icc_dropped = if (ref) "b4 (n = 3)" else character(0),
                          overall_ci = c(r - 0.1, min(r + 0.03, 0.99)), verdict_corr = r - 0.05,
                          ref_corr = if (ref) c(b1 = r, b2 = r - 0.05) else NULL, min_ref_name = "b2",
                          bias_rows = if (ref) rows else pair_sets[[1 + (r < 0.8)]],
                          bias_material = any(vapply(if (ref) rows else pair_sets[[1 + (r < 0.8)]], function(x) x$material, TRUE)),
                          bias_equivalent = FALSE, reference_constant = FALSE))
        outputs <- c(outputs, ip$.generateReportSentences(full, 20, 0.90),
                     ip$.generateRecommendations(full, 20))
      }
    }
  }
  expect_true(all(grepl("\u00ab", outputs)))                       # the pseudo-catalog was used
  expect_equal(grep("\u00ab[^\u00bb]*\u00ab", outputs, value = TRUE), character(0))   # nothing spliced
  expect_equal(grep("\\s\u00bb|\u00ab\\s", outputs, value = TRUE), character(0))     # no padding
  expect_equal(grep("\\b(Inf|NaN|NA)\\b", outputs, value = TRUE), character(0))
  audit_skip_absent(absent, oncopath_root)
  audit_skip_unloaded(wanted)
})

# library-audit 2026-09-16 OncoPath [LOW] DONE: NEWS.md has a section for the DESCRIPTION version;
#   _updateModules.R bumps Version: on every regeneration and never writes NEWS.md
test_that("NEWS.md has a section for the version DESCRIPTION declares", {
  skip_if_no_oncopath_source()
  package <- read.dcf(oncopath_file("DESCRIPTION"), fields = "Package")[[1]]
  skip_if(package != "OncoPath", "the umbrella keeps its own NEWS.md")
  version <- unname(read.dcf(oncopath_file("DESCRIPTION"), fields = "Version")[[1]])
  headings <- grep("^#{1,2} ", readLines(oncopath_file("NEWS.md"), warn = FALSE), value = TRUE)
  # the exact version: 1.0.82 must not satisfy 1.0.82.02, nor 1.0.8 satisfy 1.0.81
  pattern <- paste0("(^|[^0-9.])", gsub(".", "\\.", version, fixed = TRUE), "([^0-9.]|$)")
  expect_true(any(grepl(pattern, headings)),
              info = paste0("DESCRIPTION ", version, "; newest NEWS.md heading: ", headings[1]))
})

# library-audit 2026-09-16 OncoPath [INFO] DONE: no TODO comments; a .() string survives jmvcore's
#   translator intact when no catalog entry matches (" [..]" is read as a context and cut off)
test_that("translatable strings survive the translator and no TODO comments remain", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses)
  # helpers ship with the analyses that use them, so a parked analysis can take one along
  helpers <- c("swimmerplot-html.R", "utils-followup.R", "utils.R")
  files <- file.path("R", c(sprintf("%s.b.R", setdiff(audit_analyses, absent)),
                            intersect(helpers, list.files(oncopath_file("R")))))
  # the floors (here and on the literal count) are the full set's: a parked analysis takes its
  # files and strings with it, and the skip at the end names it
  if (length(absent) == 0) expect_gt(length(files), 3)

  todo <- character()
  literals <- character()
  collect <- function(e) {
    if (is.call(e) && identical(e[[1]], as.name(".")) && length(e) >= 2 && is.character(e[[2]]))
      literals <<- c(literals, e[[2]])
    if (is.call(e) || is.expression(e) || is.pairlist(e) || is.list(e))
      for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) collect(e[[i]])
  }
  for (f in files) {
    src <- readLines(oncopath_file(f), warn = FALSE)
    hit <- grep("^\\s*#.*\\b(TODO|FIXME)\\b", src)
    todo <- c(todo, sprintf("%s:%d", f, hit))
    collect(parse(oncopath_file(f), keep.source = FALSE, encoding = "UTF-8"))
  }
  expect_equal(todo, character(0))

  # An Options object with no package has no catalog: the worst case for every language.
  options <- jmvcore::Options$new()
  literals <- unique(literals)
  cut_short <- literals[vapply(literals, function(s) !identical(options$translate(s), s), logical(1))]
  if (length(absent) == 0) expect_gt(length(literals), 1000)
  expect_equal(unname(cut_short), character(0))
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-09-16 OncoPath [INFO] REJECTED: native notice element (see .addNotice, guide section 13);
#   what HTML can do here holds: notice titles inherit, an opaque background sets its own text colour
test_that("HTML panels stay readable in jamovi's dark theme", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses)
  helpers <- c("swimmerplot-html.R", "utils-followup.R", "utils.R")
  files <- file.path("R", c(sprintf("%s.b.R", setdiff(audit_analyses, absent)),
                            intersect(helpers, list.files(oncopath_file("R")))))
  opaque <- "background(-color)?:\\s*(#[0-9A-Fa-f]{3,8}|(?!rgba|transparent|inherit|none)[a-z]+)\\b"
  own_colour <- "(^|[;'\" ])color:\\s*(?!inherit)[#a-z]"
  unreadable <- character()
  for (f in files) {
    src <- readLines(oncopath_file(f), warn = FALSE)
    for (i in grep(opaque, src, perl = TRUE)) {
      # In the dark theme inherited text is light: a pale opaque card without its own
      # text colour becomes unreadable. Translucent rgba() tints follow the theme.
      styles <- regmatches(src[i], gregexpr("style=(['\"])[^'\"]*\\1", src[i], perl = TRUE))[[1]]
      if (!length(styles)) styles <- src[i]
      if (any(grepl(opaque, styles, perl = TRUE) & !grepl(own_colour, styles, perl = TRUE)))
        unreadable <- c(unreadable, sprintf("%s:%d", f, i))
    }
    # Notice titles sit on a translucent tint: a fixed hue there fell to 2.7-2.9:1 on the
    # dark theme (#dc2626, #2563eb), so the title text must follow the pane.
    body <- paste(src, collapse = "\n")
    start <- regexpr("\\.renderNotices = function", body)
    if (start > 0) {
      renderer <- substr(body, start, start + 3000)
      if (grepl("<strong style='color: (?!inherit)", renderer, perl = TRUE) ||
          grepl("color = \"#[0-9A-Fa-f]{6}\"", renderer))
        unreadable <- c(unreadable, paste0(f, " .renderNotices title colour"))
    }
  }
  expect_equal(unreadable, character(0))
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-09-16 meddecide [LOW] DONE (same class here): the waterfall median CI seeds its bootstrap
#   with withr::local_seed() from the "Random seed" option, so drawing the plot leaves the session's
#   random-number stream as it found it (every analysis shares one R process)
test_that("waterfall's bootstrap CI leaves the caller's RNG stream untouched", {
  audit_skip_unloaded("waterfall")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(3)
  d <- data.frame(PatientID = sprintf("PT%02d", 1:20), Response = round(stats::runif(20, -80, 40), 1))
  analysis <- waterfallClass$new(options = waterfallOptions$new(
    patientID = "PatientID", responseVar = "Response", showCI = TRUE), data = d)
  quiet(analysis$init())
  quiet(analysis$run())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  set.seed(99)
  untouched <- stats::runif(3)
  set.seed(99)
  drawn <- quiet(analysis$.__enclos_env__$private$.waterfallplot(
    analysis$results$waterfallplot, ggplot2::theme_grey(), list()))
  expect_true(isTRUE(drawn))
  expect_identical(stats::runif(3), untouched)

  # the interval names the seed that drew it
  caption <- NULL
  suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                         tracer = bquote(assign("caption", plot$labels$caption, envir = .(environment())))))
  on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
  quiet(analysis$.__enclos_env__$private$.waterfallplot(
    analysis$results$waterfallplot, ggplot2::theme_grey(), list()))
  expect_identical(caption, "Random seed: 123")
})

# library-audit 2026-09-16 meddecide [LOW] DONE (same class): tables whose row set is fixed by an option have
#   their rows before .run().
test_that("fixed-row OncoPath tables are scaffolded before .run()", {
  wanted <- c("swimmerplot", "diagnosticmeta")
  loaded <- audit_loaded(wanted)
  after_init <- function(name, data, ...) {
    a <- get(paste0(name, "Class"))$new(options = get(paste0(name, "Options"))$new(...), data = data)
    suppressWarnings(suppressMessages(a$init()))
    function(table) unlist(a$results[[table]]$rowKeys)
  }
  if ("swimmerplot" %in% loaded) {
    sw <- data.frame(id = sprintf("P%02d", 1:10), s = 0, e = seq(5, 50, 5), cens = rep(c(0, 1), 5))
    swim <- after_init("swimmerplot", sw, patientID = "id", startTime = "s", endTime = "e", censorVar = "cens",
                       personTimeAnalysis = TRUE)
    expect_identical(swim("advancedMetrics"), c("median_followup", "iqr", "person_time", "followup_density"))
  }
  if ("diagnosticmeta" %in% loaded) {
    dm <- data.frame(study = paste("S", 1:10), tp = 20:29, fp = 5:14, fn = 3:12, tn = 40:49)
    meta <- after_init("diagnosticmeta", dm, study = "study", true_positives = "tp", false_positives = "fp",
                       false_negatives = "fn", true_negatives = "tn", bivariate_analysis = TRUE, publication_bias = TRUE)
    expect_identical(meta("publicationbias"), "deeks_test")
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-09-22 OncoPath [MEDIUM] DONE: an analysis the user has just opened, or has half
#   filled in, is not an error. Nothing assigned emits no notice at all; a partial selection gets an
#   INFO naming the empty boxes. A red ERROR on that path tells the user they did something wrong
#   when they have not (guide section 25).
#   The guard is exercised by calling the validator directly, not through $run(): with NO variable
#   assigned, jmvcore fails first with "invalid 'row.names' length" when an analysis is built outside
#   the engine, so a $run() route would pass vacuously and prove nothing.
test_that("an unconfigured or half-configured OncoPath analysis raises no ERROR", {
  wanted <- c("waterfall", "diagnosticmeta")
  loaded <- audit_loaded(wanted)
  quiet <- function(expr) suppressWarnings(suppressMessages(try(expr, silent = TRUE)))
  d <- data.frame(A = 1:8, B = letters[1:8], stringsAsFactors = FALSE)
  sev <- function(analysis) {
    lst <- analysis$.__enclos_env__$private$.noticeList
    if (is.null(lst) || !length(lst)) character(0)
    else vapply(lst, function(n) as.character(n$type), character(1))
  }

  if ("waterfall" %in% loaded) {
    # waterfall, nothing assigned: the todo panel speaks for itself, no notice at all
    wf0 <- waterfallClass$new(options = waterfallOptions$new(), data = d)
    quiet(wf0$.__enclos_env__$private$.validateInputsAndData())
    expect_identical(sev(wf0), character(0))

    # waterfall, one of two assigned: guidance, not a red ERROR
    wf1 <- waterfallClass$new(options = waterfallOptions$new(patientID = "B"), data = d)
    quiet(wf1$.__enclos_env__$private$.validateInputsAndData())
    expect_false("ERROR" %in% sev(wf1))
    expect_true("INFO" %in% sev(wf1))
  }

  if ("diagnosticmeta" %in% loaded) {
    # diagnosticmeta, two of five assigned: same rule, reached through $run()
    dm <- diagnosticmetaClass$new(
      options = diagnosticmetaOptions$new(study = "B", true_positives = "A"), data = d)
    quiet(dm$init()); quiet(dm$run())
    expect_false("ERROR" %in% sev(dm))
    expect_true("INFO" %in% sev(dm))
  }
  audit_skip_unloaded(wanted)
})

# library-audit 2026-09-22 OncoPath [MEDIUM] DONE: a data-processing failure is fatal, so it uses
#   jamovi's own presentation - jmvcore::reject() greys the results - instead of an ERROR banner
#   above a pane that still looks like a normal, empty set of results (guide section 25).
test_that("a fatal waterfall processing failure rejects rather than drawing a banner", {
  # a source check: it needs the file, not the class (R CMD check has the class and no source tree)
  skip_if_no_oncopath_source()
  audit_skip_absent(audit_absent(oncopath_root, "waterfall"), oncopath_root)
  src <- read_oncopath("R", "waterfall.b.R")

  # the processing-failure branch in .processAndAnalyzeData()
  branch <- regmatches(src, regexpr(
    "if \\(!is\\.null\\(processed_data\\$error\\) && processed_data\\$error\\) \\{(?s).{0,600}?\\n        \\}",
    src, perl = TRUE))
  expect_length(branch, 1L)
  # (since 2026-10-19 through .rejectRun(), which redraws the guided panel and then rejects)
  expect_true(grepl("jmvcore::reject|private\\$\\.rejectRun", branch),
              info = "the fatal branch still reports through .addNotice() instead of jmvcore::reject()")
  expect_false(grepl('.addNotice("ERROR", .("DATA PROCESSING ERROR")', branch, fixed = TRUE))
})

# library-audit 2026-09-22 OncoPath [MEDIUM] DONE: reference and computed tables belong in Table
#   results, not hand-built HTML (guide section 26). The Likelihood Ratio guide is a static Table
#   populated in .init(); Predictive Values by Prevalence is a Table populated in .run() from the
#   pooled sensitivity and specificity estimates.
test_that("diagnosticmeta clinical interpretation tables are Table elements, not HTML", {
  # 1 and 2 read the source, 3 runs the analysis (R CMD check has the class and no source tree)
  skip_if_no_oncopath_source()
  audit_skip_absent(audit_absent(oncopath_root, "diagnosticmeta", c("R/%s.b.R", "jamovi/%s.r.yaml")),
                    oncopath_root)
  # 1. Source level: no hand-built <table> markup in .populateInterpretation()
  src <- read_oncopath("R", "diagnosticmeta.b.R")
  interp_match <- regexpr(
    "\\.populateInterpretation = function\\(\\) \\{(?s).{0,15000}?\\n        \\},",
    src, perl = TRUE)
  expect_true(interp_match > 0L, info = "could not find .populateInterpretation() in R/diagnosticmeta.b.R")
  interp_body <- regmatches(src, interp_match)
  expect_false(grepl("<table", interp_body, fixed = TRUE),
               info = ".populateInterpretation() still contains hand-built HTML <table> tags")

  # 2. Schema: likelihoodRatioGuide and predictiveValues declared as Table results
  schema <- read_oncopath("jamovi", "diagnosticmeta.r.yaml")
  expect_true(grepl("name: likelihoodRatioGuide", schema, fixed = TRUE),
              info = "likelihoodRatioGuide Table is missing from diagnosticmeta.r.yaml")
  expect_true(grepl("name: predictiveValues", schema, fixed = TRUE),
              info = "predictiveValues Table is missing from diagnosticmeta.r.yaml")

  # 3. Runtime: after init with show_interpretation = TRUE, likelihoodRatioGuide has 6 rows
  audit_skip_unloaded("diagnosticmeta")
  d <- data.frame(
    study = paste("Study", 1:6),
    tp = c(80, 75, 85, 90, 70, 88),
    fp = c(10, 15, 12, 8, 20, 14),
    fn = c(15, 20, 10, 8, 25, 12),
    tn = c(95, 90, 93, 94, 85, 86)
  )
  dm <- diagnosticmetaClass$new(
    options = diagnosticmetaOptions$new(
      study = "study", true_positives = "tp", false_positives = "fp",
      false_negatives = "fn", true_negatives = "tn",
      show_interpretation = TRUE, bivariate_analysis = TRUE
    ),
    data = d
  )
  suppressWarnings(suppressMessages({
    dm$init()
    dm$run()
  }))

  # likelihoodRatioGuide table checks
  expect_true(!is.null(dm$results$likelihoodRatioGuide),
              info = "likelihoodRatioGuide result is NULL")
  expect_equal(dm$results$likelihoodRatioGuide$rowCount, 12L)
  expect_equal(as.character(dm$results$likelihoodRatioGuide$getCell(rowNo = 1, "range")$value), ">10")

  # predictiveValues table checks
  expect_true(!is.null(dm$results$predictiveValues),
              info = "predictiveValues result is NULL")
  expect_true(dm$results$predictiveValues$rowCount >= 3L)
  p_val <- dm$results$predictiveValues$getCell(rowNo = 1, "ppv")$value
  expect_true(!is.null(p_val) && is.finite(p_val) && p_val > 0 && p_val < 1)
})

# library-audit 2026-09-22 OncoPath [LOW] REJECTED: a jmvcore::Notice holds one plain-text string
#   with no title, and these panels are a title plus a paragraph. Three earlier reasons were wrong
#   and must not come back: 'no native notice element', 'Notice serialization error' (it was
#   Group$insert()'s missing bounds check) and 'insert() in .run() accumulates across runs'
#   (2026-10-23 OncoPath [LOW]; disproved by test-zzz-jmvcore-notice-run-cycle.R). Guide section 13.
test_that("stale notice serialization and native notice claims are retracted across OncoPath", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses)
  for (f in sprintf("%s.b.R", setdiff(audit_analyses, absent))) {
    src <- read_oncopath("R", f)
    expect_false(grepl("no native notice element", src, fixed = TRUE),
                 info = paste(f, "still claims 'no native notice element'"))
    expect_false(grepl("serialization error", src, ignore.case = TRUE),
                 info = paste(f, "still claims 'serialization error'"))
    expect_false(grepl("accumulates across runs", src, fixed = TRUE),
                 info = paste(f, "still claims run-time notices accumulate across runs"))
    expect_true(grepl(".renderNativeNotices(self, private$.noticeList)", src, fixed = TRUE),
                info = paste(f, "does not raise its messages through the native notice renderer"))
  }
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-09-22 OncoPath [LOW] DONE: stringr removed from Imports and zzz_imports.R
#   after ihcheterogeneity rework eliminated its last str_to_title call (guide section 10).
#   pathagreement brought it back on 2026-11-23 for two labels; 2026-11-27 made them translated labels.
test_that("stringr is pruned from OncoPath and no unused packages are held in zzz_imports.R", {
  skip_if_no_oncopath_source()
  package <- read.dcf(oncopath_file("DESCRIPTION"), fields = "Package")[[1]]
  if (package == "OncoPath") {
    desc <- readLines(oncopath_file("DESCRIPTION"), warn = FALSE)
    zzz <- readLines(oncopath_file("R", "zzz_imports.R"), warn = FALSE)
    ns <- readLines(oncopath_file("NAMESPACE"), warn = FALSE)

    expect_false(any(grepl("^\\s*stringr\\b", desc)),
                 info = "stringr is still declared in OncoPath DESCRIPTION")
    expect_false(any(grepl("@importFrom\\s+stringr", zzz)),
                 info = "stringr is still imported in OncoPath R/zzz_imports.R")
    expect_false(any(grepl("importFrom\\(stringr", ns)),
                 info = "stringr is still imported in OncoPath NAMESPACE")

    # Invariant: Every package in Imports is actually used by R/ code (no dummy-held deps)
    imports_field <- read.dcf(oncopath_file("DESCRIPTION"), fields = "Imports")[[1]]
    declared_pkgs <- trimws(unlist(strsplit(gsub("\\s*\\([^)]*\\)", "", imports_field), ",")))
    declared_pkgs <- declared_pkgs[nzchar(declared_pkgs)]
    r_files <- list.files(oncopath_file("R"), pattern = "\\.[rR]$", full.names = TRUE)
    r_files <- r_files[basename(r_files) != "00jmv.R"]
    r_code <- paste(unlist(lapply(r_files, function(f) readLines(f, warn = FALSE))), collapse = "\n")
    used <- vapply(declared_pkgs, function(pkg) {
      grepl(paste0(pkg, ":::?"), r_code) ||
        grepl(paste0("requireNamespace\\s*\\(\\s*['\"]", pkg, "['\"]"), r_code) ||
        grepl(paste0("library\\s*\\(\\s*['\"]?", pkg, "['\"]?"), r_code) ||
        (pkg == "magrittr" && grepl("%>%", r_code, fixed = TRUE))
    }, logical(1))
    # A parked analysis leaves its packages in Imports, where they read as unused: that is routing,
    # not dead weight, so skip and never prune on it (a prune_imports entry is a standing delete
    # order). The skip lists them, so a package no parked analysis explains is still in view.
    if (!all(used))
      audit_skip_absent(audit_absent(oncopath_root, audit_analyses), oncopath_root,
                        paste("Imports unused here:", paste(declared_pkgs[!used], collapse = ", ")))
    for (pkg in declared_pkgs) {
      is_used <- used[[pkg]]
      expect_true(is_used, info = paste("Declared package", pkg, "is never used in OncoPath R/ code"))
    }
  } else {
    cfg_path <- oncopath_file("_updateModules_config.yaml")
    skip_if_not(file.exists(cfg_path), "updater config unavailable")
    cfg_text <- paste(readLines(cfg_path, warn = FALSE), collapse = "\n")
    expect_true(grepl("stringr", cfg_text),
                info = "stringr not mentioned in updater config")
    cfg <- yaml::read_yaml(cfg_path)
    expect_true("stringr" %in% unlist(cfg$modules$OncoPath$prune_imports, use.names = FALSE),
                info = "stringr must be in OncoPath prune_imports")
    expect_false(grepl("psych/rlang/stringr", cfg_text, fixed = TRUE),
                 info = "stale stringr comment still in _updateModules_config.yaml")
  }
})

# library-audit 2026-09-22 OncoPath [LOW] DONE: retitled 1.0.82.02 section to 1.0.83 (2026-09-21)
#   so the GitHub release workflow extracts full release notes instead of placeholder (guide section 1)
test_that("NEWS.md has a matching heading for released version 1.0.83", {
  skip_if_no_oncopath_source()
  package <- read.dcf(oncopath_file("DESCRIPTION"), fields = "Package")[[1]]
  skip_if(package != "OncoPath", "OncoPath NEWS.md verification belongs to OncoPath")

  news_path <- oncopath_file("NEWS.md")
  skip_if_not(file.exists(news_path), "NEWS.md unavailable")
  news <- readLines(news_path, warn = FALSE)

  # 1. NEWS.md must contain a level-1 heading matching release version 1.0.83
  headings <- grep("^#+[[:space:]]", news, value = TRUE)
  matches_1083 <- grep("(^|[^0-9.])1[.]0[.]83([^0-9.]|$)", headings, value = TRUE)
  expect_true(length(matches_1083) >= 1L,
              info = "NEWS.md has no heading matching 1.0.83 (release workflow would publish placeholder)")

  # 2. Release notes extraction logic from release.yaml must extract real content
  idx <- grep("^#+[[:space:]].*(^|[^0-9.])1[.]0[.]83([^0-9.]|$)", news)
  expect_true(length(idx) >= 1L)
  start_line <- idx[1]
  next_headings <- grep("^#[[:space:]]", news)
  next_headings <- next_headings[next_headings > start_line]
  end_line <- if (length(next_headings) > 0) next_headings[1] - 1 else length(news)
  section_body <- paste(news[(start_line + 1):end_line], collapse = "\n")
  expect_true(nchar(trimws(section_body)) > 100L,
              info = "Release notes extracted for 1.0.83 are too short or empty")

  # 3. 1.0.82.02 must no longer be an unreleased placeholder heading in NEWS.md
  expect_false(any(grepl("^#+[[:space:]]+OncoPath 1\\.0\\.82\\.02", news)),
               info = "NEWS.md still contains unreleased 4-part dev heading 1.0.82.02")
  # A breadcrumb assertion on NEWS.md was removed: NEWS.md is the GitHub release body, and review
  # bookkeeping does not belong there (library-audit 2026-10-23 OncoPath [LOW]; guide section 14).
})

# library-audit 2026-09-22 OncoPath [LOW] DONE: aligned RECIST claims across DESCRIPTION and README.md
#   with 0000.yaml; standardized issue URLs, dataset descriptions and folded scalars (guide section 27)
test_that("module prose and clinical capability claims agree across files", {
  skip_if_no_oncopath_source()
  package <- read.dcf(oncopath_file("DESCRIPTION"), fields = "Package")[[1]]
  skip_if(package != "OncoPath", "OncoPath prose verification belongs to OncoPath")

  desc_text <- paste(readLines(oncopath_file("DESCRIPTION"), warn = FALSE), collapse = "\n")
  readme_path <- oncopath_file("README.md")
  skip_if_not(file.exists(readme_path), "README.md unavailable")
  readme_text <- paste(readLines(readme_path, warn = FALSE), collapse = "\n")
  manifest_path <- oncopath_file("jamovi", "0000.yaml")
  skip_if_not(file.exists(manifest_path), "0000.yaml unavailable")
  manifest_text <- paste(readLines(manifest_path, warn = FALSE), collapse = "\n")

  # 1. RECIST claims in DESCRIPTION and README.md must match 0000.yaml (adapted from RECIST v1.1 thresholds)
  expect_false(grepl("Features RECIST \\(Response Evaluation Criteria in Solid Tumors\\) criteria analysis", desc_text),
               info = "DESCRIPTION still claims full RECIST criteria analysis instead of adapted thresholds")
  expect_true(grepl("response categories adapted from[[:space:]]+RECIST v1\\.1 thresholds", desc_text),
              info = "DESCRIPTION missing qualified RECIST thresholds wording matching 0000.yaml")
  expect_false(grepl("RECIST Criteria Support.*Built-in Response Evaluation Criteria In Solid Tumors", readme_text),
               info = "README.md still promises built-in RECIST guidelines instead of adapted thresholds")
  # Verify the scope disclosure independently of the heading or line wrapping.
  readme_prose <- gsub("[[:space:]]+", " ", readme_text)
  expect_true(grepl("not a RECIST v1.1 implementation", readme_prose, fixed = TRUE) ||
                grepl(paste("summarizes patient-level burden with thresholds adapted from RECIST v1.1.",
                            "Trial endpoints require additional lesion-level, confirmation and follow-up rules."),
                      readme_prose, fixed = TRUE),
              info = "README.md must describe the limited treatment response workflow and full trial requirements")

  # 2. Issue URLs: every issue URL across DESCRIPTION, 0000.yaml, README.md, CITATION.cff must point to sbalci/OncoPath
  issue_regex <- "https?://github\\.com/([\\w.-]+/[\\w.-]+?)(?:\\.git)?/issues"
  for (f in c("DESCRIPTION", "README.md", file.path("jamovi", "0000.yaml"), "CITATION.cff")) {
    p <- oncopath_file(f)
    if (!file.exists(p)) next
    txt <- paste(readLines(p, warn = FALSE), collapse = "\n")
    matches <- regmatches(txt, gregexpr(issue_regex, txt, perl = TRUE))[[1]]
    for (m in matches) {
      expect_true(grepl("sbalci/OncoPath", m, ignore.case = TRUE),
                  info = paste(f, "has mismatched issue URL:", m))
    }
  }

  # 3. diagnosticmeta description must not have interior newlines in resolved text
  absent <- audit_absent(oncopath_root, "diagnosticmeta", "jamovi/%s.a.yaml")
  if (length(absent) == 0) {
    diag_yaml <- yaml::read_yaml(oncopath_file("jamovi", "diagnosticmeta.a.yaml"))
    main_desc <- diag_yaml$description$main
    expect_false(grepl("\n", trimws(main_desc), fixed = TRUE),
                 info = "diagnosticmeta.a.yaml description has interior newlines (breaks jamovi listing)")
  }

  # 4. Example dataset descriptions in 0000.yaml must be distinct
  manifest_yaml <- yaml::read_yaml(manifest_path)
  dataset_descs <- vapply(manifest_yaml$datasets, function(d) d$description, character(1))
  expect_equal(length(dataset_descs), length(unique(dataset_descs)),
               info = "0000.yaml has duplicate dataset descriptions")

  # A check that DESCRIPTION or README.md carry a review breadcrumb was removed: users read both
  # (library-audit 2026-10-23 OncoPath [LOW]; guide section 14).
  audit_skip_absent(absent, oncopath_root)
})






# library-audit 2026-10-23 OncoPath [LOW] DONE: testthat's failure output and personal editor config
#   stay out of the repository; a .gitignore entry alone does not untrack a file already committed
test_that("failing-test output and personal config are ignored and not tracked", {
  skip_if_no_oncopath_source()
  package <- read.dcf(oncopath_file("DESCRIPTION"), fields = "Package")[[1]]
  skip_if(package != "OncoPath", "the umbrella's own repository is checked separately")
  git <- Sys.which("git")
  skip_if(!nzchar(git) || !dir.exists(oncopath_file(".git")), "not a git checkout")
  scratch <- c("tests/testthat/_problems/x-1.R", "tests/testthat/testthat-problems.rds",
               ".claude/settings.local.json")
  ignored <- suppressWarnings(system2(git, c("-C", shQuote(oncopath_root), "check-ignore",
                                             "--no-index", scratch), stdout = TRUE))
  expect_setequal(ignored, scratch)
  tracked <- setdiff(system2(git, c("-C", shQuote(oncopath_root), "ls-files"), stdout = TRUE),
                     system2(git, c("-C", shQuote(oncopath_root), "ls-files", "--deleted"), stdout = TRUE))
  expect_false(any(grepl("(^|/)_problems/|testthat-problems\\.rds$", tracked)),
               info = paste(grep("_problems|testthat-problems", tracked, value = TRUE), collapse = ", "))
})

# library-audit 2026-10-23 OncoPath [LOW] DONE: user-visible text is sentence case (notice titles and
#   List choices), American spelling, and one name for the colour-blind-safe palette (guide section 12)
test_that("OncoPath labels: sentence case, American spelling, one palette name", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses)
  british <- paste0("\\b(tumours?|analys(ed|ing|e)|colou?rs?|coloured|colouring|labell(ed|ing)|",
                    "modell(ed|ing)|summaris(e|es|ed|ing)|optimis(e|ed|er|ation)|behaviours?|centre|",
                    "(milli|centi)metres?|favour)\\b")
  british <- sub("colou?rs?", "colours?", british, fixed = TRUE)
  dot_literals <- function(src) {
    lines <- src[!grepl("^\\s*#", src)]
    m <- regmatches(lines, gregexpr('(?<![\\w.])\\.\\(\\s*"((?:[^"\\\\]|\\\\.)*)"', lines, perl = TRUE))
    sub('^\\.\\(\\s*"', "", sub('"$', "", unlist(m)))
  }
  yaml_text <- function(node) {
    if (!is.list(node)) return(character(0))
    keep <- names(node) %in% c("title", "description", "label", "menuTitle", "menuSubtitle", "ui", "R", "main")
    c(unlist(Filter(is.character, node[keep])), unlist(lapply(node, yaml_text)))
  }
  for (a in setdiff(audit_analyses, absent)) {
    r_files <- c(file.path("R", paste0(a, ".b.R")),
                 file.path("R", list.files(oncopath_file("R"), pattern = paste0("^", a, "-.*\\.R$"))))
    lits <- unlist(lapply(r_files, function(f) dot_literals(readLines(oncopath_file(f), warn = FALSE))))
    words <- lapply(regmatches(lits, gregexpr("[A-Za-z]{2,}", lits)), identity)
    shouting <- lits[vapply(words, function(w) length(w) >= 2 && any(nchar(w) >= 5) &&
                                    all(w == toupper(w)), logical(1))]
    expect_identical(shouting, character(0), info = paste(a, "all-caps .() strings"))
    ytext <- unlist(lapply(c("a", "r", "u"), function(k)
      yaml_text(yaml::read_yaml(oncopath_file("jamovi", sprintf("%s.%s.yaml", a, k))))))
    brit <- unname(grep(british, c(lits, ytext), value = TRUE, ignore.case = TRUE, perl = TRUE))
    expect_identical(brit, character(0), info = paste(a, "British spelling"))
    opts <- yaml::read_yaml(oncopath_file("jamovi", paste0(a, ".a.yaml")))$options
    choices <- unlist(lapply(Filter(function(o) identical(o$type, "List"), opts),
                             function(o) vapply(o$options, function(x) x$title %||% "", "")))
    title_case <- unname(choices)[vapply(regmatches(choices, gregexpr("[A-Za-z]{3,}", choices)), function(w) {
      w <- w[w != toupper(w)]
      length(w) >= 2 && all(grepl("^[A-Z]", w))
    }, logical(1))]
    expect_identical(title_case, character(0), info = paste(a, "Title Case List choices"))
    blind <- grep("colou?r.?blind", choices, value = TRUE, ignore.case = TRUE)
    expect_true(all(startsWith(blind, "Color-blind safe")), info = paste(a, paste(blind, collapse = "; ")))
  }
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-12-29 OncoPath [LOW] DONE: every message is a native jamovi Notice, raised through one
#   renderer (R/utils-native-notices.R); no Html panel stands in for notices. Supersedes the shared Html
#   renderer of 2026-10-23.
test_that("OncoPath messages are native notices, most severe first, and leave nothing behind", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses)
  for (a in setdiff(audit_analyses, absent)) {
    src <- read_oncopath("R", paste0(a, ".b.R"))
    body <- regmatches(src, regexpr("(?s)\\.renderNotices = function\\(\\) \\{.*?\\n {8,12}\\},", src, perl = TRUE))
    expect_length(body, 1)
    expect_match(body, ".renderNativeNotices(self, private$.noticeList)", fixed = TRUE, info = a)
    items <- yaml::read_yaml(oncopath_file("jamovi", paste0(a, ".r.yaml")))$items
    expect_length(intersect(vapply(items, `[[`, "", "name"), c("notices", "warnings", "messages")), 0)
  }
  if (length(audit_loaded("waterfall")) == 1) {
    an <- waterfallClass$new(options = waterfallOptions$new(), data = data.frame())
    p <- an$.__enclos_env__$private
    p$.addNotice("INFO", "Later", "x")
    p$.addNotice("ERROR", "First <b>", "line one\nline two")
    p$.addNotice("ERROR", "First <b>", "line one\nline two")
    p$.renderNotices()
    expect_identical(.native_notice_types(an), c("ERROR", "INFO"))
    expect_identical(.native_notice_text(an), "First: line one line two\n\nLater: x")
    p$.noticeList <- list()
    p$.renderNotices()
    expect_length(.native_notices(an), 0)
  }
  audit_skip_absent(absent, oncopath_root)
  audit_skip_unloaded("waterfall")
})

# library-audit 2026-10-23 OncoPath [LOW] DONE: variables first, then top-level CollapseBoxes; a
#   CollapseBox nested among always-open sections pushes the panel down when opened (guide section 12)
test_that("options panels keep every CollapseBox at the top level", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses, "jamovi/%s.u.yaml")
  nested <- function(node, depth) {
    if (!is.list(node)) return(character(0))
    here <- if (identical(node$type, "CollapseBox") && depth > 0) node$label else character(0)
    c(here, unlist(lapply(node$children, nested, depth = depth + 1)))
  }
  for (a in setdiff(audit_analyses, absent)) {
    u <- yaml::read_yaml(oncopath_file("jamovi", paste0(a, ".u.yaml")))
    expect_length(unlist(lapply(u$children, nested, depth = 0)), 0)
  }
  if (!"diagnosticmeta" %in% absent) {
    top <- yaml::read_yaml(oncopath_file("jamovi", "diagnosticmeta.u.yaml"))$children
    expect_identical(vapply(top, function(x) x$type, ""), c("VariableSupplier", rep("CollapseBox", 4)))
    expect_identical(vapply(top[-1], function(x) isTRUE(x$collapsed), TRUE), c(FALSE, TRUE, TRUE, TRUE))
  }
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-10-23 OncoPath [LOW] DONE: user-visible text names only what ships; a pointer to an
#   analysis "available in upcoming releases" sends the reader to an empty menu (guide section 27)
test_that("OncoPath text does not point to analyses that have not shipped", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses)
  promise <- "upcoming release|future release|coming soon|will be available|not yet available"
  for (a in setdiff(audit_analyses, absent)) {
    src <- readLines(oncopath_file("R", paste0(a, ".b.R")), warn = FALSE)
    yml <- readLines(oncopath_file("jamovi", paste0(a, ".a.yaml")), warn = FALSE)
    hits <- grep(promise, c(src[!grepl("^\\s*#", src)], yml[!grepl("^\\s*#", yml)]),
                 value = TRUE, ignore.case = TRUE)
    expect_identical(hits, character(0), info = a)
  }
  audit_skip_absent(absent, oncopath_root)
})

# The pathagreement plots draw from image$state alone (requiresData stays unset). .trendOrder() used
# to run again at draw time, so a redraw or export without the dataset fell back to row order and
# grouped cases differently from the agreement-trend table whenever a sequence variable was set.
test_that("pathagreement plots redraw without data, and the trend plot keeps the sequence order", {
  skip_if_not(exists("pathagreementClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  withr::local_seed(93)
  lv <- c("Low", "Middle", "High")
  n <- 48
  truth <- sample(lv, n, TRUE)
  d <- as.data.frame(lapply(1:4, function(i)
    factor(ifelse(stats::runif(n) < 0.2, sample(lv, n, TRUE), truth), levels = lv, ordered = TRUE)))
  names(d) <- paste0("R", 1:4)
  d$seq <- sample(n)                       # a reading order that is not the row order
  args <- list(vars = paste0("R", 1:4), categoryAnalysis = TRUE, pathologyContext = TRUE,
               agreementTrendAnalysis = TRUE, caseDifficultyScoring = TRUE, sequenceVariable = "seq")
  a <- pathagreementClass$new(options = do.call(pathagreementOptions$new, args), data = d)
  quiet({ a$init(); a$run() })
  run_order <- a$.__enclos_env__$private$.trendOrder()
  trend_table <- a$results$agreementTrendTable$asDF
  expect_false(identical(run_order, seq_len(n)))

  b <- pathagreementClass$new(options = do.call(pathagreementOptions$new, args), data = d)
  quiet(b$init())
  pb <- b$.__enclos_env__$private
  pb$.data <- NULL
  f <- tempfile(fileext = ".png")
  grDevices::png(f, 700, 500)
  for (name in c("categoryPlot", "confusionMatrixPlot", "trendPlot", "difficultyPlot")) {
    b$results[[name]]$setState(a$results[[name]]$state)
    expect_true(isTRUE(quiet(pb[[paste0(".", name)]](b$results[[name]], ggplot2::theme_grey(), list()))),
                info = name)
  }
  grDevices::dev.off()
  unlink(f)
  # The redraw shows the table's case groups, which follow the sequence variable.
  drawn <- a$results$trendPlot$state$result
  expect_identical(as.character(drawn$group), as.character(trend_table$sequence_group))
  expect_equal(drawn$agreement / 100, trend_table$agreement_percent)
})

# library-audit 2026-10-23 meddecide [MEDIUM] DONE (same class): every variable role sits in one
#   top-level VariableSupplier first in the panel, optional roles greyed with enable: (guide §12)
test_that("variable boxes come first, all in one top-level supplier", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses, "jamovi/%s.u.yaml")
  count_nested_suppliers <- function(node, in_collapse = FALSE) {
    if (!is.list(node)) return(0L)
    here <- if (identical(node$type, "VariableSupplier") && in_collapse) 1L else 0L
    next_collapse <- in_collapse || identical(node$type, "CollapseBox")
    here + sum(vapply(node$children, count_nested_suppliers, integer(1), in_collapse = next_collapse))
  }
  for (a in setdiff(audit_analyses, absent)) {
    u <- yaml::read_yaml(oncopath_file("jamovi", paste0(a, ".u.yaml")))
    top <- u$children
    sup_idx <- which(vapply(top, function(x) is.list(x) && identical(x$type, "VariableSupplier"), logical(1)))
    nested <- sum(vapply(top, count_nested_suppliers, integer(1), in_collapse = FALSE))
    expect_equal(nested, 0L, info = paste(a, "buries a VariableSupplier in a CollapseBox"))
    expect_equal(length(sup_idx), 1L, info = paste(a, "should have one top-level VariableSupplier"))
    if (length(sup_idx) > 0L) {
      expect_equal(sup_idx[1], 1L, info = paste(a, "has another control before its VariableSupplier"))
    }
  }
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-10-23 meddecide [MEDIUM] DONE (same class): failure paths must not blank
#   or wipe results before calling jmvcore::reject() so jamovi can grey the prior output (guide §5)
test_that("pathagreement .readerRun leaves prior results intact on reject()", {
  skip_if_not(exists("pathagreementClass"))
  d <- data.frame(
    case = paste0("C", 1:6),
    r1 = factor(c("Pos", "Neg", "Pos", "Neg", "Pos", "Neg")),
    r2 = factor(c("Pos", "Neg", "Neg", "Neg", "Pos", "Pos")),
    ref = factor(c("Pos", "Neg", "Pos", "Neg", "Pos", "Neg"))
  )
  opts <- pathagreementOptions$new(
    vars = c("r1", "r2"),
    caseID = "case",
    referenceStandard = "ref",
    readerWorkflow = "binary",
    readerPositive = "Pos",
    readerNegative = "Neg",
    referencePositive = "Pos",
    referenceNegative = "Neg"
  )
  a <- pathagreementClass$new(options = opts, data = d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  prior <- a$results$cutoffAgreementTable$asDF
  expect_gt(nrow(prior), 0)

  # Trigger a reject() error in .paReaderPrepare (duplicate positive/negative labels)
  neg_opt <- opts$option("readerNegative")
  neg_opt$value <- "Pos"
  expect_error(suppressWarnings(suppressMessages(a$.__enclos_env__$private$.readerRun())))
  expect_identical(a$results$cutoffAgreementTable$asDF, prior)
})

# release gate 2026-12-18 (sentences that never reach the catalogue; String options that name a
# level): the reader-study helpers are file-level functions, so their messages, settings labels and
# interval statuses never passed through .() and a Turkish session read them in English. They now
# take the caller's translator. The five label options stay String on purpose: a Level lists the
# levels of one Variable, and these apply to a list of reader columns or to an optional reference
# (a Level there adds two required arguments to every R call). So a label that matches nothing must
# stop the analysis and list the levels. The nondiagnostic label did not: a typo left the real
# nondiagnostic level in the ordinal scale.
test_that("pathagreement reader text is translated and a mistyped label is rejected with the levels", {
  skip_if_not(exists("pathagreementClass"))
  mark <- function(text, n = 1) paste0("\u00ab", text, "\u00bb")
  d <- data.frame(a = factor(c(rep("Yes", 9), "No", rep("No", 6), rep("Yes", 4))),
                  b = factor(rep(c("Yes", "No"), each = 10)), gold = factor(rep(c("Yes", "No"), each = 10)))
  run <- function(..., data = d) {
    args <- utils::modifyList(list(vars = c("a", "b"), readerWorkflow = "binary", readerPositive = "Yes",
      readerNegative = "No", referenceStandard = "gold", referencePositive = "Yes", referenceNegative = "No"),
      list(...))
    options <- do.call(pathagreementOptions$new, args)
    assign(".translator", list(translate = mark), envir = options$.__enclos_env__$private)
    a <- pathagreementClass$new(options = options, data = data)
    message <- tryCatch({ suppressWarnings(suppressMessages(a$run())); "" }, error = conditionMessage)
    list(results = a$results, message = message)
  }
  whole <- "^\u00ab[^\u00ab\u00bb{}]+\u00bb$"      # one translated string, placeholders filled, nothing nested

  ok <- run()
  expect_identical(ok$message, "")
  settings <- ok$results$readerSettings$asDF
  expect_equal(nrow(settings), 24)
  expect_match(settings$setting, whole)
  for (label in c("Status", "Rule", "Reference", "Sampling unit", "Pair selection", "Case identifier"))
    expect_match(settings$value[settings$setting == mark(label)], whole, info = label)
  expect_identical(settings$value[settings$setting == mark("Rule")], mark("Positive: Yes Negative: No"))
  for (table in c("readerAccuracyTable", "cutoffAgreementTable")) {
    status <- ok$results[[table]]$asDF$status
    expect_gt(length(status), 0)
    expect_match(status, whole, info = table)
  }
  expect_match(ok$results$cutoffAgreementTable$asDF$population, whole)

  pending <- run(readerPositive = "", readerNegative = "")
  expect_identical(pending$results$readerSettings$asDF$value,
                   mark("Specify positive and negative reader labels. Available: No, Yes"))

  expect_match(run(readerPositive = "Typo")$message,
               mark("Reader labels must match available levels: No, Yes"), fixed = TRUE)
  expect_match(run(referencePositive = "Typo")$message,
               mark("Reference labels must match available levels: No, Yes"), fixed = TRUE)
  lv <- c("I", "II", "III", "ND")
  ordinal <- data.frame(a = factor(rep(lv, 4), lv, ordered = TRUE),
                        b = factor(rep(c("I", "III", "III", "ND"), 4), lv, ordered = TRUE))
  nd <- function(label) run(data = ordinal, readerWorkflow = "ordinal_cutoff", ordinalCutoff = "III",
                            referenceStandard = NULL, readerNondiagnostic = TRUE, readerNondiagnosticLevel = label)
  expect_match(nd("Nd")$message, "Available: I, II, III, ND", fixed = TRUE)
  declared <- nd("ND")
  expect_identical(declared$message, "")
  s <- declared$results$readerSettings$asDF
  expect_identical(s$value[s$setting == mark("Ordinal order")], "I, II, III")
})

# release gate 2026-12-18 (plot colour options offer jamovi's palette, guide section 23): the
# heatmap gradient can follow the palette chosen in jamovi's settings. The named gradients stay,
# and viridis stays the default.
test_that("the pathagreement heatmap can take its colour from jamovi's palette", {
  skip_if_not(exists("pathagreementClass"))
  withr::local_seed(7)
  lv <- c("Low", "High")
  truth <- sample(lv, 40, TRUE)
  d <- as.data.frame(lapply(1:3, function(i) factor(ifelse(stats::runif(40) < 0.2, sample(lv, 40, TRUE), truth), lv)))
  names(d) <- paste0("R", 1:3)
  top_colour <- function(choice) {
    a <- pathagreementClass$new(options = pathagreementOptions$new(vars = names(d), heatmap = TRUE,
                                                                   heatmapTheme = choice), data = d)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    f <- tempfile(fileext = ".png")
    grDevices::png(f, 600, 500)
    on.exit({ grDevices::dev.off(); unlink(f) })
    drawn <- suppressWarnings(a$.__enclos_env__$private$.heatmapPlot(a$results$heatmapPlot,
                                                                     ggplot2::theme_grey(), list(palette = "jmv")))
    expect_true(isTRUE(drawn), info = choice)
    ggplot2::last_plot()$scales$get_scales("fill")$palette(1)
  }
  jamovi_top <- ggplot2::scale_fill_gradient(low = "white", high = jmvcore::colorPalette(1, "jmv", "color"))$palette(1)
  expect_identical(top_colour("jamovi"), jamovi_top)
  expect_false(identical(top_colour("viridis"), jamovi_top))
  expect_identical(pathagreementOptions$new(vars = names(d))$heatmapTheme, "viridis")
})

# release gate 2026-12-18 (help is not shown above results by default, guide section 12): the
# swimmerplot welcome panel was blanked with an empty <div> on a normal run and so kept its place
# above the plot. It is hidden while the analysis has results and shown when it has something to say.
test_that("swimmerplot shows its instruction panel only when it has something to say", {
  skip_if_not(exists("swimmerplotClass"))
  build <- function(data, ...) {
    a <- swimmerplotClass$new(options = swimmerplotOptions$new(...), data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run(noThrow = TRUE) }))
    a$results$instructions
  }
  good <- data.frame(id = c("A", "B", "C"), start = 0, end = c(5, 8, 3))
  drawn <- build(good, patientID = "id", startTime = "start", endTime = "end")
  expect_false(drawn$visible)

  empty <- build(data.frame())          # no variable chosen yet (jmvcore cannot subset `good` by none)
  expect_true(empty$visible)
  expect_true(nzchar(gsub("<[^>]*>|\\s", "", empty$content)))

  failed <- build(data.frame(id = c("A", "B"), start = c(5, 5), end = c(1, 2)),
                  patientID = "id", startTime = "start", endTime = "end")
  expect_true(failed$visible)
  # jamovi's error banner carries the message (2026-12-29 audit); the panel lists what to check.
  expect_match(failed$content, "End times are greater than or equal to start times")
})

oncopath_ratings <- function(n = 60, raters = 4, seed = 11) {
  withr::local_seed(seed)
  lv <- c("Benign", "Atypical", "Malignant")
  truth <- sample(lv, n, TRUE)
  d <- as.data.frame(lapply(seq_len(raters), function(i)
    factor(ifelse(stats::runif(n) < 0.05 * i + 0.1, sample(lv, n, TRUE), truth), levels = lv)))
  stats::setNames(d, paste("Reader", LETTERS[seq_len(raters)]))
}
oncopath_run <- function(analysis, data, ...) {
  cls <- get(paste0(analysis, "Class")); opt <- get(paste0(analysis, "Options"))
  a <- cls$new(options = opt$new(...), data = data)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  a
}

# library-audit 2026-12-29 OncoPath [MEDIUM] DONE: a cross-tabulation is a grid of integers, one column
#   per category of the second rater, never a sentence of counts in one cell.
test_that("the two-rater cross-tabulation is an integer grid with both readers named", {
  audit_skip_unloaded("pathagreement")
  d <- oncopath_ratings(raters = 2)
  tab <- oncopath_run("pathagreement", d, vars = names(d), sft = TRUE)$results$crosstabTable
  cols <- tab$columns
  counts <- Filter(function(x) startsWith(x$name, "n_"), cols)
  expect_identical(unname(vapply(counts, function(x) x$title, "")), levels(d[[2]]))
  expect_true(all(vapply(counts, function(x) x$type == "integer" && x$superTitle == "Reader B", TRUE)))
  expect_identical(cols[[1]]$title, "Reader A")
  got <- as.matrix(tab$asDF[vapply(counts, function(x) x$name, "")])
  expect_equal(unname(got), unname(unclass(table(d[[1]], d[[2]]))), ignore_attr = TRUE)
})

# library-audit 2026-12-29 OncoPath [MEDIUM] DONE: a column of the dataset is picked in a variable box; no
#   String option asks for its name. The five boxes of pathagreement were text boxes until 1.2.3, so
#   an analysis saved before then sends "" for "not chosen" and must still run.
test_that("readers are chosen from the variable list, and analyses saved with empty text boxes still run", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses, "jamovi/%s.a.yaml")
  for (a in setdiff(audit_analyses, absent)) {
    opts <- yaml::read_yaml(oncopath_file("jamovi", paste0(a, ".a.yaml")))$options
    typed <- Filter(function(o) identical(o$type, "String") &&
                      grepl("column name|variable name|name of (the|a) (column|variable)",
                            paste(o$title, unlist(o$description)[1]), ignore.case = TRUE), opts)
    expect_identical(vapply(typed, `[[`, "", "name"), character(0), info = a)
  }
  audit_skip_unloaded("pathagreement")
  readers <- c("readerPair1", "readerPair2", "compositeReader", "transitionBaseline", "transitionComparison")
  d <- oncopath_ratings()
  saved <- stats::setNames(rep(list(""), length(readers)), readers)
  run <- function(...) do.call(oncopath_run, c(list("pathagreement", d, vars = names(d)), list(...)))
  old <- do.call(run, saved)
  new <- run()
  expect_equal(old$results$overviewTable$asDF, new$results$overviewTable$asDF)
  expect_gt(nrow(new$results$overviewTable$asDF), 0)
  expect_true(all(vapply(readers, function(r) is.null(old$options[[r]]), TRUE)))
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-12-29 OncoPath [LOW] DONE: jamovi's column formats are zto, pvalue, pc and log10; dp:N and
#   sf:N do nothing in the client. A percentage is an unrounded proportion in a `format: pc` column,
#   so it follows the user's number format; the title carries no "%" sign.
test_that("percentages are numbers in jamovi's percent format, with no dead format tokens", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses, "jamovi/%s.r.yaml")
  columns <- function(node) {
    if (!is.list(node)) return(list())
    here <- if (is.list(node$columns)) node$columns else list()
    c(here, unlist(lapply(unname(node), columns), recursive = FALSE))
  }
  for (a in setdiff(audit_analyses, absent)) {
    cols <- columns(yaml::read_yaml(oncopath_file("jamovi", paste0(a, ".r.yaml"))))
    expect_gt(length(cols), 0)
    bad <- Filter(function(x) grepl("(^|,)(dp|sf):", x$format %||% "") ||
                    (grepl("%", x$title %||% "", fixed = TRUE) && !grepl("[0-9]+(\\.[0-9]+)?% ?(CI|PI|LoA|limits|confidence|prediction)",
                                                                      x$title, ignore.case = TRUE)), cols)
    expect_identical(vapply(bad, function(x) paste(x$name, x$title), ""), character(0), info = a)
  }
  audit_skip_unloaded("pathagreement")
  d <- oncopath_ratings(raters = 2)
  overview <- oncopath_run("pathagreement", d, vars = names(d))$results$overviewTable$asDF
  expect_equal(overview$overall_agreement[1], mean(d[[1]] == d[[2]]))
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-12-29 OncoPath [LOW] DONE: a plot stores what it draws. State is saved in the .omv once
#   per plot, so ratings belong only to the plots that show individual ratings.
test_that("pathagreement plots do not each save a copy of the ratings", {
  audit_skip_unloaded("pathagreement")
  size <- function(n) {
    d <- oncopath_ratings(n)
    a <- oncopath_run("pathagreement", d, vars = names(d), performClustering = TRUE, heatmap = TRUE,
                      pairwiseAnalysis = TRUE, categoryAnalysis = TRUE, pathologyContext = TRUE,
                      agreementTrendAnalysis = TRUE, raterBiasAnalysis = TRUE, caseDifficultyScoring = TRUE)
    images <- Filter(function(x) inherits(x, "Image") && !is.null(x$state), a$results$items)
    states <- stats::setNames(lapply(images, function(x) x$state), vapply(images, function(x) x$name, ""))
    expect_gte(length(states), 12)
    has_ratings <- names(states)[vapply(states, function(s) !is.null(s$data) || !is.null(s$available), TRUE)]
    expect_setequal(has_ratings, c("clusteringHeatmap", "diagnosticStyleCombined", "diagnosticStyleHeatmap"))
    vapply(states[setdiff(names(states), has_ratings)], function(s) length(serialize(s, NULL)), 1)
  }
  small <- size(60)
  large <- size(240)
  per_case <- setdiff(names(small), "difficultyPlot")     # that plot draws one mark per case
  expect_true(all(large[per_case] < 1.3 * small[per_case]),
              info = paste(per_case, small[per_case], large[per_case], collapse = "; "))
})

# library-audit 2026-12-29 OncoPath [LOW] DONE: panels and tables read as finished text: no internal column
#   names, one word for the reference, no "Step N:" prefixes, no table drawn in a Label, and no two
#   results whose titles differ only by an "s". jamovi's syntax mode is the R code, so no option prints it.
test_that("OncoPath titles and labels are finished and tell results apart", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses, "jamovi/%s.r.yaml")
  field <- function(node, key) {
    if (!is.list(node)) return(character(0))
    c(if (is.character(node[[key]])) node[[key]], unlist(lapply(unname(node), field, key)))
  }
  for (a in setdiff(audit_analyses, absent)) {
    r <- yaml::read_yaml(oncopath_file("jamovi", paste0(a, ".r.yaml")))
    u <- yaml::read_yaml(oncopath_file("jamovi", paste0(a, ".u.yaml")))
    o <- yaml::read_yaml(oncopath_file("jamovi", paste0(a, ".a.yaml")))
    titles <- field(r, "title"); labels <- field(u, "label")
    expect_identical(grep("^(Ba|Near|(Score|Call) ?[0-9])$|gold standard", titles, value = TRUE, ignore.case = TRUE),
                     character(0), info = a)
    expect_identical(grep("^(Step [0-9]+|Advanced|Planning|Technical) ?:", labels, value = TRUE), character(0), info = a)
    expect_identical(grep("|", labels, value = TRUE, fixed = TRUE), character(0), info = a)
    # A table and the plot drawn from it may share a title; two tables or two plots may not.
    item <- vapply(r$items, function(x) if (is.null(x$title)) "" else paste0(x$type, ": ", x$title), "")
    item <- item[nzchar(item)]
    expect_identical(item[duplicated(gsub("s\\b", "", tolower(item)))], character(0), info = a)
    code <- c(vapply(o$options, `[[`, "", "name"), vapply(r$items, `[[`, "", "name"))
    expect_identical(grep("^(show)?(reader)?r?code$", code, value = TRUE, ignore.case = TRUE), character(0), info = a)
  }
  if ("pathagreement" %in% absent) audit_skip_absent(absent, oncopath_root)
  boxes <- vapply(yaml::read_yaml(oncopath_file("jamovi", "pathagreement.u.yaml"))$children,
                  function(x) x$label %||% "", "")
  reader <- grep("Reader", boxes, fixed = TRUE)
  expect_gt(length(reader), 0)
  expect_gt(min(reader), match("Core Agreement Analysis", boxes))
  audit_skip_absent(absent, oncopath_root)
})

# Data for the ihcheterogeneity blocks below: 38 cases in 3 compartments; "Far" is a fourth level that no case has.
oncopath_ihc <- function() {
  withr::local_seed(3)
  level <- stats::runif(38, 5, 60)
  d <- data.frame(ref = level, b1 = pmax(0, level + stats::rnorm(38, 0, 3)), b2 = pmax(0, level + stats::rnorm(38, 0, 3)))
  d$site <- factor(rep(c("Core", "Edge", "Node"), c(16, 14, 8)), levels = c("Node", "Core", "Far", "Edge"))
  d
}
oncopath_ihc_object <- function(data, ...) {
  args <- utils::modifyList(list(wholesection = "ref", biopsy1 = "b1", biopsy2 = "b2", spatial_id = "site",
                                 compareCompartments = TRUE, compartmentTests = TRUE), list(...))
  ihcheterogeneityClass$new(options = do.call(ihcheterogeneityOptions$new, args), data = data)
}
# The same analysis object run again after an edit of the data, as in jamovi.
oncopath_rerun <- function(a, data) {
  p <- a$.__enclos_env__$private
  p$.data <- data
  suppressWarnings(suppressMessages(p$.run()))
  invisible(a)
}

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the options decide what is visible. A plot the data
#   cannot fill stays, without an image, and a notice says why; a refused run leaves the earlier results in place.
test_that("ihcheterogeneity never hides a plot or table because of the data", {
  audit_skip_unloaded("ihcheterogeneity")
  d <- oncopath_ihc()
  a <- oncopath_ihc_object(d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  res <- a$results
  items <- c("biopsyplot", "variabilityplot", "spatialplot", "reproducibilitytable", "spatialanalysistable",
             "compartmentComparison", "compartmentTests")
  visible <- function() vapply(items, function(i) res[[i]]$visible, NA)
  drawn <- function() vapply(items[1:3], function(i) !is.null(res[[i]]$state), NA)
  values <- function() res$spatialanalysistable$asDF
  expect_true(all(visible()))
  expect_true(all(drawn()))
  before <- values()

  # Refused: too few complete cases.
  expect_error(oncopath_rerun(a, d[1:3, ]), "At least 5 complete cases")
  expect_true(all(visible()))
  expect_true(all(drawn()))
  expect_identical(values(), before)

  # One compartment: no spatial plot. Every measurement 0: no CV, so no variability plot either.
  one <- transform(d, site = replace(site, TRUE, "Core"))
  oncopath_rerun(a, one)
  expect_true(all(visible()))
  expect_identical(drawn(), c(biopsyplot = TRUE, variabilityplot = TRUE, spatialplot = FALSE))
  expect_true(.native_notice_has(res, "INFO", "Spatial plot not drawn"))
  zero <- d; zero[c("ref", "b1", "b2")] <- 0
  oncopath_rerun(a, zero)
  expect_true(all(visible()))
  expect_false(drawn()[["variabilityplot"]])
  expect_true(.native_notice_has(res, "INFO", "Variability plot not drawn"))
  expect_false(.native_notice_has(res, "INFO", "Spatial plot not drawn"))

  # The data change back: everything is filled again and the notices are gone.
  oncopath_rerun(a, d)
  expect_true(all(visible()) && all(drawn()))
  expect_identical(values(), before)
  expect_false(.native_notice_has(res, "INFO", "not drawn"))

  # The options still decide: nothing but the welcome panel until two measurements are selected.
  none <- oncopath_ihc_object(d, wholesection = NULL, biopsy2 = NULL)
  none$init()
  shown <- names(Filter(function(x) !inherits(x, "Notice") && x$visible, none$results$items))
  expect_false(any(items %in% shown))
  repro <- oncopath_ihc_object(d, analysis_type = "reproducibility", compareCompartments = FALSE)
  repro$init()
  expect_false(repro$results$spatialplot$visible || repro$results$compartmentComparison$visible)
  expect_true(repro$results$spatialanalysistable$visible)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): a compartment is a level of the Spatial Region ID,
#   so .init() lays out its rows; one that cannot be analyzed keeps a blank row with the reason as a footnote.
test_that("ihcheterogeneity lays out the compartment tables in .init()", {
  audit_skip_unloaded("ihcheterogeneity")
  d <- oncopath_ihc()
  keys <- function(table) as.character(unlist(table$rowKeys))
  sites <- c("Node", "Core", "Far", "Edge")
  metrics <- as.vector(outer(c("icc", "cv", "bias"), sites, paste, sep = "|"))
  tests <- c("cv", "cv_spread", "level")

  empty <- oncopath_ihc_object(d[0, ])   # what .init() gets in jamovi: levels, no rows
  empty$init()
  expect_identical(keys(empty$results$spatialanalysistable), sites)
  expect_identical(keys(empty$results$compartmentComparison), metrics)
  expect_identical(keys(empty$results$compartmentTests), tests)

  a <- oncopath_ihc_object(d)
  suppressWarnings(suppressMessages(for (i in 1:2) { a$init(); a$run() }))   # a rerun adds nothing
  res <- a$results
  expect_identical(keys(res$spatialanalysistable), sites)
  expect_identical(keys(res$compartmentComparison), metrics)
  expect_identical(keys(res$compartmentTests), tests)
  spatial <- function(site, col) res$spatialanalysistable$getCell(rowKey = site, col = col)
  expect_equal(vapply(sites, function(s) as.numeric(spatial(s, "n_cases")$value), 0), c(Node = 8, Core = 16, Far = 0, Edge = 14))
  expect_identical(spatial("Far", "n_cv")$value, "")
  expect_match(.footnotes(res$spatialanalysistable), "Not analyzed: 0 usable case(s), fewer than the minimum of", fixed = TRUE)
  expect_length(spatial("Core", "region")$footnotes, 0)
  comparison <- function(key) res$compartmentComparison$getCell(rowKey = key, col = "value")$value
  expect_true(is.finite(comparison("icc|Core")) && is.finite(comparison("bias|Edge")))
  expect_identical(comparison("icc|Far"), "")
  expect_true(all(vapply(tests, function(k) is.finite(res$compartmentTests$getCell(rowKey = k, col = "p_value")$value), NA)))

  # Too few compartments to test: the tests keep their rows and say so.
  oncopath_rerun(a, transform(d, site = replace(site, TRUE, "Core")))
  expect_identical(keys(res$compartmentTests), tests)
  expect_identical(res$compartmentTests$getCell(rowKey = "cv", col = "p_value")$value, "")
  expect_match(.footnotes(res$compartmentTests), "Tests need at least 2 compartments", fixed = TRUE)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the response categories are the levels of the response
#   variable, so .init() lays out their rows in swimmerplot's summary and export; a level nobody has counts 0.
test_that("swimmerplot lays out the summary and the export in .init()", {
  audit_skip_unloaded("swimmerplot")
  d <- data.frame(id = sprintf("P%02d", 1:8), s = 0, e = c(5, 8, 12, 6, 9, 14, 7, 11),
                  r = factor(c("CR", "PR", "PD", "PD", "PR", "CR", "PD", NA), levels = c("PD", "SD", "PR", "CR")))
  make <- function(data) swimmerplotClass$new(data = data, options = swimmerplotOptions$new(
    patientID = "id", startTime = "s", endTime = "e", responseVar = "r", responseAnalysis = TRUE, exportSummary = TRUE))
  keys <- function(table) vapply(table$rowKeys, as.character, "")
  rates <- function(a) grep("^response_", keys(a$results$summary), value = TRUE)
  metric <- function(a, column) unlist(lapply(a$results$summaryData$rowKeys, function(k)
    a$results$summaryData$getCell(rowKey = k, col = column)$value))
  categories <- c("CR", "PR", "SD", "PD")   # clinical order
  exported <- as.vector(rbind(paste0(categories, "_count"), paste0(categories, "_percent")))

  empty <- make(d[0, ])
  empty$init()
  expect_identical(rates(empty), paste0("response_", categories))
  expect_identical(grep("_count$|_percent$", metric(empty, "metric"), value = TRUE), exported)

  a <- make(d)
  suppressWarnings(suppressMessages(for (i in 1:2) { a$init(); a$run() }))
  expect_identical(rates(a)[1:4], paste0("response_", categories))
  value <- stats::setNames(as.numeric(metric(a, "value")), metric(a, "metric"))
  expect_identical(anyDuplicated(names(value)), 0L)
  expect_equal(unname(value[paste0(categories, "_count")]), c(2, 2, 0, 3))
  expect_equal(value[["no_recorded_response_count"]], 1)   # only the data show this one
  a <- oncopath_rerun(a, transform(d, r = replace(r, 8, "SD")))
  expect_false("no_recorded_response_count" %in% metric(a, "metric"))
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): diagnosticmeta's warnings are native notices or notes
#   on the table they are about; a panel that explains something has no alarm colours.
test_that("diagnosticmeta draws no warning as a coloured panel", {
  audit_skip_unloaded("diagnosticmeta")
  d <- data.frame(study = paste("Study", 1:6), tp = c(45, 38, 60, 22, 51, 30), fp = c(5, 8, 12, 3, 9, 6),
                  fn = c(5, 7, 0, 4, 9, 6), tn = c(95, 82, 110, 60, 101, 70))
  a <- oncopath_run("diagnosticmeta", d, study = "study", true_positives = "tp", false_positives = "fp",
                    false_negatives = "fn", true_negatives = "tn", show_analysis_summary = TRUE, show_interpretation = TRUE,
                    show_methodology = TRUE, show_plot_explanations = TRUE, forest_plot = TRUE, sroc_plot = TRUE,
                    funnel_plot = TRUE, zero_cell_correction = "constant")
  html <- Filter(function(x) inherits(x, "Html") && nzchar(paste(x$content, collapse = "")), a$results$items)
  text <- vapply(html, function(x) paste(x$content, collapse = ""), "")
  expect_true(all(c("summary", "interpretation", "about") %in% vapply(html, function(x) x$name, "")))
  expect_identical(grep("rgba\\((255, ?202, ?33|216, ?33, ?50)|#ffc107|#dc3545", text, ignore.case = TRUE), integer(0))

  # The zero-cell correction: one notice, and the caution as a note on the bivariate table.
  expect_true(.native_notice_has(a$results, "INFO", "Zero-cell correction applied"))
  expect_equal(sum(grepl("Zero-cell correction applied", .native_notice_titles(a$results), fixed = TRUE)), 1)
  expect_no_match(text, "Zero-Cell Correction Applied", fixed = TRUE)
  expect_match(a$results$bivariateresults$notes$zero_cell_warning$note, "interpreted with caution", fixed = TRUE)
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): a method is short enough to be checked branch by branch:
#   no OncoPath method has over 350 lines of code.
test_that("no OncoPath method is over 350 lines of code", {
  skip_if_no_oncopath_source()
  absent <- audit_absent(oncopath_root, audit_analyses)
  for (a in setdiff(audit_analyses, absent)) {
    code <- utils::getParseData(parse(oncopath_file("R", paste0(a, ".b.R")), keep.source = TRUE))
    code_lines <- unique(code$line1[code$terminal & code$token != "COMMENT"])
    parents <- code$parent[code$token == "FUNCTION"]
    methods <- code[code$id %in% parents, ]
    size <- vapply(seq_len(nrow(methods)), function(i)
      sum(code_lines >= methods$line1[i] & code_lines <= methods$line2[i]), 1L)
    expect_gt(length(size), 20)
    expect_identical(paste0(a, ".b.R:", methods$line1)[size > 350], character(0))
  }
  audit_skip_absent(absent, oncopath_root)
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): zto is for a quantity between 0 and 1; it fixes the
#   decimals, so a small or a large value of anything else is shown badly
test_that("quantities that can exceed 1 do not use the zto format", {
  skip_if_not_installed("yaml")
  dir <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(dir), "requires source tree")
  free <- list(
    diagnosticmeta = c("bivariateresults.estimate", "bivariateresults.ci_lower", "bivariateresults.ci_upper",
      "hsrocresults.estimate", "hsrocresults.std_error", "hsrocresults.z_value",
      "heterogeneity.q_statistic", "heterogeneity.tau_squared", "metaregression.estimate",
      "metaregression.std_error", "metaregression.ci_lower", "metaregression.ci_upper",
      "metaregression.z_value", "publicationbias.statistic"),
    ihcheterogeneity = c("samplingbiastable.mean_diff", "samplingbiastable.ci_lower", "samplingbiastable.ci_upper",
      "samplingbiastable.loa_lower", "samplingbiastable.loa_upper", "samplingbiastable.loa_lower_lcl",
      "samplingbiastable.loa_lower_ucl", "samplingbiastable.loa_upper_lcl",
      "samplingbiastable.loa_upper_ucl", "samplingbiastable.effect_size", "samplingbiastable.slope",
      "variancetable.variance", "spatialanalysistable.mean_value", "compartmentComparison.value",
      "compartmentComparison.ci_lower", "compartmentComparison.ci_upper", "compartmentTests.statistic"),
    pathagreement = c("kappaTable.z", "iccTable.f_value", "characteristicAssociations.test_statistic"))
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

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): rows that follow from the options or from the levels
#   of a variable are laid out by .init(), which has the columns but no cases in jamovi; .run() fills the same rows.
#   A row with nothing to report stays, blank, with the reason as a footnote.
test_that("diagnosticmeta lays out the meta-regression terms in .init()", {
  audit_skip_unloaded("diagnosticmeta")
  d <- data.frame(study = paste("Study", 1:12), tp = c(45, 38, 60, 25, 71, 33, 52, 48, 41, 36, 58, 27),
                  fp = c(5, 8, 3, 6, 9, 4, 7, 2, 6, 7, 4, 5), fn = c(6, 9, 5, 7, 10, 3, 8, 4, 9, 5, 7, 6),
                  tn = c(90, 70, 85, 60, 95, 66, 80, 77, 88, 72, 81, 63),
                  mod = factor(rep(c("CT", "MRI", "PET"), 4), levels = c("CT", "US", "MRI", "PET")))
  make <- function(data) diagnosticmetaClass$new(data = data, options = diagnosticmetaOptions$new(
    study = "study", true_positives = "tp", false_positives = "fp", false_negatives = "fn", true_negatives = "tn",
    covariate = "mod", meta_regression = TRUE))
  empty <- make(d[0, ])
  empty$init()
  a <- make(d)
  suppressWarnings(suppressMessages(for (i in 1:2) { a$init(); a$run() }))
  table <- a$results$metaregression
  expect_length(empty$results$metaregression$rowKeys, 8)   # intercept and three contrasts, twice
  expect_identical(table$rowKeys, empty$results$metaregression$rowKeys)
  shown <- table$asDF
  expect_identical(is.na(shown$estimate), rep(c(FALSE, TRUE, FALSE, FALSE), 2))
  expect_match(.footnotes(table), "no study in this model has this level", fixed = TRUE)
})

test_that("ihcheterogeneity lays out the rows of the selected measurements in .init()", {
  audit_skip_unloaded("ihcheterogeneity")
  d <- oncopath_ihc()
  tables <- c("reproducibilitytable", "samplingbiastable", "variancetable", "samplesizetable")
  keys <- function(a) lapply(stats::setNames(nm = tables), function(n) as.character(unlist(a$results[[n]]$rowKeys)))
  empty <- oncopath_ihc_object(d[0, ])
  empty$init()
  expect_identical(lengths(keys(empty)), c(reproducibilitytable = 8L, samplingbiastable = 3L, variancetable = 4L, samplesizetable = 3L))
  a <- oncopath_ihc_object(d)
  suppressWarnings(suppressMessages(for (i in 1:2) { a$init(); a$run() }))
  expect_identical(keys(a), keys(empty))

  # Too few cases have the second region: its rows stay and say so.
  oncopath_rerun(a, transform(d, b2 = replace(b2, -(1:2), NA)))
  expect_identical(keys(a), keys(empty))
  expect_identical(is.na(a$results$samplingbiastable$asDF$n), c(FALSE, TRUE, TRUE))
  expect_match(.footnotes(a$results$samplingbiastable), "fewer than 3 cases have both measurements", fixed = TRUE)
  expect_match(.footnotes(a$results$reproducibilitytable), "fewer than 5 cases have both measurements", fixed = TRUE)
})

test_that("waterfall lays out metrics, person-time and group rows in .init()", {
  audit_skip_unloaded("waterfall")
  d <- do.call(rbind, lapply(1:10, function(i) data.frame(id = sprintf("P%02d", i), t = c(0, 2, 4),
    size = 50 * c(1, c(0.4, 0.8, 1.5)[1 + i %% 3], c(0.3, 0.9, 1.6)[1 + i %% 3]), g = c("B", "A")[1 + i %% 2])))
  d$g <- factor(d$g, levels = c("B", "None", "A"))
  tables <- c("clinicalMetrics", "personTimeTable", "groupComparisonTable", "groupComparisonTest")
  keys <- function(a) lapply(stats::setNames(nm = tables), function(n) as.character(unlist(a$results[[n]]$rowKeys)))
  make <- function(data) waterfallClass$new(data = data, options = waterfallOptions$new(
    patientID = "id", responseVar = "size", timeVar = "t", inputType = "raw", groupVar = "g"))
  empty <- make(d[0, ])
  empty$init()
  expect_identical(lengths(keys(empty)), c(clinicalMetrics = 6L, personTimeTable = 5L, groupComparisonTable = 3L, groupComparisonTest = 2L))
  a <- make(d)
  suppressWarnings(suppressMessages(for (i in 1:2) { a$init(); a$run() }))
  expect_identical(keys(a), keys(empty))
  groups <- a$results$groupComparisonTable$asDF
  expect_identical(groups$group, c("B", "None", "A"))
  expect_equal(groups$n_patients, c(5, NA, 5))
  expect_match(.footnotes(a$results$groupComparisonTable), "no patient in this group is evaluable", fixed = TRUE)

  # Nobody responds: the timing rows and the response test stay, blank. One patient is not evaluable.
  oncopath_rerun(a, transform(d, size = ifelse(id == "P01" & t > 0, NA, 50 + t)))
  expect_identical(keys(a)[-1], keys(empty)[-1])
  expect_identical(setdiff(keys(a)$clinicalMetrics, keys(empty)$clinicalMetrics), c("orr_all", "dcr_all"))
  expect_match(.footnotes(a$results$clinicalMetrics), "No patient reached a response", fixed = TRUE)
  expect_true(all(is.na(a$results$groupComparisonTest$asDF$p_value)))
})

test_that("swimmerplot lays out person-time, milestone, event and test rows in .init()", {
  audit_skip_unloaded("swimmerplot")
  d <- data.frame(id = sprintf("P%02d", 1:8), s = 0, e = c(5, 8, 12, 6, 9, 14, 7, 11), m1 = 1:8 / 4, m2 = NA_real_, et = 1,
                  r = factor(rep(c("CR", "PD"), 4), levels = c("PD", "SD", "CR")),
                  ev = factor(rep(c("Tox", "Scan"), 4), levels = c("Tox", "Relapse", "Scan")),
                  g = factor(rep(c("A", "B"), each = 4)))
  tables <- c("personTimeTable", "milestoneTable", "eventMarkerTable", "groupComparisonTest")
  keys <- function(a) lapply(stats::setNames(nm = tables), function(n) as.character(unlist(a$results[[n]]$rowKeys)))
  make <- function(data) swimmerplotClass$new(data = data, options = swimmerplotOptions$new(
    patientID = "id", startTime = "s", endTime = "e", responseVar = "r", groupVar = "g",
    milestone1Name = "Surgery", milestone1Date = "m1", milestone2Name = "Biopsy", milestone2Date = "m2",
    showEventMarkers = TRUE, eventVar = "ev", eventTimeVar = "et"))
  empty <- make(d[0, ])
  empty$init()
  expect_identical(keys(empty), list(personTimeTable = c("CR", "SD", "PD"), milestoneTable = c("Biopsy", "Surgery"),
                                     eventMarkerTable = c("Relapse", "Scan", "Tox"), groupComparisonTest = c("1", "2")))
  a <- make(d)
  suppressWarnings(suppressMessages(for (i in 1:2) { a$init(); a$run() }))
  expect_identical(keys(a), keys(empty))
  expect_equal(a$results$personTimeTable$asDF$n_patients, c(4, NA, 4))
  expect_equal(a$results$milestoneTable$asDF$n_events, c(NA, 8))
  expect_equal(a$results$eventMarkerTable$asDF$n_events, c(NA, 4, 4))
  expect_match(.footnotes(a$results$personTimeTable), "No patient in the analysis has this category", fixed = TRUE)
  expect_match(.footnotes(a$results$milestoneTable), "no usable time", fixed = TRUE)
  expect_match(.footnotes(a$results$eventMarkerTable), "No event of this type", fixed = TRUE)
})

test_that("pathagreement lays out rows from options, raters and categories in .init()", {
  audit_skip_unloaded("pathagreement")
  levels <- c("Low", "Never", "Mid", "High")
  base <- rep(c("Low", "Mid", "High"), 8)
  rater <- function(change) factor(replace(base, change, "Mid"), levels = levels)
  d <- data.frame(a = rater(1:3), b = rater(4:6), c = rater(7:12), d = rater(10:18), ref = factor(base, levels = levels))
  tables <- c("gwetACTable", "pabakTable", "consensusSummary", "raterBiasTable", "stabilityTable", "categoryTable",
              "diagnosticAccuracyTable", "diagnosticStyleTable", "styleSummaryTable", "styleGroupSummary",
              "styleGroupProfiles", "referenceComparison", "sampleSizeTable")
  keys <- function(a) lapply(stats::setNames(nm = tables), function(n) as.character(unlist(a$results[[n]]$rowKeys)))
  make <- function(data) pathagreementClass$new(data = data, options = pathagreementOptions$new(
    vars = c("a", "b", "c", "d"), gwetAC = TRUE, pabak = TRUE, consensus = TRUE, raterBiasAnalysis = TRUE,
    agreementStabilityAnalysis = TRUE, bootstrapSamples = 100, categoryAnalysis = TRUE, pathologyContext = TRUE,
    performClustering = TRUE, nStyleGroups = 2, referenceStandard = "ref", sampleSizePlanning = TRUE, pairwiseAnalysis = TRUE))
  empty <- make(d[0, ])
  empty$init()
  expect_identical(unname(lengths(keys(empty))), c(2L, 1L, 8L, 4L, 2L, 4L, 4L, 4L, 2L, 2L, 8L, 2L, 3L))
  a <- make(d)
  suppressWarnings(suppressMessages(for (i in 1:2) { a$init(); a$run() }))
  expect_identical(keys(a), keys(empty))
  category <- a$results$categoryTable
  expect_identical(category$asDF$category, levels)
  expect_identical(is.na(category$asDF$frequency), levels == "Never")
  expect_match(.footnotes(category), "No case in this analysis was rated with this category", fixed = TRUE)
  # Nobody used "Never", so its count in each style group is 0, not a blank.
  profiles <- a$results$styleGroupProfiles$asDF
  expect_identical(profiles$frequency[profiles$category == "Never"], c(0, 0))
  expect_false(anyNA(profiles$frequency))

  # Four cases cannot be clustered: the style tables keep their rows and say so.
  oncopath_rerun(a, d[c(1, 5, 9, 20), ])
  expect_identical(keys(a)$styleGroupSummary, c("1", "2"))
  expect_true(all(is.na(a$results$styleGroupSummary$asDF$n_raters)))
  expect_match(.footnotes(a$results$styleGroupSummary), "at least 5 cases", fixed = TRUE)
})

test_that("pathagreement lays out the reader workflow tables in .init()", {
  audit_skip_unloaded("pathagreement")
  yn <- function(x) factor(x, levels = c("No", "Yes"))
  d <- data.frame(a = yn(rep(c("Yes", "No"), 6)), b = yn(rep(c("Yes", "No", "No"), 4)), ref = yn(rep(c("Yes", "No", "Yes", "No"), 3)))
  tables <- c("readerSettings", "readerDataSummary", "readerAccuracyTable", "cutoffAgreementTable")
  rows <- function(a) vapply(tables, function(n) a$results[[n]]$rowCount, 0)
  make <- function(data, positive = "Yes") pathagreementClass$new(data = data, options = pathagreementOptions$new(
    vars = c("a", "b"), readerWorkflow = "binary", readerPositive = positive, readerNegative = "No",
    referenceStandard = "ref", referenceAccuracy = TRUE, referencePositive = "Yes", referenceNegative = "No"))
  empty <- make(d[0, ])
  empty$init()
  a <- make(d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  expect_true(all(rows(empty) > 1))
  expect_identical(rows(empty), rows(a))

  # Without the positive label the analysis is not set up: one row, the next step.
  empty <- make(d[0, ], "")
  empty$init()
  expect_equal(unname(rows(empty)), c(1, 0, 0, 0))

  # Long format: the readers are the levels of the reader column.
  long <- expand.grid(id = sprintf("C%02d", 1:12), reader = c("R1", "R2"), arm = c("Pre", "Post"))
  long$rating <- yn(rep(c("Yes", "No", "No", "Yes", "No"), length.out = 48))
  long$ref <- yn(rep(rep(c("Yes", "No"), 6), 4))
  tables <- c("readerSettings", "readerDataSummary", "readerAvailability", "readerModalitySummary", "readerModalityContrast")
  make <- function(data) pathagreementClass$new(data = data, options = pathagreementOptions$new(
    readerWorkflow = "binary", readerFormat = "long", caseID = "id", readerID = "reader", modality = "arm",
    rating = "rating", baselineModality = "Pre", comparisonModality = "Post", readerPositive = "Yes",
    readerNegative = "No", referenceStandard = "ref", referenceAccuracy = TRUE, referencePositive = "Yes",
    referenceNegative = "No", readerModalityComparison = TRUE))
  empty <- make(long[0, ])
  empty$init()
  a <- make(long)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  expect_true(all(rows(empty) > 1))
  expect_identical(rows(empty), rows(a))
})

test_that("pathagreement shows no empty table before two raters are selected, and says why a ticked one stays empty", {
  audit_skip_unloaded("pathagreement")
  # User decision 2026-12-31.
  tables <- function(item) {
    if (!isTRUE(item$visible)) return(list())
    if (inherits(item, "Group")) return(unlist(lapply(item$items, tables), recursive = FALSE))
    if (inherits(item, "Table") || inherits(item, "Image")) list(item) else list()
  }
  rating <- function(shift) factor(c("Low", "Mid", "High")[1 + (0:29 + shift) %% 3], levels = c("Low", "Mid", "High"))
  d <- data.frame(a = rating(0), b = replace(rating(0), 1:4, "Mid"))
  build <- function(...) pathagreementClass$new(options = pathagreementOptions$new(...), data = d)
  run <- function(a) suppressWarnings(suppressMessages({ a$init(); a$run() }))
  one <- build(vars = "a", performClustering = TRUE, pathologyContext = TRUE)
  one$init()
  expect_length(tables(one$results), 0)
  run(one)
  expect_length(tables(one$results), 0)
  two <- build(vars = c("a", "b"), performClustering = TRUE, pathologyContext = TRUE)
  run(two)
  shown <- Filter(function(x) inherits(x, "Table"), tables(two$results))
  names(shown) <- vapply(shown, function(x) x$name, "")
  for (name in c("diagnosticStyleTable", "styleGroupSummary", "diagnosticAccuracyTable")) {
    expect_true(name %in% names(shown), info = name)
    notes <- unlist(lapply(shown[[name]]$notes, function(x) x$note))
    expect_match(paste(notes, collapse = " "), "at least 3 raters|Select a reference", info = name)
  }
  # The reader workflow keeps the one table that names the next step.
  reader <- build(vars = "a", readerWorkflow = "binary")
  run(reader)
  expect_identical(unname(vapply(tables(reader$results), function(x) x$name, "")), "readerSettings")
  expect_match(paste(reader$results$readerSettings$asDF$value, collapse = " "), "[a-z]")
})

test_that("pathagreement keeps running when no case was rated by every reader, and drops the old notes", {
  audit_skip_unloaded("pathagreement")
  set.seed(2)
  rating <- function() factor(sample(c("Benign", "Malignant"), 60, TRUE))
  d <- data.frame(R1 = rating(), R2 = rating(), R3 = rating(), ref = rating())
  a <- oncopath_run("pathagreement", d, vars = c("R1", "R2", "R3"), referenceStandard = "ref", pathologyContext = TRUE,
                    pairwiseAnalysis = TRUE)
  a$results$referenceComparison$setNote("earlier", "from an earlier run")
  d[cbind(1:60, rep(1:3, 20))] <- NA
  expect_no_error(oncopath_rerun(a, d))
  expect_equal(a$results$diagnosticAccuracyTable$rowCount, 3)
  expect_null(a$results$referenceComparison$notes$earlier)
})

test_that("swimmerplot drops the units note together with the summary it describes", {
  audit_skip_unloaded("swimmerplot")
  d <- data.frame(id = c("a", "b"), s = 0, e = c(5, 8))
  a <- oncopath_run("swimmerplot", d, patientID = "id", startTime = "s", endTime = "e")
  a$results$summary$setNote("units", "from an earlier run")
  a$.__enclos_env__$private$.resetSummaryTable()
  expect_null(a$results$summary$notes$units)
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE (same class): an interval is two number columns, and a
# limit that was not reached is a blank cell with a note, not the letters "NR".
test_that("swimmerplot gives the confidence limits as numbers", {
  audit_skip_unloaded("swimmerplot")
  d <- data.frame(id = paste0("P", 1:12), s = 0, e = c(5, 8, 12, 15, 18, 20, 22, 25, 28, 30, 33, 36),
                  cens = c(1, 1, 0, 1, 0, 1, 0, 0, 0, 0, 0, 0), resp = factor(rep(c("CR", "PR", "SD", "PD"), 3)))
  a <- oncopath_run("swimmerplot", d, patientID = "id", startTime = "s", endTime = "e", censorVar = "cens",
                    responseVar = "resp", personTimeAnalysis = TRUE, responseAnalysis = TRUE)
  tab <- a$results$advancedMetrics
  cell <- function(key, col) tab$getCell(rowKey = key, col = col)$value
  km <- summary(survival::survfit(survival::Surv(d$e, 1 - d$cens) ~ 1))$table
  expect_equal(cell("median_followup", "ci_lower"), unname(km[["0.95LCL"]]))
  expect_identical(cell("median_followup", "ci_upper"), "")
  expect_match(tab$notes$open_limit$note, "was not reached")
  ci <- stats::binom.test(6, 12)$conf.int * 100
  expect_equal(c(cell("orr", "ci_lower"), cell("orr", "ci_upper")), as.numeric(ci))
  expect_identical(cell("iqr", "ci_lower"), "")
  # With every patient followed to the end both limits exist or none does: the note goes.
  d$cens <- 1
  oncopath_rerun(a, d)
  expect_null(tab$notes$open_limit)
})
