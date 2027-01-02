audit_analyses <- c(
  "tableone", "summarydata", "reportcat", "benford", "checkdata",
  "dataquality", "outlierdetection", "agepyramid", "venn", "vartree",
  "alluvial", "crosstable", "chisqposttest", "categorize"
)

audit_root <- normalizePath(
  testthat::test_path("..", ".."),
  winslash = "/",
  mustWork = FALSE
)

audit_source_available <- dir.exists(file.path(audit_root, "jamovi")) &&
  dir.exists(file.path(audit_root, "R")) &&
  file.exists(file.path(audit_root, "DESCRIPTION"))

audit_resolve_pkg <- function() {
  desc <- file.path(audit_root, "DESCRIPTION")
  if (file.exists(desc)) {
    pkg <- as.character(read.dcf(desc, "Package")[1L])
    if (!is.na(pkg) && nzchar(pkg)) return(pkg)
  }
  pkg <- testthat::testing_package()
  if (is.character(pkg) && length(pkg) == 1L && nzchar(pkg)) return(pkg)
  stop("Cannot determine target package for audit test: neither local DESCRIPTION nor testthat::testing_package() is available.")
}

audit_pkg <- audit_resolve_pkg()
audit_ns <- asNamespace(audit_pkg)
audit_get <- function(name) get(name, envir = audit_ns, inherits = FALSE)
audit_has <- function(name) exists(name, envir = audit_ns, inherits = FALSE)

read_definition <- function(analysis, kind) {
  yaml::read_yaml(file.path(audit_root, "jamovi", paste0(analysis, ".", kind, ".yaml")))
}

# Options whose translator wraps every .() string in \u00ab...\u00bb, so a string inside a string shows
audit_with_pseudo <- function(opts) {
  unlockBinding("translate", opts)
  opts$translate <- function(text, n = 1) paste0("\u00ab", text, "\u00bb")
  opts
}

audit_native_notice_text <- function(res) {
  items <- if (inherits(res, "Analysis")) {
    res$results$items
  } else if (inherits(res, "Group")) {
    res$items
  } else {
    list()
  }
  ns <- Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), items)
  if (length(ns) == 0L) return("")
  paste(vapply(ns, function(n) as.character(n$content), character(1)), collapse = "\n\n")
}

collect_named_nodes <- function(value) {
  found <- list()
  visit <- function(node) {
    if (!is.list(node)) return()
    if (!is.null(node$name)) found[[length(found) + 1L]] <<- node
    for (child in node) visit(child)
  }
  visit(value)
  found
}

collect_refs <- function(value) {
  found <- character()
  visit <- function(node) {
    if (!is.list(node)) return()
    if (!is.null(node$refs)) found <<- c(found, unlist(node$refs, use.names = FALSE))
    for (child in node) visit(child)
  }
  visit(value)
  unique(found)
}

test_that("audited YAML definitions have internally consistent option names", {
  skip_if_not(audit_source_available, "package source tree not available")

  for (analysis in audit_analyses) {
    analysis_def <- read_definition(analysis, "a")
    result_def <- read_definition(analysis, "r")
    ui_def <- read_definition(analysis, "u")

    option_names <- vapply(analysis_def$options, `[[`, character(1), "name")
    ui_names <- vapply(collect_named_nodes(ui_def$children), function(node) {
      as.character(node$name)
    }, character(1))
    result_nodes <- collect_named_nodes(result_def$items)
    clear_with <- unique(unlist(lapply(result_nodes, `[[`, "clearWith")))

    expect_true(
      all(ui_names %in% option_names),
      info = paste(analysis, "contains a UI control without a matching option")
    )
    expect_true(
      all(clear_with %in% option_names),
      info = paste(analysis, "contains an invalid clearWith entry")
    )
  }
})

test_that("release and dependency metadata satisfy the audit", {
  skip_if_not(audit_source_available, "package source tree not available")

  description <- read.dcf(file.path(audit_root, "DESCRIPTION"))
  imports <- trimws(strsplit(description[1, "Imports"], ",")[[1]])
  imports <- sub("\\s*\\(.*$", "", imports)
  suggests <- trimws(strsplit(description[1, "Suggests"], ",")[[1]])
  suggests <- sub("\\s*\\(.*$", "", suggests)
  module_meta <- yaml::read_yaml(file.path(audit_root, "jamovi", "0000.yaml"))

  version_string <- unname(description[1, "Version"])
  expect_gte(utils::compareVersion(version_string, "1.0.0"), 0)
  expect_equal(as.character(module_meta$version), version_string)
  expect_true(all(c("MASS", "boot") %in% imports))
  expect_true("naniar" %in% c(imports, suggests))
})

test_that("citation references resolve with exact casing", {
  skip_if_not(audit_source_available, "package source tree not available")

  references <- yaml::read_yaml(file.path(audit_root, "jamovi", "00refs.yaml"))
  reference_names <- names(references$refs)

  for (analysis in audit_analyses) {
    result_def <- read_definition(analysis, "r")
    referenced <- collect_refs(result_def)
    expect_true(
      all(referenced %in% reference_names),
      info = paste(analysis, "contains an unresolved citation key")
    )
  }

  expect_true(all(c("UpSetR", "ComplexUpset", "naniar") %in% reference_names))
  expect_false("BaylorEdPsych" %in% reference_names)

  # library-audit 2026-09-16 ClinicoPathDescriptives [LOW] DONE: every citation in 00refs.yaml must
  #   carry a non-empty url (dichotomizing, AltmanRoyston2006; bulmer1979 regression closed 2026-12-17).
  no_url <- Filter(function(entry) is.null(entry$url) || !nzchar(trimws(entry$url)), references$refs)
  expect_identical(names(no_url), character(0))
  expect_identical(references$refs$dichotomizing$url, "https://doi.org/10.1002/sim.2331")
  expect_identical(references$refs$AltmanRoyston2006$url, "https://doi.org/10.1136/bmj.332.7549.1080")
  expect_identical(references$refs$bulmer1979$url, "https://archive.org/details/principlesofstat0000bulm")
})

test_that("result visibility and invalidation match audited behavior", {
  skip_if_not(audit_source_available, "package source tree not available")

  benford_results <- collect_named_nodes(read_definition("benford", "r")$items)
  benford_text <- Filter(function(node) identical(node$name, "text"), benford_results)[[1]]
  expect_false(identical(benford_text$visible, FALSE))

  crosstable_results <- collect_named_nodes(read_definition("crosstable", "r")$items)
  data_results <- Filter(function(node) {
    node$name %in% c("todo", "todo2", "analysisInfo", paste0("tablestyle", 1:4))
  }, crosstable_results)
  expect_true(all(vapply(data_results, function(node) {
    "excl" %in% node$clearWith
  }, logical(1))))

  chisq_ui <- read_definition("chisqposttest", "u")
  chisq_groups <- Filter(function(node) {
    identical(node$type, "CollapseBox")
  }, chisq_ui$children)
  expect_equal(
    vapply(chisq_groups, `[[`, character(1), "label"),
    c("Analysis Options", "Advanced Settings", "Output Panels")
  )
  expect_true(all(vapply(chisq_groups[-1], `[[`, logical(1), "collapsed")))

  checkdata_ui <- read_definition("checkdata", "u")
  checkdata_groups <- Filter(function(node) {
    identical(node$type, "CollapseBox")
  }, checkdata_ui$children)
  expect_equal(
    vapply(checkdata_groups, `[[`, character(1), "label"),
    c("Analysis Options", "Advanced Settings", "Educational Panels")
  )
  expect_true(all(vapply(checkdata_groups[-1], `[[`, logical(1), "collapsed")))

  alluvial_results <- read_definition("alluvial", "r")$items
  alluvial_notices <- Filter(function(node) {
    identical(node$name, "notices")
  }, alluvial_results)
  expect_length(alluvial_notices, 0L)
})

test_that("alluvial caches prepared data and preserves an external fill", {
  data <- data.frame(
    axis_a = factor(c("x", "y", NA, "x")),
    axis_b = factor(c("m", NA, "n", "m")),
    flow_group = factor(c("u", "v", "u", NA)),
    count = c(1, 2, 3, 4)
  )

  keep <- audit_get("alluvial")(
    data = data,
    vars = c("axis_a", "axis_b"),
    engine = "ggalluvial",
    fillGgalluvial = "flow_group",
    weight = "count",
    excl = FALSE
  )
  drop <- audit_get("alluvial")(
    data = data,
    vars = c("axis_a", "axis_b"),
    engine = "ggalluvial",
    fillGgalluvial = "flow_group",
    weight = "count",
    excl = TRUE
  )

  expect_equal(nrow(keep$plot$state$data), 4)
  expect_equal(nrow(drop$plot$state$data), 1)
  expect_equal(keep$plot$state$fill_var, "flow_group")
  expect_equal(sum(keep$plot$state$data$count), sum(data$count))
  expect_false(grepl(
    "self\\$data",
    paste(deparse(body(audit_get("alluvialClass")$private_methods$.plot)), collapse = "\n")
  ))
})

test_that("alluvial rejects invalid weight roles before aggregation", {
  all_missing <- data.frame(
    axis_a = factor(c("x", "y")),
    axis_b = factor(c("m", "n")),
    count = c(NA_real_, NA_real_)
  )
  expect_error(audit_get("alluvial")(
    data = all_missing,
    vars = c("axis_a", "axis_b"),
    engine = "ggalluvial",
    weight = "count"
  ), "No Valid Weights")

  reused <- data.frame(
    axis_a = c(1, 2),
    axis_b = factor(c("m", "n"))
  )
  expect_error(audit_get("alluvial")(
    data = reused,
    vars = c("axis_a", "axis_b"),
    engine = "ggalluvial",
    weight = "axis_a"
  ), "Weight Variable Reused")
})

test_that("HTML table backends escape data-derived labels", {
  payload <- "<img src=x onerror=alert(1)>"
  data <- data.frame(
    feature = factor(rep(c(payload, "safe"), 20)),
    group = factor(rep(c("A", "B"), each = 20)),
    check.names = FALSE
  )
  attr(data$feature, "label") <- payload

  table_one <- audit_get("tableone")(
    data = data,
    vars = "feature",
    sty = "t3",
    showSummary = FALSE,
    showAbout = FALSE,
    showReportSentence = FALSE,
    styledTable = TRUE
  )
  table_one_html <- paste(as.character(table_one$tablestyle3$content), collapse = "\n")
  expect_false(grepl(payload, table_one_html, fixed = TRUE))
  expect_match(table_one_html, "&lt;img", fixed = TRUE)
  expect_match(table_one_html, "<table", fixed = TRUE)

  arsenal <- audit_get("crosstable")(
    data = data,
    vars = "feature",
    group = "group",
    sty = "arsenal",
    styledTable = TRUE
  )
  finalfit <- audit_get("crosstable")(
    data = data,
    vars = "feature",
    group = "group",
    sty = "finalfit"
  )
  arsenal_html <- paste(as.character(arsenal$tablestyle1$content), collapse = "\n")
  expect_false(grepl(payload, arsenal_html, fixed = TRUE))
  expect_match(arsenal_html, "&lt;img", fixed = TRUE)
  expect_match(arsenal_html, "<table", fixed = TRUE)
  expect_match(arsenal_html, "Pearson", fixed = TRUE)
  # finalfit fills a native Table. Its cells and column titles are parsed as HTML by the client,
  # so a "<" that would open a tag is broken apart instead of escaped.
  table_text <- function(table) unlist(lapply(table$columns, function(col)
    c(col$title, vapply(col$cells, function(cell) paste(as.character(cell$value), collapse = ""), ""))))
  finalfit_text <- table_text(finalfit$finalfitTable)
  expect_false(any(grepl("<[A-Za-z/!?]", finalfit_text)))
  expect_true(any(grepl("< img src=x", finalfit_text, fixed = TRUE)))

  named_data <- data
  attr(named_data$feature, "label") <- NULL
  names(named_data)[1] <- payload
  named_arsenal <- do.call(audit_get("crosstable"), list(
    data = named_data,
    vars = payload,
    group = "group",
    sty = "arsenal",
    styledTable = TRUE
  ))
  named_finalfit <- do.call(audit_get("crosstable"), list(
    data = named_data,
    vars = payload,
    group = "group",
    sty = "finalfit"
  ))
  named_html <- paste(as.character(named_arsenal$tablestyle1$content), collapse = "\n")
  expect_false(grepl(payload, named_html, fixed = TRUE))
  expect_match(named_html, "&lt;img", fixed = TRUE)
  named_text <- table_text(named_finalfit$finalfitTable)
  expect_false(any(grepl("<[A-Za-z/!?]", named_text)))
  expect_true(any(grepl("< img src=x", named_text, fixed = TRUE)))

  caption_data <- data
  attr(caption_data$feature, "label") <- NULL
  names(caption_data)[2] <- payload
  tangram <- do.call(audit_get("crosstable"), list(
    data = caption_data,
    vars = "feature",
    group = payload,
    sty = "nejm",
    styledTable = TRUE
  ))
  tangram_html <- paste(
    as.character(tangram$tablestyle4$content),
    collapse = "\n"
  )
  expect_false(grepl(payload, tangram_html, fixed = TRUE))
  # The NEJM table no longer carries a caption naming the grouping variable (the
  # results item is titled with it), so the group name is not in this HTML at all.
  expect_match(tangram_html, "<table", fixed = TRUE)
  expect_false(grepl("class=\"caption\"", tangram_html, fixed = TRUE))
})

test_that("crosstable retains all data-quality messages when appending output", {
  data <- data.frame(
    feature = factor(c("x", "x", "y", "y", "x", "y")),
    group = factor(c("A", "A", "A", "B", "B", "B"))
  )
  result <- audit_get("crosstable")(
    data = data,
    vars = "feature",
    group = "group",
    sty = "gtsummary",
    p_adjust = "bonferroni"
  )
  notice <- audit_native_notice_text(result)
  notes <- as.character(result$notes$content)
  expect_match(notice, "Very small sample size", fixed = TRUE)
  expect_match(notice, "Small group detected", fixed = TRUE)
  # Warnings are native banners only: no Html notice panel beside them, and no
  # severity code printed as text ("STRONG_WARNING: ...").
  expect_false(any(c("errorNotice", "dataQualityNotice") %in% result$itemNames))
  expect_false(grepl("(ERROR|WARNING):", notice))
  expect_match(notes, "P-value adjustment with one variable has no effect", fixed = TRUE)
})

test_that("categorize source literals round-trip special characters", {
  generate_code <- audit_get("categorizeClass")$private_methods$.generateRCode
  labels <- c("O'Brien", paste0("path", "\\", "root"), "line one\nline two")
  code <- generate_code(
    varname = "tumor grade",
    method = "equal",
    nbins = 3,
    manual_breaks = "",
    sdmult = 1,
    label_style = "custom",
    labels_used = labels,
    newvarname = "risk group",
    includelowest = TRUE,
    rightclosed = TRUE,
    ordered = TRUE,
    exclude_oor = FALSE,
    n_obs = 9
  )

  parsed <- parse(text = code)
  environment <- new.env(parent = baseenv())
  environment$data <- data.frame("tumor grade" = 1:9, check.names = FALSE)
  eval(parsed, envir = environment)

  expect_equal(
    environment$labels,
    c("O'Brien", "path\\root", "line one\nline two")
  )
  expect_true("risk group" %in% names(environment$data))
})

test_that("chi-square chunk sizing and generated source handle both dimensions", {
  comparison_count <- audit_get("chisqposttestClass")$private_methods$.pairwiseComparisonCount
  # A dimension with fewer than 3 levels yields no pairwise comparison (a 2-level
  # dimension's only "pair" is the whole table, which the omnibus test answers).
  expect_equal(comparison_count(matrix(1, nrow = 2, ncol = 8)), 28)

  options <- audit_get("chisqposttestOptions")$new(
    rows = "tumor grade",
    cols = "response-group"
  )
  source <- audit_get("chisqposttestClass")$new(options = options)$asSource()
  expect_error(parse(text = source), NA)
  expect_equal(lengths(regmatches(source, gregexpr("rows =", source, fixed = TRUE))), 1)
  expect_equal(lengths(regmatches(source, gregexpr("cols =", source, fixed = TRUE))), 1)
})

test_that("MCAR diagnostics have explicit safe preconditions", {
  # The method is translated with jmvcore::.(), which resolves `self` from the
  # caller frame; a private method pulled off the generator has no instance, so
  # give its execution environment a minimal self before calling it detached.
  mcar_message <- audit_get("dataqualityClass")$private_methods$.mcarTestMessage
  env <- new.env(parent = environment(mcar_message))
  env$self <- list(options = list(translate = function(text, n = 1) text))
  environment(mcar_message) <- env
  expect_match(
    mcar_message(data.frame(x = c(1, NA))),
    "at least two numeric variables",
    fixed = TRUE
  )
  expect_match(
    mcar_message(data.frame(x = 1:3, y = 4:6)),
    "have no missing values",
    fixed = TRUE
  )
})

test_that("audited source removes obsolete and fragile patterns", {
  skip_if_not(audit_source_available, "package source tree not available")

  source_text <- function(name) {
    paste(readLines(file.path(audit_root, "R", paste0(name, ".b.R")), warn = FALSE),
          collapse = "\n")
  }
  source_lines <- function(name) {
    readLines(file.path(audit_root, "R", paste0(name, ".b.R")), warn = FALSE)
  }

  expect_match(source_text("summarydata"), "\\u{00B1}", fixed = TRUE)
  expect_false(grepl("&plusmn;", source_text("summarydata"), fixed = TRUE))
  expect_false(grepl("BaylorEdPsych", source_text("dataquality"), fixed = TRUE))
  # The vtree call is now dispatched through do.call() because ptable = TRUE returns
  # a data.frame rather than the tree widget, so the tree and the pattern table are
  # built by two separate calls. What matters is unchanged: every vtree::vtree CALL
  # is wrapped in a tryCatch, so a vtree failure surfaces as a message rather than an
  # unhandled error. Assert that property, not the old literal spelling.
  vt_code <- sub("#.*$", "", source_lines("vartree"))   # drop comments first
  vt_code <- paste(vt_code, collapse = "\n")
  call_sites <- regmatches(vt_code,
                           gregexpr("(?s).{200}vtree::vtree\\s*[,(]", vt_code, perl = TRUE))[[1]]
  expect_gt(length(call_sites), 0)
  expect_true(all(grepl("tryCatch", call_sites, fixed = TRUE)),
              info = "every vtree::vtree call site must sit inside a tryCatch")
  expect_false(any(grepl("^\\s*stop\\(", source_lines("tableone"))))
  expect_false(any(grepl("^\\s*stop\\(", source_lines("agepyramid"))))

  crosstable_schema <- paste(
    readLines(file.path(audit_root, "jamovi", "crosstable.a.yaml"), warn = FALSE),
    collapse = "\n"
  )
  expect_false(grepl("# - name: stratify", crosstable_schema, fixed = TRUE))
  expect_false(grepl("# - name: posthoc_method", crosstable_schema, fixed = TRUE))
  expect_false(grepl(
    "TODO (security): zero `htmltools::htmlEscape` calls",
    source_text("venn"),
    fixed = TRUE
  ))
  # The set calculation error is a notice now: markup in its technical detail must not open a tag.
  venn <- audit_get("vennClass")$new(
    options = audit_get("vennOptions")$new(var1 = "a", var1true = "y", var2 = "b", var2true = "y"),
    data = data.frame(a = c("y", "n"), b = c("y", "y")))
  venn$init()
  own <- venn$.__enclos_env__$private
  own$.generateSetCalculations(stop("bad <img src='x' onerror='alert(1)'> <LOD level"), c("a", "b"), NULL)
  own$.renderNotices()
  shown <- audit_native_notice_text(venn)
  expect_match(shown, "Technical detail: bad", fixed = TRUE)
  expect_false(grepl("<[A-Za-z/!?]", shown))
})

test_that("audited backends do not import whole third-party namespaces", {
  skip_if_not(audit_source_available, "package source tree not available")

  allowed <- c("jmvcore", "magrittr")
  for (analysis in audit_analyses) {
    lines <- readLines(
      file.path(audit_root, "R", paste0(analysis, ".b.R")),
      warn = FALSE
    )
    imports <- sub("^#' @import\\s+", "", grep("^#' @import\\s+", lines, value = TRUE))
    expect_true(
      all(imports %in% allowed),
      info = paste(analysis, "contains an unnecessary whole-package roxygen import")
    )
  }
})

test_that("audited checkbox labels use noun phrases", {
  skip_if_not(audit_source_available, "package source tree not available")

  action_verb <- "^(Show|Enable|Include|Exclude|Export|Generate|Calculate|Perform|Use)\\b"
  for (analysis in audit_analyses) {
    options <- read_definition(analysis, "a")$options
    bool_titles <- vapply(Filter(function(option) {
      identical(option$type, "Bool")
    }, options), `[[`, character(1), "title")
    expect_false(
      any(grepl(action_verb, bool_titles)),
      info = paste(analysis, "contains an action-verb checkbox title")
    )
  }
})

# A result that changes with the random seed names that seed next to it, and the same seed reproduces it
# (Random seed option).
test_that("seed-dependent Descriptives results show the seed and reproduce with it", {
  skip_if_not(audit_has("chisqposttestClass") && audit_has("categorizeClass") && audit_has("outlierdetectionClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  shown <- "Random seed: 777"
  notes <- function(table) unname(vapply(table$notes, function(n) n$note, ""))
  run <- function(name, data, ...) {
    a <- audit_get(paste0(name, "Class"))$new(options = audit_get(paste0(name, "Options"))$new(...), data = data)
    quiet(a$init())
    quiet(a$run())
    a
  }

  # chisqposttest: a table too large for the exact algorithm is tested by Monte Carlo simulation
  set.seed(1)
  counts <- as.data.frame(as.table(matrix(stats::rmultinom(1, 1500, outer(rep(0.2, 5), rep(1 / 6, 6))), 5)))
  big <- counts[rep(seq_len(nrow(counts)), counts$Freq), 1:2]
  names(big) <- c("a", "b")
  mc <- function() run("chisqposttest", big, rows = "a", cols = "b", testSelection = "fisher", seed = 777)
  first <- mc()
  expect_true(shown %in% notes(first$results$chisqTable))
  expect_identical(first$results$chisqTable$asDF$p, mc()$results$chisqTable$asDF$p)
  # the bootstrap interval for the effect size
  a <- factor(rep(c("x", "y"), each = 60))
  small <- data.frame(a, b = factor(ifelse(a == "x", sample(c("p", "q", "r"), 120, TRUE, c(.6, .3, .1)),
                                           sample(c("p", "q", "r"), 120, TRUE, c(.1, .3, .6)))))
  phi <- run("chisqposttest", small, rows = "a", cols = "b", phiCI = TRUE, seed = 777)
  expect_true(shown %in% notes(phi$results$posthocTable))

  # outlierdetection: MCD draws random subsets
  od <- run("outlierdetection", data.frame(x1 = stats::rnorm(200), x2 = stats::rnorm(200)), vars = c("x1", "x2"),
            method_category = "multivariate", multivariate_methods = "mcd", show_outlier_table = TRUE, seed = 777)
  expect_true(shown %in% notes(od$results$outlier_table))

  # categorize: natural breaks above 20000 observations come from a random subsample
  skip_if_not_installed("classInt")
  cz <- run("categorize", data.frame(v = stats::rnorm(20500)), var = "v", method = "jenks", nbins = 4,
            seed = 777, showcode = TRUE)
  expect_true(shown %in% notes(cz$results$breakpointsTable))
  expect_match(cz$results$rcode$content, "set.seed(777)", fixed = TRUE)
})

# library-audit 2026-09-16 ClinicoPathDescriptives [MEDIUM] DONE: the venn summary has one row per
#   selected variable - an option, not the data - so .init() lays those rows down, .run() fills
#   them idempotently with setRow() (no deleteRows()), and blanked cells emit "" (no ProtoBuf NaN)
test_that("the venn summary table is scaffolded before .run()", {
  skip_if_not(audit_has("vennClass"))
  d <- data.frame(A = factor(c("Pos", "Neg", "Pos")), B = factor(c("Neg", "Neg", "Pos")),
                  C = factor(c("Pos", "Pos", "Neg")))
  a <- audit_get("vennClass")$new(options = audit_get("vennOptions")$new(
    var1 = "A", var2 = "B", var4 = "C",
    var1true = "Pos", var2true = "Pos", var4true = "Pos"
  ), data = d)
  suppressWarnings(suppressMessages(a$init()))
  expect_identical(unlist(a$results$summary$rowKeys), c("var1", "var2", "var4"))
  suppressWarnings(suppressMessages(a$run()))
  expect_identical(unlist(a$results$summary$rowKeys), c("var1", "var2", "var4"))
  suppressWarnings(suppressMessages(a$run()))
  expect_identical(unlist(a$results$summary$rowKeys), c("var1", "var2", "var4"))
  expect_equal(a$results$summary$asDF$trueCount, c(2L, 1L, 2L))

  if (audit_source_available) {
    src <- paste(readLines(file.path(audit_root, "R", "venn.b.R"), warn = FALSE), collapse = "\n")
    expect_false(grepl("self\\$results\\$summary\\$deleteRows\\s*\\(", src))
  }

  # Blanked rows (e.g. while waiting for true levels) must serialize blank, not literal NaN
  a_wait <- audit_get("vennClass")$new(options = audit_get("vennOptions")$new(var1 = "A", var2 = "B"), data = d)
  suppressWarnings(suppressMessages({ a_wait$init(); a_wait$run() }))
  if (requireNamespace("RProtoBuf", quietly = TRUE)) {
    if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore"))) {
      testthat::local_mocked_bindings(
        RProtoBuf_new = RProtoBuf::new,
        RProtoBuf_serialize = RProtoBuf::serialize,
        RProtoBuf_read = RProtoBuf::read,
        .package = "jmvcore"
      )
    }
    getFromNamespace("initProtoBuf", "jmvcore")()
    pb <- as.character(a_wait$results$summary$asProtoBuf())
    expect_false(grepl("d: nan", pb, fixed = TRUE))
  }
})

# library-audit 2026-10-23 OncoPath [LOW] DONE (same class): descriptions name only what ships; the
#   crosstable description listed features "planned but not yet available" (guide section 27)
test_that("audited descriptions do not promise unreleased features", {
  skip_if_not(audit_source_available, "package source tree not available")
  promise <- "upcoming release|future release|coming soon|will be available|not yet available"
  for (analysis in audit_analyses) {
    path <- file.path(audit_root, "jamovi", paste0(analysis, ".a.yaml"))
    if (!file.exists(path)) next
    text <- unlist(read_definition(analysis, "a")$description)
    expect_false(any(grepl(promise, text, ignore.case = TRUE)), info = analysis)
  }
})

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW] DONE (outlierdetection site): the plot state holds
# the per-row score the plot draws, not the analysed rows; the image reads no dataset (requiresData: false)
# and redraws on a fresh instance with no data. A reject() inside the detection reaches jamovi as an error
# instead of being turned into a generic HTML panel on a "complete" analysis.
test_that("outlierdetection keeps a compact plot state, redraws without data, and lets reject() through", {
  skip_if_not(audit_has("outlierdetectionClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(2)
  n <- 500
  d <- data.frame(x = c(stats::rnorm(n - 3), 8, 9, 10), y = stats::rnorm(n))
  opts <- function(...) audit_get("outlierdetectionOptions")$new(show_visualization = TRUE, ...)
  has_df <- function(x) is.data.frame(x) || (is.list(x) && any(vapply(x, has_df, logical(1))))

  for (args in list(list(vars = c("x", "y"), method_category = "univariate", univariate_methods = "zscore"),
                    list(vars = c("x", "y"), method_category = "multivariate", multivariate_methods = "mahalanobis"))) {
    a1 <- audit_get("outlierdetectionClass")$new(options = do.call(opts, args), data = d)
    quiet({ a1$init(); a1$run() })
    st <- a1$results$plot$state
    expect_false(has_df(st), info = args$method_category)
    expect_identical(sort(names(st)), c("binary", "row_id", "row_id_is_orig", "score"))
    expect_length(st$score, n)
    expect_true(is.integer(st$row_id), info = args$method_category)
    expect_length(st$row_id, n)
    expect_true(is.logical(st$row_id_is_orig), info = args$method_category)
    expect_lt(length(serialize(st, NULL)), 16L * n + 1024L)
    expect_false(isTRUE(a1$results$plot$requiresData))

    a2 <- audit_get("outlierdetectionClass")$new(options = do.call(opts, args), data = d)
    quiet(a2$init())
    p2 <- a2$.__enclos_env__$private
    p2$.data <- NULL
    reads <- 0L
    p2$.readDataset <- function(...) { reads <<- reads + 1L; d }
    a2$results$plot$setState(unserialize(serialize(st, NULL)))
    f <- tempfile(fileext = ".png")
    grDevices::png(f, 600, 450)
    ret <- quiet(a2$.createImage(".plot", a2$results$plot))
    grDevices::dev.off()
    expect_true(isTRUE(ret))
    expect_identical(reads, 0L)
    expect_gt(file.info(f)$size, 1000L)
    unlink(f)
  }

  one <- audit_get("outlierdetectionClass")$new(
    options = opts(vars = "x", method_category = "multivariate", multivariate_methods = "mahalanobis"), data = d)
  quiet(one$init())
  # one variable under Multivariate methods is a partial selection: quiet guidance, not an error
  expect_no_error(quiet(one$run()))
  expect_true(isTRUE(one$results$todo$visible))
  expect_match(one$results$todo$content, "they need at least two variables", fixed = TRUE)
})

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW] DONE: the three visdat plots draw every cell of
# the selection, so their state holds only the variable names and the threshold (no rows, the same size at
# any n) and each renderer reads self$data, which jamovi re-reads for it on a redraw (requiresData: true).
test_that("dataquality plot states hold no rows and redraw from the re-read dataset", {
  skip_if_not(audit_has("dataqualityClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  has_df <- function(x) is.data.frame(x) || (is.list(x) && any(vapply(x, has_df, logical(1))))
  imgs <- c(plotDataOverview = ".plotDataOverview", plotMissingPatterns = ".plotMissingPatterns",
            plotDataTypes = ".plotDataTypes")
  make <- function(n) {
    set.seed(3)
    d <- data.frame(age = stats::rnorm(n, 60, 10), grade = factor(sample(c("G1", "G2", "G3"), n, TRUE)),
                    note = sample(c("a", "b", NA), n, TRUE), stringsAsFactors = FALSE)
    d$age[seq(1, n, by = 7)] <- NA
    a <- audit_get("dataqualityClass")$new(options = audit_get("dataqualityOptions")$new(
      vars = names(d), plot_data_overview = TRUE, plot_missing_patterns = TRUE, plot_data_types = TRUE), data = d)
    quiet({ a$init(); a$run() })
    list(a = a, d = d)
  }
  small <- make(200)
  large <- make(2000)
  for (nm in names(imgs)) {
    st <- small$a$results[[nm]]$state
    expect_false(is.null(st), info = nm)
    expect_false(has_df(st), info = nm)
    expect_true(all(names(st) %in% c("vars", "threshold", "skip_message")), info = nm)
    expect_identical(st$vars, names(small$d), info = nm)
    expect_identical(length(serialize(st, NULL)), length(serialize(large$a$results[[nm]]$state, NULL)), info = nm)
    expect_true(isTRUE(small$a$results[[nm]]$requiresData), info = nm)
  }

  # A redraw: jmvcore has nulled the data after .run(), and .createImage() re-reads it because the image
  # declares requiresData. Count the reads to prove the renderer drew from them.
  a <- small$a
  p <- a$.__enclos_env__$private
  p$.data <- NULL
  reads <- 0L
  p$.readDataset <- function(...) { reads <<- reads + 1L; small$d }
  for (nm in names(imgs)) {
    before <- reads
    grDevices::pdf(NULL)
    ok <- quiet(a$.createImage(imgs[[nm]], a$results[[nm]]))
    grDevices::dev.off()
    expect_true(isTRUE(ok), info = nm)
    expect_identical(reads, before + 1L, info = nm)
    expect_null(p$.data, info = nm)
  }
})

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW] DONE: an image that draws from image$state reads no
# dataset. requiresData: true is kept only where a renderer (or a private helper it calls) uses self$data.
# venn's four plots redraw with no dataset and no .run() caches: the state carries each distinct membership
# pattern with its count (the same size at any n) and the original variable names for the set labels.
test_that("images draw from state without a dataset, and requiresData is declared only where data is read", {
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  private_chain <- function(cls, fn, seen = character()) {
    if (fn %in% seen || is.null(cls$private_methods[[fn]])) return(seen)
    seen <- c(seen, fn)
    src <- paste(deparse(cls$private_methods[[fn]]), collapse = "\n")
    for (callee in unique(regmatches(src, gregexpr("(?<=private\\$)\\.[A-Za-z0-9_]+(?=\\()", src, perl = TRUE))[[1]]))
      seen <- private_chain(cls, callee, seen)
    seen
  }
  reads_data <- function(cls, fn) any(vapply(private_chain(cls, fn), function(f)
    grepl("self$data", paste(deparse(cls$private_methods[[f]]), collapse = "\n"), fixed = TRUE), logical(1)))
  for (analysis in intersect(audit_analyses, sub("\\.r\\.yaml$", "", list.files(file.path(audit_root, "jamovi"), "\\.r\\.yaml$")))) {
    cls_name <- paste0(analysis, "Class")
    if (!audit_has(cls_name)) next
    for (node in collect_named_nodes(read_definition(analysis, "r"))) {
      if (!identical(node$type, "Image") || !isTRUE(node$requiresData)) next
      expect_true(reads_data(audit_get(cls_name), node$renderFun), info = paste0(analysis, ":", node$name))
    }
  }

  skip_if_not(audit_has("vennClass"))
  set.seed(5)
  mk <- function(n) data.frame(A = factor(sample(c("Pos", "Neg"), n, TRUE)),
                               `Tumor grade` = factor(sample(c("Pos", "Neg"), n, TRUE)),
                               C = factor(sample(c("Pos", "Neg"), n, TRUE)), check.names = FALSE)
  run_venn <- function(d) {
    o <- audit_get("vennOptions")$new(var1 = "A", var1true = "Pos", var2 = "Tumor grade", var2true = "Pos",
                         var3 = "C", var3true = "Pos", var4 = NULL, var4true = NULL, var5 = NULL, var5true = NULL,
                         var6 = NULL, var6true = NULL, var7 = NULL, var7true = NULL, show_ggvenn = TRUE,
                         show_ggVennDiagram = TRUE, show_upsetR = TRUE, show_complexUpset = TRUE)
    a <- audit_get("vennClass")$new(options = o, data = d)
    quiet({ a$init(); a$run() })
    a
  }
  imgs <- c(plotGgvenn = ".plotGgvenn", plotGgVennDiagram = ".plotGgVennDiagram",
            plotUpsetR = ".plotUpsetR", plotComplexUpset = ".plotComplexUpset")
  small <- run_venn(mk(200))
  large <- run_venn(mk(2000))
  for (nm in names(imgs)) {
    expect_false(isTRUE(small$results[[nm]]$requiresData), info = nm)
    expect_identical(length(serialize(small$results[[nm]]$state, NULL)),
                     length(serialize(large$results[[nm]]$state, NULL)), info = nm)
  }

  # A redraw as jamovi does it after reopening the .omv: a fresh analysis, the saved state, no dataset
  # and no .run() caches. A dataset read would be counted.
  a <- run_venn(mk(200))
  fresh <- audit_get("vennClass")$new(options = a$options, data = mk(200))
  quiet(fresh$init())
  p <- fresh$.__enclos_env__$private
  p$.data <- NULL
  reads <- 0L
  p$.readDataset <- function(...) { reads <<- reads + 1L; mk(200) }
  for (nm in names(imgs)) {
    fresh$results[[nm]]$setState(a$results[[nm]]$state)
    grDevices::pdf(NULL)
    ok <- quiet(fresh$.createImage(imgs[[nm]], fresh$results[[nm]]))
    if (nm == "plotGgVennDiagram") built <- ggplot2::ggplot_build(ggplot2::last_plot())
    grDevices::dev.off()
    expect_true(isTRUE(ok), info = nm)
  }
  expect_identical(reads, 0L)
  labels <- unlist(lapply(built$data, function(l) unlist(lapply(l, function(col) if (is.character(col) || is.factor(col)) as.character(col)))))
  expect_true("Tumor grade" %in% labels)
  expect_false("Tumor.grade" %in% labels)
})

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW] DONE: the residual heatmap draws what .run() computed
# once - the r x c adjusted standardized residuals and the critical value - from image$state. A redraw builds no
# contingency table, runs no chi-square and reads no dataset (requiresData: false).
test_that("chisqposttest residual heatmap redraws from stored residuals without the dataset", {
  skip_if_not(audit_has("chisqposttestClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  mk <- function(reps) {
    base <- data.frame(Grade = rep(c("G1", "G2", "G3"), times = c(30, 40, 30)),
                       Response = c(rep(c("CR", "PR", "SD"), times = c(18, 8, 4)),
                                    rep(c("CR", "PR", "SD"), times = c(12, 16, 12)),
                                    rep(c("CR", "PR", "SD"), times = c(4, 8, 18))))
    d <- base[rep(seq_len(nrow(base)), reps), ]
    d$Grade <- factor(d$Grade); d$Response <- factor(d$Response)
    d
  }
  run_one <- function(d) {
    a <- audit_get("chisqposttestClass")$new(options = audit_get("chisqposttestOptions")$new(rows = "Grade", cols = "Response", plot = TRUE),
                                data = d)
    quiet({ a$init(); a$run() })
    a
  }
  small <- run_one(mk(1))
  large <- run_one(mk(10))
  st <- small$results$plot$state
  expect_false(isTRUE(small$results$plot$requiresData))
  expect_identical(sort(names(st)), c("critical", "stdres"))
  oracle <- stats::chisq.test(table(mk(1)$Grade, mk(1)$Response), correct = FALSE)$stdres
  expect_equal(unname(as.numeric(st$stdres)), unname(as.numeric(oracle)), tolerance = 1e-12)
  expect_identical(dimnames(st$stdres), dimnames(unclass(oracle)), ignore_attr = TRUE)
  expect_true(is.numeric(st$critical) && length(st$critical) == 1L)
  expect_identical(length(serialize(st$critical, NULL)), length(serialize(large$results$plot$state$critical, NULL)))
  expect_lt(length(serialize(st, NULL)), 2000L)

  # Redraw on a fresh analysis with only the saved state: no dataset, so a read or a rebuilt table would fail.
  fresh <- audit_get("chisqposttestClass")$new(options = small$options, data = mk(1))
  quiet(fresh$init())
  p <- fresh$.__enclos_env__$private
  p$.data <- NULL
  reads <- 0L
  p$.readDataset <- function(...) { reads <<- reads + 1L; mk(1) }
  fresh$results$plot$setState(st)
  grDevices::pdf(NULL)
  ok <- quiet(fresh$.createImage(".plot", fresh$results$plot))
  built <- ggplot2::ggplot_build(ggplot2::last_plot())
  grDevices::dev.off()
  expect_true(isTRUE(ok))
  expect_identical(reads, 0L)
  shown <- unlist(lapply(built$data, function(l) if ("label" %in% names(l)) as.character(l$label)))
  expect_setequal(sub("\\*$", "", shown), as.character(round(as.numeric(oracle), 2)))
})

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW]: checkdata spliced two sentences that began with a
#   space into its summary via %s; a translator who trims the space joins the sentences. Every .() literal
#   is a whole unit with no separator at either end, and sentences are joined outside the catalog.
test_that("translatable strings carry no leading or trailing separator", {
  skip_if_not(audit_source_available, "package source tree not available")
  padded <- character(0)
  for (analysis in audit_analyses) {
    path <- file.path(audit_root, "R", paste0(analysis, ".b.R"))
    if (!file.exists(path)) next
    pd <- utils::getParseData(parse(path, keep.source = TRUE))
    for (call_id in pd$parent[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "."]) {
      call <- pd$parent[pd$id == call_id]                 # the whole .( ... ) expression
      args <- pd$id[pd$parent == call & pd$token == "expr"]
      literal <- pd[pd$token == "STR_CONST" & pd$parent %in% args, , drop = FALSE]
      if (nrow(literal) == 0) next
      text <- parse(text = literal$text[1], keep.source = FALSE)[[1]]   # a literal parses to its string
      if (grepl("^([[:space:],;:]|- |\\.(?!\\.\\.))|[[:space:]]$", text, perl = TRUE))
        padded <- c(padded, sprintf("%s.b.R:%d %s", analysis, literal$line1[1], substr(text, 1, 40)))
    }
  }
  expect_identical(padded, character(0))
})

# library-audit 2026-09-16 ClinicoPathDescriptives [INFO]: four TODO comments (outlierdetection, checkdata x2,
#   dataquality); follow-ups live in TODO.md under the analysis's section, never in a code comment.
test_that("no TODO or FIXME comments remain in the analyses' R files", {
  skip_if_not(audit_source_available, "package source tree not available")
  files <- list.files(file.path(audit_root, "R"), pattern = "\\.R$", full.names = TRUE)
  files <- files[!grepl("\\.h\\.R$", files)]
  # the module ships all of R/; the source package also holds other modules' and parked analyses
  if (identical(unname(read.dcf(file.path(audit_root, "DESCRIPTION"), "Package")[1, 1]), "ClinicoPath")) {
    owners <- sub("[-.].*$", "", basename(files))
    files <- files[owners %in% audit_analyses]
  }
  expect_gt(length(files), 10)
  todo <- unlist(lapply(files, function(f) {
    hit <- grep("^\\s*#.*\\b(TODO|FIXME)\\b", readLines(f, warn = FALSE))
    if (length(hit)) sprintf("%s:%d", basename(f), hit)
  }))
  expect_identical(as.character(todo), character(0))
})

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW]: the catalog carried 31,691 entries from
#   other modules' analyses; it must reference only this module's files, and every Turkish sprintf
#   template must take the English template's arguments (8 reordered them, so Turkish runs errored).
test_that("translation catalog holds this module's strings and Turkish templates take the English arguments", {
  skip_if_not(audit_source_available, "package source tree not available")
  i18n <- file.path(audit_root, "jamovi", "i18n")
  skip_if_not(file.exists(file.path(i18n, "catalog.pot")), "module ships no translation catalog")

  refs <- grep("^#: ", readLines(file.path(i18n, "catalog.pot"), encoding = "UTF-8"), value = TRUE)
  refs <- unique(sub(":[0-9]+$", "", unlist(strsplit(sub("^#: ", "", refs), " ", fixed = TRUE))))
  # R/<file>, jamovi/<file> (js) and <analysis>/<path> (yaml) name their owner; package/analyses/<analysis>.<field> names an
  # analysis too; the other package* refs are this module's own 0000.yaml (title, datasets)
  analysis <- ifelse(startsWith(refs, "package/analyses/"),
    sub("^package/analyses/([^.]+)\\..*$", "\\1", refs), sub("/.*", "", refs))
  owner_exists <- ifelse(grepl("^(R|jamovi)/", refs), file.exists(file.path(audit_root, refs)),
    ifelse(startsWith(refs, "package") & !startsWith(refs, "package/analyses/"), TRUE,
      file.exists(file.path(audit_root, "jamovi", paste0(analysis, ".a.yaml")))))
  expect_identical(refs[!owner_exists], character(0))

  # each msgid/msgstr keyword line starts a field; the "..." lines after it continue that field
  po <- readLines(file.path(i18n, "tr.po"), encoding = "UTF-8")
  field <- regmatches(po, regexpr("^(msgid|msgstr|msgid_plural|msgstr\\[[0-9]+\\]|msgctxt) ", po))
  starts <- grepl("^(msgid|msgstr|msgid_plural|msgstr\\[[0-9]+\\]|msgctxt) \"", po)
  group <- cumsum(starts)
  inside <- group > 0 & (starts | startsWith(po, "\""))
  text <- tapply(sub('^[^"]*"(.*)"\\s*$', "\\1", po[inside]), group[inside], paste, collapse = "")
  text <- gsub("\\\\(.)", "\\1", gsub("\\\\n", "\n", text))
  kind <- trimws(field)
  is_id <- which(kind == "msgid")
  is_id <- is_id[is_id < length(kind) & kind[pmin(is_id + 1, length(kind))] == "msgstr"]
  conversion <- "%(?:[0-9]+\\$)?[-+0#]*[0-9]*(?:\\.[0-9]+)?[sdifeEgGxX]"
  candidates <- is_id[grepl(conversion, text[is_id], perl = TRUE) | grepl("%%", text[is_id], fixed = TRUE)]
  broken <- character(0)
  for (g in candidates) {
    msgid <- text[[g]]
    msgstr <- text[[g + 1]]
    conv <- regmatches(gsub("%%", "", msgid), gregexpr(conversion, gsub("%%", "", msgid), perl = TRUE))[[1]]
    if (!nzchar(msgstr) || (length(conv) == 0 && !grepl("%%", msgid, fixed = TRUE))) next
    if (any(grepl("$", conv, fixed = TRUE))) next  # a numbered msgid: types are checked by the gate
    args <- lapply(seq_along(conv), function(i) switch(substring(conv[i], nchar(conv[i])),
      s = paste0("S", i), d = , i = 100L + i, 0.5 + i + i / 100))
    shown <- tryCatch(vapply(seq_along(conv), function(i) sprintf(conv[i], args[[i]]), ""),
      error = function(e) NULL)
    if (is.null(shown) || is.null(tryCatch(do.call(sprintf, c(list(msgid), args)), error = function(e) NULL))) next
    out <- tryCatch(do.call(sprintf, c(list(msgstr), args)), error = function(e) NA_character_)
    if (is.na(out) || !all(vapply(shown, grepl, NA, x = out, fixed = TRUE))) broken <- c(broken, msgid)
  }
  expect_identical(broken, character(0))
})

# library-audit 2026-10-23 meddecide [MEDIUM] DONE (same class): every variable role sits in the
#   single top-level VariableSupplier first in the panel, never buried inside a CollapseBox (guide §12)
test_that("variable boxes come first, all in one top-level supplier", {
  skip_if_not(audit_source_available, "package source tree not available")
  count_nested_suppliers <- function(node, in_collapse = FALSE) {
    if (!is.list(node)) return(0L)
    here <- if (identical(node$type, "VariableSupplier") && in_collapse) 1L else 0L
    next_collapse <- in_collapse || identical(node$type, "CollapseBox")
    here + sum(vapply(node$children, count_nested_suppliers, integer(1), in_collapse = next_collapse))
  }
  for (analysis in audit_analyses) {
    u <- read_definition(analysis, "u")
    top <- u$children
    sup_idx <- which(vapply(top, function(x) is.list(x) && identical(x$type, "VariableSupplier"), logical(1)))
    nested <- sum(vapply(top, count_nested_suppliers, integer(1), in_collapse = FALSE))
    expect_equal(nested, 0L, info = paste(analysis, "buries a VariableSupplier in a CollapseBox"))
    expect_equal(length(sup_idx), 1L, info = paste(analysis, "should have one top-level VariableSupplier"))
    if (length(sup_idx) > 0L) {
      expect_equal(sup_idx[1], 1L, info = paste(analysis, "has another control before its VariableSupplier"))
    }
  }
})

# library-audit 2026-10-23 meddecide [HIGH] DONE (same class): tabular results in
#   ClinicoPathDescriptives (agepyramid, dataquality, outlierdetection, vartree, reportcat, venn)
#   use native jamovi Tables rather than hand-built HTML <table> or printed console text (guide §26)
test_that("ClinicoPathDescriptives tabular results are native Tables, not HTML or printed text", {
  skip_if_not(audit_source_available, "package source tree not available")
  no_html_table_analyses <- c("agepyramid", "dataquality", "outlierdetection", "reportcat", "vartree", "venn")
  for (analysis in no_html_table_analyses) {
    src_lines <- readLines(file.path(audit_root, "R", paste0(analysis, ".b.R")), warn = FALSE)
    code <- paste(sub("#.*$", "", src_lines), collapse = "\n")
    expect_false(grepl("<table\\b", code, ignore.case = TRUE),
                 info = paste(analysis, "still builds HTML <table> markup"))
    expect_false(grepl("capture\\.output\\s*\\(\\s*print\\s*\\(", code),
                 info = paste(analysis, "still prints an R object as console text"))
  }

  # Schema assertions for migrated native Table items
  item_type <- function(analysis, nm) {
    items <- collect_named_nodes(read_definition(analysis, "r")$items)
    hit <- Filter(function(x) identical(x$name, nm), items)
    if (length(hit) == 0L) NA_character_ else as.character(hit[[1]]$type)
  }
  expect_identical(item_type("agepyramid", "dataInfo"), "Table")
  expect_identical(item_type("dataquality", "qualitySummary"), "Table")
  expect_identical(item_type("dataquality", "visualOverview"), "Table")
  expect_identical(item_type("outlierdetection", "outlier_table"), "Table")
  expect_identical(item_type("outlierdetection", "method_comparison"), "Table")
  expect_identical(item_type("outlierdetection", "exclusion_summary"), "Table")
  expect_identical(item_type("vartree", "text2"), "Table")

  # Runtime & ProtoBuf verification across the four newly migrated native Tables
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  init_pb <- function(env = parent.frame()) {
    if (!requireNamespace("RProtoBuf", quietly = TRUE)) return(FALSE)
    if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore"))) {
      testthat::local_mocked_bindings(
        RProtoBuf_new = RProtoBuf::new,
        RProtoBuf_serialize = RProtoBuf::serialize,
        RProtoBuf_read = RProtoBuf::read,
        .package = "jmvcore",
        .env = env
      )
    }
    getFromNamespace("initProtoBuf", "jmvcore")()
    TRUE
  }
  has_pb <- init_pb()

  # 1. agepyramid::dataInfo
  if (audit_has("agepyramidClass")) {
    d_ap <- data.frame(
      Age = c(25, 35, 45, 55, NA, -5),
      Sex = factor(c("Female", "Male", "Female", "Male", "Female", "Male"))
    )
    ap <- audit_get("agepyramidClass")$new(
      options = audit_get("agepyramidOptions")$new(age = "Age", gender = "Sex", female = "Female", male = "Male"),
      data = d_ap
    )
    quiet({ ap$init(); ap$run() })
    di <- ap$results$dataInfo$asDF
    expect_equal(di$count[di$metric == "Initial observations"], 6L)
    expect_equal(di$count[di$metric == "Final observations"], 4L)
    expect_equal(di$count[di$metric == "Excluded"], 2L)
    expect_equal(di$pct[di$metric == "Excluded"], 2 / 6, tolerance = 1e-10)
    if (has_pb) expect_false(grepl("d: nan", as.character(ap$results$dataInfo$asProtoBuf()), fixed = TRUE))
  }

  # 2. dataquality::qualitySummary & visualOverview
  if (audit_has("dataqualityClass")) {
    d_dq <- data.frame(
      x = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 100, NA),
      g = factor(c("A", "A", "B", "B", "A", "B", "A", "B", "A", "B", "A", "B"))
    )
    dq <- audit_get("dataqualityClass")$new(
      options = audit_get("dataqualityOptions")$new(vars = c("x", "g"), check_missing = TRUE, check_duplicates = TRUE, plot_data_overview = TRUE),
      data = d_dq
    )
    quiet(dq$init())
    expect_identical(unlist(dq$results$qualitySummary$rowKeys), c("x", "g"))
    expect_identical(unlist(dq$results$visualOverview$rowKeys),
                     c("variables", "observations", "missing_vars", "complete_vars"))
    quiet(dq$run())
    qs <- dq$results$qualitySummary$asDF
    expect_equal(qs$n, c(12L, 12L))
    expect_equal(qs$missing, c(1L, 0L))
    expect_equal(qs$missing_pct[1], 1 / 12, tolerance = 1e-10)
    expect_equal(qs$outliers[1], 1L)
    expect_true(is.na(qs$outliers[2]))
    expect_equal(dq$results$visualOverview$asDF$count, c(2L, 12L, 1L, 1L))
    expect_false(grepl("<table\\b", as.character(dq$results$text$content), ignore.case = TRUE))
    if (has_pb) {
      expect_false(grepl("d: nan", as.character(dq$results$qualitySummary$asProtoBuf()), fixed = TRUE))
      expect_false(grepl("d: nan", as.character(dq$results$visualOverview$asProtoBuf()), fixed = TRUE))
    }
  }

  # 3. outlierdetection::outlier_table, method_comparison, exclusion_summary
  if (audit_has("outlierdetectionClass")) {
    set.seed(11)
    d_od <- data.frame(x = c(stats::rnorm(40), 25, -25), y = c(stats::rnorm(40), 25, -25))
    od <- audit_get("outlierdetectionClass")$new(
      options = audit_get("outlierdetectionOptions")$new(
        vars = c("x", "y"), method_category = "composite",
        show_outlier_table = TRUE, show_method_comparison = TRUE, show_exclusion_summary = TRUE
      ),
      data = d_od
    )
    quiet(od$init())
    expect_identical(unlist(od$results$exclusion_summary$rowKeys), c("complete", "outliers", "retained"))
    quiet(od$run())
    expect_gte(od$results$outlier_table$rowCount, 2L)
    expect_gte(od$results$method_comparison$rowCount, 1L)
    es <- od$results$exclusion_summary$asDF
    expect_equal(es$count[1], 42L)
    expect_equal(es$count[2] + es$count[3], 42L)
    expect_false(grepl("<table\\b", as.character(od$results$outlier_summary$content), ignore.case = TRUE))
    expect_false(grepl("<table\\b", as.character(od$results$exclusion_recommendations$content), ignore.case = TRUE))
    if (has_pb) {
      expect_false(grepl("d: nan", as.character(od$results$outlier_table$asProtoBuf()), fixed = TRUE))
      expect_false(grepl("d: nan", as.character(od$results$method_comparison$asProtoBuf()), fixed = TRUE))
      expect_false(grepl("d: nan", as.character(od$results$exclusion_summary$asProtoBuf()), fixed = TRUE))
    }
  }

  # 4. vartree::text2 (Pattern Table)
  if (audit_has("vartreeClass")) {
    d_vt <- data.frame(A = factor(c("x", "x", "y", "y", "x")), B = factor(c("p", "q", "p", "p", "q")))
    vt <- audit_get("vartreeClass")$new(options = audit_get("vartreeOptions")$new(vars = c("A", "B"), pattern = TRUE, ptable = TRUE), data = d_vt)
    quiet({ vt$init(); vt$run() })
    pt <- vt$results$text2$asDF
    expect_equal(nrow(pt), 3L)
    expect_equal(sum(pt$n), 5L)
    if (has_pb) expect_false(grepl("d: nan", as.character(vt$results$text2$asProtoBuf()), fixed = TRUE))

    vt_off <- audit_get("vartreeClass")$new(options = audit_get("vartreeOptions")$new(vars = c("A", "B"), pattern = FALSE, ptable = TRUE), data = d_vt)
    quiet({ vt_off$init(); vt_off$run() })
    expect_equal(nrow(vt_off$results$text2$asDF), 0L)
  }
})

test_that("checkdata and dataquality avoid nested .() clauses and leading-dash translations under pseudo-translation", {
  skip_if_not(audit_has("checkdataClass") && audit_has("dataqualityClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  with_pseudo <- audit_with_pseudo

  run_cd <- function(d, ...) {
    a <- audit_get("checkdataClass")$new(options = with_pseudo(audit_get("checkdataOptions")$new(...)), data = d)
    quiet({ a$init(); a$run() })
    a
  }
  cd_cases <- list(
    off = run_cd(data.frame(Age = c(-50, 300, rep(50, 30))), var = "Age",
                 showOutliers = FALSE, clinicalValidation = FALSE, showSummary = TRUE, showPatterns = TRUE),
    age = run_cd(data.frame(Age = c(-50, 300, NA, NA, NA, NA, NA, rep(50, 20), 50, 50)), var = "Age",
                 showOutliers = TRUE, clinicalValidation = TRUE, showSummary = TRUE, showPatterns = TRUE, mcarTest = TRUE),
    cat = run_cd(data.frame(Stage = factor(c("I", "II", "III", "I", "II"))), var = "Stage",
                 showOutliers = TRUE, clinicalValidation = TRUE, showSummary = TRUE, showPatterns = TRUE),
    few = run_cd(data.frame(Glucose = c(90, 95, 100)), var = "Glucose",
                 showOutliers = TRUE, clinicalValidation = TRUE, showSummary = TRUE, showPatterns = TRUE)
  )
  for (nm in names(cd_cases)) {
    a <- cd_cases[[nm]]
    for (rnm in c("qualityText", "naturalSummary", "outliers", "patterns")) {
      item <- a$results[[rnm]]
      txt <- if (inherits(item, "Html") || inherits(item, "Preformatted")) as.character(item$content)
             else if (inherits(item, "Table")) paste(unlist(item$asDF), collapse = " | ") else ""
      expect_false(grepl("\u00ab[^\u00bb]*\u00ab", txt), info = paste0(nm, "$", rnm))
      expect_false(grepl("NOT ASSESSED", txt, fixed = TRUE), info = paste0(nm, "$", rnm))
    }
    ntxt <- audit_native_notice_text(a)
    expect_false(grepl("\u00ab[^\u00bb]*\u00ab", ntxt), info = paste0(nm, "$native_notices"))
    expect_false(grepl("NOT ASSESSED", ntxt, fixed = TRUE), info = paste0(nm, "$native_notices"))
  }

  dq <- audit_get("dataqualityClass")$new(
    options = with_pseudo(audit_get("dataqualityOptions")$new(vars = c("x", "g"), showExplanations = TRUE)),
    data = data.frame(x = c(1:15, 100), g = factor(rep(c("A", "B"), 8)))
  )
  quiet({ dq$init(); dq$run() })
  dq_exp <- as.character(dq$results$explanations$content)
  expect_gt(nchar(dq_exp), 1000L)
  expect_false(grepl("\u00ab- ", dq_exp, fixed = TRUE))
})

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW] DONE: no word, phrase or second sentence
#   is translated on its own and filled into another sentence (names and labels may be)
test_that("dataquality and outlierdetection translate whole sentences, not words filled into them", {
  skip_if_not(audit_has("dataqualityClass") && audit_has("outlierdetectionClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  run <- function(fn, data, ...) {
    a <- audit_get(paste0(fn, "Class"))$new(
      options = audit_with_pseudo(audit_get(paste0(fn, "Options"))$new(...)), data = data)
    quiet({ a$init(); a$run() })
    a
  }
  html <- function(a) paste(vapply(
    Filter(function(i) inherits(i, "Html"), a$results$items),
    function(i) paste(as.character(i$content), collapse = ""), character(1)), collapse = "\n")

  dq <- html(run("dataquality", data.frame(x = c(1:15, 100), k = rep(3, 16)),
                 vars = c("x", "k"), showExplanations = TRUE, showRecommendations = TRUE))
  for (phrase in c("selected varying <em>numeric</em> variables only",
                   "judge the <em>proportion</em> (%Outliers column)",
                   "only variables with <em>no</em> variation"))
    expect_true(grepl(phrase, dq, fixed = TRUE), info = phrase)

  set.seed(1)
  od <- function(n) html(run("outlierdetection", data.frame(lab = c(stats::rnorm(n - 2, 5), 40, 41)),
                             vars = "lab", method_category = "univariate", univariate_methods = "zscore_robust"))
  full <- od(200)
  sub <- od(12000)
  expect_true(grepl("\u00ab<strong>What we found:</strong> In your dataset of 200 observations across 1 variable,",
                    full, fixed = TRUE))
  expect_true(grepl(paste("\u00ab<strong>What we found:</strong> In a random subsample of 5000 observations",
                          "drawn from the 12000-observation dataset across 1 variable,"), sub, fixed = TRUE))
  # the caveat is its own sentence: the one before it has closed
  expect_true(grepl(".\u00bb \u00ab<strong>Only 5000 of 12000 complete cases were analyzed.", sub, fixed = TRUE))
  expect_false(grepl("Outliers in unsampled rows", full, fixed = TRUE))
})

test_that("outlierdetection mahalanobis_robust and all-methods run without bigutilsr and match Maronna-Zamar OGK", {
  skip_if_not(audit_has("outlierdetectionClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(11)
  d <- data.frame(
    x1 = c(stats::rnorm(60), 12, -12),
    x2 = c(stats::rnorm(60), 12, -12),
    x3 = c(stats::rnorm(60), 12, -12)
  )
  # Ensure bigutilsr is not required or loaded by mahalanobis_robust or all-methods
  before_loaded <- "bigutilsr" %in% loadedNamespaces()
  a_ogk <- audit_get("outlierdetectionClass")$new(
    options = audit_get("outlierdetectionOptions")$new(
      vars = c("x1", "x2", "x3"),
      method_category = "multivariate",
      multivariate_methods = "mahalanobis_robust",
      show_outlier_table = TRUE
    ),
    data = d
  )
  quiet({ a_ogk$init(); a_ogk$run() })
  tbl <- a_ogk$results$outlier_table$asDF
  expect_true(all(c(61L, 62L) %in% as.integer(tbl$Row)))
  expect_match(audit_native_notice_text(a_ogk), "OGK", fixed = TRUE)

  a_all <- audit_get("outlierdetectionClass")$new(
    options = audit_get("outlierdetectionOptions")$new(
      vars = c("x1", "x2", "x3"),
      method_category = "all",
      show_outlier_table = TRUE,
      show_method_comparison = TRUE
    ),
    data = d
  )
  quiet({ a_all$init(); a_all$run() })
  mc <- a_all$results$method_comparison$asDF
  expect_true("Robust Mahalanobis distance (OGK)" %in% mc$method)
  expect_true(all(c(61L, 62L) %in% as.integer(a_all$results$outlier_table$asDF$Row)))
  if (!before_loaded) expect_false("bigutilsr" %in% loadedNamespaces())
})

# /check-module ClinicoPathDescriptives, 2026-12-18. A titled output that its analysis declines to
# fill must say why: a heading with nothing under it reads as a broken analysis. The outputs stay
# in place (hiding them on a failure is review guide rule 5) and carry the reason instead.
test_that("outputs left unfilled by a gated analysis say why, and a refused run writes nothing", {
  skip_if_not(audit_has("benfordClass") && audit_has("chisqposttestClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  notes <- function(table) unname(vapply(table$notes, function(n) n$note, ""))
  run <- function(name, data, ...) {
    a <- audit_get(paste0(name, "Class"))$new(options = audit_get(paste0(name, "Options"))$new(...), data = data)
    quiet(a$init())
    quiet(a$run())
    a$results
  }
  panels <- c("text", "text2", "reportSentence")

  # benford stops on zero and negative values, before it writes anything
  set.seed(3)
  positive <- stats::rlnorm(400, 5, 2)
  failed <- audit_get("benfordClass")$new(
    options = audit_get("benfordOptions")$new(var = "v", showReport = TRUE, showDetails = TRUE),
    data = data.frame(v = c(positive, 0, -1)))
  expect_error(failed$run(), "non-positive values")
  stopped <- failed$results
  for (item in panels) {
    expect_true(isTRUE(stopped[[item]]$visible), info = item)
    expect_identical(as.character(stopped[[item]]$content), "", info = item)
  }
  completed <- run("benford", data.frame(v = positive), var = "v", showReport = TRUE, showDetails = TRUE)
  for (item in panels) {
    expect_true(nzchar(as.character(completed[[item]]$content)), info = item)
    expect_false(grepl("Not computed", as.character(completed[[item]]$content), fixed = TRUE), info = item)
  }

  # chisqposttest runs no pairwise tests after a non-significant overall test
  flat <- data.frame(r = factor(rep(c("A", "B", "C"), each = 40)), c = factor(rep(c("X", "Y"), 60)))
  gated <- run("chisqposttest", flat, rows = "r", cols = "c", posthoc = "bonferroni")$posthocTable
  expect_equal(nrow(gated$asDF), 0L)
  expect_true(any(grepl("overall test is not significant", notes(gated), fixed = TRUE)))
  # a 2x2 table has no pairs to compare
  two <- data.frame(r = factor(rep(c("A", "B"), each = 60)), c = factor(rep(c("X", "Y", "X", "Y"), c(50, 10, 15, 45))))
  none <- run("chisqposttest", two, rows = "r", cols = "c", posthoc = "bonferroni")$posthocTable
  expect_equal(nrow(none$asDF), 0L)
  expect_true(any(grepl("could be made", notes(none), fixed = TRUE)))
  # a table that does have pairwise rows carries neither note
  steep <- data.frame(r = factor(rep(c("A", "B", "C"), each = 60)),
                      c = factor(rep(c("X", "Y", "X", "Y", "X", "Y"), c(50, 10, 30, 30, 10, 50))))
  filled <- run("chisqposttest", steep, rows = "r", cols = "c", posthoc = "bonferroni")$posthocTable
  expect_gt(nrow(filled$asDF), 0L)
  expect_false(any(grepl("No pairwise comparisons", notes(filled), fixed = TRUE)))
})

# Release gate, 2026-12-18 (review guide section 26). The janitor frequency tables of tableone and
# the finalfit table of crosstable were kableExtra HTML grids. A grid of computed values is a Table
# result: typed cells, the results theme, the user's number format, Copy as a grid.
test_that("frequency and finalfit grids are Table results with typed cells", {
  skip_if_not(audit_has("tableoneClass") && audit_has("crosstableClass"))
  skip_if_not_installed("janitor")
  skip_if_not_installed("finalfit")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  make <- function(name, data, ...)
    audit_get(paste0(name, "Class"))$new(options = audit_get(paste0(name, "Options"))$new(...), data = data)
  notes <- function(table) paste(vapply(table$notes, function(n) n$note, ""), collapse = " ")
  # jmvcore's protobuf aliases are filled in by the jamovi engine; bind them for this test
  has_pb <- requireNamespace("RProtoBuf", quietly = TRUE)
  if (has_pb) {
    if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore")))
      testthat::local_mocked_bindings(RProtoBuf_new = RProtoBuf::new, RProtoBuf_serialize = RProtoBuf::serialize,
                                      RProtoBuf_read = RProtoBuf::read, .package = "jmvcore")
    getFromNamespace("initProtoBuf", "jmvcore")()
  }

  # tableone, janitor style
  d <- data.frame(g = factor(c(rep("A", 10), rep("B", 8), NA, NA)), full = factor(rep(c("x", "y"), 10)),
                  age = 21:40)
  a <- make("tableone", d, vars = c("g", "full", "age"), sty = "t4")
  quiet({ a$init(); a$run() })
  freq <- a$results$frequencyTable
  expect_s3_class(freq, "Table")
  df <- freq$asDF
  expect_identical(df$variable, rep(c("g", "full"), c(4L, 3L)))
  expect_identical(df$level, c("A", "B", "Missing", "Total", "x", "y", "Total"))
  expect_equal(df$n, c(10, 8, 2, 20, 10, 10, 20))
  expect_equal(df$percent, c(10, 8, 2, 20, 10, 10, 20) / 20)
  expect_equal(df$validPercent, c(10 / 18, 8 / 18, NA, 1, 0.5, 0.5, 1))
  expect_identical(unname(vapply(freq$columns[c("n", "percent", "validPercent")], function(col) col$type, "")),
                   c("integer", "number", "number"))
  expect_identical(freq$getColumn("percent")$format, "pc")
  # the missing row has no valid percent: an empty cell, never a NaN on screen
  expect_identical(freq$getCell(rowNo = 3, col = "validPercent")$value, "")
  if (has_pb) expect_false(grepl("d: nan", as.character(freq$asProtoBuf()), fixed = TRUE))
  expect_match(notes(freq), "age (not categorical", fixed = TRUE)
  expect_match(notes(freq), "Valid Percent counts only the cases with a recorded value", fixed = TRUE)
  # a second run on the same object does not append the rows again
  quiet(a$run())
  expect_equal(freq$rowCount, 7)

  # crosstable, finalfit style
  set.seed(11)
  grp <- factor(rep(c("low", "mid", "high"), each = 30), levels = c("low", "mid", "high", "ghost"))
  cd <- data.frame(grp, sex = factor(sample(c("F", "M"), 90, TRUE)), age = round(stats::rnorm(90, 60, 9)))
  ct <- make("crosstable", cd, vars = c("sex", "age"), group = "grp", sty = "finalfit")
  quiet(ct$init())
  ff <- ct$results$finalfitTable
  expect_s3_class(ff, "Table")
  # the group columns follow from the data header, so they exist before the run (section 6)
  titles <- function() vapply(ff$columns, function(col) col$title, "")
  expect_identical(unname(titles()), c("Variable", "", "low", "mid", "high", "ghost", "Total", "p"))
  quiet(ct$run())
  expect_identical(unname(titles()), c("Variable", "", "low", "mid", "high", "ghost", "Total", "p"))
  shown <- vapply(ff$columns, function(col) isTRUE(col$visible), NA)
  expect_identical(unname(titles()[!shown]), "ghost")          # a level with no rows is not a column
  cells <- ff$asDF
  expect_identical(cells$label[1], "Total N (%)")
  expect_identical(cells$g1[1], "30 (33.3)")
  expect_identical(cells$total[1], "90")
  # p is a number, unrounded, on the first row of each variable only
  expect_type(cells$p, "double")
  expect_equal(cells$p[cells$label %in% "sex"], stats::chisq.test(table(cd$sex, droplevels(cd$grp)))$p.value)
  expect_equal(cells$p[cells$label %in% "age"], stats::anova(stats::lm(age ~ droplevels(grp), cd))[["Pr(>F)"]][1])
  expect_equal(sum(!is.na(cells$p)), 2L)
  if (has_pb) expect_false(grepl("d: nan", as.character(ff$asProtoBuf()), fixed = TRUE))
})

# Release gate, 2026-12-18 (review guide section 6). checkdata's Data Patterns table is a list of
# findings: a row exists only when the data produce it, so its rows cannot be laid down in .init().
# The gate counted its sequential addRow() calls as a fixed row set until its detector learned to
# skip rows added inside a condition. This is the property that makes that reading correct.
test_that("checkdata pattern rows follow the data, not the options", {
  skip_if_not(audit_has("checkdataClass"))
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  rows <- function(values) {
    a <- audit_get("checkdataClass")$new(options = audit_get("checkdataOptions")$new(var = "v", showPatterns = TRUE),
                                         data = data.frame(v = values))
    quiet({ a$init(); a$run() })
    a$results$patterns$asDF$pattern
  }
  set.seed(5)
  clean <- rows(stats::rnorm(200, 50, 10))
  holed <- rows(c(rep(7, 150), rep(NA, 50)))
  expect_gt(length(clean), 0L)
  expect_gt(length(holed), 0L)
  expect_false(setequal(clean, holed))
  expect_true(any(grepl("^Missing Data", holed)))
})

# Module audit 2026-12-19 [MEDIUM]. The shared notice sanitizer stripped a "tag" from any "<" followed
# by a letter up to the next ">" anywhere in the sentence, so "<pT2 (n = 4), >pT3" lost the words in
# between and R's "<NA>" vanished. Only real markup is stripped; every other "<" is spaced out.
test_that("notice text keeps the words between '<name' and a later '>'", {
  skip_if_not(audit_has(".noticeText"))
  nt <- audit_get(".noticeText")
  expect_identical(nt("Levels found: <pT2 (n = 4), >pT3 (n = 6)."), "Levels found: < pT2 (n = 4), >pT3 (n = 6).")
  expect_identical(nt("Variable '<LOD group' has 12 missing values (>20% of rows)."),
                   "Variable '< LOD group' has 12 missing values (>20% of rows).")
  expect_identical(nt("Level <NA> has 3 cases; <a vs >b"), "Level < NA> has 3 cases; < a vs >b")
  expect_identical(nt("<div style='color:red'><b>Note:</b> n <5<br/>done</div>"), "Note: n <5 done")
  expect_identical(nt("<img src=\"x\" onerror='alert(1)'> & <script>x</script> check"), "& x check")
})

# Module audit 2026-12-19 [MEDIUM]. The native-notice conversion removed reportcat's "Data Warnings"
# panel and six summary sentences still sent the reader to it. A sentence may name a panel only while
# that panel exists.
test_that("reportcat summary sends the reader to no panel that was removed", {
  skip_if_not(audit_has("reportcatClass"))
  d <- data.frame(g = factor(rep(c("a", "b"), 10)), h = factor(c(rep(c("x", "y"), 8), rep(NA, 4))),
                  e = factor(rep(NA_character_, 20)), e2 = factor(rep(NA_character_, 20)))
  for (v in list(c("g", "e"), c("g", "e", "e2"), c("h", "e"), c("h", "e", "e2"), c("g", "h", "e"), c("g", "h", "e", "e2"))) {
    a <- audit_get("reportcatClass")$new(options = audit_get("reportcatOptions")$new(vars = v, showSummaries = TRUE, showInterpretation = TRUE,
      showReportSentences = TRUE, showAssumptions = TRUE, showAbout = TRUE, styledTable = TRUE), data = d)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    txt <- paste(unlist(lapply(a$results$items, function(it) if (inherits(it, "Html")) it$content)), collapse = " ")
    expect_match(txt, "100.0% missing", fixed = TRUE)
    expect_false(grepl("Data Warnings", txt, fixed = TRUE))
  }
})

# Module audit 2026-12-19 [HIGH]. The two-decade precondition read the raw minimum and maximum, so one
# stray value turned "Not assessable" into "Departure detected" for a variable confined to half a
# decade (60 of 60 simulated samples). The span is taken over the values within three interquartile
# ranges of the quartiles on the log10 scale; when more than 5% fall outside they are a second
# population, not strays, and the raw range stands.
test_that("benford: a few stray values do not make a narrow variable assessable", {
  skip_if_not(audit_has("benfordClass"))
  skip_if_not_installed("benford.analysis")
  run <- function(x, digits = 1) {
    a <- audit_get("benfordClass")$new(options = audit_get("benfordOptions")$new(var = "v", digits = digits, showReport = TRUE),
                                       data = data.frame(v = x))
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a$results
  }
  finding <- function(r) as.character(r$summary$asDF$value[6])
  set.seed(1); bulk <- round(stats::rnorm(399, 250, 60)); bulk <- bulk[bulk > 0]
  r0 <- run(bulk)
  expect_identical(finding(r0), "Not assessable")
  expect_false(grepl("isolated value", audit_native_notice_text(r0), fixed = TRUE))
  for (strays in list(2, c(2, 25000), c(0.5, 2, 2, 3, 25000, 30000))) for (dg in 1:2) {
    r <- run(c(bulk, strays), dg)
    info <- paste(length(strays), "strays, digits", dg)
    expect_identical(finding(r), "Not assessable", info = info)
    nt <- audit_native_notice_text(r)
    expect_match(nt, "less than two orders of magnitude", fixed = TRUE, info = info)
    expect_match(nt, "isolated value", fixed = TRUE, info = info)
    expect_match(paste(r$reportSentence$content, collapse = " "), "isolated value", fixed = TRUE, info = info)
  }
  # No isolated values: the span is the raw range, with or without one far stray.
  set.seed(2); wide <- 10^stats::runif(400, 0, 3)
  expect_false(identical(finding(run(wide)), "Not assessable"))
  expect_false(identical(finding(run(c(wide, 1e9))), "Not assessable"))
  # 40 of 439 values outside the fences are a second population: the raw range stands.
  expect_false(identical(finding(run(c(bulk, rep(c(2, 25000), 20)))), "Not assessable"))
  # 1 to 99 is 1.9956 decades: the text must not print the threshold it fails.
  r <- run(rep(1:99, 5))
  expect_identical(finding(r), "Not assessable")
  expect_false(grepl("2.00 orders", audit_native_notice_text(r), fixed = TRUE))
})

# independent audit 2026-12-19 [MEDIUM]: in a 2x2 table the four adjusted residuals are one test
# (each equals the square root of the Pearson statistic), so the cell flags follow the overall
# test. Corrected for four cells they read "As expected" beside a significant chi-square.
test_that("chisqposttest: 2x2 residual flags agree with the overall test", {
  skip_if_not(audit_has("chisqposttestClass"))
  run <- function(data, ...) {
    a <- audit_get("chisqposttestClass")$new(
      options = audit_get("chisqposttestOptions")$new(rows = "r", cols = "c", showResiduals = TRUE,
                                                      plot = TRUE, ...),
      data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a
  }
  marks <- function(a) lapply(1:2, function(j) vapply(1:2, function(i) "*" %in%
    a$results$residualCells$getCell(rowNo = i, col = paste0(j, "[residual]"))$symbols, TRUE))
  two <- data.frame(r = factor(rep(c("A", "B"), c(48, 52))),
                    c = factor(c(rep(c("p", "q"), c(30, 18)), rep(c("p", "q"), c(20, 32)))))
  expect_equal(stats::chisq.test(table(two$r, two$c), correct = FALSE)$p.value, 0.0163, tolerance = 5e-3)

  a <- run(two)
  expect_true(all(unlist(marks(a))))
  expect_match(a$results$residualCells$notes$flagged$note, "4 of 4 cells", fixed = TRUE)
  expect_match(a$results$residualCells$notes$flagged$note, "make one test", fixed = TRUE)
  expect_equal(a$results$plot$state$critical, stats::qnorm(0.975), tolerance = 1e-10)
  guidance <- a$results$residualsGuidance$content
  expect_match(guidance, "one test", fixed = TRUE)
  expect_false(grepl("number of cells tested", guidance, fixed = TRUE))

  # p = 0.016 is not significant at 0.01, and the cells say the same
  strict <- run(two, sig = 0.01)
  expect_false(any(unlist(marks(strict))))
  expect_match(strict$results$residualCells$notes$flagged$note, "None of the 4 cells", fixed = TRUE)
  expect_equal(strict$results$plot$state$critical, stats::qnorm(0.995), tolerance = 1e-10)

  # a larger table keeps the correction for its cells
  three <- data.frame(r = factor(rep(c("A", "B"), each = 60)),
                      c = factor(c(rep(c("p", "q", "s"), c(30, 20, 10)), rep(c("p", "q", "s"), c(10, 20, 30)))))
  wide <- run(three)
  expect_equal(wide$results$plot$state$critical, stats::qnorm(1 - 0.05 / (2 * 6)), tolerance = 1e-10)
  expect_match(wide$results$residualsGuidance$content, "number of cells tested", fixed = TRUE)
})

test_that("descriptive wrappers show guidance or identify a missing column before analysis", {
  d <- data.frame(A = factor(c("Yes", "No", "Yes")), x = 1:3)
  for (n in audit_analyses) {
    fn <- audit_get(n)
    # Level options without defaults in the R interface are unset in a fresh analysis.
    required <- vapply(formals(fn), function(x) identical(x, quote(expr = )), logical(1))
    args <- c(list(data = d), rep(list(NULL), sum(required) - 1L))
    names(args) <- c("data", setdiff(names(required)[required], "data"))
    key <- switch(n, agepyramid = "age", benford = , categorize = , checkdata = "var",
                  chisqposttest = "rows", venn = "var1", "vars")
    panel <- if (n %in% c("agepyramid", "benford", "venn")) "welcome" else "todo"
    result <- tryCatch(do.call(fn, args), error = identity)
    expect_true(inherits(result, paste0(n, "Results")), info = n)
    if (!inherits(result, "error")) {
      expect_true(isTRUE(result[[panel]]$visible) && nzchar(result[[panel]]$content), info = n)
    }

    args[[key]] <- "Unknown column"
    expect_error(do.call(fn, args), "Unknown column", fixed = TRUE, info = n)
    if (key == "vars") {
      args[[key]] <- c("x", "Unknown column")
    } else if (n == "agepyramid") {
      args$gender <- "A"
    } else if (n == "chisqposttest") {
      args$cols <- "A"
    } else if (n == "venn") {
      args$var2 <- "A"
    } else {
      next
    }
    expect_error(do.call(fn, args), "Unknown column", fixed = TRUE, info = n)
  }
})

test_that("crosstable repairs the gtsummary table style without rewriting cell text", {
  label <- "NAborder-bottom: 0;"
  data <- data.frame(
    group = factor(rep(c("A", "B"), each = 30)),
    feature = factor(rep(c(label, "other", "third"), 20)),
    weight = seq_len(60)
  )
  for (adjustment in c("none", "BH")) {
    result <- audit_get("crosstable")(
      data = data, vars = c("feature", "weight"), group = "group",
      sty = "gtsummary", p_adjust = adjustment, styledTable = TRUE
    )
    html <- as.character(result$tablestyle3$content)
    expect_match(html, "<table", fixed = TRUE)
    expect_false(grepl('style="NAborder-bottom:', html, fixed = TRUE))
    expect_match(html, label, fixed = TRUE)
    expect_identical(grepl("q-value", html, fixed = TRUE), adjustment == "BH")
  }
})

test_that("venn shows requested static help even while waiting for true levels", {
  d <- data.frame(A = factor(c("Yes", "No", "Yes")), B = factor(c("No", "Yes", "Yes")))
  run <- function(level = "Yes", second = "B", previous = NULL, ...) {
    opts <- audit_get("vennOptions")$new(
      var1 = "A", var1true = "Yes", var2 = second, var2true = level, ...
    )
    a <- audit_get("vennClass")$new(options = opts, data = d)
    a$init()
    if (!is.null(previous))
      a$results$fromProtoBuf(previous, oChanges = "var2true", vChanges = character())
    if (identical(level, "Unknown")) {
      expect_error(a$run(), "Selected 'true' level 'Unknown' not found")
      expect_null(a$results$plotGgvenn$state)
      expect_true(all(is.na(a$results$summary$asDF$trueCount)))
    } else {
      suppressWarnings(suppressMessages(a$run()))
    }
    a$results
  }
  panels <- c("aboutAnalysis", "assumptions", "glossary")
  help <- function(r) lapply(panels, function(nm) r[[nm]]$content)
  valid <- run(explanatory = TRUE, showGlossary = TRUE)
  expect_true(all(vapply(help(valid), function(x) nzchar(trimws(gsub("<[^>]+>", "", x))),
                         logical(1))))
  pending <- run(NULL, explanatory = TRUE, showGlossary = TRUE)
  expect_identical(help(pending), help(valid))
  expect_true(all(is.na(pending$summary$asDF$trueCount)))
  expect_null(pending$plotGgvenn$state)
  # a refused run writes nothing; in jamovi the help of the previous run stays, greyed
  expect_false(any(nzchar(unlist(help(run("Unknown", explanatory = TRUE, showGlossary = TRUE))))))
  individual <- run(NULL, second = NULL, aboutAnalysis = TRUE, assumptions = TRUE,
                    showGlossary = TRUE)
  expect_identical(help(individual), help(valid))
  off <- run(NULL)
  expect_false(any(vapply(panels, function(nm) isTRUE(off[[nm]]$visible), logical(1))))

  if (requireNamespace("RProtoBuf", quietly = TRUE)) {
    if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore"))) {
      testthat::local_mocked_bindings(
        RProtoBuf_new = RProtoBuf::new, RProtoBuf_serialize = RProtoBuf::serialize,
        RProtoBuf_read = RProtoBuf::read, .package = "jmvcore"
      )
    }
    getFromNamespace("initProtoBuf", "jmvcore")()
    save_results <- function(r) r$asProtoBuf(
      status = RProtoBuf::P("jamovi.coms.AnalysisStatus")$ANALYSIS_COMPLETE,
      includeState = TRUE
    )
    restored <- run(NULL, previous = save_results(valid), explanatory = TRUE, showGlossary = TRUE)
    expect_identical(help(restored), help(pending))
    expect_true(all(is.na(restored$summary$asDF$trueCount)))
    again <- run(previous = save_results(restored), explanatory = TRUE, showGlossary = TRUE)
    expect_identical(help(again), help(valid))
    expect_equal(again$summary$asDF$trueCount, valid$summary$asDF$trueCount)
  }
})

test_that("Turkish summaries and ggvenn warnings retain the counts and statistical labels", {
  # pkgload resolves inst/ in the source tree, but jmvcore looks for an installed package.
  catalog <- system.file("i18n/tr.json", package = audit_pkg)
  if (nzchar(catalog) && audit_source_available &&
      identical(normalizePath(getNamespaceInfo(audit_ns, "path")), audit_root)) {
    tr <- getFromNamespace("Translator", "jmvcore")$new(jsonlite::read_json(catalog))
  } else if (nzchar(catalog)) {
    tr <- getFromNamespace("createTranslator", "jmvcore")(audit_pkg, "tr")
  } else {
    if (identical(audit_pkg, "ClinicoPath"))
      skip_if_not(audit_source_available, "umbrella source catalog unavailable")
    po <- readLines(file.path(audit_root, "jamovi/i18n/tr.po"), encoding = "UTF-8")
    start <- grepl('^msg(id|str|id_plural|str\\[[0-9]+\\]|ctxt) "', po)
    group <- cumsum(start)
    keep <- group > 0 & (start | startsWith(po, '"'))
    field <- tapply(sub('^[^"]*"(.*)"\\s*$', "\\1", po[keep]), group[keep], paste, collapse = "")
    id <- which(startsWith(po[start], "msgid "))
    id <- id[startsWith(po[start][id + 1L], "msgstr ") & nzchar(field[id + 1L])]
    messages <- setNames(as.list(as.vector(field[id + 1L])), field[id])
    tr <- getFromNamespace("Translator", "jmvcore")$new(list(locale_data = list(messages = messages)))
  }
  run <- function(name, data, ...) {
    opts <- audit_get(paste0(name, "Options"))$new(...)
    opts$.__enclos_env__$private$.translator <- tr
    a <- audit_get(paste0(name, "Class"))$new(options = opts, data = data)
    a$init()
    a$run()
    a
  }

  # Distinct total and significant counts expose swapped positional arguments.
  d <- data.frame(g = factor(rep(c("A", "B"), each = 20)), y = rep(1:20, 2))
  for (positive in c(TRUE, FALSE)) {
    d$x <- if (positive) 1:40 else rep(20:1, 2)
    a <- run("crosstable", d, vars = c("x", "y"), group = "g", sty = "gtsummary",
             showSummary = TRUE, p_adjust = "bonferroni")
    expect_true(a$results$summary$visible)
    text <- a$results$summary$content
    expect_match(text, "2 değişken için Bonferroni", fixed = TRUE)
    expect_match(text, "düzeltilmiş p-değeri &lt; 0.05", fixed = TRUE)
    expect_match(text, if (positive) "1 değişkende" else "hiçbir değişkende", fixed = TRUE)
    if (positive) expect_match(text, "x (p &lt; 0.001", fixed = TRUE)
  }

  d <- data.frame(g = factor(rep(c("a", "b"), 10)),
                  h = factor(c(rep(c("x", "y"), 8), rep(NA, 4))),
                  e = factor(rep(NA_character_, 20)), f = factor(rep(NA_character_, 20)))
  for (drop in list("e", c("e", "f"))) {
    for (keep in list("g", "h", c("g", "h"))) {
      a <- run("reportcat", d, vars = c(keep, drop), showInterpretation = TRUE)
      expect_true(a$results$clinicalSummary$visible)
      text <- a$results$clinicalSummary$content
      overview <- sprintf("Seçilen %d değişken (%s)", length(drop), paste(drop, collapse = ", "))
      expect_match(text, overview, fixed = TRUE)
      expect_match(text, paste(length(drop), "değişken, eksik değer oranı %100"), fixed = TRUE)
      expect_match(text, "Wilson veya kesin güven aralıklarını", fixed = TRUE)
      if (length(keep) == 2L) {
        expect_match(text, "0.0% ile 20.0% arasında", fixed = TRUE)
        expect_match(text, "ortalama 10.0%", fixed = TRUE)
        expect_match(text, "En yüksek oran h", fixed = TRUE)
      } else {
        expected <- if (keep == "g") "eksik değer yok" else "Eksik değer oranı 20.0%"
        expect_match(text, expected, fixed = TRUE)
      }
    }
  }

  d <- expand.grid(A = 0:1, B = 0:1, C = 0:1, D = 0:1, E = 0:1)
  a <- run("venn", data.frame(lapply(d, factor)), var1 = "A", var2 = "B", var3 = "C",
           var4 = "D", var5 = "E", var1true = "1", var2true = "1", var3true = "1",
           var4true = "1", var5true = "1", show_ggvenn = TRUE)
  expect_true(a$results$plotGgvenn$visible)
  previous <- ggplot2::last_plot()
  tmp_png <- tempfile(fileext = ".png")
  grDevices::png(tmp_png)
  tryCatch({
    ggplot2::set_last_plot(NULL)
    expect_true(a$.createImage(".plotGgvenn", a$results$plotGgvenn))
    label <- ggplot2::ggplot_build(ggplot2::last_plot())$data[[1]]$label
    expect_match(label, "5 değişken seçtiniz.", fixed = TRUE)
    bullets <- grep("^• ", strsplit(label, "\n")[[1]], value = TRUE)
    expect_length(bullets, 4L)
    expect_match(bullets[1], "gelişmiş Venn diyagramını", fixed = TRUE)
    expect_match(bullets[2], "5 veya daha fazla", fixed = TRUE)
    expect_match(bullets[3], "Karmaşık kesişimler", fixed = TRUE)
    expect_match(bullets[4], "4 veya daha az", fixed = TRUE)
  }, finally = {
    grDevices::dev.off()
    unlink(tmp_png)
    ggplot2::set_last_plot(previous)
  })
})

test_that("outlierdetection clears restored setup text when variables are selected", {
  d <- data.frame(x = 1:40, y = sin(1:40))
  a <- audit_get("outlierdetectionClass")$new(
    options = audit_get("outlierdetectionOptions")$new(vars = c("x", "y")), data = d
  )
  a$init()
  a$results$todo$setContent("Previous setup instructions")
  a$results$todo$setVisible(TRUE)
  a$run()
  expect_false(a$results$todo$visible)
  expect_identical(trimws(a$results$todo$content), "")
})

test_that("reportcat separates the row count from weighted counts and percentages", {
  old <- options(sass.cache = FALSE)
  on.exit(options(old), add = TRUE)
  run <- function(w) {
    d <- data.frame(group = factor(c("A", "B", NA)))
    attr(d, "jmv-weights") <- w
    audit_get("reportcat")(data = d, vars = "group", showSummaries = TRUE, showReportSentences = TRUE,
                           styledTable = TRUE)
  }
  int <- run(c(15, 9, 8))
  expect_match(int$text$content, "3 rows (weighted total 32)", fixed = TRUE)
  expect_match(int$reportSentences$content, "largest share of valid weight (15 of 24, 62.5%)", fixed = TRUE)
  expect_match(int$reportSentences$content, "8 of 32 total weight (25.0%)", fixed = TRUE)
  expect_match(int$text1$content, "percentage of total weight", fixed = TRUE)
  small <- run(c(0.001, 0.002, 0.001))
  expect_match(small$text$content, "weighted total 0.004", fixed = TRUE)
  expect_match(small$reportSentences$content, "largest share of valid weight (0.002 of 0.003, 66.7%)", fixed = TRUE)
  expect_match(small$reportSentences$content, "0.001 of 0.004 total weight (25.0%)", fixed = TRUE)
  expect_match(small$reportSentences$content, "66.7%", fixed = TRUE)
})

test_that("tableone distinguishes a recorded blank from missing and literal labels", {
  d <- data.frame(g = factor(c("", "Recorded blank", "NA", NA, "Total", "")))
  t <- audit_get("tableone")(data = d, vars = "g", sty = "t4")$frequencyTable$asDF
  expect_true(all(!is.na(t$level) & nzchar(t$level)))
  expect_identical(anyDuplicated(t$level), 0L)
  expect_equal(t$n[t$level == "Recorded blank"], 1)
  expect_equal(t$n[t$level == "Recorded blank (1)"], 2)
  expect_equal(t$validPercent[t$level == "Recorded blank (1)"], 2 / 5)
  expect_equal(t$n[t$level == "Missing"], 1)
  expect_equal(t$n[t$level == "NA"], 1)
})

test_that("summarydata counts only completed Shapiro-Wilk tests for its notice", {
  old <- options(sass.cache = FALSE)
  on.exit(options(old), add = TRUE)
  run <- function(d) {
    r <- audit_get("summarydata")(data = d, vars = names(d), distr = TRUE)
    grepl("Multiple distribution diagnostics", audit_native_notice_text(r), fixed = TRUE)
  }
  expect_false(run(data.frame(a = c(1, NA, NA), b = c(1, 2, NA))))
  expect_false(run(data.frame(a = 1:10, b = rep(1, 10))))
  expect_true(run(data.frame(a = 1:10, b = 2:11, k = rep(1, 10))))
})

test_that("chisqposttest qualifies sparse Pearson text without changing the test", {
  m <- matrix(c(0, 3, 3, 1), 2, dimnames = list(row = c("A", "B"), col = c("x", "y")))
  run <- function(method) {
    audit_get("chisqposttest")(
      data = as.data.frame(as.table(m)), rows = "row", cols = "col", counts = "Freq",
      showClinicalSummary = TRUE, copyReadySentences = TRUE, testSelection = method
    )
  }
  pearson <- run("auto")
  expect_equal(pearson$chisqTable$asDF$p, suppressWarnings(stats::chisq.test(m, correct = FALSE))$p.value)
  for (panel in c("clinicalSummary", "reportSentences")) {
    expect_match(pearson$items[[panel]]$content, "approximation is unreliable", fixed = TRUE)
    expect_false(grepl("was rejected", pearson$items[[panel]]$content, fixed = TRUE))
  }
  exact <- run("fisher")
  expect_equal(exact$chisqTable$asDF$p, stats::fisher.test(m)$p.value)
  expect_false(grepl("approximation is unreliable", exact$reportSentences$content, fixed = TRUE))
})

test_that("crosstable flags unreliable sparse comparisons only for affected styles", {
  d <- data.frame(g = factor(rep(c("A", "B"), each = 20)),
                  w = factor(c(rep("yes", 4), rep("no", 36))))
  run <- function(style, test = "chisq") {
    audit_get("crosstable")(data = d, vars = "w", group = "g", sty = style,
                            pcat = test, showSummary = TRUE)$summary$content
  }
  sparse <- run("arsenal")
  expect_match(sparse, "approximation is unreliable", fixed = TRUE)
  expect_match(sparse, "w (p = 0.035)", fixed = TRUE)
  expect_false(grepl("variables differed", sparse, fixed = TRUE))
  expect_false(grepl("approximation is unreliable", run("arsenal", "fisher"), fixed = TRUE))
  expect_false(grepl("approximation is unreliable", run("gtsummary"), fixed = TRUE))
})

test_that("crosstable serializes undefined differences as blank numeric cells", {
  d <- data.frame(g = factor(rep(c("A", "B"), each = 20)), x = 1:40, k = 1)
  d$separated <- d$g
  r <- audit_get("crosstable")(data = d, vars = c("x", "k", "separated"),
                               group = "g", sty = "finalfit", showSMD = TRUE)
  tab <- r$smdTable
  expect_equal(tab$asDF$smd[1], -20 / stats::sd(1:20))
  for (i in 2:3) {
    for (col in c("smd", "absSMD"))
      expect_identical(tab$getCell(rowNo = i, col = col)$value, "")
    expect_identical(tab$getCell(rowNo = i, col = "balance")$value, "-")
  }
  if (requireNamespace("RProtoBuf", quietly = TRUE)) {
    if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore")))
      testthat::local_mocked_bindings(
        RProtoBuf_new = RProtoBuf::new, RProtoBuf_serialize = RProtoBuf::serialize,
        RProtoBuf_read = RProtoBuf::read, .package = "jmvcore"
      )
    getFromNamespace("initProtoBuf", "jmvcore")()
    expect_false(grepl("d: nan", as.character(tab$asProtoBuf()), fixed = TRUE))
  }
})

test_that("creatinine plausibility and grade are invariant to explicit SI units", {
  check <- function(x, unit) {
    nm <- paste0("Creatinine (", unit, "/L)")
    do.call(audit_get("checkdata"), list(data = setNames(data.frame(x), nm), var = nm, showPatterns = TRUE))
  }
  x <- c(seq(68, 120, length.out = 40), rep(NA_real_, 4))
  for (unit in c("umol", "\u00b5mol", "\u03bcmol", "mmol")) {
    r <- check(if (unit == "mmol") x / 1000 else x, unit)
    expect_match(r$qualityText$content, "Grade A", fixed = TRUE)
    expect_match(r$qualityText$content, "0 plausibility checks failed: creatinine rule", fixed = TRUE)
  }
  for (v in c(0.02652, 0.029, 0.03, 0.884)) {
    r <- check(c(v, rep(0.08, 50)), "mmol")
    expect_match(r$qualityText$content, "0 plausibility checks failed: creatinine rule", fixed = TRUE)
  }
  for (v in c(0.02651, 0.88401, 1, 1.001)) {
    r <- check(c(v, rep(0.08, 50)), "mmol")
    expect_match(r$qualityText$content, "1 plausibility check failed: creatinine rule", fixed = TRUE)
    expect_true(any(grepl("mmol/L", r$patterns$asDF$description, fixed = TRUE)))
  }
})

test_that("Data Quality carries Little's result into the summary and advice independently of rates", {
  run <- function(d, enabled = TRUE, threshold = 10) {
    audit_get("dataquality")(data = d, vars = names(d), check_missing = enabled,
      check_duplicates = TRUE, row_level_duplicates = TRUE, missing_threshold_visual = threshold)
  }
  # A known two-pattern result. Only the rows with the highest x lack y.
  x <- stats::qnorm((seq_len(200) - 0.5) / 200)
  y <- x[(seq_len(200) * 31) %% 200 + 1]
  d <- data.frame(x, y)
  d$y[191:200] <- NA_real_
  for (threshold in c(10, 4)) {
    r <- run(d, threshold = threshold)
    expect_match(r$text$content, "chi-square = 44.65, df = 1", fixed = TRUE)
    for (panel in list(r$summary, r$recommendations)) {
      expect_match(panel$content, "evidence against the MCAR assumption", fixed = TRUE)
      expect_false(grepl("No quality flags|No issues were flagged|No Critical Issues", panel$content))
    }
  }
  neutral <- data.frame(x, y)
  neutral$y[96:105] <- NA_real_
  ok <- run(neutral)
  unavailable <- run(d["y"])
  disabled <- run(d, FALSE)
  for (item in c("summary", "recommendations")) {
    expect_match(ok[[item]]$content, "does not reject the MCAR assumption", fixed = TRUE)
    expect_match(unavailable[[item]]$content, "MCAR test was not run", fixed = TRUE)
    expect_match(disabled[[item]]$content, "Missing value analysis (including Little's MCAR test)", fixed = TRUE)
  }
})

test_that("Tukey flags and their drivers survive offsets without classifying fence ties", {
  # Type-7 Q1 = 1 and Q3 = 3 before scaling. The last value is the only candidate.
  for (case in list(c(1e-3, 7), c(1e-6, 12), c(1e-14, 7))) {
    for (offset in if (case[1] == 1e-14) 0 else c(0, 1.7e9)) {
      d <- data.frame(x = offset + case[1] * c(rep(0:3, 25), case[2]))
      q <- stats::quantile(d$x, c(0.25, 0.75))
      expect_gt(d$x[101], unname(q[2] + 1.7 * diff(q)))
      dq <- audit_get("dataquality")(data = d, vars = "x")
      expect_equal(dq$qualitySummary$asDF$outliers, 1)
      od <- audit_get("outlierdetection")(data = d, vars = "x", method_category = "univariate",
                                          univariate_methods = "iqr", show_visualization = TRUE)
      expect_equal(which(od$plot$state$score == 1), 101L)
      expect_equal(as.integer(od$outlier_table$asDF$Row), 101L)
      expect_true(any(grepl("^x \\(", od$outlier_table$asDF$Driven.by)))
    }
  }
  for (extra in c(0, 2^-17)) {
    d <- data.frame(x = 1.7e9 + c(rep(0:3, 25), 6 + extra))
    dq <- audit_get("dataquality")(data = d, vars = "x")
    od <- audit_get("outlierdetection")(data = d, vars = "x", method_category = "univariate",
                                        univariate_methods = "iqr", iqr_multiplier = 1.5,
                                        show_visualization = TRUE)
    expect_equal(dq$qualitySummary$asDF$outliers, as.integer(extra > 0))
    expect_equal(sum(od$plot$state$score), as.integer(extra > 0))
  }
})

test_that("Venn preserves every pattern for columns named like paste arguments", {
  for (nm in c("collapse", "sep", "recycle0")) {
    d <- data.frame(A = factor(c("Y", "N", "N", "Y")), B = factor(c("Y", "Y", "N", "N")))
    names(d)[1] <- nm
    opts <- audit_get("vennOptions")$new(
      var1 = nm, var1true = "Y", var2 = "B", var2true = "Y",
      show_ggvenn = TRUE, show_complexUpset = TRUE, showMembershipTable = TRUE)
    output <- opts$option("membershipGroups")
    output$value <- list(value = TRUE)
    a <- audit_get("vennClass")$new(options = opts, data = d)
    a$init()
    a$run()
    r <- a$results
    expect_equal(r$summary$asDF$totalCount, c(4, 4))
    for (state in list(r$plotGgvenn$state, r$plotComplexUpset$state)) {
      expect_equal(state$counts, rep(1L, 4L))
      expect_equal(as.integer(state$patterns[[1]]), c(1, 0, 0, 1))
      expect_equal(as.integer(state$patterns[[2]]), c(1, 1, 0, 0))
    }
    groups <- c(paste(nm, "& B"), "B", "None", nm)
    expect_equal(r$membershipTable$asDF$Group, groups)
    saved <- r$membershipGroups$.__enclos_env__$private$.values[[1]]
    expect_equal(as.character(saved), groups)
  }
})

test_that("Venn flags crowded percentage labels using the effective intersection filter", {
  d <- expand.grid(rep(list(c("N", "Y")), 7L), KEEP.OUT.ATTRS = FALSE)
  names(d) <- LETTERS[1:7]
  d <- rbind(d, d[1, ])
  crowded <- function(minimum, labels = TRUE) {
    opts <- audit_get("vennOptions")$new(
      var1 = "A", var1true = "Y", var2 = "B", var2true = "Y",
      var3 = "C", var3true = "Y", var4 = "D", var4true = "Y",
      var5 = "E", var5true = "Y", var6 = "F", var6true = "Y",
      var7 = "G", var7true = "Y", show_ggvenn = FALSE,
      show_complexUpset = TRUE, showAnnotations = labels, minSize = minimum)
    a <- audit_get("vennClass")$new(options = opts, data = d)
    a$init()
    a$run()
    state <- a$results$plotComplexUpset$state
    expect_equal(sum(state$counts), 129)
    if (minimum == 0 && labels) {
      private <- a$.__enclos_env__$private
      plot <- private$.plotComplexUpsetHelper(
        private$.membershipRows(state), state$labels, state$counts
      )
      percentages <- function(g) {
        if (inherits(g, "text")) {
          keep <- grepl("%", g$label, fixed = TRUE)
          if (!any(keep)) return(NULL)
          expect_true(all(g$rot == 90))
          return(as.character(g$label[keep]))
        }
        unlist(lapply(c(g$grobs, g$children), percentages), use.names = FALSE)
      }
      drawn <- suppressWarnings(grid::grid.grabExpr(print(plot)))
      expect_equal(sort(percentages(drawn)), c(rep("1 (0.8%)", 127), "2 (1.6%)"))
    }
    grepl("128 bars", audit_native_notice_text(a), fixed = TRUE)
  }
  expect_true(crowded(0))
  expect_false(crowded(2))
  expect_true(crowded(3))  # unsatisfiable filter falls back to the full diagram
  expect_false(crowded(0, FALSE))
})

test_that("categorize generated code round-trips precise manual breaks and boundary ties", {
  d <- data.frame(x = c(.1, .2, .3, .1 + .2, .4, .5))
  for (right in c(TRUE, FALSE)) {
    opts <- audit_get("categorizeOptions")$new(
      var = "x", method = "manual", breaks = "0,0.30000000000000004,1",
      rightclosed = right, ordered = TRUE, newvarname = "Band", showcode = TRUE)
    output <- opts$option("addtodata")
    output$value <- list(value = TRUE)
    a <- audit_get("categorizeClass")$new(options = opts, data = d)
    a$init()
    a$run()
    r <- a$results
    txt <- gsub("<[^>]*>", "", as.character(r$rcode$content))
    entities <- c("&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&#39;" = "'", "&amp;" = "&")
    for (e in names(entities)) txt <- gsub(e, entities[[e]], txt, fixed = TRUE)
    env <- new.env(parent = baseenv())
    env$data <- d
    eval(parse(text = txt), envir = env)
    saved <- r$addtodata$.__enclos_env__$private$.values[[1]]
    expect_equal(as.integer(saved), if (right) c(1, 1, 1, 1, 2, 2) else c(1, 1, 1, 2, 2, 2))
    expect_identical(env$breaks, c(0, .1 + .2, 1))
    expect_identical(env$data$Band, unname(saved))
  }
})

test_that("age pyramid keeps small positive weights visible across all reports", {
  d <- data.frame(age = c(1, 4, 5, 9, 10, 14), group = factor(c("F", "F", "M", "F", "M", "M")))
  attr(d, "jmv-weights") <- c(.2, .6, 1.5, .7, .3, 2.2) * 1e-7
  opts <- audit_get("agepyramidOptions")$new(
    age = "age", gender = "group", male = "M", female = "F",
    age_interval = "left", pct_base = "total", showSummary = TRUE)
  a <- audit_get("agepyramidClass")$new(options = opts, data = d)
  a$init()
  a$run()
  r <- a$results
  info <- r$dataInfo$asDF
  total <- info$details[info$metric == "Total weight"]
  expect_equal(as.numeric(total), 5.5e-7, tolerance = 1e-14)
  expected <- base::format(5.5e-7, scientific = TRUE)
  expect_match(audit_native_notice_text(a), expected, fixed = TRUE)
  expect_match(r$pyramidTable$notes$pct$note, expected, fixed = TRUE)
  for (v in c(5.5e-7, 1.5e-7, 4e-7, 2.5e-7))
    expect_match(r$summary$content, base::format(v, scientific = TRUE), fixed = TRUE)
})

test_that("variable tree distinguishes literal NA from missing values in tables and nodes", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(a = factor(c("L", "L", "L", "NA", "NA (category)", NA)),
                  b = factor(c("A", "A", "B", "B", "B", "B")))
  opts <- audit_get("vartreeOptions")$new(
    vars = c("a", "b"), pattern = TRUE, ptable = TRUE, excl = FALSE, pct = TRUE)
  a <- audit_get("vartreeClass")$new(options = opts, data = d)
  a$init()
  a$run()
  z <- a$results$text2$asDF
  expect_equal(nrow(z), 5L)
  expect_equal(nrow(unique(z[c("a", "b")])), 5L)
  expect_true(all(c("Missing", "NA (category)") %in% z$a))
  expect_false("NA" %in% z$a)
  expect_equal(sum(z$n), 6)
  svg <- as.character(a$results$text1$content)
  expect_length(regmatches(svg, gregexpr(">Missing B, 1", svg, fixed = TRUE))[[1]], 1L)
  for (label in z$a[z$b == "B"])
    expect_match(svg, paste0(">", label, " B, 1"), fixed = TRUE)
})

test_that("Benford keeps sparse statistics descriptive and exports typed rows", {
  skip_if_not_installed("benford.analysis")
  set.seed(746)
  for (i in 1:36) x <- 10^stats::runif(100, 0, 5)
  run <- function(x, digits) audit_get("benford")(data = data.frame(x), var = "x", digits = digits,
                                                       showReport = TRUE, showDetails = TRUE)
  r <- run(x, 3)
  s <- r$summary$asDF
  expect_match(s$value[3], "977.63", fixed = TRUE)
  expect_match(s$interpretation[3], "0.0345", fixed = TRUE)
  expect_identical(s$value[6], "Limited evidence")
  expect_match(r$summary$notes$assessment$note, "expected count")
  expect_match(r$reportSentence$content, "Limited evidence")
  expect_match(r$text$content, "descriptive only")
  expect_false(grepl("Departure detected", r$reportSentence$content, fixed = TRUE))
  digits <- floor(10^(log10(x) %% 1 + 2))
  expected <- log10(1 + 1/(100:999))
  observed <- tabulate(digits - 99, 900) / length(x)
  bins <- head(order(abs(observed * length(x) - expected * length(x)), decreasing = TRUE), 10)
  freq <- r$digitDistribution$asDF
  expect_equal(freq$leadingDigits, 99 + bins)
  expect_equal(freq$expected, expected[bins])
  expect_equal(freq$observed, observed[bins])
  expect_equal(freq$deviation, observed[bins] - expected[bins])
  rows <- which(digits %in% (99 + bins[1:2]))
  m <- r$binMembership$asDF
  expect_equal(m$row, rows)
  expect_equal(m$value, x[rows])
  expect_equal(m$leadingDigits, digits[rows])
  one <- run(rep(x, 20), 1)
  expect_equal(one$binMembership$rowCount, 100L)
  expect_equal(one$digitDistribution$rowCount, 9L)
  expect_match(one$text2$content, "first 100")
  expect_match(one$binMembership$notes$shown$note, "first 100")
  expect_false(grepl("Limited evidence", one$summary$asDF$value[6], fixed = TRUE))
  expect_error(audit_get("benford")(data = data.frame(x), var = "absent"), "absent")
})

test_that("checkdata separates validation findings and category frequency from heuristic grades", {
  run <- function(x) audit_get("checkdata")(
    data = data.frame(x), var = "x", showPatterns = TRUE, showSummary = TRUE,
    showDistribution = TRUE, showDuplicates = TRUE)
  m <- run(factor(rep(c("M", "Male", "Female", "F"), 75)))
  expect_match(audit_native_notice_text(m), "Inconsistent category encoding")
  expect_match(m$naturalSummary$content, "Inconsistent category encoding")
  expect_false(grepl("without major concerns|No immediate actions", m$naturalSummary$content))
  expect_match(m$qualityText$content, "Grade A")
  expect_false(grepl("suitable for planned analyses", m$qualityText$content))
  b <- run(factor(rep(c("A", "B"), 150)))
  expect_false(any(grepl("low uniqueness", b$patterns$asDF$description, ignore.case = TRUE)))
  expect_false(grepl("Low variability", b$qualityText$content))
  s <- run(c(1:99, 1000))$distribution$asDF
  expect_false(any(grepl("Close to mean \\(symmetric\\)", s$interpretation)))
  poor <- run(rep(1, 8))
  expect_false(grepl("high missing data rates", poor$naturalSummary$content))
  expect_match(poor$naturalSummary$content, "constant")
  lod <- run(factor(rep(c("<LOD", "<LOD", "Detected"), 20)))
  expect_false(any(grepl("<LOD", as.matrix(lod$duplicates$asDF), fixed = TRUE)))
  expect_false(any(grepl("<LOD", as.matrix(lod$distribution$asDF), fixed = TRUE)))
})

test_that("data quality reports coincident quartiles and publishes each warning once", {
  run <- function(d) audit_get("dataquality")(data = d, vars = names(d), showExplanations = TRUE)
  x <- rep(0:2, c(4, 12, 4))
  z <- run(setNames(data.frame(x), "<LOD"))
  expect_true(is.na(z$qualitySummary$asDF$outliers))
  expect_false(grepl("75%|<LOD", z$qualitySummary$notes$iqr_zero$note))
  expect_false(grepl("75% of values are identical", z$explanations$content, fixed = TRUE))
  expect_false(grepl("<LOD", z$qualitySummary$asDF$variable, fixed = TRUE))
  d <- run(data.frame(a = 1:50, b = c(1:4, rep(NA_real_, 46))))
  expect_match(audit_native_notice_text(d), "High missingness")
  expect_false(grepl("Critical Data Quality Warnings", d$text$content, fixed = TRUE))
  expect_error(run(data.frame(x = numeric())), "no rows")
})

test_that("outlier detection separates invalid input, collapsed fences and completion", {
  run <- function(d) audit_get("outlierdetection")(
    data = d, vars = names(d), method_category = "univariate", univariate_methods = "iqr",
    show_outlier_table = TRUE)
  d <- data.frame(x = c(1:5, rep(NA, 5)), y = c(rep(NA, 5), 6:10))
  expect_error(run(d), "0 of 10 rows")
  err <- tryCatch(run(data.frame(x = rep(0:2, c(4, 12, 4)))), error = conditionMessage)
  expect_match(err, "IQR")
  expect_false(grepl("75 percent|75%", err))
  r <- run(setNames(data.frame(x = c(1:50, 1000)), "<LOD"))
  expect_false(grepl("<LOD", r$outlier_table$asDF$Driven.by, fixed = TRUE))
  completed <- Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible) &&
    grepl("Analysis Complete", it$content, fixed = TRUE), r$items)
  expect_length(completed, 1L)
  expect_equal(completed[[1]]$.__enclos_env__$private$.type, jmvcore::NoticeType$INFO)
  set.seed(1)
  m <- audit_get("outlierdetection")(data = data.frame(x = rnorm(100), y = rnorm(100)),
    vars = c("x", "y"), method_category = "composite", show_method_comparison = TRUE)
  expect_false(any(grepl("^Outlier_", m$method_comparison$asDF$method)))
  expect_true("Mahalanobis distance" %in% m$method_comparison$asDF$method)
})

# Keep the analysis object for same-instance transitions and saved output columns.
audit_graphic <- function(name, data, ..., save_groups = FALSE) {
  opts <- do.call(audit_get(paste0(name, "Options"))$new, list(...))
  if (save_groups) {
    output <- opts$option("membershipGroups")
    output$value <- list(value = TRUE)
  }
  a <- audit_get(paste0(name, "Class"))$new(data = data, options = opts)
  a$init()
  a$run()
  a
}

audit_graphic_info <- function(a) {
  banners <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), a$results$items)
  length(banners) > 0L && all(vapply(banners, function(x) {
    identical(x$.__enclos_env__$private$.type, jmvcore::NoticeType$INFO)
  }, logical(1)))
}

test_that("agepyramid explains quantile conventions and recovers after identical levels", {
  d <- data.frame(x = c(1, 2, 3, 99), g = factor(c("<LOD", "B", "<LOD", "B")))
  expect_true(audit_graphic_info(audit_graphic("agepyramid", d, age = "x")))
  run <- function(w) {
    attr(d, "jmv-weights") <- w
    audit_graphic("agepyramid", d, age = "x", gender = "g", female = "<LOD", male = "B",
                  showSummary = TRUE)
  }
  a <- run(rep(1, 4))
  b <- run(c(1, 1, 1, 1 + 1e-8))
  q <- a$.__enclos_env__$private$.weightedQuantiles
  expect_equal(q(d$x, rep(1, 4)), c(1.75, 2.5, 27))
  expect_equal(q(d$x, c(1, 1, 1, 1 + 1e-8)), c(2, 3, 99))
  expect_match(a$results$summary$content, "type 7", fixed = TRUE)
  expect_match(b$results$summary$content, "cumulative weight", fixed = TRUE)
  expect_true("< LOD" %in% a$results$dataInfo$asDF$details)
  male <- a$options$option("male")
  before <- a$results$plot$state
  expect_false(is.null(before))
  male$value <- "<LOD"
  expect_error(a$run(), "different levels")
  expect_identical(a$results$plot$state, before)
  male$value <- "B"
  a$run()
  expect_equal(a$results$pyramidTable$asDF, run(rep(1, 4))$results$pyramidTable$asDF)
})

test_that("alluvial distinguishes paths per 100 rows and names the weight denominator", {
  d <- expand.grid(a = c("<LOD", "B"), b = c("I", "II"))
  expect_true(audit_graphic_info(audit_graphic("alluvial", d, vars = "a")))
  for (engine in c("easyalluvial", "ggalluvial")) {
    r <- audit_graphic("alluvial", d[rep(1:4, 3), ], vars = c("a", "b"), engine = engine,
                       condensationvar = "a", showFlowTable = TRUE)$results
    expect_equal(sum(startsWith(r$flowTable$asDF$path, "< LOD")), 2L)
    expect_equal(r$plot2$state$cond_data$value, c(4, 100 / 3))
    expect_true("Distinct paths per 100 rows" %in% levels(r$plot2$state$cond_data$key))
  }
  d <- rbind(d, d)
  d$b[5:8] <- NA
  d$w <- c(NA, rep(1, 7))
  for (exclude in c(TRUE, FALSE)) {
    a <- audit_graphic("alluvial", d, vars = c("a", "b"), engine = "ggalluvial",
                       weight = "w", excl = exclude)
    expect_match(audit_native_notice_text(a), if (exclude) "1 of 4" else "1 of 8", fixed = TRUE)
  }
})

test_that("categorize preserves narrow ranges and handles pending and invalid settings", {
  d <- data.frame(x = 100001:100006)
  r <- audit_graphic("categorize", d, var = "x", showsummary = TRUE)$results
  for (x in list(r$summaryText$content, r$reportSentence$content))
    expect_match(x, "100003.5", fixed = TRUE)
  r2 <- audit_graphic("categorize", data.frame(x = 1e9 + 1:9), var = "x",
                      showsummary = TRUE)$results
  expect_match(r2$reportSentence$content, "1000000001.0 to 1000000009.0", fixed = TRUE)
  a <- audit_graphic("categorize", d, var = "x", method = "manual", breaks = " ")
  expect_true(audit_graphic_info(a))
  expect_null(a$results$plot$state)
  expect_error(audit_graphic("categorize", d, var = "x", method = "jenks", seed = 3e9),
               "2147483647")
})

test_that("vartree explains descendant percentages and reference exclusions, then recovers", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(a = factor(rep(c("<LOD", "H"), each = 4)),
                  b = factor(rep(c("A", "B"), 4)),
                  ref = factor(c("Y", NA, NA, "N", NA, "Y", "N", "Y")))
  a <- audit_graphic("vartree", d, vars = c("a", "b"), pct = TRUE, pattern = TRUE,
                     ptable = TRUE, showInterpretation = TRUE)
  expect_equal(a$results$text2$asDF$pct, rep(0.25, 4))
  expect_true("< LOD" %in% a$results$text2$asDF$a)
  expect_match(a$results$interpretation$content, "parent", fixed = TRUE)
  expect_match(audit_native_notice_text(a), "100%", fixed = TRUE)
  b <- audit_graphic("vartree", d, vars = c("a", "b"), pct = FALSE, pattern = TRUE,
                     ptable = TRUE, excl = TRUE, percvar = "ref", percvarLevel = "Y")
  expect_equal(sum(b$results$text2$asDF$n), 8)
  pct <- b$options$option("pct")
  pct$value <- TRUE
  b$run()
  expect_equal(sum(b$results$text2$asDF$n), 5)
  expect_match(audit_native_notice_text(b), "reference variable 'ref'", fixed = TRUE)
  level <- b$options$option("percvarLevel")
  level$value <- "missing level"
  expect_error(b$run(), "not present")
  expect_equal(sum(b$results$text2$asDF$n), 5)   # the previous tree stays
  level$value <- "Y"
  b$run()
  expect_equal(sum(b$results$text2$asDF$n), 5)
})

test_that("Venn saves distinct and stable groups for colliding display labels", {
  d <- expand.grid(rep(list(c("N", "Y")), 3L), KEEP.OUT.ATTRS = FALSE)
  names(d) <- c("A & B", "[A", "B]")
  run <- function(d) {
    r <- audit_graphic("venn", d, var1 = "A & B", var2 = "[A", var3 = "B]",
                       var1true = "Y", var2true = "Y", var3true = "Y",
                       showMembershipTable = TRUE, save_groups = TRUE)$results
    groups <- unname(as.character(r$membershipGroups$.__enclos_env__$private$.values[[1]]))
    expect_identical(groups, r$membershipTable$asDF$Group)
    expect_equal(length(unique(groups)), 8L)
    groups
  }
  expect_identical(run(d), rev(run(d[8:1, ])))
  names(d)[1] <- "Ki67 [%]"
  levels(d[[1]]) <- c("N", "<1%")
  a <- audit_graphic("venn", d, var1 = names(d)[1], var2 = "[A",
                     var1true = "<1%", var2true = "Y")
  note <- a$results$summary$notes$levels$note
  expect_match(note, "Ki67 (%) = <1%", fixed = TRUE)
  expect_match(note, " = Y.", fixed = TRUE)
  expect_match(note, "calls that level positive", fixed = TRUE)
  if (requireNamespace("RProtoBuf", quietly = TRUE)) {
    if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore"))) {
      testthat::local_mocked_bindings(
        RProtoBuf_new = RProtoBuf::new, RProtoBuf_serialize = RProtoBuf::serialize,
        RProtoBuf_read = RProtoBuf::read, .package = "jmvcore")
    }
    getFromNamespace("initProtoBuf", "jmvcore")()
    serialized <- as.character(a$results$summary$asProtoBuf())
    expect_match(serialized, "Ki67 (%) = <1%", fixed = TRUE)
    expect_match(serialized, "calls that level positive", fixed = TRUE)
  }
  chosen <- a$options$option("var1true")
  before <- a$results$plotGgvenn$state
  expect_false(is.null(before))
  chosen$value <- "stale"
  expect_error(a$run(), "stale.*Available levels")
  expect_equal(a$results$summary$asDF$trueCount, c(4, 4))
  expect_identical(a$results$summary$notes$levels$note, note)
  expect_identical(a$results$plotGgvenn$state, before)
  chosen$value <- "<1%"
  a$run()
  expect_identical(a$results$summary$notes$levels$note, note)
  expect_equal(a$results$summary$asDF$trueCount, c(4, 4))
  expect_error(audit_graphic("venn", d[0, ], var1 = names(d)[1], var2 = "[A",
                             var1true = "<1%", var2true = "Y"), "empty")
})

test_that("sparse pairwise Pearson evidence is qualified independently of the overall test", {
  tab <- matrix(c(0,20,6,14,64,36), ncol = 2, byrow = TRUE,
                dimnames = list(r = LETTERS[1:3], c = letters[1:2]))
  run <- function(test) {
    audit_get("chisqposttest")(data = as.data.frame(as.table(tab)), rows = "r", cols = "c",
      counts = "Freq", testSelection = test, exp = TRUE, showResiduals = TRUE,
      showClinicalSummary = TRUE, showAssumptionsCheck = TRUE, copyReadySentences = TRUE,
      showDetailedTables = TRUE)
  }
  a <- run("chisquare")
  b <- run("auto")
  ref <- stats::chisq.test(tab, correct = FALSE)
  pair <- tab[1:2, ]
  expect_equal(min(ref$expected), 10)
  expect_equal(a$posthocTable$asDF$padj[1],
               3 * suppressWarnings(stats::chisq.test(pair, correct = FALSE)$p.value))
  expect_equal(b$posthocTable$asDF$padj[1], 3 * stats::fisher.test(pair)$p.value)
  expect_match(audit_native_notice_text(a), "A vs B", fixed = TRUE)
  expect_false(grepl("Sparse pairwise", audit_native_notice_text(b), fixed = TRUE))
  for (id in c("assumptionsCheck", "clinicalSummary", "reportSentences", "detailedComparisons")) {
    expect_match(a[[id]]$content, "A vs B", fixed = TRUE, info = id)
    expect_match(a[[id]]$content, "exploratory", fixed = TRUE, info = id)
    expect_false(grepl("<table", a[[id]]$content, fixed = TRUE), info = id)
  }
  expect_false(grepl("All conditions met", a$assumptionsCheck$content, fixed = TRUE))
  expect_match(a$posthocTable$notes$sparse$note, "exploratory", fixed = TRUE)
  expect_s3_class(a$contingencyTable, "Table")
  cells <- function(table, statistic, rows)
    unname(as.matrix(table$asDF[rows, paste0(1:2, "[", statistic, "]")]))
  expect_equal(cells(a$contingencyTable, "observed", 1:3), unname(tab))
  expect_equal(cells(a$contingencyTable, "expected", 1:3), unname(ref$expected))
  expect_equal(cells(a$residualCells, "residual", 1:3), unname(ref$stdres))
  expect_equal(cells(a$pairwiseCells, "observed", 1:2), unname(pair))
  expect_equal(cells(a$pairwiseCells, "rowPercent", 1:2), rbind(c(0, 1), c(0.3, 0.7)))
})

test_that("table analyses identify the missing selector and refuse invalid counts once", {
  d <- data.frame(r = factor(c("A","A","B","B")), c = factor(c("X","Y","X","Y")),
                  n = c(30,18,20,32))
  chi <- audit_get("chisqposttest")
  expect_match(audit_native_notice_text(chi(data = d, rows = "r")), "Columns", fixed = TRUE)
  expect_match(audit_native_notice_text(chi(data = d, cols = "c")), "Rows", fixed = TRUE)
  cross <- audit_get("crosstable")
  expect_match(audit_native_notice_text(cross(data = d, vars = "n")), "Grouping Variable")
  expect_match(audit_native_notice_text(cross(data = d, group = "r")), "Dependent Variables")
  a <- audit_get("chisqposttestClass")$new(
    options = audit_get("chisqposttestOptions")$new(rows = "r", cols = "c", counts = "n",
      showResiduals = TRUE), data = d)
  a$run()
  orig <- a$results$contingencyTable$asDF
  others <- a$results$residualCells$asDF
  p <- a$.__enclos_env__$private
  d$n[1] <- -1
  p$.data <- d
  expect_error(p$.run(), "whole numbers")
  expect_equal(a$results$contingencyTable$asDF, orig)
  expect_identical(a$results$residualCells$asDF, others)
  d$n[1] <- 30
  p$.data <- d
  p$.run()
  expect_equal(a$results$contingencyTable$asDF, orig)
})

test_that("finalfit retains summaries when Fisher cannot run and discloses variable denominators", {
  cross <- audit_get("crosstable")
  set.seed(102)
  d <- data.frame(x = 1:360, g = factor(rep(1:6, each = 60)),
                  v = factor(sample(1:7, 360, replace = TRUE)))
  r <- cross(data = d, vars = c("v","x"), group = "g", sty = "finalfit",
             pcat = "fisher", showSummary = TRUE)
  tab <- r$finalfitTable$asDF
  expect_equal(nrow(tab), 9L)
  expect_equal(tab$p[tab$label %in% "x"], stats::anova(stats::lm(x ~ g, d))[["Pr(>F)"]][1])
  expect_true(is.na(tab$p[tab$label %in% "v"]))
  expect_match(audit_native_notice_text(r), "Fisher")
  expect_match(r$summary$content, "unavailable")
  for (sty in c("arsenal", "gtsummary")) {
    t <- cross(data = d, vars = c("v","x"), group = "g", sty = sty,
               pcat = "fisher", showSummary = TRUE)
    expect_match(t$summary$content, "Monte Carlo", info = sty)
    expect_match(t$summary$content, "10,000", fixed = TRUE, info = sty)
  }
  d <- data.frame(x = c(1:55, rep(NA, 5)), g = factor(rep(c("G","H"), each = 30)))
  r <- cross(data = d, vars = "x", group = "g", sty = "finalfit", showSummary = TRUE)
  expect_match(r$finalfitTable$asDF$g2[2], "n = 25", fixed = TRUE)
  expect_match(r$finalfitTable$asDF$total[2], "n = 55", fixed = TRUE)
})

test_that("category frequencies separate contributing rows from weight totals", {
  old <- options(sass.cache = FALSE)
  on.exit(options(old), add = TRUE)
  d <- data.frame(g = factor(c("A", "B", "A", "Missing", NA)))
  attr(d, "jmv-weights") <- c(60, 40, 0, 0, 10)
  r <- audit_get("reportcat")(data = d, vars = "g")
  tab <- r$frequencies$asDF
  expect_equal(tab$rows, c(1, 1, 0, 1))
  expect_equal(tab$weight, c(60, 40, 0, 10))
  expect_equal(tab$validPercent, c(0.6, 0.4, 0, NA_real_))
  expect_equal(tab$totalPercent, c(60, 40, 0, 10) / 110)
  expect_equal(anyDuplicated(tab$level), 0L)
  expect_match(r[["sparseCategories"]]$content, "unweighted rows", fixed = TRUE)
  names(d) <- "<LOD"
  r <- audit_get("reportcat")(data = d, vars = "<LOD")
  expect_true(all(r$frequencies$asDF$variable == "< LOD"))
  expect_match(r[["sparseCategories"]]$content, "< LOD", fixed = TRUE)
})

test_that("continuous statistics retain numeric precision, bases and missing SD", {
  old <- options(sass.cache = FALSE)
  on.exit(options(old), add = TRUE)
  d <- data.frame(x = c(1:15, 1:15), y = c(5, rep(NA_real_, 29)))
  run <- audit_get("summarydata")
  r <- run(data = d, vars = c("x", "y"), distr = TRUE, decimal_places = 0)
  tab <- r$statistics$asDF
  expect_equal(tab$n, c(30, 1))
  expect_equal(tab$missing, c(0, 29))
  expect_equal(tab$mean, c(8, 5))
  expect_equal(tab$sd, c(stats::sd(d$x), NA_real_))
  expect_equal(tab$q1[1], unname(stats::quantile(d$x, 0.25)))
  notices <- vapply(Filter(function(x) inherits(x, "Notice"), r$items),
                    function(x) as.character(x$content), "")
  expect_true(any(grepl("beyond the first occurrence", notices)))
  r <- run(data = datasets::airquality, vars = "Wind", distr = TRUE, decimal_places = 0, summary_text = TRUE)
  expect_equal(round(c(r$distribution$asDF$skewness, r$distribution$asDF$kurtosis), 2), c(0.34, 3.07))
  expect_match(r$text$content, "skewness = 0.34", fixed = TRUE)
  expect_match(r$text$content, "kurtosis = 3.07", fixed = TRUE)
  expect_error(run(data = data.frame(x = NA_real_), vars = "x"), "No usable numeric")
})

test_that("Table One rejects complete case loss and localizes display precision", {
  run <- audit_get("tableone")
  d <- data.frame(x = c(NA, 1), y = c(2, NA))
  expect_error(run(data = d, vars = names(d), excl = TRUE), "0 of 2 retained")
  d <- data.frame(age = 41:70, marker = (1:30) / 1e7)
  r <- run(data = d, vars = names(d), styledTable = TRUE)
  expect_false(r$todo$visible)
  expect_match(r$tablestyle1$content, "55.50 (8.80)", fixed = TRUE)
  expect_match(r$tablestyle1$content, "0.000002", fixed = TRUE)
  expect_equal(r$standardTable$asDF$overall[2], "55.50 (8.80)")
  expect_match(r$standardTable$asDF$overall[3], "0.000002", fixed = TRUE)
})

test_that("packaged Descriptives examples retain their columns and documented calls", {
  old <- options(sass.cache = FALSE)
  on.exit(options(old), add = TRUE)
  expected <- c(benford_test = 21L, checkdata_test = 44L, chisqposttest_all_features = 16L,
                chisqposttest_comprehensive = 15L, chisqposttest_null = 2L,
                chisqposttest_perfect = 2L, chisqposttest_small = 2L,
                chisqposttest_weighted = 3L, colorectal_ihc_data = 23L,
                dataquality_test = 27L, percent_no_time = 2L,
                reportcat_test = 34L, summarydata_test = 49L)
  e <- new.env(parent = emptyenv())
  for (nm in names(expected)) {
    if (audit_source_available && identical(normalizePath(getNamespaceInfo(audit_ns, "path")),
                                            normalizePath(audit_root))) {
      load(file.path(audit_root, "data", paste0(nm, ".rda")), envir = e)
    } else {
      utils::data(list = nm, package = audit_pkg, envir = e)
    }
    expect_equal(ncol(e[[nm]]), expected[[nm]], info = nm)
  }
  res <- audit_get("reportcat")(data = e$reportcat_test, vars = c("sex", "stage", "grade"))
  expect_setequal(res$frequencies$asDF$variable, c("sex", "stage", "grade"))
})

test_that("Data Quality keeps previous results on configured empty data and recovers", {
  d <- data.frame(x = 1:40, y = rep(1:4, 10))
  opt <- audit_get("dataqualityOptions")$new(vars = names(d), showExplanations = TRUE,
    plot_data_overview = TRUE, plot_missing_patterns = TRUE, plot_data_types = TRUE)
  a <- audit_get("dataqualityClass")$new(options = opt, data = d)
  a$run()
  p <- a$.__enclos_env__$private
  before <- a$results$qualitySummary$asDF
  expect_equal(before$n, c(40, 40))
  shown <- function() list(a$results$qualitySummary$asDF, a$results$visualOverview$asDF,
    lapply(c("plotDataOverview", "plotMissingPatterns", "plotDataTypes"), function(nm) a$results[[nm]]$state),
    lapply(c("text", "summary", "recommendations", "explanations", "todo"), function(nm) a$results[[nm]]$content))
  first <- shown()
  p$.data <- d[0, ]
  expect_error(p$.run(), "Dataset contains no rows")
  expect_true(isTRUE(a$results$qualitySummary$visible))
  expect_true(isTRUE(a$results$visualOverview$visible))
  expect_identical(shown(), first)   # jamovi greys the previous results under the error
  p$.data <- d
  p$.run()
  expect_equal(a$results$qualitySummary$asDF, before)
  expect_true(isTRUE(a$results$qualitySummary$visible))
  expect_false(is.null(a$results$plotDataOverview$state))
})

test_that("continuous and baseline tables keep previous results on failure and recover", {
  old <- options(sass.cache = FALSE)
  on.exit(options(old), add = TRUE)
  d <- data.frame(x = 1:30, y = 31:60)
  a <- audit_get("summarydataClass")$new(
    data = d, options = audit_get("summarydataOptions")$new(
      vars = names(d), distr = TRUE, outliers = TRUE, show_guidance = TRUE,
      report_sentences = TRUE))
  a$run()
  p <- a$.__enclos_env__$private
  before <- a$results$statistics$asDF
  expect_equal(before$mean, c(15.5, 45.5))
  panels <- function() lapply(c("text", "text1", "outlierReport", "reportSentences",
    "clinicalInterpretation", "aboutAnalysis", "glossary"), function(nm) a$results[[nm]]$content)
  first <- panels()
  p$.data <- data.frame(x = NA_real_, y = NA_real_)
  expect_error(p$.run(), "No usable numeric")
  expect_equal(a$results$statistics$asDF, before)
  expect_identical(panels(), first)
  p$.data <- d
  p$.run()
  expect_equal(a$results$statistics$asDF, before)

  a <- audit_get("tableoneClass")$new(
    data = d, options = audit_get("tableoneOptions")$new(
      vars = names(d), excl = TRUE, showSummary = TRUE, showReportSentence = TRUE, styledTable = TRUE))
  a$run()
  p <- a$.__enclos_env__$private
  original <- a$results$tablestyle1$content
  original_table <- a$results$standardTable$asDF
  expect_match(original, "15.50", fixed = TRUE)
  p$.data <- data.frame(x = c(1, NA), y = c(NA, 2))
  first <- c(a$results$summary$content, a$results$reportSentence$content)
  expect_error(p$.run(), "0 of 2 retained")
  expect_identical(a$results$tablestyle1$content, original)
  expect_identical(a$results$standardTable$asDF, original_table)
  expect_identical(c(a$results$summary$content, a$results$reportSentence$content), first)
  p$.data <- d
  p$.run()
  expect_identical(a$results$tablestyle1$content, original)
  expect_false(a$results$todo$visible)
})

test_that("cell display limits retain the full chi-square statistic and clear on rerun", {
  tab <- matrix(10, nrow = 20, ncol = 26)
  tab[20, 26] <- 100
  d <- expand.grid(x = factor(seq_len(nrow(tab))), y = factor(seq_len(ncol(tab))))
  d$n <- as.numeric(tab)
  a <- audit_get("chisqposttestClass")$new(
    data = d, options = audit_get("chisqposttestOptions")$new(
      rows = "x", cols = "y", counts = "n", posthoc = "none",
      testSelection = "chisquare", showResiduals = TRUE))
  a$run()
  r <- a$results
  expected <- stats::chisq.test(tab, correct = FALSE)
  expect_equal(r$chisqTable$asDF$value[1], unname(expected$statistic))
  # 25 columns of 10 rows are 250 cells; the total row and column cover the whole table
  for (nm in c("contingencyTable", "residualCells")) {
    expect_equal(r[[nm]]$rowCount, 10L + (nm == "contingencyTable"))
    expect_match(r[[nm]]$notes$displayLimit$note, "first 10 of 20 row categories and the first 25 of 26 column", fixed = TRUE)
    expect_false(any(startsWith(names(r[[nm]]$columns), "26[")))
  }
  last <- r$contingencyTable$asDF[11, ]
  expect_equal(c(last[["1[observed]"]], last[["total[observed]"]]), c(200, sum(tab)))
  p <- a$.__enclos_env__$private
  p$.data <- droplevels(d[as.integer(d$x) <= 2 & as.integer(d$y) <= 2, ])
  p$.run()
  for (nm in c("contingencyTable", "residualCells")) {
    expect_equal(r[[nm]]$rowCount, 2L + (nm == "contingencyTable"))
    expect_setequal(grep("^[0-9]", names(r[[nm]]$columns), value = TRUE),
                    if (nm == "residualCells") c("1[residual]", "2[residual]")
                    else c("1[observed]", "1[expected]", "2[observed]", "2[expected]"))
    expect_null(r[[nm]]$notes$displayLimit)
  }
})

test_that("detailed post-hoc output stops between complete pairs", {
  d <- expand.grid(x = factor(1:7), y = factor(1:7))
  d$n <- ifelse(d$x == d$y, 50L, 10L)
  r <- audit_get("chisqposttest")(data = d, rows = "x", cols = "y", counts = "n",
    posthoc = "holm", testSelection = "chisquare", showDetailedTables = TRUE)
  expect_equal(r$posthocTable$rowCount, 42L)
  # 17 row comparisons of 2 x 7 cells, each with its total row
  expect_equal(r$pairwiseCells$rowCount, 17L * 3L)
  expect_match(r$pairwiseCells$notes$displayLimit$note, "first 17 of 42 comparisons")
})

test_that("crosstable guards untestable tangram p-values, excl all-NA cols, duplicate vars, finalfit notes, smdTable labels, and zero-SD ANOVA", {
  # 1. Constant and single-arm variables produce no fabricated significant p-value in nejm
  df_const <- data.frame(
    grp = factor(c(rep("A", 30), rep("B", 10))),
    const_fac = factor(rep("Same", 40)),
    one_arm_fac = factor(c(rep("X", 25), rep("Y", 5), rep(NA, 10))),
    const_num = rep(5, 40)
  )
  r_nejm <- expect_no_warning(
    audit_get("crosstable")(df_const, vars = c("const_fac", "one_arm_fac", "const_num"),
                            group = "grp", sty = "nejm", showSummary = TRUE)
  )
  expect_false(grepl("differed between the groups", r_nejm$summary$content, fixed = TRUE))
  expect_false(grepl("p = 0.002", r_nejm$summary$content, fixed = TRUE))

  # 2. excl = TRUE drops all-missing variable before listwise deletion
  df_allna <- data.frame(grp = factor(rep(c("A", "B"), 10)), age = 1:20, all_na = rep(NA_real_, 20))
  r_excl <- audit_get("crosstable")(df_allna, vars = c("age", "all_na"), group = "grp",
                                    sty = "gtsummary", excl = TRUE)
  expect_true("age" %in% r_excl$gtsummaryTable$asDF$label)
  expect_false("all_na" %in% r_excl$gtsummaryTable$asDF$label)

  # 3. Duplicate vars are deduplicated across finalfit, gtsummary, and SMD
  df_dup <- data.frame(grp = factor(rep(c("A", "B"), 10)), age = 1:20)
  r_dup_ff <- audit_get("crosstable")(df_dup, vars = c("age", "age"), group = "grp",
                                      sty = "finalfit", showSMD = TRUE)
  expect_equal(nrow(r_dup_ff$smdTable$asDF), 1L)
  r_dup_gt <- audit_get("crosstable")(df_dup, vars = c("age", "age"), group = "grp",
                                      sty = "gtsummary", p_adjust = "bonferroni")
  expect_equal(sum(r_dup_gt$gtsummaryTable$asDF$label == "age", na.rm = TRUE), 1L)

  # 4. finalfit categorical missingness goes to a table footnote, not first category row
  df_ff <- data.frame(grp = factor(c(rep("A", 15), rep("B", 15))),
                      sex = factor(c("M", "F", NA, rep(c("M", "F"), 13), "M")))
  r_ff <- audit_get("crosstable")(df_ff, vars = "sex", group = "grp", sty = "finalfit")
  ff_df <- r_ff$finalfitTable$asDF
  expect_false(any(grepl("\\(n = ", ff_df$total)))
  expect_match(r_ff$finalfitTable$notes$missing_n$note, "non-missing")
  expect_false(isTRUE(r_ff$finalfitTable$notes$missing_n$init))

  # 5. smdTable preserves bracketed group level names and escapes < tags
  df_smd <- data.frame(grp = factor(c(rep("Group [A]", 10), rep("<LOD", 10))),
                       check.names = FALSE)
  df_smd[["<LOD"]] <- seq_len(20)
  r_smd <- audit_get("crosstable")(df_smd, vars = "<LOD", group = "grp", showSMD = TRUE)
  expect_match(r_smd$smdTable$notes$smd$note, "Yang & Dalton", fixed = TRUE)
  expect_match(r_smd$smdTable$asDF$variable[1], "< LOD", fixed = TRUE)

  # 6. Zero-variance vs positive-variance ANOVA emits unequal-variance warning
  df_zvar <- data.frame(grp = factor(c(rep("A", 15), rep("B", 15))),
                        x = c(rep(10, 15), seq(0, 28, by = 2)))
  r_zvar <- audit_get("crosstable")(df_zvar, vars = "x", group = "grp",
                                    sty = "arsenal", cont = "mean")
  notice_nms <- grep("^\\.notice", names(r_zvar$items), value = TRUE)
  notices_txt <- paste(vapply(notice_nms, function(nm) r_zvar$items[[nm]]$content %||% "",
                              character(1)), collapse = " ")
  expect_match(notices_txt, "zero variance", ignore.case = TRUE)
})

test_that("outlierdetection rejects collinear OGK, guards OPTICS n <= 2p, and declares weightsSupport none", {
  od_obj <- audit_get("outlierdetectionClass")$new(options = audit_get("outlierdetectionOptions")$new())
  expect_identical(od_obj$.__enclos_env__$private$.weightsSupport, "none")

  set.seed(42)
  x1 <- rnorm(100); x2 <- rnorm(100)
  expect_error(
    audit_get("outlierdetection")(
      data = data.frame(x1 = x1, x2 = 2 * x1),
      vars = c("x1", "x2"),
      method_category = "multivariate",
      multivariate_methods = "mahalanobis_robust"
    ),
    "collinear|singular"
  )
  expect_error(
    audit_get("outlierdetection")(
      data = data.frame(x1 = x1, x2 = x2, x3 = x1 + x2),
      vars = c("x1", "x2", "x3"),
      method_category = "multivariate",
      multivariate_methods = "mahalanobis_robust"
    ),
    "collinear|singular"
  )

  df_opt <- as.data.frame(matrix(rnorm(6 * 3), ncol = 3))
  expect_error(
    audit_get("outlierdetection")(
      data = df_opt, vars = names(df_opt),
      method_category = "multivariate", multivariate_methods = "optics"
    ),
    "twice the number of variables|2 x p"
  )
  df_opt_all <- as.data.frame(matrix(rnorm(12 * 6), ncol = 6))
  r_all <- suppressWarnings(audit_get("outlierdetection")(
    data = df_opt_all, vars = names(df_opt_all),
    method_category = "all"
  ))
  notice_nms <- grep("^\\.notice", names(r_all$items), value = TRUE)
  notices_txt <- paste(vapply(notice_nms, function(nm) r_all$items[[nm]]$content %||% "",
                              character(1)), collapse = " ")
  expect_match(notices_txt, "OPTICS omitted", fixed = TRUE)
})

test_that("summarydata and checkdata use scale-safe IQR fences, compound SI units, and rareCategoryThreshold clearWith", {
  # summarydata high-offset IQR outliers
  df_hi <- data.frame(
    ts_zero_iqr  = c(1e12, 1e12, 1e12, 1e12, 1e12, 1e12 + 0.005),
    ts_small_iqr = c(1e12, 1e12, 1e12 + 0.001, 1e12 + 0.001, 1e12 + 0.001, 1e12 + 0.01)
  )
  r_sd <- audit_get("summarydata")(df_hi, vars = c("ts_zero_iqr", "ts_small_iqr"),
                                   outliers = TRUE, decimal_places = 5)
  expect_false(grepl("No observations were flagged", r_sd$outlierReport$content, fixed = TRUE))

  # checkdata compound SI units (gdL, mgdL)
  hb <- rep(c(12.5, 13.8, 14.2, 11.9, 15.1), 10)
  r_hb1 <- audit_get("checkdata")(data = data.frame(Hemoglobin_gdL = hb),
                                  var = "Hemoglobin_gdL", showPatterns = TRUE)
  r_hb2 <- audit_get("checkdata")(data = data.frame(Hb_gdL = hb),
                                  var = "Hb_gdL", showPatterns = TRUE)
  expect_false(grepl("30-200 g/L", r_hb1$qualityText$content, fixed = TRUE))
  expect_false(grepl("30-200 g/L", r_hb2$qualityText$content, fixed = TRUE))

  # checkdata exact-boundary IQR parity with .outsideIqrFences()
  df_b <- data.frame(x = c(rep(0.1, 10), rep(0.7, 10), 1.6))
  r_cd <- audit_get("checkdata")(data = df_b, var = "x", showOutliers = TRUE)
  iqr_row <- r_cd$outlierMethodSummary$asDF
  iqr_n <- iqr_row[grepl("IQR", iqr_row$method, ignore.case = TRUE), "outliers_detected"]
  expect_equal(as.integer(iqr_n[1]), 0L)

  # checkdata rareCategoryThreshold in clearWith for qualityText and naturalSummary
  expect_true("rareCategoryThreshold" %in% unlist(r_cd$qualityText$.__enclos_env__$private$.clearWith))
  expect_true("rareCategoryThreshold" %in% unlist(r_cd$naturalSummary$.__enclos_env__$private$.clearWith))
})

test_that("benford and dataquality declare weightsSupport none and dataquality catches pattern collinearity", {
  bf_obj <- audit_get("benfordClass")$new(options = audit_get("benfordOptions")$new())
  dq_obj <- audit_get("dataqualityClass")$new(options = audit_get("dataqualityOptions")$new())
  expect_identical(bf_obj$.__enclos_env__$private$.weightsSupport, "none")
  expect_identical(dq_obj$.__enclos_env__$private$.weightsSupport, "none")

  set.seed(1); n <- 100
  neut <- runif(n, 40, 70); lymph <- runif(n, 15, 35); other <- 100 - neut - lymph
  df_comp <- data.frame(
    Neutrophils = c(neut[1:90], rep(NA, 10)),
    Lymphocytes = c(lymph[1:90], rep(NA, 10)),
    Other_WBC = other,
    CRP = c(rnorm(2, 5, 2), rep(NA, 98))
  )
  r_dq <- audit_get("dataquality")(data = df_comp, vars = names(df_comp), check_missing = TRUE)
  expect_match(r_dq$text$content, "linearly dependent|collinear", ignore.case = TRUE)
  expect_false(grepl("purrr::pmap_dbl|solve\\.default", r_dq$text$content))
})

test_that("chisqposttest validates seed cap, V=1 CI boundary, bracketed notes, clearWith sig, phi_ci visibility, and sparse pct", {
  df3 <- data.frame(
    r = factor(c(rep("A", 30), rep("B", 30), rep("C", 30))),
    c = factor(c(rep("X", 25), rep("Y", 5), rep("X", 5), rep("Y", 25), rep("X", 15), rep("Y", 15)))
  )
  expect_error(
    audit_get("chisqposttest")(data = df3, rows = "r", cols = "c", phiCI = TRUE, seed = 3e9),
    "2147483647"
  )

  # V=1 boundary consistency across N <= 2000 and N > 2000, silent (no boot.ci stdout)
  make_sep <- function(k) {
    d <- expand.grid(r = factor(c("A", "B", "C")), c = factor(c("X", "Y")))
    d$n <- c(k, 0L, 500L, 0L, k, 500L)
    d
  }
  out_2000 <- capture.output(
    r_2000 <- audit_get("chisqposttest")(data = make_sep(1000L), rows = "r", cols = "c",
                                         counts = "n", phiCI = TRUE, testSelection = "chisquare")
  )
  out_2002 <- capture.output(
    r_2002 <- audit_get("chisqposttest")(data = make_sep(1001L), rows = "r", cols = "c",
                                         counts = "n", phiCI = TRUE, testSelection = "chisquare")
  )
  expect_length(out_2000, 0L)
  expect_length(out_2002, 0L)
  ph_2000 <- r_2000$posthocTable$asDF
  ph_2002 <- r_2002$posthocTable$asDF
  expect_false(any(grepl("\\[1\\.000, 1\\.000\\]", ph_2000$phi_ci)))
  expect_false(any(grepl("\\[1\\.000, 1\\.000\\]", ph_2002$phi_ci)))

  # Bracketed names preserved in Table$setNote
  df_br <- data.frame(
    `Age [years]` = factor(c(rep("[0, 25)", 20), rep("[25, 50)", 20), rep("[50, 75]", 4)),
                           levels = c("[0, 25)", "[25, 50)", "[50, 75]")),
    `Outcome [bin]` = factor(c(rep("Yes", 18), rep("No", 2), rep("Yes", 4), rep("No", 16), rep("Yes", 3), rep("No", 1))),
    check.names = FALSE
  )
  r_br <- audit_get("chisqposttest")(data = df_br, rows = "Age [years]", cols = "Outcome [bin]",
                                     testSelection = "chisquare")
  expect_identical(r_br$contingencyTable$columns[["1[observed]"]]$superTitle, "Outcome [bin]")
  expect_identical(r_br$contingencyTable$columns$rowLevel$title, "Age [years]")
  expect_match(r_br$posthocTable$notes$sparse$note, "below 5", fixed = TRUE)

  # sig in chisqTable clearWith; phi_ci hidden when phiCI = FALSE
  r_def <- audit_get("chisqposttest")(data = df3, rows = "r", cols = "c", phiCI = FALSE)
  expect_true("sig" %in% unlist(r_def$chisqTable$.__enclos_env__$private$.clearWith))
  expect_false(isTRUE(r_def$posthocTable$columns$phi_ci$visible))
  r_ci <- audit_get("chisqposttest")(data = df3, rows = "r", cols = "c", phiCI = TRUE)
  expect_true(isTRUE(r_ci$posthocTable$columns$phi_ci$visible))

  # < 0.5% sparse cell message does not round to 0%
  tab15 <- matrix(10, nrow = 15, ncol = 15)
  tab15[1, 1] <- 1; tab15[1, 2:15] <- 0; tab15[2:15, 1] <- 0
  tab15[1, 1] <- 1; tab15[1, 2] <- 1
  d15 <- expand.grid(r = factor(seq_len(15)), c = factor(seq_len(15)))
  d15$n <- as.numeric(tab15)
  r_15 <- audit_get("chisqposttest")(data = d15, rows = "r", cols = "c", counts = "n",
                                     posthoc = "none", testSelection = "chisquare",
                                     showAssumptionsCheck = TRUE)
  expect_false(grepl("Critical: 0% of cells", r_15$assumptionsCheck$content, fixed = TRUE))
})

test_that("categorize reportSentence discloses total denominator when excl = FALSE with missing values", {
  df_cat <- data.frame(x = c(seq(10, 80, 10), NA, NA))
  r_cat <- audit_get("categorize")(data = df_cat, var = "x", method = "quantile",
                                   nbins = 2, excl = FALSE, showsummary = TRUE)
  expect_match(r_cat$reportSentence$content, "10 total rows", fixed = TRUE)
  expect_match(r_cat$reportSentence$content, "percentages of all 10 rows", fixed = TRUE)
})

test_that("agepyramid rejects NaN weights and uses tolerance for modal band ties", {
  df_nan <- data.frame(Age = c(10, 20, 30, 40), Sex = factor(c("F", "M", "F", "M")))
  attr(df_nan, "jmv-weights") <- c(1, NaN, 2, 3)
  expect_error(
    audit_get("agepyramid")(data = df_nan, age = "Age", gender = "Sex", female = "F", male = "M"),
    "finite|NaN|non-negative"
  )

  df_tie <- data.frame(Age = c(10, 12, 20, 22), Sex = factor(c("F", "M", "F", "M")))
  attr(df_tie, "jmv-weights") <- c(0.1, 0.2, 0.3, 0.0)
  r_tie <- audit_get("agepyramid")(data = df_tie, age = "Age", gender = "Sex", female = "F", male = "M",
                                   bin_width = 10, showSummary = TRUE)
  expect_match(r_tie$summary$content, "10-19", fixed = TRUE)
  expect_match(r_tie$summary$content, "20-29", fixed = TRUE)
})

test_that("vartree reports pruned leaf summaries truthfully and toggles todo/text1 visibility", {
  df_vt <- data.frame(
    A = factor(c(rep("a1", 4), rep("a2", 4))),
    B = factor(c("b1", "b1", "b2", "b2", "b1", "b1", "b2", "b2")),
    X = 1:8
  )
  r_vt <- audit_get("vartree")(
    data = df_vt, vars = c("A", "B"), summaryvar = "X",
    summarylocation = "leafonly", useprunesmaller = TRUE, prunesmaller = 3,
    showInterpretation = TRUE, percvarLevel = NULL,
    pruneLevel1 = NULL, pruneLevel2 = NULL, followLevel1 = NULL, followLevel2 = NULL
  )
  # Release 1.2.0 audit (vartree 3): a1 and a2 (4 cases each) have every child
  # pruned, so they are drawn as terminal nodes and now carry the summary.
  expect_true(grepl("mean=", r_vt$text1$content, fixed = TRUE))
  expect_match(r_vt$reportSentence$content, "were displayed at leaf nodes only", fixed = TRUE)
  expect_false(isTRUE(r_vt$todo$visible))
  expect_true(isTRUE(r_vt$text1$visible))

  r_vt_empty <- audit_get("vartree")(
    data = df_vt, vars = NULL, percvarLevel = NULL,
    pruneLevel1 = NULL, pruneLevel2 = NULL, followLevel1 = NULL, followLevel2 = NULL
  )
  expect_true(isTRUE(r_vt_empty$todo$visible))
  expect_false(isTRUE(r_vt_empty$text1$visible))
})

test_that("venn aliases reserved column names in UpSetR/ComplexUpset, strips ggtheme scales, and trims regionLabels", {
  for (cn in c("x", "color", "intersection")) {
    df_v <- data.frame(other = factor(c("Pos", "Pos", "Neg", "Neg", "Pos", "Neg")))
    df_v[[cn]] <- factor(c("Pos", "Neg", "Pos", "Neg", "Pos", "Pos"))
    res <- do.call(audit_get("venn"), list(
      data = df_v, var1 = cn, var1true = "Pos", var2 = "other", var2true = "Pos",
      var3 = NULL, var3true = NULL, var4 = NULL, var4true = NULL,
      var5 = NULL, var5true = NULL, var6 = NULL, var6true = NULL, var7 = NULL, var7true = NULL,
      show_upsetR = TRUE, show_complexUpset = TRUE, showAnnotations = TRUE
    ))
    pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    expect_no_error(res$plotUpsetR$print())
    expect_no_error(res$plotComplexUpset$print())
    grDevices::dev.off()
    on.exit(NULL, add = FALSE)
  }

  # ggVennDiagram discrete scale stripping and trimmed regionLabels
  df_v2 <- data.frame(
    A = factor(c(rep("Yes", 1000), rep("No", 10))),
    B = factor(c(rep("No", 1000), rep("Yes", 5), rep("No", 5)))
  )
  a <- audit_get("vennClass")$new(
    data = df_v2,
    options = audit_get("vennOptions")$new(
      var1 = "A", var1true = "Yes", var2 = "B", var2true = "Yes",
      var3 = NULL, var3true = NULL, var4 = NULL, var4true = NULL,
      var5 = NULL, var5true = NULL, var6 = NULL, var6true = NULL, var7 = NULL, var7true = NULL,
      show_ggVennDiagram = TRUE, regionLabels = "both", labelPrecisionDigits = 1
    )
  )
  a$run()
  p_priv <- a$.__enclos_env__$private
  md <- data.frame(A = df_v2$A == "Yes", B = df_v2$B == "Yes")
  expect_no_message(
    gg <- p_priv$.plotGgVennDiagramHelper(
      md, c("A", "B"),
      ggtheme = jmvcore::theme_default(scale = "fill", palette = "jmv"),
      theme = list(fill = c("#FFFFFF", "#79A6EA"))
    )
  )
  reg_idx <- which(vapply(gg$layers, function(ly) is.data.frame(ly$data) && "both" %in% names(ly$data), logical(1)))
  expect_length(reg_idx, 1L)
  both_vals <- gg$layers[[reg_idx]]$data$both
  expect_false(any(grepl("^ ", both_vals)))
  expect_true(any(grepl("99\\.0%", both_vals)))
})

test_that("tableone deduplicates vars, preserves bracketed skipped notes, and documents t1-t4", {
  df_t <- data.frame(check.names = FALSE,
                     `Age [years]` = c(20, 30, 40, 50),
                     Sex = factor(c("M", "F", "M", "F")))
  r_t <- audit_get("tableone")(data = df_t, vars = c("Sex", "Sex", "Age [years]"),
                               sty = "t4", showSummary = TRUE, showReportSentence = TRUE)
  expect_equal(nrow(r_t$frequencyTable$asDF), 3L)
  expect_match(r_t$frequencyTable$notes$skipped$note, "Simple frequency tables", fixed = TRUE)
  expect_false(isTRUE(r_t$frequencyTable$notes$skipped$init))
  expect_error(
    audit_get("tableone")(data = df_t, vars = "Sex", sty = "gtsummary"),
    "t1|t2|t3|t4"
  )
})

test_that("run-time Table notes use init = FALSE and survive ProtoBuf round-trip", {
  data("histopathology", package = audit_pkg)
  # alluvial
  r_al <- audit_get("alluvial")(data = histopathology, vars = c("Sex", "Grade_Level"), showFlowTable = TRUE)
  expect_false(isTRUE(r_al$flowTable$notes$base$init))
  # venn
  r_vn <- audit_get("venn")(
    data = histopathology, var1 = "LVI", var1true = "Present", var2 = "PNI", var2true = "Present",
    var3 = NULL, var3true = NULL, var4 = NULL, var4true = NULL,
    var5 = NULL, var5true = NULL, var6 = NULL, var6true = NULL, var7 = NULL, var7true = NULL
  )
  expect_false(isTRUE(r_vn$summary$notes$levels$init))
  # reportcat
  r_rc <- audit_get("reportcat")(data = histopathology, vars = c("Sex", "Grade_Level"))
  expect_false(isTRUE(r_rc$frequencies$notes$base$init))
  # categorize
  r_cz <- audit_get("categorize")(data = histopathology, var = "Age", method = "quantile", nbins = 3)
  expect_false(isTRUE(r_cz$breakpointsTable$notes$method$init))
  # dataquality
  r_dq <- audit_get("dataquality")(data = histopathology, vars = c("Age", "Sex"))
  for (n in r_dq$qualitySummary$notes) expect_false(isTRUE(n$init))
  # ProtoBuf round-trip check on venn$summary
  if (requireNamespace("RProtoBuf", quietly = TRUE)) {
    if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore")))
      testthat::local_mocked_bindings(RProtoBuf_new = RProtoBuf::new,
                                      RProtoBuf_serialize = RProtoBuf::serialize,
                                      RProtoBuf_read = RProtoBuf::read, .package = "jmvcore")
    getFromNamespace("initProtoBuf", "jmvcore")()
    pb <- r_vn$summary$asProtoBuf(includeState = TRUE)
    r_vn2 <- audit_get("venn")(
      data = histopathology, var1 = "LVI", var1true = "Present", var2 = "PNI", var2true = "Present",
      var3 = NULL, var3true = NULL, var4 = NULL, var4true = NULL,
      var5 = NULL, var5true = NULL, var6 = NULL, var6true = NULL, var7 = NULL, var7true = NULL
    )
    r_vn2$summary$setNote("levels", NULL)
    r_vn2$summary$fromProtoBuf(pb, oChanges = character(), vChanges = character())
    expect_match(r_vn2$summary$notes$levels$note, "LVI = Present", fixed = TRUE)
  }
})

test_that("shared helpers handle uppercase tags in .noticeText() and empty templates in .pasteT()", {
  nt <- get(".noticeText", envir = audit_ns, inherits = FALSE)
  pt <- get(".pasteT", envir = audit_ns, inherits = FALSE)
  expect_identical(nt("<STRONG>Warn:</STRONG> text"), "Warn: text")
  expect_identical(nt("<B>hi</B>"), "hi")
  expect_identical(pt(""), "")
  expect_identical(pt("{x}", x = NULL), "")
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): a table is hidden by the options, or by the type
#   of the variable, never because it is empty or the run is refused; an empty table says why
test_that("checkdata, crosstable and reportcat keep their tables on screen and explain an empty one", {
  for (cls in c("checkdataClass", "crosstableClass", "reportcatClass")) skip_if_not(audit_has(cls))
  quiet <- function(e) utils::capture.output(suppressWarnings(suppressMessages(force(e))))
  make <- function(name, data, ...) {
    a <- audit_get(paste0(name, "Class"))$new(options = do.call(audit_get(paste0(name, "Options"))$new, list(...)), data = data)
    quiet(a$init()); quiet(a$run()); a
  }
  # the same analysis run again with other data or options, as jamovi does
  again <- function(a, data, ...) {
    p <- a$.__enclos_env__$private; p$.data <- data
    v <- list(...); env <- a$options$.__enclos_env__$private$.env
    for (n in names(v)) { opt <- a$options$option(n); opt$value <- v[[n]]; assign(n, v[[n]], envir = env) }
    quiet(p$.run())
  }
  note <- function(table, key) table$notes[[key]]$note

  set.seed(3)
  d <- data.frame(x = c(rnorm(39), 25), ok = rnorm(40), few = c(1, 2, 3, rep(NA, 37)), txt = rep(c("a", "b"), 20))
  a <- make("checkdata", d, var = "x", showOutliers = TRUE)
  out <- a$results$outliers; methods <- a$results$outlierMethodSummary
  expect_equal(out$rowCount, 1)
  expect_error(again(a, d[0, ]))                              # refused: the earlier table stays
  expect_true(out$visible && methods$visible); expect_equal(out$rowCount, 1)
  again(a, d, var = "ok")                                     # nothing flagged
  expect_true(out$visible && methods$visible); expect_equal(out$rowCount, 0)
  expect_match(note(out, "empty"), "No value was flagged", fixed = TRUE)
  again(a, d, var = "few")                                    # too few values for any method
  expect_true(out$visible && methods$visible)
  expect_identical(methods$getCell(rowKey = "iqr", col = "outliers_detected")$value, "")
  for (t in list(out, methods)) expect_match(note(t, "empty"), "this variable has n=3", fixed = TRUE)
  again(a, d, var = "txt")                                    # no outlier method applies to text
  expect_false(out$visible || methods$visible)
  again(a, d, var = "x")                                      # and back
  expect_true(out$visible && methods$visible); expect_equal(out$rowCount, 1)
  expect_null(out$notes$empty); expect_null(methods$notes$empty)
  expect_false(make("checkdata", d, var = "x", showOutliers = FALSE)$results$outliers$visible)

  r <- make("reportcat", d, vars = "txt")
  expect_error(again(r, d, vars = "ok"))
  expect_true(r$results$frequencies$visible)                  # the selection decides, not the refusal
  again(r, d, vars = "txt"); expect_true(r$results$frequencies$visible); expect_gt(r$results$frequencies$rowCount, 0)
  expect_false(make("reportcat", d, vars = NULL)$results$frequencies$visible)
  r <- audit_get("reportcatClass")$new(options = audit_get("reportcatOptions")$new(vars = "txt"), data = d[0, ])
  r$init(); expect_true(r$results$frequencies$visible)        # before the first run already

  shown <- c(arsenal = "arsenalTable", finalfit = "finalfitTable", gtsummary = "gtsummaryTable", nejm = "tangramTable",
             lancet = "tangramTable", hmisc = "tangramTable")
  styled <- paste0("tablestyle", 1:4)
  for (sty in names(shown)) {
    op <- list(vars = "x", sty = sty, showSMD = TRUE, showSummary = TRUE)
    of <- function(...) {
      a <- audit_get("crosstableClass")$new(data = d[0, ], options = do.call(audit_get("crosstableOptions")$new, c(op, list(...))))
      a$init(); a$results
    }
    visible <- function(res) names(Filter(function(i) isTRUE(i$visible), res$items[c(unique(shown), styled, "summary", "smdTable")]))
    expect_identical(visible(of(group = "txt")), c(shown[[sty]], "summary", "smdTable"), label = sty)
    expect_length(visible(of(group = NULL)), 0)               # nothing to show before the group is chosen
    heading <- c(nejm = "NEJM", lancet = "Lancet", hmisc = "Quartile summary")[sty]
    if (!is.na(heading)) {                                    # three styles, one table: the title names the chosen one
      res <- of(group = "txt")
      expect_identical(res$tangramTable$title, sprintf("Cross Table - txt (%s)", heading))
      expect_identical(res$tablestyle4$title, sprintf("Cross Table - txt (%s, styled)", heading))
    }
  }
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the Clinical summary table has its rows from
#   .init(): Total, one per level of a factor, one for any other variable
test_that("crosstable lays out the Clinical summary rows before any row of data is read", {
  skip_if_not(audit_has("crosstableClass"))
  set.seed(5)
  d <- data.frame(arm = factor(rep(c("A", "B"), 30)), grade = factor(sample(c("G1", "G2"), 60, TRUE), levels = c("G1", "G2", "G3")),
                  age = round(rnorm(60, 60, 9)), code = rep(1:3, 20), one = factor("same", levels = c("same", "never")))
  make <- function(data, vars, ...)
    audit_get("crosstableClass")$new(data = data, options = audit_get("crosstableOptions")$new(vars = vars, group = "arm", sty = "finalfit", ...))
  run <- function(a) utils::capture.output(suppressWarnings(suppressMessages(a$run())))
  table_of <- function(a) a$results$finalfitTable
  column <- function(a, col) vapply(seq_len(table_of(a)$rowCount), function(i) paste(table_of(a)$getCell(rowNo = i, col = col)$value), "")

  empty <- make(d[0, ], c("grade", "age")); empty$init()
  expect_identical(column(empty, "label"), c("Total N (%)", "grade", "", "", "age"))
  expect_identical(column(empty, "levels"), c("", "G1", "G2", "G3", "Mean (SD)"))
  keys <- table_of(empty)$rowKeys

  a <- make(d, c("grade", "age")); a$init()
  for (i in 1:2) run(a)                                       # a rerun adds neither rows nor footnotes
  expect_identical(table_of(a)$rowKeys, keys)
  expect_identical(column(a, "label"), c("Total N (%)", "grade", "", "", "age"))
  expect_identical(column(a, "g1")[4], "0 (0.0)")             # a level without cases keeps its row
  expect_length(table_of(a)$getCell(rowNo = 2, col = "p")$footnotes, 1)
  expect_equal(table_of(a)$getCell(rowNo = 5, col = "p")$value, stats::anova(stats::lm(age ~ arm, d))[["Pr(>F)"]][1])

  # Only the values tell that a number is a code, or that a variable cannot be compared.
  b <- make(d, c("one", "code", "age")); b$init()
  expect_identical(column(b, "label"), c("Total N (%)", "one", "", "code", "age"))
  run(b)
  expect_identical(column(b, "label"), c("Total N (%)", "code", "", "", "age"))
  expect_identical(column(b, "levels")[2:4], c("1", "2", "3"))
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): a warning is a native notice or a table note;
#   no panel of these analyses is amber, and teaching text is neutral
test_that("checkdata and reportcat draw no warning-coloured panel and say it in a notice", {
  for (cls in c("checkdataClass", "reportcatClass")) skip_if_not(audit_has(cls))
  amber <- "rgba\\(255, (169|193|202|211)|#ff9800|#ffa500|#ffc107|#ffeaa7|#d2691e"
  html <- function(res) paste(unlist(lapply(res$items, function(i) if (inherits(i, "Html")) i$content)), collapse = "\n")
  check <- audit_get("checkdata")
  for (x in list(c(1, 2, 3, NA), c(5, 5, 5, 5, 5, 5, 5, 9))) {   # too few values; no rule has a usable scale
    r <- check(data = data.frame(x = x), var = "x", showOutliers = TRUE, showCaveats = TRUE)
    expect_no_match(html(r), amber)
    expect_match(audit_native_notice_text(r), "utlier")
    expect_identical(as.character(r$outliers$title), "Outlier Detection")
  }
  expect_match(r$outliers$notes$empty$note, "IQR = 0", fixed = TRUE)

  report <- function(...) audit_get("reportcat")(..., showSummaries = TRUE, showInterpretation = TRUE,
    showReportSentences = TRUE, showAssumptions = TRUE, showAbout = TRUE, styledTable = TRUE)
  d <- data.frame(k = rep("only", 60), k2 = rep("same", 60), id = sprintf("P%02d", rep(1:30, 2)), g = rep(c("a", "b"), 30))
  one <- report(data = d, vars = c("k", "id", "g"))
  expect_no_match(html(one), amber)
  said <- audit_native_notice_text(one)
  expect_match(said, "Variable 'k' has only 1 observed category (60 valid cases)", fixed = TRUE)
  expect_match(said, "Variable 'id' has 30 observed categories", fixed = TRUE)
  expect_no_match(one$assumptions$content, "only 1 observed category", fixed = TRUE)   # said once
  expect_match(audit_native_notice_text(report(data = d, vars = c("k", "k2"))),
               "2 variables have only 1 observed category: k, k2.", fixed = TRUE)
  expect_no_match(audit_native_notice_text(report(data = d, vars = "g")), "observed categor")

  # No summary table at all: the notice says so and promises no simplified one.
  cls <- audit_get("reportcatClass")
  a <- cls$new(options = audit_get("reportcatOptions")$new(vars = "g", styledTable = TRUE), data = d)
  p <- a$.__enclos_env__$private
  for (m in c(".buildCategoricalSummaryTable", ".gtExtras_style_fallback_cat", ".create_simple_cat_summary_table")) {
    unlockBinding(m, p); assign(m, function(...) stop("no renderer"), envir = p)
  }
  a$init(); a$run()
  expect_no_match(html(a$results), amber)
  expect_match(audit_native_notice_text(a), "The styled summary table could not be produced (no renderer). The other results are unaffected.", fixed = TRUE)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): .run() reads as the list of its phases
test_that("checkdata, categorize and crosstable run in phases a reviewer can read", {
  for (name in c("checkdata", "categorize", "crosstable")) {
    if (!audit_has(paste0(name, "Class"))) next
    methods <- Filter(is.function, audit_get(paste0(name, "Class"))$private_methods)
    lines <- vapply(methods, function(f) length(deparse(body(f), width.cutoff = 120L)), 1L)
    expect_lt(lines[[".run"]], 200L, label = paste(name, "lines in .run()"))
  }
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): counts belong in a native Table, laid out before the run
test_that("dataquality lists type and missing-value counts in a Table, not in an HTML list", {
  quiet <- function(expr) utils::capture.output(suppressWarnings(suppressMessages(expr)))
  skip_if_not(audit_has("dataqualityClass"))
  d <- data.frame(id = sprintf("P%02d", 1:40), age = c(rep(NA, 12), 1:28), g = factor(rep(c("a", "b"), 20)),
                  ok = rep(c(TRUE, FALSE), 20), day = as.Date("2024-01-01") + 1:40)
  make <- function(data, ...) audit_get("dataqualityClass")$new(data = data, options = audit_get("dataqualityOptions")$new(
    vars = names(d), missing_threshold_visual = 20, ...))
  on <- list(plot_data_overview = TRUE, plot_missing_patterns = TRUE, plot_data_types = TRUE)
  a <- do.call(make, c(list(d[0, ]), on)); a$init()                                 # what jamovi shows before the run
  vc <- a$results$visualCounts
  keys <- unlist(vc$rowKeys)
  expect_length(keys, 5 + 2 + 5)
  expect_true(all(vapply(keys, function(k) identical(vc$getCell(rowKey = k, col = "count")$value, ""), NA)))
  a <- do.call(make, c(list(d), on)); a$init(); quiet(a$run()); quiet(a$run())
  vc <- a$results$visualCounts
  expect_true(vc$visible)
  expect_identical(unlist(vc$rowKeys), keys)
  count <- function(k) vc$getCell(rowKey = k, col = "count")$value
  expect_equal(vapply(keys, count, 1), c(class_character = 1, class_Date = 1, class_factor = 1, class_integer = 1,
    class_logical = 1, above_threshold = 1, total_missing = 12, character = 1, numeric = 1, factor = 1, datetime = 1,
    logical = 1)[keys])
  expect_match(vc$getCell(rowKey = "above_threshold", col = "measure")$value, "above 20%", fixed = TRUE)
  html <- a$results$text$content
  expect_no_match(html, "variables: [0-9]|Total missing values|[0-9]+ variables?</li>")
  one <- make(d, plot_data_overview = FALSE, plot_missing_patterns = TRUE, plot_data_types = FALSE); one$init()
  expect_identical(unlist(one$results$visualCounts$rowKeys), c("above_threshold", "total_missing"))
  none <- make(d, plot_data_overview = FALSE, plot_missing_patterns = FALSE, plot_data_types = FALSE); none$init()
  expect_false(none$results$visualCounts$visible)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the benchmark is a row of the native Table, the sampling note its footnote
test_that("outlierdetection keeps the exclusion figures in the table and the prose free of them", {
  quiet <- function(expr) utils::capture.output(suppressWarnings(suppressMessages(expr)))
  skip_if_not(audit_has("outlierdetectionClass"))
  set.seed(4)
  d <- data.frame(x = c(stats::rnorm(1200), 12), y = c(stats::rnorm(1200), -11))
  run <- function(...) {
    a <- audit_get("outlierdetectionClass")$new(data = d, options = audit_get("outlierdetectionOptions")$new(
      vars = c("x", "y"), show_exclusion_summary = TRUE, ...))
    a$init(); before <- unlist(a$results$exclusion_summary$rowKeys)
    quiet(a$run()); quiet(a$run())
    expect_identical(unlist(a$results$exclusion_summary$rowKeys), before)
    a
  }
  pct <- function(a) a$results$exclusion_summary$getCell(rowKey = "expected", col = "pct")$value
  z <- run(method_category = "univariate", univariate_methods = "zscore", zscore_threshold = 3)
  expect_equal(pct(z), 1 - (1 - 2 * stats::pnorm(-3))^2)
  expect_match(z$results$exclusion_summary$getCell(rowKey = "expected", col = "details")$value, "Z = 3", fixed = TRUE)
  m <- run(method_category = "multivariate", multivariate_methods = "mahalanobis")
  expect_equal(pct(m), 0.001)
  s <- run(method_category = "composite", sampleThreshold = 1000, sampleSize = 500)
  expect_false("expected" %in% unlist(s$results$exclusion_summary$rowKeys))
  expect_match(s$results$exclusion_summary$notes$sampling$note, "500 sampled observations", fixed = TRUE)
  for (a in list(z, m, s)) {
    html <- a$results$exclusion_recommendations$content
    expect_match(html, "<strong>Observed (vs expected|rate):</strong>")
    expect_no_match(html, "[0-9]% of the observations|sampled observations")
    expect_no_match(html, "rgba\\(255, ?(202|169|193)|#ffc107")
  }
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): a warning is a native notice; Html panels carry no alarm colour
test_that("tableone, dataquality and summarydata warn in notices and not in coloured panels", {
  quiet <- function(expr) utils::capture.output(suppressWarnings(suppressMessages(expr)))
  alarm <- "rgba\\(255, ?[0-9]+, ?[0-9]+|#ffc107|#ff8f00"
  run <- function(name, data, ...) {
    a <- audit_get(paste0(name, "Class"))$new(data = data, options = audit_get(paste0(name, "Options"))$new(...))
    a$init(); quiet(a$run()); a
  }
  if (audit_has("tableoneClass")) {
    d <- data.frame(age = c(rep(NA, 7), 41:61), code = factor(rep(c("a", "b"), 14)))
    a <- run("tableone", d, vars = c("age", "code"), excl = TRUE, showSummary = TRUE, showDataQuality = TRUE)
    notices <- audit_native_notice_text(a)
    for (said in c("Small final sample size (N = 21)", "Moderate missing data in original dataset", "Notable case loss")) {
      expect_match(notices, said, fixed = TRUE)
      expect_no_match(a$results$assumptions$content, said, fixed = TRUE)
    }
    expect_match(a$results$assumptions$content, "beyond the warnings at the top", fixed = TRUE)
    expect_match(a$results$summary$content, "Listwise deletion was applied", fixed = TRUE)
    expect_no_match(a$results$summary$content, alarm)
    coded <- run("tableone", data.frame(score = rep(1:5, 8)), vars = "score", showDataQuality = TRUE)
    expect_match(audit_native_notice_text(coded), "fewer than 10 distinct values: score", fixed = TRUE)
    advice <- coded$results$assumptions$content
    expect_match(advice, "Convert the variable to nominal or ordinal", fixed = TRUE)
    expect_no_match(advice, alarm)
  }
  if (audit_has("dataqualityClass")) {
    a <- run("dataquality", data.frame(m = c(rep(NA, 30), 1:10), k = 1:40), vars = c("m", "k"), check_missing = TRUE,
             plot_data_overview = TRUE, showSummary = TRUE, showRecommendations = TRUE)
    recs <- a$results$recommendations$content
    expect_match(recs, "Listwise deletion (complete-case analysis)", fixed = TRUE)
    for (item in c("recommendations", "summary", "text")) expect_no_match(a$results[[item]]$content, alarm)
  }
  if (audit_has("summarydataClass")) {
    a <- run("summarydata", data.frame(x = c(rep(0, 30), 1:10), y = c(1:39, 500)), vars = c("x", "y"), outliers = TRUE)
    html <- Filter(function(i) inherits(i, "Html") && grepl("Outlier Detection Results", paste(i$content, collapse = ""), fixed = TRUE), a$results$items)
    expect_length(html, 1L)
    expect_no_match(html[[1]]$content, alarm)
    expect_match(audit_native_notice_text(a), "1.5", fixed = TRUE)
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
  for (name in c("alluvial", "vartree")) {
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
  for (name in c("alluvial", "categorize", "crosstable", "tableone", "vartree"))
    expect_true(is.null(title(name, "excl")) || title(name, "excl") == "Missing-value exclusion (NA)", info = name)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the options alone show or hide a plot or table
test_that("a result that cannot be made stays in place with its reason, and comes back filled", {
  needed <- c("alluvial", "vartree", "chisqposttest")
  skip_if_not(all(vapply(paste0(needed, "Class"), audit_has, TRUE)), "analyses not in this package")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  build <- function(name, data, ...) {
    a <- audit_get(paste0(name, "Class"))$new(
      options = audit_get(paste0(name, "Options"))$new(...), data = data)
    quiet(a$init())
    a
  }
  # The same object again after an option change, as in a jamovi session.
  again <- function(a, data, ...) {
    values <- list(...)
    for (key in names(values)) {
      option <- a$options$option(key)
      option$value <- values[[key]]
    }
    a$.__enclos_env__$private$.data <- data
    quiet(a$run())
    a
  }

  # alluvial: the second diagram
  set.seed(4)
  d <- data.frame(g = factor(sample(c("a", "b"), 60, TRUE)), s = factor(sample(c("x", "y"), 60, TRUE)),
                  k = factor(sample(c("p", "q"), 60, TRUE)), cont = seq_len(60) / 7, neg = -1)
  a <- build("alluvial", d, vars = c("g", "s"), condensationvar = "k", engine = "ggalluvial")
  plot2 <- a$results$plot2
  again(a, d)
  expect_true(plot2$visible)
  expect_false(is.null(plot2$state))
  again(a, d, condensationvar = "cont")
  expect_true(plot2$visible)
  expect_null(plot2$state)
  expect_match(audit_native_notice_text(a), "appears continuous, so no condensation plot was drawn", fixed = TRUE)
  again(a, d, condensationvar = "k")
  expect_true(plot2$visible)
  before <- plot2$state
  expect_false(is.null(before))
  expect_error(again(a, d, weight = "neg"))
  expect_true(plot2$visible)
  expect_identical(plot2$state, before)
  expect_false(build("alluvial", d, vars = c("g", "s"))$results$plot2$visible)

  # vartree: the pattern table
  tree <- function(vars) build("vartree", d, vars = vars, pattern = TRUE, ptable = TRUE)
  expect_false(tree(NULL)$results$text2$visible)
  a <- tree(c("g", "s"))
  expect_true(a$results$text2$visible)
  again(a, d)
  patterns <- a$results$text2$rowCount
  expect_gt(patterns, 0)
  none <- d
  none$g[] <- NA
  expect_error(again(a, none, excl = TRUE))
  expect_true(a$results$text2$visible)
  expect_identical(a$results$text2$rowCount, patterns)
  again(a, d, excl = FALSE)
  expect_true(a$results$text2$visible)
  expect_identical(a$results$text2$rowCount, patterns)

  # chisqposttest: the pairwise sub-tables
  q <- data.frame(r = factor(rep(c("A", "B", "C"), each = 100)),
                  yes = factor(rep(rep(c("y", "n"), 3), c(90, 10, 50, 50, 10, 90))),
                  flat = factor(rep(rep(c("y", "n"), 3), 50)))
  chi <- function(...) build("chisqposttest", q, rows = "r", showDetailedTables = TRUE, ...)
  a <- chi(cols = "yes")
  cells <- a$results$pairwiseCells
  expect_true(cells$visible)
  again(a, q)
  filled <- cells$rowCount
  expect_gt(filled, 0)
  expect_null(cells$notes$norows)
  again(a, q, cols = "flat")
  expect_true(cells$visible)
  expect_equal(cells$rowCount, 0)
  expect_match(paste(vapply(cells$notes, function(n) n$note, ""), collapse = " "),
               "No pairwise comparisons were run because the overall test is not significant.", fixed = TRUE)
  again(a, q, cols = "yes")
  expect_true(cells$visible)
  expect_identical(cells$rowCount, filled)
  expect_null(cells$notes$norows)
  expect_false(chi(cols = "yes", posthoc = "none")$results$pairwiseCells$visible)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): a message is a native notice, never an amber or red box
test_that("chi-square post-hoc and Venn messages are notices, once, and no panel is drawn as an alarm", {
  skip_if_not(audit_has("chisqposttestClass") && audit_has("vennClass"), "analyses not in this package")
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  alarm <- "background-color: rgba\\((255, 202, 33|216, 33, 50)"
  notice_of <- function(res, text) {
    notices <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible) &&
                        grepl(text, item$content, fixed = TRUE), res$.__enclos_env__$private$.items)
    expect_length(notices, 1L)
    notices[[1]]
  }
  html <- function(res, id) paste(res[[id]]$content, collapse = " ")
  counts <- function(...) {
    m <- rbind(...)
    k <- expand.grid(r = LETTERS[seq_len(nrow(m))], c = letters[seq_len(ncol(m))])
    k[rep(seq_len(nrow(k)), as.vector(m)), ]
  }
  chi <- function(data, ...) quiet(audit_get("chisqposttest")(data = data, rows = "r", cols = "c",
                                                              showAssumptionsCheck = TRUE, ...))
  strong <- counts(c(90, 10), c(50, 50), c(10, 90))
  many <- data.frame(r = factor(rep(sprintf("L%02d", 1:40), each = 30)), c = factor(rep(c("a", "b", "c"), 400)))
  many$c[many$r %in% sprintf("L%02d", 1:10)] <- "a"
  cases <- list(
    list(chi(strong, posthoc = "none"), "Post-hoc Testing Disabled: You selected 'None'", "INFO"),
    list(chi(counts(c(50, 50), c(50, 50), c(50, 50))), "Post-hoc Testing Not Performed: The overall", "INFO"),
    list(chi(counts(c(90, 10), c(10, 90))), "A 2x2 table has no pairwise sub-comparisons.", "INFO"),
    list(chi(many), "would need more than 500 of them", "WARNING"))
  for (case in cases) {
    notice <- notice_of(case[[1]], case[[2]])
    expect_equal(notice$.__enclos_env__$private$.type, jmvcore::NoticeType[[case[[3]]]], info = case[[2]])
    expect_false(grepl(case[[2]], html(case[[1]], "multipleTestingInfo"), fixed = TRUE), info = case[[2]])
    for (id in c("multipleTestingInfo", "assumptionsCheck"))
      expect_false(grepl(alarm, html(case[[1]], id)), info = paste(id, case[[2]]))
  }
  # Few expected cases: the panel lists the problem without the red box.
  sparse <- chi(counts(c(9, 1, 1), c(1, 9, 1), c(1, 1, 3)))
  expect_match(html(sparse, "assumptionsCheck"), "Review required", fixed = TRUE)
  expect_false(grepl(alarm, html(sparse, "assumptionsCheck")))

  d <- data.frame(a = rep(c("yes", "no"), c(2, 98)), b = rep(c("yes", "no"), 50))
  venn <- function(...) quiet(audit_get("venn")(
    data = d, var1 = "a", var1true = "yes", var2 = "b", var2true = "yes",
    var3true = NULL, var4true = NULL, var5true = NULL, var6true = NULL, var7true = NULL, ...))
  res <- venn(showSetCalculations = TRUE, calculateOverlap = FALSE, calculateDiscern = FALSE, calculateUnite = FALSE,
              clinicalSummary = TRUE)
  notice <- notice_of(res, "No set calculation is currently switched on.")
  expect_equal(notice$.__enclos_env__$private$.type, jmvcore::NoticeType$INFO)
  expect_false(grepl(alarm, html(res, "setCalculations")))
  # The rare-set caution is a notice already; the Clinical Summary does not draw it a second time.
  rare <- "positive in fewer than 5% of the 100 analyzed cases"
  notice_of(res, rare)
  expect_match(html(res, "clinicalSummary"), "100 cases analyzed", fixed = TRUE)
  expect_false(grepl(rare, html(res, "clinicalSummary"), fixed = TRUE))

  # An internal failure is a strong warning, and the panel stays empty.
  a <- audit_get("vennClass")$new(options = audit_get("vennOptions")$new(
    var1 = "a", var1true = "yes", var2 = "b", var2true = "yes", showSetCalculations = TRUE), data = d)
  quiet(a$init())
  own <- a$.__enclos_env__$private
  own$.noticeList <- list()
  own$.generateSetCalculations(stop("broken input"), c("a", "b"), NULL)
  own$.renderNotices()
  notice <- notice_of(a$results, "Set calculations could not be completed.")
  expect_equal(notice$.__enclos_env__$private$.type, jmvcore::NoticeType$STRONG_WARNING)
  expect_match(notice$content, "Technical detail: broken input", fixed = TRUE)
  expect_false(grepl("could not be completed", html(a$results, "setCalculations"), fixed = TRUE))
})

# library-audit 2026-12-29 jjstatsplot [LOW] DONE (same class): a long method is split along its phases
test_that("no method of the alluvial, tree, Venn and post-hoc analyses is longer than 350 lines", {
  for (name in Filter(function(x) audit_has(paste0(x, "Class")), c("alluvial", "vartree", "venn", "chisqposttest"))) {
    lines <- vapply(audit_get(paste0(name, "Class"))$private_methods, function(f) {
      source <- utils::getSrcref(f)
      if (is.null(source)) length(deparse(f)) else sum(nzchar(trimws(sub("^\\s*#.*$", "", as.character(source)))))
    }, 1)
    expect_identical(names(lines)[lines > 350], character(0), info = name)
  }
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): the messages of this panel are notices now, and the
#   panel explains the correction whenever its checkbox shows it
test_that("chisqposttest: the multiple testing panel follows its checkbox and is never empty", {
  big <- as.data.frame(as.table(matrix(c(60, 20, 20, 20, 60, 20, 20, 20, 60), 3, dimnames = list(r = 1:3, c = 1:3))))
  flat <- transform(big, Freq = 30)
  run <- function(d, ...) audit_get("chisqposttest")(data = d, rows = "r", cols = "c", counts = "Freq", ...)$multipleTestingInfo
  expect_false(run(flat)$visible)
  quiet <- run(flat, showEducational = TRUE)                   # overall test not significant
  expect_true(quiet$visible); expect_match(quiet$content, "adjusted for their number", fixed = TRUE)
  expect_false(run(big, posthoc = "none", showEducational = TRUE)$visible)
  expect_false(run(big, posthoc = "none")$visible)
  expect_false(run(big, showEducational = FALSE)$visible)
  shown <- run(big, showEducational = TRUE)
  expect_true(shown$visible); expect_gt(nchar(shown$content), 100)
})

test_that("crosstable finalfit: a variable or group may have the name of a finalfit column", {
  # finalfit adds columns called n, value, prop, col_total ... to its working data.
  # The oracle is the same table for a variable with an ordinary name.
  skip_if_not_installed("finalfit")
  g <- factor(rep(c("a", "b"), 30))
  v <- factor(rep(c("x", "y", "z"), 20))
  tab <- function(var, group) {
    d <- stats::setNames(data.frame(v, g), c(var, group))
    out <- do.call(audit_get("crosstable"), list(data = d, vars = var, group = group, sty = "finalfit"))$finalfitTable$asDF
    rownames(out) <- NULL
    out
  }
  same <- setdiff(names(tab("Stage", "Arm")), "label")
  for (nm in c("n", "N", "value", "prop", "col_total", "row_total", "label", "levels", "Total")) {
    expect_equal(tab(nm, "Arm")[same], tab("Stage", "Arm")[same], info = nm)
    expect_equal(tab("Stage", nm)[same], tab("Stage", "Arm")[same], info = paste("group", nm))
    expect_true(nm %in% tab(nm, "Arm")$label, info = nm)
  }
})

test_that("outlierdetection: a method that cannot run does not stop the others", {
  skip_if_not_installed("performance")
  run <- function(d, ...) audit_get("outlierdetection")(data = d, vars = names(d), show_method_comparison = TRUE, ...)
  notices <- function(res) paste(unlist(lapply(grep("^[.]notice", names(res), value = TRUE),
                                               function(i) res[[i]]$content)), collapse = "\n")
  set.seed(1)
  d <- as.data.frame(matrix(stats::rnorm(60), 20))
  # ICS needs 8 cases and MCD 6 for three variables
  for (n in 4:9) {
    txt <- notices(run(d[seq_len(n), ], method_category = "all"))
    expect_identical(grepl("ICS at least 8", txt, fixed = TRUE), n < 8, info = n)
    expect_identical(grepl("MCD at least 6", txt, fixed = TRUE), n < 6, info = n)
  }
  # the limit for MCD is the one MASS applies to 75 percent of the rows
  for (n in 4:9)
    expect_identical(inherits(try(suppressWarnings(MASS::cov.mcd(d[seq_len(n), ], quantile.used = 0.75 * n)),
                                  silent = TRUE), "try-error"), n < 6, info = n)
  # the default choice, with no more cases than variables
  expect_match(notices(run(d[1:3, ], method_category = "composite")), "Mahalanobis distance at least 4", fixed = TRUE)
  # one chosen method: refused in plain words
  expect_error(run(d[1:5, ], method_category = "multivariate", multivariate_methods = "mcd"),
               "5 complete cases and 3 variables", fixed = TRUE)
  # quartiles that coincide stop MCD only
  d$V1 <- c(rep(0, 19), 1)
  expect_match(notices(run(d, method_category = "all")), "quartiles coincide in: V1. MCD was omitted", fixed = TRUE)
  expect_error(run(d, method_category = "multivariate", multivariate_methods = "mcd"), "quartiles coincide", fixed = TRUE)
})

# library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): rows that follow from the options and the factor
#   levels are laid out in .init(). jamovi gives .init() the variables with their levels and no rows.
audit_layout <- function(name, d, tables, ...) {
  make <- function(data) audit_get(paste0(name, "Class"))$new(
    options = audit_get(paste0(name, "Options"))$new(...), data = data)
  keys <- function(a) lapply(stats::setNames(tables, tables), function(t) unlist(a$results[[t]]$rowKeys))
  before <- make(d[0, , drop = FALSE])
  before$init()
  a <- make(d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  for (t in tables) {
    testthat::expect_gt(length(keys(before)[[t]]), 0L, label = paste(name, t, "rows after .init()"))
    testthat::expect_identical(keys(before)[[t]], keys(a)[[t]], info = paste(name, t))
  }
  a
}
# Every value cell of the row is "" (never NA) and one of its cells carries the footnote.
audit_expect_blank <- function(table, key, labels, note) {
  cells <- lapply(names(table$columns), function(col) table$getCell(rowKey = key, col))
  names(cells) <- names(table$columns)
  values <- lapply(cells[setdiff(names(cells), labels)], function(cell) cell$value)
  testthat::expect_true(all(vapply(values, identical, NA, "")), info = paste(table$name, key))
  testthat::expect_match(unlist(lapply(cells, function(cell) cell$footnotes)), note, fixed = TRUE, all = FALSE)
}

audit_rows_data <- function() {
  set.seed(4)
  n <- 120
  d <- data.frame(age = round(stats::rnorm(n, 50, 12)), size = stats::rexp(n, .2),
                  sex = factor(rep(c("F", "M"), n / 2)),
                  arm = factor(sample(c("A", "B", "C"), n, TRUE), levels = c("A", "Nobody", "B", "C")))
  d$grade <- factor(ifelse(d$arm == "A" & stats::runif(n) < .8, "high", ifelse(stats::runif(n) < .5, "low", "mid")))
  d
}

test_that("summarydata lays out one row per variable, also for a variable without values", {
  d <- audit_rows_data()
  d$none <- NA_real_
  tab <- audit_layout("summarydata", d, "statistics", vars = c("age", "none", "size"))$results$statistics
  expect_identical(unlist(tab$rowKeys), c("age", "none", "size"))
  expect_equal(tab$getCell(rowKey = "size", "mean")$value, mean(d$size))
  audit_expect_blank(tab, "none", "variable", "Every value of this variable is missing.")
})

test_that("benford lays out its digits before the run", {
  d <- data.frame(x = 2^(1:200))
  tab <- audit_layout("benford", d, "digitDistribution", var = "x", digits = 1)$results$digitDistribution
  expect_identical(unlist(tab$rowKeys), 1:9)
  audit_layout("benford", d, "digitDistribution", var = "x", digits = 2)
})

test_that("reportcat lays out the categories of every factor", {
  d <- audit_rows_data()
  d$empty <- factor(rep(NA, nrow(d)), levels = c("u", "v"))
  tab <- audit_layout("reportcat", d, "frequencies", vars = c("arm", "empty", "sex"))$results$frequencies
  expect_length(tab$rowKeys, 4 + 2 + 2)
  for (key in tab$rowKeys[5:6])
    audit_expect_blank(tab, key, c("variable", "level"), "No category was recorded for this variable.")
  expect_equal(sort(suppressWarnings(as.numeric(tab$asDF$rows))[1:4]), sort(as.numeric(table(d$arm))))
})

test_that("chisqposttest lays out its cells; pairwise rows appear only when the comparisons are run", {
  d <- audit_rows_data()
  a <- audit_layout("chisqposttest", d, c("contingencyTable", "residualCells"),
                    rows = "arm", cols = "grade", posthoc = "bonferroni", showResiduals = TRUE,
                    showDetailedTables = TRUE)
  cells <- a$results$contingencyTable
  expect_length(cells$rowKeys, 4 + 1)
  for (j in 1:3) {                                           # the arm nobody is in
    expect_identical(cells$getCell(rowKey = "2", paste0(j, "[observed]"))$value, 0L)
    expect_identical(cells$getCell(rowKey = "2", paste0(j, "[expected]"))$value, "")
    expect_identical(a$results$residualCells$getCell(rowKey = "2", paste0(j, "[residual]"))$value, "")
  }
  for (name in c("contingencyTable", "residualCells"))
    expect_match(a$results[[name]]$notes$empty$note, "without observations.*: Nobody\\.", info = name)
  tab <- a$results$posthocTable$asDF
  expect_equal(nrow(tab), choose(3, 2) + choose(3, 2))       # no row for a comparison that was not made
  expect_false(any(grepl("Nobody", tab$comparison)))
  # User decision 2026-12-31: a test that is not significant leaves no blank pairwise rows, only the reason.
  d$grade <- factor(rep(c("high", "low", "mid"), length.out = nrow(d)))
  d$arm <- factor(rep(c("A", "B", "C"), each = 3, length.out = nrow(d)))
  flat <- audit_layout("chisqposttest", d, "contingencyTable", rows = "arm", cols = "grade",
                       posthoc = "bonferroni", showDetailedTables = TRUE)
  for (name in c("posthocTable", "pairwiseCells")) {
    expect_equal(flat$results[[name]]$rowCount, 0, info = name)
    expect_match(flat$results[[name]]$notes$norows$note, "not significant", info = name)
  }
})

test_that("categorize lays out its bins from the options", {
  d <- audit_rows_data()
  for (args in list(list(method = "quantile", nbins = 5), list(method = "equal", nbins = 3), list(method = "median")))
    do.call(audit_layout, c(list("categorize", d, c("freqTable", "breakpointsTable"), var = "age"), args))
  # tied values leave fewer categories than asked for: the rest are blank
  d$tied <- c(rep(1, 100), 2:21)
  a <- audit_layout("categorize", d, "freqTable", var = "tied", method = "quantile", nbins = 4)
  tab <- a$results$freqTable
  expect_length(tab$rowKeys, 4)
  audit_expect_blank(tab, 4L, character(), "left fewer categories than expected")
})

test_that("agepyramid lays out its data summary", {
  d <- audit_rows_data()
  audit_layout("agepyramid", d, "dataInfo", age = "age", gender = "sex", female = "F", male = "M")
  # exclusions are named when there are some
  d$age[1:3] <- NA
  a <- audit_get("agepyramidClass")$new(data = d, options = audit_get("agepyramidOptions")$new(
    age = "age", gender = "sex", female = "F", male = "M"))
  a$init(); suppressWarnings(a$run())
  expect_gt(a$results$dataInfo$rowCount, 4L)
})

test_that("checkdata lays out the categories of a factor", {
  d <- audit_rows_data()
  tab <- audit_layout("checkdata", d, "duplicates", var = "arm", showDuplicates = TRUE)$results$duplicates
  expect_length(tab$rowKeys, 4)
  expect_equal(tab$getCell(rowNo = 4, "value")$value, "Nobody")
  expect_equal(tab$getCell(rowNo = 4, "count")$value, 0)      # a true count, so 0 and not a blank cell
})

test_that("outlierdetection lays out the compared methods; one that is left out keeps its row", {
  skip_if_not_installed("performance")
  d <- audit_rows_data()
  d$flat <- c(rep(0, 100), 1:20)
  a <- audit_layout("outlierdetection", d, "method_comparison", vars = c("age", "flat"),
                    method_category = "all", show_method_comparison = TRUE)
  tab <- a$results$method_comparison
  notes <- unlist(lapply(tab$rowKeys, function(k) tab$getCell(rowKey = k, names(tab$columns)[1])$footnotes))
  expect_true("This method was left out of the run; a notice above the results says why." %in% notes)
})

test_that("tableone (frequency tables) lays out the categories; an unused one is listed with 0", {
  skip_if_not_installed("janitor")
  d <- audit_rows_data()
  tab <- audit_layout("tableone", d, "frequencyTable", vars = c("sex", "arm"), sty = "t4")$results$frequencyTable
  expect_equal(tab$rowCount, (2L + 1L) + (4L + 1L))
  key <- tab$rowKeys[[5]]
  expect_identical(tab$getCell(rowKey = key, "level")$value, "Nobody")
  expect_equal(tab$getCell(rowKey = key, "n")$value, 0)
  expect_equal(tab$getCell(rowKey = key, "percent")$value, 0)
  expect_equal(tab$getCell(rowKey = tab$rowKeys[[6]], "n")$value, sum(d$arm == "B"))
})

# User decision 2026-12-31: the styled HTML tables are what these two analyses are for. A native Table is added
#   beside a styled one and never replaces it, so both must be there and hold the same values.
audit_styled_cells <- function(item) {
  html <- paste(item$content, collapse = "")
  testthat::expect_match(html, "<table", fixed = TRUE, info = item$name)
  cells <- regmatches(html, gregexpr("(?s)<t[dh][^>]*>.*?</t[dh]>", html, perl = TRUE))[[1]]
  trimws(gsub("&gt;", ">", gsub("&lt;", "<", gsub("<[^>]+>", "", cells), fixed = TRUE), fixed = TRUE))
}

test_that("Cross Tables shows the styled finalfit table and the native table with the same values", {
  skip_if_not_installed("finalfit")
  d <- audit_rows_data()
  d$age[1:5] <- NA
  levels(d$sex) <- c("<F>", "M")
  a <- audit_get("crosstableClass")$new(options = audit_get("crosstableOptions")$new(
    vars = c("sex", "age"), group = "grade", sty = "finalfit", styledTable = TRUE), data = d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  native <- a$results$finalfitTable
  expect_true(native$visible && a$results$tablestyle2$visible)
  cells <- audit_styled_cells(a$results$tablestyle2)
  for (col in c("g1", "g2", "g3", "total"))
    expect_true(all(native$asDF[[col]] %in% cells), info = col)
  expect_true(all(c("<F>", "p", "Total") %in% cells))          # the label is escaped, not dropped
  p <- stats::na.omit(suppressWarnings(as.numeric(native$asDF$p)))
  expect_length(p, 2)
  expect_true(all(ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p)) %in% cells))
  # Another style shows neither.
  a <- audit_get("crosstableClass")$new(options = audit_get("crosstableOptions")$new(
    vars = "sex", group = "grade", sty = "arsenal"), data = d)
  a$init()
  expect_false(a$results$tablestyle2$visible || a$results$finalfitTable$visible)
})

test_that("Table One shows the styled janitor tables and the native table with the same values", {
  skip_if_not_installed("janitor")
  d <- audit_rows_data()
  d$sex[1:6] <- NA
  a <- audit_get("tableoneClass")$new(options = audit_get("tableoneOptions")$new(
    vars = c("sex", "arm"), sty = "t4", styledTable = TRUE), data = d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  native <- a$results$frequencyTable
  expect_true(native$visible && a$results$tablestyle4$visible)
  cells <- audit_styled_cells(a$results$tablestyle4)
  expect_length(cells, 4 * (1 + 4) + 3 * (1 + 5))               # Valid Percent only where values are missing
  df <- native$asDF
  expect_true(all(c(df$level, as.character(df$n), sprintf("%.1f%%", 100 * df$percent)) %in% cells))
  expect_match(a$results$tablestyle4$content, "Frequency Table for 'arm'", fixed = TRUE)
})

# Cross Tables and Table One: every style fills a native table. The styled HTML or printed version is added by
# `styledTable` and must hold the same values, cell by cell.

# The rows of a styled HTML table as text, one character vector per row.
audit_styled_rows <- function(item) {
  html <- gsub("(?s)<style.*?</style>|<(sup|sub)[^>]*>.*?</\\1>", "", as.character(item$content), perl = TRUE)
  rows <- regmatches(html, gregexpr("(?s)<tr.*?</tr>", html, perl = TRUE))[[1]]
  lapply(rows, function(row) {
    cells <- regmatches(row, gregexpr("(?s)<t[dh][^>]*>.*?</t[dh]>", row, perl = TRUE))[[1]]
    cells <- gsub("\\s+", " ", gsub("&nbsp;|\u00a0", " ", gsub("<[^>]+>", " ", cells)))
    trimws(gsub("&amp;", "&", gsub("&gt;", ">", gsub("&lt;", "<", cells))))
  })
}

# A native cell equals the styled one, except where the engine prints NA: a group without recorded values
# is blank, and a single value has no "(NA)" beside it.
audit_same_cell <- function(native, styled) {
  native <- gsub("< (?=[A-Za-z])", "<", native, perl = TRUE)
  native == styled | native == sub(" \\((NA|NaN)\\)", "", styled) |
    (native == "" & grepl("^$|^NA|^NaN|^0(/0)? \\(NA|^0(/0)? \\(NaN", styled))
}

# jamovi writes a missing number (NA or NaN) into a cell as "NaN".
audit_expect_no_nan <- function(table) {
  values <- unlist(lapply(table$columns, function(col) lapply(col$cells, function(cell) cell$value)), recursive = FALSE)
  testthat::expect_false(any(vapply(values, function(v) length(v) == 1L && is.na(v), NA)), info = table$name)
}

audit_same_p <- function(native, styled) {
  if (is.na(native)) return(!grepl("[0-9]", styled))
  styled <- gsub(" |=", "", styled)
  shown <- as.numeric(gsub("[<>]", "", styled))
  digits <- nchar(sub("^[^.]*\\.?", "", styled))
  if (startsWith(styled, "<")) native < shown
  else if (startsWith(styled, ">")) native > shown
  else abs(native - shown) <= 0.5 * 10^-digits + 1e-9
}

audit_edge_data <- function() {
  set.seed(3)
  d <- data.frame(
    g = factor(rep(c("A", "\u0130zmir", "<z"), each = 14), levels = c("A", "\u0130zmir", "<z", "none")),
    x = c(stats::rnorm(28), 1.2, rep(NA, 13)),                                  # one value in the last group
    q = factor(sample(c("<5", "YANLI\u015e", NA), 42, TRUE), levels = c("<5", "YANLI\u015e", "empty")),
    yn = factor(sample(c("no", "yes"), 42, TRUE)),
    n5 = sample(1:3, 42, TRUE),
    one = factor(rep("k", 42)),
    late = c(stats::rnorm(28), rep(NA, 14)))                                    # no value in the last group
  names(d)[3:4] <- c("\u015eiddet (%) [q]", "A+B {x}")
  d
}

audit_histopathology <- function() {
  env <- new.env()
  utils::data("histopathology", package = audit_pkg, envir = env)
  as.data.frame(env$histopathology)
}

audit_crosstable <- function(d, ...) {
  a <- audit_get("crosstableClass")$new(options = audit_get("crosstableOptions")$new(...), data = d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  a
}

audit_native_items <- c(arsenal = "arsenalTable", finalfit = "finalfitTable", gtsummary = "gtsummaryTable",
                        nejm = "tangramTable", lancet = "tangramTable", hmisc = "tangramTable")
audit_styled_items <- c(arsenal = "tablestyle1", finalfit = "tablestyle2", gtsummary = "tablestyle3",
                        nejm = "tablestyle4", lancet = "tablestyle4", hmisc = "tablestyle4")

# Compares every cell of a native Cross Tables table with the styled version; returns the number of rows.
audit_compare_crosstable <- function(d, sty, vars, group, ...) {
  a <- audit_crosstable(d, vars = vars, group = group, sty = sty, styledTable = TRUE, ...)
  table <- a$results[[audit_native_items[[sty]]]]
  styled <- audit_styled_rows(a$results[[audit_styled_items[[sty]]]])
  info <- function(i) paste(sty, vars[i], ...)
  df <- table$asDF
  for (nm in names(df)) if (is.character(df[[nm]])) df[[nm]][is.na(df[[nm]])] <- ""
  shown <- names(Filter(function(col) isTRUE(col$visible), table$columns))
  groups <- grep("^g[0-9]+$", shown, value = TRUE)
  testthat::expect_identical(gsub("< ", "<", vapply(groups, function(g) table$getColumn(g)$title, ""), fixed = TRUE),
                             stats::setNames(levels(droplevels(d[[group]])), groups), info = sty)
  # the group sizes
  testthat::expect_match(paste(df[1, groups], collapse = " "), paste(table(droplevels(d[[group]])), collapse = ".*"))
  at <- cumsum(df$label != "")
  if (sty == "finalfit") vars <- vars[vapply(d[vars], function(x) length(unique(stats::na.omit(x))) > 1L, NA)]
  testthat::expect_identical(gsub("< ", "<", df$label[df$label != ""][-1L]), vars, info = sty)
  label <- vapply(styled, function(r) if (length(r)) r[1] else "", "")
  start <- vapply(vars, function(v) which(label == v | startsWith(label, paste0(v, " : ")))[1L], 1L)
  testthat::expect_false(anyNA(start), info = sty)
  compared <- 0L
  for (k in seq_along(vars)) {
    end <- if (k < length(vars)) start[k + 1L] - 1L else length(styled)
    block <- styled[start[k]:end]
    if (sty == "finalfit") for (i in seq_along(block)[-1L]) if (length(block[[i]]) == length(block[[1]])) block[[i]][1L] <- ""
    names_in <- vapply(block, function(r) if (sty == "finalfit") r[2L] else r[1L], "")
    rows <- which(at == k + 1L)
    for (i in rows) {
      level <- gsub("< (?=[A-Za-z])", "<", df$levels[i], perl = TRUE)
      hit <- which(names_in == level)[1L]
      # the statistic, or the single level, stands on the heading row
      if (is.na(hit)) hit <- 1L
      r <- block[[hit]]
      cells <- switch(sty, arsenal = r[seq_along(groups) + 1L], finalfit = r[seq_along(groups) + 2L],
                      gtsummary = r[seq_along(groups) + 3L],
                      gsub(" */ *", "/", r[seq_along(groups) + 2L]))
      native <- unlist(df[i, groups], use.names = FALSE)
      if (audit_native_items[[sty]] == "tangramTable")                          # a fraction and quartiles in one cell
        native <- if (grepl("/ median /", df$levels[i], fixed = TRUE)) gsub(" / ", " ", native, fixed = TRUE)
                  else sub("\\((.*)\\)", "\\1", native)
      testthat::expect_true(all(audit_same_cell(native, cells)),
                            info = paste(info(k), level, paste(native, collapse = "|"), paste(cells, collapse = "|")))
      if ("total" %in% shown) {
        total <- switch(sty, gtsummary = r[3L], r[length(groups) + if (sty == "finalfit") 3L else 2L])
        testthat::expect_true(audit_same_cell(df$total[i], total), info = paste(info(k), level, df$total[i], total))
      }
      if (i == rows[1L]) {
        head <- block[[1L]]
        p <- switch(sty, arsenal = , finalfit = head[length(head)], gtsummary = head[length(groups) + 4L],
                    sub(".*P ?= ?([0-9.]+).*", "\\1", head[length(head)]))
        testthat::expect_true(audit_same_p(df$p[i], p), info = paste(info(k), df$p[i], p))
        if ("q" %in% shown) testthat::expect_true(audit_same_p(df$q[i], head[length(groups) + 5L]), info = info(k))
        if ("n" %in% shown) testthat::expect_equal(df$n[i], sum(!is.na(d[[vars[k]]]) & !is.na(d[[group]])), info = info(k))
        if (audit_native_items[[sty]] == "tangramTable" && !is.na(df$statistic[i]))
          testthat::expect_match(head[length(head)], sprintf("%.2f", df$statistic[i]), fixed = TRUE, info = info(k))
      }
      compared <- compared + 1L
    }
  }
  audit_expect_no_nan(table)
  testthat::expect_false(any(grepl("\\bNA\\b|NaN", unlist(df[-1L, c(groups, intersect("total", shown))]))), info = sty)
  compared
}

test_that("each Cross Tables style shows in its table what its styled version shows", {
  skip_if_not(audit_has("crosstableClass"))
  for (pkg in c("arsenal", "finalfit", "gtsummary", "tangram")) skip_if_not_installed(pkg)
  h <- audit_histopathology()
  h$Group <- factor(h$Group)
  edge <- audit_edge_data()
  for (sty in names(audit_native_items)) {
    n <- audit_compare_crosstable(h, sty, c("Age", "Sex", "Grade_Level", "LVI", "OverallTime", "Death"), "Group")
    expect_gt(n, 7)
    n <- audit_compare_crosstable(edge, sty, setdiff(names(edge), "g"), "g")
    expect_gt(n, 7)
  }
  for (sty in c("arsenal", "finalfit", "gtsummary"))
    audit_compare_crosstable(edge, sty, setdiff(names(edge), "g"), "g", cont = "median", pcat = "fisher")
  for (adjust in c("BH", "BY", "holm", "bonferroni"))
    audit_compare_crosstable(h, "gtsummary", c("Age", "Sex", "Grade_Level"), "Group", p_adjust = adjust)
})

test_that("the Cross Tables tables agree with base R", {
  skip_if_not(audit_has("crosstableClass"))
  h <- audit_histopathology()
  h$Group <- factor(h$Group)
  p <- function(sty, ...) stats::na.omit(audit_crosstable(h, vars = c("Age", "LVI"), group = "Group", sty = sty, ...)$
                                           results[[audit_native_items[[sty]]]]$asDF$p)
  chi <- suppressWarnings(stats::chisq.test(h$LVI, h$Group, correct = FALSE)$p.value)
  aov_p <- stats::anova(stats::lm(Age ~ Group, h))$`Pr(>F)`[1]
  rank_p <- stats::anova(stats::lm(rank(Age) ~ Group, h[!is.na(h$Age) & !is.na(h$Group), ]))$`Pr(>F)`[1]
  wilcoxon <- suppressWarnings(stats::wilcox.test(Age ~ Group, h)$p.value)
  expect_equal(as.numeric(p("arsenal")), c(aov_p, chi))
  yates <- suppressWarnings(stats::chisq.test(h$LVI, h$Group)$p.value)          # that style applies the correction
  expect_equal(as.numeric(p("finalfit")), c(aov_p, yates))
  expect_equal(as.numeric(p("gtsummary")), c(wilcoxon, chi))
  expect_equal(as.numeric(p("nejm")), c(rank_p, chi))
  q <- audit_crosstable(h, vars = c("Age", "LVI"), group = "Group", p_adjust = "BH")$results$gtsummaryTable$asDF$q
  expect_equal(as.numeric(stats::na.omit(q)), stats::p.adjust(c(wilcoxon, chi), "BH"))
})

test_that("a Cross Tables cell without a value is blank and says why; a test is named beside its p", {
  skip_if_not(audit_has("crosstableClass"))
  d <- audit_edge_data()
  for (sty in c("arsenal", "finalfit", "gtsummary", "nejm")) {
    table <- audit_crosstable(d, vars = c("x", "one", "late"), group = "g", sty = sty)$results[[audit_native_items[[sty]]]]
    at <- match(c("x", "one", "late"), table$asDF$label)
    cell <- function(row, col) table$getCell(rowNo = row, col = col)
    expect_identical(cell(at[3], "g3")$value, "", info = sty)
    expect_match(cell(at[3], "g3")$footnotes, "no recorded value in this group", info = sty)
    if (sty == "finalfit") {
      expect_true(is.na(at[2]))                                 # that style leaves out a variable with one category
    } else {
      expect_identical(cell(at[2], "p")$value, "", info = sty)
      expect_match(cell(at[2], "p")$footnotes, "could not be computed", info = sty)
    }
    if (sty != "nejm") expect_match(cell(at[1], "g3")$footnotes, "standard deviation cannot be computed", info = sty)
    expect_length(cell(at[1], "p")$footnotes, 1L)
  }
})

test_that("Cross Tables lays out its rows before the run and keeps them on a second one", {
  skip_if_not(audit_has("crosstableClass"))
  set.seed(8)
  d <- data.frame(arm = factor(rep(c("A", "B"), 30)), age = round(stats::rnorm(60, 60, 9)),
                  grade = factor(sample(c("G1", "G2"), 60, TRUE), levels = c("G1", "G2", "G3")))
  for (sty in names(audit_native_items)) for (cont in c("mean", "median")) {
    item <- audit_native_items[[sty]]
    a <- audit_layout("crosstable", d, item, vars = c("age", "grade"), group = "arm", sty = sty, cont = cont)
    state <- function() lapply(a$results[[item]]$columns, function(col)
      lapply(col$cells, function(cell) list(cell$value, cell$footnotes)))
    first <- state()
    suppressWarnings(suppressMessages(a$.__enclos_env__$private$.run()))
    expect_identical(state(), first, info = sty)
  }
})

test_that("the styled version of a table is made only when it is asked for", {
  d <- audit_edge_data()
  makers <- list(crosstable = c(arsenal = ".styledArsenal", finalfit = ".styledFinalfit",
                                gtsummary = ".styledGtsummary", nejm = ".styledTangram"),
                 tableone = c(t1 = ".printedStandard", t2 = ".styledPublication",
                              t3 = ".styledComprehensive", t4 = ".styledFrequency"))
  for (name in names(makers)) {
    skip_if_not(audit_has(paste0(name, "Class")))
    expect_false(audit_get(paste0(name, "Options"))$new()$styledTable)
    for (sty in names(makers[[name]])) {
      run <- function(on) {
        args <- list(vars = c("x", "one"), sty = sty, styledTable = on)
        if (name == "crosstable") args$group <- "g"
        a <- audit_get(paste0(name, "Class"))$new(
          options = do.call(audit_get(paste0(name, "Options"))$new, args), data = d)
        p <- a$.__enclos_env__$private
        maker <- makers[[name]][[sty]]
        original <- p[[maker]]
        made <- 0L
        unlockBinding(maker, p)
        assign(maker, function(...) { made <<- made + 1L; original(...) }, envir = p)
        suppressWarnings(suppressMessages({ a$init(); a$run() }))
        styled <- a$results$items[paste0("tablestyle", 1:4)]
        list(made = made, visible = sum(vapply(styled, function(i) isTRUE(i$visible), NA)),
             text = paste(gsub("<[^>]*>|\\s", "", vapply(styled, function(i) as.character(i$content), "")), collapse = ""),
             tables = lapply(Filter(function(i) inherits(i, "Table") && i$rowCount > 0, a$results$items), function(i)
               list(i$asDF, i$notes)))
      }
      off <- run(FALSE)
      expect_identical(off[c("made", "visible", "text")], list(made = 0L, visible = 0L, text = ""), info = paste(name, sty))
      on <- run(TRUE)
      expect_gt(on$made, 0L)
      expect_gt(length(off$tables), 0L)
      expect_identical(on$tables, off$tables, info = paste(name, sty))        # the jamovi table does not depend on the box
      expect_identical(on$visible, 1L, info = paste(name, sty))
      expect_true(nzchar(on$text), info = paste(name, sty))
    }
  }
})

# The native Table One rows as text, and what the styled version prints for the same rows.
audit_compare_tableone <- function(d, sty, vars, ...) {
  item <- c(t1 = "standardTable", t2 = "publicationTable", t3 = "comprehensiveTable")[[sty]]
  a <- audit_get("tableoneClass")$new(options = audit_get("tableoneOptions")$new(
    vars = vars, sty = sty, styledTable = TRUE, ...), data = d)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  table <- a$results[[item]]
  df <- table$asDF
  plain <- function(x) gsub("< (?=[A-Za-z])", "<", ifelse(is.na(x), "", x), perl = TRUE)
  expect_identical(plain(df$overall[1]), as.character(nrow(d)), info = sty)
  df <- df[-1, ]
  expect_identical(plain(unique(df$variable)), vars, info = sty)
  # the missing values come from the data, once per variable, on its first row
  first <- !duplicated(df$variable)
  missing <- vapply(vars, function(v) sum(is.na(d[[v]])), 1L, USE.NAMES = FALSE)
  expect_equal(df$missing[first], missing, info = sty)
  expect_equal(df$missingPercent[first], missing / nrow(d), info = sty)
  expect_true(all(is.na(df$missing[!first])), info = sty)
  if (sty == "t1") {
    lines <- strsplit(a$results$tablestyle1$content, "\n", fixed = TRUE)[[1]]
    lines <- lines[seq_len(which(!nzchar(trimws(lines)))[-1][1] - 1L)]
    values <- unlist(regmatches(lines, gregexpr("(?<![\\w.])-?[0-9.]+ [(\\[][^])]*[])]", lines, perl = TRUE)))
    printed <- as.numeric(sub(".*\\s([0-9.]+)\\s*$", "\\1", grep("\\s[0-9]+\\.[0-9]\\s*$", lines, value = TRUE)))
    expect_equal(printed, round(100 * missing / nrow(d) + 1e-9, 1), info = sty)
    values <- chartr("[]", "()", values)
  } else {
    rows <- Filter(function(r) length(r) == 2L && nzchar(r[2]), audit_styled_rows(a$results[[paste0("tablestyle", substring(sty, 2))]]))
    rows <- rows[!grepl("^Characteristic|N ?= ?[0-9]", vapply(rows, paste, "", collapse = " "))]
    label <- vapply(rows, `[`, "", 1L)
    is_missing <- label %in% c("Unknown", "N-Miss")
    expect_equal(as.integer(vapply(rows[is_missing], `[`, "", 2L)), missing[missing > 0], info = sty)
    rows <- rows[!is_missing]
    values <- vapply(rows, `[`, "", 2L)
    level <- plain(df$level)
    single <- level == "Median (Q1, Q3)"
    named <- ifelse(single, plain(df$variable), level)
    label <- label[!is_missing]
    # a yes/no variable is "name = level" in the styled version
    expect_true(all(label == named | label == paste(plain(df$variable), "=", level)), info = sty)
  }
  expect_length(values, nrow(df))
  expect_true(all(audit_same_cell(plain(df$overall), values)), info = paste(sty, paste(values, collapse = "|")))
  audit_expect_no_nan(table)
  invisible(a)
}

test_that("each Table One style shows in its table what its styled version shows", {
  skip_if_not(audit_has("tableoneClass"))
  h <- audit_histopathology()
  edge <- audit_edge_data()
  edge$single <- c(5, rep(NA, 41))
  edge$tiny <- stats::rexp(42, 2000)
  vars <- c("Age", "Sex", "Grade_Level", "LVI", "OverallTime", "Death")
  for (sty in c("t1", "t2", "t3")) {
    audit_compare_tableone(h, sty, vars)
    a <- audit_compare_tableone(edge, sty, setdiff(names(edge), "g"))
    if (sty != "t2") {
      table <- a$results[[if (sty == "t1") "standardTable" else "comprehensiveTable"]]
      row <- match("single", table$asDF$variable)
      expect_identical(table$getCell(rowNo = row, "overall")$value, "5.00")
      expect_match(table$getCell(rowNo = row, "overall")$footnotes, "standard deviation cannot be computed")
    }
  }
  audit_compare_tableone(h, "t1", vars, nonnormal = TRUE)
  audit_compare_tableone(edge, "t1", setdiff(names(edge), "g"), nonnormal = TRUE)
  # against base R
  df <- audit_get("tableone")(h, vars = c("Age", "LVI"), sty = "t1", nonnormal = TRUE)$standardTable$asDF
  q <- stats::quantile(h$Age, c(.5, .25, .75), na.rm = TRUE)
  expect_identical(df$overall[2], sprintf("%.2f (%.2f, %.2f)", q[1], q[2], q[3]))
  expect_identical(df$overall[3], sprintf("%d (%.1f)", sum(h$LVI == "Present", na.rm = TRUE),
                                          100 * mean(h$LVI == "Present", na.rm = TRUE)))
})

test_that("Table One names a blank category and never shows a category as markup", {
  skip_if_not(audit_has("tableoneClass"))
  d <- data.frame(g = factor(c("", "<b>x</b>", "y", "y")))
  for (sty in c("t1", "t2", "t3", "t4")) {
    r <- audit_get("tableone")(d, vars = "g", sty = sty)
    table <- r[[c(t1 = "standardTable", t2 = "publicationTable", t3 = "comprehensiveTable", t4 = "frequencyTable")[[sty]]]]
    expect_true("Recorded blank" %in% table$asDF$level, info = sty)
    expect_false(any(grepl("<[A-Za-z/]", table$asDF$level)), info = sty)
  }
})

test_that("Table One lays out its rows before the run and replaces them on a second one", {
  skip_if_not(audit_has("tableoneClass"))
  d <- audit_rows_data()
  d$answer <- factor(rep(c("No", "Yes"), 60))
  for (sty in c("t1", "t2", "t3"))
    audit_layout("tableone", d, c(t1 = "standardTable", t2 = "publicationTable", t3 = "comprehensiveTable")[[sty]],
                 vars = c("age", "sex", "arm", "answer"), sty = sty)
  options <- audit_get("tableoneOptions")$new(vars = c("age", "sex"), sty = "t1", styledTable = TRUE)
  a <- audit_get("tableoneClass")$new(options = options, data = d)
  p <- a$.__enclos_env__$private
  p$.init(); p$.run()
  one <- a$results$standardTable$asDF
  p$.init(); p$.run()
  expect_identical(a$results$standardTable$asDF, one)
  sty <- options$option("sty"); sty$value <- "t3"
  p$.init(); p$.run()
  expect_equal(a$results$standardTable$rowCount, 0)
  expect_equal(a$results$comprehensiveTable$asDF, audit_get("tableone")(d, vars = c("age", "sex"), sty = "t3")$comprehensiveTable$asDF)
  # a refused run leaves the table as it was
  shown <- a$results$comprehensiveTable$asDF
  p$.data <- d[0, ]
  expect_error(p$.run(), "no rows")
  expect_identical(a$results$comprehensiveTable$asDF, shown)
})

test_that("Styled table is the last option, off, under the table style, and no text names an R package", {
  skip_if_not(audit_source_available, "module sources are not available")
  packages <- "arsenal|gtsummary|tangram|finalfit|janitor|kableExtra|Hmisc|'?tableone'? (package|style)|\\(tableone\\)"
  for (name in c("crosstable", "tableone")) {
    a <- read_definition(name, "a")
    # An option added later goes behind it, so that positional arguments keep their place.
    later <- if (identical(name, "crosstable")) "trendTest" else character()
    names_a <- vapply(a$options, function(o) o$name, "")
    at <- match("styledTable", names_a)
    expect_identical(names_a[-seq_len(at)], later)
    expect_identical(a$options[[at]][c("name", "title", "type", "default")],
                     list(name = "styledTable", title = "Styled table", type = "Bool", default = FALSE))
    u <- readLines(file.path(audit_root, "jamovi", paste0(name, ".u.yaml")), warn = FALSE)
    controls <- sub(".*name: ", "", grep("^ +(- )?name: ", u, value = TRUE))
    expect_identical(controls[match("sty", controls) + 1L], "styledTable")
    texts <- unlist(lapply(a$options, function(o) c(o$title, vapply(o$options, function(x) x$title, ""),
                                                    if (is.list(o$description)) o$description$jamovi else o$description)))
    r <- read_definition(name, "r")
    texts <- c(texts, unlist(lapply(r$items, function(i) i$title)))
    code <- parse(file.path(audit_root, "R", paste0(name, ".b.R")), keep.source = TRUE)
    tokens <- utils::getParseData(code)
    dots <- tokens$id[tokens$token == "SYMBOL_FUNCTION_CALL" & tokens$text == "."]
    calls <- tokens$parent[match(tokens$parent[match(dots, tokens$id)], tokens$id)]
    texts <- c(texts, vapply(calls, function(id) utils::getParseText(tokens, id), ""))
    expect_gt(length(texts), 50)
    expect_identical(grep(packages, texts, value = TRUE), character(), info = name)
  }
})

test_that("the data quality panel is made only when it is asked for, and its cautions are shown without it", {
  skip_if_not(audit_has("tableoneClass"))
  # a class whose panel counts how often it is built
  built <- 0L
  counting <- R6::R6Class("counting", inherit = audit_get("tableoneClass"), private = list(
    .buildDataQualityHtml = function(...) {
      built <<- built + 1L
      super$.buildDataQualityHtml(...)
    }))
  run <- function(d, ...) {
    a <- counting$new(options = audit_get("tableoneOptions")$new(vars = names(d), ...), data = d)
    a$init()
    utils::capture.output(suppressWarnings(suppressMessages(a$run())))
    a
  }
  codes <- "Stored as numbers but with fewer than 10 distinct values: stage."
  reading <- c(t1 = "The table treats them as measurements.", t2 = "This table style shows them as categories",
               t3 = "The table treats them as measurements.")
  d <- data.frame(age = 31:70, stage = rep(1:4, 10), trace = (1:40) * 1e-8)
  for (sty in names(reading)) {
    built <- 0L
    off <- run(d, sty = sty)
    expect_false(off$results$assumptions$visible, info = sty)
    expect_true(off$results$assumptions$content %in% c("", "<div></div>"), info = sty)
    expect_identical(built, 0L, info = sty)
    said <- audit_native_notice_text(off)
    expect_match(said, paste(codes, reading[[sty]]), fixed = TRUE, info = sty)
    expect_match(said, "All values are below 0.000001 in size: trace.", fixed = TRUE, info = sty)

    on <- run(d, sty = sty, showDataQuality = TRUE)
    expect_true(on$results$assumptions$visible, info = sty)
    expect_identical(built, 1L, info = sty)
    expect_match(on$results$assumptions$content, "Convert the variable to nominal or ordinal", fixed = TRUE, info = sty)
    expect_identical(audit_native_notice_text(on), said, info = sty)       # the box adds advice, no warning
  }
  # The caution is true of the table: the measurement styles give one row to `stage`, the other one per code.
  expect_match(paste(run(d, sty = "t2")$results$publicationTable$asDF$level, collapse = "|"), "1|2|3|4", fixed = TRUE)
  expect_false(any(run(d, sty = "t1")$results$standardTable$asDF$level %in% as.character(1:4)))

  # Nothing to warn about: a factor, ten distinct values, a short series in a style that keeps numbers.
  for (quiet in list(data.frame(stage = factor(rep(1:4, 10))), data.frame(stage = rep(1:10, 4)), data.frame(stage = rep(1:2, 5))))
    expect_no_match(audit_native_notice_text(run(quiet, sty = "t1")), "Stored as numbers", fixed = TRUE)
  # Frequency tables leave numbers out and say so under the table.
  coded <- data.frame(stage = rep(1:4, 10), arm = factor(rep(c("a", "b"), 20)))
  expect_no_match(audit_native_notice_text(run(coded, sty = "t4")), "Stored as numbers", fixed = TRUE)
  # The all-clear belongs to the panel.
  clear <- data.frame(age = 31:70)
  expect_no_match(audit_native_notice_text(run(clear)), "Data Quality Check", fixed = TRUE)
  expect_match(run(clear, showDataQuality = TRUE)$results$assumptions$content, "Data Quality Check", fixed = TRUE)
})

# chisqposttest: one column per category of the column variable, statistics stacked inside each row
audit_chisq_object <- function(data, ..., rows = "r", cols = "c") {
  a <- audit_get("chisqposttestClass")$new(
    options = audit_get("chisqposttestOptions")$new(rows = rows, cols = cols, ...), data = data)
  suppressWarnings(suppressMessages({ a$init(); a$run() }))
  a
}
audit_chisq_long <- function(m) {
  k <- expand.grid(r = factor(rownames(m), rownames(m)), c = factor(colnames(m), colnames(m)))
  k[rep(seq_len(nrow(k)), as.vector(m)), ]
}
# One statistic of a table without its total row and column, NA for a blank cell
audit_chisq_cells <- function(table, statistic, keys = NULL) {
  if (is.null(keys)) keys <- Filter(function(key) !grepl("total$", key), unlist(table$rowKeys))
  cols <- grep(paste0("^[0-9]+\\[", statistic, "\\]$"), names(table$columns), value = TRUE)
  out <- t(vapply(keys, function(key) vapply(cols, function(col) {
    value <- table$getCell(rowKey = key, col = col)$value
    if (identical(value, "")) NA_real_ else as.numeric(value)
  }, 1), numeric(length(cols))))
  unname(out)
}

test_that("chisqposttest puts the categories of the column variable across the top", {
  skip_if_not(audit_has("chisqposttestClass"))
  m <- function(x, r, c) matrix(x, length(r), byrow = TRUE, dimnames = list(r, c))
  tables <- list(
    m(c(30, 18, 20, 32), c("A", "B"), c("p", "q")),
    m(c(60, 20, 20, 20, 60, 20, 20, 20, 60), LETTERS[1:3], c("x", "y", "z")),
    m(c(10, 20, 30, 40, 25, 40, 30, 20, 10, 25), c("Yes", "No"), paste0("G", 1:5)),
    m(c(9, 1, 1, 1, 9, 1, 1, 1, 3), LETTERS[1:3], c("x", "y", "z")),
    m(c(40, 5, 3, 5, 40, 3, 0, 4, 30), c("<pT2 (n)", "a:b [1]{n}", "Total"), c("\u0130\u015f`", "n", "NA")))
  for (tab in tables) {
    d <- audit_chisq_long(tab)
    ref <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
    counts <- as.data.frame(as.table(tab))
    names(counts) <- c("r", "c", "n")
    runs <- list(audit_chisq_object(d, exp = TRUE, showResiduals = TRUE),
                 audit_chisq_object(counts, counts = "n", exp = TRUE, showResiduals = TRUE))
    for (a in runs) {
      cont <- a$results$contingencyTable
      res <- a$results$residualCells
      expect_equal(audit_chisq_cells(cont, "observed"), unname(tab))
      expect_equal(audit_chisq_cells(cont, "expected"), unname(ref$expected))
      expect_equal(audit_chisq_cells(res, "residual"), unname(ref$stdres))
      expect_equal(audit_chisq_cells(cont, "observed", "total")[1, ], unname(colSums(tab)))
      expect_equal(cont$asDF[["total[observed]"]], c(unname(rowSums(tab)), sum(tab)))
      expect_true(is.integer(cont$getCell(rowKey = "1", "1[observed]")$value))
      titles <- function(t, stat) vapply(t$columns[paste0(seq_len(ncol(tab)), "[", stat, "]")], function(x) x$title, "")
      shown <- sub("^<", "< ", colnames(tab))
      expect_identical(unname(titles(cont, "observed")), shown)
      expect_identical(unname(titles(res, "residual")), shown)
      expect_identical(cont$columns[["1[observed]"]]$superTitle, "c")
      expect_identical(cont$columns$rowLevel$title, "r")
      overall <- a$results$chisqTable$asDF
      expect_equal(overall$value, unname(ref$statistic))
      expect_equal(overall$cramersV, unname(sqrt(ref$statistic / (sum(tab) * (min(dim(tab)) - 1)))))
      # the mark on a cell follows the limit that the note states
      limit <- stats::qnorm(1 - 0.05 / 2 / if (length(tab) == 4) 1 else length(tab))
      marked <- matrix(vapply(seq_along(tab), function(k) "*" %in% res$getCell(
        rowNo = row(tab)[k], paste0(col(tab)[k], "[residual]"))$symbols, TRUE), nrow(tab))
      expect_identical(marked, unname(abs(ref$stdres) > limit))
      expect_match(res$notes$flagged$note, sprintf("%.3f", limit), fixed = TRUE)
    }
  }
  # Without expected counts the statistic is not named.
  plain <- audit_chisq_object(audit_chisq_long(tables[[1]]))$results$contingencyTable
  expect_false(plain$columns[["1[expected]"]]$visible)
  expect_false(plain$columns[["type[observed]"]]$visible)
})

test_that("chisqposttest has its level columns before the run and never translates a category", {
  skip_if_not(audit_has("chisqposttestClass"))
  d <- audit_chisq_long(matrix(c(30, 5, 6, 28, 9, 11), 3, dimnames = list(c("A", "Total", "C"), c("Yes", "No"))))
  options <- audit_with_pseudo(audit_get("chisqposttestOptions")$new(
    rows = "r", cols = "c", showResiduals = TRUE, showDetailedTables = TRUE))
  a <- audit_get("chisqposttestClass")$new(options = options, data = d[0, ])
  a$init()
  for (name in c("contingencyTable", "residualCells", "pairwiseCells")) {
    columns <- a$results[[name]]$columns
    level <- columns[grepl("^[0-9]", names(columns))]
    expect_setequal(vapply(level, function(x) x$title, ""), c("Yes", "No"))
    expect_true(all(vapply(level, function(x) x$superTitle, "") == "c"), info = name)
  }
  expect_identical(unlist(a$results$contingencyTable$rowKeys), c("1", "2", "3", "total"))
  # Another column variable on the same object replaces the columns.
  d$k <- factor(rep(c("u", "v", "w"), length.out = nrow(d)))
  b <- audit_chisq_object(d)
  opt <- b$options$option("cols")
  opt$value <- "k"
  b$.__enclos_env__$private$.data <- d
  suppressWarnings(b$run())
  expect_equal(audit_chisq_cells(b$results$contingencyTable, "observed"),
               unname(unclass(table(d$r, d$k))), ignore_attr = TRUE)
  expect_identical(b$results$contingencyTable$columns[["3[observed]"]]$superTitle, "k")
})

test_that("chisqposttest pairwise table: every comparison equals its own sub-table", {
  skip_if_not(audit_has("chisqposttestClass"))
  tab <- matrix(c(30, 0, 5, 25, 0, 9, 2, 20, 9), 3, byrow = TRUE, dimnames = list(LETTERS[1:3], c("x", "y", "z")))
  a <- audit_chisq_object(audit_chisq_long(tab), showDetailedTables = TRUE)
  table <- a$results$pairwiseCells
  post <- a$results$posthocTable$asDF
  pairs <- c(utils::combn(3, 2, simplify = FALSE), utils::combn(3, 2, simplify = FALSE))
  expect_equal(nrow(post), 6L)
  for (k in seq_along(pairs)) {
    by_row <- k <= 3
    p <- pairs[[k]]
    sub <- if (by_row) tab[p, ] else tab[, p]
    used <- if (by_row) 1:3 else p
    keys <- paste(k, seq_len(nrow(sub)), sep = "/")
    observed <- audit_chisq_cells(table, "observed", keys)
    expect_equal(observed[, used], unname(sub))
    expect_true(all(is.na(observed[, setdiff(1:3, used)])))      # not part of the comparison
    tested <- sub[rowSums(sub) > 0, colSums(sub) > 0]
    expected <- matrix(NA_real_, nrow(sub), ncol(sub))
    ref <- suppressWarnings(stats::chisq.test(tested, correct = FALSE))
    expected[rowSums(sub) > 0, colSums(sub) > 0] <- ref$expected
    expect_equal(audit_chisq_cells(table, "expected", keys)[, used], expected)
    expect_equal(audit_chisq_cells(table, "rowPercent", keys)[, used], unname(sub / rowSums(sub)))
    total <- paste0(k, "/total")
    expect_equal(audit_chisq_cells(table, "observed", total)[, used], unname(colSums(sub)))
    expect_equal(audit_chisq_cells(table, "rowPercent", total)[, used], unname(colSums(sub) / sum(sub)))
    expect_equal(table$getCell(rowKey = total, "total[observed]")$value, sum(sub))
    p_ref <- if (any(ref$expected < 5)) stats::fisher.test(tested)$p.value else ref$p.value
    expect_equal(post$p[k], p_ref)
    expect_equal(post$effect_size[k], unname(sqrt(ref$statistic / sum(tested))))
  }
  expect_match(table$notes$blank$note, "left out of its test", fixed = TRUE)
  expect_match(table$notes$comparison$note, "the others are blank", fixed = TRUE)
  expect_identical(table$columns[["1[rowPercent]"]]$.__enclos_env__$private$.format, "pc")
})

test_that("chisqposttest limits wide tables with a note and counts nobody as 0", {
  skip_if_not(audit_has("chisqposttestClass"))
  d <- expand.grid(r = factor(1:3), c = factor(1:40))
  d$n <- 10L + (as.integer(d$r) == as.integer(d$c)) * 30L
  a <- audit_chisq_object(d, counts = "n", exp = TRUE, showResiduals = TRUE, showDetailedTables = TRUE)
  cont <- a$results$contingencyTable
  expect_equal(dim(audit_chisq_cells(cont, "observed")), c(3L, 25L))
  expect_equal(cont$getCell(rowKey = "1", "total[observed]")$value, 430L)       # all 40 columns
  expect_equal(cont$getCell(rowKey = "1", "total[expected]")$value, 430)
  for (name in c("contingencyTable", "residualCells"))
    expect_match(a$results[[name]]$notes$displayLimit$note, "first 25 of 40 column categories", fixed = TRUE)

  d <- audit_chisq_long(matrix(c(30, 5, 6, 28), 2, dimnames = list(c("A", "B"), c("x", "y"))))
  d$c <- factor(d$c, c("x", "[none]", "y"))
  a <- audit_chisq_object(d, exp = TRUE, showResiduals = TRUE)
  expect_equal(audit_chisq_cells(a$results$contingencyTable, "observed")[, 2], c(0, 0))
  expect_true(all(is.na(audit_chisq_cells(a$results$contingencyTable, "expected")[, 2])))
  expect_match(a$results$residualCells$notes$empty$note, "(none)", fixed = TRUE)
  expect_equal(a$results$chisqTable$asDF$df, 1L)
})

test_that("chisqposttest: the two options without effect are hidden and still accepted", {
  skip_if_not(audit_has("chisqposttestClass"))
  d <- audit_chisq_long(matrix(c(60, 20, 20, 20, 60, 20, 20, 20, 60), 3, dimnames = list(LETTERS[1:3], c("x", "y", "z"))))
  run <- function(...) suppressWarnings(audit_get("chisqposttest")(data = d, rows = "r", cols = "c", ...))
  base <- run()
  old <- run(excl = FALSE, exportResults = TRUE)
  expect_identical(old$chisqTable$asDF, base$chisqTable$asDF)
  expect_identical(audit_native_notice_text(old), audit_native_notice_text(base))
  skip_if_not(audit_source_available)
  hidden <- Filter(function(o) isTRUE(o$hidden), read_definition("chisqposttest", "a")$options)
  expect_setequal(vapply(hidden, `[[`, "", "name"), c("excl", "exportResults"))
  controls <- vapply(collect_named_nodes(read_definition("chisqposttest", "u")$children), `[[`, "", "name")
  expect_false(any(c("excl", "exportResults") %in% controls))
  items <- vapply(read_definition("chisqposttest", "r")$items, `[[`, "", "name")
  expect_false("exportTable" %in% items)
})

test_that("chisqposttest: the state of the results is never told in an Html panel", {
  skip_if_not(audit_has("chisqposttestClass"))
  flat <- audit_chisq_long(matrix(30, 3, 3, dimnames = list(LETTERS[1:3], c("x", "y", "z"))))
  two <- audit_chisq_long(matrix(c(30, 5, 6, 28), 2, dimnames = list(c("A", "B"), c("x", "y"))))
  for (d in list(flat, two)) {
    a <- audit_chisq_object(d, showDetailedTables = TRUE, showEducational = TRUE, showResiduals = TRUE)
    r <- a$results
    shown <- Filter(function(item) inherits(item, "Html") && item$visible && nzchar(trimws(item$content)), r$items)
    expect_setequal(names(shown), c("educationalOverview", "residualsGuidance", "residualsAnalysis",
                                    "multipleTestingInfo", "detailedComparisons"))
    text <- paste(vapply(shown, function(item) paste(item$content, collapse = " "), ""), collapse = " ")
    expect_false(grepl("not statistically significant|not performed|no pairwise|not shown", text, ignore.case = TRUE))
    for (item in shown) expect_false(identical(as.character(item$content), "<div></div>"), info = item$name)
    expect_match(r$pairwiseCells$notes$norows$note, "No pairwise comparisons", fixed = TRUE)
  }
  # Without the checkboxes there is no panel at all.
  plain <- audit_chisq_object(two)$results$items
  expect_length(Filter(function(item) inherits(item, "Html") && item$visible, plain), 0L)
})

test_that("chisqposttest: no method is longer than 250 lines", {
  skip_if_not(audit_has("chisqposttestClass"))
  lines <- vapply(audit_get("chisqposttestClass")$private_methods, function(f) {
    source <- utils::getSrcref(f)
    if (is.null(source)) length(deparse(f)) else length(as.character(source))
  }, 1)
  expect_identical(names(lines)[lines > 250], character(0))
})

# ---- Summary analyses, Benford and Alluvial: native results first, panels on request ----

audit_visible <- function(res) {
  shown <- Filter(function(i) isTRUE(i$visible) && !inherits(i, "Notice"), res$items)
  unname(vapply(shown, function(i) i$name, ""))
}

audit_panel_data <- function() {
  set.seed(5)
  n <- 90
  data.frame(
    age = round(rnorm(n, 60, 12)), tiny = runif(n) / 1e5, const = 3, few = c(1.5, 2, rep(NA, n - 2)),
    cost = round(10^runif(n, 0, 5), 1), w = rep(1:3, 30),
    sex = factor(rep(c("F", "M", "F"), 30)), stage = factor(rep(c("I", "II", NA, NA, "I"), 18))
  )
}

test_that("text and styled panels of the summary, Benford and alluvial analyses appear only on request", {
  d <- audit_panel_data()
  expect_identical(audit_visible(audit_get("summarydata")(data = d, vars = c("age", "cost"))),
                   c("statistics", "distributionPlots"))
  expect_identical(audit_visible(audit_get("reportcat")(data = d, vars = c("sex", "stage"))), "frequencies")
  expect_identical(audit_visible(audit_get("benford")(data = d, var = "cost")),
                   c("summary", "digitDistribution", "binMembership", "plot"))

  s <- audit_get("summarydata")(data = d, vars = "age", distr = TRUE, distribution_plots = FALSE,
                                summary_text = TRUE, styledTable = TRUE)
  expect_identical(audit_visible(s), c("statistics", "distribution", "text", "text1"))
  r <- audit_get("reportcat")(data = d, vars = c("sex", "stage"), showSummaries = TRUE, showInterpretation = TRUE,
                              showReportSentences = TRUE, showAssumptions = TRUE, showAbout = TRUE, styledTable = TRUE)
  expect_identical(audit_visible(r), c("frequencies", "text", "clinicalSummary", "reportSentences", "assumptions",
                                       "text1", "aboutAnalysis"))
  b <- audit_get("benford")(data = d, var = "cost", showReport = TRUE, showDetails = TRUE, showAbout = TRUE,
                            showGuidelines = TRUE)
  for (item in c("reportSentence", "text", "text2", "explanation", "todo"))
    expect_true(nchar(b[[item]]$content) > 40, info = item)

  # a data problem is a banner, whatever the boxes say
  expect_match(audit_native_notice_text(audit_get("reportcat")(data = d, vars = "stage", styledTable = FALSE)),
               "missing data", fixed = TRUE, all = FALSE)
})

test_that("the summary analyses lay out the options, and a setting without effect has no control", {
  skip_if_not(audit_source_available, "package source tree not available")
  for (name in c("summarydata", "reportcat")) {
    options <- vapply(read_definition(name, "a")$options, function(o) o$name, "")
    expect_identical(options[length(options)], "styledTable")
  }
  for (case in list(c("summarydata", "decimal_places"), c("alluvial", "orient"))) {
    option <- Filter(function(o) identical(o$name, case[2]), read_definition(case[1], "a")$options)[[1]]
    expect_true(isTRUE(option$hidden))
    controls <- vapply(collect_named_nodes(read_definition(case[1], "u")), function(n) n$name, "")
    expect_false(case[2] %in% controls)
  }
  # the layout choice stands directly below the variable boxes
  panel <- read_definition("alluvial", "u")$children
  expect_identical(panel[[1]]$type, "VariableSupplier")
  expect_identical(panel[[2]]$children[[1]]$name, "engine")
  # results follow their options
  for (name in c("summarydata", "reportcat", "benford", "alluvial")) {
    file <- file.path(audit_root, "R", paste0(name, ".b.R"))
    hidden <- grep("results\\$[A-Za-z0-9]+\\$setVisible|html\\$setVisible", readLines(file, encoding = "UTF-8"), value = TRUE)
    expect_identical(hidden, character(0), info = name)
    methods <- audit_get(paste0(name, "Class"))
    lines <- vapply(c(methods$private_methods, methods$public_methods), function(f) length(deparse(f)), 1L)
    expect_true(max(lines) <= 300, info = name)
  }
})

test_that("the distribution diagnostics of the continuous summary are a native table", {
  d <- audit_panel_data()
  r <- audit_get("summarydata")(data = d, vars = c("age", "const", "few"), distr = TRUE)
  tab <- r$distribution$asDF
  z <- d$age - mean(d$age)
  sw <- stats::shapiro.test(d$age)
  expect_equal(as.numeric(tab$w[1]), unname(sw$statistic))
  expect_equal(as.numeric(tab$p[1]), sw$p.value)
  expect_equal(as.numeric(tab$skewness[1]), mean(z^3) / mean(z^2)^1.5)
  expect_equal(as.numeric(tab$kurtosis[1]), mean(z^4) / mean(z^2)^2)
  # what cannot be computed is an empty cell with a reason
  for (row in 2:3) {
    cell <- r$distribution$getCell(rowNo = row, "w")
    expect_identical(cell$value, "")
    expect_true(length(cell$footnotes) > 0)
  }
})

test_that("the distribution plots keep bin counts only and take their size from the options", {
  d <- audit_panel_data()
  build <- function(vars) {
    a <- audit_get("summarydataClass")$new(options = audit_get("summarydataOptions")$new(vars = vars), data = d)
    a$init()
    a
  }
  one <- build("age")
  many <- build(c("age", "tiny", "cost", "w"))
  expect_gt(many$results$distributionPlots$height, one$results$distributionPlots$height)
  many$run()
  state <- many$results$distributionPlots$state
  expect_false(is.null(state))
  expect_lt(max(rapply(state, length, how = "unlist")), nrow(d))
  expect_false(any(rapply(state, function(x) is.numeric(x) && length(x) == nrow(d) && all(x == d$age), how = "unlist")))
  # no state, no picture and no error
  p <- one$.__enclos_env__$private
  render <- p[[one$results$distributionPlots$.__enclos_env__$private$.renderFun]]
  expect_false(isTRUE(render(one$results$distributionPlots, ggtheme = ggplot2::theme_bw(), theme = list())))
})

test_that("the summary sentences choose their precision from the data", {
  d <- audit_panel_data()
  run <- function(...) audit_get("summarydata")(data = d, vars = c("age", "tiny"), summary_text = TRUE, ...)
  text <- run()$text$content
  expect_identical(run(decimal_places = 5)$text$content, text)
  expect_match(text, sprintf("%.1f", mean(d$age)), fixed = TRUE)
  expect_no_match(text, "Mean 0\\.0+ ")
})

test_that("the Benford table carries every statistic of the text output", {
  d <- audit_panel_data()
  r <- audit_get("benford")(data = d, var = "cost", showDetails = TRUE)
  tab <- r$summary$asDF
  cells <- paste(c(tab$value, tab$interpretation), collapse = " | ")
  l2 <- trimws(regmatches(r$text$content, regexpr("[0-9.]+ \\(p = [0-9.]+\\)\\s*$", r$text$content)))
  expect_length(l2, 1L)
  expect_match(cells, sub(" .*", "", l2), fixed = TRUE)
  expect_match(cells, sub(".*p = ([0-9.]+)\\).*", "\\1", l2), fixed = TRUE)
  expect_match(cells, "a range ratio of", fixed = TRUE)
  expect_equal(as.integer(tab$value[1]), sum(d$cost > 0))
})

test_that("Flow direction decides in jamovi while orient = \"horr\" keeps its picture in R scripts", {
  d <- audit_panel_data()
  build <- function(from_jamovi, ...) {
    a <- audit_get("alluvialClass")$new(
      options = audit_get("alluvialOptions")$new(vars = c("sex", "stage"), orient = "horr", ...), data = d)
    a$init()
    # jmvcore clears this flag when jamovi hands over the data
    if (from_jamovi) a$.__enclos_env__$private$.dataProvided <- FALSE
    a$.__enclos_env__$private$.run()
    a
  }
  jamovi <- build(TRUE)
  script <- build(FALSE)
  expect_identical(jamovi$.__enclos_env__$private$.legacyOrient(), "vert")
  expect_identical(script$.__enclos_env__$private$.legacyOrient(), "horr")
  expect_match(audit_native_notice_text(jamovi), "Set it to 'Top to Bottom'", fixed = TRUE)
  expect_match(audit_native_notice_text(script), "flowDirection = \"top_bottom\"", fixed = TRUE)
  # a chosen direction needs no word about the old setting
  expect_no_match(audit_native_notice_text(build(TRUE, flowDirection = "bottom_top")), "Plot orientation")
  # the syntax draws what jamovi draws
  option <- jamovi$options$option("orient")
  expect_identical(jamovi$.__enclos_env__$private$.sourcifyOption(option), "")
  expect_match(script$.__enclos_env__$private$.sourcifyOption(option), "horr", fixed = TRUE)
})

test_that("no alluvial text names an R package, and the unweighted flow table has no weight cells", {
  d <- audit_panel_data()
  r <- audit_get("alluvial")(data = d, vars = c("sex", "stage"), engine = "easyalluvial", weight = "w",
                             fillGgalluvial = "stage", showFlowTable = TRUE)
  expect_false(isTRUE(r$flowTable$getColumn("w")$visible))
  expect_identical(r$flowTable$getCell(rowNo = 1, "w")$value, "")
  expect_no_match(audit_native_notice_text(r), "alluvial engine|GG Alluvial|Easy Alluvial")
  w <- audit_get("alluvial")(data = d, vars = c("sex", "stage"), engine = "ggalluvial", weight = "w", showFlowTable = TRUE)
  expect_true(isTRUE(w$flowTable$getColumn("w")$visible))
  expect_identical(w$flowTable$getColumn("n")$title, "Rows")
  expect_equal(sum(w$flowTable$asDF$w), sum(d$w))

  skip_if_not(audit_source_available, "package source tree not available")
  shown <- character()
  visit <- function(x) if (is.list(x)) for (k in seq_along(x)) {
    if (isTRUE(names(x)[k] %in% c("title", "label", "jamovi")) && is.character(x[[k]])) shown <<- c(shown, x[[k]])
    visit(x[[k]])
  }
  for (kind in c("a", "r", "u")) visit(read_definition("alluvial", kind))
  walk <- function(e) if (is.call(e)) {
    if (identical(e[[1]], as.name(".")) && is.character(e[[2]])) shown <<- c(shown, e[[2]])
    for (x in as.list(e)) if (!missing(x)) walk(x)
  }
  for (f in audit_get("alluvialClass")$private_methods) walk(body(f))
  expect_gt(length(shown), 100L)
  expect_identical(grep("easyalluvial|ggalluvial|GG Alluvial|Easy Alluvial|[Pp]lot engine", shown, value = TRUE), character(0))
})

test_that("cautions that a panel used to carry are shown with default options", {
  set.seed(1)
  far <- audit_get("summarydata")(data = data.frame(creat = c(rnorm(500, 1, 0.15), 999)), vars = "creat")
  expect_match(audit_native_notice_text(far), "sentinel codes such as 999", fixed = TRUE)

  set.seed(2)
  b <- audit_get("benford")(data = data.frame(x = 10^runif(500, 0, 4)), var = "x", digits = 2)
  expect_match(b$summary$notes$reading$note, "not evidence the data are free of errors", fixed = TRUE)
  expect_match(b$summary$notes$reading$note, "switch to 1-digit analysis", fixed = TRUE)

  d <- data.frame(g = factor(c("A", "B", "B", NA)))
  attr(d, "jmv-weights") <- c(1, 0, 0, 0)
  r <- audit_get("reportcat")(data = d, vars = "g")
  expect_match(r$frequencies$notes$unweighted$note, "in a selected variable: 1.", fixed = TRUE)
  attr(d, "jmv-weights") <- c(1, 1, 1, 1)
  expect_null(audit_get("reportcat")(data = d, vars = "g")$frequencies$notes$unweighted)
})

# vartree's pattern columns follow from the options; they used to be added while the analysis ran.
test_that("vartree lays out the pattern columns before the run and gives the percentage as a proportion", {
  skip_if(!exists("vartreeClass"))
  skip_if_not_installed("vtree")
  set.seed(1)
  two <- function(a, b) factor(sample(c(a, b), 60, TRUE))
  d <- data.frame(`Grade (I/II)` = two("I", "II"), n = two("x", "y"), pct = two("u", "v"), h = two("p", "q"),
                  age = rnorm(60, 60, 9), check.names = FALSE)
  make <- function(data) {
    a <- vartreeClass$new(data = data, options = vartreeOptions$new(vars = c("Grade (I/II)", "n", "pct"), pattern = TRUE,
      ptable = TRUE, pct = TRUE, percvar = "h", percvarLevel = "p", summaryvar = "age"))
    a$init()
    a
  }
  columns <- function(a) lapply(Filter(function(x) x$visible, a$results$text2$columns), function(x) c(x$name, x$title, x$type))
  laid_out <- columns(make(d[0, ]))
  expect_identical(unname(vapply(laid_out, `[`, "", 2)), c("N", "Percent", "Grade (I/II)", "n", "pct", "h=p", "age"))
  a <- make(d)
  suppressWarnings(suppressMessages(a$run()))
  expect_identical(columns(a), laid_out)
  shown <- a$results$text2$asDF
  expect_equal(shown[[2]], shown[[1]] / 60)
  expect_identical(a$results$text2$getColumn("pct")$format, "pc")
})

# "No outliers", "too few values" and "not numeric" were coloured HTML panels next to the empty table.
test_that("checkdata reports the state of the outlier screening in table notes and notices", {
  skip_if(!exists("checkdataClass"))
  d <- data.frame(x = 1:40, few = c(1:3, rep(NA, 37)), g = factor(rep(c("a", "b"), 20)))
  run <- function(var) {
    a <- checkdataClass$new(options = checkdataOptions$new(var = var, showOutliers = TRUE), data = d)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a$results
  }
  notices <- function(r) unlist(lapply(r$items, function(x) if (inherits(x, "Notice") && x$visible) x$content))
  expect_match(run("x")$outliers$notes$empty$note, "^No value was flagged")
  expect_match(run("few")$outliers$notes$empty$note, "n=3. No outlier screening was performed", fixed = TRUE)
  expect_true(any(grepl("numeric variables only", notices(run("g")))))
  for (var in names(d)) {
    r <- run(var)
    expect_false(r$noOutliers$visible, info = var)
    expect_false(grepl("<div style|background-color", r$noOutliers$content), info = var)
  }
})

# library-audit 2027-01-01 jsurvival [MEDIUM] DONE (same class): the options decide the columns of the
# flagged-observations table, so .init() adds them and the run keeps them.
test_that("outlierdetection lays out the columns of its table before the run", {
  skip_if(!exists("outlierdetectionClass"))
  set.seed(1)
  d <- data.frame(a = c(rnorm(60), 9), b = c(rnorm(60), 8), c = c(rnorm(60), -7))
  make <- function(data, ...) outlierdetectionClass$new(data = data,
    options = outlierdetectionOptions$new(vars = names(d), show_outlier_table = TRUE, ...))
  columns <- function(a) lapply(Filter(function(x) x$visible, a$results$outlier_table$columns),
                                function(x) c(x$name, x$title, x$type))
  for (case in list(list(method_category = "univariate", univariate_methods = "iqr"),
                    list(method_category = "multivariate", multivariate_methods = "mahalanobis"),
                    list(method_category = "composite"))) {
    empty <- do.call(make, c(list(d[0, ]), case))
    empty$init()
    laid_out <- columns(empty)
    expect_gte(length(laid_out), 4L)
    a <- do.call(make, c(list(d), case))
    suppressWarnings(suppressMessages(a$run()))
    expect_gt(a$results$outlier_table$rowCount, 0)
    expect_identical(columns(a), laid_out, info = case$method_category)
  }
})
