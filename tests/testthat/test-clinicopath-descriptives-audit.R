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
  missing_result <- audit_get("alluvial")(
    data = all_missing,
    vars = c("axis_a", "axis_b"),
    engine = "ggalluvial",
    weight = "count"
  )
  expect_null(missing_result$plot$state)
  expect_match(audit_native_notice_text(missing_result), "No Valid Weights")

  reused <- data.frame(
    axis_a = c(1, 2),
    axis_b = factor(c("m", "n"))
  )
  reused_result <- audit_get("alluvial")(
    data = reused,
    vars = c("axis_a", "axis_b"),
    engine = "ggalluvial",
    weight = "axis_a"
  )
  expect_null(reused_result$plot$state)
  expect_match(audit_native_notice_text(reused_result), "Weight Variable Reused")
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
    showReportSentence = FALSE
  )
  table_one_html <- paste(as.character(table_one$tablestyle3$content), collapse = "\n")
  expect_false(grepl(payload, table_one_html, fixed = TRUE))
  expect_match(table_one_html, "&lt;img", fixed = TRUE)
  expect_match(table_one_html, "<table", fixed = TRUE)

  arsenal <- audit_get("crosstable")(
    data = data,
    vars = "feature",
    group = "group",
    sty = "arsenal"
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
    sty = "arsenal"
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
    sty = "nejm"
  ))
  tangram_html <- paste(
    as.character(tangram$tablestyle4$content),
    collapse = "\n"
  )
  expect_false(grepl(payload, tangram_html, fixed = TRUE))
  expect_match(tangram_html, "&lt;img", fixed = TRUE)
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
  expect_match(
    source_text("venn"),
    "htmlEscape(conditionMessage(e))",
    fixed = TRUE
  )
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
  expect_error(quiet(one$run()), "Multivariate methods require multiple variables")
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
  expect_true(grepl("\u00ab<strong>What we found:</strong> In your dataset of 200 observations across 1 variable(s)",
                    full, fixed = TRUE))
  expect_true(grepl(paste("\u00ab<strong>What we found:</strong> In a random subsample of 5000 observations",
                          "drawn from the 12000-observation dataset across 1 variable(s)"), sub, fixed = TRUE))
  # the caveat is its own sentence: the one before it has closed
  expect_true(grepl(".\u00bb \u00ab<strong>Because only 5000 of 12000", sub, fixed = TRUE))
  expect_false(grepl("Because only", full, fixed = TRUE))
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
  expect_true("Outlier_Mahalanobis_robust" %in% mc$method)
  expect_true(all(c(61L, 62L) %in% as.integer(a_all$results$outlier_table$asDF$Row)))
  if (!before_loaded) expect_false("bigutilsr" %in% loadedNamespaces())
})

# /check-module ClinicoPathDescriptives, 2026-12-18. A titled output that its analysis declines to
# fill must say why: a heading with nothing under it reads as a broken analysis. The outputs stay
# in place (hiding them on a failure is review guide rule 5) and carry the reason instead.
test_that("outputs left unfilled by a stopped or gated analysis say why", {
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

  # benford stops on zero and negative values
  set.seed(3)
  positive <- stats::rlnorm(400, 5, 2)
  stopped <- run("benford", data.frame(v = c(positive, 0, -1)), var = "v")
  for (item in panels) {
    expect_true(isTRUE(stopped[[item]]$visible), info = item)
    expect_match(as.character(stopped[[item]]$content), "Not computed", fixed = TRUE, info = item)
  }
  completed <- run("benford", data.frame(v = positive), var = "v")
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
  expect_identical(df$level, c("A", "B", "NA", "Total", "x", "y", "Total"))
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
    a <- audit_get("reportcatClass")$new(options = audit_get("reportcatOptions")$new(vars = v), data = d)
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
    a <- audit_get("benfordClass")$new(options = audit_get("benfordOptions")$new(var = "v", digits = digits),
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
                                                      exportResults = TRUE, plot = TRUE, ...),
      data = data)
    suppressWarnings(suppressMessages({ a$init(); a$run() }))
    a
  }
  flagged <- function(a) grepl("represented (|z|", a$results$residualsAnalysis$content, fixed = TRUE)
  two <- data.frame(r = factor(rep(c("A", "B"), c(48, 52))),
                    c = factor(c(rep(c("p", "q"), c(30, 18)), rep(c("p", "q"), c(20, 32)))))
  expect_equal(stats::chisq.test(table(two$r, two$c), correct = FALSE)$p.value, 0.0163, tolerance = 5e-3)

  a <- run(two)
  html <- a$results$residualsAnalysis$content
  expect_true(nzchar(html))
  expect_match(html, "Over-represented (|z| 2-3)", fixed = TRUE)
  expect_match(html, "Under-represented (|z| 2-3)", fixed = TRUE)
  expect_false(grepl("As expected", html, fixed = TRUE))
  expect_equal(a$results$plot$state$critical, stats::qnorm(0.975), tolerance = 1e-10)
  expect_true(any(grepl("4 of 4 cells", a$results$exportTable$asDF$interpretation, fixed = TRUE)))
  guidance <- a$results$residualsGuidance$content
  expect_match(guidance, "one test", fixed = TRUE)
  expect_false(grepl("number of cells tested", guidance, fixed = TRUE))

  # p = 0.016 is not significant at 0.01, and the cells say the same
  strict <- run(two, sig = 0.01)
  expect_false(flagged(strict))
  expect_equal(strict$results$plot$state$critical, stats::qnorm(0.995), tolerance = 1e-10)

  # a larger table keeps the correction for its cells
  three <- data.frame(r = factor(rep(c("A", "B"), each = 60)),
                      c = factor(c(rep(c("p", "q", "s"), c(30, 20, 10)), rep(c("p", "q", "s"), c(10, 20, 30)))))
  wide <- run(three)
  expect_equal(wide$results$plot$state$critical, stats::qnorm(1 - 0.05 / (2 * 6)), tolerance = 1e-10)
  expect_match(wide$results$residualsGuidance$content, "number of cells tested", fixed = TRUE)
})
