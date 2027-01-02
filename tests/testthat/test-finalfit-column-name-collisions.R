# finalfit::summary_factorlist() builds its table with columns and variables of its own (n, value,
# label, all, explanatory, value_mean ...). A user's column with such a name stopped the table or the
# whole analysis, and a few names (a numeric `value_mean`) changed the printed SD in silence. The
# analyses now give the engine jmvcore::toB64() names, so the name of a column must not matter.

.fcn_package <- if (file.exists(file.path("..", "..", "DESCRIPTION"))) {
  unname(read.dcf(file.path("..", "..", "DESCRIPTION"), fields = "Package")[1L, 1L])
} else testthat::testing_package()
if (!nzchar(.fcn_package)) stop("No package context for these tests")
.fcn_get <- function(name) get(name, envir = asNamespace(.fcn_package), inherits = FALSE)

.fcn_data <- local({
  set.seed(7)
  n <- 220
  stage <- factor(sample(c("N0", "N1", "N2"), n, TRUE))
  arm <- factor(sample(c("A", "B"), n, TRUE))
  marker <- round(stats::rnorm(n, 5, 2), 2)
  lp <- 0.5 * as.integer(stage) + 0.3 * (arm == "B") + 0.12 * marker
  data.frame(
    FuTime = round(stats::rexp(n, 0.02 * exp(lp - 1)) + 0.5, 1),
    Vital = factor(ifelse(stats::runif(n) < 0.65, "Dead", "Alive")),
    Response = factor(ifelse(stats::runif(n) < stats::plogis(lp - 1.9), "Yes", "No"), levels = c("No", "Yes")),
    pN = stage, Marker = marker, Arm = arm)
})

.fcn_levels <- list(outcomeLevel = "Dead", dod = NULL, dooc = NULL, awd = NULL, awod = NULL)
.fcn_run <- function(analysis, from = NULL, to = NULL, data = .fcn_data, ...) {
  name <- function(x) if (identical(x, from)) to else x
  names(data)[match(from, names(data))] <- to
  args <- switch(analysis,
    multisurvival = c(list(elapsedtime = name("FuTime"), outcome = name("Vital"),
      explanatory = c(name("pN"), "Arm"), contexpl = name("Marker")), .fcn_levels),
    survival = c(list(elapsedtime = name("FuTime"), outcome = name("Vital"),
      explanatory = name("pN")), .fcn_levels),
    survivalcont = c(list(elapsedtime = name("FuTime"), outcome = name("Vital"),
      contexpl = name("Marker")), .fcn_levels),
    oddsratio = list(explanatory = c(name("pN"), name("Marker"), "Arm"), outcome = name("Response"),
      outcomeLevel = "Yes", outcomeNegativeLevel = "No", predictorLevel = NULL, predictorNegativeLevel = NULL))
  utils::capture.output(res <- suppressWarnings(suppressMessages(
    do.call(.fcn_get(analysis), c(list(data = data), args, list(...))))))
  res
}

# Every cell of a table as text. `from`/`to` write the renamed column back to its first name.
.fcn_cells <- function(table, from = NULL, to = NULL) {
  cells <- unlist(lapply(table$columns, function(column)
    vapply(column$cells, function(cell) paste(base::format(cell$value, digits = 10), collapse = ""), "")))
  if (!is.null(to)) cells[cells == to] <- from
  unname(cells)
}
.fcn_main <- c(multisurvival = "fittedTable", survival = "coxTable",
               survivalcont = "coxTable", oddsratio = "fittedTable")
.fcn_expect_same <- function(analysis, from, to) {
  table <- .fcn_main[[analysis]]
  expected <- .fcn_cells(.fcn_run(analysis)[[table]])
  res <- tryCatch(.fcn_run(analysis, from, to), error = function(e) conditionMessage(e))
  info <- paste(analysis, from, "->", to)
  if (is.character(res)) return(fail(paste0(info, ": ", res)))
  expect_gt(length(expected), 0)
  expect_identical(.fcn_cells(res[[table]], from, to), expected, info = info)
}

test_that("multisurvival reports the same hazard ratios whatever a covariate is called", {
  for (to in c("N", "Value", "label", "terms", "explanatory")) .fcn_expect_same("multisurvival", "pN", to)
  for (to in c("n", "all", "dependent", "value_mean")) .fcn_expect_same("multisurvival", "Marker", to)
})

test_that("multisurvival with a covariate named N agrees with coxph and shows the name as typed", {
  res <- .fcn_run("multisurvival", "pN", "N")
  fit <- survival::coxph(survival::Surv(FuTime, Vital == "Dead") ~ pN + Arm + Marker, .fcn_data)
  cells <- .fcn_cells(res$fittedTable)
  numbers <- suppressWarnings(as.numeric(cells))
  for (hr in exp(stats::coef(fit))) expect_true(any(abs(numbers - hr) < 1e-6, na.rm = TRUE))
  expect_true("N" %in% cells)
  expect_false(any(jmvcore::toB64(c("N", "Arm", "Marker")) %in% cells))
})

test_that("multisurvival keeps N and n apart", {
  d <- .fcn_data
  names(d)[match(c("pN", "Marker"), names(d))] <- c("N", "n")
  res <- .fcn_run("multisurvival")
  utils::capture.output(both <- suppressWarnings(suppressMessages(do.call(.fcn_get("multisurvival"), c(
    list(data = d, elapsedtime = "FuTime", outcome = "Vital", explanatory = c("N", "Arm"), contexpl = "n"),
    .fcn_levels)))))
  cells <- .fcn_cells(both$fittedTable)
  expect_true(all(c("N", "n") %in% cells))
  cells[cells == "N"] <- "pN"
  cells[cells == "n"] <- "Marker"
  expect_identical(cells, .fcn_cells(res$fittedTable))
})

test_that("multisurvival interactions, nomogram and adjusted curves work with a covariate named N", {
  extra <- function(to) {
    .fcn_run("multisurvival", "pN", to, interactions = list(c("Arm", to)), showNomogram = TRUE,
             ac = TRUE, adjexplanatory = to, hr = TRUE)
  }
  reference <- extra("pN")
  res <- extra("N")
  # Interaction rows carry the name inside a longer label.
  neutral <- function(x, name) gsub(paste0("\\b", name, "\\b"), "STAGE", x)
  expect_identical(neutral(.fcn_cells(res$fittedTable), "N"), neutral(.fcn_cells(reference$fittedTable), "pN"))
  for (image in c("plot", "plot_adj", "plot_nomogram")) {
    file <- withr::local_tempfile(fileext = ".png")
    suppressWarnings(suppressMessages(res[[image]]$saveAs(file)))
    expect_gt(file.size(file), 5000)
  }
})

test_that("the other finalfit callers do not depend on column names either", {
  for (to in c("N", "Value", "label", "terms")) .fcn_expect_same("survival", "pN", to)
  .fcn_expect_same("survival", "FuTime", "explanatory")
  for (to in c("all", "terms", "Dependent", "value_mean")) .fcn_expect_same("survivalcont", "Marker", to)
  .fcn_expect_same("survivalcont", "FuTime", "dependent")
  for (to in c("N", "Value", "explanatory")) .fcn_expect_same("oddsratio", "pN", to)
  for (to in c("dependent", "value_mean")) .fcn_expect_same("oddsratio", "Marker", to)
  .fcn_expect_same("oddsratio", "Response", "N")
})

test_that("survival withholds the hazard ratio of a group without events whatever the variable is called", {
  # The rows were looked up by the internal name while finalfit printed the label, so only a name
  # that was already lower-case ("grade") was found; "Grade" kept HR 0.00 with p = 0.997.
  d <- .fcn_data
  d$Vital[d$pN == "N2"] <- "Alive"
  for (name in c("grade", "Grade", "Tumor grade")) {
    table <- .fcn_run("survival", "pN", name, data = d)$coxTable$asDF
    expect_true(all(is.na(table[3, c("hr", "lower", "upper", "p")])), info = name)
    expect_false(is.na(table$hr[2]), info = name)
  }
})

test_that("plots show the names as typed, not the encoded ones", {
  skip_if_not_installed("svglite")
  shown <- function(image) {
    file <- withr::local_tempfile(fileext = ".svg")
    svglite::svglite(file, width = 10, height = 8)
    tryCatch(utils::capture.output(suppressWarnings(suppressMessages(image$.render()))), finally = grDevices::dev.off())
    svg <- paste(readLines(file, warn = FALSE), collapse = "")
    regmatches(svg, gregexpr("(?<=>)[^<>]+(?=</text>)", svg, perl = TRUE))[[1]]
  }
  encoded <- jmvcore::toB64(c("N", "Arm", "Marker"))
  expect_names <- function(image, wanted) {
    text <- paste(shown(image), collapse = "\n")
    for (w in wanted) expect_match(text, w, fixed = TRUE)
    for (e in encoded) expect_no_match(text, e, fixed = TRUE)
  }
  forest <- .fcn_run("multisurvival", "pN", "N", hr = TRUE, sty = "t3")
  expect_names(forest$plot3, c("Arm", "Marker", "N1"))
  curves <- .fcn_data
  names(curves)[names(curves) == "pN"] <- "N"
  utils::capture.output(km <- suppressWarnings(suppressMessages(do.call(.fcn_get("multisurvival"), c(
    list(data = curves, elapsedtime = "FuTime", outcome = "Vital", explanatory = c("N", "Arm"), km = TRUE),
    .fcn_levels)))))
  expect_names(km$plotKM, c("N=N0, Arm=A", "N=N2, Arm=B"))
  cut <- .fcn_run("survivalcont", findcut = TRUE, sc = TRUE, ce = TRUE, ch = TRUE, loglog = TRUE)
  for (image in c("plot5", "plot2", "plot3", "plot7")) expect_names(cut[[image]], c("Marker", "high", "low"))
})

test_that("a column name that is code or markup is only ever a name", {
  # The encoded names reach formulas and the engines; the typed names come back only for display.
  sentinel <- withr::local_tempfile()
  write <- sprintf("file.create('%s')", sentinel)
  hostile <- c(paste0("x`); ", write, " #"), paste0("I(", write, ")"), paste0("a {", write, "} %s \\1"),
               "<img src=x onerror=alert(1)>", "\"'\\")
  expect_match(jmvcore::toB64(hostile), "^X[A-Za-z0-9._]+$")
  expect_identical(jmvcore::fromB64(jmvcore::toB64(hostile)), hostile)
  column <- c(multisurvival = "pN", survival = "pN", survivalcont = "Marker", oddsratio = "pN")
  for (analysis in names(column)) {
    table <- .fcn_main[[analysis]]
    expected <- .fcn_cells(.fcn_run(analysis)[[table]])
    for (name in hostile) {
      res <- .fcn_run(analysis, column[[analysis]], name)
      # A "<" before a letter is shown as "< ", so that jamovi prints it instead of reading a tag.
      shown <- gsub("<(?=[A-Za-z/!?])", "< ", name, perl = TRUE)
      cells <- .fcn_cells(res[[table]])
      cells[cells %in% c(name, shown)] <- column[[analysis]]
      expect_identical(cells, expected, info = paste(analysis, name))
      html <- unlist(lapply(res$items, function(item) if (inherits(item, "Html")) item$content))
      expect_false(any(grepl("<img src=x", html, fixed = TRUE)), info = paste(analysis, name))
    }
  }
  expect_false(file.exists(sentinel))
})
