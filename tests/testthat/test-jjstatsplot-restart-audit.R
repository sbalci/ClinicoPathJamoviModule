# check-module 2026-11-28: engine restarts must escape calculation-error handlers unchanged.
# Parse exact source handlers so these checks need neither load_all() nor plotting packages.
.jj_restart_root <- function() {
  configured <- getOption("jjstatsplot.restart_source_root")
  candidates <- if (!is.null(configured)) configured else c(".", "../..")
  for (path in candidates) {
    if (file.exists(file.path(path, "R", "jjridges.b.R")))
      return(normalizePath(path, mustWork = TRUE))
  }
  # skip, not stop: the probe's tryCatch(error =) would record a stop() as a handler failure.
  testthat::skip("These regressions require the package's source backends.")
}

.jj_restart_walk <- function(x, visit) {
  if (!is.call(x) && !is.expression(x)) return(invisible(NULL))
  visit(x)
  for (i in seq_along(x)) {
    tryCatch(.jj_restart_walk(x[[i]], visit), error = function(e) NULL)
  }
  invisible(NULL)
}

.jj_restart_methods <- function(path) {
  methods <- NULL
  .jj_restart_walk(parse(path), function(x) {
    if (is.call(x) && "private" %in% names(x)) {
      private <- x[["private"]]
      if (is.call(private) && identical(private[[1L]], as.name("list"))) {
        entries <- as.list(private)[-1L]
        keep <- vapply(entries, function(value)
          is.call(value) && identical(value[[1L]], as.name("function")), logical(1))
        methods <<- entries[keep]
      }
    }
  })
  if (is.null(methods)) stop("No private methods in ", path)
  methods
}

.jj_restart_private_calls <- function(expr) {
  calls <- character()
  .jj_restart_walk(expr, function(x) {
    if (!is.call(x) || !is.call(x[[1L]])) return()
    callee <- x[[1L]]
    if (identical(callee[[1L]], as.name("$")) &&
        identical(callee[[2L]], as.name("private")))
      calls <<- c(calls, as.character(callee[[3L]]))
  })
  unique(calls)
}

.jj_restart_catches <- function(expr) {
  catches <- list()
  .jj_restart_walk(expr, function(x) {
    if (is.call(x) && identical(x[[1L]], as.name("tryCatch")) &&
        "error" %in% names(x)) catches[[length(catches) + 1L]] <<- x
  })
  catches
}

.jj_restart_handler <- function(file, method, helper) {
  methods <- .jj_restart_methods(file.path(.jj_restart_root(), "R", file))
  catches <- .jj_restart_catches(methods[[method]][[3L]])
  matched <- Filter(function(x) helper %in% .jj_restart_private_calls(x[[2L]]), catches)
  if (length(matched) != 1L) stop("Expected one matching handler: ", file, "::", method)
  matched[[1L]]
}

.jj_restart_specs <- list(
  list(file = "jjridges.b.R", method = ".run", helper = ".generateTests",
       notice = "Statistical tests could not be computed"),
  list(file = "jjarcdiagram.b.R", method = ".plot", helper = ".createArcPlot",
       rejection = "The arc diagram could not be created: calculation failed"),
  list(file = "jjpiestats.b.R", method = ".plot1", helper = ".getCachedData",
       rejection = "Data preparation failed in plot1: calculation failed"),
  list(file = "jjpiestats.b.R", method = ".plot2", helper = ".getCachedData",
       rejection = "Plot preparation failed: calculation failed"),
  list(file = "jjpiestats.b.R", method = ".plot4", helper = ".getCachedData",
       rejection = "Grouped plot preparation failed: calculation failed"),
  list(file = "jjpiestats.b.R", method = ".plotDonut", helper = ".getCachedData",
       rejection = "Donut plot preparation failed: calculation failed")
)

.jj_restart_probe <- function(spec, condition) {
  env <- new.env(parent = baseenv())
  env$. <- function(text, ...) text
  env$.fmt <- function(text, ...) {
    values <- list(...)
    for (name in names(values))
      text <- gsub(paste0("{", name, "}"), as.character(values[[name]]), text, fixed = TRUE)
    text
  }
  env$private <- new.env(parent = baseenv())
  env$plot_data <- data.frame(x = 1:4)
  env$network_data <- list()
  env$theme <- list()
  calls <- 0L
  notices <- list()
  helper <- function(...) {
    calls <<- calls + 1L
    if (calls == 1L) stop(condition)
    invisible(NULL)
  }
  env$private[[spec$helper]] <- helper
  env$private$.addNotice <- function(type, title, content) {
    notices[[length(notices) + 1L]] <<- list(type = type, title = title, content = content)
  }
  escaped <- NULL
  value <- tryCatch(
    eval(.jj_restart_handler(spec$file, spec$method, spec$helper), envir = env),
    error = function(e) { escaped <<- e; NULL }
  )
  first_calls <- calls
  second_safe <- tryCatch({ helper(); TRUE }, error = function(e) FALSE)
  list(error = escaped, value = value, notices = notices,
       first_calls = first_calls, second_safe = second_safe)
}

testthat::test_that("checkpoint restarts escape all six affected handlers unchanged", {
  restart <- structure(list(message = "one-shot restart", call = NULL, code = "restart"),
                       class = c("simpleError", "error", "condition"))
  for (spec in .jj_restart_specs) {
    label <- paste(spec$file, spec$method)
    probe <- .jj_restart_probe(spec, restart)
    testthat::expect_identical(probe$first_calls, 1L, info = label)
    testthat::expect_true(probe$second_safe, info = label)
    testthat::expect_identical(probe$error, restart, info = label)
    testthat::expect_identical(probe$error$code, "restart", info = label)
    testthat::expect_identical(length(probe$notices), 0L, info = label)
  }
})

testthat::test_that("ordinary calculation errors retain the existing notice or rejection", {
  ordinary <- structure(list(message = "calculation failed", call = NULL, code = "calculation"),
                        class = c("simpleError", "error", "condition"))
  for (spec in .jj_restart_specs) {
    label <- paste(spec$file, spec$method)
    probe <- .jj_restart_probe(spec, ordinary)
    testthat::expect_identical(probe$first_calls, 1L, info = label)
    testthat::expect_true(probe$second_safe, info = label)
    if (!is.null(spec$notice)) {
      testthat::expect_null(probe$error, info = label)
      testthat::expect_identical(length(probe$notices), 1L, info = label)
      testthat::expect_identical(probe$notices[[1L]]$type, "ERROR", info = label)
      testthat::expect_identical(probe$notices[[1L]]$title, spec$notice, info = label)
      testthat::expect_match(probe$notices[[1L]]$content, "calculation failed", fixed = TRUE,
                             info = label)
    } else {
      testthat::expect_true(inherits(probe$error, "error"), info = label)
      testthat::expect_null(probe$error$code, info = label)
      testthat::expect_identical(conditionMessage(probe$error), spec$rejection, info = label)
      testthat::expect_identical(length(probe$notices), 0L, info = label)
    }
  }
})

testthat::test_that("the checkpoint-reaching handler class is swept across the three backends", {
  restart <- structure(list(message = "restart sweep", call = NULL, code = "restart"),
                       class = c("simpleError", "error", "condition"))
  audited <- character()
  for (file in c("jjridges.b.R", "jjarcdiagram.b.R", "jjpiestats.b.R")) {
    methods <- .jj_restart_methods(file.path(.jj_restart_root(), "R", file))
    calls <- lapply(methods, function(x) .jj_restart_private_calls(x[[3L]]))
    reaches <- names(Filter(function(x) ".checkpoint" %in% x, calls))
    repeat {
      expanded <- unique(c(reaches, names(Filter(function(x) any(x %in% reaches), calls))))
      if (setequal(expanded, reaches)) break
      reaches <- expanded
    }
    for (method in names(methods)) {
      catches <- .jj_restart_catches(methods[[method]][[3L]])
      for (call in catches) {
        guarded <- .jj_restart_private_calls(call[[2L]])
        if (!any(guarded %in% c(".checkpoint", reaches))) next
        label <- paste(file, method)
        env <- new.env(parent = baseenv())
        env$. <- function(text, ...) text
        env$private <- new.env(parent = baseenv())
        env$private$.addNotice <- function(...) invisible(NULL)
        handler <- eval(call[["error"]], envir = env)
        escaped <- tryCatch({ handler(restart); NULL }, error = function(e) e)
        testthat::expect_identical(escaped, restart, info = label)
        audited <- c(audited, label)
      }
    }
  }
  # The six repaired scopes plus jjpiestats::.run(), which already rethrows after cache cleanup.
  testthat::expect_length(audited, 7L)
  testthat::expect_true("jjpiestats.b.R .run" %in% audited)
})
