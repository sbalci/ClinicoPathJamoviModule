# Run the real test-file namespace assignments against fake namespaces so an installed
# umbrella cannot make this regression pass by supplying its own analysis classes.
.test_namespace_assignments <- function(file, names) {
  out <- list()
  visit <- function(node) {
    if (missing(node)) return(invisible(NULL))
    if (!is.call(node) && !is.expression(node)) return(invisible(NULL))
    if (is.call(node) && identical(node[[1]], quote(`function`))) {
      return(invisible(NULL))
    }
    if (is.call(node) && identical(node[[1]], quote(`<-`)) &&
        is.symbol(node[[2]]) && as.character(node[[2]]) %in% names) {
      out[[as.character(node[[2]])]] <<- node
      return(invisible(NULL))
    }
    for (part in as.list(node)) visit(part)
  }
  visit(parse(file))
  out
}

.test_namespace_fixture <- function(file, target, inherited, description_exists = TRUE,
                                    context_package = target) {
  previous_package <- Sys.getenv("TESTTHAT_PKG", unset = NA_character_)
  on.exit({
    if (is.na(previous_package)) Sys.unsetenv("TESTTHAT_PKG")
    else Sys.setenv(TESTTHAT_PKG = previous_package)
  }, add = TRUE)
  Sys.setenv(TESTTHAT_PKG = context_package)
  dotchart <- grepl("jjdotchart[.]R$", file)
  prefix <- if (dotchart) "dc" else "stb"
  wrapper <- if (dotchart) "jjdotchart" else "jjsegmentedtotalbar"
  class_names <- paste0(wrapper, c("Options", "Class"))
  namespaces <- setNames(lapply(c("ClinicoPath", "jjstatsplot"), function(package) {
    ns <- new.env(parent = emptyenv())
    ns[[wrapper]] <- local({ value <- package; function(...) value })
    for (name in class_names) ns[[name]] <- paste(package, name)
    ns
  }), c("ClinicoPath", "jjstatsplot"))
  e <- new.env(parent = baseenv())
  e$file.exists <- function(...) description_exists
  e$read.dcf <- function(...) {
    if (!description_exists) stop("DESCRIPTION fixture is absent")
    matrix(target, dimnames = list(NULL, "Package"))
  }
  e$asNamespace <- function(package) namespaces[[package]]
  e$loadedNamespaces <- function() c("ClinicoPath", "jjstatsplot")
  e$requireNamespace <- function(...) TRUE
  # The original dotchart fallback uses :::. Mock that operator as well, so the
  # original-code regression never loads the installed umbrella package.
  e[[":::"]] <- function(package, name) {
    get(as.character(substitute(name)),
        envir = namespaces[[as.character(substitute(package))]], inherits = FALSE)
  }
  e[[wrapper]] <- function(...) "inherited wrong-package wrapper"
  if (inherited) {
    for (name in class_names) e[[name]] <- paste("inherited wrong-package", name)
  }
  assignments <- .test_namespace_assignments(file, c(
    paste0(prefix, "_test_namespace"), paste0(prefix, "_internal"), wrapper,
    "opts_cls", "ana_cls"
  ))
  for (name in intersect(c(paste0(prefix, "_test_namespace"),
                           paste0(prefix, "_internal"), wrapper), names(assignments))) {
    eval(assignments[[name]], e)
  }
  helper <- paste0(prefix, "_internal")
  if (exists(helper, envir = e, inherits = FALSE)) {
    resolve <- e[[helper]]
  } else {
    # Execute the original dotchart class-selection assignments for red evidence.
    resolve <- function(name) {
      assignment <- if (identical(name, class_names[1])) "opts_cls" else "ana_cls"
      eval(assignments[[assignment]], e)
    }
  }
  list(environment = e, namespaces = namespaces, wrapper = wrapper,
       class_names = class_names, resolve = resolve)
}

test_that("analysis tests select only the package named by their DESCRIPTION", {
  root <- Sys.getenv("CLINICOPATH_TEST_NAMESPACE_ROOT", testthat::test_path("..", ".."))
  for (file in c("test-jjdotchart.R", "test-jjsegmentedtotalbar-validation.R")) {
    path <- file.path(root, "tests", "testthat", file)
    for (target in c("jjstatsplot", "ClinicoPath")) {
      for (inherited in c(FALSE, TRUE)) {
        f <- .test_namespace_fixture(path, target, inherited)
        context <- paste(file, target, "inherited", inherited)
        expect_identical(f$environment[[f$wrapper]](), target, info = context)
        for (name in f$class_names) {
          expect_identical(f$resolve(name), paste(target, name), info = context)
        }
        # A symbol present in another namespace or inherited environment is never
        # a substitute for a missing symbol in the selected package.
        missing <- f$class_names[2]
        rm(list = missing, envir = f$namespaces[[target]])
        expect_error(f$resolve(missing), "not found", info = context)
      }
    }
  }
})

test_that("local DESCRIPTION wins over a conflicting installed-test context", {
  root <- Sys.getenv("CLINICOPATH_TEST_NAMESPACE_ROOT", testthat::test_path("..", ".."))
  for (file in c("test-jjdotchart.R", "test-jjsegmentedtotalbar-validation.R")) {
    f <- .test_namespace_fixture(file.path(root, "tests", "testthat", file),
                                 "jjstatsplot", TRUE, context_package = "ClinicoPath")
    expect_identical(f$environment[[f$wrapper]](), "jjstatsplot")
    expect_identical(f$resolve(f$class_names[2]), paste("jjstatsplot", f$class_names[2]))
  }
})

test_that("installed checks use testthat's package context when DESCRIPTION is absent", {
  root <- Sys.getenv("CLINICOPATH_TEST_NAMESPACE_ROOT", testthat::test_path("..", ".."))
  for (file in c("test-jjdotchart.R", "test-jjsegmentedtotalbar-validation.R")) {
    for (target in c("jjstatsplot", "ClinicoPath")) {
      f <- tryCatch(
        .test_namespace_fixture(file.path(root, "tests", "testthat", file),
                                target, TRUE, description_exists = FALSE),
        error = identity
      )
      expect_false(inherits(f, "error"), info = paste(file, target))
      if (!inherits(f, "error")) {
        expect_identical(f$environment[[f$wrapper]](), target)
        expect_identical(f$resolve(f$class_names[2]), paste(target, f$class_names[2]))
      }
    }
  }
})

test_that("missing or invalid package context is refused without guessing a namespace", {
  root <- Sys.getenv("CLINICOPATH_TEST_NAMESPACE_ROOT", testthat::test_path("..", ".."))
  for (file in c("test-jjdotchart.R", "test-jjsegmentedtotalbar-validation.R")) {
    path <- file.path(root, "tests", "testthat", file)
    absent <- tryCatch(
      .test_namespace_fixture(path, "jjstatsplot", FALSE,
                              description_exists = FALSE, context_package = ""),
      error = identity
    )
    invalid <- tryCatch(.test_namespace_fixture(path, NA_character_, FALSE), error = identity)
    for (error in list(absent, invalid)) {
      expect_s3_class(error, "error")
      if (inherits(error, "error")) expect_match(conditionMessage(error), "package under test")
    }
  }
})
