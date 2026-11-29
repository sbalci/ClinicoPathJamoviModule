# Check submodule tests for executable umbrella namespace references and common fallback shapes.
# Usage: Rscript --vanilla tools/check_test_namespaces.R <package-root> [<package-root> ...]
#        Rscript --vanilla tools/check_test_namespaces.R --selftest
# Comments, quoted code, source-root predicates and negative loadedness assertions are not imports.
# This checks literal references and ordinary lexical aliases, not arbitrary generated R code.

test_namespace_findings <- function(path, package) {
  if (identical(package, "ClinicoPath")) return(character())
  parsed <- parse(path, keep.source = TRUE)
  findings <- character()
  namespace_calls <- c("asNamespace", "getNamespace", "loadNamespace", "requireNamespace",
                       "getFromNamespace", "getExportedValue", "library", "require", "test_check")
  call_name <- function(x) {
    if (is.symbol(x)) return(as.character(x))
    if (is.call(x) && (identical(x[[1L]], as.name("::")) ||
                       identical(x[[1L]], as.name(":::"))))
      return(as.character(x[[3L]]))
    ""
  }
  value_strings <- function(x) {
    if (is.character(x)) return(x)
    if (!is.call(x)) return(character())
    head <- call_name(x[[1L]])
    if (head == "c") return(unlist(lapply(as.list(x)[-1L], value_strings)))
    if (head == "if") return(unlist(lapply(as.list(x)[-(1:2)], value_strings)))
    character()
  }
  is_umbrella <- function(x) "ClinicoPath" %in% value_strings(x)
  add <- function(x) findings <<- c(findings, paste(deparse(x, width.cutoff = 200L), collapse = " "))
  # Track aliases used as namespace arguments within each lexical scope. A label that
  # merely mentions the umbrella is allowed; an alias consumed by asNamespace() is not.
  symbols <- function(x) {
    if (missing(x)) return(character())
    if (is.symbol(x)) return(as.character(x))
    if (!is.call(x)) return(character())
    unique(unlist(lapply(as.list(x)[-1L], symbols)))
  }
  scope <- function(body, formals = character()) {
    used <- character()
    assignments <- list()
    walk <- function(x) {
      if (!is.call(x) && !is.expression(x)) return(invisible(NULL))
      if (is.call(x)) {
        head <- call_name(x[[1L]])
        if (head %in% c("quote", "expression", "substitute")) return(invisible(NULL))
        if (head == "bquote") {
          splice <- function(part) {
            if (!is.call(part)) return(invisible(NULL))
            if (identical(part[[1L]], as.name("."))) return(walk(part[[2L]]))
            for (child in as.list(part)[-1L]) splice(child)
          }
          splice(x[[2L]])
          return(invisible(NULL))
        }
        if (head == "function") {
          used <<- union(used, scope(x[[3L]], names(x[[2L]])))
          return(invisible(NULL))
        }
        if (head %in% c("::", ":::") && identical(as.character(x[[2L]]), "ClinicoPath")) add(x)
        if (head %in% c(namespace_calls, "data", "system.file")) {
          args <- as.list(x)[-1L]
          position <- switch(head, getFromNamespace = 2L, data = NA_integer_,
                             system.file = NA_integer_, 1L)
          argument <- switch(head, asNamespace = "ns", getNamespace = "name",
                             getFromNamespace = "ns", getExportedValue = "ns", "package")
          named <- match(argument, names(args))
          if (!is.na(named)) position <- named
          if (!is.na(position) && length(args) >= position) {
            value <- args[[position]]
            bare_package <- head %in% c("library", "require") && is.symbol(value) &&
              identical(as.character(value), "ClinicoPath") && !isTRUE(args$character.only)
            if (is_umbrella(value) || bare_package) add(x)
            used <<- union(used, symbols(value))
          }
        }
        if (head %in% c("<-", "=", "for") && length(x) >= 3L && is.symbol(x[[2L]])) {
          assignments[[length(assignments) + 1L]] <<- list(
            name = as.character(x[[2L]]), value = x[[3L]], call = x)
        }
        if (head == "intersect" && length(x) >= 3L &&
            grepl("loadedNamespaces", paste(deparse(x), collapse = "")) &&
            any(vapply(as.list(x)[-1L], is_umbrella, logical(1)))) add(x)
      }
      for (i in seq_along(x)) {
        tryCatch(walk(x[[i]]), error = function(e) {
          if (!grepl("argument .* is missing", conditionMessage(e))) stop(e)
        })
      }
      invisible(NULL)
    }
    walk(body)
    repeat {
      before <- used
      for (assignment in assignments) if (assignment$name %in% used) {
        if (is_umbrella(assignment$value)) add(assignment$call)
        used <- union(used, symbols(assignment$value))
      }
      if (identical(before, used)) break
    }
    local <- vapply(assignments, `[[`, "", "name")
    setdiff(used, c(local, formals))
  }
  scope(parsed)
  unique(findings)
}

check_test_namespace_tree <- function(root) {
  root <- normalizePath(root, mustWork = TRUE)
  package <- unname(read.dcf(file.path(root, "DESCRIPTION"), fields = "Package")[1L, 1L])
  files <- list.files(file.path(root, "tests"), pattern = "[.]R$", recursive = TRUE, full.names = TRUE)
  hits <- list()
  for (path in files) {
    found <- tryCatch(test_namespace_findings(path, package),
                      error = function(e) paste("PARSE/CHECK ERROR:", conditionMessage(e)))
    if (length(found)) hits[[substring(path, nchar(root) + 2L)]] <- found
  }
  cat(package, ":", length(files), "R test files;", sum(lengths(hits)), "foreign umbrella resolutions\n")
  for (path in names(hits)) for (hit in hits[[path]]) cat("  ", path, "::", hit, "\n")
  invisible(hits)
}

test_namespace_selftest <- function() {
  path <- tempfile(fileext = ".R")
  on.exit(unlink(path), add = TRUE)
  writeLines(c(
    "a <- ClinicoPath:::analysisClass",
    "b <- function() asNamespace('ClinicoPath')",
    "c <- function() { for (p in c('ClinicoPath', 'jjstatsplot')) asNamespace(p) }",
    "d <- function() { p <- if (TRUE) 'jjstatsplot' else 'ClinicoPath'; asNamespace(p) }",
    "e <- intersect(c('ClinicoPath', 'jjstatsplot'), loadedNamespaces())",
    "f <- function() getFromNamespace('analysisClass', ns = 'ClinicoPath')",
    "library(ClinicoPath)",
    "require(ClinicoPath)",
    "p <- 'ClinicoPath'; ns <- asNamespace(p)",
    "for (p2 in c('ClinicoPath', 'jjstatsplot')) asNamespace(p2)",
    "asNamespace(base.OK = FALSE, ns = 'ClinicoPath')",
    "intersect(loadedNamespaces(), c('ClinicoPath', 'jjstatsplot'))",
    "bquote(.(asNamespace(ns = 'ClinicoPath', base.OK = TRUE)))"
  ), path)
  stopifnot(length(test_namespace_findings(path, "jjstatsplot")) == 13L)
  stopifnot(length(test_namespace_findings(path, "ClinicoPath")) == 0L)
  writeLines(c(
    "# ClinicoPath::analysis is a comment",
    "text <- 'ClinicoPath::analysis is quoted text'",
    "code <- quote(ClinicoPath::analysis)",
    "root_is_umbrella <- function(package) package %in% c('ClinicoPath', 'jjstatsplot')",
    "stopifnot(!('ClinicoPath' %in% loadedNamespaces()))",
    "target <- function() { p <- read.dcf('DESCRIPTION')[1, 'Package']; asNamespace(p) }",
    "asNamespace('ClinicoPathDescriptives')",
    "own <- jjstatsplot:::analysisClass",
    "get('function', env)(value)",
    "function(pkg) { label <- 'ClinicoPath'; asNamespace(pkg) }"
  ), path)
  stopifnot(length(test_namespace_findings(path, "jjstatsplot")) == 0L)
  cat("test namespace scanner selftest: PASS\n")
}

if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  if (identical(args, "--selftest")) {
    test_namespace_selftest()
  } else {
    if (!length(args)) args <- "."
    results <- lapply(args, check_test_namespace_tree)
    if (any(lengths(results) > 0L)) quit(status = 1L)
  }
}
