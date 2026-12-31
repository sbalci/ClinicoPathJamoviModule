# Unit tests for _updateModules_plan.R (routing, helper resolution, pruning).
# Fixture umbrellas are built in tempdirs; nothing real is read or written.

plan_path <- testthat::test_path("..", "..", "_updateModules_plan.R")
plan_env <- new.env(parent = globalenv())
# The planner calls prune_conflicts() from the utils file (the prune_imports guard), so the
# planner alone is not a loadable unit any more -- source both, as _updateModules.R does.
plan_utils_path <- testthat::test_path("..", "..", "_updateModules_utils.R")
if (file.exists(plan_utils_path)) sys.source(plan_utils_path, envir = plan_env)
if (file.exists(plan_path)) sys.source(plan_path, envir = plan_env)

skip_if_plan_missing <- function() {
  testthat::skip_if_not(file.exists(plan_path),
                        "module updater planner is excluded from the installed package")
}

# files: named list of relative path -> lines
write_tree <- function(root, files) {
  for (p in names(files)) {
    dir.create(dirname(file.path(root, p)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[p]], file.path(root, p))
  }
  root
}

analysis_files <- function(name, group, b = "x <- 1", u = "name: x") {
  setNames(list(b, c(paste0("name: ", name), paste0("menuGroup: ", group)), "items: []", u),
           c(paste0("R/", name, ".b.R"), paste0("jamovi/", name, c(".a.yaml", ".r.yaml", ".u.yaml"))))
}

fixture_registry <- function(umbrella, modules, extra = list()) {
  cfg <- c(list(new_version = "9.9.9", new_date = "2026-01-01",
                global = list(base_repo_dir = umbrella), modules = modules), extra)
  for (m in names(modules)) cfg[[m]] <- TRUE
  path <- file.path(umbrella, "_updateModules_config.yaml")
  yaml::write_yaml(cfg, path)
  plan_env$read_registry(path)
}

module_dir <- function(pkg) {
  d <- tempfile(paste0("mod-", pkg, "-"))
  write_tree(d, list(DESCRIPTION = c(paste0("Package: ", pkg), "Version: 0.0.1")))
}

base_umbrella <- function(extra = list()) {
  u <- tempfile("umbrella-")
  write_tree(u, c(list("jamovi/00refs.yaml" = c("---", "refs:", "    ClinicoPathJamoviModule:", "        type: software", "..."),
                       "_updateModules_test_dependency_guard.R" = "# guard"), extra))
}

testthat::test_that("routing: production, tests (T incl. DT/PT), pending (P) and drafts (D)", {
  skip_if_plan_missing()
  u <- base_umbrella(c(analysis_files("aa", "Survival"),
                       analysis_files("bb", "Power #meddecide"),
                       analysis_files("cc", "SurvivalD"),
                       analysis_files("dd", "ClinicoPathP"),
                       analysis_files("ee", "SurvivalT"),
                       analysis_files("ff", "ClinicoPathDT"),
                       analysis_files("gg", "SurvivalPT")))
  mods <- list(jsurvival = list(directory = "x", menu_groups = "Survival"),
               meddecide = list(directory = "x", menu_groups = c("meddecide", "Power #meddecide")),
               JamoviTest = list(directory = "x", menu_group_suffix = "T"))
  r <- plan_env$route_analyses(u, mods, umbrella_only_suffixes = c("D", "P"))
  got <- setNames(r$module, r$analysis)
  testthat::expect_identical(unname(got[c("aa", "bb", "ee", "ff", "gg")]),
                             c("jsurvival", "meddecide", "JamoviTest", "JamoviTest", "JamoviTest"))
  testthat::expect_true(all(is.na(got[c("cc", "dd")])))
  testthat::expect_length(attr(r, "errors"), 0)
})

testthat::test_that("routing: unknown group and missing menuGroup are errors", {
  skip_if_plan_missing()
  u <- base_umbrella(c(analysis_files("aa", "Surviva1"),
                       list("jamovi/bb.a.yaml" = "name: bb")))
  r <- plan_env$route_analyses(u, list(jsurvival = list(directory = "x", menu_groups = "Survival")))
  errs <- attr(r, "errors")
  testthat::expect_true(any(grepl("aa.a.yaml: menuGroup 'Surviva1' matches no module and no suffix", errs, fixed = TRUE)))
  testthat::expect_true(any(grepl("bb.a.yaml: needs exactly one top-level", errs, fixed = TRUE)))
})

testthat::test_that("routing: trailing spaces, CRLF, quotes and #comment are tolerated; nested/commented keys are not", {
  skip_if_plan_missing()
  u <- tempfile("umbrella-")
  dir.create(file.path(u, "jamovi"), recursive = TRUE)
  writeBin(charToRaw("name: aa\r\nmenuGroup: Survival  \r\n"), file.path(u, "jamovi", "aa.a.yaml"))
  writeLines(c("name: bb", "menuGroup: \"Survival\""), file.path(u, "jamovi", "bb.a.yaml"))
  writeLines(c("name: cc", "menuGroup: PowerT #meddecide"), file.path(u, "jamovi", "cc.a.yaml"))  # tests suffix
  writeLines(c("name: dd", "# menuGroup: Survival", "menuGroup: SurvivalD",
               "description:", "  menuGroup: Survival"), file.path(u, "jamovi", "dd.a.yaml"))
  mods <- list(jsurvival = list(directory = "x", menu_groups = "Survival"),
               JamoviTest = list(directory = "x", menu_group_suffix = "T"))
  r <- plan_env$route_analyses(u, mods)
  got <- setNames(r$module, r$analysis)
  testthat::expect_identical(unname(got[c("aa", "bb", "cc")]), c("jsurvival", "jsurvival", "JamoviTest"))
  testthat::expect_true(is.na(got[["dd"]]))
  testthat::expect_length(attr(r, "errors"), 0)
})

testthat::test_that("registry: a group listed in two modules is rejected", {
  skip_if_plan_missing()
  u <- base_umbrella()
  path <- file.path(u, "cfg.yaml")
  yaml::write_yaml(list(modules = list(a = list(directory = "x", menu_groups = "G"),
                                       b = list(directory = "y", menu_groups = "G"))), path)
  testthat::expect_error(plan_env$read_registry(path), "more than one module: G")
})

testthat::test_that("resolver: follows helper -> helper chains, infix, constants, R6 inherit and string lookups", {
  skip_if_plan_missing()
  u <- base_umbrella(list(
    "R/aa.b.R" = c("aaClass <- R6::R6Class('aaClass', inherit = PartTwo, private = list(",
                   "  .run = function() { x <- a %or% b; y <- LEVELS; f <- get0('byname')",
                   "    lapply(1:2, byvalue); self$options$notme; private$.alsonotme(); other::pkgfn() }))"),
    "R/aa-parts.R" = c("PartOne <- R6::R6Class('PartOne')", "PartTwo <- R6::R6Class('PartTwo', inherit = PartOne)"),
    "R/utils.R" = "`%or%` <- function(x, y) if (is.null(x)) y else deep(x)",
    "R/utils-deep.R" = "deep <- function(x) x",
    "R/utils-constants.R" = "LEVELS <- c('a', 'b')",
    "R/utils-lookup.R" = c("byname <- function() 1", "byvalue <- function(i) i"),
    "R/utils-unused.R" = c("notme <- function() 1", ".alsonotme <- function() 1", "pkgfn <- function() 1",
                           "# commented <- function() 1"),
    "R/data_docs.R" = c("#' doc", "\"LEVELS\""),
    "R/zzz.R" = ".onAttach <- function(...) NULL"))
  idx <- plan_env$index_r_sources(u)
  res <- plan_env$resolve_helpers(idx, "aa.b.R", ignore = character())
  testthat::expect_setequal(res$files, c("aa-parts.R", "utils.R", "utils-deep.R", "utils-constants.R", "utils-lookup.R"))
  testthat::expect_length(res$errors, 0)
})

testthat::test_that("resolver: duplicate helper definitions are errors and @include is followed", {
  skip_if_plan_missing()
  u <- base_umbrella(list(
    "R/aa.b.R" = c("#' @include aa-extra.R", "x <- function() dup()"),
    "R/aa-extra.R" = "unrelated <- 1",
    "R/one.R" = "dup <- function() 1",
    "R/two.R" = "dup <- function() 2"))
  res <- plan_env$resolve_helpers(plan_env$index_r_sources(u), "aa.b.R", ignore = character())
  testthat::expect_true("aa-extra.R" %in% res$files)
  testthat::expect_true(any(grepl("`dup` is defined in several helper files: one.R, two.R", res$errors, fixed = TRUE)))
})

testthat::test_that("plan: ships routed analyses, referenced JS and helpers; prunes only what the updater owns", {
  skip_if_plan_missing()
  u <- base_umbrella(c(
    analysis_files("survival", "Survival", b = "f <- function() .h()", u = c("events: ./survival.events::onLoad")),
    analysis_files("survivalPower", "SurvivalP"),
    list("R/utils-h.R" = ".h <- function() 1",
         "jamovi/js/survival.events.js" = "//", "jamovi/js/survivalPower.events.js" = "//")))
  d <- module_dir("jsurvival")
  write_tree(d, list(
    "R/survival.h.R" = "# gen", "R/gone.b.R" = "x", "R/gone.h.R" = "# gen", "R/stale_helper.R" = "x",
    "R/zzz_imports.R" = "# hand", "R/data.R" = "# hand", "R/jsurvival-package.R" = "# hand",
    "R/jsurvival-data.R" = "# hand", "R/oldanalysis_data-data.R" = "\"stale\"",
    "jamovi/gone.a.yaml" = "x", "jamovi/js/survivalPower.events.js" = "//",
    "jamovi/i18n/tr.po" = "# own catalog", "data/old.rda" = "x", "data/example.csv" = "x", "data/example.omv" = "x"))
  reg <- fixture_registry(u, list(jsurvival = list(directory = d, menu_groups = "Survival")))
  plan <- plan_env$compute_distribution_plan(reg)
  testthat::expect_length(plan$errors, 0)
  mp <- plan$modules$jsurvival
  testthat::expect_setequal(mp$analyses, "survival")
  testthat::expect_true(all(c("R/survival.b.R", "R/utils-h.R", "jamovi/js/survival.events.js",
                              "jamovi/00refs.yaml", "tests/testthat/test-zzz-dependency-declaration.R") %in% mp$files$dest))
  testthat::expect_setequal(mp$delete, c("R/gone.b.R", "R/gone.h.R", "R/stale_helper.R", "jamovi/gone.a.yaml",
                                         "jamovi/js/survivalPower.events.js", "data/old.rda",
                                         "R/oldanalysis_data-data.R"))
})

testthat::test_that("plan: a module whose last analysis left has every managed file deleted", {
  skip_if_plan_missing()
  u <- base_umbrella(analysis_files("aa", "SurvivalD"))
  d <- module_dir("jsurvival")
  write_tree(d, list("R/aa.b.R" = "x", "R/aa.h.R" = "# gen", "jamovi/aa.a.yaml" = "x", "R/zzz_imports.R" = "# hand",
                     "jamovi/0000.yaml" = c("---", "name: jsurvival", "analyses:", "  - title: A", "    name: aa", "    ns: jsurvival", "")))
  reg <- fixture_registry(u, list(jsurvival = list(directory = d, menu_groups = "Survival")))
  plan <- plan_env$compute_distribution_plan(reg)
  # paste0(character(0), ".b.R") is ".b.R": an empty module once failed with "R/.b.R does not exist"
  testthat::expect_equal(plan$errors, character(0))
  mp <- plan$modules$jsurvival
  testthat::expect_length(mp$analyses, 0)
  testthat::expect_setequal(mp$delete, c("R/aa.b.R", "R/aa.h.R", "jamovi/aa.a.yaml"))

  # Nothing to build: the module is pruned, and prepare/document/install are skipped.
  utils_path <- testthat::test_path("..", "..", "_updateModules_utils.R")
  testthat::skip_if_not(file.exists(utils_path))
  sys.source(utils_path, envir = plan_env)
  capture.output(res <- plan_env$run_module(mp, reg, list(build = TRUE, install = TRUE)))
  testthat::expect_identical(res$status, "EMPTY")
  testthat::expect_false(any(grepl("name: aa", readLines(file.path(d, "jamovi", "0000.yaml")))))
  # The emptied list must stay a LIST: a bare "analyses:" is null, and the jamovi compiler
  # crashed on it ("packageInfo.analyses is not iterable") once analyses were routed back.
  zero <- yaml::read_yaml(file.path(d, "jamovi", "0000.yaml"))
  testthat::expect_true(is.list(zero$analyses) && length(zero$analyses) == 0)
  testthat::expect_false(file.exists(file.path(d, "R", "aa.b.R")))
  testthat::expect_true(file.exists(file.path(d, "R", "zzz_imports.R")))
})

testthat::test_that("rendering: namespace rename, trimmed refs and generated dataset docs", {
  skip_if_plan_missing()
  files <- analysis_files("aa", "Survival", b = c("#' data(histo, package = \"ClinicoPath\")", "ClinicoPath::helper()"))
  files[["jamovi/aa.r.yaml"]] <- c("refs:", "    - used", "#   refs: commented")
  u <- base_umbrella(files)
  write_tree(u, list("jamovi/00refs.yaml" = c("---", "refs:", "    used:", "        x: 1", "    commented:", "        x: 2",
                                              "    ClinicoPathJamoviModule:", "        x: 3", "...")))
  histo <- data.frame(a = 1:2, `b%` = c("x", "y"), check.names = FALSE)
  dir.create(file.path(u, "data"))
  save(histo, file = file.path(u, "data", "histo.rda"))
  d <- module_dir("jsurvival")
  reg <- fixture_registry(u, list(jsurvival = list(directory = d, menu_groups = "Survival", data_files = "histo.rda")))
  mp <- plan_env$compute_distribution_plan(reg)$modules$jsurvival
  row <- function(dest) mp$files[mp$files$dest == dest, ]
  b <- plan_env$render_entry(row("R/aa.b.R"), mp, reg)
  testthat::expect_identical(b, c("#' data(histo, package = \"jsurvival\")", "jsurvival::helper()"))
  refs <- plan_env$render_entry(row("jamovi/00refs.yaml"), mp, reg)
  testthat::expect_true(any(grepl("^    used:", refs)) && any(grepl("^    ClinicoPathJamoviModule:", refs)))
  testthat::expect_false(any(grepl("^    commented:", refs)))
  doc <- plan_env$render_entry(row("R/data_histo.R"), mp, reg)
  testthat::expect_null(names(doc))
  testthat::expect_true("#'   \\item{b\\%}{character variable}" %in% doc)
  testthat::expect_identical(utils::tail(doc, 2), c("\"histo\"", ""))
})

testthat::test_that("plan: .omv example files are never copied; the submodule owns them", {
  skip_if_plan_missing()
  u <- base_umbrella(c(analysis_files("aa", "Survival"),
                       list("data-raw/non-rda/listed.omv" = "umbrella", "data/extra.omv" = "umbrella")))
  d <- module_dir("jsurvival")
  write_tree(d, list("jamovi/0000.yaml" = c("datasets:", "  - name: Listed", "    path: listed.omv",
                                            "  - name: Gone", "    path: gone.omv"),
                     "data/listed.omv" = "example analysis saved in the submodule"))
  reg <- fixture_registry(u, list(jsurvival = list(directory = d, menu_groups = "Survival", data_files = "extra.omv")))
  mp <- plan_env$compute_distribution_plan(reg)$modules$jsurvival
  testthat::expect_false(any(grepl("\\.omv$", c(mp$files$dest, mp$delete))))
  testthat::expect_true(any(grepl("data_files.*extra\\.omv", mp$warnings)))
  testthat::expect_true(any(grepl("missing from data/: gone\\.omv", mp$warnings)))
  testthat::expect_false(any(grepl("listed\\.omv", mp$warnings)))
})

testthat::test_that("apply: writes and prunes the plan, drops a stale Collate, enables roxygen markdown, and a second plan is a no-op", {
  skip_if_plan_missing()
  utils_path <- testthat::test_path("..", "..", "_updateModules_utils.R")
  testthat::skip_if_not(file.exists(utils_path))
  testthat::skip_if_not_installed("desc")
  sys.source(utils_path, envir = plan_env)
  u <- base_umbrella(c(analysis_files("aa", "Survival", b = "f <- function() .h()"),
                       list("R/utils-h.R" = ".h <- function() 1")))
  d <- module_dir("jsurvival")
  write_tree(d, list("R/gone.b.R" = "x", "R/zzz_imports.R" = "# hand",
                     DESCRIPTION = c("Package: jsurvival", "Version: 0.0.1", "Collate:", "    'gone.b.R'")))
  reg <- fixture_registry(u, list(jsurvival = list(directory = d, menu_groups = "Survival")))
  mp <- plan_env$compute_distribution_plan(reg)$modules$jsurvival
  capture.output(plan_env$apply_distribution_plan(mp, reg))
  testthat::expect_true(all(file.exists(file.path(d, c("R/aa.b.R", "R/utils-h.R", "jamovi/aa.u.yaml", "tests/testthat.R")))))
  testthat::expect_false(file.exists(file.path(d, "R/gone.b.R")))
  testthat::expect_true(file.exists(file.path(d, "R/zzz_imports.R")))
  testthat::expect_identical(unname(desc::desc_get_version(file.path(d, "DESCRIPTION"))), package_version("9.9.9"))
  testthat::expect_false(desc::desc_has_fields("Collate", file = file.path(d, "DESCRIPTION")))
  testthat::expect_identical(unname(desc::desc_get("Roxygen", file = file.path(d, "DESCRIPTION"))), "list(markdown = TRUE)")
  again <- plan_env$compute_distribution_plan(reg)$modules$jsurvival
  df <- plan_env$diff_module(again, reg)
  testthat::expect_true(all(df$action == "same"))
  changes <- plan_env$.analysis_changes(plan_env$diff_module(mp, reg))
  testthat::expect_length(changes$added, 0)
})

testthat::test_that("prune: a bare analyses: left by an earlier run is repaired to an empty list", {
  utils_path <- testthat::test_path("..", "..", "_updateModules_utils.R")
  testthat::skip_if_not(file.exists(utils_path))
  env <- new.env(parent = globalenv())
  sys.source(utils_path, envir = env)
  d <- file.path(tempfile("jt"), "JamoviTest")
  write_tree(d, list("jamovi/0000.yaml" = c("---", "name: JamoviTest", "version: 1.0.0", "analyses:",
                                             "usesNative: true", "...")))
  testthat::expect_null(yaml::read_yaml(file.path(d, "jamovi", "0000.yaml"))$analyses)
  capture.output(env$prune_orphan_analyses(d))
  zero <- yaml::read_yaml(file.path(d, "jamovi", "0000.yaml"))
  testthat::expect_true(is.list(zero$analyses) && length(zero$analyses) == 0)
  testthat::expect_identical(zero$usesNative, TRUE)
})

# set_analysis_versions(): OncoPath shipped DESCRIPTION 1.0.82.07 beside four .a.yaml still
# claiming 1.0.81, which its own library-audit test fails on. The updater now rewrites the
# umbrella .a.yaml for the analyses that ship -- and ONLY those, because the umbrella also
# carries hundreds of drafts whose versions are deliberately their own.
testthat::test_that("set_analysis_versions rewrites only the .a.yaml it is handed", {
  utils_path <- testthat::test_path("..", "..", "_updateModules_utils.R")
  testthat::skip_if_not(file.exists(utils_path))
  env <- new.env(parent = globalenv())
  sys.source(utils_path, envir = env)

  d <- tempfile("av"); dir.create(d)
  mk <- function(n, v) {
    p <- file.path(d, paste0(n, ".a.yaml"))
    writeLines(c("---", paste0("name: ", n), "title: X",
                 paste0("version: '", v, "'"), "jas: '1.2'"), p)
    p
  }
  stale <- mk("shipped_stale", "1.0.81")
  fresh <- mk("shipped_fresh", "1.0.82")
  draft <- mk("draft_only", "1.0.0")

  changed <- env$set_analysis_versions(c(stale, fresh), "1.0.82.07")

  ver <- function(p) grep("^version:", readLines(p, warn = FALSE), value = TRUE)
  # x.y.z: jamovi rejects a 4-component analysis version
  testthat::expect_identical(ver(stale), "version: '1.0.82'")
  # already correct -> rewritten identically, so not reported as changed
  testthat::expect_identical(ver(fresh), "version: '1.0.82'")
  testthat::expect_identical(basename(changed), "shipped_stale.a.yaml")
  # never handed in, so never touched
  testthat::expect_identical(ver(draft), "version: '1.0.0'")
  # nothing but the version line moves
  testthat::expect_identical(readLines(stale, warn = FALSE)[c(1, 2, 3, 5)],
                             c("---", "name: shipped_stale", "title: X", "jas: '1.2'"))
  # idempotent, and a path that does not exist is skipped rather than erroring
  testthat::expect_length(env$set_analysis_versions(c(stale, fresh), "1.0.82.07"), 0)
  testthat::expect_length(env$set_analysis_versions(file.path(d, "absent.a.yaml"), "1.0.82.07"), 0)
})

testthat::test_that("planned_analysis_yaml returns the umbrella .a.yaml sources that ship", {
  utils_path <- testthat::test_path("..", "..", "_updateModules_utils.R")
  testthat::skip_if_not(file.exists(utils_path))
  env <- new.env(parent = globalenv())
  sys.source(utils_path, envir = env)

  plan <- list(modules = list(
    list(files = data.frame(
      src  = c("/U/jamovi/a.a.yaml", "/U/R/a.b.R", "/U/jamovi/a.r.yaml"),
      dest = c("jamovi/a.a.yaml", "R/a.b.R", "jamovi/a.r.yaml"),
      stringsAsFactors = FALSE)),
    # the same analysis shipped to a second module must not be listed twice
    list(files = data.frame(
      src  = c("/U/jamovi/a.a.yaml", "/U/jamovi/b.a.yaml"),
      dest = c("jamovi/a.a.yaml", "jamovi/b.a.yaml"),
      stringsAsFactors = FALSE)),
    list(files = NULL)))

  testthat::expect_identical(env$planned_analysis_yaml(plan),
                             c("/U/jamovi/a.a.yaml", "/U/jamovi/b.a.yaml"))
})

# prune_imports guard -------------------------------------------------------------
# prune_configured_module_imports() deletes a package from the generated DESCRIPTION
# unconditionally. A stale entry is therefore invisible until users hit it: `magrittr` was
# pruned from OncoPath on 2026-09-16 and `waterfall` could not run in jamovi at all. The
# planner now re-derives every entry against the files the module actually ships, so a wrong
# entry is a plan error and --dry-run reports it before anything is written.
#
# There is deliberately no test here against the real _updateModules_config.yaml: reproducing
# what each module ships needs the five sibling repos on disk, and `Rscript _updateModules.R
# --dry-run` already IS that check. These cover the detector's logic.

prune_fixture <- function(body, prune, group = "Survival") {
  u <- base_umbrella(analysis_files("aa", group, b = body))
  d <- module_dir("jsurvival")
  write_tree(d, list("R/zzz_imports.R" = "# hand"))
  plan_env$compute_distribution_plan(
    fixture_registry(u, list(jsurvival = list(directory = d, menu_groups = "Survival",
                                              prune_imports = as.list(prune)))))$errors
}

testthat::test_that("prune guard: a pruned package called as pkg:: in a shipped file is a plan error", {
  skip_if_plan_missing()
  errs <- prune_fixture("f <- function(x) vcd::Kappa(x)", "vcd")
  testthat::expect_true(any(grepl("prune_imports would remove vcd", errs, fixed = TRUE)))
})

testthat::test_that("prune guard: a roxygen @importFrom tag in a shipped file is a plan error", {
  skip_if_plan_missing()
  errs <- prune_fixture(c("#' @importFrom vcd Kappa", "f <- function(x) 1"), "vcd")
  testthat::expect_true(any(grepl("prune_imports would remove vcd", errs, fixed = TRUE)))
})

testthat::test_that("prune guard: requireNamespace-guarded use still blocks the prune", {
  skip_if_plan_missing()
  # jamovi installs Imports and never Suggests, so pruning a guarded package does not make the
  # capability optional -- it makes it dead for every user.
  errs <- prune_fixture(
    'f <- function() if (requireNamespace("vcd", quietly = TRUE)) vcd::Kappa(1) else NULL', "vcd")
  testthat::expect_true(any(grepl("prune_imports would remove vcd", errs, fixed = TRUE)))
})

testthat::test_that("prune guard: a pkg:: call in a formals DEFAULT still blocks the prune", {
  skip_if_plan_missing()
  # Formals are a pairlist, not a call, so the usage walker used to step straight over a
  # default value and report nothing. Found by the 2026-09-22 adversarial review of this guard.
  errs <- prune_fixture(".ccc <- function(x, engine = vcd::Kappa) engine(x)", "vcd")
  testthat::expect_true(any(grepl("prune_imports would remove vcd", errs, fixed = TRUE)))
})

testthat::test_that("prune guard: a parameter with no default does not error the walker", {
  skip_if_plan_missing()
  # The empty symbol must never be bound to a variable -- referencing it raises
  # "argument is missing, with no default" and would abort the whole plan.
  testthat::expect_length(prune_fixture("f <- function(a, b, c) a + b + c", "vcd"), 0)
})

testthat::test_that("prune guard: a pkg:: mention in a COMMENT is not a use", {
  skip_if_plan_missing()
  # The scan parses, so comments are gone before anything is recorded. A grep implementation
  # would wrongly block robustbase (ClinicoPathDescriptives) and psych (OncoPath), whose only
  # shipped-file hits are comment lines.
  testthat::expect_length(prune_fixture(c("# psych::ICC() is what this reimplements", "f <- function(x) x"),
                                        "psych"), 0)
})

testthat::test_that("prune guard: a package no shipped file uses is pruned without complaint", {
  skip_if_plan_missing()
  testthat::expect_length(prune_fixture("f <- function(x) stats::sd(x)", "vcd"), 0)
})

testthat::test_that("prune guard: only files THIS module ships count", {
  skip_if_plan_missing()
  # `bb` is menuGroup SurvivalD -- umbrella-only, shipped nowhere. Its vcd:: call must not
  # block jsurvival's legitimate prune, or every prune entry in the config would be unusable.
  u <- base_umbrella(c(analysis_files("aa", "Survival", b = "f <- function(x) stats::sd(x)"),
                       analysis_files("bb", "SurvivalD", b = "g <- function(x) vcd::Kappa(x)")))
  d <- module_dir("jsurvival")
  write_tree(d, list("R/zzz_imports.R" = "# hand"))
  reg <- fixture_registry(u, list(jsurvival = list(directory = d, menu_groups = "Survival",
                                                   prune_imports = list("vcd"))))
  testthat::expect_length(plan_env$compute_distribution_plan(reg)$errors, 0)
})

testthat::test_that("verified regressions follow routing without broad test copying", {
  skip_if_plan_missing()
  u <- base_umbrella(c(analysis_files("aa", "Survival"), analysis_files("bb", "SurvivalT"),
    list("tests/testthat/helper-aa.R" = "ns <- asNamespace(\"ClinicoPath\")",
         "tests/testthat/test-aa-release.R" = "ClinicoPath::aa()",
         "tests/testthat/test-bb-release.R" = "ClinicoPath::bb()")))
  reg <- fixture_registry(u, list(
    jsurvival = list(directory = module_dir("jsurvival"), menu_groups = "Survival"),
    JamoviTest = list(directory = module_dir("JamoviTest"), menu_group_suffix = "T")),
    extra = list(modes = list(copy_test_files = FALSE, verified_test_files = list(
      aa = c("helper-aa.R", "test-aa-release.R"), bb = "test-bb-release.R"))))
  plan <- plan_env$compute_distribution_plan(reg)
  testthat::expect_length(plan$errors, 0)
  shipped <- function(m) plan$modules[[m]]$files$dest
  testthat::expect_true("tests/testthat/test-aa-release.R" %in% shipped("jsurvival"))
  testthat::expect_false("tests/testthat/test-bb-release.R" %in% shipped("jsurvival"))
  testthat::expect_true("tests/testthat/test-bb-release.R" %in% shipped("JamoviTest"))
  testthat::expect_false("tests/testthat/test-aa-release.R" %in% shipped("JamoviTest"))
  # a verified test may bring its helper; asNamespace() is renamed like pkg:: (meddecide agreement, 2026-10-21)
  testthat::expect_true("tests/testthat/helper-aa.R" %in% shipped("jsurvival"))
  testthat::expect_identical(plan_env$rename_namespace('ns <- asNamespace("ClinicoPath")', "jsurvival"),
                             'ns <- asNamespace("jsurvival")')
  reg$config$modes$copy_test_files <- TRUE
  broad <- plan_env$compute_distribution_plan(reg)
  testthat::expect_false(anyDuplicated(broad$modules$jsurvival$files$dest) > 0)
  reg$config$modes$copy_test_files <- FALSE
  reg$config$modes$verified_test_files$aa <- "missing.R"
  testthat::expect_match(paste(plan_env$compute_distribution_plan(reg)$errors, collapse = " "),
                         "invalid verified test file: missing.R", fixed = TRUE)
})


testthat::test_that("generated test runners default to edition 3 and preserve an explicit edition", {
  skip_if_plan_missing()
  d <- module_dir("example")
  plan_env$ensure_testthat_runner(d)
  desc_file <- file.path(d, "DESCRIPTION")
  testthat::expect_identical(unname(read.dcf(desc_file)[1, "Config/testthat/edition"]), "3")
  testthat::expect_true(file.exists(file.path(d, "tests", "testthat.R")))
  desc::desc_set("Config/testthat/edition" = "2", file = desc_file)
  plan_env$ensure_testthat_runner(d)
  testthat::expect_identical(unname(read.dcf(desc_file)[1, "Config/testthat/edition"]), "2")
})

testthat::test_that("a sibling patch release survives distribution without versioning its peers", {
  skip_if_plan_missing()
  u <- base_umbrella(c(analysis_files("first", "One"), analysis_files("second", "Two")))
  reg <- fixture_registry(u, list(
    one = list(directory = module_dir("one"), menu_groups = "One",
               minimum_release = list(version = "9.9.10", date = "2026-01-02")),
    two = list(directory = module_dir("two"), menu_groups = "Two")))
  plan <- plan_env$compute_distribution_plan(reg)
  testthat::expect_length(plan$errors, 0)
  testthat::expect_equal(plan$modules$one$description$version, "9.9.10")
  testthat::expect_equal(plan$modules$one$description$date, "2026-01-02")
  testthat::expect_equal(plan$modules$two$description$version, "9.9.9")
  testthat::expect_equal(plan$modules$two$description$date, "2026-01-01")
  groups <- plan_env$analysis_version_groups(plan)
  testthat::expect_equal(basename(groups[["9.9.10"]]), "first.a.yaml")
  testthat::expect_equal(basename(groups[["9.9.9"]]), "second.a.yaml")
  reg$config$new_version <- "9.9.10"
  same <- plan_env$compute_distribution_plan(reg)
  testthat::expect_equal(same$modules$one$description$date, "2026-01-02")
  testthat::expect_equal(same$modules$two$description$date, "2026-01-01")
  reg$config$new_date <- "2026-01-03"
  later <- plan_env$compute_distribution_plan(reg)
  testthat::expect_equal(later$modules$one$description$date, "2026-01-03")
  reg$config$new_version <- "9.10.0.01"
  reg$config$new_date <- "2026-01-03"
  newer <- plan_env$compute_distribution_plan(reg)
  testthat::expect_equal(newer$modules$one$description$version, "9.10.0.01")
  testthat::expect_equal(newer$modules$one$description$date, "2026-01-03")
  testthat::expect_setequal(basename(plan_env$analysis_version_groups(newer)[["9.10.0"]]),
                            c("first.a.yaml", "second.a.yaml"))
})

# library-audit 2026-12-29 OncoPath [LOW]: OncoPath 1.2.2 was stamped, tagged and released with no
# NEWS.md heading. The bump is now a plan error, so --dry-run shows it and nothing is written.
testthat::test_that("a published version needs its NEWS.md heading before the version is stamped", {
  skip_if_plan_missing()
  u <- base_umbrella(analysis_files("aa", "One"))
  dir <- module_dir("one")
  reg <- fixture_registry(u, list(one = list(directory = dir, menu_groups = "One")))
  errors <- function() plan_env$compute_distribution_plan(reg)$errors
  news <- function(...) writeLines(c(...), file.path(dir, "NEWS.md"))
  # Another version's digits, and the version in the text only, are not a heading for it.
  news("# one 9.9.90 (2026-01-01)", "# one 9.9.9.1", "", "* 9.9.9 fixes a label")
  testthat::expect_match(errors(), "one: NEWS.md has no heading for 9.9.9", fixed = TRUE)
  news("# one 9.9.9 (2026-01-01)", "", "* fixes a label")
  testthat::expect_length(errors(), 0)
  # A four-part development version is never published.
  reg$config$new_version <- "9.9.10.01"
  testthat::expect_length(errors(), 0)
})

# 2026-12-27: a ggstatsplot 1.1.4 fix committed only in jjstatsplot was replaced by the older umbrella
# files at the next version bump. A module file that this repository never held now stops the run.
edit_fixture <- function(b = c("f <- function(x) {", "  x + 1", "}"), extra = list()) {
  u <- base_umbrella(c(analysis_files("aa", "One", b = b), extra))
  dir <- module_dir("one")
  reg <- fixture_registry(u, list(one = c(list(directory = dir, menu_groups = "One"),
                                          if (length(extra)) list(i18n_files = "tr.po"))))
  git <- function(...) system2("git", c("-C", shQuote(u), "-c", "user.name=t", "-c", "user.email=t@example.org",
                                        "-c", "commit.gpgsign=false", ...), stdout = TRUE, stderr = TRUE)
  git("init", "-q")
  commit <- function() { git("add", "-A"); git("commit", "-q", "-m", "x") }
  commit()
  plan <- function() plan_env$compute_distribution_plan(reg)$modules$one
  mp <- plan()
  for (i in seq_len(nrow(mp$files))) {        # what a run would have left, without the updater's record
    lines <- plan_env$render_entry(mp$files[i, ], mp, reg)
    if (is.null(lines)) lines <- readLines(mp$files$src[i], warn = FALSE)
    write_tree(dir, setNames(list(lines), mp$files$dest[i]))
  }
  list(u = u, dir = dir, reg = reg, commit = commit, plan = plan,
       umbrella = function(p, l) writeLines(l, file.path(u, p)),
       module = function(p, l) writeLines(l, file.path(dir, p)),
       edits = function() { mp <- plan(); plan_env$module_edits(mp, reg, plan_env$diff_module(mp, reg)) })
}

testthat::test_that("module edits: a fix made only in the module is found; an older copy is not", {
  skip_if_plan_missing()
  testthat::skip_if(!nzchar(Sys.which("git")), "git is not available")
  fx <- edit_fixture()
  testthat::expect_length(fx$edits(), 0)
  # The module is merely behind: its copy is a version this repository committed.
  fx$umbrella("R/aa.b.R", c("f <- function(x) {", "  x + 2", "}"))
  testthat::expect_length(fx$edits(), 0)
  # The module has its own fix on top of the old copy.
  fx$module("R/aa.b.R", c("f <- function(x) {", "  if (is.null(x)) return(NULL)", "  x + 1", "}"))
  got <- fx$edits()
  testthat::expect_named(got, "R/aa.b.R")
  testthat::expect_match(got, "1 line added, 0 removed", fixed = TRUE)
  testthat::expect_match(got, "if (is.null(x)) return(NULL)", fixed = TRUE)
  # Bringing the fix here clears it, although this exact file was never in the module.
  fx$umbrella("R/aa.b.R", c("f <- function(x) {", "  if (is.null(x)) return(NULL)", "  x + 2", "}"))
  testthat::expect_length(fx$edits(), 0)
})

testthat::test_that("module edits: removed, repeated and reordered lines count as edits", {
  skip_if_plan_missing()
  testthat::skip_if(!nzchar(Sys.which("git")), "git is not available")
  old <- c("a <- 1", "g()", "b <- 2", "c <- 3")
  fx <- edit_fixture(old)
  fx$umbrella("R/aa.b.R", c(old, "d <- 4"))
  fx$module("R/aa.b.R", old[-2])
  testthat::expect_match(fx$edits(), "0 lines added, 1 removed", fixed = TRUE)
  fx$module("R/aa.b.R", c(old, "g()"))
  testthat::expect_match(fx$edits(), "1 line added, 0 removed", fixed = TRUE)
  fx$module("R/aa.b.R", rev(old))
  testthat::expect_match(fx$edits(), "reordered", fixed = TRUE)
})

testthat::test_that("module edits: package name and analysis version are the updater's own changes", {
  skip_if_plan_missing()
  testthat::skip_if(!nzchar(Sys.which("git")), "git is not available")
  fx <- edit_fixture("ClinicoPath::f()")
  testthat::expect_identical(readLines(file.path(fx$dir, "R/aa.b.R")), "one::f()")
  fx$umbrella("R/aa.b.R", "ClinicoPath::g()")
  fx$module("jamovi/aa.a.yaml", c("name: aa", "menuGroup: One", "version: '1.0.0'"))
  fx$umbrella("jamovi/aa.a.yaml", c("name: aa", "menuGroup: One", "version: '1.0.1'"))
  testthat::expect_length(fx$edits(), 0)
})

testthat::test_that("module edits: files the run would delete are checked, generated ones are not", {
  skip_if_plan_missing()
  testthat::skip_if(!nzchar(Sys.which("git")), "git is not available")
  fx <- edit_fixture()
  fx$module("R/own-helper.R", "own <- function() 1")
  fx$module("R/data_old.R", c("# GENERATED by _updateModules.R -- do not edit. x", '"old"'))
  fx$module("R/zz.h.R", "# generated header")
  testthat::expect_setequal(fx$plan()$delete, c("R/own-helper.R", "R/data_old.R", "R/zz.h.R"))
  testthat::expect_named(fx$edits(), "R/own-helper.R")
})

testthat::test_that("module edits: a translation made only in the module is found, a rewrapped one is not", {
  skip_if_plan_missing()
  testthat::skip_if(!nzchar(Sys.which("git")), "git is not available")
  po <- function(one, two) c('msgid ""', 'msgstr "Language: tr\\n"', "", 'msgid "One"', one, "", 'msgid "Two"', two)
  fx <- edit_fixture(extra = list("jamovi/i18n/tr.po" = po('msgstr "Bir"', 'msgstr ""')))
  fx$module("jamovi/i18n/tr.po", po(c('msgstr ""', '"Bir"'), 'msgstr ""'))
  testthat::expect_length(fx$edits(), 0)
  fx$umbrella("jamovi/i18n/tr.po", po('msgstr "Tek"', 'msgstr ""'))   # corrected here; the module is behind
  testthat::expect_length(fx$edits(), 0)
  fx$module("jamovi/i18n/tr.po", po('msgstr "Bir"', c('msgstr ""', '"\u0130ki"')))
  testthat::expect_named(fx$edits(), "jamovi/i18n/tr.po")
  testthat::expect_match(fx$edits(), "1 translation", fixed = TRUE)
})

testthat::test_that("module edits: a rerun after uncommitted changes here is not an edit", {
  skip_if_plan_missing()
  testthat::skip_if(!nzchar(Sys.which("git")), "git is not available")
  fx <- edit_fixture()
  fx$umbrella("R/aa.b.R", "draft <- 1")
  mp <- fx$plan()
  utils::capture.output(plan_env$apply_distribution_plan(mp, fx$reg))
  fx$umbrella("R/aa.b.R", "draft <- 2")
  testthat::expect_length(fx$edits(), 0)
  # An edit made after that run is still found.
  fx$module("R/aa.b.R", c("draft <- 1", "fix <- TRUE"))
  testthat::expect_named(fx$edits(), "R/aa.b.R")
})

testthat::test_that("the updater stops on a module edit, writes nothing, and --overwrite names the file to drop", {
  skip_if_plan_missing()
  testthat::skip_if(!nzchar(Sys.which("git")), "git is not available")
  fx <- edit_fixture()
  fx$module("R/aa.b.R", "fix <- TRUE")
  writeLines("# one 9.9.9 (2026-01-01)", file.path(fx$dir, "NEWS.md"))
  run <- function(...) {
    out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", shQuote(normalizePath(testthat::test_path("..", "..", "_updateModules.R"))),
        paste0("--config=", shQuote(file.path(fx$u, "_updateModules_config.yaml"))), ...), stdout = TRUE, stderr = TRUE))
    list(status = attr(out, "status") %||% 0L, out = paste(out, collapse = "\n"))
  }
  `%||%` <- function(x, y) if (is.null(x)) y else x
  stopped <- run("--no-install")
  testthat::expect_equal(stopped$status, 1L)
  testthat::expect_match(stopped$out, "--overwrite=one/R/aa.b.R", fixed = TRUE)
  testthat::expect_identical(readLines(file.path(fx$dir, "R/aa.b.R")), "fix <- TRUE")
  testthat::expect_equal(run("--dry-run", "--overwrite=one/R/aa.b.R")$status, 0L)
  testthat::expect_equal(run("--dry-run", "--overwrite=two/R/aa.b.R")$status, 1L)
})
