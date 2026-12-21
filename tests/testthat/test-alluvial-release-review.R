# Regression cover for the defects found during the alluvial release review.
# The first block fails against the pre-review backend; the rest guard behaviour
# that was already correct and that the review depended on.

library(testthat)

al <- function(d, ...) {
  args <- list(data = d, condensationvar = NULL, fillGgalluvial = NULL, weight = NULL)
  do.call(alluvial, utils::modifyList(args, list(...)))
}
al_txt <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]*>", " ", as.character(x)))

al_priv <- function(d, ...) {
  ns <- asNamespace("ClinicoPath")
  get("alluvialClass", ns)$new(
    options = get("alluvialOptions", ns)$new(...), data = d)$.__enclos_env__$private
}

test_that("variables dropped by the maximum-variables cap are named", {
  # plot_vars <- head(vars, maxvars) discarded the rest silently. A user who
  # selected twelve time points saw a diagram of eight with no way to tell which
  # stages were missing; the only hint was the flow-count notice, whose
  # arithmetic (3^8 = 6561) quietly reflected eight.
  set.seed(4); n <- 120
  d <- as.data.frame(setNames(
    lapply(1:12, function(i) factor(sample(c("A", "B", "C"), n, TRUE))),
    paste0("V", 1:12)))

  notices <- al_txt(.native_notice_text(al(d, vars = paste0("V", 1:12))))

  expect_match(notices, "Variables not shown")
  expect_match(notices, "first 8 of 12")
  expect_match(notices, "V9, V10, V11, V12")
  expect_match(notices, "Maximum variables")
})

test_that("no truncation notice appears when every variable fits", {
  set.seed(4); n <- 60
  d <- as.data.frame(setNames(
    lapply(1:3, function(i) factor(sample(c("A", "B"), n, TRUE))), paste0("V", 1:3)))

  expect_false(grepl("Variables not shown",
                     al_txt(.native_notice_text(al(d, vars = paste0("V", 1:3))))))

  # and raising the cap includes them
  d12 <- as.data.frame(setNames(
    lapply(1:10, function(i) factor(sample(c("A", "B"), n, TRUE))), paste0("V", 1:10)))
  expect_false(grepl("Variables not shown",
                     al_txt(.native_notice_text(al(d12, vars = paste0("V", 1:10), maxvars = 10)))))
})

test_that("weighted flows sum exactly to a hand aggregation", {
  set.seed(8); n <- 60
  d <- data.frame(T1 = factor(sample(c("Rem", "Prog"), n, TRUE)),
                  T2 = factor(sample(c("Rem", "Prog"), n, TRUE)),
                  w  = sample(1:5, n, TRUE))
  d$w[1:9] <- NA

  agg <- al_priv(d, vars = c("T1", "T2"), weight = "w")$.aggregateDataForGgalluvial(
    d, c("T1", "T2"), "w")
  hand <- stats::aggregate(w ~ T1 + T2, data = d[!is.na(d$w), ], FUN = sum)

  expect_equal(nrow(agg), nrow(hand))
  key <- function(x) paste(x$T1, x$T2)
  expect_equal(agg$w[order(key(agg))], hand$w[order(key(hand))])
  expect_equal(sum(agg$w), sum(d$w, na.rm = TRUE))
})

test_that("cases with a missing weight are disclosed", {
  set.seed(8); n <- 60
  d <- data.frame(T1 = factor(sample(c("Rem", "Prog"), n, TRUE)),
                  T2 = factor(sample(c("Rem", "Prog"), n, TRUE)),
                  w  = sample(1:5, n, TRUE))
  d$w[1:9] <- NA

  notices <- al_txt(.native_notice_text(al(d, vars = c("T1", "T2"), weight = "w",
                       engine = "ggalluvial")))
  expect_match(notices, "Missing Weights")
  expect_match(notices, "9 of 60 input rows (15%)", fixed = TRUE)
})

test_that("missing values become a visible stratum by default, not a silent drop", {
  # excl = FALSE is the default. All rows must survive, with NA shown as its own
  # category rather than quietly removed.
  set.seed(6); n <- 100
  d <- data.frame(T1 = factor(sample(c("Rem", "Prog"), n, TRUE)),
                  T2 = factor(sample(c("Rem", "Prog"), n, TRUE)))
  d$T2[1:12] <- NA

  kept <- al_priv(d, vars = c("T1", "T2"))$.handleMissingValues(
    d, c("T1", "T2"), exclude = FALSE)

  expect_equal(nrow(kept), n)
  expect_equal(sum(is.na(kept$T2)), 0L)
  expect_true("(Missing)" %in% levels(kept$T2))
})

test_that("excluding missing values reports the exact case loss", {
  set.seed(6); n <- 100
  d <- data.frame(T1 = factor(sample(c("Rem", "Prog"), n, TRUE)),
                  T2 = factor(sample(c("Rem", "Prog"), n, TRUE)))
  d$T2[1:12] <- NA

  # Reported once, in the "How to read this diagram" notice (the former HTML
  # "Data Validation" panel duplicated it and is gone).
  warn <- al_txt(.native_notice_text(al(d, vars = c("T1", "T2"), excl = TRUE)))
  expect_match(warn, "12 of 100 rows had a missing value")
  expect_match(warn, "remaining 88 rows")
  expect_equal(sum(complete.cases(d)), 88L)
})

test_that("a continuous variable is refused with an actionable message", {
  # Alluvial strata must be categorical; silently binning a lab value would
  # change what the diagram means.
  set.seed(4); n <- 120
  d <- data.frame(grp = factor(sample(c("X", "Y"), n, TRUE)), lab = rnorm(n, 100, 20))

  res <- al(d, vars = c("grp", "lab"))
  warn <- al_txt(.native_notice_text(res))
  expect_true(.native_notice_has(res, "ERROR", "Continuous Variable Not Allowed"))
  expect_null(res$plot$state)
  expect_match(warn, "lab")
  expect_match(warn, "categorize")
})

test_that("the condensation plot handles special-character names and tied variables cleanly", {
  # Direct greedy condensation avoids easyalluvial::plot_condensation()'s tidy-eval
  # failure on character names and its stable-sort bar-doubling bug under ties.
  d_tie <- data.frame(
    "stage/2020" = factor(c(rep("Low", 6), rep("High", 4))),
    "grade (1)"  = factor(c(rep("G1", 4), rep("G2", 2), rep("G1", 4))),
    "grade copy" = factor(c(rep("G1", 4), rep("G2", 2), rep("G1", 4))),
    "resp%"      = factor(c("CR", "CR", "CR", "PR", "CR", "CR", "CR", "CR", "PR", "PR")),
    check.names = FALSE
  )
  ns <- asNamespace("ClinicoPath")
  opts <- get("alluvialOptions", ns)$new(
    vars = names(d_tie), condensationvar = "stage/2020",
    fillGgalluvial = NULL, weight = NULL
  )
  a <- get("alluvialClass", ns)$new(options = opts, data = d_tie)
  a$run()
  cd <- a$results$plot2$state$cond_data
  cd_n <- cd[cd$key == "Number of distinct paths", ]
  expect_equal(nrow(cd_n), 3L)
  expect_equal(length(unique(cd_n$comb_str)), 3L)
  expect_equal(cd_n$value, c(3, 3, 5))
  expect_true(any(grepl("resp%", as.character(cd_n$comb_str), fixed = TRUE)))
})

# ---- /check-function pass (2026-09-03) ---------------------------------------

test_that("variable names with spaces and punctuation reach both engines, the weight formula and the condensation panel", {
  set.seed(11); n <- 60
  d <- data.frame(
    "tumour grade"  = factor(sample(c("G1", "G2", "G3"), n, TRUE)),
    "stage/2020"    = factor(sample(c("I", "II", "III"), n, TRUE)),
    "resp (RECIST)" = factor(sample(c("CR", "PR", "SD"), n, TRUE)),
    "wt%"           = runif(n, 1, 3),
    check.names = FALSE)
  vars <- c("tumour grade", "stage/2020", "resp (RECIST)")
  ns <- asNamespace("ClinicoPath")
  obj <- function(...) {
    get("alluvialClass", ns)$new(options = get("alluvialOptions", ns)$new(...), data = d)
  }
  # The renderers catch every error and draw an explanation into the image, so a
  # plain "returned TRUE" proves nothing. Turn that fallback into an error.
  draw <- function(a, item, fn) {
    priv <- a$.__enclos_env__$private
    unlockBinding(".messagePlot", priv)
    priv$.messagePlot <- function(text) stop("render fell back to a message plot: ", text)
    lockBinding(".messagePlot", priv)
    f <- tempfile(fileext = ".png"); grDevices::png(f)
    on.exit(grDevices::dev.off(), add = TRUE)
    priv[[fn]](a$results[[item]], ggtheme = ggplot2::theme_gray(), theme = list())
  }

  a <- obj(vars = vars, condensationvar = "stage/2020", fillGgalluvial = NULL, weight = NULL)
  a$.__enclos_env__$private$.run()
  expect_false(is.null(a$results$plot$state))
  expect_false(is.null(a$results$plot2$state))
  expect_no_error(draw(a, "plot", ".plot"))
  expect_no_error(draw(a, "plot2", ".plot2"))

  # GG Alluvial: the weight goes through constructFormula()/asFormula() into
  # aggregate(), the fill and axes through rlang::sym()
  b <- obj(vars = vars, engine = "ggalluvial", weight = "wt%", fillGgalluvial = "resp (RECIST)",
           condensationvar = NULL, showCounts = TRUE, labelNodes = TRUE, colorPalette = "dark2")
  b$.__enclos_env__$private$.run()
  expect_false(is.null(b$results$plot$state))
  expect_false(grepl("ERROR", .native_notice_text(b$results)))
  expect_no_error(draw(b, "plot", ".plot"))
  agg <- b$results$plot$state$data
  expect_equal(sum(agg[["wt%"]]), sum(d[["wt%"]]))
})

test_that("the flow table lists every path with counts that match table(), commonest first", {
  set.seed(21); n <- 90
  d <- data.frame(A = factor(sample(c("a1", "a2"), n, TRUE)), B = factor(sample(c("b1", "b2", "b3"), n, TRUE)))
  res <- al(d, vars = c("A", "B"), showFlowTable = TRUE)
  ft <- res$flowTable$asDF
  ref <- as.data.frame(table(paste(d$A, d$B, sep = " \u{2192} ")), stringsAsFactors = FALSE)
  expect_equal(nrow(ft), nrow(ref))
  expect_equal(sum(ft$n), n)
  expect_equal(ft$n, sort(ref$Freq, decreasing = TRUE))
  expect_equal(ft$n[match(ref$Var1, ft$path)], ref$Freq)
  expect_equal(sum(ft$pct), 1)
  expect_match(al_txt(.native_notice_text(res)), "Commonest path: ")
  expect_match(al_txt(.native_notice_text(res)), paste0("\\(", max(ref$Freq), " of ", n, " cases"))
  # off by default: no rows are built
  expect_equal(nrow(al(d, vars = c("A", "B"))$flowTable$asDF), 0L)
})

test_that("a weighted flow table carries exact weight totals and orders by weight", {
  set.seed(22); n <- 60
  d <- data.frame(A = factor(sample(c("x", "y"), n, TRUE)), B = factor(sample(c("p", "q"), n, TRUE)),
                  w = sample(1:9, n, TRUE))
  d$w[1:5] <- NA
  res <- al(d, vars = c("A", "B"), engine = "ggalluvial", weight = "w", showFlowTable = TRUE)
  ft <- res$flowTable$asDF
  ref <- tapply(d$w, paste(d$A, d$B, sep = " \u{2192} "), sum, na.rm = TRUE)
  expect_equal(ft$w[match(names(ref), ft$path)], as.numeric(ref))
  expect_equal(ft$w, sort(as.numeric(ref), decreasing = TRUE))
  expect_equal(sum(ft$n), n - 5L)   # cases are the rows the ribbons are drawn from: no-weight rows excluded
  expect_true(res$flowTable$getColumn("w")$visible)
  # under the Easy engine the weight is ignored, so the column stays hidden
  res_easy <- al(d, vars = c("A", "B"), weight = "w", showFlowTable = TRUE)
  expect_false(res_easy$flowTable$getColumn("w")$visible)
  expect_match(al_txt(.native_notice_text(res)), "weight total")
})

test_that("NaN in a numeric axis variable is rejected rather than plotted as a literal NaN stratum", {
  d <- data.frame(
    NumAxis = c(1, 2, NaN, 1, 2, 1),
    CatAxis = factor(c("A", "B", "A", "B", "A", "B"))
  )
  for (excl_flag in c(FALSE, TRUE)) {
    res <- al(d, vars = c("NumAxis", "CatAxis"), excl = excl_flag, showFlowTable = TRUE)
    expect_null(res$plot$state)
    expect_equal(nrow(res$flowTable$asDF), 0L)
    expect_match(al_txt(.native_notice_text(res)), "Non-finite Variable Values")
    expect_match(al_txt(.native_notice_text(res)), "NaN or Inf")
  }
})

test_that("NaN in a numeric condensation variable hides plot2 with warning while keeping main plot", {
  d <- data.frame(
    A = factor(c("x", "x", "y", "y", "x", "y")),
    B = factor(c("p", "q", "p", "q", "q", "p")),
    CondNum = c(10, 20, NaN, 10, 20, 10)
  )
  res <- al(d, vars = c("A", "B"), condensationvar = "CondNum", showFlowTable = TRUE)
  expect_false(is.null(res$plot$state))
  expect_null(res$plot2$state)
  expect_false(isTRUE(res$plot2$visible))
  expect_true(.native_notice_has(res, "STRONG_WARNING", "Non-finite Condensation Variable"))
})

test_that("state transitions A -> B match a fresh B instance and round-trip render needs zero data reads", {
  d <- data.frame(
    Stage = factor(rep(c("I", "II", "III"), each = 8)),
    Grade = factor(rep(c("G1", "G2"), times = 12)),
    Resp  = factor(rep(c("CR", "PR", "PD"), times = 8)),
    AgeCont = seq(20, 80, length.out = 24),
    Wt = seq(1, 24, by = 1)
  )
  opts_a <- ClinicoPath:::alluvialOptions$new(
    vars = c("Stage", "Grade", "Resp"), condensationvar = "AgeCont",
    weight = "Wt", engine = "ggalluvial", showFlowTable = TRUE
  )
  an <- ClinicoPath:::alluvialClass$new(options = opts_a, data = d)
  an$run()
  expect_true(.native_notice_has(an$results, "STRONG_WARNING", "Continuous Condensation Variable"))
  expect_false(isTRUE(an$results$plot2$visible))
  expect_true(isTRUE(an$results$flowTable$getColumn("w")$visible))

  opts_b <- ClinicoPath:::alluvialOptions$new(
    vars = c("Stage", "Grade", "Resp"), condensationvar = "Stage",
    weight = "Wt", engine = "easyalluvial", showFlowTable = TRUE
  )
  an$.__enclos_env__$private$.options <- opts_b
  an$run()
  fresh_b <- al(d, vars = c("Stage", "Grade", "Resp"), condensationvar = "Stage",
                weight = "Wt", engine = "easyalluvial", showFlowTable = TRUE)
  expect_true(isTRUE(an$results$plot2$visible))
  expect_false(.native_notice_has(an$results, NULL, "Condensation Variable"))
  expect_false(isTRUE(an$results$flowTable$getColumn("w")$visible))
  expect_equal(an$results$flowTable$asDF, fresh_b$flowTable$asDF)
  expect_equal(an$results$plot2$state$cond_data, fresh_b$plot2$state$cond_data)
  expect_identical(.native_notice_text(an$results), .native_notice_text(fresh_b))

  # Serialized state round-trip on fresh instance with data = NULL (no .run())
  st1 <- unserialize(serialize(fresh_b$plot$state, NULL))
  st2 <- unserialize(serialize(fresh_b$plot2$state, NULL))
  fresh_null <- ClinicoPath:::alluvialClass$new(options = opts_b, data = NULL)
  fresh_null$results$plot$setState(st1)
  fresh_null$results$plot2$setState(st2)
  tf1 <- tempfile(fileext = ".png")
  tf2 <- tempfile(fileext = ".png")
  on.exit(unlink(c(tf1, tf2)), add = TRUE)
  grDevices::png(tf1, width = 600, height = 450)
  ok1 <- fresh_null$.__enclos_env__$private$.plot(
    fresh_null$results$plot, ggtheme = ggplot2::theme_minimal(), theme = list(palette = "jmv")
  )
  grDevices::dev.off()
  grDevices::png(tf2, width = 600, height = 450)
  ok2 <- fresh_null$.__enclos_env__$private$.plot2(
    fresh_null$results$plot2, ggtheme = ggplot2::theme_minimal(), theme = list(palette = "jmv")
  )
  grDevices::dev.off()
  expect_true(isTRUE(ok1) && file.exists(tf1) && file.info(tf1)$size > 1000)
  expect_true(isTRUE(ok2) && file.exists(tf2) && file.info(tf2)$size > 1000)
})

test_that("syntax pane (.sourcifyOption) escapes all options, variable names, lists, and undeclared names", {
  d <- data.frame(
    A = factor(c("x", "x", "y", "y")),
    B = factor(c("p", "q", "p", "q")),
    W = c(1, 2, 3, 4)
  )
  all_opts <- setdiff(names(formals(ClinicoPath::alluvial)), "data")

  # 1. Every declared option resists quote-breaking, trailing-backslash, and newline injection (parse-only)
  for (nm in all_opts) {
    inj1 <- if (nm == "mytitle") "plotSubtitle" else "mytitle"
    inj2 <- if (nm == "engine") "fill" else "engine"
    payloads <- c(
      sprintf('foo", %s = {stop("X"); "a"}, %s = "bar', inj1, inj2),
      sprintf('A, %s = {stop("X"); "a"}', inj1),
      "hello\\",
      "line1\nline2"
    )
    for (p in payloads) {
      an <- ClinicoPath:::alluvialClass$new(
        options = ClinicoPath:::alluvialOptions$new(vars = c("A", "B")),
        data = d
      )
      opt_obj <- an$options$option(nm)
      opt_obj$.__enclos_env__$private$.value <- p
      src <- an$asSource()
      ex <- parse(text = src)[[1]]
      args_list <- as.list(ex)[-1]
      expect_true(identical(args_list$data, as.name("data")))
      expect_identical(args_list[[nm]], p)
      expect_false(inj1 %in% names(args_list))
      other_vals <- args_list[setdiff(names(args_list), c("data", "vars"))]
      expect_false(any(vapply(other_vals, is.call, logical(1))))
    }
  }

  # 2. Multi-element OptionVariables (vars) escapes every column name cleanly
  bad_col <- 'A), mytitle = {stop("X"); "a"}, weight = ("B'
  an_v <- ClinicoPath:::alluvialClass$new(
    options = ClinicoPath:::alluvialOptions$new(vars = c(bad_col, "B")),
    data = d
  )
  ex_v <- parse(text = an_v$asSource())[[1]]
  args_v <- as.list(ex_v)[-1]
  expect_false("mytitle" %in% names(args_v))
  expect_false("weight" %in% names(args_v))
  expect_identical(as.character(as.list(args_v$vars)[-1]), c(bad_col, "B"))

  # 3. Undeclared option name carried in a crafted .omv is dropped
  an_u <- ClinicoPath:::alluvialClass$new(
    options = ClinicoPath:::alluvialOptions$new(vars = c("A", "B")),
    data = d
  )
  an_u$options$.addOption(
    jmvcore:::Option$new('mytitle = "x", plotSubtitle = {stop("X"); "y"}, engine', "easyalluvial")
  )
  ex_u <- parse(text = an_u$asSource())[[1]]
  args_u <- as.list(ex_u)[-1]
  expect_setequal(names(args_u), c("data", "vars"))

  # 4. List value injected into a scalar option is dropped
  an_l <- ClinicoPath:::alluvialClass$new(
    options = ClinicoPath:::alluvialOptions$new(vars = c("A", "B")),
    data = d
  )
  o_l <- an_l$options$option("mytitle")
  o_l$.__enclos_env__$private$.value <- stats::setNames(list(1), 'a = 1), plotSubtitle = {stop("X"); "x"}, list(b')
  ex_l <- parse(text = an_l$asSource())[[1]]
  args_l <- as.list(ex_l)[-1]
  expect_setequal(names(args_l), c("data", "vars"))
})

test_that("backend backstops block out-of-range maxvars and bogus enum values under run(noThrow = TRUE)", {
  d <- data.frame(
    A = factor(c("x", "x", "y", "y")),
    B = factor(c("p", "q", "p", "q")),
    C = factor(c("1", "2", "1", "2"))
  )
  bad_cases <- list(
    list(opt = "maxvars", val = 1L),
    list(opt = "maxvars", val = 25L),
    list(opt = "engine", val = "bogus_engine"),
    list(opt = "fill", val = "bogus_fill"),
    list(opt = "orient", val = "bogus_orient"),
    list(opt = "colorPalette", val = "bogus_pal"),
    list(opt = "themeStyle", val = "bogus_theme"),
    list(opt = "curveType", val = "bogus_curve"),
    list(opt = "flowDirection", val = "bogus_dir")
  )
  for (cs in bad_cases) {
    an <- ClinicoPath:::alluvialClass$new(
      options = ClinicoPath:::alluvialOptions$new(vars = c("A", "B", "C")),
      data = d
    )
    opt <- an$options$option(cs$opt)
    opt$.__enclos_env__$private$.value <- cs$val
    an$init(noThrow = TRUE)
    an$run(noThrow = TRUE)
    expect_null(an$results$plot$state, info = paste("opt =", cs$opt))
  }
})
