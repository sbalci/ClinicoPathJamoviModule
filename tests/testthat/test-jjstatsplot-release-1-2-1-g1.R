# Regression tests for jjstatsplot 1.2.1 pre-release audit, group g1
# (jjbetweenstats, jjwithinstats, jjarcdiagram).
# Portable under both pkgload::load_all() and installed R CMD check (no source-tree reads).

g1_notices <- function(res) {
  unlist(lapply(res$items, function(x) if (inherits(x, "Notice")) x$content))
}

# Call a private renderer on a null device and return the plot object it printed
# (works for ggplot and patchwork, which print() through different methods).
g1_render <- function(image, fn = ".plot") {
  priv <- image$analysis$.__enclos_env__$private
  env <- environment(priv[[fn]])
  cap <- NULL
  assign("print", function(x, ...) { cap <<- x; invisible(x) }, envir = env)
  on.exit(rm("print", envir = env), add = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  priv[[fn]](image, ggtheme = ggplot2::theme_grey(), theme = list(palette = "jmv"))
  cap
}

g1_text <- function(html) gsub("\\s+", " ", gsub("<[^>]+>", " ", html))

g1_two_groups <- function() {
  set.seed(1)
  data.frame(y = c(rnorm(15, 10, 1), rnorm(15, 11, 3)),
             g = factor(rep(c("A", "B"), each = 15)))
}

test_that("jjbetweenstats: robust two-group AKP no longer depends on the factor-level order", {
  skip_if_not_installed("WRS2")
  d <- g1_two_groups()
  d_rev <- d
  d_rev$g <- factor(d$g, levels = c("B", "A"))
  run <- function(dd, cl = 0.95) {
    res <- ClinicoPath::jjbetweenstats(data = dd, dep = "y", group = "g",
                                       typestatistics = "robust", resultssubtitle = TRUE,
                                       showexplanations = TRUE, conflevel = cl)
    txt <- g1_text(res$report$content)
    list(
      t = as.numeric(sub(".*t_Yuen\\([0-9.]+\\) = (-?[0-9.]+),.*", "\\1", txt)),
      d = as.numeric(sub(".*d_AKP \\(pooled winsorized SD\\) = (-?[0-9.]+),.*", "\\1", txt)),
      sub = g1_render(res$plot)$labels$subtitle,
      diag = g1_text(res$diagnostics$content))
  }
  a <- run(d)
  b <- run(d_rev)
  # Pooled winsorized SD (WRS2::akp.effect EQVAR = TRUE), first minus second group.
  oracle <- WRS2::akp.effect(y ~ g, data = d, EQVAR = TRUE, nboot = 10)$AKPeffect
  expect_true(all(is.finite(c(a$t, a$d, b$t, b$d))))
  expect_equal(a$d, round(oracle, 2))
  expect_equal(b$d, -a$d)
  # The Yuen t carries the sign of the effect (WRS2::yuen reports |t|).
  expect_equal(sign(a$t), sign(a$d))
  expect_equal(sign(b$t), sign(b$d))
  expect_match(a$diag, "pooled winsorized standard deviation", fixed = TRUE)
  expect_match(a$diag, "'A' minus 'B'", fixed = TRUE)
  # The interval follows the chosen confidence level.
  s80 <- paste(deparse(run(d, 0.8)$sub), collapse = " ")
  expect_match(s80, "80%", fixed = TRUE)
})

test_that("jjbetweenstats: a journal palette smaller than the group count falls back, no invisible groups", {
  skip_if_not_installed("ggpubr")
  set.seed(4)
  d <- data.frame(y = rnorm(96, rep(1:8, 12)), g = factor(rep(paste0("Subtype", 1:8), 12)))
  res <- ClinicoPath::jjbetweenstats(data = d, dep = "y", group = "g",
                                     addGGPubrPlot = TRUE, ggpubrPalette = "jama")
  p <- suppressWarnings(g1_render(res$ggpubrPlot, ".plotGGPubr"))
  b <- suppressWarnings(ggplot2::ggplot_build(p))
  expect_false(anyNA(b$data[[1]]$colour))
  expect_match(g1_text(res$diagnostics$content), "uses the jamovi palette instead", fixed = TRUE)
})

test_that("jjbetweenstats: Split-By panels with 3+ groups carry the Bayes factor caption", {
  skip_if_not_installed("BayesFactor")
  set.seed(2)
  d <- data.frame(y = rnorm(120, rep(c(10, 11, 12), 40), 2),
                  g = factor(rep(c("A", "B", "C"), 40)),
                  s = factor(rep(c("M", "F"), each = 60)))
  res <- ClinicoPath::jjbetweenstats(data = d, dep = "y", group = "g", grvar = "s",
                                     typestatistics = "parametric", resultssubtitle = TRUE,
                                     bfmessage = TRUE)
  p <- suppressWarnings(g1_render(res$plot2, ".plot2"))
  caps <- lapply(seq_along(p), function(i) p[[i]]$labels$caption)
  expect_length(caps, 2L)
  for (cp in caps) expect_match(paste(deparse(cp), collapse = " "), "BF", fixed = TRUE)
})

test_that("jjbetweenstats: the Bayesian two-group report names the direction of the difference", {
  skip_if_not_installed("BayesFactor")
  res <- ClinicoPath::jjbetweenstats(data = g1_two_groups(), dep = "y", group = "g",
                                     typestatistics = "bayes", resultssubtitle = TRUE,
                                     showexplanations = TRUE)
  expect_match(g1_text(res$report$content), "posterior difference (A minus B) = -", fixed = TRUE)
})

g1_within <- function() {
  set.seed(3)
  n <- 30
  b <- rnorm(n, 10, 2)
  data.frame(T1 = b, T2 = b + rnorm(n, 0.8, 1.5), T3 = b + rnorm(n, 1.2, 3))
}

test_that("jjwithinstats: the robust AKP interval follows the Confidence level", {
  skip_if_not_installed("WRS2")
  w <- g1_within()
  ci_of <- function(sub) {
    txt <- paste(deparse(sub), collapse = " ")
    lo <- as.numeric(sub('.*"\\[" \\* "(-?[0-9.]+)".*', "\\1", txt))
    hi <- as.numeric(sub('.*, "(-?[0-9.]+)" \\* "\\]".*', "\\1", txt))
    c(lo, hi)
  }
  for (deps in list(c("T1", "T2"), c("T1", "T2", "T3"))) {
    args <- list(data = w, dep1 = deps[1], dep2 = deps[2], typestatistics = "robust",
                 resultssubtitle = TRUE)
    if (length(deps) == 3L) args$dep3 <- deps[3]
    s95 <- g1_render(do.call(ClinicoPath::jjwithinstats, c(args, conflevel = 0.95))$plot)$labels$subtitle
    s80 <- g1_render(do.call(ClinicoPath::jjwithinstats, c(args, conflevel = 0.80))$plot)$labels$subtitle
    expect_match(paste(deparse(s80), collapse = " "), "80%", fixed = TRUE)
    expect_lt(diff(ci_of(s80)), diff(ci_of(s95)))
  }
  # Two measurements: compare with WRS2's own paired AKP bootstrap at the same level.
  s80 <- g1_render(ClinicoPath::jjwithinstats(data = w, dep1 = "T1", dep2 = "T2",
                                              typestatistics = "robust", resultssubtitle = TRUE,
                                              conflevel = 0.80)$plot)$labels$subtitle
  set.seed(7)
  oracle <- getFromNamespace("D.akp.effect.ci", "WRS2")(w$T1, w$T2, alpha = 0.2, nboot = 4000)$ci
  expect_equal(ci_of(s80), oracle, tolerance = 0.1)
})

test_that("jjwithinstats: with the Bayes factor message on, no note claims Cohen's d was reported", {
  res <- ClinicoPath::jjwithinstats(data = g1_within(), dep1 = "T1", dep2 = "T2",
                                    typestatistics = "parametric", resultssubtitle = TRUE,
                                    bfmessage = TRUE, effsizetype = "eta")
  expect_false(any(grepl("has been reported as Cohen's d", g1_notices(res), fixed = TRUE)))
})

test_that("jjarcdiagram: distance mode labels the summed distance and the report does not overclaim", {
  d <- data.frame(
    source = c("EGFR", "EGFR", "PIK3CA", "AKT1", "AKT1", "KRAS"),
    target = c("PIK3CA", "AKT1", "AKT1", "MTOR", "KRAS", "BRAF"),
    weight = c(0.5, 0.8, 0.3, 0.9, 0.4, 0.6),
    pathway = c("RTK", "RTK", "PI3K", "PI3K", "MAPK", "MAPK"))
  res <- ClinicoPath::jjarcdiagram(data = d, source = "source", target = "target",
                                   weight = "weight", group = "pathway",
                                   weightMode = "distance", showStats = TRUE)
  stats <- g1_text(res$networkStats$content)
  expect_match(stats, "Largest Summed Edge Distance:", fixed = TRUE)
  expect_false(grepl("Highest Degree:", stats, fixed = TRUE))
  res2 <- ClinicoPath::jjarcdiagram(data = d, source = "source", target = "target",
                                    group = "pathway")
  rep2 <- g1_text(res2$reportSentence$content)
  expect_false(grepl("central role", rep2, fixed = TRUE))
  expect_false(grepl("functional clusters", rep2, fixed = TRUE))
})
