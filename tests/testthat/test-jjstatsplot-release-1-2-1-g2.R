# Regression tests for jjstatsplot 1.2.1 pre-release audit, group g2
# (jjdotplotstats, jjhistostats, hullplot).
# Portable under both pkgload::load_all() and installed R CMD check (no source-tree reads).

ns_get <- function(nm) getFromNamespace(nm, "ClinicoPath")

g2_notices <- function(res) {
  unlist(lapply(res$items, function(x) if (inherits(x, "Notice")) x$content))
}

# Call a private renderer on a null device and return the ggplot it printed.
g2_render <- function(image, fn = ".plot") {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  ggplot2::set_last_plot(NULL)
  image$analysis$.__enclos_env__$private[[fn]](
    image, ggtheme = ggplot2::theme_grey(), theme = list())
  ggplot2::last_plot()
}

g2_plot_failed <- function(p) {
  if (is.null(p)) return(TRUE)
  labs <- unlist(lapply(seq_along(p$layers), function(i) {
    # ggplot2 warns that the violin leaves out a group of one; that is expected here.
    ld <- tryCatch(suppressWarnings(ggplot2::layer_data(p, i)), error = function(e) NULL)
    if (!is.null(ld) && "label" %in% names(ld)) as.character(ld$label) else character()
  }))
  any(grepl("could not be drawn", labs, fixed = TRUE))
}

g2_deparse <- function(x) paste(deparse(x), collapse = " ")

test_that("jjdotplotstats: a singleton group no longer breaks the robust plot with default options", {
  skip_if_not_installed("WRS2")
  set.seed(1)
  d <- data.frame(y = c(rnorm(24), 5), g = factor(c(rep(c("a", "b"), 12), "c")))
  res <- ClinicoPath::jjdotplotstats(data = d, dep = "y", group = "g",
                                     typestatistics = "robust")
  p <- suppressWarnings(g2_render(res$plot))
  expect_false(g2_plot_failed(p))
  expect_true(any(grepl("no pairwise brackets are shown", g2_notices(res), fixed = TRUE)))
})

test_that("jjdotplotstats: Split By panels report the selected (default) effect size", {
  set.seed(4)
  d <- data.frame(y = rnorm(90), g = factor(rep(c("A", "B", "C"), 30)),
                  s = factor(rep(c("S1", "S2", "S3"), each = 30)))
  d$g[d$s == "S3"] <- rep(c("A", "B"), 15)
  d$g <- droplevels(d$g)
  res <- ClinicoPath::jjdotplotstats(data = d, dep = "y", group = "g", grvar = "s",
                                     resultssubtitle = TRUE, pairwisedisplay = "none")
  pr <- res$plot2$analysis$.__enclos_env__$private
  od <- pr$.prepareOptions(emit_messages = FALSE)
  dd <- pr$.prepareSplitData(pr$.prepareData(emit_messages = FALSE))
  al <- pr$.plotColumnAliases(dd, od$dep, od$group)
  # formula.tools (loaded by another test file) breaks stats::oneway.test; the module wraps
  # its own calls, so the oracle calls here must be wrapped too.
  base_fc <- ns_get("withBaseFormulaChar")
  pw <- base_fc(ggstatsplot::grouped_ggbetweenstats(
    al$data, x = !!rlang::sym(al$x), y = !!rlang::sym(al$y), grouping.var = s,
    results.subtitle = TRUE, pairwise.display = "none"))
  pw <- pr$.enhanceSplitPanels(pw, al$x, al$y, od, 42L)
  subs <- vapply(1:3, function(i) g2_deparse(pw[[i]]$labels$subtitle), character(1))
  expect_true(all(grepl("eta", subs[1:2], fixed = TRUE)))
  expect_true(grepl("Cohen", subs[3], fixed = TRUE))
  expect_false(any(grepl("omega|Hedges", subs)))
  # the panel eta-squared equals the main-figure computation for that stratum
  s1 <- d[d$s == "S1", ]
  ref <- base_fc(statsExpressions::oneway_anova(s1, g, y, effsize.type = "biased"))
  expect_true(grepl(sprintf('"%.2f"', ref$estimate[1]), subs[1], fixed = TRUE))
  expect_false(any(grepl("does not reach the Split By panels", g2_notices(res), fixed = TRUE)))
})

test_that("jjdotplotstats: p values near 0.05 keep the side of the threshold", {
  d <- data.frame(y = rnorm(10), g = factor(rep(c("A", "B"), 5)))
  res <- ClinicoPath::jjdotplotstats(data = d, dep = "y", group = "g")
  pr <- res$plot$analysis$.__enclos_env__$private
  expect_identical(pr$.fmtPVal(0.046, 2L), "0.046")
  expect_identical(pr$.fmtPVal(0.054, 2L), "0.054")
  expect_identical(pr$.fmtPVal(0.2, 2L), "0.20")
  e <- quote(list(italic("t")["Welch"] == "2.10", italic(p) == "0.05", italic("n")["obs"] == "40"))
  expect_identical(pr$.patchNearCutoffP(e, 0.0462, 2L)[[3]][[3]], "0.046")
  expect_identical(pr$.patchNearCutoffP(e, 0.2, 2L), e)
})

test_that("jjdotplotstats: two-group effect size names its direction; small-n notice is not overstated", {
  set.seed(2)
  d <- data.frame(y = c(rnorm(8), rnorm(8, 1)), g = factor(rep(c("Low", "High"), each = 8),
                                                         levels = c("Low", "High")))
  res <- ClinicoPath::jjdotplotstats(data = d, dep = "y", group = "g", showexplanation = TRUE)
  expect_true(grepl("Cohen's d (Low minus High)", res$explanation$content, fixed = TRUE))
  nt <- g2_notices(res)
  expect_false(any(grepl("unreliable", nt, fixed = TRUE)))
  expect_true(any(grepl("power to detect", nt, fixed = TRUE)))
})

test_that("jjhistostats: one-sided subtitles and Bayes captions state the alternative", {
  set.seed(3)
  dh <- data.frame(x = rnorm(50, 0.5))
  res <- ClinicoPath::jjhistostats(data = dh, dep = "x", resultssubtitle = TRUE,
                                   alternative = "greater", bfMessage = TRUE)
  p <- g2_render(res$plot)
  expect_true(grepl("one-sided, H1: greater than 0", g2_deparse(p$labels$subtitle), fixed = TRUE))
  expect_true(grepl("one-sided, H1: greater than 0", g2_deparse(p$labels$caption), fixed = TRUE))
  res2 <- ClinicoPath::jjhistostats(data = dh, dep = "x", resultssubtitle = TRUE)
  p2 <- g2_render(res2$plot)
  expect_false(grepl("one-sided", g2_deparse(p2$labels$subtitle), fixed = TRUE))
  pr <- res$plot$analysis$.__enclos_env__$private
  expect_identical(pr$.formatStatP(0.046, 2L), "0.046")
})

test_that("jjhistostats: grouped missing count, IQR in the interpretation, lab_values preset", {
  set.seed(3)
  dh <- data.frame(x = c(rnorm(50, 0.5), NA, NA),
                   grp = factor(c(rep(c("A", "B"), 25), "A", NA)))
  dh$grp[c(3, 9)] <- NA
  res <- ClinicoPath::jjhistostats(data = dh, dep = "x", grvar = "grp", showInterpretation = TRUE)
  miss <- grep("missing", g2_notices(res), value = TRUE)
  expect_true(any(grepl("x by grp (grouped plot): n = 48 of 52", miss, fixed = TRUE)))
  expect_true(grepl("IQR =", res$interpretation$content, fixed = TRUE))

  res3 <- ClinicoPath::jjhistostats(data = dh, dep = "x", clinicalPreset = "lab_values")
  pr <- res3$plot$analysis$.__enclos_env__$private
  pr$.applyClinicalPreset()
  expect_false(isTRUE(pr$overrides$bfMessage))
})

test_that("hullplot: interpretation describes the hull accurately", {
  set.seed(5)
  d <- data.frame(a = rnorm(30), b = rnorm(30), k = factor(rep(c("X", "Y", "Z"), 10)))
  res <- ClinicoPath::hullplot(data = d, x_var = "a", y_var = "b", group_var = "k",
                               show_interpretation = TRUE)
  txt <- paste(unlist(lapply(res$items, function(x)
    tryCatch(as.character(x$content), error = function(e) ""))), collapse = " ")
  expect_true(nzchar(txt))
  expect_false(grepl("outermost points", txt, fixed = TRUE))
  expect_false(grepl("group cohesion", txt, fixed = TRUE))
  expect_true(grepl("encloses every point", txt, fixed = TRUE))
})

test_that("jjdotplotstats: robust two-group AKP d uses the pooled winsorized SD and a signed Yuen t", {
  skip_if_not_installed("WRS2")
  set.seed(11)
  d <- data.frame(y = c(rnorm(15, 0, 1), rnorm(15, 1.2, 3)),
                  g = factor(rep(c("A", "B"), each = 15), levels = c("A", "B")))
  oracle <- WRS2::akp.effect(y ~ g, data = d, EQVAR = TRUE, tr = 0.2, nboot = 20L)$AKPeffect
  sub_for <- function(dd) {
    res <- ClinicoPath::jjdotplotstats(data = dd, dep = "y", group = "g",
                                       typestatistics = "robust", resultssubtitle = TRUE,
                                       showexplanation = TRUE)
    list(res = res, sub = res$plot$state$subtitle)
  }
  a <- sub_for(d)
  expect_true(oracle < 0)
  expect_identical(a$sub[[4]][[3]], sprintf("%.2f", oracle))
  expect_true(startsWith(a$sub[[2]][[3]], "-"))  # t signed like the effect (A minus B)
  expect_true(grepl("pooled winsorized standard deviation", a$res$explanation$content, fixed = TRUE))

  d2 <- d
  d2$g <- factor(d2$g, levels = c("B", "A"))
  b <- sub_for(d2)
  expect_identical(b$sub[[4]][[3]], sprintf("%.2f", -oracle))  # order changes the sign only

  # Split By panels carry the same estimator
  d3 <- rbind(transform(d, s = "S1"), transform(d, s = "S2"))
  d3$s <- factor(d3$s)
  res <- ClinicoPath::jjdotplotstats(data = d3, dep = "y", group = "g", grvar = "s",
                                     typestatistics = "robust", resultssubtitle = TRUE,
                                     pairwisedisplay = "none")
  pr <- res$plot2$analysis$.__enclos_env__$private
  od <- pr$.prepareOptions(emit_messages = FALSE)
  dd <- pr$.prepareSplitData(pr$.prepareData(emit_messages = FALSE))
  al <- pr$.plotColumnAliases(dd, od$dep, od$group)
  pw <- ggstatsplot::grouped_ggbetweenstats(
    al$data, x = !!rlang::sym(al$x), y = !!rlang::sym(al$y), grouping.var = s,
    type = "robust", results.subtitle = TRUE, pairwise.display = "none")
  pw <- pr$.enhanceSplitPanels(pw, al$x, al$y, od, 42L)
  expect_identical(pw[[1]]$labels$subtitle[[4]][[3]], sprintf("%.2f", oracle))
})
