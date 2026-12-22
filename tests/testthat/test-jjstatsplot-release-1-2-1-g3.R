# Regression tests for jjstatsplot 1.2.1 pre-release audit fixes (group g3:
# jjbarstats, jjpiestats). Portable under installed R CMD check (no source-tree reads).

ns_get <- function(nm) getFromNamespace(nm, "ClinicoPath")

g3_render <- function(img) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  print(img)
  ggplot2::last_plot()
}
g3_sub <- function(p) paste(deparse(p$labels$subtitle, width.cutoff = 500L), collapse = "")
g3_cells <- function(...) {
  cells <- list(...)
  do.call(rbind, lapply(cells, function(x)
    data.frame(g = rep(x[[1]], x[[3]]), y = rep(x[[2]], x[[3]]))))
}

# 2x2 with chi-squared(1) = 4, p = 0.0455: two decimals round it onto 0.05.
near_05 <- function() {
  d <- g3_cells(list("A", "Y", 30), list("A", "N", 20), list("B", "Y", 20), list("B", "N", 30))
  d$g <- factor(d$g); d$y <- factor(d$y, levels = c("N", "Y"))
  d
}

test_that("jjbarstats subtitle keeps enough decimals for a p near 0.05", {
  skip_if_not_installed("ggstatsplot")
  r <- ClinicoPath::jjbarstats(data = near_05(), dep = "y", group = "g",
                               resultssubtitle = TRUE, digits = 2)
  s <- g3_sub(g3_render(r$plot))
  expect_match(s, "italic(p) == \"0.046\"", fixed = TRUE)
  expect_false(grepl("italic(p) == \"0.05\"", s, fixed = TRUE))
})

test_that("jjbarstats proportion-test labels keep enough decimals near 0.05", {
  skip_if_not_installed("ggstatsplot")
  # Group A: 60 vs 40 -> goodness-of-fit chi-squared(1) = 4, p = 0.0455.
  d <- g3_cells(list("A", "Y", 60), list("A", "N", 40), list("B", "Y", 50), list("B", "N", 50))
  d$g <- factor(d$g); d$y <- factor(d$y)
  r <- ClinicoPath::jjbarstats(data = d, dep = "y", group = "g", proportiontest = TRUE,
                               resultssubtitle = TRUE, digits = 2)
  p <- g3_render(r$plot)
  labs <- unlist(lapply(p$layers, function(l)
    if (is.data.frame(l$data) && ".p.label" %in% names(l$data)) as.character(l$data$.p.label)))
  expect_true(any(grepl("0.046", labs, fixed = TRUE)))
  expect_false(any(grepl("'0.05'", labs, fixed = TRUE)))
})

test_that("jjbarstats Split By panel with a sparse 2x2 reports Fisher's exact test", {
  skip_if_not_installed("ggstatsplot")
  s1 <- g3_cells(list("Ctrl", "No", 10), list("Ctrl", "Yes", 2),
                 list("Trt", "No", 3), list("Trt", "Yes", 7))
  s1$s <- "S1"
  s2 <- g3_cells(list("Ctrl", "No", 40), list("Ctrl", "Yes", 20),
                 list("Trt", "No", 30), list("Trt", "Yes", 30))
  s2$s <- "S2"
  d <- rbind(s1, s2)
  d$g <- factor(d$g); d$y <- factor(d$y); d$s <- factor(d$s)
  r <- ClinicoPath::jjbarstats(data = d, dep = "y", group = "g", grvar = "s",
                               resultssubtitle = TRUE)
  p <- g3_render(r$plot2)
  panels <- c(p$patches$plots, list(p))
  subs <- vapply(panels, g3_sub, character(1))
  ft <- stats::fisher.test(table(s1$y, s1$g))
  expect_true(any(grepl("Fisher", subs, fixed = TRUE)))
  expect_true(any(grepl(sprintf("\"%.3f\"", ft$p.value), subs, fixed = TRUE)))  # 0.027
  # The adequate stratum keeps Pearson's chi-squared.
  expect_true(any(grepl("chi[\"Pearson\"]", subs, fixed = TRUE)))
})

test_that("jjbarstats interpretation does not point at a Cramer's V the Fisher subtitle lacks", {
  skip_if_not_installed("ggstatsplot")
  d <- g3_cells(list("Ctrl", "No", 10), list("Ctrl", "Yes", 2),
                list("Trt", "No", 3), list("Trt", "Yes", 7))
  d$g <- factor(d$g); d$y <- factor(d$y)
  r <- ClinicoPath::jjbarstats(data = d, dep = "y", group = "g", resultssubtitle = TRUE,
                               showexplanations = TRUE)
  expect_match(r$interpretation$content, "odds ratio instead of Cram", fixed = TRUE)
})

test_that("jjpiestats two-way and one-way subtitles keep enough decimals near 0.05", {
  skip_if_not_installed("ggstatsplot")
  r <- ClinicoPath::jjpiestats(data = near_05(), dep = "y", group = "g",
                               resultssubtitle = TRUE, digits = 2)
  s2 <- g3_sub(g3_render(r$plot2))
  expect_match(s2, "italic(p) == \"0.046\"", fixed = TRUE)

  d1 <- data.frame(y = factor(rep(c("Y", "N"), c(60, 40))))
  r1 <- ClinicoPath::jjpiestats(data = d1, dep = "y", resultssubtitle = TRUE, digits = 2)
  s1 <- g3_sub(g3_render(r1$plot1))
  expect_match(s1, "italic(p) == \"0.046\"", fixed = TRUE)
})

test_that("jjpiestats names no test when the subtitle is off", {
  d <- near_05()
  obj <- ns_get("jjpiestatsClass")$new(
    options = ns_get("jjpiestatsOptions")$new(dep = "y", group = "g"), data = d)
  test_name <- obj$.__enclos_env__$private$.testName
  off <- test_name(list(resultssubtitle = FALSE, typestatistics = "parametric", group = "g"), d)
  on <- test_name(list(resultssubtitle = TRUE, typestatistics = "parametric", group = "g",
                       dep = "y", conflevel = 0.95, digits = 2), d)
  expect_false(grepl("chi", off, ignore.case = TRUE))
  expect_match(on, "chi-squared", fixed = TRUE)
})
