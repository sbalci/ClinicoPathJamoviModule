# Regression tests for jjstatsplot 1.2.1 release fixes: advancedraincloud, raincloud, jjdotchart.
# Portable under both pkgload::load_all() and installed R CMD check (no source-tree reads).

ns_get <- function(nm) getFromNamespace(nm, "ClinicoPath")

g6_notices <- function(res) {
  ns <- Filter(function(it) inherits(it, "Notice"), res$items)
  paste(vapply(ns, function(it) as.character(it$content), character(1)), collapse = "\n")
}

g6_svg_text <- function(res, item = "plot") {
  f <- tempfile(fileext = ".svg")
  svglite::svglite(f, width = 9, height = 6)
  print(res[[item]])
  grDevices::dev.off()
  x <- paste(readLines(f, warn = FALSE), collapse = "")
  unlink(f)
  x
}

test_that("advancedraincloud: a flanking layout with three X groups falls back to the left layout and says so", {
  set.seed(1)
  d3 <- data.frame(g = factor(rep(c("A", "B", "C"), each = 20)),
                   y = c(rnorm(20, 10, 5), rnorm(20, 12, 5), rnorm(20, 14, 5)))
  for (rs in c("f", "f1x1", "f2x2")) {
    r <- ClinicoPath::advancedraincloud(data = d3, y_var = "y", x_var = "g", rain_side = rs)
    expect_match(g6_notices(r), "left raincloud layout was drawn instead", fixed = TRUE, info = rs)
  }
  # Two groups with Flanking 1x1 is a valid design: no fallback note.
  d2 <- droplevels(subset(d3, g != "C"))
  r2 <- ClinicoPath::advancedraincloud(data = d2, y_var = "y", x_var = "g", rain_side = "f1x1")
  expect_false(grepl("left raincloud layout was drawn instead", g6_notices(r2), fixed = TRUE))
})

test_that("advancedraincloud: change scores and responders use raw values under winsorizing", {
  set.seed(10)
  L <- data.frame(id = rep(1:20, each = 2),
                  t = factor(rep(c("pre", "post"), 20), levels = c("pre", "post")))
  L$y <- ifelse(L$t == "pre", rnorm(40, 50, 5), rnorm(40, 40, 5))
  L$y[L$id == 1 & L$t == "post"] <- 5
  w <- reshape(L, idvar = "id", timevar = "t", direction = "wide")
  ch <- w$y.post - w$y.pre
  r <- ClinicoPath::advancedraincloud(data = L, y_var = "y", x_var = "t", id_var = "id",
                                      show_change_scores = TRUE, baseline_group = "pre",
                                      outlier_method = "winsorize", responder_threshold = -30)
  cs <- r$changeSummaryTable$asDF
  expect_equal(cs$mean[1], mean(ch), tolerance = 1e-8)
  rt <- r$responseTable$asDF
  expect_equal(rt$n[1], sum(100 * ch / abs(w$y.pre) <= -30))
  expect_match(r$changeSummaryTable$notes[["scale"]]$note, "original values", fixed = TRUE)
})

test_that("raincloud: the Brown-Forsythe note reads 'p < 0.001', never 'p = < 0.001'", {
  set.seed(2)
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 30)),
                  y = c(rnorm(30, 10, 1), rnorm(30, 10, 1), rnorm(30, 12, 10)))
  r <- ClinicoPath::raincloud(data = d, dep_var = "y", group_var = "g",
                              comparison_method = "anova", comparison_test = TRUE, effect_size = TRUE)
  note <- r$comparison$notes[["variance"]]$note
  expect_match(note, "Brown-Forsythe p < 0.001", fixed = TRUE)
  expect_false(grepl("p = <", note, fixed = TRUE))
  # Cohen's d with three groups: the blank cell is explained.
  expect_match(paste(r$comparison$footnotes, collapse = " "),
               "not reported when there are more than two groups", fixed = TRUE)
})

test_that("raincloud: Automatic with three groups discloses its Shapiro-Wilk thresholds", {
  set.seed(3)
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 25)), y = rnorm(75, 10, 2))
  r <- ClinicoPath::raincloud(data = d, dep_var = "y", group_var = "g",
                              comparison_method = "auto", comparison_test = TRUE)
  expect_match(r$comparison$notes[["auto"]]$note, "0.005 divided by it", fixed = TRUE)
})

test_that("jjdotchart: a p-value just under 0.05 is not printed as 0.05, and k is labelled as groups", {
  v <- c(10, 11, 12, 13, 14, 15)
  mu <- stats::uniroot(function(m) stats::t.test(v, mu = m)$p.value - 0.0496, c(8, 12.4))$root
  d <- data.frame(g = factor(rep(paste0("G", 1:6), each = 3)),
                  y = rep(v, each = 3) + rep(c(-1, 0, 1), 6))
  an <- ns_get("jjdotchartClass")$new(
    options = ns_get("jjdotchartOptions")$new(dep = "y", group = "g", testvalue = mu), data = d)
  an$init()
  an$run()
  txt <- paste(deparse(an$.__enclos_env__$private$.mainOst(v)$expression), collapse = "")
  expect_match(txt, "\"0.0496\"", fixed = TRUE)
  expect_match(txt, "italic(\"k\")[\"groups\"]", fixed = TRUE)
  expect_false(grepl("\"obs\"", txt, fixed = TRUE))
})

test_that("jjdotchart: the secondary axis is titled percent rank among groups", {
  skip_if_not_installed("svglite")
  set.seed(4)
  d <- data.frame(g = factor(rep(paste0("G", 1:6), each = 5)), y = rnorm(30, 10, 2))
  r <- ClinicoPath::jjdotchart(data = d, dep = "y", group = "g", testvalue = 10)
  expect_match(g6_svg_text(r), "percent rank among groups", fixed = TRUE)
})

test_that("jjdotchart: a Split By panel with two groups gets a warning, not a failure", {
  set.seed(5)
  d <- data.frame(s = factor(rep(c("S1", "S2"), c(25, 10))),
                  g = factor(c(rep(paste0("G", 1:5), each = 5), rep(c("H1", "H2"), each = 5))),
                  y = rnorm(35, 10, 2))
  r <- ClinicoPath::jjdotchart(data = d, dep = "y", group = "g", grvar = "s", testvalue = 10)
  n <- g6_notices(r)
  expect_match(n, "have only two groups", fixed = TRUE)
  expect_false(grepl("panel statistics could not be computed", n, fixed = TRUE))
})
