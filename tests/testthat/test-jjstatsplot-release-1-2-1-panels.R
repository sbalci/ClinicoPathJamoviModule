# Regression test for the jjstatsplot 1.2.1 release review: Split By plot sizing.
# jamovi calls .init() with the columns and their factor levels but no rows. The grouped plots
# counted panels from the rows, so they were always sized for one panel. Sizing at .init() with
# a zero-row frame must now match sizing with the full data.

ns_get <- function(nm) getFromNamespace(nm, "ClinicoPath")
init_size <- function(fn, data, image, ...) {
  a <- ns_get(paste0(fn, "Class"))$new(options = ns_get(paste0(fn, "Options"))$new(...), data = data)
  a$init()
  img <- a$results[[image]]
  c(width = img$width, height = img$height)
}

set.seed(3)
d <- data.frame(
  y = rnorm(80), x = rnorm(80), z = rnorm(80),
  cat = factor(sample(c("a", "b"), 80, TRUE)),
  grp = factor(rep(c("G1", "G2"), 40)),
  site = factor(rep(c("S1", "S2", "S3", "S4"), each = 20))
)
d0 <- d[0, ]

cases <- list(
  list("jjbarstats", "plot2", dep = "cat", group = "grp", grvar = "site"),
  list("jjhistostats", "plot2", dep = "y", grvar = "site"),
  list("jjbetweenstats", "plot2", dep = "y", group = "grp", grvar = "site"),
  list("jjcorrmat", "plot2", dep = c("y", "x", "z"), grvar = "site"),
  list("jjdotplotstats", "plot2", dep = "y", group = "grp", grvar = "site"),
  list("jjpiestats", "plot4", dep = "cat", group = "grp", grvar = "site"),
  list("jjscatterstats", "plot2", dep = "y", group = "x", grvar = "site"),
  list("jwaffle", "plot", groups = "cat", facet = "site"),
  # module audit 2026-12-21: missed by the first pass
  list("jjdotchart", "plot2", dep = "y", group = "grp", grvar = "site", testvalue = 0),
  list("statsplot2", "plot", dep = "y", group = "grp", grvar = "site")
)

for (cs in cases) {
  fn <- cs[[1]]; image <- cs[[2]]; opts <- cs[-(1:2)]
  test_that(paste(fn, "sizes the Split By plot for every panel when .init() has no rows"), {
    full <- do.call(init_size, c(list(fn, d, image), opts))
    empty <- do.call(init_size, c(list(fn, d0, image), opts))
    one <- do.call(init_size, c(list(fn, droplevels(d[d$site == "S1", ]), image), opts))
    expect_equal(empty, full)
    expect_gt(prod(empty), prod(one))
  })
}
