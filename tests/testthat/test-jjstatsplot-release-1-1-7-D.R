# Release 1.1.7 independent review, group D (linechart, lollipop, jjsegmentedtotalbar,
# jjarcdiagram). Each test fails on the 1.1.6 code. Audit: development-scripts/audit_jjstatsplot_D.R

d_pkg <- function() {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package)))
        stop("Cannot determine package under test", call. = FALSE)
    package
}

d_run <- function(fn, data, ...) {
    ns <- asNamespace(d_pkg())
    options <- get(paste0(fn, "Options"), envir = ns, inherits = FALSE)$new(...)
    analysis <- get(paste0(fn, "Class"), envir = ns, inherits = FALSE)$new(options = options, data = data)
    suppressWarnings(suppressMessages({ analysis$init(); analysis$run() }))
    analysis
}

d_plain <- function(html) gsub("\\s+", " ", gsub("<[^>]+>", " ", html))

test_that("jjarcdiagram: hub ties use a relative tolerance (weights of order 1e-9 are not all tied)", {
    # Strengths a = 6e-10, b = 4e-10, c = 3e-10, d = 1e-10 (e.g. Kd in molar). The 1.1.6
    # absolute tolerance of 1e-9 reported all four nodes as tied hubs.
    ed <- data.frame(s = c("a", "a", "a", "b"), t = c("b", "c", "d", "c"),
                     w = c(3e-10, 2e-10, 1e-10, 1e-10))
    a <- d_run("jjarcdiagram", ed, source = "s", target = "t", weight = "w",
               showStats = TRUE, showSummary = TRUE)
    details <- function(x) x$results$networkStats$getCell(rowKey = "degree", col = "details")$value
    stats <- d_plain(a$results$networkInterpretation$content)
    report <- d_plain(a$results$reportSentence$content)
    expect_match(details(a), "^a \\(")
    expect_false(grepl("tied", paste(stats, details(a)), fixed = TRUE))
    # jjstatsplot 1.2.1: the report no longer says "emerged as the most highly connected hub
    #   ..., suggesting a central role" (overclaim); it names the most connected node.
    expect_match(report, "The entity 'a' is the most connected node", fixed = TRUE)
    # The value is shown, not round(6e-10, 2) = 0
    expect_equal(a$results$networkStats$getCell(rowKey = "weighted", col = "value")$value, 6e-10)
    expect_match(stats, "6e-10 weighted strength", fixed = TRUE)
    # Genuine ties are still reported
    ed2 <- data.frame(s = c("a", "b"), t = c("c", "c"), w = c(1e-10, 1e-10))
    a2 <- d_run("jjarcdiagram", ed2, source = "s", target = "t", weight = "w", showStats = TRUE)
    expect_match(details(a2), "^c \\(")
})

test_that("jjsegmentedtotalbar: Brewer palettes give every segment its own colour beyond 8/9/12", {
    seg_fills <- function(pal, k) {
        d <- data.frame(x = factor(rep(c("A", "B"), each = k)),
                        s = factor(rep(sprintf("s%02d", seq_len(k)), 2)),
                        n = rep(seq_len(k), 2))
        a <- d_run("jjsegmentedtotalbar", d, x_var = "x", y_var = "n", fill_var = "s",
                   show_plot = TRUE, color_palette = pal)
        p <- a$.__enclos_env__$private$.plotTraditional(a$results$plot$state$data,
                                                        a$results$plot, NULL, NULL)
        suppressWarnings(ggplot2::layer_data(p, 1)$fill)
    }
    for (pal in c("dark2", "set1", "paired")) {
        f <- seg_fills(pal, 13)
        expect_false(anyNA(f))
        expect_equal(length(unique(f)), 13L)
    }
    # Within the palette size the colours are unchanged from scale_fill_brewer()
    expect_equal(unique(seg_fills("dark2", 5)),
                 scales::brewer_pal(type = "qual", palette = "Dark2")(5))
    expect_equal(unique(seg_fills("set1", 2)),
                 scales::brewer_pal(type = "qual", palette = "Set1")(3)[1:2])
})

test_that("linechart: the slope row names its unit for a Date (day) and POSIXct (second) X", {
    set.seed(2)
    y <- 1:10 + stats::rnorm(10, 0, 0.5)
    slope_row <- function(a) {
        df <- a$results$correlation$asDF
        df[gsub('"', "", rownames(df)) == "slope", ]
    }
    d_dt <- data.frame(tt = as.POSIXct("2024-01-01", tz = "UTC") + (0:9) * 86400, y = y)
    r_dt <- slope_row(d_run("linechart", d_dt, xvar = "tt", yvar = "y", trendline = TRUE))
    expect_equal(r_dt$value, unname(stats::coef(stats::lm(y ~ as.numeric(tt), d_dt))[2]), tolerance = 1e-10)
    expect_match(r_dt$interpretation, "one unit of X is one second", fixed = TRUE)

    d_d <- data.frame(dd = as.Date("2024-01-01") + 0:9, y = y)
    r_d <- slope_row(d_run("linechart", d_d, xvar = "dd", yvar = "y", trendline = TRUE))
    expect_equal(r_d$value, unname(stats::coef(stats::lm(y ~ as.numeric(dd), d_d))[2]), tolerance = 1e-10)
    expect_match(r_d$interpretation, "one unit of X is one day", fixed = TRUE)

    # A plain numeric X carries no unit sentence
    r_n <- slope_row(d_run("linechart", data.frame(t = 1:10, y = y), xvar = "t", yvar = "y", trendline = TRUE))
    expect_false(grepl("one unit of X", r_n$interpretation, fixed = TRUE))
})

test_that("D-REFS: every reference field jmvcore writes verbatim to a protobuf string is a string", {
  # jmvcore's Analysis$asProtoBuf() assigns author/title/publisher/url/pages to string fields
  # without paste() (only year/volume/issue are coerced). An unquoted `pages: 1541` in
  # 00refs.yaml compiled to a number, and every jjdotchart and jjcorrmat run failed to
  # serialize in jamovi with "cannot convert to string" (found 2026-11-30, engine harness).
  pkg_dir <- testthat::test_path("..", "..")
  pkg <- if (file.exists(file.path(pkg_dir, "DESCRIPTION"))) {
    unname(read.dcf(file.path(pkg_dir, "DESCRIPTION"), fields = "Package")[1, 1])
  } else testthat::testing_package()
  refs <- get(".jmvrefs", envir = asNamespace(pkg), inherits = FALSE)
  for (key in names(refs)) for (f in intersect(c("author", "title", "publisher", "url", "pages"), names(refs[[key]]))) {
    v <- refs[[key]][[f]]
    expect_true(is.character(v) && length(v) == 1L, info = paste0(key, "$", f, " is ", class(v)[1]))
  }
})
