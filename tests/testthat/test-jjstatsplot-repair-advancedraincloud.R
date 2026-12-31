# Use the package being checked in either the umbrella or the distributed sibling.
advanced_repair <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  if (length(package) != 1L || is.na(package) || !nzchar(package))
    stop("Cannot determine the package under test", call. = FALSE)
  get(name, envir = asNamespace(package), inherits = FALSE)
}

test_that("clearing an axis clears the entire Advanced Raincloud report; a rejected one leaves it", {
  draw <- advanced_repair("advancedraincloud")
  d <- data.frame(id = factor(rep(seq_len(12), 2)),
                  visit = factor(rep(c("Pre", "Post"), each = 12)),
                  score = c(1:12, 3:13, 16) - 2)
  r <- draw(data = d, x_var = "visit", y_var = "score", id_var = "id",
            # library-audit 2026-12-29: without a baseline the change panel stays blank (a notice says why)
            show_change_scores = TRUE, baseline_group = "Pre", show_statistics = TRUE, show_comparisons = TRUE,
            show_interpretation = TRUE, show_effect_size = TRUE, generate_report = TRUE,
            include_methods = TRUE, show_missing_info = TRUE)
  a <- r$plot$analysis
  panels <- c("statistics", "comparisons", "interpretation", "effect_sizes",
              "change_analysis", "clinical_report", "methods_text")
  visible_text <- function() {
    vapply(panels, function(key) trimws(gsub("<[^>]+>", "", r[[key]]$content)), "")
  }
  original <- visible_text()
  expect_true(all(nzchar(original)))
  for (axis in c("x_var", "y_var")) {
    opt <- a$options$option(axis)
    saved <- opt$value
    for (cleared in c(TRUE, FALSE)) {
      opt$value <- if (cleared) NULL else "absent"
      if (cleared) {
        a$run()
        expect_identical(panels[nzchar(visible_text())], character(), info = axis)
        expect_null(r$plot$state)
      } else {
        expect_error(a$run())
        expect_identical(visible_text(), original, info = axis)
        expect_true(r$plot$state$ready)
      }
      opt$value <- saved
      a$run()
      expect_identical(visible_text(), original)
      expect_true(r$plot$state$ready)
    }
  }
  transform <- a$options$option("log_transform")
  transform$value <- TRUE
  expect_error(a$run(), "negative")
  expect_identical(visible_text(), original)
  expect_true(r$plot$state$ready)
  transform$value <- FALSE
  a$run()
  expect_identical(visible_text(), original)
})

test_that("percentage widths exclude the zero offset on the measurement scale", {
  draw <- advanced_repair("advancedraincloud")
  previous <- ggplot2::last_plot()
  on.exit(ggplot2::set_last_plot(previous), add = TRUE)
  png <- tempfile(fileext = ".png")
  on.exit(unlink(png), add = TRUE)
  for (logged in c(TRUE, FALSE)) for (zero in c(TRUE, FALSE)) {
    d <- data.frame(group = factor(rep(c("A", "B"), each = 4)),
                    value = (0:7 + as.integer(!zero)) / 1000)
    r <- draw(data = d, x_var = "group", y_var = "value", log_transform = logged,
              show_cv_bands = TRUE, cv_band_1 = 15, cv_band_2 = 20)
    r$plot$saveAs(png)
    layers <- ggplot2::ggplot_build(ggplot2::last_plot())$data
    if (logged) {
      caption <- paste(ggplot2::last_plot()$labels$caption, collapse = " ")
      expect_match(caption, "back-transformed group mean")
      labels <- Filter(function(l) !is.null(l$label) &&
                         any(grepl("%", l$label, fixed = TRUE)), layers)
      expect_length(labels, 4L)
      expect_setequal(vapply(labels, function(l) l$label[1], ""),
                      c("\u00b115%", "\u00b120%"))
      expect_true(all(vapply(labels, function(l) l$hjust[1] == 0.5, logical(1))))
      expect_true(all(vapply(labels, function(l) {
        if (l$label[1] == "\u00b115%") l$vjust[1] > 1 else l$vjust[1] < 0
      }, logical(1))))
    }
    offset <- if (logged && zero) 0.01 else 0
    for (colour in c("orange", "red")) {
      bands <- Filter(function(l) !is.null(l$ymin) && identical(l$fill[1], colour), layers)
      expect_length(bands, 2L)
      width <- if (colour == "orange") 0.15 else 0.20
      for (i in seq_along(bands)) {
        y <- d$value[as.integer(d$group) == i]
        centre <- if (logged) prod(y + offset)^(1 / length(y)) - offset else mean(y)
        limits <- c(bands[[i]]$ymin, bands[[i]]$ymax)
        if (logged) limits <- exp(limits) - offset
        expect_equal(limits, centre * c(1 - width, 1 + width), tolerance = 1e-10)
      }
    }
  }
})
