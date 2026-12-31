# Exercise the same wrapper in the umbrella and in a generated sibling.
local({
  pkg <- if (file.exists("../../DESCRIPTION")) {
    read.dcf("../../DESCRIPTION", "Package")[[1]]
  } else if (file.exists("DESCRIPTION")) {
    read.dcf("DESCRIPTION", "Package")[[1]]
  } else {
    testthat::testing_package()
  }
  dm <- get("diagnosticmeta", envir = asNamespace(pkg), inherits = FALSE)
  run <- function(d, ...) {
    dm(data = d, study = "id", true_positives = "tp", false_positives = "fp",
       false_negatives = "fn", true_negatives = "tn", ...)
  }
  studies <- function() {
    data.frame(id = paste0("S", 1:10), tp = rep(c(35, 90), 5), fp = rep(c(15, 10), 5),
               fn = rep(c(15, 10), 5), tn = rep(c(35, 90), 5))
  }
  draw <- function(image) {
    file <- tempfile(fileext = ".png")
    on.exit(unlink(file))
    expect_true(image$saveAs(file))
    ggplot2::last_plot()
  }

  test_that("D1: exact Deeks fit gives no slope inference in either output", {
    r <- run(studies(), bivariate_analysis = FALSE, publication_bias = TRUE, funnel_plot = TRUE)
    pb <- r$publicationbias$asDF
    expect_true(is.na(pb$statistic) && is.na(pb$p_value))
    expect_match(pb$interpretation, "Not estimable", fixed = TRUE)
    p <- draw(r$funnelplot)
    expect_match(p$labels$subtitle, "Not estimable", fixed = TRUE)
    expect_length(p$layers, 1L)
  })

  test_that("D1: noisy data preserve weighted slope, t reference and funnel line", {
    d <- studies()
    d$tp <- d$tp + rep(1:5, each = 2)
    d$fp <- d$fp + rep(1:2, each = 5)
    w <- with(d, 4 / (1 / (tp + fn) + 1 / (fp + tn)))
    x <- 1 / sqrt(w)
    y <- with(d, log(tp * tn / (fp * fn)))
    xc <- x - stats::weighted.mean(x, w)
    yc <- y - stats::weighted.mean(y, w)
    beta <- sum(w * xc * yc) / sum(w * xc^2)
    df <- nrow(d) - 2L
    se <- sqrt(sum(w * (yc - beta * xc)^2) / df / sum(w * xc^2))
    r <- run(d, bivariate_analysis = FALSE, publication_bias = TRUE, funnel_plot = TRUE)
    pb <- r$publicationbias$asDF
    expect_equal(pb$statistic, beta / se, tolerance = 1e-9)
    expect_equal(pb$p_value, 2 * stats::pt(-abs(beta / se), df), tolerance = 1e-9)
    p <- draw(r$funnelplot)
    expect_length(p$layers, 2L)
    expect_match(p$labels$subtitle, sprintf("t = %.2f on 8 df", beta / se), fixed = TRUE)
  })

  test_that("D2: fitted treatment indicators identify each displayed contrast", {
    d <- data.frame(
      id = paste0("S", 1:30), tp = rep(c(90, 50, 10), 10), fn = rep(c(10, 50, 90), 10),
      fp = rep(c(20, 50, 80), 10), tn = rep(c(80, 50, 20), 10),
      z = factor(rep(c("1", "2", "3"), 10), levels = c("3", "2", "1"))
    )
    stats::contrasts(d$z) <- stats::contr.treatment(3, base = 2)
    fit <- run(d, bivariate_analysis = FALSE, method = "fixed", covariate = "z",
               meta_regression = TRUE)$metaregression
    t <- fit$asDF
    for (measure in c("Sensitivity", "Specificity")) {
      estimates <- t[t$measure == measure, ]
      effect <- if (measure == "Sensitivity") log(9) else log(4)
      expect_equal(estimates$estimate[match(c("z 1", "z 3"), estimates$parameter)],
                   c(effect, -effect), tolerance = 1e-9)
    }
    expect_match(fit$notes$scale$note, "reference level '2'", fixed = TRUE)
  })

  test_that("D3: neutral likelihood ratios agree in summary, guide and notices", {
    for (k in c(10, 20)) {
      d <- data.frame(id = paste0("S", 1:10), tp = k, fp = k, fn = 100 - k, tn = 100 - k)
      r <- run(d, method = "fixed", show_analysis_summary = TRUE)
      expect_equal(r$bivariateresults$asDF$estimate[3:5], rep(1, 3), tolerance = 1e-12)
      expect_false(grepl("below chance|1.00x more likely", r$summary$content))
      expect_false(grepl("diagnostic odds ratio is below 1", .native_notice_text(r)))
      expect_match(r$summary$content, "unchanged", fixed = TRUE)
    }
  })

  test_that("D4: a study sharing the summary label has its own forest row", {
    d <- studies()
    d$id[1:2] <- c("Pooled estimate", "Pooled estimate #1")
    r <- run(d, method = "fixed", forest_plot = TRUE)
    p <- ggplot2::ggplot_build(draw(r$forestplot))
    for (i in 1:2) {
      points <- p$data[[1]]
      summary <- p$data[[4]]
      expect_length(unique(p$layout$panel_params[[i]]$y$get_labels()), nrow(d) + 1L)
      expect_false(summary$y[summary$PANEL == i] %in% points$y[points$PANEL == i])
    }
  })

  test_that("D5: rounding noise is resolved before arm checks and all arithmetic", {
    d <- studies()
    d$tp[1] <- 35.999999999
    d$tp[2] <- 1e-9
    d$fn[2] <- 0
    r <- run(d, bivariate_analysis = FALSE, show_individual_studies = TRUE,
             publication_bias = TRUE, funnel_plot = TRUE)
    table <- r$individualstudies$asDF
    expect_equal(table$tp[1], 36)
    expect_equal(table$sample_size[1], 101)
    expect_equal(table$sensitivity[1], 36 / 51, tolerance = 1e-13)
    expect_equal(r$funnelplot$state$tp[1], 36, tolerance = 0)
    expect_false("S2" %in% table$study)
    expect_match(.native_notice_text(r), "No diseased or no non-diseased participants", fixed = TRUE)
  })

  test_that("D5: both cell and study total must fit integer table columns", {
    d <- studies()
    for (value in c(3e9, .Machine$integer.max)) {
      d$tp[1] <- value
      expect_error(run(d, bivariate_analysis = FALSE, show_individual_studies = TRUE),
                   "2147483647", fixed = TRUE)
    }
    d$tp[1] <- .Machine$integer.max - sum(d[1, c("fp", "fn", "tn")])
    r <- run(d, bivariate_analysis = FALSE, show_individual_studies = TRUE)
    expect_equal(r$individualstudies$asDF$sample_size[1], .Machine$integer.max)
  })

  test_that("D6: zero-cell correction and model eligibility are distinct", {
    d <- studies()
    d$fn[1:2] <- 0
    d$z <- factor(rep(c("A", "B"), 5))
    d$z[1] <- NA
    r <- run(d, bivariate_analysis = FALSE, method = "fixed",
             meta_regression = TRUE, covariate = "z")
    expect_false(grepl("each model uses every study", .native_notice_text(r), fixed = TRUE))
    expect_match(.native_notice_text(r), "available covariate", fixed = TRUE)
    notes <- r$metaregression$notes
    expect_match(notes$covariate_missing$note, "1 of 10 studies were excluded", fixed = TRUE)
    expect_false(grepl("pooled estimates above", notes$covariate_missing$note, fixed = TRUE))
    expect_match(notes$zero_cell$note, "1 study/studies with a zero cell", fixed = TRUE)
  })

  test_that("D7: example headings and categories translate while study IDs stay literal", {
    cls <- get("diagnosticmetaClass", envir = asNamespace(pkg), inherits = FALSE)
    render <- cls$private_methods$.populateInstructions
    target <- list(results = list(instructions = list(setContent = identity)))
    mark <- function(x) paste0("translated-", x)
    environment(render) <- list2env(list(self = target, . = mark), parent = environment(render))
    html <- render()
    for (label in c("Patient population", "Mixed", "Early stage"))
      expect_match(html, paste0(">", mark(label), "<"), fixed = TRUE)
    for (id in c("Smith_2020", "Johnson_2021"))
      expect_match(html, paste0(">", id, "<"), fixed = TRUE)
  })
})
