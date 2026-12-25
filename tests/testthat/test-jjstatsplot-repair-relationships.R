# Compare the exported analyses and the actual rendered layers with independent references.
relationship_function <- function(name) {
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

relationship_plot <- function(image) {
  path <- tempfile(fileext = ".png")
  previous <- ggplot2::last_plot()
  on.exit({
    unlink(path)
    ggplot2::set_last_plot(previous)
  })
  ggplot2::set_last_plot(NULL)
  # Enable the production renderer even for images with a testthat fast path.
  withr::with_envvar(c(TESTTHAT = "false"), image$saveAs(path))
  ggplot2::last_plot()
}

relationship_notes <- function(res) {
  notices <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), res$items)
  paste(vapply(notices, function(x) x$content, ""), collapse = " ")
}

test_that("automatic scatter uses attainable Spearman tails for both signs of perfect ranks", {
  automatic <- relationship_function("statsplot2")
  for (x in list(c(1, 1, 1, 2, 2), c(1, 1, 2, 2), 1:4)) {
    # Enumerate all permutations, including the same multiplicity for every tied arrangement.
    perms <- function(z) {
      if (length(z) == 1L) return(matrix(z, 1, 1))
      do.call(rbind, lapply(seq_along(z), function(i) cbind(z[i], perms(z[-i]))))
    }
    for (direction in c(1, -1)) {
      d <- data.frame(x = x, y = direction * x^2)
      tail <- mean(abs(cor(x, t(perms(d$y)), method = "spearman")) > 1 - 1e-12)
      a <- automatic(d, dep = "y", group = "x", distribution = "np", showSummary = TRUE)
      p <- relationship_plot(a$plot)
      row <- ggstatsplot::extract_stats(p)$subtitle_data
      expect_equal(row$estimate, direction)
      expect_equal(row$p.value, tail, tolerance = 1e-12)
      expect_true(is.na(row$conf.low) && is.na(row$conf.high))
      expect_match(a$summary$content, sprintf("p = %.3f", tail), fixed = TRUE)
      expect_match(a$summary$content, "S = ", fixed = TRUE)
      expect_false(grepl("95% CI", a$summary$content, fixed = TRUE))
      expect_match(paste(deparse(p$labels$subtitle), collapse = ""), sprintf("%.3f", tail),
                   fixed = TRUE)
    }
  }
})

test_that("the adjusted split results use the same exact tails as both scatter panels", {
  d <- data.frame(x = rep(c(1, 1, 1, 2, 2), 2), g = factor(rep(c("A", "B"), each = 5)))
  d$y <- ifelse(d$g == "A", d$x^2, -d$x^2)
  a <- relationship_function("statsplot2")(
    d, dep = "y", group = "x", grvar = "g", distribution = "np", showSummary = TRUE
  )
  p <- relationship_plot(a$plot)
  rows <- ggstatsplot::extract_stats(p)
  expect_length(rows, 2)
  for (i in 1:2) {
    expect_equal(rows[[i]]$subtitle_data$p.value, 1 / choose(5, 2))
    expect_equal(rows[[i]]$subtitle_data$estimate, c(1, -1)[i])
    expect_match(paste(deparse(p[[i]]$labels$subtitle), collapse = ""), "0.100", fixed = TRUE)
  }
  for (txt in c(a$summary$content, relationship_notes(a))) {
    expect_match(txt, "p_Holm = 0.200", fixed = TRUE)
    expect_match(txt, "p_FDR = 0.100", fixed = TRUE)
  }
})

test_that("automatic Winsorized inference agrees with direct t and paired bootstrap calculations", {
  d <- withr::with_seed(50, data.frame(x = rnorm(40), y = rnorm(40)))
  d$y <- d$y + 0.22 * d$x
  win <- function(v) pmin(pmax(v, sort(v)[9]), sort(v)[32])
  rw <- cor(win(d$x), win(d$y))
  stat <- rw * sqrt(38 / (1 - rw^2))
  pv <- 2 * pt(-abs(stat), 40 - 2 * 8 - 2)
  boot <- function(seed) withr::with_seed(seed, {
    b <- replicate(599, {
      idx <- sample.int(40, replace = TRUE)
      cor(win(d$x[idx]), win(d$y[idx]))
    })
    sort(b)[c(15, 585)]
  })
  automatic <- relationship_function("statsplot2")
  for (seed in c(42L, 20250101L)) {
    a <- automatic(d, dep = "y", group = "x", distribution = "r", seed = seed,
                   showSummary = TRUE, showExplanations = TRUE)
    p <- relationship_plot(a$plot)
    row <- ggstatsplot::extract_stats(p)$subtitle_data
    expect_equal(row$estimate, rw)
    expect_equal(row$statistic, stat)
    expect_equal(row$df.error, 22)
    expect_equal(row$p.value, pv)
    expected_ci <- boot(seed)
    expect_equal(c(row$conf.low, row$conf.high), expected_ci)
    for (endpoint in expected_ci) {
      text <- base::format(signif(endpoint, 4L), trim = TRUE)
      expect_match(a$summary$content, text, fixed = TRUE)
      expect_match(paste(deparse(p$labels$subtitle), collapse = ""), text, fixed = TRUE)
    }
    expect_match(a$summary$content, "df = 22", fixed = TRUE)
    expect_match(a$summary$content, "p = 0.0502", fixed = TRUE)
    expect_match(a$ExplanationMessage$content, "Winsorized Pearson", fixed = TRUE)
    expect_false(grepl("percentage bend", a$ExplanationMessage$content, fixed = TRUE))
    subtitle <- paste(deparse(p$labels$subtitle), collapse = " ")
    for (term in c("0.0502", "22", "Winsorized", "bootstrap")) {
      expect_match(subtitle, term, fixed = TRUE)
    }
  }
  d2 <- rbind(transform(d, g = "A"), transform(d, g = "B", y = -y))
  d2$g <- factor(d2$g, levels = c("B", "A"))
  a <- automatic(d2, dep = "y", group = "x", grvar = "g", distribution = "r",
                 seed = 42L, showSummary = TRUE)
  p <- relationship_plot(a$plot)
  expect_match(a$summary$content, "p_FDR = 0.0502", fixed = TRUE)
  expect_match(relationship_notes(a), "p_FDR = 0.0502", fixed = TRUE)
  for (i in 1:2) {
    row <- ggstatsplot::extract_stats(p[[i]])$subtitle_data
    expect_equal(row$p.value, pv)
    expect_equal(row$df.error, 22)
    expect_equal(row$estimate, c(-rw, rw)[i])
    key <- paste0("42|", levels(d2$g)[i])
    seed <- strtoi(substr(digest::digest(key, algo = "crc32", serialize = FALSE), 1, 7), 16) + 1L
    ci <- boot(seed)
    expect_equal(c(row$conf.low, row$conf.high), if (i == 1) -rev(ci) else ci)
  }
})

test_that("matrix display precision never changes colors, areas or plotted correlations", {
  u <- 2 * pi * (1:100) / 100
  d <- data.frame(x = sin(u), y = .49 * sin(u) + sqrt(1 - .49^2) * cos(u),
                  z = -.49 * sin(u) + sqrt(1 - .49^2) * cos(u))
  for (method in c("square", "circle")) {
    layers <- lapply(c(0L, 2L), function(k) {
      a <- relationship_function("jjcorrmat")(
        d, dep = c("x", "y", "z"), matrixmethod = method, matrixtype = "lower", k = k
      )
      p <- relationship_plot(a$plot)
      expected <- cor(d)[cbind(as.character(p$data$Var1), as.character(p$data$Var2))]
      expect_equal(p$data$value, expected, tolerance = 1e-13)
      built <- ggplot2::ggplot_build(p)$data
      expect_equal(as.numeric(built[[2]]$label), round(expected, k))
      built[[1]]
    })
    expect_equal(layers[[1]]$fill, layers[[2]]$fill)
    expect_length(unique(layers[[1]]$fill), 3)
    if (method == "circle") expect_equal(layers[[1]]$size, layers[[2]]$size)
  }
})

test_that("incomplete alpha falls back to fixed opacity only for otherwise complete pairs", {
  d <- data.frame(x = 1:10, y = c(1, 4, 3, 6, 7, 8, 9, 7, 9, 4), shade = c(1:7, NA, Inf, NA))
  scatter <- function(data) relationship_function("jjscatterstats")(
    data, dep = "x", group = "y", alphavar = "shade", sizevar = "x", pointalpha = .35
  )
  a <- scatter(d)
  layer <- ggplot2::ggplot_build(relationship_plot(a$plot3))$data[[1]]
  expect_equal(layer$alpha, rep(.35, 10))
  expect_length(unique(layer$size), 10)
  expect_match(relationship_notes(a), "Alpha mapping skipped", fixed = TRUE)
  expect_match(relationship_notes(a), "3 complete pairs", fixed = TRUE)
  d$x[8:10] <- NA
  b <- scatter(d)
  layer <- ggplot2::ggplot_build(relationship_plot(b$plot3))$data[[1]]
  expect_length(unique(layer$alpha), 7)
  expect_false(grepl("Alpha mapping skipped", relationship_notes(b), fixed = TRUE))
})

test_that("automatic scatter explains collapsed panels and cautions on perfect robust alignment", {
  d <- data.frame(x = c(rep(1, 9), 2, 1:10, 11:20), y = c(1:10, 1:10, -(1:10)),
                  arm = factor(rep(c("Flat", "Positive", "Negative"), each = 10)))
  automatic <- relationship_function("statsplot2")
  a <- automatic(d, dep = "y", group = "x", grvar = "arm", distribution = "r", showSummary = TRUE)
  notes <- relationship_notes(a)
  expect_match(notes, "Flat", fixed = TRUE)
  expect_match(notes, "variation after Winsorization", fixed = TRUE)
  expect_false(grepl("at least 2 groups", notes, fixed = TRUE))
  expect_false(grepl("fewer than 2 groups", a$summary$content, fixed = TRUE))
  expect_match(a$summary$content, "Flat", fixed = TRUE)
  expect_match(notes, "Perfect Winsorized alignment", fixed = TRUE)
  expect_match(a$summary$content, "Approximate p-value may be unreliable", fixed = TRUE)
  tiny <- data.frame(x = c(1, 1, 1, 2, 2), y = c(3, 3, 3, 4, 4))
  b <- automatic(tiny, dep = "y", group = "x", distribution = "r")
  expect_match(relationship_notes(b), "Perfect Winsorized alignment", fixed = TRUE)
  expect_match(paste(deparse(relationship_plot(b$plot)$labels$subtitle), collapse = ""),
               "Approximate p-value may be unreliable", fixed = TRUE)
  c <- automatic(tiny, dep = "y", group = "x", distribution = "np")
  expect_false(grepl("Perfect Winsorized alignment", relationship_notes(c), fixed = TRUE))
})
