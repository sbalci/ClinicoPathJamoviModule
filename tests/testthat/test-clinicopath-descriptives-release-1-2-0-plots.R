# Regression tests for the defects repaired in agepyramid, alluvial, vartree and venn for
# the ClinicoPathDescriptives 1.2.0 release review. Each block fails on the
# pre-fix build. Oracles are computed here with base R on data built in the block.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

# Text of every notice banner of a results object, one string.
.rel_notice_text <- function(res) {
  items <- res$.__enclos_env__$private$.items
  paste(unlist(lapply(items, function(it) if (inherits(it, "Notice")) it$content)), collapse = "\n")
}

.rel_plain <- function(html) gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(html)))

# Text lines of the tree drawn by vartree (SVG <text> elements).
.rel_tree_text <- function(res) {
  svg <- as.character(res$text1$content)
  gsub("<[^>]+>", "", regmatches(svg, gregexpr("<text[^>]*>[^<]*</text>", svg))[[1]])
}

.rel_vartree <- function(...) {
  args <- list(...)
  for (k in c("percvarLevel", "pruneLevel1", "pruneLevel2", "followLevel1", "followLevel2"))
    if (!k %in% names(args)) args[k] <- list(NULL)
  do.call(.rel_get("vartree"), args)
}

# var3..var7 and their levels are required arguments; unused ones are NULL.
.rel_venn_unused <- function(from) {
  nm <- as.vector(rbind(paste0("var", from:7), paste0("var", from:7, "true")))
  stats::setNames(vector("list", length(nm)), nm)
}

# ---- alluvial -----------------------------------------------------------------

test_that("alluvial: translucent flow shading draws with the Easy Alluvial engine instead of an error panel", {
  # Fails before the fix where easyalluvial is 0.4.0 (jamovi's package snapshot), whose
  # alluvial_wide() has no flow_border_size argument.
  skip_if_not_installed("easyalluvial")
  d <- data.frame(Stage = factor(rep(c("Low", "High"), c(6, 4))),
                  Grade = factor(rep(c("G1", "G2", "G3", "G1"), c(4, 2, 3, 1))))
  opts <- .rel_get("alluvialOptions")$new(vars = c("Stage", "Grade"), engine = "easyalluvial",
                                          colorPalette = "default", enhancedGradients = TRUE)
  a <- .rel_get("alluvialClass")$new(options = opts, data = d)
  a$run()
  pv <- a$.__enclos_env__$private
  failure <- NULL
  unlockBinding(".messagePlot", pv)
  pv$.messagePlot <- function(text) failure <<- text
  tf <- tempfile(fileext = ".png")
  grDevices::png(tf)
  on.exit({ grDevices::dev.off(); unlink(tf) }, add = TRUE)
  drawn <- pv$.plot(a$results$plot, ggtheme = jmvcore::theme_default(scale = "both", palette = "jmv"),
                    theme = list(palette = "jmv"))
  expect_null(failure)
  expect_true(isTRUE(drawn))
})

# ---- venn ---------------------------------------------------------------------

test_that("venn: a minimum intersection size keeps every selected set in the annotated UpSet plot and reports what it hides", {
  skip_if_not_installed("ComplexUpset")
  # HER2 is positive only in patterns smaller than the minimum size: the set the
  # pre-fix plot dropped. Columns: ER, PR, HER2, Ki67, number of cases.
  pat <- rbind(c(1, 0, 0, 0, 40), c(0, 1, 0, 0, 30), c(1, 1, 0, 0, 25), c(0, 0, 0, 1, 20), c(1, 0, 0, 1, 15),
               c(0, 0, 0, 0, 12), c(1, 0, 1, 0, 6), c(0, 0, 1, 0, 5), c(0, 1, 1, 0, 4), c(1, 1, 1, 1, 3))
  d <- as.data.frame(lapply(1:4, function(j) factor(c("Neg", "Pos")[rep(pat[, j], pat[, 5]) + 1L],
                                                    levels = c("Neg", "Pos"))))
  names(d) <- c("ER", "PR", "HER2", "Ki67")
  d$ER[c(1, 50)] <- NA
  d$Ki67[100] <- NA
  min_size <- 10L

  # Oracle: membership patterns among complete cases.
  cc <- d[stats::complete.cases(d), ]
  pattern_n <- table(do.call(paste, lapply(cc, function(x) as.integer(x == "Pos"))))
  hidden <- pattern_n[pattern_n < min_size]
  shown <- pattern_n[pattern_n >= min_size]
  expect_gt(length(hidden), 1L)
  expect_false(any(substr(names(shown), 5, 5) == "1"))

  run <- function(minSize) {
    opts <- do.call(.rel_get("vennOptions")$new, c(
      list(var1 = "ER", var1true = "Pos", var2 = "PR", var2true = "Pos", var3 = "HER2", var3true = "Pos",
           var4 = "Ki67", var4true = "Pos", show_ggvenn = FALSE, show_complexUpset = TRUE, minSize = minSize),
      .rel_venn_unused(5)))
    a <- .rel_get("vennClass")$new(options = opts, data = d)
    a$run()
    a
  }
  a <- run(min_size)
  expect_match(.rel_notice_text(a$results), sprintf(
    "so %d intersections holding %d of the %d analyzed cases are not drawn",
    length(hidden), sum(hidden), nrow(cc)), fixed = TRUE)
  expect_no_match(.rel_notice_text(run(0)$results), "are not drawn in the annotated UpSet plot", fixed = TRUE)

  # Every selected set is still a row of the plot that the renderer builds.
  pv <- a$.__enclos_env__$private
  st <- a$results$plotComplexUpset$state
  wrapped <- pv$.plotComplexUpsetHelper(pv$.membershipRows(st), labels = st$labels, pattern_counts = st$counts)
  inner <- Filter(Negate(is.null), attr(wrapped, "grobs"))[[1]]
  walk <- function(q) c(list(q), unlist(lapply(q$patches$plots, walk), recursive = FALSE))
  strings <- function(df) if (is.data.frame(df))
    unlist(lapply(df, function(x) if (is.character(x) || is.factor(x)) unique(as.character(x))))
  drawn <- unique(unlist(lapply(walk(inner), function(q)
    c(strings(q$data), unlist(lapply(q$layers, function(l) strings(l$data)))))))
  expect_setequal(intersect(names(d), drawn), names(d))
})

test_that("venn: the report sentence for a single analyzed case says 'case', not 'cases'", {
  d <- data.frame(ER = factor("Neg", levels = c("Neg", "Pos")), PR = factor("Pos", levels = c("Neg", "Pos")))
  res <- do.call(.rel_get("venn"), c(
    list(data = d, var1 = "ER", var1true = "Pos", var2 = "PR", var2true = "Pos", reportSentences = TRUE),
    .rel_venn_unused(3)))
  txt <- .rel_plain(res$reportSentences$content)
  expect_match(txt, "ER was Pos in 0 of 1 case (0%).", fixed = TRUE)
  expect_match(txt, "PR was Pos in 1 of 1 case (100%).", fixed = TRUE)
  expect_no_match(txt, "of 1 cases", fixed = TRUE)
})

# ---- vartree ------------------------------------------------------------------

test_that("vartree: cases removed only because the summary variable is missing are counted in a notice", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  set.seed(11)
  n <- 200
  v <- data.frame(Grade = factor(sample(c("G1", "G2", "G3"), n, TRUE, c(.3, .5, .2))),
                  LVI = factor(sample(c("Absent", "Present"), n, TRUE, c(.6, .4))),
                  Age = round(rnorm(n, 60, 12), 1))
  v$Grade[sample(n, 12)] <- NA
  v$LVI[sample(n, 20)] <- NA
  v$Age[sample(n, 30)] <- NA
  only_age <- sum(stats::complete.cases(v[, c("Grade", "LVI")]) & is.na(v$Age))
  expect_gt(only_age, 1L)

  res <- .rel_vartree(data = v, vars = c("Grade", "LVI"), excl = TRUE, summaryvar = "Age")
  expect_match(.rel_notice_text(res), sprintf(
    "summary variable 'Age': %d cases with every other selected variable recorded were removed", only_age),
    fixed = TRUE)
  # The root of the tree is the complete-case count, which is what the notice explains.
  expect_true(any(grepl(as.character(sum(stats::complete.cases(v))), .rel_tree_text(res)[1:2], fixed = TRUE)))

  one <- data.frame(G = factor(rep(c("a", "b"), 10)), x = c(NA, seq_len(19)))
  expect_match(.rel_notice_text(.rel_vartree(data = one, vars = "G", excl = TRUE, summaryvar = "x")),
               "1 case with every other selected variable recorded was removed", fixed = TRUE)

  # No exclusion, or nothing lost to the summary variable: no such notice.
  expect_no_match(.rel_notice_text(.rel_vartree(data = v, vars = c("Grade", "LVI"), excl = FALSE, summaryvar = "Age")),
                  "with every other selected variable recorded", fixed = TRUE)
  expect_no_match(.rel_notice_text(.rel_vartree(data = v[!is.na(v$Age), ], vars = c("Grade", "LVI"), excl = TRUE,
                                                summaryvar = "Age")),
                  "with every other selected variable recorded", fixed = TRUE)
})

test_that("vartree: a one-observation summary leaves the SD out instead of printing SD=NA", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(A = factor(c("a", "a", "a", "b", "b", "c", NA)), x = c(1, 2, 3, 4, 5, 26, 7))
  res <- .rel_vartree(data = d, vars = "A", summaryvar = "x", pattern = TRUE, ptable = TRUE)

  cells <- unlist(lapply(res$text2$asDF, as.character))
  expect_true(sprintf("mean=%.1f", d$x[6]) %in% cells)
  expect_true(sprintf("mean=%.1f, SD=%.3f", mean(d$x[4:5]), stats::sd(d$x[4:5])) %in% cells)
  expect_false(any(grepl("SD=NA", cells, fixed = TRUE)))

  tree <- .rel_tree_text(.rel_vartree(data = d, vars = "A", summaryvar = "x", summarylocation = "allnodes"))
  expect_true(any(grepl(sprintf("mean=%.1f", d$x[6]), tree, fixed = TRUE)))
  expect_false(any(grepl("SD=NA", tree, fixed = TRUE)))
  expect_identical(sum(grepl("SD=", tree, fixed = TRUE)), 3L)

  notice <- .rel_notice_text(res)
  expect_match(notice, "SD is undefined for a single case and is left out there", fixed = TRUE)
  expect_no_match(notice, "SD=NA", fixed = TRUE)
  expect_no_match(notice, "independently of the missing-value exclusion setting", fixed = TRUE)
})

test_that("vartree: a category literally named NA is labelled as a category when missing values are excluded", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Resp = factor(c(rep("NA", 6), rep("Yes", 8), rep(NA, 4), rep("No", 5))),
                  G = factor(rep(c("a", "b"), length.out = 23)))
  tree <- .rel_tree_text(.rel_vartree(data = d, vars = c("Resp", "G"), excl = TRUE))
  n_literal <- sum(as.character(d$Resp) == "NA", na.rm = TRUE)
  expect_true(any(grepl(sprintf("NA (category), %d", n_literal), tree, fixed = TRUE)))
  expect_false(any(grepl(sprintf("^NA, %d", n_literal), tree)))
})

# ---- agepyramid ---------------------------------------------------------------

test_that("agepyramid: empty age bands inside the observed range are announced when they are not drawn", {
  set.seed(3)
  d <- data.frame(Age = c(round(runif(60, 40, 69)), 12, 93), Sex = sample(c("F", "M"), 62, TRUE))
  band <- d$Age %/% 5
  n_gap <- diff(range(band)) + 1L - length(unique(band))
  expect_gt(n_gap, 1L)

  res <- .rel_get("agepyramid")(data = d, age = "Age", gender = "Sex", female = "F", male = "M")
  expect_identical(sum(res$pyramidTable$asDF$Pop != "Total"), length(unique(band)))
  expect_match(.rel_notice_text(res), sprintf(
    "%d age bands between '10-14' and '90-94' hold no observations and are left out", n_gap), fixed = TRUE)

  shown <- .rel_get("agepyramid")(data = d, age = "Age", gender = "Sex", female = "F", male = "M",
                                  show_empty_bands = TRUE)
  expect_identical(sum(shown$pyramidTable$asDF$Pop != "Total"), as.integer(diff(range(band)) + 1L))
  expect_no_match(.rel_notice_text(shown), "left out of the Population Data table", fixed = TRUE)

  contiguous <- d[d$Age >= 40 & d$Age <= 69, ]
  expect_identical(length(unique(contiguous$Age %/% 5)), 6L)
  expect_no_match(.rel_notice_text(.rel_get("agepyramid")(data = contiguous, age = "Age", gender = "Sex",
                                                           female = "F", male = "M")),
                  "left out of the Population Data table", fixed = TRUE)

  one_gap <- data.frame(Age = c(41, 42, 46, 47, 56, 57), Sex = rep(c("F", "M"), 3))
  expect_match(.rel_notice_text(.rel_get("agepyramid")(data = one_gap, age = "Age", gender = "Sex",
                                                        female = "F", male = "M")),
               "1 age band between '40-44' and '55-59' holds no observations and is left out", fixed = TRUE)
})

test_that("agepyramid: an age column named .weight is read as age, not overwritten by the weights", {
  d <- data.frame(.weight = c(20, 30, 40, 50, 60, 70), G = c("F", "M", "F", "M", "F", "M"), check.names = FALSE)
  res <- .rel_get("agepyramid")(data = d, age = ".weight", gender = "G", female = "F", male = "M", bin_width = 20)
  tab <- res$pyramidTable$asDF
  tab <- tab[tab$Pop != "Total", ]
  band <- d$.weight %/% 20
  expect_identical(nrow(tab), length(unique(band)))
  expect_identical(as.integer(tab$Female), as.integer(rev(table(band[d$G == "F"]))))
  expect_identical(as.integer(tab$Male), as.integer(rev(table(band[d$G == "M"]))))
})

test_that("agepyramid: a single analyzed observation is described in the singular", {
  res <- .rel_get("agepyramid")(data = data.frame(Age = 33, Sex = "F"), age = "Age", gender = "Sex",
                                female = "F", male = NULL, showSummary = TRUE)
  notice <- .rel_notice_text(res)
  # Deliberate single-gender cohort (only Female chosen): the INFO wording, still singular.
  expect_match(notice, "The only analyzed observation is in the female group", fixed = TRUE)
  expect_no_match(notice, "All 1 analyzed observations", fixed = TRUE)
  expect_match(.rel_plain(res$summary$content), "included a single observation aged 33 years", fixed = TRUE)
})
