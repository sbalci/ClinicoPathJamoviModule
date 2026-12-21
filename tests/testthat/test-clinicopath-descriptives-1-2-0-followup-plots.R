# Follow-up regression tests for agepyramid, alluvial, vartree and venn
# (ClinicoPathDescriptives 1.2.0): the count separator vartree left behind when
# counts are switched off, and sentences that printed "1 observations" or a
# "(s)" plural shortcut. Each block fails on the build before these fixes.
# Oracles are computed here with base R on data built in the block.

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

.rel_agepyramid <- function(data, ...)
  .rel_get("agepyramid")(data = data, age = "Age", gender = "Sex", female = "F", male = "M", ...)

.rel_venn3 <- function(data, ...) {
  unused <- as.vector(rbind(paste0("var", 4:7), paste0("var", 4:7, "true")))
  do.call(.rel_get("venn"), c(
    list(data = data, var1 = "ER", var1true = "Pos", var2 = "PR", var2true = "Pos",
         var3 = "HER2", var3true = "Pos", ...),
    stats::setNames(vector("list", length(unused)), unused)))
}

# ---- every analysis -----------------------------------------------------------

test_that("no sentence of the four analyses uses a '(s)' plural shortcut", {
  for (cls in c("agepyramidClass", "alluvialClass", "vartreeClass", "vennClass")) {
    gen <- .rel_get(cls)
    code <- unlist(lapply(c(gen$private_methods, gen$public_methods), deparse))
    hits <- grep("(?<!function)(?<=[A-Za-z])\\((s|es)\\)", code, perl = TRUE, value = TRUE)
    expect_identical(unname(trimws(hits)), character(0), info = cls)
  }
})

# ---- vartree ------------------------------------------------------------------

test_that("vartree: switching counts off leaves no dangling separator after the node label", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(A = factor(c(rep("a, (low)", 6), rep("b", 3), NA)), x = c(1:9, 20))
  share <- function(level) round(100 * sum(d$A == level, na.rm = TRUE) / sum(!is.na(d$A)))

  tree <- .rel_tree_text(.rel_vartree(data = d, vars = "A", sline = TRUE, showcount = FALSE, pct = TRUE))
  expect_true(sprintf("b (%d%%)", share("b")) %in% tree)
  # A comma that belongs to the category label is kept.
  expect_true(sprintf("a, (low) (%d%%)", share("a, (low)")) %in% tree)
  expect_true("Missing" %in% tree)
  expect_false(any(grepl(",\\s*$", tree)))
  expect_false(any(grepl(",\\s*(&#160;)?\\s*\\(\\d", tree)))

  # No percentage either: the label is followed by the summary lines only.
  plain <- .rel_tree_text(.rel_vartree(data = d, vars = "A", sline = TRUE, showcount = FALSE, pct = FALSE,
                                       summaryvar = "x", summarylocation = "allnodes"))
  expect_true(all(c("a, (low)", "b", "Missing") %in% plain))
  expect_false(any(grepl(",\\s*$", plain)))

  # With counts on the separator stays where it belongs.
  counted <- .rel_tree_text(.rel_vartree(data = d, vars = "A", sline = TRUE, showcount = TRUE, pct = TRUE))
  expect_true(sprintf("b, %d (%d%%)", sum(d$A == "b", na.rm = TRUE), share("b")) %in% counted)
})

test_that("vartree and tableone: a missing value is called Missing in the tree, the pattern layer, the tables and the notice", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  # "NA" also reads as "not applicable" in a pathology table. vtree's own word for a missing
  # node is NA, and its pattern layer prints strings such as "x NA".
  d <- data.frame(A = factor(c(rep("x", 8), rep("y", 6), NA, NA, NA, "x")),
                  B = factor(c(rep(c("p", "q"), 7), "p", "q", NA, NA)))

  res <- .rel_vartree(data = d, vars = c("A", "B"), pattern = TRUE, ptable = TRUE)
  tree <- .rel_tree_text(res)
  expect_true(length(tree) > 0L)
  expect_false(any(grepl("\\bNA\\b", tree)))
  expect_true(any(grepl("^Missing Missing, 1\\b", tree)))
  expect_true(any(grepl("^x Missing, 1\\b", tree)))
  tab <- res$text2$asDF                      # n, pct, A, B
  expect_equal(sum(tab$n[tab[[3]] == "Missing"]), sum(is.na(d$A)))
  expect_equal(sum(tab$n[tab[[4]] == "Missing"]), sum(is.na(d$B)))
  expect_false(any(c(tab[[3]], tab[[4]]) == "NA"))

  hidden <- .rel_notice_text(.rel_vartree(data = d, vars = c("A", "B"), useprunesmaller = TRUE, prunesmaller = 2))
  expect_match(hidden, "Missing > p (n=1)", fixed = TRUE)
  expect_false(grepl("NA >|> NA", hidden))

  freq <- .rel_get("tableone")(data = d, vars = "B", sty = "t4")$frequencyTable$asDF
  expect_identical(as.character(freq$level), c("p", "q", "Missing", "Total"))
  expect_equal(freq$n[freq$level == "Missing"], sum(is.na(d$B)))

  # A recorded category called "Missing" never shares its label with the missing values.
  d$A <- factor(ifelse(d$A == "y", "Missing", as.character(d$A)))
  tree2 <- .rel_tree_text(.rel_vartree(data = d, vars = "A"))
  expect_true(any(grepl("^Missing, 6\\b", tree2)))
  expect_true(any(grepl("^NA, 3\\b", tree2)))
  freq2 <- .rel_get("tableone")(data = d, vars = "A", sty = "t4")$frequencyTable$asDF
  expect_equal(freq2$n[freq2$level == "Missing"], 6)
  expect_equal(freq2$n[freq2$level == "Missing (NA)"], 3)
})

test_that("vartree: exclusion, pruning and rounding notices agree with their counts", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(A = factor(c(rep("a", 12), rep("b", 7), "c", NA)),
                  B = factor(c(rep(c("x", "y"), 10), "x")))

  one <- .rel_notice_text(.rel_vartree(data = d, vars = c("A", "B"), excl = TRUE))
  n_lost <- sum(!stats::complete.cases(d))
  expect_identical(n_lost, 1L)
  expect_match(one, sprintf("1 case (%s%%) excluded due to missing values", round(100 * n_lost / nrow(d), 1)),
               fixed = TRUE)
  expect_no_match(one, "1 cases", fixed = TRUE)

  d2 <- d
  d2$B[1] <- NA
  expect_match(.rel_notice_text(.rel_vartree(data = d2, vars = c("A", "B"), excl = TRUE)),
               sprintf("%d cases (", sum(!stats::complete.cases(d2))), fixed = TRUE)

  # 'Prune counts <' 2 hides the single-case nodes: level c of A and its child.
  pruned <- .rel_notice_text(.rel_vartree(data = d, vars = "A", pct = TRUE, pctdigits = 1L,
                                          useprunesmaller = TRUE, prunesmaller = 2L))
  small <- table(d$A)[table(d$A) < 2]
  expect_match(pruned, sprintf("Branches not shown: %d; cases they hold: %d.", length(small), sum(small)), fixed = TRUE)
  expect_match(pruned, sprintf("Branches hidden by the minimum-size setting: %d.", length(small)), fixed = TRUE)
  expect_match(pruned, sprintf("Number of variables: 1; combinations of them that occur in the data: %d.",
                               length(unique(d$A))), fixed = TRUE)
  expect_match(pruned, "Decimal places used for percentages: 1.", fixed = TRUE)
  # The list of hidden branches ends its sentence before the next one starts.
  expect_match(pruned, sprintf("Hidden: %s (n=%d). ", names(small), small), fixed = TRUE)
})

# ---- agepyramid ---------------------------------------------------------------

test_that("agepyramid: the small-sample notice and the summary are whole sentences for one band and for several", {
  one_band <- .rel_agepyramid(data.frame(Age = c(30, 31, 32), Sex = c("F", "M", "F")), showSummary = TRUE)
  expect_match(.rel_notice_text(one_band), "The pyramid is built on 3 observations that all fall in one age band.",
               fixed = TRUE)
  expect_match(.rel_plain(one_band$summary$content), "Only one age band is displayed, 30-34 (3, 100% of the cohort).",
               fixed = TRUE)

  d <- data.frame(Age = c(30, 31, 45, 46, 51), Sex = c("F", "M", "F", "M", "F"))
  several <- .rel_agepyramid(d, showSummary = TRUE)
  n_bands <- length(unique(d$Age %/% 5))
  expect_match(.rel_notice_text(several), sprintf(
    "The pyramid is built on %d observations spread over %d age bands.", nrow(d), n_bands), fixed = TRUE)
  expect_match(.rel_plain(several$summary$content), sprintf("Across %d displayed age bands, the largest group",
                                                            n_bands), fixed = TRUE)

  single <- .rel_notice_text(.rel_get("agepyramid")(data = data.frame(Age = 33, Sex = "F"), age = "Age",
                                                    gender = "Sex", female = "F", male = NULL))
  expect_match(single, "The pyramid is built on a single observation.", fixed = TRUE)
  expect_no_match(single, "1 observations", fixed = TRUE)
})

test_that("agepyramid: exclusion notices say '1 observation' for one row and 'observations' for several", {
  base <- data.frame(Age = rep(c(30, 31, 45, 46, 51, 52, 60, 61, 70, 71), 4),
                     Sex = rep(c("F", "M"), 20), stringsAsFactors = FALSE)
  one <- base
  one$Age[1] <- -3
  one$Sex[2] <- "X"
  txt <- .rel_notice_text(.rel_agepyramid(one))
  expect_identical(sum(one$Age < 0), 1L)
  expect_match(txt, "1 observation had an age that is negative, infinite or not a number and was left out",
               fixed = TRUE)
  expect_match(txt, "The Data Summary lists it under 'Excluded: unusable ages (non-numeric, negative or infinite)'.", fixed = TRUE)
  expect_match(txt, "1 observation had a value in 'Sex' matching neither the selected female nor male level and was excluded",
               fixed = TRUE)

  two <- base
  two$Age[c(1, 3)] <- -3
  two$Sex[c(2, 4)] <- "X"
  txt2 <- .rel_notice_text(.rel_agepyramid(two))
  expect_match(txt2, sprintf("%d observations had an age that is negative, infinite or not a number and were left out",
                             sum(two$Age < 0)), fixed = TRUE)
  expect_match(txt2, sprintf("%d observations had a value in 'Sex' matching neither", sum(two$Sex == "X")),
               fixed = TRUE)

  old <- base
  old$Age[nrow(old)] <- 200
  expect_match(.rel_notice_text(.rel_agepyramid(old)), sprintf(
    "Number of observations with an age above 120 years: %d (highest age %d).", sum(old$Age > 120), max(old$Age)),
    fixed = TRUE)

  breaks <- .rel_notice_text(.rel_agepyramid(base, custom_breaks = "0,18,abc,65"))
  expect_match(breaks, "1 of the 4 entries in 'Custom age breaks' is not a valid non-negative finite number and was left out: abc.",
               fixed = TRUE)
})

test_that("agepyramid: percentage cells hold the unrounded share of the chosen base", {
  set.seed(7)
  d <- data.frame(Age = c(round(runif(897, 20, 79)), 91, 92, 93), Sex = c(sample(c("F", "M"), 897, TRUE), "F", "M", "M"))
  band <- factor(d$Age %/% 5)
  f_n <- as.vector(rev(table(band[d$Sex == "F"])))
  m_n <- as.vector(rev(table(band[d$Sex == "M"])))
  # A share that one decimal of a percentage cannot carry.
  expect_false(isTRUE(all.equal(f_n[1] / sum(f_n), round(f_n[1] / sum(f_n), 3))))

  within <- .rel_agepyramid(d, showSummary = TRUE)
  tab <- within$pyramidTable$asDF
  rows <- tab[tab$Pop != "Total", ]
  expect_equal(rows$Female, f_n)
  expect_equal(rows$Female_Pct, f_n / sum(f_n), tolerance = 1e-12)
  expect_equal(rows$Male_Pct, m_n / sum(m_n), tolerance = 1e-12)
  expect_equal(c(sum(rows$Female_Pct), sum(rows$Male_Pct)), c(1, 1), tolerance = 1e-12)
  expect_equal(unlist(tab[tab$Pop == "Total", c("Female_Pct", "Male_Pct")], use.names = FALSE), c(1, 1),
               tolerance = 1e-12)
  # The sentences keep their own percentages.
  expect_match(.rel_plain(within$summary$content), sprintf("Females accounted for %d (%.1f%%)", sum(f_n),
                                                           100 * sum(f_n) / nrow(d)), fixed = TRUE)

  total <- .rel_agepyramid(d, pct_base = "total")$pyramidTable$asDF
  rows <- total[total$Pop != "Total", ]
  expect_equal(rows$Female_Pct, f_n / nrow(d), tolerance = 1e-12)
  expect_equal(rows$Male_Pct, m_n / nrow(d), tolerance = 1e-12)
  expect_equal(sum(rows$Female_Pct) + sum(rows$Male_Pct), 1, tolerance = 1e-12)
  expect_equal(unlist(total[total$Pop == "Total", c("Female_Pct", "Male_Pct")], use.names = FALSE),
               c(sum(f_n), sum(m_n)) / nrow(d), tolerance = 1e-12)
})

# ---- alluvial -----------------------------------------------------------------

test_that("alluvial: the 'Ignored by' sentence names only options moved away from their default", {
  d <- data.frame(a = factor(rep(c("x", "y"), 30)), b = factor(rep(c("p", "p", "q"), 20)))
  al <- function(...) .rel_notice_text(.rel_get("alluvial")(data = d, vars = c("a", "b"), ...))

  expect_no_match(al(), "Ignored by", fixed = TRUE)
  expect_no_match(al(engine = "ggalluvial"), "Ignored by", fixed = TRUE)
  expect_match(al(labelNodes = TRUE, curveType = "linear"),
               "Ignored by the Easy Alluvial engine: Node labels, Curve type.", fixed = TRUE)
  expect_match(al(engine = "ggalluvial", fill = "last_variable"), "Ignored by the GG Alluvial engine: Fill by.",
               fixed = TRUE)
})

test_that("alluvial: weight and tie sentences agree with their counts", {
  d <- data.frame(a = factor(rep(c("x", "y"), 30)), b = factor(rep(c("p", "p", "q"), 20)),
                  w = rep(c(1, 2, 3), 20))
  d$w[1:4] <- NA
  d$w[10] <- 0
  d$a[c(1, 2, 20)] <- NA
  al <- function(data, ...) .rel_notice_text(.rel_get("alluvial")(data = data, vars = c("a", "b"), ...))

  txt <- al(d, weight = "w", engine = "ggalluvial")
  expect_match(txt, sprintf("Rows removed for having no value for the weight variable 'w': %d (also missing a plotted variable: %d).",
                            sum(is.na(d$w)), sum(is.na(d$w) & is.na(d$a))), fixed = TRUE)
  expect_match(txt, sprintf("Rows excluded for a weight of 0 in 'w': %d.", sum(d$w == 0, na.rm = TRUE)), fixed = TRUE)
  expect_match(txt, sprintf("%d of %d input rows (%s%%) have missing weights and are excluded.", sum(is.na(d$w)),
                            nrow(d), round(100 * sum(is.na(d$w)) / nrow(d), 1)), fixed = TRUE)

  d1 <- d
  d1$w[2:4] <- 1
  expect_match(al(d1, weight = "w", engine = "ggalluvial"), sprintf(
    "1 of %d input rows (%s%%) has a missing weight and is excluded.", nrow(d1), round(100 / nrow(d1), 1)),
    fixed = TRUE)

  tie2 <- data.frame(a = factor(c("A", "A", "B", "B")), b = factor(c("X", "X", "Y", "Y")))
  expect_match(al(tie2), "tied with 1 other path).", fixed = TRUE)
  tie3 <- data.frame(a = factor(rep(c("A", "B", "C"), each = 2)), b = factor(rep(c("X", "Y", "Z"), each = 2)))
  expect_match(al(tie3), "tied with 2 other paths).", fixed = TRUE)
})

# ---- venn ---------------------------------------------------------------------

test_that("venn: advisories and the pairwise caveat agree with the number of variables they name", {
  n <- 100
  alt <- function(k) factor(c(rep("Pos", k), rep("Neg", n - k)), levels = c("Neg", "Pos"))
  d <- data.frame(ER = rev(alt(60)), PR = alt(50), HER2 = alt(2))
  n_sparse <- sum(vapply(d, function(x) sum(x == "Pos") < 5, logical(1)))
  expect_identical(n_sparse, 1L)

  res <- .rel_venn3(d, clinicalSummary = TRUE, reportSentences = TRUE)
  expect_match(.rel_notice_text(res), "1 of 3 selected variables has fewer than 5 positive cases (HER2).", fixed = TRUE)
  expect_match(.rel_notice_text(res), "1 of 3 selected variables is positive in fewer than 5% of the 100 analyzed cases (HER2).",
               fixed = TRUE)
  expect_match(.rel_plain(res$clinicalSummary$content),
               "the other selected variable (HER2) does not enter it", fixed = TRUE)
  expect_match(.rel_plain(res$reportSentences$content),
               "the remaining variable (HER2) and the higher-order intersections", fixed = TRUE)

  d$PR <- alt(3)
  expect_match(.rel_notice_text(.rel_venn3(d)), "2 of 3 selected variables have fewer than 5 positive cases (PR, HER2).",
               fixed = TRUE)
})

test_that("venn: the UpSetR plot keeps every label at 8 pt or more, with and without annotations", {
  # jamovi draws at 72 ppi on a standard-resolution display, and its image device on
  # macOS draws no plain text below 8 px. UpSetR's base sizes are 8.3 pt (axis titles),
  # 7 pt (tick labels, set names) and 2.2 mm (bar counts); the scales in use lost the
  # set-size tick labels and the bar counts with annotations on, and every label
  # including the set names with annotations off. Oracle: base size * text.scale.
  skip_if_not_installed("UpSetR")
  n <- 100
  alt <- function(k) factor(c(rep("Pos", k), rep("Neg", n - k)), levels = c("Neg", "Pos"))
  d <- data.frame(ER = rev(alt(60)), PR = alt(50), HER2 = alt(30))
  base_pt <- c(8.3, 7, 8.3, 7, 7, 2.2 * 72.27 / 25.4)
  seen <- new.env()
  ns <- asNamespace("UpSetR")
  suppressMessages(trace("upset", where = ns, print = FALSE,
                         tracer = bquote(assign("scale", text.scale, envir = .(seen)))))
  on.exit(suppressMessages(untrace("upset", where = ns)), add = TRUE)
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 950, height = 600, res = 72)
  on.exit({ grDevices::dev.off(); unlink(f) }, add = TRUE)
  for (annotated in c(TRUE, FALSE)) {
    seen$scale <- NULL
    r <- .rel_venn3(d, show_upsetR = TRUE, showAnnotations = annotated)
    expect_true(isTRUE(r$plotUpsetR$.render()))
    expect_length(seen$scale, 6L)
    shown <- if (annotated) 1:6 else 1:5   # no bar counts without annotations
    expect_true(all((base_pt * seen$scale)[shown] >= 8), info = paste("annotations:", annotated))
  }
})

test_that("venn: the advanced diagram widens its x axis for a long set name", {
  # A set name is centred on an anchor near the outline of its set. With the default
  # 5 % expansion a 20-character name beside the right edge was cut ("PreinvasiveCom").
  skip_if_not_installed("ggVennDiagram")
  n <- 100
  alt <- function(k) factor(c(rep("Pos", k), rep("Neg", n - k)), levels = c("Neg", "Pos"))
  d <- data.frame(ER = rev(alt(60)), PR = alt(50), HER2 = alt(30))
  unused <- as.vector(rbind(paste0("var", 4:7), paste0("var", 4:7, "true")))
  margin <- function(third) {
    r <- do.call(.rel_get("venn"), c(
      list(data = stats::setNames(d, c("ER", "PR", third)), var1 = "ER", var1true = "Pos",
           var2 = "PR", var2true = "Pos", var3 = third, var3true = "Pos", show_ggVennDiagram = TRUE),
      stats::setNames(vector("list", length(unused)), unused)))
    f <- tempfile(fileext = ".png")
    grDevices::png(f, width = 800, height = 550, res = 72)
    on.exit({ grDevices::dev.off(); unlink(f) }, add = TRUE)
    expect_true(isTRUE(r$plotGgVennDiagram$.render()))
    b <- ggplot2::ggplot_build(ggplot2::last_plot())
    drawn <- range(unlist(lapply(b$data, function(l) l$x)), na.rm = TRUE)
    (drawn[1] - b$layout$panel_params[[1]]$x.range[1]) / diff(drawn)
  }
  short <- margin("HER2")
  long <- margin("PreinvasiveComponent")
  expect_gte(long, 0.2)
  expect_gt(long, short)
})

# ---- text drawn on plots ------------------------------------------------------

# Sizes, in points, of every text layer of a ggplot or of a patchwork of ggplots.
.rel_text_pt <- function(p) {
  own <- unlist(lapply(p$layers, function(l)
    if (inherits(l$geom, c("GeomText", "GeomLabel"))) l$aes_params$size))
  c(own, unlist(lapply(p$patches$plots, .rel_text_pt))) * 72.27 / 25.4
}

.rel_render <- function(image, width, height) {
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = width, height = height, res = 72)
  on.exit({ grDevices::dev.off(); unlink(f) }, add = TRUE)
  image$.render()
}

test_that("alluvial and venn: text layers of the plots are 8 pt or more", {
  # jamovi's image device draws no plain text under 8 px at 72 ppi. The counts on
  # ggalluvial strata were 2.5 mm (7.1 pt) and the bar labels of a dense annotated
  # UpSet plot 2.8 mm or 2.2 mm (8.0 and 6.3 pt), so both options showed nothing.
  skip_if_not_installed("ggalluvial")
  skip_if_not_installed("ComplexUpset")
  d <- data.frame(a = factor(rep(c("A", "B"), 30)), b = factor(rep(c("X", "Y", "Z"), 20)))
  r <- .rel_get("alluvial")(data = d, vars = c("a", "b"), engine = "ggalluvial",
                            labelNodes = TRUE, showCounts = TRUE)
  expect_true(isTRUE(.rel_render(r$plot, 600, 450)))
  pt <- .rel_text_pt(ggplot2::last_plot())
  expect_length(pt, 2L)                       # category names and counts
  expect_true(all(pt >= 8), info = paste(round(pt, 2), collapse = ", "))

  set.seed(1)
  d6 <- stats::setNames(as.data.frame(lapply(1:6, function(i)
    factor(sample(c("Neg", "Pos"), 600, replace = TRUE), levels = c("Neg", "Pos")))), paste0("m", 1:6))
  args <- c(list(data = d6, show_complexUpset = TRUE, showAnnotations = TRUE),
            stats::setNames(as.list(paste0("m", 1:6)), paste0("var", 1:6)),
            stats::setNames(as.list(rep("Pos", 6)), paste0("var", 1:6, "true")),
            list(var7 = NULL, var7true = NULL))
  r <- do.call(.rel_get("venn"), args)
  expect_gt(nrow(unique(d6)), 32L)            # the dense-label branch
  # The plot is a patchwork, so read the label size where it is handed to ComplexUpset.
  seen <- new.env()
  ns <- asNamespace("ComplexUpset")
  suppressMessages(trace("intersection_size", where = ns, print = FALSE,
                         tracer = bquote(assign("text", text, envir = .(seen)))))
  on.exit(suppressMessages(untrace("intersection_size", where = ns)), add = TRUE)
  expect_true(isTRUE(.rel_render(r$plotComplexUpset, 1250, 800)))
  expect_false(is.null(seen$text$size))
  expect_identical(seen$text$angle, 90)       # the rotated labels of the dense branch
  expect_gte(seen$text$size * 72.27 / 25.4, 8)
})
