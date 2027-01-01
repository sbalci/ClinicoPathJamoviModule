# Independent validation regression tests for ClinicoPath::vartree
# Generated from exhaustive validation (2026-12-12):
#   Report: development-ideas/vartree-validation-2026-12-12.md
#   Script: development-scripts/validate_vartree.R
# Live tests lock in verified behavior; skip-guarded tests carry the exact
# correct expectation for confirmed open defects (remove skip() when fixed).

library(testthat)

.vt_call <- function(data, ...) {
  defaults <- list(
    data = data,
    vars = NULL,
    percvar = NULL,
    percvarLevel = NULL,
    summaryvar = NULL,
    summarylocation = "leafonly",
    style = "default",
    palette = "default",
    prunebelow = NULL,
    pruneLevel1 = NULL,
    pruneLevel2 = NULL,
    follow = NULL,
    followLevel1 = NULL,
    followLevel2 = NULL,
    excl = FALSE,
    vp = TRUE,
    horizontal = FALSE,
    sline = TRUE,
    varnames = FALSE,
    nodelabel = TRUE,
    pct = FALSE,
    showcount = TRUE,
    legend = FALSE,
    pattern = FALSE,
    sequence = FALSE,
    ptable = FALSE,
    mytitle = "",
    useprunesmaller = FALSE,
    prunesmaller = 5,
    showInterpretation = TRUE,
    maxwidth = 600
  )
  do.call(ClinicoPath::vartree, utils::modifyList(defaults, list(...), keep.null = TRUE))
}

.vt_unescape <- function(x) {
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#45;", "-", x, fixed = TRUE)
  x <- gsub("&rsquo;", "'", x, fixed = TRUE)
  x
}

.vt_nodes <- function(res) {
  s <- as.character(res$text1$content)
  if (!length(s) || !nzchar(s)) return(list())
  m <- gregexpr('(?s)<g id="node[0-9]+" class="node">.*?</g>', s, perl = TRUE)
  blocks <- regmatches(s, m)[[1]]
  lapply(blocks, function(b) {
    sm <- regmatches(b, gregexpr('<(?:path|polygon|ellipse)[^>]*fill="([^"]+)"', b, perl = TRUE))[[1]]
    fills <- unique(sub('^.*fill="([^"]+)".*$', "\\1", sm))
    tx <- regmatches(b, gregexpr('<text[^>]*>([^<]*)</text>', b, perl = TRUE))[[1]]
    lines <- if (length(tx)) .vt_unescape(gsub('<[^>]*>', '', tx)) else character(0)
    list(fills = fills, lines = lines,
         text = paste(lines, collapse = " | "),
         text_flat = gsub("\\s+", " ", paste(lines, collapse = " ")))
  })
}

.vt_node_texts <- function(res) vapply(.vt_nodes(res), `[[`, character(1), "text")

.vt_svg_dims <- function(res) {
  s <- as.character(res$text1$content)
  m <- regmatches(s, regexec('width="([0-9.]+)pt" height="([0-9.]+)pt"', s, perl = TRUE))[[1]]
  if (length(m) >= 3L) as.numeric(m[2:3]) else c(NA_real_, NA_real_)
}

.vt_tiny_fixture <- function() {
  data.frame(
    Stage = factor(
      c(rep("Stage I", 5), rep("Stage II", 5), "Stage III", NA),
      levels = c("Stage III", "Stage I", "Stage II", "Stage IV")
    ),
    Grade = factor(
      c("High", "High", "High", "Low", NA,
        "High", "High", "Low", "Low", "Low",
        "High", "Low"),
      levels = c("High", "Low")
    ),
    Response = factor(
      c("Complete Response", "Complete Response", NA, "No Response", "Complete Response",
        "Complete Response", "Partial Response", NA, "No Response", "No Response",
        "Partial Response", "Complete Response"),
      levels = c("Complete Response", "Partial Response", "No Response")
    ),
    Marker = c(10, 20, 30, 40, NA, 50, 70, 12, 18, NA, 100, 25),
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# LIVE TESTS (VERIFIED CLAIMS)
# ==============================================================================

test_that("C01: node counts, unused level omission, and non-alphabetical level order match hand count", {
  # Oracle: exact hand tabulation on 12-row fixture with tie, NA, and unused level "Stage IV".
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- .vt_tiny_fixture()
  res <- .vt_call(d, vars = c("Stage", "Grade"), pct = TRUE, vp = TRUE)
  tx <- .vt_node_texts(res)

  expect_equal(length(tx), 12L)
  expect_true(any(tx == "12"))
  expect_false(any(grepl("Stage IV", tx, fixed = TRUE)))
  expect_identical(
    tx[grepl("^Stage ", tx)],
    c("Stage III, 1 (9%)", "Stage I, 5 (45%)", "Stage II, 5 (45%)")
  )
})

test_that("C02: valid percentages (vp=TRUE) exclude NA from parent denominator and omit NA pct", {
  # Oracle: hand arithmetic (5/11=45%, 1/11=9%; Stage I: 3/4=75%, 1/4=25%; Stage II: 2/5=40%, 3/5=60%).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- .vt_tiny_fixture()
  tx <- .vt_node_texts(.vt_call(d, vars = c("Stage", "Grade"), pct = TRUE, vp = TRUE))

  expect_true(any(tx == "Stage I, 5 (45%)"))
  expect_true(any(tx == "Stage II, 5 (45%)"))
  expect_true(any(tx == "Stage III, 1 (9%)"))
  expect_true(any(tx == "Missing, 1"))
  expect_true(any(tx == "High, 3 (75%)"))
  expect_true(any(tx == "Low, 1 (25%)"))
  expect_true(any(tx == "High, 2 (40%)"))
  expect_true(any(tx == "Low, 3 (60%)"))
})

test_that("C03: raw percentages (vp=FALSE) include NA in parent denominator and show NA pct", {
  # Oracle: hand arithmetic (5/12=42%, 1/12=8%; Stage I: 3/5=60%, 1/5=20%, NA=20%).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- .vt_tiny_fixture()
  tx <- .vt_node_texts(.vt_call(d, vars = c("Stage", "Grade"), pct = TRUE, vp = FALSE))

  expect_true(any(tx == "Stage I, 5 (42%)"))
  expect_true(any(tx == "Stage II, 5 (42%)"))
  expect_true(any(tx == "Stage III, 1 (8%)"))
  expect_true(any(tx == "Missing, 1 (8%)"))
  expect_true(any(tx == "High, 3 (60%)"))
  expect_true(any(tx == "Low, 1 (20%)"))
  expect_true(any(tx == "Missing, 1 (20%)"))
})

test_that("C04: reference-level percentages (percvar) and mv counts match hand arithmetic", {
  # Oracle: hand counts over non-missing Response within each node (root 5/10=50% mv=2; Stage I 3/4=75% mv=1).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- .vt_tiny_fixture()
  res <- .vt_call(d, vars = c("Stage", "Grade"),
                  percvar = "Response", percvarLevel = "Complete Response", pct = TRUE,
                  summaryvar = "Marker", summarylocation = "allnodes")
  nds <- .vt_nodes(res)
  flats <- vapply(nds, `[[`, character(1), "text_flat")

  expect_true(grepl("Response=Complete Response: 5 (50%) mv=2", flats[1], fixed = TRUE))
  expect_true(any(grepl("Stage I, 5 (45%)", flats, fixed = TRUE) &
                    grepl("Response=Complete Response: 3 (75%) mv=1", flats, fixed = TRUE)))
  expect_true(any(grepl("Stage II, 5 (45%)", flats, fixed = TRUE) &
                    grepl("Response=Complete Response: 1 (25%) mv=1", flats, fixed = TRUE)))
  expect_true(any(grepl("High, 3 (75%)", flats, fixed = TRUE) &
                    grepl("Response=Complete Response: 2 (100%) mv=1", flats, fixed = TRUE)))
})

test_that("C05: subgroup mean, sample SD (n-1), no SD below two values, and mv match base R stats", {
  # Oracle: base R mean() and sd() with na.rm=TRUE on d_tiny$Marker (root 37.5 / 28.7; I>High 20.0 / 10.0; I>Low 40.0 / not estimable, left out).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- .vt_tiny_fixture()
  res <- .vt_call(d, vars = c("Stage", "Grade"), summaryvar = "Marker", summarylocation = "allnodes")
  flats <- vapply(.vt_nodes(res), `[[`, character(1), "text_flat")

  expect_true(grepl("mean=37.5 mv=2", flats[1], fixed = TRUE) && grepl("SD=28.7 mv=2", flats[1], fixed = TRUE))
  expect_true(any(grepl("Stage I, 5", flats, fixed = TRUE) & grepl("mean=25.0 mv=1", flats, fixed = TRUE) &
                    grepl("SD=12.9 mv=1", flats, fixed = TRUE)))
  expect_true(any(grepl("Stage II, 5", flats, fixed = TRUE) & grepl("mean=37.5 mv=1", flats, fixed = TRUE) &
                    grepl("SD=27.3 mv=1", flats, fixed = TRUE)))
  expect_true(any(grepl("High, 3", flats, fixed = TRUE) & grepl("mean=20.0", flats, fixed = TRUE) &
                    grepl("SD=10.0", flats, fixed = TRUE)))
  expect_true(any(grepl("Low, 1", flats, fixed = TRUE) & grepl("mean=40.0", flats, fixed = TRUE) &
                    !grepl("SD=", flats, fixed = TRUE)))
  expect_true(any(grepl("mean=NA mv=1", flats, fixed = TRUE) & !grepl("SD=", flats, fixed = TRUE)))
  expect_false(any(grepl("SD=NA", flats, fixed = TRUE)))
})

test_that("C06: hierarchical summarylocation switches cleanly between leafonly (7) and allnodes (12)", {
  # Oracle: direct node count on unpruned 2-variable hierarchical tree (1 root + 4 internal + 7 leaves).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- .vt_tiny_fixture()
  n_leaf <- sum(grepl("mean=", .vt_node_texts(.vt_call(d, vars = c("Stage", "Grade"),
                                                       summaryvar = "Marker", summarylocation = "leafonly")), fixed = TRUE))
  n_all  <- sum(grepl("mean=", .vt_node_texts(.vt_call(d, vars = c("Stage", "Grade"),
                                                       summaryvar = "Marker", summarylocation = "allnodes")), fixed = TRUE))
  expect_equal(n_leaf, 7L)
  expect_equal(n_all, 12L)
})

test_that("C07: unpruned Pattern Table matches base R tabulation on canonical datasets::Titanic", {
  # Oracle: base R table() on datasets::Titanic expanded to N=2201 individual rows.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  tit_df <- as.data.frame(datasets::Titanic, stringsAsFactors = FALSE)
  d_tit <- tit_df[rep(seq_len(nrow(tit_df)), tit_df$Freq), c("Class", "Sex", "Survived")]
  rownames(d_tit) <- NULL
  for (cn in names(d_tit)) d_tit[[cn]] <- factor(d_tit[[cn]])

  res <- .vt_call(d_tit, vars = c("Class", "Sex", "Survived"), pattern = TRUE, ptable = TRUE, pct = TRUE)
  pt <- res$text2$asDF

  tab <- as.data.frame(table(d_tit$Class, d_tit$Sex, d_tit$Survived), stringsAsFactors = FALSE)
  tab <- tab[tab$Freq > 0, ]
  m <- match(paste(pt$Class, pt$Sex, pt$Survived, sep = "|"),
             paste(tab$Var1, tab$Var2, tab$Var3, sep = "|"))

  expect_equal(sum(pt$n), 2201L)
  expect_equal(as.integer(pt$n), as.integer(tab$Freq[m]))
  expect_equal(as.numeric(pt$pct), tab$Freq[m] / 2201, tolerance = 1e-8)
})

test_that("C08: excl=TRUE removes incomplete cases across active vars and reports exact case loss", {
  # Oracle: base R complete.cases() on d_tiny[, c("Stage", "Grade")]: 10 complete, 2 excluded (16.7%).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- .vt_tiny_fixture()
  res <- .vt_call(d, vars = c("Stage", "Grade"), excl = TRUE, pct = TRUE)

  expect_true(any(.vt_node_texts(res) == "10"))
  expect_match(as.character(.native_notice_text(res)), "2 cases \\(16\\.7%\\) excluded")
  expect_match(as.character(.native_notice_text(res)), "Original N=12, Final N=10", fixed = TRUE)
  expect_match(as.character(res$reportSentence$content), "N=10 observations, in which 5 distinct subgroup combinations occurred\\.")
})

test_that("C10: prunebelow and follow truncate only target branches; outside var warns without changing N", {
  # Oracle: exact hand node count on 3-stage x 2-grade fixture (10 full, 8 pruned Stage=I, 6 followed Stage=III).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- data.frame(
    Stage = factor(c(rep("I", 30), rep("II", 20), rep("III", 10)), levels = c("I", "II", "III")),
    Grade = factor(c(rep("Low", 28), rep("High", 2), rep("Low", 18), rep("High", 2), rep("Low", 8), rep("High", 2)),
                   levels = c("Low", "High")),
    Outside = factor(c(rep("X", 40), rep(NA, 20)))
  )
  expect_equal(length(.vt_nodes(.vt_call(d, vars = c("Stage", "Grade"), prunebelow = "Stage", pruneLevel1 = "I"))), 8L)
  expect_equal(length(.vt_nodes(.vt_call(d, vars = c("Stage", "Grade"), follow = "Stage", followLevel1 = "III"))), 6L)

  res_out <- .vt_call(d, vars = c("Stage", "Grade"), prunebelow = "Outside", pruneLevel1 = "X", excl = TRUE)
  expect_match(as.character(.native_notice_text(res_out)), "Prune / Follow Variable Not in the Tree", fixed = TRUE)
  expect_match(as.character(res_out$reportSentence$content), "N=60", fixed = TRUE)
})

test_that("C15: guard boundaries fire at exact threshold - 1 / threshold / threshold + 1", {
  # Oracle: documented thresholds N<50, >12 levels, >500 combinations, min_pct<5, min_mean<3.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  for (nn in c(49L, 50L, 51L)) {
    d <- data.frame(G = factor(rep(c("A", "B"), length.out = nn)))
    expect_identical(grepl("Small Sample Size", as.character(.native_notice_text(.vt_call(d, vars = "G"))), fixed = TRUE),
                     nn < 50L)
  }
  for (nlv in c(12L, 13L)) {
    d <- data.frame(G = factor(rep(paste0("L", seq_len(nlv)), each = 5)))
    expect_identical(grepl("Variable With Many Levels", as.character(.native_notice_text(.vt_call(d, vars = "G"))), fixed = TRUE),
                     nlv > 12L)
  }
  for (mn in c(4L, 5L, 6L)) {
    d <- data.frame(G = factor(c(rep("Big", 60), rep("Small", mn))))
    expect_identical(grepl("Percentages Shown for Very Small Subgroups",
                           as.character(.native_notice_text(.vt_call(d, vars = "G", pct = TRUE, vp = TRUE))), fixed = TRUE),
                     mn < 5L)
  }
  set.seed(20260101)
  for (mn in c(2L, 3L, 4L)) {
    d <- data.frame(G = factor(c(rep("Big", 60), rep("Small", mn))), X = stats::rnorm(60 + mn, 50, 10))
    expect_identical(grepl("Mean Shown for Very Small Subgroups",
                           as.character(.native_notice_text(.vt_call(d, vars = "G", summaryvar = "X"))), fixed = TRUE),
                     mn < 3L)
  }
})

test_that("C17: visual style clean/minimal, maxwidth aspect ratio, and display options behave correctly", {
  # Oracle: SVG attributes extracted directly from rendered DiagrammeRsvg output.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- data.frame(
    Stage = factor(c(rep("Stage I", 30), rep("Stage II", 20), rep("Stage III", 10))),
    Grade = factor(rep(c("Low", "High"), 30))
  )
  res_clean <- .vt_call(d, vars = c("Stage", "Grade"), style = "clean")
  fills_clean <- unique(unlist(lapply(.vt_nodes(res_clean), `[[`, "fills")))
  expect_true(all(tolower(fills_clean) == "#ffffff"))

  res_nat <- .vt_call(d, vars = c("Stage", "Grade"), maxwidth = 2000)
  res_cap <- .vt_call(d, vars = c("Stage", "Grade"), maxwidth = 200)
  d_nat <- .vt_svg_dims(res_nat)
  d_cap <- .vt_svg_dims(res_cap)
  expect_equal(d_cap[1], 200, tolerance = 1e-8)
  expect_equal(d_cap[2], max(1L, as.integer(round(d_nat[2] * 200 / d_nat[1]))), tolerance = 1e-8)

  res_tit <- .vt_call(d, vars = "Stage", mytitle = "Cohort <A & B>")
  expect_true(grepl("Cohort <A & B>", .vt_nodes(res_tit)[[1]]$text, fixed = TRUE))
})

test_that("C18 & C22: result visibility, bundled histopathology defaults, and asSource() R syntax export", {
  # Oracle: .r.yaml visibility contract and re-evaluation of Analysis$asSource().
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  d <- data.frame(
    Stage = factor(c(rep("Stage I", 30), rep("Stage II", 20), rep("Stage III", 10))),
    Grade = factor(rep(c("Low", "High"), 30))
  )
  res_off <- .vt_call(d, vars = "Stage", pattern = FALSE, ptable = FALSE, showInterpretation = FALSE)
  res_on  <- .vt_call(d, vars = "Stage", pattern = TRUE,  ptable = TRUE,  showInterpretation = TRUE)
  expect_false(isTRUE(res_off$text2$visible))
  expect_true(isTRUE(res_on$text2$visible))
  expect_false(isTRUE(res_off$reportSentence$visible))
  expect_true(isTRUE(res_on$reportSentence$visible))

  # Bundled ClinicoPath::histopathology (Control = 120 / 249 valid = 48%, Age mean=49.8, SD=14.4)
  hp <- ClinicoPath::histopathology
  res_hp <- .vt_call(hp, vars = c("Group", "Grade"), summaryvar = "Age", summarylocation = "allnodes", pct = TRUE)
  hp_flats <- vapply(.vt_nodes(res_hp), `[[`, character(1), "text_flat")
  expect_true(any(grepl("Control, 120 (48%)", hp_flats, fixed = TRUE) &
                    grepl("mean=49.8", hp_flats, fixed = TRUE) &
                    grepl("SD=14.4", hp_flats, fixed = TRUE)))

  # R syntax export via asSource()
  opts <- ClinicoPath:::vartreeOptions$new(vars = c("Stage", "Grade"), pct = TRUE)
  an <- ClinicoPath:::vartreeClass$new(options = opts, data = d)
  an$run()
  src_env <- new.env(parent = baseenv())
  src_env$data <- d
  res_src <- eval(parse(text = an$asSource()), envir = src_env)
  expect_identical(.vt_node_texts(res_src), .vt_node_texts(an$results))
})

test_that("C21: metamorphic invariants (permutation, irrelevant column, scaling, shifting, duplication)", {
  # Oracle: exact algebraic/combinatorial metamorphic identities on d_tiny.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")

  set.seed(20260101)
  d <- .vt_tiny_fixture()
  res_base <- .vt_call(d, vars = c("Stage", "Grade"), pct = TRUE, summaryvar = "Marker", summarylocation = "allnodes")
  res_perm <- .vt_call(d[sample(nrow(d)), ], vars = c("Stage", "Grade"), pct = TRUE,
                       summaryvar = "Marker", summarylocation = "allnodes")
  expect_identical(.vt_node_texts(res_perm), .vt_node_texts(res_base))

  d_shift <- d; d_shift$Marker <- d_shift$Marker + 100
  root_shift <- .vt_nodes(.vt_call(d_shift, vars = "Stage", summaryvar = "Marker", summarylocation = "allnodes"))[[1]]$text_flat
  expect_true(grepl("mean=137.5 mv=2", root_shift, fixed = TRUE) && grepl("SD=28.7 mv=2", root_shift, fixed = TRUE))

  d_scale <- d; d_scale$Marker <- d_scale$Marker * 10
  root_scale <- .vt_nodes(.vt_call(d_scale, vars = "Stage", summaryvar = "Marker", summarylocation = "allnodes"))[[1]]$text_flat
  expect_true(grepl("mean=375.0 mv=2", root_scale, fixed = TRUE) && grepl("SD=287.3 mv=2", root_scale, fixed = TRUE))

  d_dup <- rbind(d, d)
  root_dup <- .vt_nodes(.vt_call(d_dup, vars = "Stage", summaryvar = "Marker", summarylocation = "allnodes"))[[1]]$text_flat
  expect_true(grepl("24", root_dup, fixed = TRUE) && grepl("mean=37.5 mv=4", root_dup, fixed = TRUE) &&
                grepl("SD=28.0 mv=4", root_dup, fixed = TRUE))
})

# ==============================================================================
# LIVE REGRESSION TESTS FOR PREVIOUSLY OPEN DEFECTS (ALL FIXED)
# ==============================================================================

test_that("C07: VAL-vartree-01 ptable + useprunesmaller labels surviving patterns correctly", {
  # Oracle: hand counts on 60-row fixture; only Common/Low (20, 33%) and Common/High (20, 33%) >= 10.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    Stage = factor(c(rep("Common", 40), rep("Mid", 15), rep("Rare", 3), NA, NA)),
    Grade = factor(c(rep("Low", 20), rep("High", 20), rep("Low", 8), rep("High", 7),
                     "Low", "Low", "High", "Low", "High"))
  )
  pt <- .vt_call(d, vars = c("Stage", "Grade"), pattern = TRUE, ptable = TRUE,
                 pct = TRUE, useprunesmaller = TRUE, prunesmaller = 10)$text2$asDF
  expect_equal(nrow(pt), 2L)
  expect_equal(as.integer(pt$n), c(20L, 20L))
  expect_identical(as.character(pt$Stage), c("Common", "Common"))
})

test_that("C16: VAL-vartree-02 literal string level 'NA' with 0 missing values is not treated as missing", {
  # Oracle: exact proportions out of 60 complete rows (Negative 30/60=50%, Positive 20/60=33%, NA 10/60=17%).
  # With missing values excluded no missing node is drawn, so the literal level is labelled as a category.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Margin = factor(c(rep("Negative", 30), rep("Positive", 20), rep("NA", 10)),
                                  levels = c("Negative", "Positive", "NA")))
  tx <- .vt_node_texts(.vt_call(d, vars = "Margin", excl = TRUE, pct = TRUE, vp = TRUE))
  expect_true(any(tx == "Negative, 30 (50%)"))
  expect_true(any(tx == "NA (category), 10 (17%)"))
})

test_that("C04: VAL-vartree-03 percvarLevel with underscore alongside space-containing sibling level", {
  # Oracle: exact count 30/60 = 50% for High_Grade.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(G = factor(rep(c("A", "B"), 30)),
                  Sym = factor(c(rep("High_Grade", 30), rep("Low Grade", 30))))
  root_txt <- .vt_nodes(.vt_call(d, vars = "G", percvar = "Sym", percvarLevel = "High_Grade", pct = TRUE))[[1]]$text_flat
  expect_true(grepl("30 (50%)", root_txt, fixed = TRUE))
})

test_that("C08: VAL-vartree-04 inactive percvar with excl=TRUE must not drop rows", {
  # Oracle: Stage has 60 complete cases; percvar is inactive when pct=FALSE or percvarLevel=NULL.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(rep(c("I", "II"), 30)),
                  Biomarker = factor(c(rep("ER+", 20), rep("ER-", 20), rep(NA, 20))))
  r1 <- .vt_call(d, vars = "Stage", percvar = "Biomarker", percvarLevel = "ER-", pct = FALSE, excl = TRUE)
  r2 <- .vt_call(d, vars = "Stage", percvar = "Biomarker", percvarLevel = NULL, pct = TRUE, excl = TRUE)
  expect_match(as.character(r1$reportSentence$content), "N=60", fixed = TRUE)
  expect_match(as.character(r2$reportSentence$content), "N=60", fixed = TRUE)
  # With pct=TRUE and percvarLevel="ER+", ER+ is now actively computed via nodefunc, so excl=TRUE drops the 20 NA rows (N=40)
  r3 <- .vt_call(d, vars = "Stage", percvar = "Biomarker", percvarLevel = "ER+", pct = TRUE, excl = TRUE)
  expect_match(as.character(r3$reportSentence$content), "N=40", fixed = TRUE)
  expect_true(grepl("Biomarker=ER+: 20 (50%)", .vt_nodes(r3)[[1]]$text_flat, fixed = TRUE))
})

test_that("C06: VAL-vartree-05 summaryvar in pattern/sequence mode displays mean/SD under default leafonly", {
  # Oracle: continuous summary requested via summaryvar must appear in SVG when pattern=TRUE or sequence=TRUE.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(rep(c("I", "II"), 30)),
                  Grade = factor(rep(c("Low", "High"), each = 30)),
                  Age = seq(40, 99))
  r_pat <- .vt_call(d, vars = c("Stage", "Grade"), pattern = TRUE, summaryvar = "Age", summarylocation = "leafonly")
  r_seq <- .vt_call(d, vars = c("Stage", "Grade"), sequence = TRUE, summaryvar = "Age", summarylocation = "leafonly")
  expect_gt(sum(grepl("mean=", .vt_node_texts(r_pat), fixed = TRUE)), 0L)
  expect_gt(sum(grepl("mean=", .vt_node_texts(r_seq), fixed = TRUE)), 0L)
  expect_match(as.character(r_pat$reportSentence$content), "at pattern nodes\\.")
  expect_match(as.character(r_seq$reportSentence$content), "at sequence nodes\\.")
})

test_that("C11: VAL-vartree-06 pattern mode documentation matches ordered-tuple behavior of vtree", {
  # Oracle: vtree::vtree() pattern=TRUE and seq=TRUE build identical ordered tuples (per ?vtree::vtree).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(V1 = factor(c(rep("A", 30), rep("B", 20), rep("A", 10))),
                  V2 = factor(c(rep("B", 30), rep("A", 20), rep("A", 10))))
  res <- .vt_call(d, vars = c("V1", "V2"), pattern = TRUE, showInterpretation = TRUE)
  expect_false(grepl("regardless of order", as.character(.native_notice_text(res)), fixed = TRUE))
  expect_false(grepl("regardless of order", as.character(res$interpretation$content), fixed = TRUE))
})

test_that("C11: VAL-vartree-07 space-in-level combinations do not collide in pattern/sequence mode", {
  # Oracle: ('A B', 'C') x 30 and ('A', 'B C') x 20 are 2 distinct combinations.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(V1 = factor(c(rep("A B", 30), rep("A", 20))),
                  V2 = factor(c(rep("C", 30), rep("B C", 20))))
  res <- .vt_call(d, vars = c("V1", "V2"), pattern = TRUE, ptable = TRUE, pct = TRUE)
  pt <- res$text2$asDF
  expect_equal(nrow(pt), 2L)
  expect_equal(as.integer(pt$n), c(30L, 20L))
  tx <- .vt_node_texts(res)
  expect_true(any(grepl("30 (60%)", tx, fixed = TRUE)) && any(grepl("20 (40%)", tx, fixed = TRUE)))
})

test_that("C16: VAL-vartree-08 user columns named 'Pattern' or 'Sequence' are not overwritten in SVG", {
  # Oracle: depth-2 nodes must show user's own levels ('Acinar', 'First'), not combined pattern strings.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Pattern = factor(c(rep("Acinar", 30), rep("Solid", 30))),
                  Sequence = factor(c(rep("First", 30), rep("Second", 30))),
                  Grade = factor(rep(c("Low", "High"), 30)))
  tx_p <- .vt_node_texts(.vt_call(d, vars = c("Pattern", "Grade"), pattern = TRUE, pct = TRUE))
  tx_s <- .vt_node_texts(.vt_call(d, vars = c("Sequence", "Grade"), sequence = TRUE, pct = TRUE))
  expect_true(any(tx_p == "Acinar, 15 (100%)"))
  expect_true(any(tx_s == "First, 15 (100%)"))
})

test_that("C16: VAL-vartree-09 user categorical column named 'n' or 'pct' preserved in Pattern Table", {
  # Oracle: categorical column 'n' has factor levels N0/N1/N2; must not be coerced to integer NA.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(n = factor(rep(c("N0", "N1", "N2"), 20)),
                  pct = factor(rep(c("Low", "High"), 30)))
  pt <- .vt_call(d, vars = c("n", "pct"), pattern = TRUE, ptable = TRUE)$text2$asDF
  expect_true(all(as.character(pt[[3]]) %in% c("N0", "N1", "N2")))
})

test_that("C09: VAL-vartree-10 1-var pattern/sequence mode with NA and prunesmaller agrees with SVG", {
  # Oracle: in 1-var pattern mode with vp=TRUE, vtree draws NA (n=2); notice must not claim NA was hidden.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("Common", 40), rep("Mid", 15), rep("Rare", 3), NA, NA)))
  res <- .vt_call(d, vars = "Stage", pattern = TRUE, pct = TRUE, vp = TRUE,
                  useprunesmaller = TRUE, prunesmaller = 5)
  na_drawn <- any(grepl("^Missing, 2", .vt_node_texts(res)))
  na_claimed_hidden <- grepl("Missing (n=2)", as.character(.native_notice_text(res)), fixed = TRUE)
  expect_false(na_drawn && na_claimed_hidden)
})

test_that("C12: VAL-vartree-11 denominator notice accurate for multi-variable pattern/sequence mode with NAs", {
  # Oracle: multi-var pattern mode includes NA patterns in full-N denominator and displays their %.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("Common", 40), rep("Mid", 15), rep("Rare", 3), NA, NA)),
                  Grade = factor(rep(c("Low", "High"), 30)))
  res <- .vt_call(d, vars = c("Stage", "Grade"), pattern = TRUE, pct = TRUE, vp = TRUE)
  expect_false(grepl("left out of that denominator and appear in a separate NA node with no percentage",
                     as.character(.native_notice_text(res)), fixed = TRUE))
})

test_that("C04: VAL-vartree-12 percvarLevel containing '@' or '#' does not crash vtree", {
  # Oracle: exact 30/60 = 50% for val@1 and val#1.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(G = factor(rep(c("A", "B"), 30)),
                  AtVar = factor(rep(c("val@1", "other"), 30)),
                  HashVar = factor(rep(c("val#1", "other"), 30)))
  r1 <- .vt_call(d, vars = "G", percvar = "AtVar", percvarLevel = "val@1", pct = TRUE)
  r2 <- .vt_call(d, vars = "G", percvar = "HashVar", percvarLevel = "val#1", pct = TRUE)
  expect_true(grepl("30 (50%)", .vt_nodes(r1)[[1]]$text_flat, fixed = TRUE))
  expect_true(grepl("30 (50%)", .vt_nodes(r2)[[1]]$text_flat, fixed = TRUE))
})

test_that("C07: VAL-vartree-13 ptable + summaryvar + useprunesmaller populates table cleanly", {
  # Oracle: 2 surviving patterns with counts c(20, 20) and Age mean/SD summaries.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("Common", 40), rep("Mid", 15), rep("Rare", 3), NA, NA)),
                  Grade = factor(rep(c("Low", "High"), 30)),
                  Age = seq(40, 99))
  res <- .vt_call(d, vars = c("Stage", "Grade"), pattern = TRUE, ptable = TRUE,
                  summaryvar = "Age", summarylocation = "allnodes",
                  useprunesmaller = TRUE, prunesmaller = 10)
  expect_equal(nrow(res$text2$asDF), 2L)
})

test_that("C20: VAL-vartree-14 addNA() explicit NA factor level excluded under excl=TRUE", {
  # Oracle: 50 non-missing rows + 10 explicit NA-level rows -> complete-case N must be 50.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(G = addNA(factor(c(rep("A", 30), rep("B", 20), rep(NA, 10)))))
  res <- .vt_call(d, vars = "G", excl = TRUE, pct = TRUE)
  expect_match(as.character(res$reportSentence$content), "N=50", fixed = TRUE)
})

test_that("C20: VAL-vartree-15 1e12 scale summaryvar preserves accurate mean (2.5e+12, not 2.e+12)", {
  # Oracle: mean(c(1,2,3,4)*1e12) = 2.5e12.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(G = factor(rep("Huge", 4)), Val = c(1e12, 2e12, 3e12, 4e12))
  flats <- vapply(.vt_nodes(.vt_call(d, vars = "G", summaryvar = "Val", summarylocation = "leafonly")), `[[`, character(1), "text_flat")
  expect_true(any(grepl("mean=2.5e+12", flats, fixed = TRUE) | grepl("mean=2500000000000", flats, fixed = TRUE)))
})

test_that("C05: VAL-vartree-16 small-scale clinical biomarker (Troponin 0.004 vs 0.036) not collapsed to 0.0", {
  # Oracle: distinct subgroup means 0.004 and 0.036 ng/mL (9-fold difference).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Arm = factor(c(rep("Low", 30), rep("Elevated", 30))),
                  Troponin = c(rep(0.004, 30), rep(0.036, 30)))
  flats <- vapply(.vt_nodes(.vt_call(d, vars = "Arm", summaryvar = "Troponin", summarylocation = "leafonly")), `[[`, character(1), "text_flat")
  expect_true(any(grepl("mean=0.004", flats, fixed = TRUE)) && any(grepl("mean=0.036", flats, fixed = TRUE)))
})

test_that("C09: VAL-vartree-17 follow + useprunesmaller counts only nodes within followed subtree", {
  # Oracle: follow=III leaves only Stage III expanded; only III>High (n=2) is pruned by prunesmaller=5.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 20), rep("III", 10))),
                  Grade = factor(c(rep("Low", 28), rep("High", 2), rep("Low", 18), rep("High", 2), rep("Low", 8), rep("High", 2))))
  res <- .vt_call(d, vars = c("Stage", "Grade"), follow = "Stage", followLevel1 = "III",
                  useprunesmaller = TRUE, prunesmaller = 5)
  expect_match(as.character(.native_notice_text(res)), "Branches not shown: 1; cases they hold: 2", fixed = TRUE)
})

test_that("C15: VAL-vartree-18 small-pct warning fires for non-NA children under NA parent when vp=TRUE", {
  # Oracle: under A=NA (n=3), B=x (n=2, 67%) and B=y (n=1, 33%) both display percentages below n=5.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(A = factor(c(rep("Big", 60), NA, NA, NA)),
                  B = factor(c(rep("x", 30), rep("y", 30), "x", "x", "y")))
  res <- .vt_call(d, vars = c("A", "B"), pct = TRUE, vp = TRUE)
  expect_match(as.character(.native_notice_text(res)), "Percentages Shown for Very Small Subgroups", fixed = TRUE)
})

test_that("C15: VAL-vartree-19 small mean/SD warning fires on sparse non-missing summaryvar count", {
  # Oracle: Stage II has 30 rows but only 1 non-missing Age (SD not estimable).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 30))),
                  Age = c(seq(40, 69), 55, rep(NA_real_, 29)))
  res <- .vt_call(d, vars = "Stage", summaryvar = "Age", summarylocation = "leafonly")
  expect_match(as.character(.native_notice_text(res)), "Mean Shown for Very Small Subgroups", fixed = TRUE)
})

test_that("C17: VAL-vartree-20 legend=TRUE renders a legend even with default varnames=FALSE", {
  # Oracle: ticking legend=TRUE must produce a legend distinct from legend=FALSE.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 30))))
  r0 <- .vt_call(d, vars = "Stage", legend = FALSE, varnames = FALSE)
  r1 <- .vt_call(d, vars = "Stage", legend = TRUE,  varnames = FALSE)
  expect_false(identical(as.character(r0$text1$content), as.character(r1$text1$content)))
})

test_that("C06: VAL-vartree-21 prunebelow terminal node receives leafonly summary", {
  # Oracle: Stage I is a terminal node when pruned below Stage=I.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 30))),
                  Grade = factor(rep(c("Low", "High"), 30)),
                  Age = seq(30, 89))
  res <- .vt_call(d, vars = c("Stage", "Grade"), prunebelow = "Stage", pruneLevel1 = "I",
                  summaryvar = "Age", summarylocation = "leafonly")
  flats <- vapply(.vt_nodes(res), `[[`, character(1), "text_flat")
  expect_true(any(grepl("I, 30", flats, fixed = TRUE) & grepl("mean=", flats, fixed = TRUE)))
})

test_that("C10: VAL-vartree-22 no-op prunebelow (last var or nonexistent level) does not suppress warnings", {
  # Oracle: pruning below last var or nonexistent level removes 0 nodes; n=2 subgroup must still trigger warning.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 30))),
                  Grade = factor(c(rep("Low", 28), rep("High", 2), rep("Low", 28), rep("High", 2))))
  r_last <- .vt_call(d, vars = c("Stage", "Grade"), prunebelow = "Grade", pruneLevel1 = "Low", pct = TRUE)
  r_bad  <- .vt_call(d, vars = c("Stage", "Grade"), prunebelow = "Stage", pruneLevel1 = "Missing", pct = TRUE)
  expect_match(as.character(.native_notice_text(r_last)), "Percentages Shown for Very Small Subgroups", fixed = TRUE)
  expect_match(as.character(.native_notice_text(r_bad)), "Percentages Shown for Very Small Subgroups", fixed = TRUE)
  expect_match(as.character(.native_notice_text(r_bad)), "Invalid Prune-Below Level", fixed = TRUE)
})

test_that("C07: VAL-vartree-23 1-variable Pattern Table preserves variable name as column header", {
  # Oracle: single-variable ptable column 3 must be named 'Stage', not deparsed R expression.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 20), rep("III", 10))))
  pt <- .vt_call(d, vars = "Stage", pattern = TRUE, ptable = TRUE)$text2$asDF
  expect_true("Stage" %in% names(pt))
})

test_that("C14: VAL-vartree-24 interpretation and summary reflect actual pct and showcount settings", {
  # Oracle: default pct=FALSE displays no percentages; showcount=FALSE displays no branch counts.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 30))))
  r_def <- .vt_call(d, vars = "Stage", pct = FALSE, showcount = TRUE)
  r_noc <- .vt_call(d, vars = "Stage", pct = TRUE,  showcount = FALSE)
  expect_false(grepl("Each node shows counts and percentages", as.character(r_def$interpretation$content), fixed = TRUE))
  expect_false(grepl("Case counts (n) are shown as text within each node", as.character(r_noc$interpretation$content), fixed = TRUE))
})

test_that("C16: VAL-vartree-25 Pattern Table does not double-escape HTML characters (&, <, >)", {
  # Oracle: jmvcore::Table expects plain text, not '&amp;' / '&lt;' / '&gt;'.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(`T & N` = factor(c(rep("ER+ & PR+", 30), rep("ER- & PR-", 30))), check.names = FALSE)
  res <- .vt_call(d, vars = "T & N", pattern = TRUE, ptable = TRUE)
  titles <- vapply(res$text2$columns, function(co) co$title, character(1))
  expect_false(any(grepl("&amp;|&lt;|&gt;", titles)))
  expect_false(any(grepl("&amp;|&lt;|&gt;", unlist(res$text2$asDF))))
})

test_that("C13: VAL-vartree-26 reportSentence discloses prunebelow / follow truncation", {
  # Oracle: copy-ready sentence must note conditional subsetting applied to the figure.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 30))),
                  Grade = factor(rep(c("Low", "High"), 30)))
  res <- .vt_call(d, vars = c("Stage", "Grade"), follow = "Stage", followLevel1 = "I")
  expect_match(as.character(res$reportSentence$content), "follow|prun|truncat|below", ignore.case = TRUE)
})

test_that("C17: VAL-vartree-27 pattern=TRUE + palette='colorblind' avoids Green fallback palette", {
  # Oracle: colorblind palette rotates Blues(2)/Oranges(4)/Purples(5)/YlOrBr(9), never Greens(3).
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(rep(c("I", "II", "III"), 20)),
                  Grade = factor(rep(c("Low", "High"), 30)))
  res <- .vt_call(d, vars = c("Stage", "Grade"), pattern = TRUE, style = "default", palette = "colorblind")
  fills <- tolower(unique(unlist(lapply(.vt_nodes(res), `[[`, "fills"))))
  green_hexes <- tolower(c("#EDF8E9", "#BAE4B3", "#74C476", "#238B45", "#E5F5E0", "#A1D99B", "#31A354"))
  expect_false(any(fills %in% green_hexes))
})

test_that("C17: VAL-vartree-28 style='minimal' respects user's sline=FALSE setting", {
  # Oracle: sline=FALSE splits label and count onto two lines.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("Stage I", 30), rep("Stage II", 30))))
  res <- .vt_call(d, vars = "Stage", style = "minimal", sline = FALSE)
  s1 <- Filter(function(nd) grepl("Stage I", nd$text, fixed = TRUE), .vt_nodes(res))[[1]]$lines
  expect_equal(length(s1), 2L)
})

test_that("C07: VAL-vartree-29 ptable shows 'NA' explicitly and strips vsplitwidth newlines from titles", {
  # Oracle: missing category labeled 'NA'; long column titles have spaces, not '\n'.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(`Histologic Grade` = factor(c(rep("Low", 30), rep("High", 28), NA, NA)),
                  `Tumor Stage` = factor(rep(c("I", "II"), 30)), check.names = FALSE)
  res <- .vt_call(d, vars = c("Histologic Grade", "Tumor Stage"), pattern = TRUE, ptable = TRUE)
  titles <- vapply(res$text2$columns, function(co) co$title, character(1))
  expect_false(any(grepl("\n", titles, fixed = TRUE)))
  expect_true("Missing" %in% as.character(res$text2$asDF[[3]]))
  expect_false("NA" %in% as.character(res$text2$asDF[[3]]))
})

test_that("C11: VAL-vartree-30 pattern=TRUE & sequence=TRUE does not emit contradictory notices", {
  # Oracle: vtree runs pattern mode when both flags are TRUE; notices must not report both modes active.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(V1 = factor(rep(c("A", "B"), 30)), V2 = factor(rep(c("X", "Y"), each = 30)))
  not_txt <- as.character(.native_notice_text(.vt_call(d, vars = c("V1", "V2"), pattern = TRUE, sequence = TRUE)))
  expect_false(grepl("pattern mode:", not_txt, ignore.case = TRUE) && grepl("sequence mode:", not_txt, ignore.case = TRUE))
})

test_that("C16: VAL-vartree-31 Large Tree Complexity notice displays original variable labels", {
  # Oracle: notice should display 'Tumor Stage', not janitor-cleaned 'tumor_stage'.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    `Tumor Stage` = factor(rep(paste0("A", 1:7), length.out = 63)),
    `Histologic Grade` = factor(rep(paste0("B", 1:8), length.out = 63)),
    `Lymph Node` = factor(rep(paste0("C", 1:9), each = 7, length.out = 63)),
    check.names = FALSE
  )
  not_txt <- as.character(.native_notice_text(.vt_call(d, vars = names(d))))
  expect_match(not_txt, "Tumor Stage (levels: 7)", fixed = TRUE)
})

test_that("C05 & C02: new recommendations (median/IQR, explicit cdigits, pctdigits) match base R", {
  # Oracle: base R median(), quantile(c(0.25, 0.75)), and exact 1-decimal percentage 1/3 = 33.3%.
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    G = factor(c(rep("A", 20), rep("B", 10))),
    Skewed = c(rep(1, 10), rep(2, 5), rep(10, 4), 1000, seq(10, 19))
  )
  res <- .vt_call(d, vars = "G", pct = TRUE, pctdigits = 1,
                  summaryvar = "Skewed", summarystat = "medianiqr",
                  cdigits = "2", summarylocation = "leafonly")
  flats <- vapply(.vt_nodes(res), `[[`, character(1), "text_flat")
  a_vals <- d$Skewed[d$G == "A"]
  expect_true(any(grepl("A, 20 (66.7%)", flats, fixed = TRUE)))
  expect_true(any(grepl("B, 10 (33.3%)", flats, fixed = TRUE)))
  expect_true(any(grepl(sprintf("median=%.2f", stats::median(a_vals)), flats, fixed = TRUE) &
                    grepl(sprintf("IQR=%.2f, %.2f",
                                  stats::quantile(a_vals, 0.25),
                                  stats::quantile(a_vals, 0.75)), flats, fixed = TRUE)))
})

# ==============================================================================
# INDEPENDENT REVIEW REGRESSIONS (IR-vartree-01 .. IR-vartree-13)
# ==============================================================================

test_that("IR-vartree-01: percvar also in vars with literal 'NA' level computes exact rate", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    Margin = factor(c(rep("Negative", 30), rep("Positive", 20), rep("NA", 10)),
                    levels = c("Negative", "Positive", "NA")),
    Grade = factor(rep(c("Low", "High"), 30))
  )
  flats <- vapply(.vt_nodes(.vt_call(d, vars = c("Margin", "Grade"),
                                     percvar = "Margin", percvarLevel = "NA", pct = TRUE)),
                  `[[`, character(1), "text_flat")
  expect_true(grepl("Margin=NA: 10 (17%)", flats[1], fixed = TRUE))
  expect_true(any(grepl("NA, 10 (17%)", flats, fixed = TRUE) &
                    grepl("Margin=NA: 10 (100%)", flats, fixed = TRUE)))
})

test_that("IR-vartree-02: percvar also in vars under NBSP collision guard computes exact rate", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    A = factor(c(rep("X Y", 30), rep("X", 20))),
    B = factor(c(rep("Z", 30), rep("Y Z", 20)))
  )
  flats <- vapply(.vt_nodes(.vt_call(d, vars = c("A", "B"),
                                     percvar = "A", percvarLevel = "X Y",
                                     pattern = TRUE, pct = TRUE)),
                  `[[`, character(1), "text_flat")
  expect_true(grepl("A=X Y: 30 (60%)", flats[1], fixed = TRUE))
})

test_that("IR-vartree-03: cdigits='auto' keeps sub-1 subgroups distinguishable despite >=1 outlier", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    Dx = factor(c(rep("Normal", 50), rep("NSTEMI", 30), "STEMI"),
                levels = c("Normal", "NSTEMI", "STEMI")),
    Troponin = c(rep(0.004, 50), rep(0.036, 30), 2.5)
  )
  f_ms <- vapply(.vt_nodes(.vt_call(d, vars = "Dx", summaryvar = "Troponin",
                                    summarystat = "meansd", cdigits = "auto")),
                 `[[`, character(1), "text_flat")
  f_mi <- vapply(.vt_nodes(.vt_call(d, vars = "Dx", summaryvar = "Troponin",
                                    summarystat = "medianiqr", cdigits = "auto")),
                 `[[`, character(1), "text_flat")
  expect_true(any(grepl("Normal, 50", f_ms, fixed = TRUE) & grepl("mean=0.004", f_ms, fixed = TRUE)))
  expect_true(any(grepl("NSTEMI, 30", f_ms, fixed = TRUE) & grepl("mean=0.036", f_ms, fixed = TRUE)))
  expect_true(any(grepl("Normal, 50", f_mi, fixed = TRUE) & grepl("median=0.004", f_mi, fixed = TRUE)))
  expect_true(any(grepl("NSTEMI, 30", f_mi, fixed = TRUE) & grepl("median=0.036", f_mi, fixed = TRUE)))
})

test_that("IR-vartree-04: prunebelow targeting literal 'NA' does not mask real-NA prunesmaller notice", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    Stage = factor(c(rep("I", 30), rep("NA", 20), rep(NA, 10)), levels = c("I", "NA")),
    Grade = factor(c(rep("Low", 15), rep("High", 15),
                     rep("Low", 18), rep("High", 2),
                     rep("Low", 8), rep("High", 2)), levels = c("Low", "High")),
    Age = seq(41, 100)
  )
  res <- .vt_call(d, vars = c("Stage", "Grade"), prunebelow = "Stage", pruneLevel1 = "NA",
                  summaryvar = "Age", summarylocation = "leafonly",
                  useprunesmaller = TRUE, prunesmaller = 5L, vp = TRUE, pct = TRUE)
  not_txt <- as.character(.native_notice_text(res))
  expect_match(not_txt, "Branches not shown: 1; cases they hold: 2", fixed = TRUE)
  expect_match(not_txt, "Missing > High (n=2)", fixed = TRUE)
})

test_that("IR-vartree-05: medianiqr small-subgroup warning does not mislabel as Mean and SD / SD=NA", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(G = factor(c(rep("Big", 50), "Tiny")), Val = c(seq(1, 50), 42.5))
  not_txt <- as.character(.native_notice_text(.vt_call(d, vars = "G", summaryvar = "Val",
                                   summarystat = "medianiqr")))
  expect_match(not_txt, "Median and IQR Shown for Very Small Subgroups", fixed = TRUE)
  expect_false(grepl("Mean Shown for Very Small Subgroups", not_txt, fixed = TRUE))
  expect_false(grepl("SD=NA", not_txt, fixed = TRUE))
})

test_that("IR-vartree-06: ptable=TRUE with pct=FALSE still fires small-pct and denominator notices", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("Common", 50), "Rare1", "Rare2", "Rare2")))
  not_txt <- as.character(.native_notice_text(.vt_call(d, vars = "Stage", pattern = TRUE,
                                   ptable = TRUE, pct = FALSE)))
  expect_match(not_txt, "Percentages Shown for Very Small Subgroups", fixed = TRUE)
  expect_match(not_txt, "How the Percentages Are Calculated", fixed = TRUE)
})

test_that("IR-vartree-07: duplicate reserved column c('Pattern','Pattern') in pattern=TRUE runs cleanly", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Pattern = factor(c(rep("Acinar", 30), rep("Solid", 20))))
  res <- .vt_call(d, vars = c("Pattern", "Pattern"), pattern = TRUE, ptable = TRUE)
  expect_equal(nrow(res$text2$asDF), 2L)
})

test_that("IR-vartree-08: all-hidden blank figure does not claim summaries were displayed", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(G = factor(c(rep("A", 10), rep("B", 6))), Age = seq(50, 65))
  rs <- as.character(.vt_call(d, vars = "G", summaryvar = "Age",
                              useprunesmaller = TRUE, prunesmaller = 50L)$reportSentence$content)
  expect_false(grepl("were displayed at leaf nodes", rs, fixed = TRUE))
})

test_that("IR-vartree-10: Pattern Table IQR uses comma separator matching SVG (no double hyphen)", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Arm = factor(rep("Neg", 4)), Score = c(-30, -20, -10, -5))
  pt <- .vt_call(d, vars = "Arm", summaryvar = "Score", summarystat = "medianiqr",
                 cdigits = "2", pattern = TRUE, ptable = TRUE)$text2$asDF
  expect_match(as.character(pt$Score[1]), "IQR=-22.50, -8.75", fixed = TRUE)
  expect_false(grepl("--", as.character(pt$Score[1]), fixed = TRUE))
})

test_that("IR-vartree-11: prunebelow on final variable in pattern=TRUE warns", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(rep(c("I", "II"), 30)), Grade = factor(rep(c("Low", "High"), each = 30)))
  not_txt <- as.character(.native_notice_text(.vt_call(d, vars = c("Stage", "Grade"), pattern = TRUE,
                                   prunebelow = "Grade", pruneLevel1 = "Low")))
  expect_match(not_txt, "Prune / Follow Below Last Variable Has No Effect", fixed = TRUE)
})

test_that("IR-vartree-12: clinical labels with ~, *, ^ preserve literal characters in SVG", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Marker = factor(c(rep("HER2 2+ (~equivocal~)", 30), rep("10^6^ *pos*", 30))))
  flats <- vapply(.vt_nodes(.vt_call(d, vars = "Marker", pct = TRUE)),
                  `[[`, character(1), "text_flat")
  expect_true(any(grepl("~equivocal~", flats, fixed = TRUE)))
  expect_true(any(grepl("10^6^ *pos*", flats, fixed = TRUE)))
})

test_that("IR-vartree-13: .populatePatternTable keeps the percentage an unrounded proportion across re-runs", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(G = factor(c(rep("A", 5), rep("B", 4))))
  an <- ClinicoPath:::vartreeClass$new(
    options = ClinicoPath:::vartreeOptions$new(
      vars = "G", percvarLevel = NULL, pruneLevel1 = NULL, pruneLevel2 = NULL,
      followLevel1 = NULL, followLevel2 = NULL, pattern = TRUE, ptable = TRUE,
      pct = TRUE, pctdigits = 0L
    ),
    data = d
  )
  suppressMessages(an$run())
  expect_equal(an$results$text2$getColumn("pct")$format, "pc")
  an$.__enclos_env__$private$.options <- ClinicoPath:::vartreeOptions$new(
    vars = "G", percvarLevel = NULL, pruneLevel1 = NULL, pruneLevel2 = NULL,
    followLevel1 = NULL, followLevel2 = NULL, pattern = TRUE, ptable = TRUE,
    pct = TRUE, pctdigits = 2L
  )
  suppressMessages(an$run())
  expect_equal(an$results$text2$getColumn("pct")$format, "pc")
  expect_equal(an$results$text2$asDF$pct, c(5, 4) / 9)
})

test_that("CF-full: notices are ordered by severity priority and omit Analysis Complete when all branches hidden", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(G = factor(c(rep("A", 10), rep("B", 6))), Age = seq(50, 65))
  res_ord <- .vt_call(d, vars = "G", summaryvar = "Age", pct = TRUE,
                      useprunesmaller = TRUE, prunesmaller = 50L)
  not_txt <- as.character(.native_notice_text(res_ord))
  ntypes <- .native_notice_types(res_ord)
  expect_true(.native_notice_has(res_ord, "STRONG_WARNING", "All Branches Hidden"))
  expect_true(.native_notice_has(res_ord, "WARNING", "Branches hidden by the minimum-size setting"))
  expect_true(.native_notice_has(res_ord, "INFO", "How the Percentages Are Calculated"))
  pos_sw <- match("STRONG_WARNING", ntypes)
  pos_w  <- match("WARNING", ntypes)
  pos_i  <- match("INFO", ntypes)
  expect_true(!is.na(pos_sw) && pos_w > pos_sw && pos_i > pos_w)
  expect_false(grepl("Analysis Complete", not_txt, fixed = TRUE))
})

test_that("CF-full: maxwidth below 100 pt is rejected by OptionInteger and clamped defensively in backend", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    Stage = factor(rep(c("Stage I", "Stage II", "Stage III"), each = 20)),
    Grade = factor(rep(c("Low", "High"), 30))
  )
  expect_error(.vt_call(d, vars = c("Stage", "Grade"), maxwidth = 50L), "between 100 and Inf")
  expect_error(.vt_call(d, vars = c("Stage", "Grade"), useprunesmaller = TRUE, prunesmaller = 1L), "between 2 and Inf")

  # Defense-in-depth for legacy .omv files carrying stored maxwidth < 100
  opts <- ClinicoPath:::vartreeOptions$new(vars = c("Stage", "Grade"), maxwidth = 600L)
  an <- ClinicoPath:::vartreeClass$new(options = opts, data = d)
  an$init()
  mw_opt <- opts$option("maxwidth")
  mw_opt$.__enclos_env__$private$.value <- 50L
  suppressMessages(an$.__enclos_env__$private$.run())
  expect_match(as.character(.native_notice_text(an$results)), "Maximum Width Adjusted", fixed = TRUE)
  expect_match(as.character(an$results$text1$content), 'width="100pt"', fixed = TRUE)
})

test_that("RF-review: high-cardinality prod(levels) > 1e6 still reports pruning and All Branches Hidden", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  set.seed(1)
  d_wide <- data.frame(
    V1 = factor(paste0("L", rep(1:20, each = 5))),
    V2 = factor(paste0("M", rep(1:20, times = 5))),
    V3 = factor(paste0("N", sample(1:20, 100, replace = TRUE))),
    V4 = factor(paste0("P", sample(1:20, 100, replace = TRUE))),
    V5 = factor(paste0("Q", sample(1:20, 100, replace = TRUE)))
  )
  res <- .vt_call(d_wide, vars = c("V1", "V2", "V3", "V4", "V5"),
                  useprunesmaller = TRUE, prunesmaller = 10L)
  nt <- as.character(.native_notice_text(res))
  expect_true(.native_notice_has(res, "STRONG_WARNING", "All Branches Hidden"))
  expect_true(.native_notice_has(res, "WARNING", "Branches hidden by the minimum-size setting"))
  expect_false(grepl("Analysis Complete", nt, fixed = TRUE))
})

test_that("RF-review: ptable stays hidden and empty when pattern mode is off", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    Stage = factor(c(rep("I", 30), rep("II", 20))),
    Grade = factor(rep(c("Low", "High"), 25))
  )
  res <- .vt_call(d, vars = c("Stage", "Grade"), pattern = FALSE, ptable = TRUE,
                  prunebelow = "Stage", pruneLevel1 = "I")
  expect_false(isTRUE(res$text2$visible))
  expect_equal(res$text2$rowCount, 0L)
})

test_that("RF-review: non-finite summaryvar warns, excludes Inf/NaN, and prints NA instead of NaN", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    G = factor(c(rep("WithInf", 4), rep("OnlyInf", 2), rep("AllNA", 2)),
               levels = c("WithInf", "OnlyInf", "AllNA")),
    Val = c(10, 20, Inf, 30, -Inf, Inf, NA, NA)
  )
  r_mean <- .vt_call(d, vars = "G", summaryvar = "Val", summarystat = "meansd",
                     summarylocation = "leafonly")
  nt_m <- as.character(.native_notice_text(r_mean))
  fl_m <- vapply(.vt_nodes(r_mean), `[[`, character(1), "text_flat")
  expect_match(nt_m, "Non-Finite Summary Values", fixed = TRUE)
  expect_match(nt_m, "Unavailable Continuous Summaries", fixed = TRUE)
  expect_false(grepl("Mean Shown for Very Small Subgroups", nt_m, fixed = TRUE))
  expect_true(any(grepl("WithInf, 4", fl_m, fixed = TRUE) & grepl("mean=20.0 mv=1", fl_m, fixed = TRUE) &
                    grepl("SD=10.0 mv=1", fl_m, fixed = TRUE)))
  expect_true(any(grepl("OnlyInf, 2", fl_m, fixed = TRUE) & grepl("mean=NA mv=2", fl_m, fixed = TRUE)))
  expect_true(any(grepl("AllNA, 2", fl_m, fixed = TRUE) & grepl("mean=NA mv=2", fl_m, fixed = TRUE)))
  expect_false(any(grepl("NaN", fl_m, fixed = TRUE)))

  r_med <- .vt_call(d, vars = "G", summaryvar = "Val", summarystat = "medianiqr",
                    summarylocation = "leafonly", pattern = TRUE, ptable = TRUE)
  fl_q <- vapply(.vt_nodes(r_med), `[[`, character(1), "text_flat")
  expect_true(any(grepl("WithInf, 4", fl_q, fixed = TRUE) & grepl("median=20.0 mv=1", fl_q, fixed = TRUE) &
                    grepl("IQR=15.0, 25.0 mv=1", fl_q, fixed = TRUE)))
  expect_true(any(grepl("OnlyInf, 2", fl_q, fixed = TRUE) & grepl("median=NA mv=2", fl_q, fixed = TRUE)))
  expect_false(any(grepl("NaN", fl_q, fixed = TRUE)))
  expect_false(any(grepl("NaN", as.character(r_med$text2$asDF[[4]]), fixed = TRUE)))
})

test_that("RF-review: showInterpretation defaults to FALSE so educational prose stays hidden by default", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 30))))
  res <- suppressMessages(ClinicoPath::vartree(
    data = d, vars = "Stage",
    percvarLevel = NULL, pruneLevel1 = NULL, pruneLevel2 = NULL,
    followLevel1 = NULL, followLevel2 = NULL
  ))
  expect_false(isTRUE(res$reportSentence$visible))
  expect_false(isTRUE(res$interpretation$visible))
})

test_that("SEC-G1: .sourcifyOption escapes strings/vars and drops undeclared names and list payloads", {
  d <- data.frame(
    Stage = factor(c("I", "II", "I", "II")),
    Grade = factor(c("Low", "High", "Low", "High")),
    Resp = factor(c("Yes", "No", "Yes", "No"))
  )

  # 1. Free-text mytitle: quote breakout, trailing backslash, and newline (parse only, never eval)
  for (payload in c(
    'Cohort", pct = {stop("CANARY"); TRUE}, legend = "x',
    'Cohort\\',
    "Cohort\n# injected"
  )) {
    opts <- ClinicoPath:::vartreeOptions$new(vars = "Stage", mytitle = payload)
    ex <- parse(text = ClinicoPath:::vartreeClass$new(options = opts, data = d)$asSource())[[1]]
    expect_identical(ex$mytitle, payload)
    expect_false("pct" %in% names(ex))
    expect_false("legend" %in% names(ex))
  }

  # 2. OptionLevel (percvarLevel) quote breakout
  lvl_payload <- 'Yes", pct = {stop("CANARY"); TRUE}, legend = "x'
  opts_lv <- ClinicoPath:::vartreeOptions$new(vars = "Stage", percvar = "Resp", percvarLevel = lvl_payload)
  ex_lv <- parse(text = ClinicoPath:::vartreeClass$new(options = opts_lv, data = d)$asSource())[[1]]
  expect_identical(ex_lv$percvarLevel, lvl_payload)
  expect_false("pct" %in% names(ex_lv))

  # 3. OptionVariables (vars) comma-code breakout and multi-variable vector
  col_payload <- 'Stage, pct = {stop("CANARY"); TRUE}'
  opts_v1 <- ClinicoPath:::vartreeOptions$new(vars = col_payload)
  ex_v1 <- parse(text = ClinicoPath:::vartreeClass$new(options = opts_v1, data = d)$asSource())[[1]]
  expect_identical(ex_v1$vars, col_payload)
  expect_false("pct" %in% names(ex_v1))

  opts_v2 <- ClinicoPath:::vartreeOptions$new(vars = c("Stage", col_payload))
  ex_v2 <- parse(text = ClinicoPath:::vartreeClass$new(options = opts_v2, data = d)$asSource())[[1]]
  expect_identical(as.character(ex_v2$vars)[-1], c("Stage", col_payload))
  expect_false("pct" %in% names(ex_v2))

  # 4. Poisoned string on a List option (via saved .omv deserialization)
  opts_st <- ClinicoPath:::vartreeOptions$new(vars = "Stage")
  o_st <- opts_st$option("style")
  st_payload <- 'clean", pct = {stop("CANARY"); TRUE}, horizontal = "x'
  o_st$value <- st_payload
  ex_st <- parse(text = ClinicoPath:::vartreeClass$new(options = opts_st, data = d)$asSource())[[1]]
  expect_identical(ex_st$style, st_payload)
  expect_false("pct" %in% names(ex_st))
  expect_false("horizontal" %in% names(ex_st))

  # 5. Undeclared option name added via .omv is dropped completely
  opts_u <- ClinicoPath:::vartreeOptions$new(vars = "Stage")
  opts_u$.addOption(jmvcore:::Option$new('pct = TRUE, legend = {stop("CANARY"); TRUE}, horizontal', FALSE))
  ex_u <- parse(text = ClinicoPath:::vartreeClass$new(options = opts_u, data = d)$asSource())[[1]]
  expect_false("pct" %in% names(ex_u))
  expect_false("legend" %in% names(ex_u))
  expect_false("horizontal" %in% names(ex_u))

  # 6. List value assigned to an option is dropped cleanly
  opts_l <- ClinicoPath:::vartreeOptions$new(vars = "Stage")
  o_mt <- opts_l$option("mytitle")
  o_mt$value <- list('a" = {stop("CANARY"); 1}, b' = 1)
  ex_l <- parse(text = ClinicoPath:::vartreeClass$new(options = opts_l, data = d)$asSource())[[1]]
  expect_false("mytitle" %in% names(ex_l))
})

test_that("SEC-I: non-scalar mytitle runs without warning under run(noThrow = TRUE)", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 30))))
  for (bad_title in list(c("A", "B"), list(a = 1))) {
    opts <- ClinicoPath:::vartreeOptions$new(vars = "Stage")
    o <- opts$option("mytitle")
    o$value <- bad_title
    an <- ClinicoPath:::vartreeClass$new(options = opts, data = d)
    expect_no_warning(suppressMessages(an$run(noThrow = TRUE)))
    expect_match(as.character(an$results$text1$content), "<svg", fixed = TRUE)
  }
})

test_that("FF-apply: duplicate vars warns cleanly and updated vartree_test percvar example renders reference percentages", {
  skip_if_not_installed("vtree")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(Stage = factor(c(rep("I", 30), rep("II", 30))))
  r_dup <- .vt_call(d, vars = c("Stage", "Stage"))
  expect_match(as.character(.native_notice_text(r_dup)), "Duplicate Variables Selected", fixed = TRUE)

  data("vartree_test", package = "ClinicoPath", envir = environment())
  r_ex <- suppressMessages(ClinicoPath::vartree(
    data = vartree_test,
    vars = c("treatment", "stage"),
    percvar = "vital_status",
    percvarLevel = "Deceased",
    pct = TRUE,
    pruneLevel1 = NULL, pruneLevel2 = NULL,
    followLevel1 = NULL, followLevel2 = NULL
  ))
  expect_false(grepl("Reference Level Not Selected", as.character(.native_notice_text(r_ex)), fixed = TRUE))
  expect_match(as.character(r_ex$text1$content), "vital_status=Deceased:", fixed = TRUE)
})
