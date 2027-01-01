# Validation regression tests for ClinicoPath::reportcat
# Generated from /validate-function reportcat depth=exhaustive (2026-11-28)
# and updated after all VAL-reportcat-01..11 repairs and recommendations landed.

library(testthat)

# The panels are optional; these tests read all of them.
val_rc_panels <- list(showSummaries = TRUE, showInterpretation = TRUE, showReportSentences = TRUE,
                      showAssumptions = TRUE, showAbout = TRUE, styledTable = TRUE)
val_rc_options <- function(vars) do.call(ClinicoPath:::reportcatOptions$new, c(list(vars = vars), val_rc_panels))

val_rc_call <- function(data, vars) {
  old_cache <- getOption("sass.cache")
  options(sass.cache = FALSE)
  on.exit(options(sass.cache = old_cache), add = TRUE)
  withCallingHandlers(
    do.call(ClinicoPath::reportcat, c(list(data = data, vars = vars), val_rc_panels)),
    warning = function(w) {
      if (grepl("cannot open file.*[/]sass[/]", conditionMessage(w)))
        invokeRestart("muffleWarning")
    }
  )
}

val_strip_html <- function(x) {
  s <- as.character(x)
  if (!nzchar(trimws(s))) return("")
  if (requireNamespace("xml2", quietly = TRUE)) {
    doc <- xml2::read_html(paste0("<!DOCTYPE html><html><body>", s, "</body></html>"))
    return(gsub("[[:space:]]+", " ", trimws(xml2::xml_text(doc))))
  }
  gsub("[[:space:]]+", " ", trimws(gsub("<[^>]+>", "", s)))
}

val_parse_text <- function(html) {
  blocks <- strsplit(as.character(html), "<br><br>", fixed = TRUE)[[1]]
  lapply(blocks, function(blk) {
    lines <- strsplit(blk, "<br>", fixed = TRUE)[[1]]
    hdr <- lines[1]
    ftr <- lines[length(lines)]
    mid <- if (length(lines) > 2) lines[2:(length(lines) - 1)] else character(0)
    var_m <- regmatches(hdr, regexec("^<strong>(.*?)</strong> has ([0-9]+) rows? and ([0-9]+) levels?\\.", hdr))[[1]]
    emp_m <- regmatches(hdr, regexec("([0-9]+) of these levels (?:has|have) no observations\\.", hdr))[[1]]
    ftr_m <- regmatches(ftr, regexec("Missing values: ([0-9]+)\\. Percentages above are of ([0-9]+) valid cases?\\.", ftr))[[1]]
    lv <- character(length(mid)); nn <- integer(length(mid)); pc <- character(length(mid))
    for (i in seq_along(mid)) {
      m <- regmatches(mid[i], regexec("^(.*): n = ([0-9]+), ([^ ]+) of valid cases\\.$", mid[i]))[[1]]
      if (length(m) >= 4) { lv[i] <- m[2]; nn[i] <- as.integer(m[3]); pc[i] <- m[4] }
    }
    list(
      var = var_m[2],
      total_rows = as.integer(var_m[3]),
      n_levels = as.integer(var_m[4]),
      n_empty = if (length(emp_m) >= 2) as.integer(emp_m[2]) else 0L,
      levels = data.frame(level = lv, n = nn, pct = pc, stringsAsFactors = FALSE),
      missing_n = as.integer(ftr_m[2]),
      valid_n = as.integer(ftr_m[3]),
      header = hdr,
      footer = ftr
    )
  })
}

# ==============================================================================
# CORE KNOWN-ANSWER, PARITY, METAMORPHIC & GUARD TESTS
# ==============================================================================

test_that("C01-C06, C13-C16, C18-C19: known-answer tiny nominal with tie, unused level, and 20% missing", {
  # Oracle: exact hand arithmetic on n=10 (Low=3, High=3, Med=2, Equivocal=0, NA=2; V=8)
  d <- data.frame(
    Status = factor(
      c("High", "Low", "High", "Med", "Low", "High", "Low", NA, "Med", NA),
      levels = c("Low", "Med", "High", "Equivocal")
    )
  )
  res <- val_rc_call(d, "Status")
  p <- val_parse_text(res$text$content)[[1]]
  cs <- val_strip_html(res$clinicalSummary$content)
  rs <- val_strip_html(res$reportSentences$content)
  as_txt <- .native_notice_text(res)

  expect_identical(p$total_rows, 10L)
  expect_identical(p$n_levels, 4L)
  expect_identical(p$n_empty, 1L)
  expect_identical(p$missing_n, 2L)
  expect_identical(p$valid_n, 8L)
  expect_identical(p$levels$level, c("Low", "High", "Med", "Equivocal"))
  expect_identical(p$levels$n, c(3L, 3L, 2L, 0L))
  expect_identical(p$levels$pct, c("37.5%", "37.5%", "25.0%", "0.0%"))
  expect_match(cs, "Analysis of 1 categorical variable from 10 cases\\.")
  expect_match(cs, "Missing values: 20\\.0% of cases\\.")
  expect_match(rs, "'Low', 'High' were equally the most frequent categories \\(n = 3 of 8 valid cases each, 37\\.5% each\\)")
  expect_match(rs, "Missing data: 2 of 10 cases \\(20\\.0%\\)\\.")
  expect_match(as_txt, "Fewer than 5 contributing rows in at least one category of Status", fixed = TRUE)
  expect_false(grepl("missing data (above", as_txt, fixed = TRUE))
})

test_that("C03, C05, C06, C15, C16: known-answer ordered factor preserves natural order in Variable Summaries", {
  # Oracle: exact hand arithmetic on ordered G1<G2<G3<G4 (G1=2, G2=5, G3=3, G4=0, NA=2; V=10)
  d <- data.frame(
    Grade = ordered(
      c("G2", "G2", "G2", "G2", "G2", "G3", "G3", "G3", "G1", "G1", NA, NA),
      levels = c("G1", "G2", "G3", "G4")
    )
  )
  res <- val_rc_call(d, "Grade")
  p <- val_parse_text(res$text$content)[[1]]
  rs <- val_strip_html(res$reportSentences$content)

  expect_identical(p$levels$level, c("G1", "G2", "G3", "G4"))
  expect_identical(p$levels$n, c(2L, 5L, 3L, 0L))
  expect_identical(p$levels$pct, c("20.0%", "50.0%", "30.0%", "0.0%"))
  expect_match(rs, "the most common category was 'G2' \\(n = 5 of 10 valid cases, 50\\.0%\\)")
  expect_match(rs, "Missing data: 2 of 12 cases \\(16\\.7%\\)")
})

test_that("C02, C04, C24: genuine NA factor level and jamovi values attribute handled accurately", {
  # Oracle: exact hand counts (N=7, M=3, V=4, K=4; B=2, A=1, literal 'NA'=1, Unused=0)
  for (ord in c(FALSE, TRUE)) {
    f <- factor(c("A", "B", "B", NA, NA, NA, "NA"),
                levels = c(NA, "A", "B", "NA", "Unused"),
                exclude = NULL, ordered = ord)
    attr(f, "values") <- c(99L, 10L, 20L, 30L, 40L)
    before <- f
    res <- val_rc_call(data.frame(Marker = f), "Marker")
    p <- val_parse_text(res$text$content)[[1]]

    expect_identical(p$missing_n, 3L)
    expect_identical(p$valid_n, 4L)
    expect_identical(p$n_levels, 4L)
    expect_identical(p$levels$level, if (ord) c("A", "B", "NA", "Unused") else c("B", "A", "NA", "Unused"))
    expect_identical(p$levels$n, if (ord) c(1L, 2L, 1L, 0L) else c(2L, 1L, 1L, 0L))
    expect_identical(f, before)
  }

  # Integer-coded nominal factor with non-alphabetical levels and values attr
  fj <- factor(c("10", "20", "20", "30", "10", "20", NA, "30"), levels = c("30", "10", "20"))
  attr(fj, "values") <- c(30L, 10L, 20L)
  p2 <- val_parse_text(val_rc_call(data.frame(Code = fj), "Code")$text$content)[[1]]
  expect_identical(p2$levels$level, c("20", "30", "10"))
  expect_identical(p2$levels$n, c(3L, 2L, 2L))
})

test_that("C03, C05, C06: canonical pROC::aSAH and survival::colon parity against janitor::tabyl", {
  # Oracle: independent package janitor::tabyl() on pROC::aSAH (N=113) and survival::colon (etype==1, N=929)
  skip_if_not_installed("pROC")
  skip_if_not_installed("survival")
  skip_if_not_installed("janitor")

  d_asah <- pROC::aSAH
  res1 <- val_rc_call(d_asah, c("outcome", "gender", "gos6", "wfns"))
  parsed1 <- val_parse_text(res1$text$content)
  for (i in seq_along(c("outcome", "gender", "gos6", "wfns"))) {
    v <- c("outcome", "gender", "gos6", "wfns")[i]
    tb <- janitor::tabyl(d_asah[[v]], show_na = FALSE, show_missing_levels = TRUE)
    if (!is.ordered(d_asah[[v]])) tb <- tb[order(-tb$n, seq_len(nrow(tb))), , drop = FALSE]
    expect_identical(parsed1[[i]]$levels$n, as.integer(tb$n))
    expect_identical(parsed1[[i]]$levels$level, as.character(tb[[1]]))
    expect_identical(parsed1[[i]]$levels$pct, sprintf("%.1f%%", round(tb$percent * 100, 1)))
  }

  colon1 <- survival::colon[survival::colon$etype == 1, , drop = FALSE]
  colon1$differ_ord <- ordered(colon1$differ, levels = 1:3, labels = c("Well", "Moderate", "Poor"))
  res2 <- val_rc_call(colon1, c("rx", "differ_ord"))
  parsed2 <- val_parse_text(res2$text$content)
  expect_identical(parsed2[[2]]$missing_n, 23L)
  expect_identical(parsed2[[2]]$valid_n, 906L)
  expect_identical(parsed2[[2]]$levels$n, c(93L, 663L, 150L))
  expect_identical(parsed2[[2]]$levels$pct, c("10.3%", "73.2%", "16.6%"))
})

test_that("C01, C03, C04, C14, C21, C24: bundled ClinicoPath::reportcat_test parity", {
  # Oracle: base R table() and sum(is.na()) on bundled ClinicoPath::reportcat_test (N=300)
  d_rt <- ClinicoPath::reportcat_test
  res <- val_rc_call(d_rt, c("sex", "stage", "biomarker_optional", "country_origin", "future_test"))
  expect_true(.native_notice_has(res, "STRONG_WARNING", "future_test"))

  parsed <- val_parse_text(res$text$content)
  expect_length(parsed, 4L)
  expect_identical(parsed[[2]]$levels$n, c(77L, 109L, 76L, 38L))
  expect_identical(parsed[[3]]$missing_n, 180L)
  expect_identical(parsed[[3]]$valid_n, 120L)
  expect_true(all(c("México", "Canadá", "España") %in% parsed[[4]]$levels$level))
  expect_match(val_strip_html(res$clinicalSummary$content), "highest: biomarker_optional")
})

test_that("C25, C27: metamorphic invariances and jamovi integer frequency weights", {
  # Oracle: exact metamorphic identities (permutation, extra cols, rename, row duplication, integer weights)
  set.seed(20261128)
  d <- data.frame(
    Status = factor(c("High", "Low", "High", "Med", "Low", "High", "Low", NA, "Med", NA),
                    levels = c("Low", "Med", "High", "Equivocal"))
  )
  r0 <- val_rc_call(d, "Status")
  r_perm <- val_rc_call(d[sample(nrow(d)), , drop = FALSE], "Status")
  expect_identical(as.character(r_perm$text$content), as.character(r0$text$content))
  expect_identical(as.character(r_perm$reportSentences$content), as.character(r0$reportSentences$content))

  r_extra <- val_rc_call(cbind(d, noise = rnorm(nrow(d))), "Status")
  expect_identical(as.character(r_extra$text$content), as.character(r0$text$content))

  r_dup <- val_rc_call(rbind(d, d), "Status")
  p0 <- val_parse_text(r0$text$content)[[1]]
  pd <- val_parse_text(r_dup$text$content)[[1]]
  expect_identical(pd$total_rows, 2L * p0$total_rows)
  expect_identical(pd$levels$n, 2L * p0$levels$n)
  expect_identical(pd$levels$pct, p0$levels$pct)

  # Jamovi frequency weights (weightsSupport = "full")
  dw <- data.frame(Cat = factor(c("A", "B", "C"), levels = c("A", "B", "C")))
  attr(dw, "jmv-weights") <- c(2L, 3L, 5L)
  attr(dw, "jmv-weights-name") <- "wt"
  aw <- ClinicoPath:::reportcatClass$new(
    options = val_rc_options(vars = "Cat"),
    data = dw
  )
  old_cache <- getOption("sass.cache")
  options(sass.cache = FALSE)
  on.exit(options(sass.cache = old_cache), add = TRUE)
  aw$run()
  pw <- val_parse_text(aw$results$text$content)[[1]]
  expect_match(pw$header, "3 rows (weighted total 10)", fixed = TRUE)
  expect_identical(pw$levels$n, c(5L, 3L, 2L))
  expect_identical(pw$levels$pct, c("50.0%", "30.0%", "20.0%"))
})

test_that("C17, C18, C19: guard threshold boundaries (threshold - 1, threshold, threshold + 1)", {
  # Oracle: exact strict inequalities (> 20 observed categories, < 5 observed cells, > 20% missing)
  for (k in c(19L, 20L, 21L)) {
    dk <- data.frame(HC = factor(rep(paste0("L", seq_len(k)), each = 5)))
    txt <- .native_notice_text(val_rc_call(dk, "HC"))
    expect_identical(grepl("more than 20 categories are usually easier", txt), k > 20L)
  }
  for (mc in c(4L, 5L, 6L)) {
    ds <- data.frame(SP = factor(c(rep("A", 20), rep("B", mc))))
    txt <- .native_notice_text(val_rc_call(ds, "SP"))
    expect_identical(grepl("Fewer than 5 contributing rows", txt), mc < 5L)
  }
  for (mn in c(19L, 20L, 21L)) {
    dm <- data.frame(MS = factor(c(rep(NA, mn), rep("A", 100L - mn))))
    txt <- .native_notice_text(val_rc_call(dm, "MS"))
    expect_identical(grepl("missing data (above the 20%", txt, fixed = TRUE), mn > 20L)
  }
})

test_that("C11, C12, C22, C23, C24, C28: fallbacks, adversarial names, visibility, and same-seed determinism", {
  # Oracle: exact counts on fallbacks, R6 welcome/stale-state visibility, UTF-8/XSS/gtExtras names, E9 same seed
  d_adv <- data.frame(
    `Gréade çşğıöü` = factor(c("İyi", "Orta", "İyi", "Kötü")),
    name = factor(c("n1", "n2", "n1", "n1")),
    value = factor(c("v1", "v2", "v2", "v2")),
    n_missing = factor(c("m1", "m2", "m1", NA)),
    check.names = FALSE
  )
  res_adv <- val_rc_call(d_adv, names(d_adv))
  expect_false(grepl("could not be produced", as.character(res_adv$text1$content), fixed = TRUE))
  expect_identical(val_parse_text(res_adv$text$content)[[1]]$var, "Gréade çşğıöü")

  # Direct R6 finite numeric rejection
  a_num <- ClinicoPath:::reportcatClass$new(
    options = val_rc_options(vars = "Age"),
    data = data.frame(Age = c(45.2, 62.1, 71.8))
  )
  expect_error(a_num$run(), "Non-categorical")

  # Welcome visibility
  a_wel <- ClinicoPath:::reportcatClass$new(
    options = val_rc_options(vars = NULL),
    data = data.frame()
  )
  a_wel$run()
  expect_true(a_wel$results$todo$visible)
  expect_true(a_wel$results$aboutAnalysis$visible)
  expect_false(a_wel$results$text$visible)

  # Fallback accuracy
  d_fb <- data.frame(G = factor(c("A", "B", "A", "B", NA), levels = c("A", "B", "C")))
  priv <- ClinicoPath:::reportcatClass$new(
    options = val_rc_options(vars = "G"),
    data = d_fb
  )$.__enclos_env__$private
  fb1 <- as.character(priv$.gtExtras_style_fallback_cat(d_fb, "G"))
  expect_match(fb1, "A, B", fixed = TRUE)

  # Same-seed byte determinism across all panels
  set.seed(999)
  r1 <- val_rc_call(d_fb, "G")
  set.seed(999)
  r2 <- val_rc_call(d_fb, "G")
  expect_identical(r1$frequencies$asDF, r2$frequencies$asDF)
  for (nm in setdiff(names(r1), "frequencies")) {
    expect_identical(as.character(r1[[nm]]$content), as.character(r2[[nm]]$content), label = nm)
  }
})

# ==============================================================================
# LIVE REGRESSION TESTS FOR REPAIRED DEFECTS (VAL-reportcat-01 .. 11)
# ==============================================================================

test_that("C07, C08 (VAL-reportcat-01): text1 Summary Table preserves natural ordinal order in <details> and SVG bar", {
  skip_if_not_installed("xml2")
  # Oracle: natural ordinal order G1 (0.2), G2 (0.5), G3 (0.3); bundled stage I, II, III and IV
  d <- data.frame(
    Grade = ordered(c("G2","G2","G2","G2","G2","G3","G3","G3","G1","G1", NA, NA),
                    levels = c("G1", "G2", "G3", "G4"))
  )
  res <- val_rc_call(d, "Grade")
  doc <- xml2::read_html(paste0("<!DOCTYPE html><html><body>", as.character(res$text1$content), "</body></html>"))
  det <- trimws(sub("Grade", "", trimws(xml2::xml_text(xml2::xml_find_first(doc, "//details"))), fixed = TRUE))
  expect_identical(det, "G1, G2 and G3")

  rects <- xml2::xml_find_all(doc, "//td[@headers='value']//*[local-name()='rect']")
  ws <- as.numeric(xml2::xml_attr(rects, "width"))
  xs <- as.numeric(xml2::xml_attr(rects, "x"))
  props <- ws[order(xs)] / sum(ws)
  expect_equal(props, c(0.2, 0.5, 0.3), tolerance = 1e-2)

  # Bundled reportcat_test$stage
  res_st <- val_rc_call(ClinicoPath::reportcat_test, "stage")
  doc_st <- xml2::read_html(paste0("<!DOCTYPE html><html><body>", as.character(res_st$text1$content), "</body></html>"))
  det_st <- trimws(sub("stage", "", trimws(xml2::xml_text(xml2::xml_find_first(doc_st, "//details"))), fixed = TRUE))
  expect_identical(det_st, "I, II, III and IV")
})

test_that("C22 (VAL-reportcat-02): public wrapper refuses numeric NaN/Inf/-Inf instead of counting as valid categories", {
  # Oracle: numeric column with NaN/Inf/-Inf must be rejected, never counted as valid level 'NaN'
  d <- data.frame(Measure = c(1.5, 2.3, NaN, Inf, -Inf, NA))
  expect_error(val_rc_call(d, "Measure"), "Non-finite numeric values")

  d_nan_only <- data.frame(Measure = c(1, 2, NaN, NA))
  expect_error(val_rc_call(d_nan_only, "Measure"), "Non-finite numeric values")
})

test_that("C14 (VAL-reportcat-03): clinicalSummary discloses excluded all-missing selected variables", {
  # Oracle: AllMissing is 100% missing and was selected by user
  d <- data.frame(
    AllMissing = factor(rep(NA_character_, 10), levels = c("Yes", "No")),
    Complete = factor(rep(c("A", "B"), each = 5))
  )
  res <- val_rc_call(d, c("AllMissing", "Complete"))
  cs <- val_strip_html(res$clinicalSummary$content)
  expect_false(grepl("No missing values in any of the selected variables", cs, fixed = TRUE))
  expect_match(cs, "100\\.0% missing and was excluded")
  expect_match(cs, "AllMissing")
})

test_that("C05, C09 (VAL-reportcat-04): unified percentage formatting across all panels at extremes and half-way ties", {
  skip_if_not_installed("xml2")
  # Oracle: 1/3000 -> <0.1% everywhere; 1/2000 -> <0.1% everywhere; 2999/3000 -> >99.9%; 3/2000 -> identical across panels
  d_m1 <- data.frame(V = factor(c(NA, rep("A", 1500), rep("B", 1499))))
  r_m1 <- val_rc_call(d_m1, "V")
  doc1 <- xml2::read_html(paste0("<!DOCTYPE html><html><body>", as.character(r_m1$text1$content), "</body></html>"))
  expect_identical(trimws(xml2::xml_text(xml2::xml_find_first(doc1, "//td[@headers='n_missing']"))), "<0.1%")
  expect_match(val_strip_html(r_m1$clinicalSummary$content), "<0\\.1%")
  expect_match(val_strip_html(r_m1$reportSentences$content), "<0\\.1%")
  expect_true(grepl("&lt;0.1%", as.character(r_m1$clinicalSummary$content), fixed = TRUE))
  expect_true(grepl("&lt;0.1%", as.character(r_m1$reportSentences$content), fixed = TRUE))

  d_m2 <- data.frame(V = factor(c(NA, rep("A", 1000), rep("B", 999))))
  r_m2 <- val_rc_call(d_m2, "V")
  doc2 <- xml2::read_html(paste0("<!DOCTYPE html><html><body>", as.character(r_m2$text1$content), "</body></html>"))
  expect_identical(trimws(xml2::xml_text(xml2::xml_find_first(doc2, "//td[@headers='n_missing']"))), "<0.1%")
  expect_match(val_strip_html(r_m2$clinicalSummary$content), "<0\\.1%")

  d_c <- data.frame(Mut = factor(c("Rare", rep("Common", 2999)), levels = c("Common", "Rare")))
  r_c <- val_rc_call(d_c, "Mut")
  p_c <- val_parse_text(r_c$text$content)[[1]]
  expect_identical(p_c$levels$pct[p_c$levels$level == "Rare"], "&lt;0.1%")
  expect_identical(p_c$levels$pct[p_c$levels$level == "Common"], "&gt;99.9%")
  expect_match(val_strip_html(r_c$reportSentences$content), ">99\\.9%")

  # Exact 3/2000 (0.15%) matches across category % and missing %
  d_h <- data.frame(Miss3 = factor(c(rep(NA, 3), rep("A", 1997))),
                    Cat3 = factor(c(rep("Rare", 3), rep("Common", 1997))))
  r_h <- val_rc_call(d_h, c("Miss3", "Cat3"))
  p_h <- val_parse_text(r_h$text$content)[[2]]
  doc_h <- xml2::read_html(paste0("<!DOCTYPE html><html><body>", as.character(r_h$text1$content), "</body></html>"))
  miss_h <- trimws(xml2::xml_text(xml2::xml_find_all(doc_h, "//td[@headers='n_missing']")[1]))
  expect_identical(p_h$levels$pct[p_h$levels$level == "Rare"], miss_h)
})

test_that("C08 (VAL-reportcat-05): text1 Plot Overview renders SVG bar even when missingness >= 99%", {
  skip_if_not_installed("xml2")
  # Oracle: 1 valid case out of 100 still has a defined distribution (100% Pos)
  d <- data.frame(RareObs = factor(c("Pos", rep(NA, 99)), levels = c("Pos", "Neg")))
  res <- val_rc_call(d, "RareObs")
  doc <- xml2::read_html(paste0("<!DOCTYPE html><html><body>", as.character(res$text1$content), "</body></html>"))
  expect_false(inherits(xml2::xml_find_first(doc, "//td[@headers='value']//*[local-name()='svg']"), "xml_missing"))
})

test_that("C08, C10 (VAL-reportcat-06): text1 reconciles observed vs declared counts, omits numeric columns, and notes denominators", {
  skip_if_not_installed("xml2")
  d <- data.frame(Status = factor(c("A", "B", "A"), levels = c("A", "B", "C")))
  res <- val_rc_call(d, "Status")
  doc <- xml2::read_html(paste0("<!DOCTYPE html><html><body>", as.character(res$text1$content), "</body></html>"))
  hdrs <- trimws(xml2::xml_text(xml2::xml_find_all(doc, "//th[contains(@class, 'gt_col_heading')]")))
  expect_false(any(c("Mean", "Median", "SD") %in% hdrs))
  svg_txt <- trimws(xml2::xml_text(xml2::xml_find_first(doc, "//td[@headers='value']//*[local-name()='text']")))
  expect_identical(svg_txt, "2 of 3 levels observed")
  expect_match(val_strip_html(res$text1$content), "non-missing \\(valid\\) cases")
})

test_that("C19 (VAL-reportcat-07): missingness guard at 20.01% displays '20.01%' rather than '20%'", {
  # Oracle: 2001/10000 = 20.01% > 20%; displayed rate must show >20%
  d <- data.frame(MS = factor(c(rep(NA, 2001L), rep("A", 7999L))))
  txt <- .native_notice_text(val_rc_call(d, "MS"))
  expect_match(txt, "20\\.01% missing data")
  expect_false(grepl("has 20(\\.0)?% missing data", txt))
})

test_that("C24 (VAL-reportcat-08): duplicate vars deduplicate without fabricating '.1' column names", {
  # Oracle: deduplicated vars analyze Status once with no Status.1
  d <- data.frame(Status = factor(c("A", "B", "A")))
  res <- val_rc_call(d, c("Status", "Status"))
  expect_false(grepl("Status\\.1", as.character(res$text1$content)))
  expect_false(grepl("Status\\.1", as.character(res$clinicalSummary$content)))
  expect_length(val_parse_text(res$text$content), 1L)
})

test_that("C28 (VAL-reportcat-09): reportcat preserves caller .Random.seed", {
  # Oracle: deterministic descriptive analysis must not mutate caller RNG state
  d <- data.frame(Status = factor(c("A", "B", "A")))
  set.seed(42)
  before <- .Random.seed
  val_rc_call(d, "Status")
  expect_identical(.Random.seed, before)
})

test_that("C04, C13, C20 (VAL-reportcat-10, VAL-reportcat-11 & recommendations): grammar, constant-var warning, clustering & CI disclosures", {
  # n = 1 singular grammar & constant variable wording/guidance
  d1 <- data.frame(g = factor("A", levels = c("A", "B")))
  res1 <- val_rc_call(d1, "g")
  expect_match(val_strip_html(res1$clinicalSummary$content), "from 1 case\\.")
  expect_match(val_strip_html(res1$text$content), "of 1 valid case\\.")
  expect_match(val_strip_html(res1$reportSentences$content), "all observed cases fell in 'A' \\(n = 1 of 1 valid case, 100\\.0%\\)")
  expect_match(.native_notice_text(res1), "only 1 observed category")
  expect_match(val_strip_html(res1$assumptions$content), "Cochran, 1954")
  expect_match(val_strip_html(res1$assumptions$content), "multiple biopsies, blocks, slides, or lesions")
  expect_match(val_strip_html(res1$aboutAnalysis$content), "without confidence intervals")
})

# ==============================================================================
# LIVE REGRESSION TESTS FOR INDEPENDENT-REVIEW FINDINGS (REV-reportcat-01 .. 08)
# ==============================================================================

test_that("C13 (REV-reportcat-01): fractional and sub-0.5 jamovi weights are computed accurately without rounding", {
  # Oracle: exact weighted proportions on c(0.4, 1.4, 2.6) -> 9.1%, 31.8%, 59.1%;
  # and c(0.3, 0.3, 0.4) -> 30.0%, 30.0%, 40.0% without row-filter error
  d1 <- data.frame(grp = factor(c("A", "B", "C"), levels = c("A", "B", "C")))
  attr(d1, "jmv-weights") <- c(0.4, 1.4, 2.6)
  attr(d1, "jmv-weights-name") <- "ipw"
  res1 <- val_rc_call(d1, "grp")
  expect_match(as.character(res1$text$content), "A: n = 0\\.4, 9\\.1% of valid cases\\.")
  expect_match(as.character(res1$text$content), "B: n = 1\\.4, 31\\.8% of valid cases\\.")
  expect_match(as.character(res1$text$content), "C: n = 2\\.6, 59\\.1% of valid cases\\.")

  d2 <- data.frame(grp = factor(c("A", "B", "C"), levels = c("A", "B", "C")))
  attr(d2, "jmv-weights") <- c(0.3, 0.3, 0.4)
  attr(d2, "jmv-weights-name") <- "prob_w"
  res2 <- val_rc_call(d2, "grp")
  expect_match(as.character(res2$text$content), "A: n = 0\\.3, 30\\.0% of valid cases\\.")
  expect_match(as.character(res2$text$content), "B: n = 0\\.3, 30\\.0% of valid cases\\.")
  expect_match(as.character(res2$text$content), "C: n = 0\\.4, 40\\.0% of valid cases\\.")

  # Zero or negative weights rejected cleanly (never blaming row filter)
  d_zero_w <- data.frame(grp = factor(c("A", "B")))
  attr(d_zero_w, "jmv-weights") <- c(0, 0)
  expect_error(val_rc_call(d_zero_w, "grp"), "total weight is zero", ignore.case = TRUE)

  d_neg_w <- data.frame(grp = factor(c("A", "B")))
  attr(d_neg_w, "jmv-weights") <- c(-1, 2)
  expect_error(val_rc_call(d_neg_w, "grp"), "non-negative", ignore.case = TRUE)
})

test_that("C12 (REV-reportcat-02): blank strings '' and whitespace-only values are normalized to missing", {
  # Oracle: matches R/utils.R .rocOutcomeCoding() — blank "" is missing on the R path
  d_all <- data.frame(b = factor(c("", "", "   ")))
  expect_error(val_rc_call(d_all, "b"), "empty or all-missing")

  d_mix <- data.frame(b = factor(c("A", "", "B")))
  res <- val_rc_call(d_mix, "b")
  p <- val_parse_text(res$text$content)[[1]]
  expect_identical(p$missing_n, 1L)
  expect_identical(p$valid_n, 2L)
  expect_identical(p$levels$level, c("A", "B"))
  expect_identical(p$levels$pct, c("50.0%", "50.0%"))
  expect_true(.native_notice_has(res, "INFO", "Blank or whitespace-only strings"))
})

test_that("C12 (REV-reportcat-03): legitimate 'Inf' factor levels are accepted while NaN/-Inf numeric coercion is rejected", {
  # Oracle: 'Inf' (e.g. Inferior/Infiltrating) alone, with numeric codes, or unused must not be rejected;
  # numeric decimal columns trigger continuous-value Statistical Guidance advisory
  r1 <- val_rc_call(data.frame(site = factor(c("0", "1", "Inf"))), "site")
  expect_true(r1$text$visible)
  expect_true(.native_notice_has(r1, "WARNING", "Observed level 'Inf'"))

  r2 <- val_rc_call(data.frame(site = factor(c("Inf", "Inf"))), "site")
  expect_true(r2$text$visible)
  expect_false(.native_notice_has(r2, NULL, "Observed level 'Inf'"))

  r3 <- val_rc_call(data.frame(site = factor(c("1", "2"), levels = c("1", "2", "Inf"))), "site")
  expect_true(r3$text$visible)
  expect_false(.native_notice_has(r3, NULL, "Observed level 'Inf'"))

  expect_error(val_rc_call(data.frame(x = c(1, 2, NaN)), "x"), "Non-finite numeric values")
  expect_error(val_rc_call(data.frame(x = c(1, 2, -Inf)), "x"), "Non-finite numeric values")

  r_dec <- val_rc_call(data.frame(Age = c(45.2, 62.7, 51.0, 73.4)), "Age")
  expect_match(.native_notice_text(r_dec), "numeric decimal values that appear continuous")
})

test_that("C20 (REV-reportcat-04): reportcat.b.R has no unqualified head() or bare NSE desc(n)", {
  src <- readLines(testthat::test_path("../../R/reportcat.b.R"), warn = FALSE)
  expect_false(any(grepl("[^:]\\bhead\\(", src)))
  expect_false(any(grepl("dplyr::desc\\(n\\)", src)))
})

test_that("C01 (REV-reportcat-05): large registry counts (n = 100000) render as plain integers, not 1e+05", {
  d <- data.frame(reg = factor(c(rep("A", 100000L), "B"), levels = c("A", "B")))
  res <- val_rc_call(d, "reg")
  expect_match(as.character(res$text$content), "A: n = 100000,")
  expect_false(grepl("1e\\+05", as.character(res$text$content)))
})

test_that("C18 (REV-reportcat-06): documented default reportcat(data = df) displays welcome screen", {
  d <- data.frame(g = factor(c("A", "B")))
  res <- ClinicoPath::reportcat(data = d, showAbout = TRUE, showSummaries = TRUE)
  expect_true(res$todo$visible)
  expect_true(res$aboutAnalysis$visible)
  expect_false(res$text$visible)
})

test_that("C21 (REV-reportcat-07): Cochran (1954) cited in prose is declared in reportcat.r.yaml and 00refs.yaml", {
  r_yaml <- readLines(testthat::test_path("../../jamovi/reportcat.r.yaml"), warn = FALSE)
  refs_yaml <- readLines(testthat::test_path("../../jamovi/00refs.yaml"), warn = FALSE)
  expect_true(any(grepl("cochran1954", r_yaml, ignore.case = TRUE)))
  expect_true(any(grepl("10\\.2307/3001616", refs_yaml)))
})

test_that("C19 (REV-reportcat-08): fallback tables report ordinal/nominal type, Valid N, count+pct Missing, and Obs/Decl Levels", {
  d <- data.frame(grade = ordered(c("G1", "G2", NA), levels = c("G1", "G2", "G3")))
  priv <- ClinicoPath:::reportcatClass$new(
    options = val_rc_options(vars = "grade"),
    data = d
  )$.__enclos_env__$private
  fb1 <- as.character(priv$.gtExtras_style_fallback_cat(d, "grade"))
  expect_match(fb1, "ordinal", ignore.case = TRUE)
  expect_match(fb1, "Valid N")
  expect_match(fb1, "1 \\(33\\.3%\\)")
  expect_match(fb1, "2 / 3")
  # Release check: column headings must not pair white text (#FFFFFF) with pale #F8F9FA fill
  expect_false(grepl("color:\\s*#FFFFFF[^\"']*background-color:\\s*#F8F9FA", fb1, ignore.case = TRUE))
  expect_match(fb1, "background-color:\\s*#0076BA", ignore.case = TRUE)

  fb2 <- as.character(priv$.create_simple_cat_summary_table(d, "grade"))
  expect_match(fb2, "ordinal", ignore.case = TRUE)
  expect_match(fb2, "Valid N")
  expect_match(fb2, "1 \\(33\\.3%\\)")
  expect_match(fb2, "2 / 3")
})

# ==============================================================================
# LIVE REGRESSION TESTS FOR /check-function-full AUDIT FINDINGS
# ==============================================================================

test_that("Full-audit: integer weights emit top .weights Notice, disclose weighting in clinicalSummary, and align constant-var counts", {
  d <- data.frame(only = factor(c("Pos", "Pos", "Pos")))
  attr(d, "jmv-weights") <- c(10, 10, 10)
  attr(d, "jmv-weights-name") <- "freq_w"

  res <- val_rc_call(d, "only")
  expect_true(".weights" %in% names(res))
  wt_txt <- as.character(res[[".weights"]]$content)
  expect_match(wt_txt, "weighted by 'freq_w'", fixed = TRUE)
  expect_match(wt_txt, "3 rows; total weight 30", fixed = TRUE)
  expect_false(grepl("\n|<[^>]+>", wt_txt))

  cs <- val_strip_html(res$clinicalSummary$content)
  expect_match(cs, "3 rows \\(weighted total 30\\)")

  expect_match(.native_notice_text(res), "3 unweighted valid rows; weighted total 30")

  # Unnamed integer weights also emit .weights Notice cleanly
  d_un <- data.frame(grp = factor(c("A", "B", "C")))
  attr(d_un, "jmv-weights") <- c(2, 3, 5)
  res_un <- val_rc_call(d_un, "grp")
  expect_true(".weights" %in% names(res_un))
  expect_match(as.character(res_un[[".weights"]]$content), "3 rows; total weight 10", fixed = TRUE)
})

test_that("Full-audit: native jmvcore::Notice banners respect priority order, single-line plain text, and zero-notice clean runs", {
  # Clean run produces zero Notice objects
  d_clean <- data.frame(sex = factor(rep(c("Female", "Male"), each = 10)))
  r_clean <- val_rc_call(d_clean, "sex")
  clean_notices <- Filter(function(x) inherits(x, "Notice"), r_clean$.__enclos_env__$private$.items)
  expect_length(clean_notices, 0L)

  # Combined warnings trigger priority-ordered, single-line plain-text Notices
  d_warn <- data.frame(
    allna = factor(rep(NA_character_, 10), levels = c("X", "Y")),
    dec = c(1.1, 2.2, 3.3, 4.4, 5.5, 6.6, 7.7, 8.8, 9.9, 10.1),
    hm = factor(c("A", "A", "B", rep(NA, 7))),
    blk = factor(c("P", "Q", "", "P", "Q", "P", "Q", "P", "Q", "P"))
  )
  attr(d_warn, "jmv-weights") <- rep(2, 10)
  attr(d_warn, "jmv-weights-name") <- "w_col"
  r_warn <- val_rc_call(d_warn, c("allna", "dec", "hm", "blk"))

  expected_order <- c("excludedVars", "continuousDecimals", "highMissing", "sparseCategories", ".weights", "blankRecoded")
  expect_identical(names(r_warn)[seq_along(expected_order)], expected_order)
  for (nm in expected_order) {
    txt <- as.character(r_warn[[nm]]$content)
    expect_true(nzchar(txt), label = nm)
    expect_false(grepl("[\r\n]", txt), label = nm)
    expect_false(grepl("<[^>]+>|&lt;|&gt;", txt), label = nm)
    expect_false(grepl("\\{[A-Za-z0-9_]+\\}", txt), label = nm)
  }

  # Reused R6 instance does not duplicate dynamic notices across runs
  a <- ClinicoPath:::reportcatClass$new(
    options = val_rc_options(vars = c("allna", "hm")),
    data = d_warn
  )
  old_cache <- getOption("sass.cache")
  options(sass.cache = FALSE)
  on.exit(options(sass.cache = old_cache), add = TRUE)
  a$run()
  n1 <- names(a$results)
  a$run()
  expect_identical(names(a$results), n1)
  expect_identical(sum(names(a$results) == "excludedVars"), 1L)
})

test_that("Full-audit: schema cleanup, no Html warning panel, no dead .fmtPercent helper, and zero <<-", {
  src <- readLines(testthat::test_path("../../R/reportcat.b.R"), warn = FALSE)
  expect_false(any(grepl("\\.fmtPercent\\s*=", src)))
  expect_false(any(grepl("<<-", src, fixed = TRUE)))
  r_yaml <- readLines(testthat::test_path("../../jamovi/reportcat.r.yaml"), warn = FALSE)
  # data warnings are native banners (always on top); the Html panel that repeated them is gone
  expect_false(any(grepl("name:\\s*dataWarnings", r_yaml)))
})

test_that("Review refactor: extracted .describeVariable() and .buildNotices() handle fallback notice cleanly", {
  d <- data.frame(grade = ordered(c("G1", "G2", "G2"), levels = c("G1", "G2", "G3")))
  priv <- ClinicoPath:::reportcatClass$new(
    options = val_rc_options(vars = "grade"),
    data = d
  )$.__enclos_env__$private
  wt <- priv$.computeWeights(d)

  s <- priv$.describeVariable("grade", d, wt)
  expect_match(s, "<strong>grade</strong> has 3 rows and 3 levels\\.")
  expect_match(s, "1 of these levels has no observations\\.")
  expect_match(s, "G1: n = 1, 33\\.3% of valid cases\\.")

  notices <- priv$.buildNotices(
    empty_vars = character(0),
    kept_blank_vars = character(0),
    kept_inf_vars = character(0),
    misuse = list(decimal_vars = character(0), high_missing_vars = character(0),
                  max_missing_rate = 0, sparse_vars = "grade",
                  many_levels = integer(0), constant_notes = character(0)),
    fallback_reason = "simulated\nline break",
    table_unavailable = FALSE,
    wt = list(weighted = TRUE, is_int = TRUE, total = 30, name = "freq_w"),
    raw_n = 3L
  )
  nms <- vapply(notices, `[[`, character(1), "name")
  expect_identical(nms, c("sparseCategories", "summaryTableFallback", ".weights"))
  fb_txt <- notices[[2]]$content
  expect_match(fb_txt, "simulated line break", fixed = TRUE)
  expect_false(grepl("[\r\n]|\\{[A-Za-z0-9_]+\\}|<[^>]+>", fb_txt))
})

test_that("Release review: A -> B protobuf restore matches fresh B byte-for-byte with zero stale notices", {
  local_jamovi_protobuf()
  d <- ClinicoPath::reportcat_test

  run_once <- function(vars) {
    a <- ClinicoPath:::reportcatClass$new(
      options = val_rc_options(vars = vars),
      data = d
    )
    a$run()
    a$results
  }

  old_cache <- getOption("sass.cache")
  options(sass.cache = FALSE)
  on.exit(options(sass.cache = old_cache), add = TRUE)

  res_a <- run_once(c("sex", "genetic_marker", "diagnosis_rare", "future_test"))
  pb_a <- res_a$asProtoBuf()

  a_b <- ClinicoPath:::reportcatClass$new(
    options = val_rc_options(vars = "sex"),
    data = d
  )
  a_b$init()
  a_b$results$fromProtoBuf(pb_a, list(), list())
  a_b$run()
  res_ab <- a_b$results
  res_fresh <- run_once("sex")

  expect_identical(names(res_ab), names(res_fresh))
  expect_identical(res_ab$frequencies$asDF, res_fresh$frequencies$asDF)
  for (nm in c("todo", "clinicalSummary", "aboutAnalysis", "assumptions",
               "text", "text1", "reportSentences")) {
    expect_identical(isTRUE(res_ab[[nm]]$visible), isTRUE(res_fresh[[nm]]$visible), label = nm)
    expect_identical(as.character(res_ab[[nm]]$content), as.character(res_fresh[[nm]]$content), label = nm)
  }
})

# ==============================================================================
# LIVE REGRESSION TESTS FOR SECURITY AUDIT FINDINGS (#1 G1 & #2 Category I)
# ==============================================================================

test_that("Security #1 (G1): .sourcifyOption() escapes column-name payloads, drops undeclared options and list values", {
  df <- data.frame(sex = factor(c("F", "M")), grade = factor(c("G1", "G2")))

  # 1. Poisoned CSV column names (code break, quotes, trailing backslash, newline)
  payloads <- list(
    single_stmt = 'sex); stop("CANARY"); list(a = 1',
    quote_break = 'sex", vars = {stop("CANARY"); "sex',
    backslash   = "sex\\",
    newline     = "sex\nfoo",
    multi_vec   = c("sex", 'grade"); stop("CANARY"); c("a')
  )
  for (nm in names(payloads)) {
    val <- payloads[[nm]]
    opts <- ClinicoPath:::reportcatOptions$new(vars = NULL)
    an <- ClinicoPath:::reportcatClass$new(options = opts, data = df)
    o <- an$options$option("vars")
    o$value <- val
    src <- an$asSource()
    parsed <- parse(text = src)
    expect_length(parsed, 1L)
    ex <- parsed[[1]]
    expect_identical(sort(names(ex)[-1]), c("data", "vars"), label = nm)
    if (length(val) == 1L) {
      expect_identical(ex$vars, val, label = nm)
    } else {
      expect_true(is.call(ex$vars) && identical(ex$vars[[1]], as.symbol("c")), label = nm)
      expect_identical(vapply(as.list(ex$vars)[-1], identity, character(1)), val, label = nm)
    }
  }

  # 2. Undeclared option name injected from a crafted .omv/.omt is dropped
  opts_u <- ClinicoPath:::reportcatOptions$new(vars = "sex")
  an_u <- ClinicoPath:::reportcatClass$new(options = opts_u, data = df)
  an_u$options$.addOption(jmvcore:::Option$new('vars = "sex"); stop("CANARY") #', 1))
  src_u <- an_u$asSource()
  parsed_u <- parse(text = src_u)
  expect_length(parsed_u, 1L)
  expect_identical(sort(names(parsed_u[[1]])[-1]), c("data", "vars"))
  expect_identical(parsed_u[[1]]$vars, "sex")

  # 3. List value injected into vars (via OptionVariables active binding or raw protobuf private$.value)
  opts_l <- ClinicoPath:::reportcatOptions$new(vars = NULL)
  an_l <- ClinicoPath:::reportcatClass$new(options = opts_l, data = df)
  o_l <- an_l$options$option("vars")
  o_l$.__enclos_env__$private$.value <- list('a"b' = 'x", vars = {stop("CANARY"); "y')
  src_l <- an_l$asSource()
  parsed_l <- parse(text = src_l)
  expect_length(parsed_l, 1L)
  expect_identical(names(parsed_l[[1]])[-1], "data")

  # 4. Standard single & multi-variable syntax stays clean and valid
  opts_ok <- ClinicoPath:::reportcatOptions$new(vars = c("sex", "grade"))
  an_ok <- ClinicoPath:::reportcatClass$new(options = opts_ok, data = df)
  ex_ok <- parse(text = an_ok$asSource())[[1]]
  expect_identical(names(ex_ok)[-1], c("data", "vars"))
})

test_that("Security #2 (Category I): direct R6 .run() rejects missing column names and non-character vars cleanly", {
  df <- data.frame(sex = factor(c("F", "M")))

  opts_miss <- ClinicoPath:::reportcatOptions$new(vars = "nonexistent_col")
  a_miss <- ClinicoPath:::reportcatClass$new(options = opts_miss, data = df)
  expect_error(a_miss$.__enclos_env__$private$.run(), "not found in the dataset")

  opts_bad <- ClinicoPath:::reportcatOptions$new(vars = "sex")
  a_bad <- ClinicoPath:::reportcatClass$new(options = opts_bad, data = df)
  o_bad <- a_bad$options$option("vars")
  o_bad$.__enclos_env__$private$.value <- 123
  expect_error(a_bad$.__enclos_env__$private$.run(), "non-missing character strings")
})

test_that("Fix-function: 0-row welcome, tibble input, NA weights, zero valid weight, and 50-level SVG bounds", {
  # 0-row, >=1-col data.frame with vars = NULL shows welcome panel cleanly
  r_0w <- ClinicoPath::reportcat(data = data.frame(g = factor(character(0))), showAbout = TRUE)
  expect_true(r_0w$todo$visible)
  expect_true(r_0w$aboutAnalysis$visible)
  expect_false(r_0w$text$visible)

  # tibble input works identically to base data.frame
  if (requireNamespace("tibble", quietly = TRUE)) {
    tb <- tibble::tibble(
      g = factor(c("A", "B", "A", NA)),
      ord = ordered(c("L", "M", "H", "M"), levels = c("L", "M", "H"))
    )
    r_tb <- val_rc_call(tb, c("g", "ord"))
    expect_true(r_tb$text$visible)
    expect_false(grepl("could not be produced", as.character(r_tb$text1$content), fixed = TRUE))
  }

  # NA weights mixed with positive weights compute weighted totals over positive weights
  d_naw <- data.frame(g = factor(c("A", "B", "A")))
  attr(d_naw, "jmv-weights") <- c(NA, 2, 3)
  attr(d_naw, "jmv-weights-name") <- "w_na"
  r_naw <- val_rc_call(d_naw, "g")
  expect_match(as.character(r_naw[[".weights"]]$content), "total weight 5", fixed = TRUE)
  expect_match(as.character(r_naw$text$content), "A: n = 3, 60\\.0% of valid cases\\.")
  expect_match(as.character(r_naw$text$content), "B: n = 2, 40\\.0% of valid cases\\.")

  # All positive weight on NA rows (zero valid weight) rejected cleanly
  d_zw <- data.frame(g = factor(c("A", NA)))
  attr(d_zw, "jmv-weights") <- c(0, 5)
  expect_error(val_rc_call(d_zw, "g"), "empty or all-missing")

  # 50-level SVG stays within viewBox width 141.73
  if (requireNamespace("xml2", quietly = TRUE)) {
    d_50 <- data.frame(hi = factor(paste0("Cat_", sprintf("%02d", 1:50))))
    r_50 <- val_rc_call(d_50, "hi")
    doc50 <- xml2::read_html(paste0("<!DOCTYPE html><html><body>", as.character(r_50$text1$content), "</body></html>"))
    rects50 <- xml2::xml_find_all(doc50, "//td[@headers='value']//*[local-name()='rect']")
    xs50 <- as.numeric(xml2::xml_attr(rects50, "x"))
    ws50 <- as.numeric(xml2::xml_attr(rects50, "width"))
    expect_length(rects50, 50L)
    expect_lte(max(xs50 + ws50), 141.78)
  }
})
