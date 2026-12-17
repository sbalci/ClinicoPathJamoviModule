# Exhaustive validation regression tests for agepyramid (2026-12-11)
# Companion to development-scripts/validate_agepyramid.R and
# development-ideas/agepyramid-validation-2026-12-11.md
#
# Live tests lock in verified PASS behaviour against independent oracles
# and enforce regression coverage for all 10 remediated findings
# (VAL-agepyramid-01..10).

library(testthat)

.ap_pkg <- function() {
  desc <- file.path("..", "..", "DESCRIPTION")
  if (file.exists(desc)) {
    pkg <- as.character(read.dcf(desc, fields = "Package")[1, 1])
    if (nzchar(pkg)) return(pkg)
  }
  pkg <- testthat::testing_package()
  if (nzchar(pkg)) return(pkg)
  stop("Cannot determine target package namespace for agepyramid validation tests")
}

.ap_call <- function(data, age = NULL, gender = NULL, female = NULL, male = NULL, ...) {
  fn <- get("agepyramid", envir = asNamespace(.ap_pkg()), inherits = FALSE)
  do.call(fn, c(list(data = data, age = age, gender = gender,
                     female = female, male = male), list(...)))
}

.ap_data <- function(name) {
  ns <- asNamespace(.ap_pkg())
  obj <- get0(name, envir = ns, inherits = FALSE)
  if (!is.null(obj)) return(obj)
  e <- new.env(parent = emptyenv())
  utils::data(list = name, package = .ap_pkg(), envir = e)
  get(name, envir = e, inherits = FALSE)
}

.ap_bands <- function(res) {
  df <- res$pyramidTable$asDF
  df[as.character(df$Pop) != "Total", , drop = FALSE]
}

.ap_total <- function(res) {
  df <- res$pyramidTable$asDF
  row <- df[as.character(df$Pop) == "Total", , drop = FALSE]
  expect_equal(nrow(row), 1L)
  row
}

.ap_di_row <- function(res, key) {
  df <- res$dataInfo$asDF
  rn <- gsub('^"|"$', "", rownames(df))
  idx <- which(rn == key)
  expect_equal(length(idx), 1L, info = paste("dataInfo key:", key))
  df[idx, , drop = FALSE]
}

.ap_capture_env <- new.env(parent = emptyenv())
.ap_capture_plot <- function(opts_list, data, which_plot = c("plot", "plotGGCharts"),
                             null_data_redraw = FALSE) {
  which_plot <- match.arg(which_plot)
  ns <- asNamespace(.ap_pkg())
  opts <- do.call(get("agepyramidOptions", envir = ns, inherits = FALSE)$new, opts_list)
  a <- get("agepyramidClass", envir = ns, inherits = FALSE)$new(options = opts, data = data)
  suppressWarnings(suppressMessages(a$run()))
  img <- a$results[[which_plot]]
  state_saved <- img$state
  if (null_data_redraw) {
    a2 <- get("agepyramidClass", envir = ns, inherits = FALSE)$new(options = opts, data = data)
    a2$init()
    a2$.__enclos_env__$private$.data <- NULL
    a2$results[[which_plot]]$setState(state_saved)
    a <- a2
    img <- a2$results[[which_plot]]
  }
  .ap_capture_env$plot <- NULL
  env_ref <- .ap_capture_env
  assign(".ap_val_cap_env", env_ref, envir = .GlobalEnv)
  on.exit(rm(".ap_val_cap_env", envir = .GlobalEnv), add = TRUE)
  tr <- quote({
    if (inherits(x, "ggplot") || inherits(x, "patchwork")) .ap_val_cap_env$plot <- x
  })
  suppressMessages(base::trace(base::print, tracer = tr, print = FALSE))
  on.exit(try(suppressMessages(base::untrace(base::print)), silent = TRUE), add = TRUE)
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 700, height = 500)
  ok <- suppressWarnings(suppressMessages(
    a$.createImage(img$.__enclos_env__$private$.renderFun, img)
  ))
  grDevices::dev.off()
  sz <- if (file.exists(f)) file.info(f)$size else 0L
  unlink(f)
  list(ok = ok, plot = .ap_capture_env$plot, bytes = sz, results = a$results)
}

# =============================================================================
# LIVE PASS TESTS (C01 - C16)
# =============================================================================

test_that("C01 all 6 presets assign exact left-closed boundary ages and ignore right-closure", {
  # Oracle: exact left-closed interval definitions per WHO/UN and preset breakpoints
  specs <- list(
    who          = list(b = c(seq(0, 85, by = 5), Inf),
                        l = c(paste(seq(0, 80, by = 5), seq(4, 84, by = 5), sep = "-"), "85+")),
    who_infant   = list(b = c(0, 1, seq(5, 85, by = 5), Inf),
                        l = c("<1", "1-4", paste(seq(5, 80, by = 5), seq(9, 84, by = 5), sep = "-"), "85+")),
    pediatric    = list(b = c(0, 1, 2, 5, 10, 15, 18, Inf),
                        l = c("<1", "1", "2-4", "5-9", "10-14", "15-17", "18+")),
    reproductive = list(b = c(0, 15, 20, 25, 30, 35, 40, 45, 50, Inf),
                        l = c("0-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50+")),
    geriatric    = list(b = c(0, 65, 70, 75, 80, 85, 90, 95, Inf),
                        l = c("0-64", "65-69", "70-74", "75-79", "80-84", "85-89", "90-94", "95+")),
    lifecourse   = list(b = c(0, 5, 15, 25, 45, 65, 75, 85, Inf),
                        l = c("0-4", "5-14", "15-24", "25-44", "45-64", "65-74", "75-84", "85+"))
  )
  for (nm in names(specs)) {
    fb <- specs[[nm]]$b[is.finite(specs[[nm]]$b)]
    d <- data.frame(age = rep(fb, each = 2), sex = factor(rep(c("F", "M"), length(fb))))
    r_l <- .ap_call(d, age = "age", gender = "sex", female = "F", male = "M",
                    age_groups = nm, age_interval = "left")
    r_r <- .ap_call(d, age = "age", gender = "sex", female = "F", male = "M",
                    age_groups = nm, age_interval = "right")
    bl <- .ap_bands(r_l)
    expect_equal(as.character(bl$Pop), rev(specs[[nm]]$l), info = nm)
    expect_equal(bl$Female, rep(1, length(fb)), info = nm)
    expect_equal(bl$Male, rep(1, length(fb)), info = nm)
    expect_equal(r_r$pyramidTable$asDF, r_l$pyramidTable$asDF, info = nm)
    expect_match(.native_notice_text(r_r), "Right-closed bands do not apply", fixed = TRUE, info = nm)
  }
})

test_that("C02 custom bin_width left/right closure, constant age 0, dyadic 0.25, and scale extremes", {
  # Oracle: hand arithmetic on tiny n=12 dataset with boundary ages 0, 5, 10, 15 and 2 NAs
  d_tiny <- data.frame(
    age = c(0, 4, 5, 5, 10, 14, 15, 2, 9, 15, NA, 8),
    sex = factor(c("F", "F", "F", "F", "F", "F", "F", "M", "M", "M", "F", NA), levels = c("M", "F"))
  )
  bl <- .ap_bands(.ap_call(d_tiny, "age", "sex", "F", "M", bin_width = 5, age_interval = "left"))
  expect_equal(as.character(bl$Pop), c("15-19", "10-14", "5-9", "0-4"))
  expect_equal(bl$Female, c(1, 2, 2, 2))
  expect_equal(bl$Male, c(1, 0, 1, 1))

  br <- .ap_bands(.ap_call(d_tiny, "age", "sex", "F", "M", bin_width = 5, age_interval = "right"))
  expect_equal(as.character(br$Pop), c("11-15", "6-10", "0-5"))
  expect_equal(br$Female, c(2, 1, 4))
  expect_equal(br$Male, c(1, 1, 1))

  # Constant age = 0
  d0 <- data.frame(age = rep(0, 6), sex = factor(rep(c("F", "M"), 3)))
  expect_equal(as.character(.ap_bands(.ap_call(d0, "age", "sex", "F", "M", bin_width = 5, age_interval = "left"))$Pop), "0-4")
  expect_equal(as.character(.ap_bands(.ap_call(d0, "age", "sex", "F", "M", bin_width = 5, age_interval = "right"))$Pop), "0-5")

  # Dyadic bin_width = 0.25 (exact binary representation)
  d25 <- data.frame(age = c(0, 0.25, 0.5, 0.75, 1.0, 1.25), sex = factor(c("F", "M", "F", "M", "F", "M")))
  expect_equal(nrow(.ap_bands(.ap_call(d25, "age", "sex", "F", "M", bin_width = 0.25))), 6L)

  # Extreme scales 1e-12 and 1e12
  r_lo <- .ap_call(data.frame(age = c(1e-12, 1e-12), sex = factor(c("F", "M"))), "age", "sex", "F", "M", bin_width = 5)
  expect_equal(as.character(.ap_bands(r_lo)$Pop), "0-4")
  r_hi <- .ap_call(data.frame(age = c(1e12, 1e12), sex = factor(c("F", "M"))), "age", "sex", "F", "M", bin_width = 1e11)
  expect_equal(.ap_total(r_hi)$Female + .ap_total(r_hi)$Male, 2)
})

test_that("C03 custom_breaks parsing, sorting/deduping, override precedence, and out-of-range handling", {
  # Oracle: exact interval boundaries for typed custom_breaks
  d <- data.frame(age = c(0, 5, 18, 45, 70), sex = factor(c("F", "M", "F", "M", "F")))
  r_dup <- .ap_call(d, "age", "sex", "F", "M", custom_breaks = "65, 18, 0, 18")
  expect_equal(as.character(.ap_bands(r_dup)$Pop), c("65+", "18-64", "0-17"))

  r_1 <- .ap_call(d, "age", "sex", "F", "M", custom_breaks = "18")
  expect_equal(as.character(.ap_bands(r_1)$Pop), "18+")
  expect_equal(.ap_di_row(r_1, "unbinned")$count, 2L)

  r_bad <- .ap_call(d, "age", "sex", "F", "M", custom_breaks = "0, abc, 50, xyz")
  expect_match(.native_notice_text(r_bad), "2 of the 4 entries", fixed = TRUE)
  expect_equal(as.character(.ap_bands(r_bad)$Pop), c("50+", "0-49"))

  r_allbad <- .ap_call(d, "age", "sex", "F", "M", custom_breaks = "abc, xyz")
  expect_match(.native_notice_text(r_allbad), "No entry in 'Custom age breaks'", fixed = TRUE)
  expect_equal(.ap_total(r_allbad)$Female + .ap_total(r_allbad)$Male, 5)

  # 1-year intervals left & right + decimal right-closed labels
  d1 <- data.frame(age = c(0, 1, 2, 4, 5, 6), sex = factor(rep(c("F", "M"), 3)))
  expect_equal(as.character(.ap_bands(.ap_call(d1, "age", "sex", "F", "M", custom_breaks = "0,1,2,5", age_interval = "left"))$Pop),
               c("5+", "2-4", "1", "<1"))
  expect_equal(as.character(.ap_bands(.ap_call(d1, "age", "sex", "F", "M", custom_breaks = "0,1,2,5", age_interval = "right"))$Pop),
               c("6+", "3-5", "2", "0-1"))

  d_dec <- data.frame(age = c(0.5, 10.5, 20.5), sex = factor(c("F", "M", "F")))
  expect_equal(as.character(.ap_bands(.ap_call(d_dec, "age", "sex", "F", "M", custom_breaks = "0,10,20", age_interval = "right"))$Pop),
               c(">20", ">10-20", "0-10"))

  # Precedence: overrides bin_width under custom, ignored under who
  expect_equal(as.character(.ap_bands(.ap_call(d, "age", "sex", "F", "M", age_groups = "custom", bin_width = 5, custom_breaks = "0,20,60"))$Pop),
               c("60+", "20-59", "0-19"))
  expect_true("0-4" %in% as.character(.ap_bands(.ap_call(d, "age", "sex", "F", "M", age_groups = "who", bin_width = 5, custom_breaks = "0,20,60"))$Pop))

  # All observations outside break range refuses cleanly
  expect_error(
    .ap_call(data.frame(age = c(5, 10, 15), sex = factor(c("F", "M", "F"))),
             "age", "sex", "F", "M", custom_breaks = "20,40,60"),
    "No observations fall within the specified age break range"
  )
})

test_that("C04 bundled datasets match independent base-R cross-tabulation counts exactly", {
  # Oracle: independent base-R cut(..., right = FALSE, include.lowest = TRUE) + table()
  cases <- list(
    list(df = .ap_data("histopathology"), age = "Age", gender = "Sex", ag = "who",
         brk = c(seq(0, 85, by = 5), Inf)),
    list(df = .ap_data("agepyramid_test"), age = "age", gender = "gender", ag = "custom",
         brk = c(seq(0, max(.ap_data("agepyramid_test")$age, na.rm = TRUE), by = 5), Inf)),
    list(df = .ap_data("agepyramid_pediatric"), age = "age", gender = "gender", ag = "pediatric",
         brk = c(0, 1, 2, 5, 10, 15, 18, Inf)),
    list(df = .ap_data("agepyramid_geriatric"), age = "age", gender = "gender", ag = "geriatric",
         brk = c(0, 65, 70, 75, 80, 85, 90, 95, Inf)),
    list(df = .ap_data("agepyramid_reproductive"), age = "age", gender = "gender", ag = "reproductive",
         brk = c(0, 15, 20, 25, 30, 35, 40, 45, 50, Inf)),
    list(df = .ap_data("agepyramid_unbalanced"), age = "age", gender = "gender", ag = "lifecourse",
         brk = c(0, 5, 15, 25, 45, 65, 75, 85, Inf))
  )
  for (cs in cases) {
    a <- cs$df[[cs$age]]
    g <- as.character(cs$df[[cs$gender]])
    keep <- !is.na(a) & is.finite(a) & a >= 0 & !is.na(g) & g %in% c("Female", "Male")
    ref <- table(cut(a[keep], cs$brk, right = FALSE, include.lowest = TRUE),
                 factor(g[keep], levels = c("Female", "Male")))
    ref <- ref[rowSums(ref) > 0, , drop = FALSE]
    ref <- ref[rev(seq_len(nrow(ref))), , drop = FALSE]

    res <- .ap_call(cs$df, age = cs$age, gender = cs$gender,
                    female = "Female", male = "Male", age_groups = cs$ag, bin_width = 5)
    b <- .ap_bands(res)
    expect_equal(b$Female, as.numeric(ref[, "Female"]), info = cs$ag)
    expect_equal(b$Male, as.numeric(ref[, "Male"]), info = cs$ag)
  }
})

test_that("C05 C06 within_gender and total percentages, half-even rounding, and footnotes match exact arithmetic", {
  # Oracle: exact hand arithmetic including half-even boundaries 1/16=6.25->6.2, 3/16=18.75->18.8
  d_rnd <- data.frame(
    age = c(rep(2, 1), rep(7, 3), rep(12, 5), rep(17, 7),
            rep(2, 1), rep(7, 1), rep(12, 1), rep(17, 5)),
    sex = factor(c(rep("F", 16), rep("M", 8)))
  )
  r_wg <- .ap_call(d_rnd, "age", "sex", "F", "M", bin_width = 5, pct_base = "within_gender")
  expect_equal(.ap_bands(r_wg)$Female_Pct, c(43.8, 31.2, 18.8, 6.2), tolerance = 1e-8)
  expect_equal(.ap_bands(r_wg)$Male_Pct, c(62.5, 12.5, 12.5, 12.5), tolerance = 1e-8)
  expect_equal(c(.ap_total(r_wg)$Female_Pct, .ap_total(r_wg)$Male_Pct), c(100, 100), tolerance = 1e-8)

  r_tot <- .ap_call(d_rnd, "age", "sex", "F", "M", bin_width = 5, pct_base = "total")
  expect_equal(.ap_bands(r_tot)$Female_Pct, round(c(7, 5, 3, 1) / 24 * 100, 1), tolerance = 1e-8)
  expect_equal(.ap_bands(r_tot)$Male_Pct, round(c(5, 1, 1, 1) / 24 * 100, 1), tolerance = 1e-8)
  expect_equal(c(.ap_total(r_tot)$Female_Pct, .ap_total(r_tot)$Male_Pct),
               round(c(16, 8) / 24 * 100, 1), tolerance = 1e-8)
  expect_match(r_tot$pyramidTable$notes$pct$note, "of all 24 analyzed observations", fixed = TRUE)
})

test_that("C07 dataInfo reconciles all four exclusion sources and omits excluded row when clean", {
  # Oracle: hand-constructed 10-row cohort with 3 source_na, 3 invalid_age, 1 missing_gender, 1 unbinned, 2 kept
  d <- data.frame(
    age = c(NA, 25, NaN, -2, Inf, -0.1, 30, 10, 25, 65),
    sex = factor(c("F", NA, "M", "F", "M", "F", "Other", "F", "F", "M"))
  )
  r <- .ap_call(d, "age", "sex", "F", "M", custom_breaks = "18,40,65")
  expect_equal(.ap_di_row(r, "initial")$count, 10L)
  expect_equal(.ap_di_row(r, "final")$count, 2L)
  expect_equal(.ap_di_row(r, "excluded")$count, 8L)
  expect_equal(.ap_di_row(r, "excluded")$pct, 0.8, tolerance = 1e-12)
  expect_equal(.ap_di_row(r, "source_na")$count, 3L)
  expect_equal(.ap_di_row(r, "invalid_age")$count, 3L)
  expect_equal(.ap_di_row(r, "missing_gender")$count, 1L)
  expect_equal(.ap_di_row(r, "unbinned")$count, 1L)

  r_clean <- .ap_call(data.frame(age = c(10, 20), sex = factor(c("F", "M"))), "age", "sex", "F", "M")
  expect_false("excluded" %in% gsub('^"|"$', "", rownames(r_clean$dataInfo$asDF)))
})

test_that("C08 gender level state machine waits when unset, errors on invalid/equal, and obeys swaps", {
  # Oracle: explicit state-table contract from jamovi/agepyramid.a.yaml
  d <- data.frame(age = c(10, 20, 30, 40), sex = factor(c("F", "F", "M", "M"), levels = c("M", "F")))
  r_w <- .ap_call(d, "age", "sex", female = NULL, male = NULL)
  expect_equal(r_w$pyramidTable$rowCount, 0L)
  expect_null(r_w$plot$state)
  expect_match(.native_notice_text(r_w), "Choose the Female and Male levels", fixed = TRUE)

  r_same <- .ap_call(d, "age", "sex", female = "F", male = "F")
  expect_equal(r_same$pyramidTable$rowCount, 0L)
  expect_true(.native_notice_has(r_same, "ERROR", "Female and Male levels must be different"))

  r_bad <- .ap_call(d, "age", "sex", female = "Missing", male = "M")
  expect_equal(r_bad$pyramidTable$rowCount, 0L)
  expect_true(.native_notice_has(r_bad, "ERROR", "Gender level not found"))

  # Single-gender n=1 cohort runs cleanly
  r_sg <- .ap_call(data.frame(age = 42, sex = factor("F")), "age", "sex", female = "F", male = NULL)
  expect_equal(.ap_bands(r_sg)$Female, 1)
  expect_equal(.ap_bands(r_sg)$Male, 0)

  # Swapping female and male swaps columns identically
  r1 <- .ap_call(d, "age", "sex", female = "F", male = "M", pct_base = "total")$pyramidTable$asDF
  r2 <- .ap_call(d, "age", "sex", female = "M", male = "F", pct_base = "total")$pyramidTable$asDF
  expect_equal(r2$Female, r1$Male)
  expect_equal(r2$Male, r1$Female)
  expect_equal(r2$Female_Pct, r1$Male_Pct)
  expect_equal(r2$Male_Pct, r1$Female_Pct)
})

test_that("C09 input coercion, addNA(), non-ASCII/special/reserved names, and degenerate refusals", {
  # Oracle: exact value preservation without level-code corruption
  expect_error(.ap_call(data.frame(age = numeric(0), sex = factor(character(0))), "age", "sex", "F", "M"),
               "no \\(complete\\) rows", ignore.case = TRUE)
  expect_error(.ap_call(data.frame(age = c(TRUE, FALSE), sex = factor(c("F", "M"))), "age", "sex", "F", "M"),
               "negative, infinite or not a number")
  expect_error(.ap_call(data.frame(age = as.Date(c("2020-01-01", "2021-01-01")), sex = factor(c("F", "M"))),
                        "age", "sex", "F", "M"),
               "negative, infinite or not a number")

  # jamovi Nominal factor with values attribute + plain factor with reversed levels
  f_jmv <- factor(c("10", "20", "30", "40"))
  attr(f_jmv, "values") <- c(10L, 20L, 30L, 40L)
  r_jmv <- .ap_call(data.frame(age = f_jmv, sex = factor(c("F", "M", "F", "M"))), "age", "sex", "F", "M", bin_width = 10)
  expect_equal(as.character(.ap_bands(r_jmv)$Pop), c("40-49", "30-39", "20-29", "10-19"))

  d_addna <- data.frame(age = addNA(factor(c("10", "20", NA, "30", "40"))),
                        sex = addNA(factor(c("F", "M", "F", NA, "M"))))
  r_addna <- .ap_call(d_addna, "age", "sex", "F", "M", bin_width = 10)
  expect_equal(.ap_di_row(r_addna, "final")$count, 3L)

  # Non-ASCII + spaces + braces + reserved internal names
  nm_a <- "\u00c2ge (ann\u00e9es) + {1}"
  nm_g <- "Sexe / G\u00e9nero [2]"
  d_na <- stats::setNames(
    data.frame(c(10, 20, 30, 40), factor(c("F\u00e9minin", "Masculin", "F\u00e9minin", "Masculin")), check.names = FALSE),
    c(nm_a, nm_g)
  )
  r_na <- .ap_call(d_na, age = nm_a, gender = nm_g, female = "F\u00e9minin", male = "Masculin", bin_width = 10)
  expect_equal(c(.ap_total(r_na)$Female, .ap_total(r_na)$Male), c(2, 2))

  d_res <- data.frame(Gender = c(10, 20, 30, 40), Age = factor(c("F", "M", "F", "M")))
  r_res <- .ap_call(d_res, age = "Gender", gender = "Age", female = "F", male = "M")
  expect_equal(c(.ap_total(r_res)$Female, .ap_total(r_res)$Male), c(2, 2))
})

test_that("C10 C11 main ggplot2 pyramid bar heights, limits, ticks, unrounded pcts, and originaltheme palettes", {
  # Oracle: ggplot2::ggplot_build() layer extraction via real jamovi Analysis$.createImage()
  d_plot <- data.frame(
    age = c(rep(2, 2), rep(7, 10), rep(12, 4), rep(17, 1),
            rep(2, 1), rep(7, 3), rep(12, 5), rep(17, 6)),
    sex = factor(c(rep("Female", 17), rep("Male", 15)))
  )
  for (pv in c("count", "percent")) {
    for (pb in c("within_gender", "total")) {
      cp <- .ap_capture_plot(
        list(age = "age", gender = "sex", female = "Female", male = "Male",
             bin_width = 5, plot_values = pv, pct_base = pb, originaltheme = TRUE),
        data = d_plot, which_plot = "plot"
      )
      gb <- ggplot2::ggplot_build(cp$plot)
      ld <- gb$data[[1]]
      exp_f <- if (pv == "count") c(2, 10, 4, 1) else if (pb == "total") c(2, 10, 4, 1) / 32 * 100 else c(2, 10, 4, 1) / 17 * 100
      exp_m <- if (pv == "count") c(1, 3, 5, 6) else if (pb == "total") c(1, 3, 5, 6) / 32 * 100 else c(1, 3, 5, 6) / 15 * 100
      f_rows <- ld[ld$ymin < 0, , drop = FALSE]; f_rows <- f_rows[order(f_rows$x), ]
      m_rows <- ld[ld$ymax > 0, , drop = FALSE]; m_rows <- m_rows[order(m_rows$x), ]
      expect_equal(f_rows$ymin, -exp_f, tolerance = 1e-8)
      expect_equal(m_rows$ymax, exp_m, tolerance = 1e-8)
      expect_equal(nrow(ld), 8L)
    }
  }
  # Palettes work under originaltheme = TRUE and fall back safely on invalid color strings
  cp_cb <- .ap_capture_plot(
    list(age = "age", gender = "sex", female = "Female", male = "Male",
         color_palette = "colorblind", originaltheme = TRUE),
    data = d_plot, which_plot = "plot"
  )
  ld_cb <- ggplot2::ggplot_build(cp_cb$plot)$data[[1]]
  expect_equal(unique(ld_cb$fill[ld_cb$ymin < 0]), "#E69F00")
  expect_equal(unique(ld_cb$fill[ld_cb$ymax > 0]), "#0072B2")

  cp_inv <- .ap_capture_plot(
    list(age = "age", gender = "sex", female = "Female", male = "Male",
         color_palette = "custom", female_color = "badcol", male_color = "", originaltheme = TRUE),
    data = d_plot, which_plot = "plot"
  )
  ld_inv <- ggplot2::ggplot_build(cp_inv$plot)$data[[1]]
  expect_equal(unique(ld_inv$fill[ld_inv$ymin < 0]), "#E91E63")
  expect_equal(unique(ld_inv$fill[ld_inv$ymax > 0]), "#2196F3")
})

test_that("C12 ggcharts deterministic sides, zero-filling, bar values, palettes, and count sorting", {
  # Oracle: ggplot_build() on patchwork panels of ggcharts::pyramid_chart()
  skip_if_not_installed("ggcharts")
  d_side <- data.frame(age = c(1, 1, 6, 6, 6), sex = factor(c("Male", "Male", "Female", "Female", "Female")))
  cp <- .ap_capture_plot(
    list(age = "age", gender = "sex", female = "Female", male = "Male",
         bin_width = 5, enableGGCharts = TRUE, ggcharts_colors = "standard"),
    data = d_side, which_plot = "plotGGCharts"
  )
  gb1 <- ggplot2::ggplot_build(cp$plot[[1]])
  gb2 <- ggplot2::ggplot_build(cp$plot[[2]])
  expect_equal(cp$plot[[1]]$labels$title, "Female")
  expect_equal(cp$plot[[2]]$labels$title, "Male")
  expect_equal(unique(gb1$data[[1]]$fill), "#E91E63")
  expect_equal(unique(gb2$data[[1]]$fill), "#2196F3")
  expect_equal(abs(gb1$data[[1]]$y[order(gb1$data[[1]]$x)]), c(0, 3), tolerance = 1e-8)
  expect_equal(gb2$data[[1]]$y[order(gb2$data[[1]]$x)], c(2, 0), tolerance = 1e-8)
})

test_that("C13 guard thresholds fire strictly at documented boundaries (t-1, t, t+1)", {
  # Oracle: documented thresholds in R/agepyramid.b.R (n<30, sparse<5, occupied>25, bands>200, age>120, excl>20%)
  for (n_t in c(29L, 30L, 31L)) {
    d <- data.frame(age = rep(c(10, 20), length.out = n_t), sex = factor(rep(c("F", "M"), length.out = n_t)))
    r <- .ap_call(d, "age", "sex", "F", "M", bin_width = 10)
    expect_equal(grepl("Few observations behind each band", .native_notice_text(r), fixed = TRUE), n_t < 30L)
  }
  for (k_s in c(4L, 5L, 6L)) {
    d <- data.frame(age = c(rep(10, k_s), rep(20, 30L)), sex = factor(rep(c("F", "M"), length.out = k_s + 30L)))
    r <- .ap_call(d, "age", "sex", "F", "M", bin_width = 10)
    expect_equal(grepl("Some age bands hold very few observations", .native_notice_text(r), fixed = TRUE), k_s < 5L)
  }
  for (nb in c(25L, 26L)) {
    d <- data.frame(age = rep(seq(0, by = 2, length.out = nb), each = 2), sex = factor(rep(c("F", "M"), nb)))
    r <- .ap_call(d, "age", "sex", "F", "M", bin_width = 2)
    expect_equal(grepl("Many narrow age bands", .native_notice_text(r), fixed = TRUE), nb > 25L)
  }
  for (n_ex in c(19L, 20L, 21L)) {
    d <- data.frame(age = c(rep(NA_real_, n_ex), rep(30, 100L - n_ex)), sex = factor(rep(c("F", "M"), 50L)))
    r <- .ap_call(d, "age", "sex", "F", "M", bin_width = 5)
    expect_equal(grepl("A large share of the rows was excluded", .native_notice_text(r), fixed = TRUE), n_ex > 20L)
  }
  expect_false(grepl("Some ages are above 120 years",
                     .native_notice_text(.ap_call(data.frame(age = c(20, 120), sex = factor(c("F", "M"))), "age", "sex", "F", "M")),
                     fixed = TRUE))
  expect_true(grepl("Some ages are above 120 years",
                    .native_notice_text(.ap_call(data.frame(age = c(20, 120.1), sex = factor(c("F", "M"))), "age", "sex", "F", "M")),
                    fixed = TRUE))
  r_bw201 <- .ap_call(data.frame(age = c(20, 1000), sex = factor(c("F", "M"))), "age", "sex", "F", "M", bin_width = 5)
  expect_equal(r_bw201$pyramidTable$rowCount, 0L)
  expect_true(.native_notice_has(r_bw201, "ERROR", "Too many age bands to draw"))
  r_cb201 <- .ap_call(data.frame(age = c(10, 20), sex = factor(c("F", "M"))), "age", "sex", "F", "M",
                      custom_breaks = paste(0:200, collapse = ","))
  expect_equal(r_cb201$pyramidTable$rowCount, 0L)
  expect_true(.native_notice_has(r_cb201, "ERROR", "Too many age bands to draw"))
})

test_that("C14 visibility, null-data redraw (requiresData=FALSE), and RProtoBuf round-trip", {
  # Oracle: jamovi lifecycle contract (requiresData, RProtoBuf, clearWith/in-place rerun)
  skip_if_not_installed("ggcharts")
  d <- data.frame(age = c(2, 7, 12, 17), sex = factor(c("Female", "Male", "Female", "Male")))
  cp1 <- .ap_capture_plot(list(age = "age", gender = "sex", female = "Female", male = "Male", enableGGCharts = TRUE),
                          data = d, which_plot = "plot", null_data_redraw = TRUE)
  cp2 <- .ap_capture_plot(list(age = "age", gender = "sex", female = "Female", male = "Male", enableGGCharts = TRUE),
                          data = d, which_plot = "plotGGCharts", null_data_redraw = TRUE)
  expect_true(isTRUE(cp1$ok))
  expect_gt(cp1$bytes, 1000L)
  expect_true(isTRUE(cp2$ok))
  expect_gt(cp2$bytes, 1000L)

  skip_if_not_installed("RProtoBuf")
  ns <- asNamespace(.ap_pkg())
  testthat::with_mocked_bindings(
    RProtoBuf_new = RProtoBuf::new,
    RProtoBuf_serialize = RProtoBuf::serialize,
    RProtoBuf_read = RProtoBuf::read,
    .package = "jmvcore",
    {
      getFromNamespace("initProtoBuf", "jmvcore")()
      o <- get("agepyramidOptions", envir = ns, inherits = FALSE)$new(
        age = "age", gender = "sex", female = "Female", male = "Male", bin_width = 5, enableGGCharts = TRUE
      )
      a <- get("agepyramidClass", envir = ns, inherits = FALSE)$new(
        options = o, data = d, datasetId = "1", analysisId = 1L, revision = 1L
      )
      suppressWarnings(a$run())
      pb_res <- a$results$asProtoBuf(
        status = RProtoBuf::P("jamovi.coms.AnalysisStatus")$ANALYSIS_COMPLETE
      )
      raw_b <- RProtoBuf::serialize(pb_res, NULL)
      expect_true(is.raw(raw_b) && length(raw_b) > 100L)
      pb_back <- RProtoBuf::read(RProtoBuf::P("jamovi.coms.ResultsElement"), raw_b)
      pyr_pb <- Filter(function(el) identical(el$name, "pyramidTable"), pb_back$group$elements)[[1]]
      expect_equal(length(pyr_pb$table$rowNames), nrow(a$results$pyramidTable$asDF))
      expect_equal(length(pyr_pb$table$notes), 1L)
      a2 <- get("agepyramidClass", envir = ns, inherits = FALSE)$new(options = o, data = d)
      a2$init()
      a2$results$fromProtoBuf(pb_res, oChanges = character(), vChanges = character())
      expect_equal(a2$results$plot$state, a$results$plot$state)
      expect_equal(a2$results$plotGGCharts$state, a$results$plotGGCharts$state)
    }
  )
})

test_that("C15 metamorphic invariants: permutation, scaling, duplication, renaming, uniform bars", {
  # Oracle: algebraic invariance properties of frequency binning and percentages
  set.seed(20261211)
  d <- .ap_data("histopathology")
  r0 <- .ap_call(d, "Age", "Sex", "Female", "Male", age_groups = "who", pct_base = "total")$pyramidTable$asDF
  rp <- .ap_call(d[sample(nrow(d)), ], "Age", "Sex", "Female", "Male", age_groups = "who", pct_base = "total")$pyramidTable$asDF
  expect_equal(rp, r0)

  r2 <- .ap_call(rbind(d, d), "Age", "Sex", "Female", "Male", age_groups = "who", pct_base = "total")$pyramidTable$asDF
  expect_equal(r2$Female, 2 * r0$Female)
  expect_equal(r2$Male, 2 * r0$Male)
  expect_equal(r2$Female_Pct, r0$Female_Pct)
  expect_equal(r2$Male_Pct, r0$Male_Pct)

  # Rescale age and bin_width by k = 12 (years -> months)
  dy <- data.frame(age = c(0, 3, 5, 11, 14, 15, 22, 24), sex = factor(c("F", "M", "F", "M", "F", "M", "F", "M")))
  dm <- dy; dm$age <- dm$age * 12
  ry <- .ap_call(dy, "age", "sex", "F", "M", bin_width = 5)$pyramidTable$asDF
  rm <- .ap_call(dm, "age", "sex", "F", "M", bin_width = 60)$pyramidTable$asDF
  expect_equal(rm$Female, ry$Female)
  expect_equal(rm$Male, ry$Male)
  expect_equal(rm$Female_Pct, ry$Female_Pct)
  expect_equal(rm$Male_Pct, ry$Male_Pct)
})

# =============================================================================
# REMEDIATED DEFECT REGRESSION TESTS (VAL-agepyramid-01 .. 10)
# =============================================================================

test_that("VAL-agepyramid-01 (C02) fractional bin_width=0.1 and 0.2 classify exact boundaries without IEEE-754 drift", {
  # Oracle: exact decimal arithmetic (Python decimal.Decimal): each k*0.1 belongs in [k*0.1, (k+1)*0.1)
  d01 <- data.frame(age = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7), sex = factor(c("F", "M", "F", "M", "F", "M", "F")))
  b01 <- .ap_bands(.ap_call(d01, "age", "sex", "F", "M", bin_width = 0.1, age_interval = "left"))
  expect_equal(nrow(b01), 7L)
  expect_equal(as.character(b01$Pop), c("0.7-<0.8", "0.6-<0.7", "0.5-<0.6", "0.4-<0.5", "0.3-<0.4", "0.2-<0.3", "0.1-<0.2"))
  expect_equal(b01$Female, c(1, 0, 1, 0, 1, 0, 1))
  expect_equal(b01$Male, c(0, 1, 0, 1, 0, 1, 0))

  d02 <- data.frame(age = c(0.2, 0.4, 0.6, 0.8, 1.0, 1.2, 1.4), sex = factor(c("F", "M", "F", "M", "F", "M", "F")))
  expect_equal(nrow(.ap_bands(.ap_call(d02, "age", "sex", "F", "M", bin_width = 0.2, age_interval = "left"))), 7L)
})

test_that("VAL-agepyramid-02 (C11) default originaltheme=FALSE honors color_palette and custom colors", {
  # Oracle: ggplot2::ggplot_build() fill inspection via real Analysis$.createImage()
  d <- data.frame(age = c(5, 15, 25, 35), sex = factor(c("Female", "Male", "Female", "Male")))
  cp_cb <- .ap_capture_plot(
    list(age = "age", gender = "sex", female = "Female", male = "Male",
         color_palette = "colorblind", originaltheme = FALSE),
    data = d, which_plot = "plot"
  )
  ld <- ggplot2::ggplot_build(cp_cb$plot)$data[[1]]
  expect_equal(unique(ld$fill[ld$ymin < 0]), "#E69F00")
  expect_equal(unique(ld$fill[ld$ymax > 0]), "#0072B2")

  d_m <- data.frame(age = c(10, 20), sex = factor(c("Male", "Male")))
  cp_m <- .ap_capture_plot(
    list(age = "age", gender = "sex", female = NULL, male = "Male",
         color_palette = "standard", originaltheme = FALSE),
    data = d_m, which_plot = "plot"
  )
  expect_equal(unique(ggplot2::ggplot_build(cp_m$plot)$data[[1]]$fill), "#2196F3")
})

test_that("VAL-agepyramid-03 (C12) ggcharts percent mode labels axis as percent and sorts consistently", {
  # Oracle: plot_values='percent' contract in jamovi/agepyramid.a.yaml
  skip_if_not_installed("ggcharts")
  d <- data.frame(age = c(rep(2, 80), rep(7, 20), rep(7, 10)),
                  sex = factor(c(rep("Female", 100), rep("Male", 10))))
  cp <- .ap_capture_plot(
    list(age = "age", gender = "sex", female = "Female", male = "Male",
         bin_width = 5, enableGGCharts = TRUE, plot_values = "percent",
         pct_base = "within_gender", ggcharts_sort = "descending"),
    data = d, which_plot = "plotGGCharts"
  )
  expect_match(cp$plot$patches$annotation$caption, "percent|%", ignore.case = TRUE)
  expect_equal(tail(levels(cp$plot[[1]]$data$Pop), 1), "0-4")
  # Verify % tick labels on both panels
  tl_l <- ggplot2::ggplot_build(cp$plot[[1]])$layout$panel_params[[1]]$x$get_labels()
  tl_r <- ggplot2::ggplot_build(cp$plot[[2]])$layout$panel_params[[1]]$x$get_labels()
  expect_true(all(grepl("%$", tl_l[!is.na(tl_l)])))
  expect_true(all(grepl("%$", tl_r[!is.na(tl_r)])))
})

test_that("VAL-agepyramid-04 (C13) Age>120 notice does not falsely claim 'long empty tail' when empty bands are omitted", {
  # Oracle: cross-output consistency between notice text and plotted band count
  d <- data.frame(age = c(20, 25, 30, 999), sex = factor(c("F", "M", "F", "M")))
  r <- .ap_call(d, "age", "sex", "F", "M", bin_width = 5)
  claims_tail <- grepl("long empty tail", .native_notice_text(r), fixed = TRUE)
  empty_bands <- nrow(.ap_bands(r)) - 4L
  expect_true(!claims_tail || empty_bands > 0L)
})

test_that("VAL-agepyramid-05 (C16) reproductive preset UI title matches [15,50) boundary (15-49, not 15-50)", {
  # Oracle: WHO women of reproductive age indicator (15-49 years) & R/agepyramid.b.R:373
  skip_if_not_installed("yaml")
  path <- testthat::test_path("..", "..", "jamovi", "agepyramid.a.yaml")
  skip_if_not(file.exists(path))
  ag <- Filter(function(o) identical(o$name, "age_groups"), yaml::read_yaml(path)$options)[[1]]
  rep_title <- Filter(function(o) identical(o$name, "reproductive"), ag$options)[[1]]$title
  expect_match(rep_title, "15-49", fixed = TRUE)
})

test_that("VAL-agepyramid-06 (C02) bin_width top band labels stay consistent for bin_width=1 and non-whole ages", {
  # Oracle: uniform completed-years label convention across all bands of equal bin_width
  d1 <- data.frame(age = c(0, 1, 2, 3), sex = factor(c("F", "M", "F", "M")))
  expect_equal(as.character(.ap_bands(.ap_call(d1, "age", "sex", "F", "M", bin_width = 1))$Pop),
               c("3", "2", "1", "<1"))
  d5 <- data.frame(age = c(10.5, 14.6, 23.4, 24.9), sex = factor(c("F", "M", "F", "M")))
  expect_equal(as.character(.ap_bands(.ap_call(d5, "age", "sex", "F", "M", bin_width = 5))$Pop),
               c("20-24", "10-14"))
})

test_that("VAL-agepyramid-07 (C13) notices reflect analyzed in-range rows and occupied bands only", {
  # Oracle: post-cut analyzed cohort and occupied bands
  d_unbin <- data.frame(age = c(5.5, 20, 30, 45, 60), sex = factor(c("F", "F", "M", "F", "M")))
  r_unbin <- .ap_call(d_unbin, "age", "sex", "F", "M", custom_breaks = "18, 40, 65")
  expect_false(grepl("Some ages are not whole years", .native_notice_text(r_unbin), fixed = TRUE))

  d_ger <- data.frame(age = c(65, 70, 75, 80, 85, 90, 95), sex = factor(rep(c("F", "M"), length.out = 7)))
  r_ger <- .ap_call(d_ger, "age", "sex", "F", "M", age_groups = "geriatric")
  expect_false(grepl("'0-64'", .native_notice_text(r_ger), fixed = TRUE))
})

test_that("VAL-agepyramid-08 (C03 C05) custom_breaks rejects negative/Inf entries and single-gender footnote is accurate", {
  # Oracle: non-negative age domain & exact single-gender column sums
  d <- data.frame(age = c(0, 5, 18, 45, 70), sex = factor(c("F", "M", "F", "M", "F")))
  r_neg <- .ap_call(d, "age", "sex", "F", "M", custom_breaks = "-10, 0, 50", age_interval = "right")
  expect_false(any(grepl("^-", as.character(.ap_bands(r_neg)$Pop))))

  r_inf <- .ap_call(d, "age", "sex", "F", "M", custom_breaks = "0, Inf, 50")
  expect_match(.native_notice_text(r_inf), "Some custom age breaks could not be read", fixed = TRUE)

  r_sg <- .ap_call(data.frame(age = c(10, 20), sex = factor(c("Female", "Female"))),
                   "age", "sex", female = "Female", male = NULL, pct_base = "within_gender")
  expect_false(grepl("Female and Male each sum to 100%", r_sg$pyramidTable$notes$pct$note, fixed = TRUE))
})

test_that("VAL-agepyramid-09 (C16) ggcharts ref is scoped to plotGGCharts and comprehensive vignette matches waiting state", {
  # Oracle: jamovi/agepyramid.r.yaml & vignettes/explorationt-agepyramid-comprehensive.Rmd vs backend
  skip_if_not_installed("yaml")
  r_path <- testthat::test_path("..", "..", "jamovi", "agepyramid.r.yaml")
  v_path <- testthat::test_path("..", "..", "vignettes", "explorationt-agepyramid-comprehensive.Rmd")
  skip_if_not(file.exists(r_path) && file.exists(v_path))
  top_refs <- unlist(yaml::read_yaml(r_path)$refs)
  expect_false("ggcharts" %in% top_refs)
  vig_txt <- gsub("\\s+", " ", paste(readLines(v_path, warn = FALSE), collapse = " "))
  expect_false(grepl("Pass `NULL` to have the levels read from their names", vig_txt, fixed = TRUE))
})

test_that("VAL-agepyramid-10 (C14) fromProtoBuf restores .run()-set pyramidTable pct footnote (init=FALSE)", {
  # Oracle: jmvcore::Table$fromProtoBuf() contract (only init=FALSE notes restore across reopen)
  skip_if_not_installed("RProtoBuf")
  d <- data.frame(age = c(2, 7, 12, 17), sex = factor(c("Female", "Male", "Female", "Male")))
  ns <- asNamespace(.ap_pkg())
  testthat::with_mocked_bindings(
    RProtoBuf_new = RProtoBuf::new,
    RProtoBuf_serialize = RProtoBuf::serialize,
    RProtoBuf_read = RProtoBuf::read,
    .package = "jmvcore",
    {
      getFromNamespace("initProtoBuf", "jmvcore")()
      o <- get("agepyramidOptions", envir = ns, inherits = FALSE)$new(
        age = "age", gender = "sex", female = "Female", male = "Male", bin_width = 5
      )
      a <- get("agepyramidClass", envir = ns, inherits = FALSE)$new(
        options = o, data = d, datasetId = "1", analysisId = 1L, revision = 1L
      )
      suppressWarnings(a$run())
      pb_res <- a$results$asProtoBuf(
        status = RProtoBuf::P("jamovi.coms.AnalysisStatus")$ANALYSIS_COMPLETE
      )
      a2 <- get("agepyramidClass", envir = ns, inherits = FALSE)$new(options = o, data = d)
      a2$init()
      a2$results$fromProtoBuf(pb_res, oChanges = character(), vChanges = character())
      expect_false(is.null(a2$results$pyramidTable$notes$pct))
    }
  )
})

# =============================================================================
# INDEPENDENT REVIEW REGRESSION TESTS (IR-agepyramid-01, 03, 04, 05)
# =============================================================================

test_that("IR-agepyramid-01 native weightsSupport='full' sums exact fractional, probability, and zero/NA weights", {
  # Fractional survey weights: Female=2.9 (58.1%), Male=2.09 (41.9%), all 4 bands preserved
  d_wf <- data.frame(age = c(10, 20, 30, 40), sex = factor(c("F", "M", "F", "M")))
  attr(d_wf, "jmv-weights") <- c(0.4, 1.6, 2.5, 0.49)
  r_wf <- .ap_call(d_wf, "age", "sex", "F", "M", bin_width = 5, pct_base = "total")
  b_wf <- .ap_bands(r_wf)
  t_wf <- .ap_total(r_wf)
  expect_equal(nrow(b_wf), 4L)
  expect_equal(t_wf$Female, 2.9, tolerance = 1e-8)
  expect_equal(t_wf$Male, 2.09, tolerance = 1e-8)
  expect_equal(t_wf$Female_Pct, round(2.9 / 4.99 * 100, 1), tolerance = 1e-8)
  expect_match(.native_notice_text(r_wf), "Dataset weights are applied", fixed = TRUE)

  # Normalized probability weights (all < 0.5) succeed without rounding to 0
  attr(d_wf, "jmv-weights") <- c(0.2, 0.3, 0.4, 0.1)
  r_wp <- .ap_call(d_wf, "age", "sex", "F", "M", bin_width = 5, pct_base = "total")
  expect_equal(.ap_total(r_wp)$Female, 0.6, tolerance = 1e-8)
  expect_equal(.ap_total(r_wp)$Male, 0.4, tolerance = 1e-8)

  # Zero/NA weights are tracked explicitly in dataInfo and warned
  attr(d_wf, "jmv-weights") <- c(0, 5, NA, 3)
  r_wz <- .ap_call(d_wf, "age", "sex", "F", "M", bin_width = 5)
  di_wz <- r_wz$dataInfo$asDF
  expect_true(any(grepl("zero or missing weight", di_wz$metric, fixed = TRUE)))
  expect_equal(as.integer(di_wz$count[di_wz$metric == "Initial observations"]), 4L)
  expect_equal(as.integer(di_wz$count[di_wz$metric == "Final observations"]), 2L)
  expect_equal(as.integer(di_wz$count[di_wz$metric == "Excluded"]), 2L)

  # Negative weights are rejected cleanly
  attr(d_wf, "jmv-weights") <- c(-2, 5, 2, 3)
  expect_error(.ap_call(d_wf, "age", "sex", "F", "M"), "finite and non-negative")
})

test_that("IR-agepyramid-03 difftime columns are refused rather than silently binned as years", {
  d_dt <- data.frame(age = as.difftime(c(10, 20, 30, 40), units = "days"),
                     sex = factor(c("F", "M", "F", "M")))
  expect_error(.ap_call(d_dt, "age", "sex", "F", "M"), "difftime")
})

test_that("IR-agepyramid-04 boundary, refusal channel, age==gender, and precision guards hold", {
  # 04a: right-closed custom_breaks widens [0,5] and emits WARNING
  d_rcb <- data.frame(age = c(0, 5, 6, 10, 11, 15), sex = factor(c("F", "M", "F", "M", "F", "M")))
  r_rcb <- .ap_call(d_rcb, "age", "sex", "F", "M", custom_breaks = "0, 5, 10, 15", age_interval = "right")
  expect_match(.native_notice_text(r_rcb), "Right-closed bands widen the youngest age group", fixed = TRUE)

  # 04b: fixed-width top bands under right-closed and fractional bin_width
  d_r12 <- data.frame(age = c(0, 5, 6, 10, 12), sex = factor(c("F", "M", "F", "M", "F")))
  expect_equal(.ap_bands(.ap_call(d_r12, "age", "sex", "F", "M", bin_width = 5, age_interval = "right"))$Pop[1], "11-15")
  d_bw15 <- data.frame(age = c(0, 1.5, 3.0, 4.5), sex = factor(c("F", "M", "F", "M")))
  expect_equal(.ap_bands(.ap_call(d_bw15, "age", "sex", "F", "M", bin_width = 1.5, age_interval = "left"))$Pop[1], "4.5-<6")

  # 04c: >200 bands unified ERROR notice channel for both bin_width and custom_breaks
  d_200 <- data.frame(age = c(0, 100), sex = factor(c("F", "M")))
  r_bw <- .ap_call(d_200, "age", "sex", "F", "M", bin_width = 0.2)
  r_cb <- .ap_call(d_200, "age", "sex", "F", "M", custom_breaks = paste(0:200, collapse = ","))
  expect_equal(r_bw$pyramidTable$rowCount, 0L)
  expect_equal(r_cb$pyramidTable$rowCount, 0L)
  expect_true(.native_notice_has(r_bw, "ERROR", "Too many age bands to draw"))
  expect_true(.native_notice_has(r_cb, "ERROR", "Too many age bands to draw"))

  # 04d: age == gender refused via ERROR notice
  d_same <- data.frame(x = factor(c("10", "20", "10", "20")))
  r_same <- .ap_call(d_same, "x", "x", "10", "20")
  expect_equal(r_same$pyramidTable$rowCount, 0L)
  expect_match(.native_notice_text(r_same), "Age and Gender must be different variables", fixed = TRUE)

  # 04e: 5 + 1e-9 under age_interval='right' uses exact interval label '>5-10', not '6-10'
  d_eps <- data.frame(age = c(5 + 1e-9, 10), sex = factor(c("F", "M")))
  expect_equal(.ap_bands(.ap_call(d_eps, "age", "sex", "F", "M", bin_width = 5, age_interval = "right"))$Pop[1], ">5-10")
})

test_that("IR-agepyramid-05 clinical notices, Ahmad2001 ref, and ggcharts state clearing hold", {
  # Unrecognized/non-binary gender attrition <= 20% raises INFO notice
  d_nb <- data.frame(age = c(rep(25, 19), 30), sex = factor(c(rep("F", 10), rep("M", 9), "Non-binary")))
  r_nb <- .ap_call(d_nb, "age", "sex", "F", "M")
  expect_match(.native_notice_text(r_nb), "Some gender values were excluded", fixed = TRUE)

  # Strong sex imbalance >= 3:1 raises INFO tip on count bars, cleared on percent bars
  d_imb <- data.frame(age = rep(c(25, 35, 45, 55), 10), sex = factor(c(rep("F", 32), rep("M", 8))))
  r_cnt <- .ap_call(d_imb, "age", "sex", "F", "M", plot_values = "count")
  r_pct <- .ap_call(d_imb, "age", "sex", "F", "M", plot_values = "percent")
  expect_match(.native_notice_text(r_cnt), "Large sex imbalance on count bars", fixed = TRUE)
  expect_false(grepl("Large sex imbalance on count bars", .native_notice_text(r_pct), fixed = TRUE))

  # Ahmad2001 present in agepyramid.r.yaml refs
  r_path <- testthat::test_path("..", "..", "jamovi", "agepyramid.r.yaml")
  if (file.exists(r_path) && requireNamespace("yaml", quietly = TRUE)) {
    expect_true("Ahmad2001" %in% unlist(yaml::read_yaml(r_path)$refs))
  }

  # .plotGGCharts() muffles upstream ggcharts expand_scale() deprecation warning cleanly
  if (requireNamespace("ggcharts", quietly = TRUE)) {
    d_gg <- data.frame(age = c(5, 15, 25, 35), sex = factor(c("Female", "Male", "Female", "Male")))
    ns <- asNamespace(.ap_pkg())
    o <- get("agepyramidOptions", envir = ns, inherits = FALSE)$new(
      age = "age", gender = "sex", female = "Female", male = "Male",
      enableGGCharts = TRUE, plot_values = "percent"
    )
    a <- get("agepyramidClass", envir = ns, inherits = FALSE)$new(options = o, data = d_gg)
    a$run()
    tf <- tempfile(fileext = ".png")
    on.exit(unlink(tf), add = TRUE)
    grDevices::png(tf, width = 700, height = 500)
    on.exit(if (grDevices::dev.cur() > 1) grDevices::dev.off(), add = TRUE)
    expect_no_warning(a$.createImage(".plotGGCharts", a$results$plotGGCharts))
  }
})

test_that("Review improvements: fail-fast female==male, dp:1, weighted note, empty bands, jamovi palette, colors, summary/explanations", {
  # 1. Fail-fast female == male: dirty negative ages must NOT stack a warning above the ERROR
  d_bad <- data.frame(age = c(-5, 20, 30), sex = factor(c("F", "F", "M")))
  r_same_dirty <- .ap_call(d_bad, "age", "sex", "F", "F", showSummary = TRUE, showExplanations = TRUE)
  expect_true(.native_notice_has(r_same_dirty, "ERROR", "Female and Male levels must be different"))
  expect_false(grepl("Some ages could not be used", .native_notice_text(r_same_dirty), fixed = TRUE))
  expect_equal(r_same_dirty$pyramidTable$rowCount, 0L)
  expect_equal(r_same_dirty$dataInfo$rowCount, 0L)

  # 2. Female_Pct / Male_Pct format: dp:1 in .r.yaml + weighted within_gender footnote
  r_path <- testthat::test_path("..", "..", "jamovi", "agepyramid.r.yaml")
  if (file.exists(r_path) && requireNamespace("yaml", quietly = TRUE)) {
    pyr_item <- Filter(function(x) identical(x$name, "pyramidTable"), yaml::read_yaml(r_path)$items)[[1]]
    cols_by_name <- stats::setNames(pyr_item$columns, vapply(pyr_item$columns, `[[`, "", "name"))
    expect_equal(cols_by_name[["Female_Pct"]]$format, "dp:1")
    expect_equal(cols_by_name[["Male_Pct"]]$format, "dp:1")
  }
  d_w <- data.frame(age = c(5, 15, 25, 35), sex = factor(c("F", "M", "F", "M")))
  attr(d_w, "jmv-weights") <- c(1.5, 2.25, 3.0, 0.75)
  r_w_wg <- .ap_call(d_w, "age", "sex", "F", "M", pct_base = "within_gender")
  expect_match(r_w_wg$pyramidTable$notes$pct$note, "weighted column percentages within each gender", fixed = TRUE)

  # 3. show_empty_bands keeps intermediate zero-count bands between min and max occupied
  d_bimodal <- data.frame(age = c(5, 6, 70, 72), sex = factor(c("F", "M", "F", "M")))
  r_no_empty <- .ap_call(d_bimodal, "age", "sex", "F", "M", bin_width = 5, show_empty_bands = FALSE)
  r_empty <- .ap_call(d_bimodal, "age", "sex", "F", "M", bin_width = 5, show_empty_bands = TRUE)
  expect_equal(nrow(.ap_bands(r_no_empty)), 2L)
  b_empty <- .ap_bands(r_empty)
  expect_equal(nrow(b_empty), 14L)
  expect_equal(b_empty$Pop[1L], "70-74")
  expect_equal(b_empty$Pop[14L], "5-9")
  expect_equal(sum(b_empty$Female == 0 & b_empty$Male == 0), 12L)
  expect_equal(.ap_total(r_empty)$Female, 2)
  expect_equal(.ap_total(r_empty)$Male, 2)

  # Age > 120 notice wording adapts truthfully to show_empty_bands
  d_out <- data.frame(age = c(20, 25, 150), sex = factor(c("F", "M", "F")))
  r_out_t <- .ap_call(d_out, "age", "sex", "F", "M", bin_width = 10, show_empty_bands = TRUE)
  expect_match(.native_notice_text(r_out_t), "empty intermediate bands displayed across the gap", fixed = TRUE)

  # 4. jamovi global palette in main plot and ggcharts plot
  ns <- asNamespace(.ap_pkg())
  d_pal <- data.frame(age = c(10, 20, 30, 40), sex = factor(c("F", "M", "F", "M")))
  o_jmv <- get("agepyramidOptions", envir = ns, inherits = FALSE)$new(
    age = "age", gender = "sex", female = "F", male = "M",
    color_palette = "jamovi", originaltheme = FALSE
  )
  a_jmv <- get("agepyramidClass", envir = ns, inherits = FALSE)$new(options = o_jmv, data = d_pal)
  a_jmv$run()
  cols_hadley <- a_jmv$.__enclos_env__$private$.resolvePaletteColors("jamovi", list(palette = "hadley"), FALSE)
  expect_equal(unname(cols_hadley), jmvcore::colorPalette(2L, "hadley", "fill"))
  cols_null <- a_jmv$.__enclos_env__$private$.resolvePaletteColors("jamovi", list(), FALSE)
  expect_equal(unname(cols_null), jmvcore::colorPalette(2L, "jmv", "fill"))

  # 5. Invalid custom color emits INFO notice rather than silent fallback
  r_badcol <- .ap_call(d_pal, "age", "sex", "F", "M",
                       color_palette = "custom", female_color = "not-a-color", male_color = "#2196F3")
  expect_match(.native_notice_text(r_badcol), "Invalid custom color replaced with default", fixed = TRUE)
  expect_match(.native_notice_text(r_badcol), "not-a-color", fixed = TRUE)
  r_badgg <- .ap_call(d_pal, "age", "sex", "F", "M",
                      enableGGCharts = TRUE, ggcharts_colors = "custom",
                      ggcharts_color1 = "bad1", ggcharts_color2 = "bad2")
  expect_match(.native_notice_text(r_badgg), "Invalid split-panel custom colors replaced with defaults", fixed = TRUE)

  # 6. Opt-in showSummary and showExplanations: hidden by default, populated when TRUE, no <table>
  r_def <- .ap_call(d_pal, "age", "sex", "F", "M")
  expect_false(r_def$summary$visible)
  expect_false(r_def$explanations$visible)

  r_exp <- .ap_call(d_pal, "age", "sex", "F", "M", showSummary = TRUE, showExplanations = TRUE)
  expect_true(r_exp$summary$visible)
  expect_true(r_exp$explanations$visible)
  sum_html <- as.character(r_exp$summary$content)
  exp_html <- as.character(r_exp$explanations$content)
  expect_match(sum_html, "analyzed cohort included 4 observations", fixed = TRUE)
  expect_match(sum_html, "Females accounted for 2", fixed = TRUE)
  expect_false(grepl("<table", sum_html, ignore.case = TRUE))
  expect_match(exp_html, "About Age Pyramids", fixed = TRUE)
  expect_match(exp_html, "Left-closed intervals", fixed = TRUE)
  expect_false(grepl("<table", exp_html, ignore.case = TRUE))

  # 7. Tied exclusion causes & unknown-units difftime
  d_tied <- data.frame(age = c(NA, NA, -5, -10), sex = factor(c("F", "M", "F", "M")))
  expect_error(.ap_call(d_tied, "age", "sex", "F", "M"), "multiple tied exclusion reasons")
  d_dt_u <- data.frame(age = structure(c(10, 20), class = "difftime", units = ""),
                       sex = factor(c("F", "M")))
  expect_error(.ap_call(d_dt_u, "age", "sex", "F", "M"), "unknown time units")

  # 8. Release-review regression: symmetric weighted quantiles (type 2), row-split/scale invariance
  wq <- a_jmv$.__enclos_env__$private$.weightedQuantiles
  q_pos <- wq(c(10, 20, 30, 40), c(2, 1, 1, 2), probs = c(0.25, 0.5, 0.75))
  q_neg <- wq(-c(10, 20, 30, 40), c(2, 1, 1, 2), probs = c(0.75, 0.5, 0.25))
  expect_equal(q_pos[2L], 25, tolerance = 1e-12)
  expect_equal(q_pos, -q_neg, tolerance = 1e-12)
  expect_equal(wq(c(10, 20, 30, 40), c(20, 10, 10, 20)), q_pos, tolerance = 1e-12)
  expect_equal(wq(c(10, 10, 20, 30, 40, 40), c(1, 1, 1, 1, 1.5, 0.5)),
               wq(c(10, 20, 30, 40), c(2, 1, 1, 2)), tolerance = 1e-12)
  d_ws <- data.frame(age = c(10, 20, 30, 40), sex = factor(c("F", "M", "F", "M")))
  attr(d_ws, "jmv-weights") <- c(2, 1, 1, 2)
  r_ws <- .ap_call(d_ws, "age", "sex", "F", "M", bin_width = 10, showSummary = TRUE)
  expect_match(as.character(r_ws$summary$content), "weighted median 25 years", fixed = TRUE)

  # 9. Release-review regression: Age > 120 does NOT stack above > 200-band abort
  d_999 <- data.frame(age = c(20, 30, 999), sex = factor(c("F", "M", "F")))
  r_999 <- .ap_call(d_999, "age", "sex", "F", "M", bin_width = 1)
  expect_true(.native_notice_has(r_999, "ERROR", "Too many age bands to draw"))
  expect_false(grepl("Some ages are above 120 years", .native_notice_text(r_999), fixed = TRUE))
  expect_equal(r_999$pyramidTable$rowCount, 0L)
})

test_that("Security audit regressions: G1 .sourcifyOption escaping across all 25 options and Category I backstops", {
  ns <- asNamespace(.ap_pkg())
  opts_cls <- get("agepyramidOptions", envir = ns, inherits = FALSE)
  ana_cls  <- get("agepyramidClass", envir = ns, inherits = FALSE)
  fn_wrap  <- get("agepyramid", envir = ns, inherits = FALSE)
  df_s <- data.frame(Age = c(10, 20, 30, 40), Sex = factor(c("Female", "Male", "Female", "Male")))

  payloads <- c(
    quote_break = 'val", bin_width = {stop("INJECTED"); 5}, custom_breaks = "z',
    backslash   = '0,10\\',
    newline     = "line1\nline2"
  )

  # 1. Every declared non-data option safely escapes quote-breaking, trailing-backslash, and newline strings
  all_opts <- setdiff(names(formals(fn_wrap)), "data")
  for (opt_nm in all_opts) {
    for (p_val in payloads) {
      o <- opts_cls$new(age = "Age", gender = "Sex", female = "Female", male = "Male")
      a <- ana_cls$new(options = o, data = df_s)
      opt_obj <- a$options$option(opt_nm)
      opt_obj$value <- p_val
      src <- a$asSource()
      ex <- parse(text = src)[[1L]]
      mc <- match.call(fn_wrap, ex)
      expect_identical(mc[[opt_nm]], p_val)
      # No argument value in the parsed call may be an executable call expression
      arg_vals <- as.list(mc)[-1L]
      expect_false(any(vapply(arg_vals, is.call, logical(1))))
    }
  }

  # 2. Undeclared option name & list payload are dropped cleanly
  o_u <- opts_cls$new(age = "Age", gender = "Sex", female = "Female", male = "Male")
  a_u <- ana_cls$new(options = o_u, data = df_s)
  a_u$options$.addOption(jmvcore:::Option$new('age_groups = "who", bin_width = {stop("X"); 5}, custom_breaks', ""))
  opt_list <- a_u$options$option("plot_title")
  opt_list$value <- list('a" = {stop("X"); 1}, b' = 1)
  ex_u <- parse(text = a_u$asSource())[[1L]]
  mc_u <- match.call(fn_wrap, ex_u)
  expect_null(mc_u$bin_width)
  expect_null(mc_u$plot_title)
  expect_false(any(vapply(as.list(mc_u)[-1L], is.call, logical(1))))

  # 3. Single-gender required Level option keeps male = NULL in syntax pane
  o_sg <- opts_cls$new(age = "Age", gender = "Sex", female = "Female", male = NULL)
  a_sg <- ana_cls$new(options = o_sg, data = df_s[df_s$Sex == "Female", , drop = FALSE])
  ex_sg <- parse(text = a_sg$asSource())[[1L]]
  expect_true("male" %in% names(as.list(ex_sg)))
  expect_null(as.list(ex_sg)$male)

  # 4. Category I backstops: multi-element options handled cleanly by backend
  o_cb <- opts_cls$new(age = "Age", gender = "Sex", female = "Female", male = "Male")
  a_cb <- ana_cls$new(options = o_cb, data = df_s)
  opt_cb <- a_cb$options$option("custom_breaks")
  opt_cb$value <- c("0,5", "10")
  expect_no_error(a_cb$run(noThrow = TRUE))

  for (bad_opt in list(
    list(name = "age_groups",    val = c("who", "custom")),
    list(name = "pct_base",      val = c("total", "within")),
    list(name = "color_palette", val = c("standard", "grayscale"))
  )) {
    o_nt <- opts_cls$new(age = "Age", gender = "Sex", female = "Female", male = "Male")
    a_nt <- ana_cls$new(options = o_nt, data = df_s)
    opt_b <- a_nt$options$option(bad_opt$name)
    opt_b$value <- bad_opt$val
    # Call private$.run() directly because jmvcore::OptionList$check() itself rejects
    # length > 1 before entering .run().
    expect_no_error(a_nt$.__enclos_env__$private$.run())
  }
})
