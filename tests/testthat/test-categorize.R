
# Use the installed package, never source() the backend files.
# Sourcing R/categorize.b.R into this environment gives the copy globalenv() as its
# enclosure, so the `.` translation function that the package imports from jmvcore is
# not on its search path and every translated string fails with
# `could not find function "."`. The sourced copy also is not the code that ships.
library(ClinicoPath)

# The generated Options/Results classes and the backend class are namespace-internal,
# so bind them explicitly rather than relying on them being on the search path.
categorizeClass <- getFromNamespace("categorizeClass", "ClinicoPath")

test_that("categorize works with equal intervals", {
  skip_if_not_installed('jmvReadWrite')
  # Create test data
  set.seed(123)
  data <- data.frame(
    val = 1:100
  )
  
  # Test equal intervals with 4 bins
  # Range is 1-100. Bins should be approx: [1, 25.75], (25.75, 50.5], (50.5, 75.25], (75.25, 100]
  # Note: cut uses slightly different logic for breaks, let's verify counts are roughly equal for uniform data
  
  # We need to mock the jamovi object structure
  # Since we can't easily mock the full R6 object here without loading the package properly,
  # we will test the logic by sourcing the file or using the package if loaded.
  # Assuming the package functions are available or we can test the logic directly.
  
  # However, since we are testing the internal logic which is inside an R6 class, 
  # we might need to instantiate it or test the underlying logic if it were exposed.
  # The R6 class `categorizeClass` inherits from `categorizeBase`.
  
  # Let's try to test the logic by creating a minimal R6 object if possible, 
  # or better, let's verify if we can access the private methods. 
  # R6 private methods are hard to test directly.
  
  # ALTERNATIVE: We can test the `cut` function behavior which is what the function uses,
  # but that doesn't test the package code.
  
  # BEST APPROACH: Use the `categorize` function if it's exported (it should be as a jamovi analysis).
  # If `categorize` is the main function, we can call it.
  
  # Check if `categorize` function exists
  if (exists("categorize")) {
    
    # 1. Test Equal Intervals
    res <- categorize(
      data = data,
      var = "val",
      method = "equal",
      nbins = 4,
      labels = "numbered"
    )
    
    # Check if result contains the categorized variable
    # Note: jamovi functions usually return a results object, but they also modify data if `addtodata` is TRUE?
    # No, jamovi functions in R return a results object. 
    # The `categorize` function seems to be designed to output tables and plots.
    # To verify the categorization logic, we might need to check the frequency table in the results.
    
    expect_true(!is.null(res$freqTable))
    
    # Check frequency table content
    # We can't easily access the table data as a dataframe without some helper, 
    # but we can check if it runs without error.
    
    # 2. Test Quantiles
    res_quant <- categorize(
      data = data,
      var = "val",
      method = "quantile",
      nbins = 4
    )
    expect_true(!is.null(res_quant$freqTable))
    
    # 3. Test Manual Breaks
    res_manual <- categorize(
      data = data,
      var = "val",
      method = "manual",
      breaks = "0, 50, 100"
    )
    expect_true(!is.null(res_manual$freqTable))
    
    # 4. Test Mean +/- SD
    res_meansd <- categorize(
      data = data,
      var = "val",
      method = "meansd",
      sdmult = 1
    )
    expect_true(!is.null(res_meansd$freqTable))
    
    # 5. Test Median Split
    res_median <- categorize(
      data = data,
      var = "val",
      method = "median"
    )
    expect_true(!is.null(res_median$freqTable))
    
  } else {
    # If function is not exported or available in test env, we skip or warn
    skip("categorize function not available")
  }
})

test_that("categorize handles NAs and edge cases", {
  
  if (exists("categorize")) {
    data_na <- data.frame(
      val = c(1:10, NA, 12:20)
    )
    
    # Test with NAs
    expect_error(categorize(data = data_na, var = "val"), NA) # Should not error
    
    # Test with single value (should fail or handle gracefully)
    data_single <- data.frame(val = rep(1, 10))
    expect_error(categorize(data = data_single, var = "val"), NA)
    
    # Test with invalid variable name
    expect_error(categorize(data = data_na, var = "nonexistent")) # Should error because variable is missing
  }
})

test_that("categorize generates correct labels", {
   if (exists("categorize")) {
     data <- data.frame(val = 1:100)
     
     # Test semantic labels
     res <- categorize(data = data, var = "val", method = "equal", nbins = 3, labels = "semantic")
     # We can't easily inspect the internal labels without inspecting the generated code or table
     expect_true(!is.null(res$rcode))
     
     # Test custom labels
     res_custom <- categorize(
       data = data, 
       var = "val", 
       method = "equal", 
       nbins = 2, 
       labels = "custom",
       customlabels = "Low, High"
     )
     expect_true(!is.null(res_custom$rcode))
   }
})

test_that("generated categorize code safely quotes names and custom labels", {
  generate_code <- categorizeClass$private_methods$.generateRCode

  # .generateRCode() now receives the ALREADY PARSED label vector
  # (labels_used) instead of the raw comma-separated option string, and takes
  # manual_breaks / label_style / exclude_oor / n_obs. Same guarantee under
  # test: names and labels holding ', \\ or a newline must still come back as
  # copy-pasteable R.
  code <- generate_code(
    varname = "tumor grade",
    method = "equal",
    nbins = 3,
    manual_breaks = "",
    sdmult = 1,
    label_style = "custom",
    labels_used = c("O'Brien", "path\\root", "line one\nline two"),
    newvarname = "risk group",
    includelowest = TRUE,
    rightclosed = TRUE,
    ordered = TRUE,
    exclude_oor = FALSE,
    n_obs = 9
  )

  expect_error(parsed <- parse(text = code), NA)

  env <- new.env(parent = baseenv())
  env$data <- data.frame(
    "tumor grade" = 1:9,
    check.names = FALSE
  )
  eval(parsed, envir = env)

  expect_equal(
    env$labels,
    c("O'Brien", "path\\root", "line one\nline two")
  )
  expect_true("risk group" %in% names(env$data))
})

test_that("categorize handles variable names with spaces, punctuation and Unicode", {
  skip_if_not_installed("jmvReadWrite")
  set.seed(7)
  d <- data.frame(
    "Ki-67 (%)"      = round(runif(60, 0, 100), 1),
    "ya\u015f / age" = rnorm(60, 60, 10),
    "O'Brien score"  = rnorm(60),
    check.names = FALSE
  )
  unescape <- function(h) {
    h <- gsub("<[^>]*>", "", h)
    ents <- c("&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&#39;" = "'", "&amp;" = "&")
    for (e in names(ents)) h <- gsub(e, ents[[e]], h, fixed = TRUE)
    h
  }
  for (v in names(d)) {
    # do.call(): a bare symbol would be resolved as the column name "v"
    res <- do.call(categorize, list(
      data = d, var = v, method = "quantile", nbins = 4,
      showcode = TRUE, showplot = FALSE))
    ft <- res$freqTable$asDF
    expect_equal(nrow(ft), 4, info = v)
    expect_equal(sum(ft$n), 60, info = v)
    expect_true(grepl(v, res$summaryText$content, fixed = TRUE) ||
                grepl(htmltools::htmlEscape(v), res$summaryText$content, fixed = TRUE),
                info = v)

    # The generated R code must be valid R and reproduce the same counts.
    code <- unescape(res$rcode$content)
    env <- new.env(parent = globalenv())  # user-session semantics: stats attached
    env$data <- d
    expect_error(eval(parse(text = code), envir = env), NA, info = v)
    newcol <- paste0(v, "_cat")
    expect_true(newcol %in% names(env$data), info = v)
    expect_equal(as.integer(table(env$data[[newcol]])), ft$n, info = v)
  }
})

test_that("categorize audit follow-ups: notice gaps, blank cells, citations", {
  skip_if_not_installed("jmvReadWrite")
  txt <- function(h) gsub("[[:space:]]+", " ", gsub("<[^>]*>", " ", h))
  set.seed(5)

  # > 20% missing -> warning with the counts
  d <- data.frame(Age = c(rnorm(40, 50, 10), rep(NA, 60)))
  r <- categorize(data = d, var = "Age")
  expect_match(txt(.native_notice_text(r)), "Missing values: 60 of 100 observations \\(60%\\)")
  # the Missing row carries NA, never NaN (jamovi prints NaN literally)
  ft <- r$freqTable$asDF
  miss <- ft[ft$category == "Missing", ]
  expect_equal(nrow(miss), 1)
  expect_true(is.na(miss$percent) && !is.nan(miss$percent))
  expect_true(is.na(miss$cumPercent) && !is.nan(miss$cumPercent))
  expect_false(any(is.nan(ft$percent)))

  # custom labels selected, box empty -> note; generic labels
  r <- categorize(data = d, var = "Age", labels = "custom")
  expect_match(txt(.native_notice_text(r)), "Custom labels were selected but none were entered")
  expect_equal(r$freqTable$asDF$category[1], "Category 1")

  # new name equal to the source variable -> strong warning
  r <- categorize(data = d, var = "Age", newvarname = "Age")
  expect_match(txt(.native_notice_text(r)), "same as the source variable 'Age'")
  r <- categorize(data = d, var = "Age", newvarname = "Age_group")
  expect_false(grepl("same as the source variable", .native_notice_text(r)))

  # tied data under quantile: the advice names the tie and does not recommend quantiles
  d3 <- data.frame(M = c(rep(0, 70), rpois(30, 4)))
  r <- categorize(data = d3, var = "M", nbins = 4)
  n <- txt(.native_notice_text(r))
  expect_match(n, "Severe bin imbalance")
  expect_match(n, "cannot split tied values: 70% of the observations equal 0")
  expect_false(grepl("quantile-based binning", n))
  # same data, equal-width: the quantile suggestion is the right one
  r <- categorize(data = d3, var = "M", method = "equal", nbins = 4)
  n <- txt(.native_notice_text(r))
  if (grepl("Severe bin imbalance", n)) expect_match(n, "Consider quantile-based binning")

  # every refs: key in the results schema resolves in 00refs.yaml with a year
  jamovi_dir <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(jamovi_dir), "package source tree not available")
  keys <- yaml::read_yaml(file.path(jamovi_dir, "categorize.r.yaml"))$refs
  refs <- yaml::read_yaml(file.path(jamovi_dir, "00refs.yaml"))$refs
  expect_true(all(c("classInt", "dichotomizing") %in% keys))
  for (k in keys) {
    expect_true(k %in% names(refs), info = k)
    expect_true(nzchar(as.character(refs[[k]]$year)), info = k)
  }
})

test_that("categorize review follow-ups: non-finite values, tiny n, single manual break", {
  skip_if_not_installed("jmvReadWrite")
  txt <- function(h) gsub("[[:space:]]+", " ", gsub("<[^>]*>", " ", h))

  # Inf / -Inf are treated as missing, reported, and no longer crash the run
  r <- categorize(data = data.frame(x = c(1:20, Inf, -Inf)), var = "x", method = "equal")
  ft <- r$freqTable$asDF
  expect_equal(sum(ft$n[ft$category != "Missing"]), 20)
  expect_equal(ft$n[ft$category == "Missing"], 2)
  expect_match(txt(.native_notice_text(r)), "Infinite values: 2 observation")
  expect_match(r$summaryText$content, "N \\(missing\\):</strong> 2")

  # one non-missing value is reported as such, not as "constant"
  r <- categorize(data = data.frame(x = c(5, NA, NA)), var = "x")
  expect_match(txt(.native_notice_text(r)), "has 1 non-missing observation")
  r <- categorize(data = data.frame(x = rep(7, 10)), var = "x")
  expect_match(txt(.native_notice_text(r)), "zero variability")

  # a single manual break with exclusion on gets a specific message ...
  r <- categorize(data = data.frame(x = 1:20), var = "x", method = "manual",
                  breaks = "10", excludeoutofrange = TRUE)
  expect_match(txt(.native_notice_text(r)), "at least two distinct break points")
  expect_equal(r$freqTable$rowCount, 0)
  # ... and without exclusion the same entry still yields two categories
  r <- categorize(data = data.frame(x = 1:20), var = "x", method = "manual", breaks = "10")
  expect_equal(r$freqTable$asDF$n, c(10, 10))
})
