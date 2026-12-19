test_that("AQP1 IRS uses the publication-specific extent boundaries", {
    x <- .aqp1_irs(c(0, rep(3, 8)), c(0, 1, 5, 6, 10, 11, 50, 51, 100))
    expect_identical(x$extent, c(0L, 1L, 1L, 2L, 2L, 3L, 3L, 4L, 4L))
    expect_identical(x$score, c(0L, 3L, 3L, 6L, 6L, 9L, 9L, 12L, 12L))
    expect_identical(.aqp1_irs(2, 40)$score, 6L)
})

test_that("missing, nonsensical, and contradictory IRS inputs are not negatives", {
    x <- .aqp1_irs(
        c(NA, 1, 1, 2, 4, 0, 3, 1.5, 1, NaN, 1),
        c(20, NA, -1, 5.5, 40, 10, 0, 40, 101, 20, Inf))
    expect_identical(x$score, rep(NA_integer_, 11L))
    expect_identical(x$status[c(1, 2)], rep("Missing input", 2))
    expect_identical(x$status[c(6, 7)], rep("Intensity and percentage disagree on absence", 2))
    expect_identical(x$status[c(3, 4, 5, 8, 9, 10, 11)], rep("Invalid grade or percentage", 7))
})

test_that("AQP1 IRS results and enabled output retain source row numbers", {
    dat <- data.frame(grade = c(0, 2, 3, NA_real_, 0),
                      pct = c(0, 40, 51, 20, 10), row.names = c(1, 3, 5, 7, 9))
    expected <- c(0, 6, 12, NA_real_, NA_real_)
    res <- ihcirs(dat, intensity = "grade", percent = "pct")$scores$asDF
    expect_equal(as.numeric(res$score), expected)
    expect_identical(as.character(res$row), rownames(dat))

    opts <- ihcirsOptions$new(intensity = "grade", percent = "pct")
    output_option <- opts$option("scoreOV")
    output_option$value <- list(value = TRUE)
    analysis <- ihcirsClass$new(options = opts, data = dat)
    analysis$run()
    # Check the values and indices actually handed to the jmvcore output.
    output <- analysis$results$scoreOV$.__enclos_env__$private
    expect_identical(output$.rowNums, as.integer(rownames(dat)))
    expect_equal(as.numeric(output$.values[[1]]), expected)
    analysis$run()
    expect_equal(nrow(analysis$results$scores$asDF), nrow(dat))
})
