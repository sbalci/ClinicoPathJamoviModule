test_that("pooled reference differences compare the same set of regions in every case", {
    d <- data.frame(ref = seq(19.5, 63.5, by = 4))
    d$a <- d$ref + rep(c(7, 8, 9), 4)
    d$b <- d$ref + c(-7, -6, -5, -7, rep(NA_real_, 8))
    run <- function(data) ClinicoPath::ihcheterogeneity(data, wholesection = "ref",
        biopsy1 = "a", biopsy2 = "b", analysis_type = "reproducibility")
    table <- run(d)$samplingbiastable
    b <- table$asDF
    pool <- grepl("Mean of all regions", b$comparison, fixed = TRUE)
    expect_equal(b$n[pool], 4L)
    expect_equal(b$mean_diff[pool], mean(c(0, 1, 2, 0)))
    notes <- vapply(table$notes, function(note) note$note, "")
    expect_true(any(grepl("8 case(s) lacked", notes, fixed = TRUE)))

    d$b[3:4] <- NA
    table <- run(d)$samplingbiastable
    # The planned comparison keeps its row, blank, when it cannot be made.
    expect_true(is.na(table$asDF$n[grepl("Mean of all regions", table$asDF$comparison, fixed = TRUE)]))
    notes <- vapply(table$notes, function(note) note$note, "")
    expect_true(any(grepl("at least 3", notes, fixed = TRUE)))
})

test_that("only individual Spearman correlations get Fisher intervals", {
    d <- data.frame(ref = seq(19.5, 63.5, by = 4))
    d$a <- d$ref + rep(c(-8, 1, 9), 4)
    d$b <- d$ref + rep(c(10, -12, 3), 4)
    d$c <- d$ref + rep(c(5, 9, -2), 4)
    res <- ClinicoPath::ihcheterogeneity(d, wholesection = "ref", biopsy1 = "a",
        biopsy2 = "b", analysis_type = "reproducibility")
    expect_null(res$reproducibilitytable$getRow(rowKey = 1)$ci_lower$value)
    expect_true(is.finite(res$reproducibilitytable$getRow(rowKey = 101)$ci_lower$value))
    expect_true(is.finite(res$reproducibilitytable$getRow(rowKey = 102)$ci_lower$value))

    res <- ClinicoPath::ihcheterogeneity(d, biopsy1 = "a", biopsy2 = "b",
        biopsy3 = "c", analysis_type = "reproducibility")
    expect_null(res$reproducibilitytable$getRow(rowKey = 3)$ci_lower$value)
    expect_true(is.finite(res$reproducibilitytable$getRow(rowKey = 301)$ci_lower$value))

    res <- ClinicoPath::ihcheterogeneity(d, wholesection = "ref", biopsy1 = "a",
        analysis_type = "reproducibility")
    expect_true(is.finite(res$reproducibilitytable$getRow(rowKey = 1)$ci_lower$value))
})

test_that("an invalid data edit keeps the previous IHC results, and restoring the data recomputes them", {
    d <- data.frame(ref = seq(19.5, 63.5, by = 4))
    d$a <- d$ref + rep(c(-8, 1, 9), 4)
    d$b <- d$ref + rep(c(10, -12, 3), 4)
    d$comp <- factor(rep(c("Central", "Peripheral"), each = 6))
    opts <- getFromNamespace("ihcheterogeneityOptions", "ClinicoPath")$new(
        wholesection = "ref", biopsy1 = "a", biopsy2 = "b", spatial_id = "comp",
        compareCompartments = TRUE, compartmentTests = TRUE, showSummary = TRUE)
    analysis <- getFromNamespace("ihcheterogeneityClass", "ClinicoPath")$new(
        options = opts, data = d)
    analysis$init()
    private <- analysis$.__enclos_env__$private
    run <- private$.run
    run()
    table_names <- c("reproducibilitytable", "samplingbiastable", "variancetable",
        "samplesizetable", "spatialanalysistable", "compartmentComparison", "compartmentTests")
    image_names <- c("biopsyplot", "variabilityplot", "spatialplot")
    tables <- lapply(table_names, function(name) analysis$results[[name]])
    images <- lapply(image_names, function(name) analysis$results[[name]])
    rows_before <- vapply(tables, function(table) table$rowCount, numeric(1))
    expect_true(all(rows_before > 0))
    expect_true(all(vapply(images, function(plot) !is.null(plot$state), logical(1))))

    cells <- lapply(tables, function(table) table$asDF)
    notes <- lapply(tables, function(table) table$notes)
    states <- lapply(images, function(plot) plot$state)
    private$.data$a[1] <- Inf
    expect_error(run(), "Infinite biomarker measurements")
    # A refused run leaves the previous results for jamovi to grey.
    expect_identical(lapply(tables, function(table) table$asDF), cells)
    expect_identical(lapply(tables, function(table) table$notes), notes)
    expect_identical(lapply(images, function(plot) plot$state), states)

    private$.data <- d
    run()
    expect_equal(vapply(tables, function(table) table$rowCount, numeric(1)), rows_before)
    expect_true(all(vapply(images, function(plot) !is.null(plot$state), logical(1))))
    expect_gt(nchar(analysis$results$summary$content), nchar("<div></div>"))
})

test_that("all casewise offsets beyond the margin do not establish a mean-ratio effect", {
    ref <- c(0.1, 89, 89.5, 90, 90.5, 91)
    d <- data.frame(ref = ref, a = ref + 4.6)
    # Ratio = 4.6 / mean(ref). Transform the denominator's 95% t interval.
    denominator <- stats::t.test(ref)$conf.int
    ci <- sort(100 * 4.6 / denominator)
    expect_true(ci[1] < 5 && ci[2] > 5)
    res <- ClinicoPath::ihcheterogeneity(d, wholesection = "ref", biopsy1 = "a",
        analysis_type = "reproducibility", showInterpretation = TRUE)
    expect_match(res$samplingbiastable$asDF$clinical_impact[1], "not ruled out", fixed = TRUE)
})

test_that("compartment bias requires an identical measurement set within each patient", {
    ref <- seq(16.5, 49.5, by = 3)
    a <- ref + rep(c(4, 6, 8), 4)
    b <- ref + rep(c(-6, -5, -4), 4)
    b[c(4:6, 9:12)] <- NA
    d <- data.frame(ref, a, b, group = factor(rep(c("A", "B"), each = 6)))
    res <- ClinicoPath::ihcheterogeneity(d, wholesection = "ref", biopsy1 = "a",
        biopsy2 = "b", spatial_id = "group", compareCompartments = TRUE,
        analysis_type = "reproducibility")
    cells <- res$compartmentComparison$asDF
    bias <- cells[grepl("^Mean Bias", cells$metric), ]
    expect_equal(bias$compartment, c("A", "B"))
    expect_equal(bias$value[1], mean(c(-1, 0.5, 2)))
    expect_true(is.na(bias$value[2]))
    expect_match(bias$comparison[2], "Too few cases with every selected region", fixed = TRUE)
})

test_that("a zero average difference with an unbounded ratio interval remains inconclusive", {
    ref <- c(1.1, 1.2, 1.3, 1.4, 1.5, 80)
    differences <- rep(c(-1, 1), 3)
    d <- data.frame(ref = ref, a = ref + differences)
    expect_true(stats::t.test(ref, conf.level = 0.90)$conf.int[1] < 0)
    res <- ClinicoPath::ihcheterogeneity(d, wholesection = "ref", biopsy1 = "a",
        analysis_type = "reproducibility", showReportSentences = TRUE)
    expect_equal(res$samplingbiastable$asDF$mean_diff[1], mean(differences), tolerance = 1e-12)
    expect_false(grepl("equalled its comparison in every case", res$report_sentences$content, fixed = TRUE))
    expect_match(res$report_sentences$content, "systematic difference", ignore.case = TRUE)
})

test_that("a supported constant offset shows the transformed denominator interval", {
    ref <- seq(20.5, 70.5, length.out = 30)
    d <- data.frame(ref = ref, a = ref + 5)
    ci <- sort(100 * 5 / stats::t.test(ref)$conf.int)
    res <- ClinicoPath::ihcheterogeneity(d, wholesection = "ref", biopsy1 = "a",
        analysis_type = "reproducibility", showReportSentences = TRUE)
    impact <- res$samplingbiastable$asDF$clinical_impact[1]
    expect_true(ci[1] > 5)
    expect_match(impact, sprintf("95%% CI %.1f%% to %.1f%%", ci[1], ci[2]), fixed = TRUE)
    expect_match(impact, "beyond the 5% margin", fixed = TRUE)
})

test_that("distinct region pairs retain separate correlations when names contain separators", {
    d <- data.frame(a = c(11.1, 22.2, 18.3, 35.4, 37.5, 44.6, 65.7, 79.8),
                    b = c(14.1, 43.2, 27.3, 19.4, 70.5, 61.6, 57.7, 67.8),
                    c = c(91.1, 75.2, 56.3, 53.4, 25.5, 31.6, 40.7, 16.8),
                    e = c(84.1, 76.2, 67.3, 33.4, 44.5, 52.6, 11.7, 29.8))
    names(d) <- c("A / B", "C", "A", "B / C")
    expected <- as.vector(utils::combn(d, 2, function(pair)
        stats::cor(pair[[1]], pair[[2]], method = "spearman")))
    res <- ClinicoPath::ihcheterogeneity(d, biopsies = names(d), analysis_type = "reproducibility")
    repro <- res$reproducibilitytable$asDF
    pairs <- startsWith(repro$metric, "Spearman correlation")
    expect_equal(sum(pairs), 6L)
    expect_equal(length(unique(repro$metric[pairs])), 6L)
    expect_equal(repro$value[pairs], expected)
    expect_equal(repro$value[repro$metric == "Mean Inter-Regional Correlation"], mean(expected))
})
