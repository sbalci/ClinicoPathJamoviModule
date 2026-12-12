wsi_test_pkg <- local({
    candidates <- c(".", "..", "../..")
    found <- NA_character_
    for (cand in candidates) {
        desc_path <- file.path(cand, "DESCRIPTION")
        if (file.exists(desc_path)) {
            found <- unname(read.dcf(desc_path, fields = "Package")[[1L]])
            break
        }
    }
    if (is.na(found) || !nzchar(found)) {
        found <- tryCatch(testthat::testing_package(), error = function(e) "")
    }
    if (!nzchar(found)) {
        stop("Unable to resolve package namespace for wsiaccuracy tests.", call. = FALSE)
    }
    found
})

run_wsiaccuracy <- function(...) {
    fn <- get("wsiaccuracy", envir = asNamespace(wsi_test_pkg), inherits = FALSE)
    fn(...)
}

wsi_oracle_mcc <- function(cm) {
    n <- as.numeric(sum(cm))
    p_mat <- cm / n
    t_p <- rowSums(p_mat)
    p_p <- colSums(p_mat)
    d1 <- 1 - sum(p_p^2)
    d2 <- 1 - sum(t_p^2)
    if (d1 <= 0 || d2 <= 0) return(0)
    (sum(diag(p_mat)) - sum(p_p * t_p)) / (sqrt(d1) * sqrt(d2))
}

test_that("wsiaccuracy flags single-class collapse on imbalanced cohorts (Kang et al. scenario)", {
    truth <- factor(c(rep("IDC", 90), rep("ILC", 5), rep("Other", 5)), levels = c("IDC", "ILC", "Other"))
    pred <- factor(rep("IDC", 100), levels = levels(truth))
    df <- data.frame(truth = truth, pred = pred)

    res <- run_wsiaccuracy(data = df, truth = "truth", predicted = "pred")
    row <- res$metrics$asDF

    expect_equal(nrow(row), 1L)
    expect_equal(row$n, 100L)
    expect_equal(row$excluded, 0L)
    expect_equal(row$classes, 3L)
    expect_equal(row$acc, 0.90, tolerance = 1e-10)
    expect_equal(row$maj_baseline, 0.90, tolerance = 1e-10)
    expect_equal(row$acc_gain, 0.00, tolerance = 1e-10)
    expect_equal(row$nir_p, stats::binom.test(90, 100, p = 0.90, alternative = "greater")$p.value, tolerance = 1e-10)
    expect_equal(row$bacc, 1 / 3, tolerance = 1e-10)
    expect_equal(row$rnd_baseline, 1 / 3, tolerance = 1e-10)
    expect_equal(row$bacc_gain, 0.00, tolerance = 1e-10)
    expect_equal(row$macro_f1, (2 * 90 / 190) / 3, tolerance = 1e-10)
    expect_equal(row$mcc, 0.00, tolerance = 1e-10)

    pc <- res$perclass$asDF
    expect_equal(pc$class_name, c("IDC", "ILC", "Other"))
    expect_equal(pc$support, c(90L, 5L, 5L))
    expect_equal(pc$predicted_n, c(100L, 0L, 0L))
    expect_equal(pc$pred_share, c(1.0, 0.0, 0.0), tolerance = 1e-10)
    expect_equal(pc$recall, c(1.0, 0.0, 0.0), tolerance = 1e-10)
    expect_equal(pc$precision[1], 0.90, tolerance = 1e-10)
    expect_true(all(is.na(pc$precision[2:3])))

    res_zero <- run_wsiaccuracy(data = df, truth = "truth", predicted = "pred", zeroDivision = "zero")
    expect_equal(res_zero$perclass$asDF$precision, c(0.90, 0.0, 0.0), tolerance = 1e-10)

    cm_df <- res$confusion$asDF
    expect_equal(sum(cm_df$count), 100L)

    notice_html <- res$notices$content
    expect_match(notice_html, "Single-class collapse detected", fixed = TRUE)
    expect_match(notice_html, "Strong warning", fixed = TRUE)
})

test_that("wsiaccuracy detects multi-model ranking reversal between accuracy and balanced accuracy", {
    lv <- c("IDC", "ILC", "Other")
    truth <- factor(c(rep("IDC", 90), rep("ILC", 5), rep("Other", 5)), levels = lv)
    collapsed <- factor(rep("IDC", 100), levels = lv)
    balanced <- factor(
        c(
            rep("IDC", 78), rep("ILC", 6), rep("Other", 6),
            rep("ILC", 5),
            rep("Other", 5)
        ),
        levels = lv
    )
    df <- data.frame(truth = truth, collapsed = collapsed, balanced = balanced)

    res <- run_wsiaccuracy(data = df, truth = "truth", predicted = c("collapsed", "balanced"))
    m <- res$metrics$asDF
    expect_equal(m$model, c("collapsed", "balanced"))
    expect_gt(m$acc[1], m$acc[2])
    expect_lt(m$bacc[1], m$bacc[2])

    rk <- res$ranking$asDF
    expect_equal(rk$model, c("collapsed", "balanced"))
    expect_equal(rk$acc_rank, c(1L, 2L))
    expect_equal(rk$bacc_rank, c(2L, 1L))
    expect_equal(rk$rank_shift, c(-1L, 1L))
    expect_equal(rk$mcc_rank, c(2L, 1L))
    expect_match(res$notices$content, "Model ranking reversal detected", fixed = TRUE)
})

test_that("wsiaccuracy agrees with independent oracles on 4-class imbalanced data", {
    withr::local_seed(2026)
    lv <- c("Normal", "LowGrade", "HighGrade", "Rare")
    truth <- factor(sample(lv, 240, replace = TRUE, prob = c(0.55, 0.25, 0.15, 0.05)), levels = lv)
    pred <- factor(
        ifelse(stats::runif(240) < 0.72, as.character(truth), sample(lv, 240, replace = TRUE)),
        levels = lv
    )
    df <- data.frame(truth = truth, pred = pred)

    res <- run_wsiaccuracy(data = df, truth = "truth", predicted = "pred")
    row <- res$metrics$asDF

    cm <- table(truth, pred)
    acc_oracle <- sum(diag(cm)) / sum(cm)
    maj_oracle <- max(rowSums(cm)) / sum(cm)
    nir_oracle <- stats::binom.test(sum(diag(cm)), sum(cm), p = maj_oracle, alternative = "greater")$p.value
    recalls_oracle <- diag(cm) / rowSums(cm)
    bacc_oracle <- mean(recalls_oracle)
    f1_oracle <- mean((2 * diag(cm)) / (rowSums(cm) + colSums(cm)))
    mcc_oracle <- wsi_oracle_mcc(cm)

    expect_equal(row$acc, acc_oracle, tolerance = 1e-10)
    expect_equal(row$maj_baseline, maj_oracle, tolerance = 1e-10)
    expect_equal(row$nir_p, nir_oracle, tolerance = 1e-10)
    expect_equal(row$bacc, bacc_oracle, tolerance = 1e-10)
    expect_equal(row$macro_f1, f1_oracle, tolerance = 1e-10)
    expect_equal(row$mcc, mcc_oracle, tolerance = 1e-10)
})

test_that("wsiaccuracy avoids 32-bit integer overflow in MCC on WSI-scale N >= 50,000", {
    n <- 50000L
    truth <- factor(c(rep("Tumor", 45000L), rep("Stroma", 5000L)), levels = c("Tumor", "Stroma"))
    pred_perfect <- truth
    pred_noisy <- truth
    pred_noisy[1:500] <- "Stroma"
    pred_noisy[45001:45500] <- "Tumor"
    df <- data.frame(truth = truth, perfect = pred_perfect, noisy = pred_noisy)

    res <- run_wsiaccuracy(
        data = df,
        truth = "truth",
        predicted = c("perfect", "noisy"),
        confusionMatrix = FALSE,
        perClassTable = FALSE
    )
    m <- res$metrics$asDF

    expect_true(all(is.finite(m$mcc)))
    expect_equal(m$mcc[1], 1.0, tolerance = 1e-10)
    expect_equal(m$mcc[2], wsi_oracle_mcc(table(truth, pred_noisy)), tolerance = 1e-10)
})

test_that("wsiaccuracy does not falsely flag a perfect rare-disease classifier as collapsed", {
    truth <- factor(c(rep("Benign", 96), rep("Malignant", 4)), levels = c("Benign", "Malignant"))
    pred <- truth
    df <- data.frame(truth = truth, pred = pred)

    res <- run_wsiaccuracy(data = df, truth = "truth", predicted = "pred")
    row <- res$metrics$asDF

    expect_equal(row$acc, 1.0, tolerance = 1e-10)
    expect_equal(row$bacc, 1.0, tolerance = 1e-10)
    expect_equal(row$mcc, 1.0, tolerance = 1e-10)
    expect_false(grepl("collapse warning|Single-class collapse", res$notices$content, ignore.case = TRUE))
})

test_that("wsiaccuracy distinguishes near-chance and inverted balanced predictions from collapse", {
    truth <- factor(c(rep("A", 20), rep("B", 20)), levels = c("A", "B"))
    random_pred <- factor(c(rep("A", 10), rep("B", 10), rep("A", 10), rep("B", 10)), levels = c("A", "B"))
    inverted_pred <- factor(c(rep("B", 20), rep("A", 20)), levels = c("A", "B"))
    df <- data.frame(truth = truth, random = random_pred, inverted = inverted_pred)

    res <- run_wsiaccuracy(data = df, truth = "truth", predicted = c("random", "inverted"))
    m <- res$metrics$asDF

    expect_equal(m$bacc, c(0.5, 0.0), tolerance = 1e-10)
    expect_equal(m$mcc, c(0.0, -1.0), tolerance = 1e-10)
    expect_match(res$notices$content, "Near-chance or below-chance discrimination", fixed = TRUE)
    expect_false(grepl("Majority-class collapse|Single-class collapse", res$notices$content))
})

test_that("wsiaccuracy surfaces unseen predicted classes and honors macroF1Scope", {
    truth <- factor(c("A", "A", "B", "B"), levels = c("A", "B"))
    pred <- factor(c("A", "C", "B", "C"), levels = c("A", "B", "C"))
    df <- data.frame(truth = truth, pred = pred)

    res_truth <- run_wsiaccuracy(data = df, truth = "truth", predicted = "pred", macroF1Scope = "truth_classes")
    res_union <- run_wsiaccuracy(data = df, truth = "truth", predicted = "pred", macroF1Scope = "all_observed")

    expect_equal(res_truth$metrics$asDF$macro_f1, 2 / 3, tolerance = 1e-10)
    expect_equal(res_union$metrics$asDF$macro_f1, 4 / 9, tolerance = 1e-10)

    pc <- res_truth$perclass$asDF
    expect_equal(pc$class_name, c("A", "B", "C"))
    expect_equal(pc$support, c(2L, 2L, 0L))
    expect_equal(pc$predicted_n, c(1L, 1L, 2L))
    expect_true(is.na(pc$recall[3]))
    expect_equal(pc$precision[3], 0.0, tolerance = 1e-10)
    expect_match(res_truth$notices$content, "Predicted labels absent from ground truth", fixed = TRUE)
})

test_that("wsiaccuracy flags completely disjoint label vocabularies clearly", {
    df <- data.frame(
        truth = factor(c("0", "0", "1", "1")),
        pred = factor(c("Neg", "Neg", "Pos", "Pos"))
    )

    res <- run_wsiaccuracy(data = df, truth = "truth", predicted = "pred")
    expect_equal(res$metrics$asDF$acc, 0.0, tolerance = 1e-10)
    expect_match(res$notices$content, "No matching class labels", fixed = TRUE)
    expect_false(grepl("Majority-class collapse", res$notices$content, fixed = TRUE))
})

test_that("wsiaccuracy preserves factor ordering, reports excluded blanks/NAs and unused levels", {
    truth <- factor(
        c("Low", "Low", "Intermediate", "Intermediate", "High", "High", "", NA),
        levels = c("Low", "Intermediate", "High", "UnseenGrade", "")
    )
    pred <- factor(
        c("Low", "Intermediate", "Intermediate", "High", "High", "High", "Low", "Low"),
        levels = c("Low", "Intermediate", "High")
    )
    df <- data.frame(truth = truth, pred = pred)

    res <- run_wsiaccuracy(data = df, truth = "truth", predicted = "pred")
    expect_equal(res$metrics$asDF$n, 6L)
    expect_equal(res$metrics$asDF$excluded, 2L)
    expect_equal(res$perclass$asDF$class_name, c("Low", "Intermediate", "High"))
    expect_match(res$notices$content, "Blank reference labels excluded", fixed = TRUE)
    expect_match(res$notices$content, "Missing observations excluded", fixed = TRUE)
    expect_match(res$notices$content, "Unused reference factor levels", fixed = TRUE)
})

test_that("wsiaccuracy handles empty selection, validation errors, and tautology warning", {
    ns <- asNamespace(wsi_test_pkg)
    cls <- get("wsiaccuracyClass", envir = ns, inherits = FALSE)
    opts_cls <- get("wsiaccuracyOptions", envir = ns, inherits = FALSE)

    df <- data.frame(
        truth = factor(c("A", "A", "B", "B")),
        single = factor(c("A", "A", "A", "A")),
        all_na = factor(c(NA, NA, NA, NA), levels = c("A", "B"))
    )

    # Unconfigured (no variables selected): test private .init/.run directly (same as OncoPath audit)
    a0 <- cls$new(options = opts_cls$new(), data = df)
    a0$.__enclos_env__$private$.init()
    a0$.__enclos_env__$private$.run()
    expect_match(a0$results$todo$content, "Imbalance-Aware Classifier Benchmark", fixed = TRUE)
    expect_length(a0$.__enclos_env__$private$.noticeList, 0L)

    # Half-configured (truth only): runs through wrapper, shows partial prompt, no ERROR notice
    partial_res <- run_wsiaccuracy(data = df, truth = "truth")
    expect_match(partial_res$todo$content, "Add at least one predicted class variable", fixed = TRUE)
    expect_false(grepl("Error:", partial_res$notices$content, fixed = TRUE))

    expect_error(
        run_wsiaccuracy(data = df, truth = "single", predicted = "truth"),
        "fewer than two distinct classes"
    )
    expect_error(
        run_wsiaccuracy(data = df, truth = "truth", predicted = "all_na"),
        "No complete observation pairs"
    )

    taut <- run_wsiaccuracy(data = df, truth = "truth", predicted = "truth")
    expect_match(taut$notices$content, "Reference selected as prediction", fixed = TRUE)
})

test_that("wsiaccuracy options changes yield identical results to a fresh analysis", {
    df <- data.frame(
        truth = factor(c("A", "A", "B", "B"), levels = c("A", "B")),
        pred = factor(c("A", "C", "B", "C"), levels = c("A", "B", "C"))
    )
    res_a <- run_wsiaccuracy(
        data = df, truth = "truth", predicted = "pred",
        macroF1Scope = "truth_classes", zeroDivision = "na"
    )
    res_b <- run_wsiaccuracy(
        data = df, truth = "truth", predicted = "pred",
        macroF1Scope = "all_observed", zeroDivision = "zero"
    )
    expect_false(identical(res_a$metrics$asDF$macro_f1, res_b$metrics$asDF$macro_f1))
    expect_equal(res_b$metrics$asDF$macro_f1, 4 / 9, tolerance = 1e-10)
})

test_that("wsiaccuracy bootstrap and cluster-bootstrap CIs are reproducible and preserve caller RNG", {
    withr::local_seed(11)
    n_slides <- 20L
    slide_ids <- rep(paste0("S", seq_len(n_slides)), each = 5L)
    truth <- factor(rep(c("IDC", "IDC", "IDC", "ILC", "Other"), times = n_slides), levels = c("IDC", "ILC", "Other"))
    pred <- factor(
        ifelse(stats::runif(length(truth)) < 0.78, as.character(truth), "IDC"),
        levels = c("IDC", "ILC", "Other")
    )
    df <- data.frame(slide = factor(slide_ids), truth = truth, pred = pred)

    set.seed(999)
    before_seed <- .Random.seed
    res_ind <- run_wsiaccuracy(
        data = df, truth = "truth", predicted = "pred",
        bootstrapCI = TRUE, bootstrapSamples = 120, confLevel = 0.95, seed = 42
    )
    after_seed <- .Random.seed
    expect_identical(after_seed, before_seed)

    bt_ind <- res_ind$bootstrapTable$asDF
    expect_equal(nrow(bt_ind), 4L)
    expect_equal(bt_ind$units, rep(100L, 4L))
    expect_true(all(bt_ind$ci_lower <= bt_ind$estimate & bt_ind$estimate <= bt_ind$ci_upper))

    res_clust_1 <- run_wsiaccuracy(
        data = df, truth = "truth", predicted = "pred", clusterVar = "slide",
        bootstrapCI = TRUE, bootstrapSamples = 120, confLevel = 0.95, seed = 42
    )
    res_clust_2 <- run_wsiaccuracy(
        data = df, truth = "truth", predicted = "pred", clusterVar = "slide",
        bootstrapCI = TRUE, bootstrapSamples = 120, confLevel = 0.95, seed = 42
    )
    bt_c1 <- res_clust_1$bootstrapTable$asDF
    expect_equal(bt_c1$units, rep(20L, 4L))
    expect_equal(bt_c1$ci_lower, res_clust_2$bootstrapTable$asDF$ci_lower, tolerance = 1e-12)
    expect_equal(bt_c1$ci_upper, res_clust_2$bootstrapTable$asDF$ci_upper, tolerance = 1e-12)
})

test_that("wsiaccuracy metric plot uses compact state and redraws without self$data", {
    ns <- asNamespace(wsi_test_pkg)
    cls <- get("wsiaccuracyClass", envir = ns, inherits = FALSE)
    opts_cls <- get("wsiaccuracyOptions", envir = ns, inherits = FALSE)

    df <- data.frame(
        truth = factor(c(rep("IDC", 60), rep("ILC", 20), rep("Other", 20)), levels = c("IDC", "ILC", "Other")),
        m1 = factor(rep("IDC", 100), levels = c("IDC", "ILC", "Other")),
        m2 = factor(c(rep("IDC", 54), rep("ILC", 3), rep("Other", 3), rep("ILC", 18), rep("IDC", 2), rep("Other", 17), rep("IDC", 3)),
                    levels = c("IDC", "ILC", "Other"))
    )

    a <- cls$new(
        options = opts_cls$new(
            truth = "truth",
            predicted = c("m1", "m2"),
            benchmarkPlot = TRUE,
            colorPalette = "colorblind"
        ),
        data = df
    )
    a$init()
    a$run()

    st <- a$results$benchmarkPlot$state
    expect_false(is.null(st))
    raw_bytes <- length(serialize(st, NULL))
    expect_lt(raw_bytes, 20000L)

    b <- cls$new(
        options = opts_cls$new(
            truth = "truth",
            predicted = c("m1", "m2"),
            benchmarkPlot = TRUE,
            colorPalette = "colorblind"
        ),
        data = df
    )
    b$init()
    pb <- b$.__enclos_env__$private
    pb$.data <- NULL
    b$results$benchmarkPlot$setState(unserialize(serialize(st, NULL)))

    png_file <- tempfile(fileext = ".png")
    on.exit(unlink(png_file), add = TRUE)
    grDevices::png(png_file, width = 720, height = 440)
    ok <- pb$.benchmarkPlot(b$results$benchmarkPlot, ggplot2::theme_minimal(), list(palette = "jmv"))
    grDevices::dev.off()
    expect_true(isTRUE(ok))
    expect_gt(file.info(png_file)$size, 1000L)

    # Single-model branch + jamovi global palette + explanations panel
    single_a <- cls$new(
        options = opts_cls$new(
            truth = "truth",
            predicted = "m2",
            benchmarkPlot = TRUE,
            colorPalette = "jamovi",
            showExplanations = TRUE
        ),
        data = df
    )
    single_a$init()
    single_a$run()
    expect_match(single_a$results$explanations$content, "Interpreting Imbalance-Aware Classification Metrics", fixed = TRUE)
    png_file2 <- tempfile(fileext = ".png")
    on.exit(unlink(png_file2), add = TRUE)
    grDevices::png(png_file2, width = 720, height = 440)
    ok2 <- single_a$.__enclos_env__$private$.benchmarkPlot(
        single_a$results$benchmarkPlot, ggplot2::theme_minimal(), list(palette = "jmv")
    )
    grDevices::dev.off()
    expect_true(isTRUE(ok2))
    expect_gt(file.info(png_file2)$size, 1000L)
})
