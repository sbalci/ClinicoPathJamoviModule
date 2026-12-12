# Pure, file-level computation helpers for wsiaccuracy.
# File-level helpers never call .(); all user-visible text is translated in R/wsiaccuracy.b.R.

.wsiCellBlank <- function(x) {
    if (length(x) != 1L || is.na(x) || !is.finite(x)) "" else x
}

.wsiSafeCellText <- function(x) {
    # jamovi parses table cells as HTML, so leading "<tag" can render blank.
    gsub("<(?=[A-Za-z/!?])", "< ", as.character(x), perl = TRUE)
}

.wsiNormalizeVector <- function(x) {
    raw <- as.character(x)
    is_blank <- !is.na(raw) & !nzchar(trimws(raw))
    raw[is_blank] <- NA_character_

    defined_levels <- if (is.factor(x)) {
        lv <- levels(x)
        lv[!is.na(lv) & nzchar(trimws(lv))]
    } else {
        character(0)
    }

    list(
        values = raw,
        n_blank = sum(is_blank),
        defined_levels = defined_levels
    )
}

.wsiOrderLevels <- function(values, preferred_levels = character(0)) {
    observed <- unique(values[!is.na(values)])
    if (length(observed) == 0L)
        return(character(0))
    ordered_known <- preferred_levels[preferred_levels %in% observed]
    remainder <- sort(setdiff(observed, ordered_known))
    c(ordered_known, remainder)
}

.wsiComputeBenchmark <- function(truth,
                                 pred,
                                 truth_defined_levels = character(0),
                                 pred_defined_levels = character(0),
                                 macro_f1_scope = "truth_classes",
                                 zero_division = "na") {
    n <- length(truth)
    if (n == 0L || length(pred) != n) {
        return(NULL)
    }

    truth_classes <- .wsiOrderLevels(truth, truth_defined_levels)
    pred_classes <- .wsiOrderLevels(pred, pred_defined_levels)
    k <- length(truth_classes)
    extra_pred_classes <- setdiff(pred_classes, truth_classes)
    unused_truth_levels <- setdiff(truth_defined_levels, truth_classes)
    all_levels <- c(truth_classes, extra_pred_classes)

    cm <- table(
        factor(truth, levels = all_levels),
        factor(pred, levels = all_levels)
    )

    n_num <- as.numeric(n)
    row_totals <- as.numeric(rowSums(cm))
    col_totals <- as.numeric(colSums(cm))
    names(row_totals) <- all_levels
    names(col_totals) <- all_levels

    diag_counts <- as.numeric(diag(cm))
    c_correct <- sum(diag_counts)
    acc <- c_correct / n_num

    truth_counts <- row_totals[truth_classes]
    maj_idx <- which.max(truth_counts)
    maj_class <- truth_classes[maj_idx]
    maj_baseline <- truth_counts[maj_idx] / n_num
    acc_gain <- acc - maj_baseline

    # Exact one-sided binomial test of H0: acc <= maj_baseline vs H1: acc > maj_baseline
    nir_p <- if (c_correct <= 0) {
        1
    } else if (maj_baseline >= 1) {
        1
    } else {
        stats::pbinom(c_correct - 1, size = n_num, prob = maj_baseline, lower.tail = FALSE)
    }

    rnd_baseline <- if (k > 0L) 1 / as.numeric(k) else NA_real_

    n_all <- length(all_levels)
    recalls <- rep(NA_real_, n_all)
    precisions <- rep(NA_real_, n_all)
    f1s <- rep(NA_real_, n_all)

    for (i in seq_len(n_all)) {
        cls <- all_levels[i]
        tp <- as.numeric(cm[cls, cls])
        sup <- row_totals[[cls]]
        prd <- col_totals[[cls]]

        recalls[i] <- if (sup > 0) tp / sup else NA_real_
        precisions[i] <- if (prd > 0) {
            tp / prd
        } else if (identical(zero_division, "zero")) {
            0
        } else {
            NA_real_
        }
        f1s[i] <- if ((sup + prd) > 0) (2 * tp) / (sup + prd) else NA_real_
    }

    per_class <- data.frame(
        class_name = all_levels,
        in_truth = all_levels %in% truth_classes,
        support = as.integer(row_totals),
        prevalence = row_totals / n_num,
        predicted_n = as.integer(col_totals),
        pred_share = col_totals / n_num,
        recall = recalls,
        precision = precisions,
        f1 = f1s,
        stringsAsFactors = FALSE
    )

    truth_mask <- per_class$in_truth
    bacc <- mean(per_class$recall[truth_mask])
    bacc_gain <- bacc - rnd_baseline

    macro_f1 <- if (identical(macro_f1_scope, "all_observed")) {
        mean(per_class$f1)
    } else {
        mean(per_class$f1[truth_mask])
    }

    # Proportion-scaled Gorodkin multiclass MCC (prevents 32-bit integer overflow for large N)
    n_truth_used <- sum(row_totals > 0)
    n_pred_used <- sum(col_totals > 0)
    if (n_truth_used < 2L || n_pred_used < 2L) {
        mcc <- 0
    } else {
        p_mat <- cm / n_num
        t_p <- rowSums(p_mat)
        p_p <- colSums(p_mat)
        d1 <- max(0, 1 - sum(p_p^2))
        d2 <- max(0, 1 - sum(t_p^2))
        if (d1 > 0 && d2 > 0) {
            mcc_raw <- (sum(diag(p_mat)) - sum(p_p * t_p)) / (sqrt(d1) * sqrt(d2))
            mcc <- max(-1, min(1, mcc_raw))
        } else {
            mcc <- 0
        }
    }

    top_pred_idx <- which.max(col_totals)
    top_pred_class <- all_levels[top_pred_idx]
    top_pred_share <- col_totals[top_pred_idx] / n_num

    zero_pred_truth <- truth_classes[col_totals[truth_classes] == 0]
    zero_recall_truth <- per_class$class_name[truth_mask & !is.na(per_class$recall) & per_class$recall == 0]
    n_overlap <- length(intersect(truth_classes, pred_classes))

    list(
        n = as.integer(n),
        classes = as.integer(k),
        truth_classes = truth_classes,
        pred_classes = pred_classes,
        extra_pred_classes = extra_pred_classes,
        unused_truth_levels = unused_truth_levels,
        all_levels = all_levels,
        cm = cm,
        acc = acc,
        maj_class = maj_class,
        maj_baseline = maj_baseline,
        acc_gain = acc_gain,
        nir_p = nir_p,
        bacc = bacc,
        rnd_baseline = rnd_baseline,
        bacc_gain = bacc_gain,
        macro_f1 = macro_f1,
        mcc = mcc,
        top_pred_class = top_pred_class,
        top_pred_share = top_pred_share,
        n_pred_used = as.integer(n_pred_used),
        zero_pred_truth = zero_pred_truth,
        zero_recall_truth = zero_recall_truth,
        n_overlap = as.integer(n_overlap),
        min_support = as.integer(min(truth_counts)),
        per_class = per_class
    )
}

.wsiClassifyDiagnostic <- function(res, collapse_threshold = 0.95, min_bacc_gain = 0.02) {
    if (res$n_overlap == 0L) {
        return("disjoint_labels")
    }
    if (res$n_pred_used <= 1L) {
        return("single_class_collapse")
    }
    has_collapse_symptom <- (res$bacc_gain <= min_bacc_gain) ||
        (length(res$zero_recall_truth) > 0L) ||
        (res$mcc <= 0.10)
    if (res$top_pred_share >= collapse_threshold && has_collapse_symptom) {
        return("majority_collapse")
    }
    if (res$bacc_gain <= min_bacc_gain) {
        return("near_chance")
    }
    if (length(res$zero_pred_truth) > 0L) {
        return("omitted_classes")
    }
    "ok"
}

.wsiBootstrapMetrics <- function(truth,
                                 pred,
                                 clusters = NULL,
                                 macro_f1_scope = "truth_classes",
                                 samples = 500L,
                                 conf_level = 0.95,
                                 seed = 42L,
                                 checkpoint = NULL) {
    boot_df <- data.frame(
        truth = truth,
        pred = pred,
        stringsAsFactors = FALSE
    )

    stat_fn <- function(d) {
        if (length(unique(d$truth)) < 2L) {
            return(c(
                Accuracy = NA_real_,
                "Balanced Accuracy" = NA_real_,
                "Macro-F1" = NA_real_,
                "Multiclass MCC" = NA_real_
            ))
        }
        m <- .wsiComputeBenchmark(
            truth = d$truth,
            pred = d$pred,
            macro_f1_scope = macro_f1_scope,
            zero_division = "na"
        )
        c(
            Accuracy = m$acc,
            "Balanced Accuracy" = m$bacc,
            "Macro-F1" = m$macro_f1,
            "Multiclass MCC" = m$mcc
        )
    }

    res <- .readerResample(
        data = boot_df,
        statistic = stat_fn,
        clusters = clusters,
        samples = samples,
        confidence = conf_level,
        seed = seed,
        checkpoint = checkpoint
    )
    units <- if (is.null(clusters)) nrow(boot_df) else length(unique(clusters))
    res$units <- as.integer(units)
    # i18n-exempt: maps internal status identifiers from .readerResample(); translated in wsiaccuracy.b.R
    status_code_map <- c(
        "Percentile bootstrap" = "ok",
        "Fewer than two sampling units" = "few_units",
        "Point estimate is undefined" = "undef_point",
        "Undefined bootstrap draws; CI unavailable" = "undef_draws",
        "Constant bootstrap distribution; CI unavailable" = "const_draws"
    )
    mapped <- unname(status_code_map[res$status])
    res$status_code <- ifelse(is.na(mapped), "other", mapped)
    res
}
