# Imbalance-Aware Classifier Benchmark (wsiaccuracy)
# Evaluates categorical classifiers on imbalanced pathology / WSI cohorts per
# Kang et al. (2026), Brodersen et al. (2010), Gorodkin (2004), and Chicco & Jurman (2020).

wsiaccuracyClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "wsiaccuracyClass",
    inherit = wsiaccuracyBase,
    private = list(
        .noticeList = list(),

        .addNotice = function(type, title, content) {
            private$.noticeList <- notice_append(private$.noticeList, type, title, content)
            private$.renderNotices()
        },

        .renderNotices = function() {
            self$results$notices$setVisible(length(private$.noticeList) > 0L)
            self$results$notices$setContent(notice_panel_html(self, private$.noticeList))
        },

        .init = function() {
            private$.noticeList <- list()
            private$.renderNotices()

            has_truth <- !is.null(self$options$truth)
            preds <- self$options$predicted
            has_preds <- !is.null(preds) && length(preds) > 0L

            if (!has_truth || !has_preds) {
                self$results$todo$setVisible(TRUE)
                self$results$todo$setContent(private$.buildTodoHtml(has_truth, has_preds))
            } else {
                self$results$todo$setVisible(FALSE)
                self$results$todo$setContent("<div></div>")
            }

            # Option-driven visibility for multi-model ranking table
            self$results$ranking$setVisible(
                isTRUE(self$options$rankingComparison) && has_preds && length(preds) >= 2L
            )

            # Scaffold fixed per-model rows in .init() to avoid visible table jumps in jamovi
            metrics_tbl <- self$results$metrics
            if (has_preds) {
                for (model_name in preds) {
                    metrics_tbl$addRow(rowKey = model_name, values = list(
                        model = .wsiSafeCellText(model_name)
                    ))
                }
            }

            if (isTRUE(self$options$rankingComparison) && has_preds && length(preds) >= 2L) {
                ranking_tbl <- self$results$ranking
                for (model_name in preds) {
                    ranking_tbl$addRow(rowKey = model_name, values = list(
                        model = .wsiSafeCellText(model_name)
                    ))
                }
            }

            if (isTRUE(self$options$bootstrapCI) && has_preds) {
                boot_tbl <- self$results$bootstrapTable
                metric_keys <- c("Accuracy", "Balanced Accuracy", "Macro-F1", "Multiclass MCC")
                metric_labels <- c(
                    .("Accuracy"),
                    .("Balanced accuracy"),
                    .("Macro-F1"),
                    .("Multiclass MCC")
                )
                for (model_name in preds) {
                    for (j in seq_along(metric_keys)) {
                        boot_tbl$addRow(
                            rowKey = paste0(model_name, "::", metric_keys[j]),
                            values = list(
                                model = .wsiSafeCellText(model_name),
                                metric = metric_labels[j]
                            )
                        )
                    }
                }
            }

            if (isTRUE(self$options$showExplanations)) {
                private$.populateExplanations()
            }
        },

        .buildTodoHtml = function(has_truth, has_preds) {
            heading <- .("Imbalance-Aware Classifier Benchmark")
            intro <- .("Select a reference (ground truth) class variable and one or more predicted class variables to evaluate classifier performance under class imbalance.")
            step1 <- .("Reference / Ground Truth Class: assign the categorical diagnostic gold standard.")
            step2 <- .("Predicted Class: assign one or more model prediction columns to compare accuracy against balanced accuracy, macro-F1, and multiclass MCC.")
            step3 <- .("Slide / Patient Cluster ID (optional): supply a grouping ID to compute cluster-level bootstrap confidence intervals when multiple patches or questions come from the same slide or patient.")
            partial_note <- if (has_truth && !has_preds) {
                .("Reference class is selected. Add at least one predicted class variable to run the benchmark.")
            } else if (!has_truth && has_preds) {
                .("Predicted class variable selected. Add a reference / ground truth class variable to run the benchmark.")
            } else {
                ""
            }
            partial_html <- if (nzchar(partial_note)) {
                paste0("<p><strong>", htmltools::htmlEscape(partial_note), "</strong></p>")
            } else {
                ""
            }
            paste0(
                "<div style='padding: 12px; border-left: 4px solid #60a5fa; ",
                "background-color: rgba(37, 99, 235, 0.06); color: inherit; border-radius: 4px;'>",
                "<h4 style='margin-top: 0; color: inherit;'>", htmltools::htmlEscape(heading), "</h4>",
                "<p>", htmltools::htmlEscape(intro), "</p>",
                partial_html,
                "<ul style='margin-bottom: 0;'>",
                "<li>", htmltools::htmlEscape(step1), "</li>",
                "<li>", htmltools::htmlEscape(step2), "</li>",
                "<li>", htmltools::htmlEscape(step3), "</li>",
                "</ul></div>"
            )
        },

        .populateExplanations = function() {
            title <- .("Interpreting Imbalance-Aware Classification Metrics")
            p_acc <- .("Raw accuracy vs. majority baseline: on imbalanced pathology benchmarks, predicting only the dominant class achieves raw accuracy equal to the majority-class prevalence (the no-information rate). Accuracy gain (Accuracy - Majority Baseline) and the exact one-sided binomial test assess whether raw accuracy actually exceeds always guessing the majority class.")
            p_bacc <- .("Balanced accuracy vs. random baseline (1/K): balanced accuracy is the unweighted average of per-class recall across all K observed reference classes. A classifier always predicting one of the observed reference classes scores exactly 1/K (BAcc Gain = 0), regardless of class imbalance. A classifier always predicting a label outside the reference classes scores 0.")
            p_f1_mcc <- .("Macro-F1 and multiclass MCC: macro-F1 weights every class equally via the harmonic mean of precision and recall; multiclass Matthews correlation coefficient (Gorodkin's RK) summarizes the full confusion matrix from -1 to +1, yielding 0 for single-class collapse and +1 only for perfect prediction across all classes.")
            p_collapse <- .("Collapse vs. chance diagnostics: a classifier is flagged for majority-class collapse only when predictions concentrate heavily in one class AND minority-class recall or baseline-adjusted discrimination fails. A well-calibrated classifier on a rare-event cohort with high minority recall is not flagged as collapsed.")
            p_cluster <- .("Cluster bootstrap intervals: when multiple tiles, regions, or VQA prompts come from the same slide or patient, provide a cluster ID so percentile bootstrap intervals resample whole slides or patients rather than treating correlated observations as independent.")

            self$results$explanations$setContent(paste0(
                "<div style='padding: 12px; border-left: 4px solid #94a3b8; ",
                "background-color: rgba(148, 163, 184, 0.08); color: inherit; border-radius: 4px;'>",
                "<h4 style='margin-top: 0; color: inherit;'>", htmltools::htmlEscape(title), "</h4>",
                "<p>", htmltools::htmlEscape(p_acc), "</p>",
                "<p>", htmltools::htmlEscape(p_bacc), "</p>",
                "<p>", htmltools::htmlEscape(p_f1_mcc), "</p>",
                "<p>", htmltools::htmlEscape(p_collapse), "</p>",
                "<p style='margin-bottom: 0;'>", htmltools::htmlEscape(p_cluster), "</p>",
                "</div>"
            ))
        },

        .validateOptions = function() {
            ct <- self$options$collapseThreshold
            if (!is.numeric(ct) || length(ct) != 1L || is.na(ct) || ct < 0.5 || ct > 1.0) {
                jmvcore::reject(
                    .("Single-class prediction share threshold must be between 0.5 and 1.0."),
                    code = "invalid_collapse_threshold"
                )
            }
            mg <- self$options$minBaccGain
            if (!is.numeric(mg) || length(mg) != 1L || is.na(mg) || mg < 0.0 || mg > 0.5) {
                jmvcore::reject(
                    .("Near-chance balanced accuracy gain margin must be between 0.0 and 0.5."),
                    code = "invalid_bacc_margin"
                )
            }
            cl <- self$options$confLevel
            if (!is.numeric(cl) || length(cl) != 1L || is.na(cl) || cl <= 0.5 || cl >= 1.0) {
                jmvcore::reject(
                    .("Confidence level must be strictly between 0.5 and 1.0."),
                    code = "invalid_conf_level"
                )
            }
            bs <- self$options$bootstrapSamples
            if (!is.numeric(bs) || length(bs) != 1L || is.na(bs) || bs < 100 || bs > 5000) {
                jmvcore::reject(
                    .("Bootstrap resamples must be between 100 and 5000."),
                    code = "invalid_bootstrap_samples"
                )
            }
        },

        .run = function() {
            private$.noticeList <- list()
            private$.renderNotices()

            truth_var <- self$options$truth
            pred_vars <- self$options$predicted
            if (is.null(truth_var) || is.null(pred_vars) || length(pred_vars) == 0L) {
                return()
            }

            private$.validateOptions()

            df <- self$data
            if (is.null(df) || nrow(df) == 0L) {
                jmvcore::reject(
                    .("The dataset contains no rows to evaluate."),
                    code = "empty_data"
                )
            }

            if (!(truth_var %in% names(df))) {
                jmvcore::reject(
                    jmvcore::format(
                        .("Reference variable '{var}' was not found in the dataset."),
                        var = truth_var
                    ),
                    code = "missing_truth_variable"
                )
            }
            missing_preds <- setdiff(pred_vars, names(df))
            if (length(missing_preds) > 0L) {
                jmvcore::reject(
                    jmvcore::format(
                        .("Predicted variable(s) not found in the dataset: {vars}."),
                        vars = paste(missing_preds, collapse = ", ")
                    ),
                    code = "missing_predicted_variable"
                )
            }

            cluster_var <- self$options$clusterVar
            cluster_norm <- NULL
            if (!is.null(cluster_var)) {
                if (!(cluster_var %in% names(df))) {
                    jmvcore::reject(
                        jmvcore::format(
                            .("Cluster variable '{var}' was not found in the dataset."),
                            var = cluster_var
                        ),
                        code = "missing_cluster_variable"
                    )
                }
                cluster_norm <- .wsiNormalizeVector(df[[cluster_var]])
                if (!isTRUE(self$options$bootstrapCI)) {
                    private$.addNotice(
                        "INFO",
                        .("Cluster ID inactive"),
                        .("A slide/patient cluster ID is selected, but bootstrap confidence intervals are turned off. Enable bootstrap confidence intervals under Uncertainty & Resampling to apply cluster resampling.")
                    )
                }
            }

            truth_norm <- .wsiNormalizeVector(df[[truth_var]])
            total_rows <- nrow(df)
            truth_non_na <- truth_norm$values[!is.na(truth_norm$values)]
            if (length(truth_non_na) == 0L) {
                jmvcore::reject(
                    .("Reference variable has no non-missing values."),
                    code = "empty_truth"
                )
            }
            if (length(unique(truth_non_na)) < 2L) {
                jmvcore::reject(
                    .("Reference variable contains fewer than two distinct classes; imbalance-aware classification benchmarking requires at least two ground-truth classes."),
                    code = "single_truth_class"
                )
            }
            if (truth_norm$n_blank > 0L) {
                private$.addNotice(
                    "INFO",
                    .("Blank reference labels excluded"),
                    jmvcore::format(
                        .("{n} blank or whitespace-only entries in '{var}' were treated as missing."),
                        n = truth_norm$n_blank,
                        var = truth_var
                    )
                )
            }

            macro_scope <- self$options$macroF1Scope
            zero_div <- self$options$zeroDivision
            collapse_thr <- as.numeric(self$options$collapseThreshold)
            bacc_margin <- as.numeric(self$options$minBaccGain)
            do_boot <- isTRUE(self$options$bootstrapCI)
            boot_samples <- as.integer(round(self$options$bootstrapSamples))
            conf_level <- as.numeric(self$options$confLevel)
            seed_val <- as.integer(round(self$options$seed))

            results_by_model <- list()
            valid_models <- character(0)

            for (model_name in pred_vars) {
                private$.checkpoint()

                if (identical(model_name, truth_var)) {
                    private$.addNotice(
                        "WARNING",
                        .("Reference selected as prediction"),
                        jmvcore::format(
                            .("'{model}' is identical to the reference variable '{truth}'; perfect agreement metrics are tautological."),
                            model = model_name,
                            truth = truth_var
                        )
                    )
                }

                pred_norm <- .wsiNormalizeVector(df[[model_name]])
                if (pred_norm$n_blank > 0L) {
                    private$.addNotice(
                        "INFO",
                        .("Blank predictions excluded"),
                        jmvcore::format(
                            .("{n} blank or whitespace-only entries in '{model}' were treated as missing."),
                            n = pred_norm$n_blank,
                            model = model_name
                        )
                    )
                }

                complete <- !is.na(truth_norm$values) & !is.na(pred_norm$values)
                if (do_boot && !is.null(cluster_norm)) {
                    complete <- complete & !is.na(cluster_norm$values)
                }

                n_complete <- sum(complete)
                n_excluded <- as.integer(total_rows - n_complete)

                if (n_complete == 0L) {
                    if (length(pred_vars) == 1L) {
                        jmvcore::reject(
                            jmvcore::format(
                                .("No complete observation pairs remain for '{model}' after excluding missing values."),
                                model = model_name
                            ),
                            code = "no_complete_cases"
                        )
                    }
                    self$results$metrics$setRow(rowKey = model_name, values = list(
                        model = .wsiSafeCellText(model_name),
                        n = 0L,
                        excluded = n_excluded,
                        classes = ""
                    ))
                    private$.addNotice(
                        "WARNING",
                        .("Model skipped: no complete cases"),
                        jmvcore::format(
                            .("'{model}' has 0 complete pairs with '{truth}' and was skipped."),
                            model = model_name,
                            truth = truth_var
                        )
                    )
                    next
                }

                truth_cc <- truth_norm$values[complete]
                pred_cc <- pred_norm$values[complete]
                if (isTRUE(self$options$nirTest) && !is.null(cluster_norm) &&
                    anyDuplicated(cluster_norm$values[complete & !is.na(cluster_norm$values)])) {
                    private$.addNotice(
                        "WARNING",
                        .("NIR test assumes independent observations"),
                        jmvcore::format(
                            .("For '{model}', repeated slide/patient IDs were detected. Do not interpret p (Acc > Maj) as valid inference for correlated rows; cluster bootstrap does not adjust this binomial p-value. Use cluster-aware inference for correlated observations."),
                            model = model_name
                        )
                    )
                }
                if (length(unique(truth_cc)) < 2L) {
                    if (length(pred_vars) == 1L) {
                        jmvcore::reject(
                            jmvcore::format(
                                .("Only one reference class remains in complete cases for '{model}'; at least two ground-truth classes are required."),
                                model = model_name
                            ),
                            code = "single_truth_class_complete"
                        )
                    }
                    private$.addNotice(
                        "WARNING",
                        .("Model skipped: single reference class"),
                        jmvcore::format(
                            .("Complete cases for '{model}' contain only one reference class and were skipped."),
                            model = model_name
                        )
                    )
                    next
                }

                res <- .wsiComputeBenchmark(
                    truth = truth_cc,
                    pred = pred_cc,
                    truth_defined_levels = truth_norm$defined_levels,
                    pred_defined_levels = pred_norm$defined_levels,
                    macro_f1_scope = macro_scope,
                    zero_division = zero_div
                )
                res$excluded <- n_excluded
                res$model <- model_name
                res$diag_code <- .wsiClassifyDiagnostic(res, collapse_thr, bacc_margin)

                if (do_boot) {
                    clust_cc <- if (!is.null(cluster_norm)) cluster_norm$values[complete] else NULL
                    res$boot <- .wsiBootstrapMetrics(
                        truth = truth_cc,
                        pred = pred_cc,
                        clusters = clust_cc,
                        macro_f1_scope = macro_scope,
                        samples = boot_samples,
                        conf_level = conf_level,
                        seed = seed_val,
                        checkpoint = function() private$.checkpoint()
                    )
                }

                results_by_model[[model_name]] <- res
                valid_models <- c(valid_models, model_name)
            }

            if (length(valid_models) == 0L) {
                jmvcore::reject(
                    .("No models had valid complete cases with at least two reference classes."),
                    code = "no_valid_models"
                )
            }

            private$.populateMetricsTable(results_by_model, valid_models)
            private$.populatePerClassTable(results_by_model, valid_models)
            private$.populateConfusionTable(results_by_model, valid_models)
            private$.populateRankingTable(results_by_model, valid_models)
            if (do_boot) {
                private$.populateBootstrapTable(results_by_model, valid_models, !is.null(cluster_norm))
            }
            private$.emitDiagnosticNotices(results_by_model, valid_models, total_rows, collapse_thr, bacc_margin)
            private$.prepareBenchmarkPlotState(results_by_model, valid_models)
        },

        .populateMetricsTable = function(results_by_model, valid_models) {
            tbl <- self$results$metrics
            for (model_name in valid_models) {
                res <- results_by_model[[model_name]]
                tbl$setRow(rowKey = model_name, values = list(
                    model = .wsiSafeCellText(model_name),
                    n = res$n,
                    excluded = res$excluded,
                    classes = res$classes,
                    acc = res$acc,
                    maj_baseline = res$maj_baseline,
                    acc_gain = res$acc_gain,
                    nir_p = res$nir_p,
                    bacc = res$bacc,
                    rnd_baseline = res$rnd_baseline,
                    bacc_gain = res$bacc_gain,
                    macro_f1 = res$macro_f1,
                    mcc = res$mcc
                ))
            }

            if (identical(self$options$macroF1Scope, "all_observed")) {
                tbl$setNote(
                    "macro_f1_scope",
                    .("Macro-F1 is averaged across the union of observed reference and predicted classes.")
                )
            } else {
                tbl$setNote(
                    "macro_f1_scope",
                    .("Macro-F1 and Balanced Accuracy are averaged across the K reference classes present in ground truth.")
                )
            }
            if (isTRUE(self$options$nirTest)) {
                tbl$setNote(
                    "nir_test",
                    .("p (Acc > Maj) is the exact one-sided binomial test of whether accuracy exceeds the majority-class baseline (no-information rate).")
                )
            }
        },

        .populatePerClassTable = function(results_by_model, valid_models) {
            if (!isTRUE(self$options$perClassTable))
                return()

            tbl <- self$results$perclass
            any_unpredicted <- FALSE
            any_unseen_pred <- FALSE

            for (model_name in valid_models) {
                res <- results_by_model[[model_name]]
                pc <- res$per_class
                if (any(pc$predicted_n == 0L))
                    any_unpredicted <- TRUE
                if (any(!pc$in_truth))
                    any_unseen_pred <- TRUE

                for (i in seq_len(nrow(pc))) {
                    tbl$addRow(
                        rowKey = paste0(model_name, "::", pc$class_name[i]),
                        values = list(
                            model = .wsiSafeCellText(model_name),
                            class_name = .wsiSafeCellText(pc$class_name[i]),
                            support = pc$support[i],
                            prevalence = pc$prevalence[i],
                            predicted_n = pc$predicted_n[i],
                            pred_share = pc$pred_share[i],
                            recall = .wsiCellBlank(pc$recall[i]),
                            precision = .wsiCellBlank(pc$precision[i]),
                            f1 = .wsiCellBlank(pc$f1[i])
                        )
                    )
                }
            }

            if (any_unpredicted) {
                if (identical(self$options$zeroDivision, "zero")) {
                    tbl$setNote(
                        "zero_div",
                        .("Classes with 0 predictions have precision displayed as 0 per the zero-division setting.")
                    )
                } else {
                    tbl$setNote(
                        "zero_div",
                        .("Blank precision cells indicate classes that received 0 predictions (0/0 undefined).")
                    )
                }
            }
            if (any_unseen_pred) {
                tbl$setNote(
                    "unseen_pred",
                    .("Rows with Support = 0 represent predicted labels that did not appear in ground truth; recall is undefined for those labels.")
                )
            }
        },

        .populateConfusionTable = function(results_by_model, valid_models) {
            if (!isTRUE(self$options$confusionMatrix))
                return()

            tbl <- self$results$confusion
            any_truncated <- FALSE

            for (model_name in valid_models) {
                res <- results_by_model[[model_name]]
                cm <- res$cm
                levels_all <- res$all_levels
                n_cells <- length(levels_all) * length(levels_all)
                compact_mode <- n_cells > 200L
                if (compact_mode)
                    any_truncated <- TRUE

                n_num <- as.numeric(res$n)
                row_sums <- as.numeric(rowSums(cm))

                for (r_idx in seq_along(levels_all)) {
                    for (c_idx in seq_along(levels_all)) {
                        cnt <- as.integer(cm[r_idx, c_idx])
                        if (compact_mode && cnt == 0L && r_idx != c_idx)
                            next
                        row_prop <- if (row_sums[r_idx] > 0) cnt / row_sums[r_idx] else NA_real_
                        tbl$addRow(
                            rowKey = paste0(model_name, "::", r_idx, "::", c_idx),
                            values = list(
                                model = .wsiSafeCellText(model_name),
                                truth_class = .wsiSafeCellText(levels_all[r_idx]),
                                pred_class = .wsiSafeCellText(levels_all[c_idx]),
                                count = cnt,
                                row_prop = .wsiCellBlank(row_prop),
                                total_prop = cnt / n_num
                            )
                        )
                    }
                }
            }

            if (any_truncated) {
                tbl$setNote(
                    "compact_cm",
                    .("Because the confusion matrix exceeds 200 cells, zero off-diagonal cells are omitted for readability.")
                )
            }
        },

        .populateRankingTable = function(results_by_model, valid_models) {
            if (!isTRUE(self$options$rankingComparison) || length(valid_models) < 2L) {
                self$results$ranking$setVisible(FALSE)
                return()
            }
            self$results$ranking$setVisible(TRUE)

            accs <- vapply(valid_models, function(m) results_by_model[[m]]$acc, numeric(1))
            baccs <- vapply(valid_models, function(m) results_by_model[[m]]$bacc, numeric(1))
            mccs <- vapply(valid_models, function(m) results_by_model[[m]]$mcc, numeric(1))

            acc_ranks <- as.integer(rank(-accs, ties.method = "min"))
            bacc_ranks <- as.integer(rank(-baccs, ties.method = "min"))
            mcc_ranks <- as.integer(rank(-mccs, ties.method = "min"))
            shifts <- as.integer(acc_ranks - bacc_ranks)

            tbl <- self$results$ranking
            for (i in seq_along(valid_models)) {
                m <- valid_models[i]
                tbl$setRow(rowKey = m, values = list(
                    model = .wsiSafeCellText(m),
                    acc = accs[i],
                    acc_rank = acc_ranks[i],
                    bacc = baccs[i],
                    bacc_rank = bacc_ranks[i],
                    rank_shift = shifts[i],
                    mcc = mccs[i],
                    mcc_rank = mcc_ranks[i]
                ))
            }

            tbl$setNote(
                "rank_shift",
                .("Rank 1 is best. Positive Rank Shift (Acc - BAcc) indicates a model rises under Balanced Accuracy; negative values indicate rank drop once majority-class bias is removed.")
            )

            if (any(shifts != 0L)) {
                private$.addNotice(
                    "INFO",
                    .("Model ranking reversal detected"),
                    .("Model rankings differ between raw Accuracy and Balanced Accuracy. On imbalanced cohorts, raw accuracy rankings can favor majority-biased models over models with stronger minority-class recall.")
                )
            }
        },

        .populateBootstrapTable = function(results_by_model, valid_models, clustered) {
            tbl <- self$results$bootstrapTable
            metric_keys <- c("Accuracy", "Balanced Accuracy", "Macro-F1", "Multiclass MCC")
            metric_labels <- c(
                .("Accuracy"),
                .("Balanced accuracy"),
                .("Macro-F1"),
                .("Multiclass MCC")
            )
            status_map <- function(code, fallback) {
                switch(
                    code,
                    ok = .("Percentile bootstrap"),
                    few_units = .("Fewer than two sampling units"),
                    undef_point = .("Point estimate is undefined"),
                    undef_draws = .("Undefined draws; CI unavailable"),
                    const_draws = .("Constant draws; CI unavailable"),
                    fallback
                )
            }

            for (model_name in valid_models) {
                bt <- results_by_model[[model_name]]$boot
                if (is.null(bt))
                    next
                for (j in seq_along(metric_keys)) {
                    idx <- match(metric_keys[j], bt$metric)
                    if (is.na(idx))
                        next
                    tbl$setRow(
                        rowKey = paste0(model_name, "::", metric_keys[j]),
                        values = list(
                            model = .wsiSafeCellText(model_name),
                            metric = metric_labels[j],
                            estimate = .wsiCellBlank(bt$estimate[idx]),
                            ci_lower = .wsiCellBlank(bt$lower[idx]),
                            ci_upper = .wsiCellBlank(bt$upper[idx]),
                            units = bt$units[idx],
                            valid_draws = as.integer(bt$valid[idx]),
                            status = status_map(bt$status_code[idx], bt$status[idx])
                        )
                    )
                }
            }

            ci_pct <- round(as.numeric(self$options$confLevel) * 100, 1)
            if (clustered) {
                tbl$setNote(
                    "boot_method",
                    jmvcore::format(
                        .("{pct}% percentile bootstrap intervals resampled across whole clusters ({b} replicates, seed = {seed})."),
                        pct = ci_pct,
                        b = as.integer(round(self$options$bootstrapSamples)),
                        seed = as.integer(round(self$options$seed))
                    )
                )
            } else {
                tbl$setNote(
                    "boot_method",
                    jmvcore::format(
                        .("{pct}% percentile bootstrap intervals resampled across independent observations ({b} replicates, seed = {seed})."),
                        pct = ci_pct,
                        b = as.integer(round(self$options$bootstrapSamples)),
                        seed = as.integer(round(self$options$seed))
                    )
                )
            }
        },

        .emitDiagnosticNotices = function(results_by_model, valid_models, total_rows, collapse_thr, bacc_margin) {
            for (model_name in valid_models) {
                res <- results_by_model[[model_name]]

                if (res$excluded > 0L) {
                    excl_pct <- sprintf("%.1f", (res$excluded / as.numeric(total_rows)) * 100)
                    private$.addNotice(
                        "INFO",
                        .("Missing observations excluded"),
                        jmvcore::format(
                            .("For '{model}', {excluded} of {total} rows ({pct}%) were excluded due to missing reference, predicted, or cluster values; {n} complete pairs were evaluated."),
                            model = model_name,
                            excluded = res$excluded,
                            total = total_rows,
                            pct = excl_pct,
                            n = res$n
                        )
                    )
                }

                if (length(res$unused_truth_levels) > 0L) {
                    private$.addNotice(
                        "INFO",
                        .("Unused reference factor levels"),
                        jmvcore::format(
                            .("For '{model}', defined reference level(s) with zero observed cases ({levels}) were excluded from K = {k} and the random baseline (1/K = {rnd})."),
                            model = model_name,
                            levels = paste(res$unused_truth_levels, collapse = ", "),
                            k = res$classes,
                            rnd = sprintf("%.3f", res$rnd_baseline)
                        )
                    )
                }

                if (length(res$extra_pred_classes) > 0L && res$n_overlap > 0L) {
                    private$.addNotice(
                        "WARNING",
                        .("Predicted labels absent from ground truth"),
                        jmvcore::format(
                            .("'{model}' predicted label(s) not present in ground truth: {extra}. Check for label typos, capitalization mismatches, or out-of-set predictions; see Per-Class table rows with Support = 0."),
                            model = model_name,
                            extra = paste(res$extra_pred_classes, collapse = ", ")
                        )
                    )
                }

                if (identical(res$diag_code, "disjoint_labels")) {
                    private$.addNotice(
                        "STRONG_WARNING",
                        .("No matching class labels"),
                        jmvcore::format(
                            .("None of the predicted labels in '{model}' ({pred_lv}) match the reference classes ({truth_lv}). Verify label coding and capitalization before interpreting metrics."),
                            model = model_name,
                            pred_lv = paste(res$pred_classes, collapse = ", "),
                            truth_lv = paste(res$truth_classes, collapse = ", ")
                        )
                    )
                } else if (identical(res$diag_code, "single_class_collapse")) {
                    private$.addNotice(
                        "STRONG_WARNING",
                        .("Single-class collapse detected"),
                        jmvcore::format(
                            .("'{model}' predicted '{top}' for 100.0% of cases (Accuracy {acc} vs. Majority Baseline {maj}; Balanced Accuracy {bacc} vs. random baseline {rnd}; MCC {mcc}). Raw accuracy overstates diagnostic performance on this cohort."),
                            model = model_name,
                            top = res$top_pred_class,
                            acc = sprintf("%.3f", res$acc),
                            maj = sprintf("%.3f", res$maj_baseline),
                            bacc = sprintf("%.3f", res$bacc),
                            rnd = sprintf("%.3f", res$rnd_baseline),
                            mcc = sprintf("%.3f", res$mcc)
                        )
                    )
                } else if (identical(res$diag_code, "majority_collapse")) {
                    private$.addNotice(
                        "STRONG_WARNING",
                        .("Majority-class collapse warning"),
                        jmvcore::format(
                            .("'{model}' assigned {share}% of predictions to '{top}' while failing on minority classes or baseline-adjusted discrimination (Balanced Accuracy {bacc} vs. random baseline {rnd}; MCC {mcc}). Raw accuracy ({acc}) overstates diagnostic performance."),
                            model = model_name,
                            share = sprintf("%.1f", res$top_pred_share * 100),
                            top = res$top_pred_class,
                            bacc = sprintf("%.3f", res$bacc),
                            rnd = sprintf("%.3f", res$rnd_baseline),
                            mcc = sprintf("%.3f", res$mcc),
                            acc = sprintf("%.3f", res$acc)
                        )
                    )
                } else if (identical(res$diag_code, "near_chance")) {
                    private$.addNotice(
                        "WARNING",
                        .("Near-chance or below-chance discrimination"),
                        jmvcore::format(
                            .("'{model}' achieved Balanced Accuracy {bacc} vs. random baseline {rnd} (gain {gain}; MCC {mcc}), within or below the configured {margin} margin without single-class collapse."),
                            model = model_name,
                            bacc = sprintf("%.3f", res$bacc),
                            rnd = sprintf("%.3f", res$rnd_baseline),
                            gain = sprintf("%.3f", res$bacc_gain),
                            mcc = sprintf("%.3f", res$mcc),
                            margin = sprintf("%.3f", bacc_margin)
                        )
                    )
                } else if (identical(res$diag_code, "omitted_classes")) {
                    private$.addNotice(
                        "WARNING",
                        .("Unpredicted reference classes"),
                        jmvcore::format(
                            .("'{model}' never predicted the following reference class(es): {missing}. Overall accuracy ({acc}) may mask complete failure on rare categories."),
                            model = model_name,
                            missing = paste(res$zero_pred_truth, collapse = ", "),
                            acc = sprintf("%.3f", res$acc)
                        )
                    )
                } else if (res$maj_baseline >= 0.80) {
                    private$.addNotice(
                        "INFO",
                        .("Imbalanced cohort benchmark"),
                        jmvcore::format(
                            .("'{model}' exceeds the random baseline (Balanced Accuracy {bacc} vs. {rnd}; MCC {mcc}) with no class collapse detected. Because majority prevalence is {maj}%, prioritize Balanced Accuracy, Macro-F1, and MCC over raw accuracy."),
                            model = model_name,
                            bacc = sprintf("%.3f", res$bacc),
                            rnd = sprintf("%.3f", res$rnd_baseline),
                            mcc = sprintf("%.3f", res$mcc),
                            maj = sprintf("%.1f", res$maj_baseline * 100)
                        )
                    )
                }

                if (isTRUE(self$options$bootstrapCI) && res$min_support < 10L) {
                    private$.addNotice(
                        "INFO",
                        .("Small minority class support"),
                        jmvcore::format(
                            .("For '{model}', the smallest reference class has only {min_n} cases; percentile bootstrap intervals can be wide or discrete."),
                            model = model_name,
                            min_n = res$min_support
                        )
                    )
                }
            }
        },

        .prepareBenchmarkPlotState = function(results_by_model, valid_models) {
            image <- self$results$benchmarkPlot
            if (!isTRUE(self$options$benchmarkPlot) || length(valid_models) == 0L) {
                image$setState(NULL)
                return()
            }

            metric_labels <- c(
                .("Accuracy"),
                .("Balanced Accuracy"),
                .("Macro-F1"),
                .("Multiclass MCC")
            )

            bars_list <- lapply(valid_models, function(m) {
                r <- results_by_model[[m]]
                data.frame(
                    model = rep(m, 4L),
                    metric = metric_labels,
                    value = c(r$acc, r$bacc, r$macro_f1, r$mcc),
                    stringsAsFactors = FALSE
                )
            })
            bars_df <- do.call(rbind, bars_list)
            rownames(bars_df) <- NULL

            base_df <- data.frame(
                model = valid_models,
                maj_baseline = vapply(valid_models, function(m) results_by_model[[m]]$maj_baseline, numeric(1)),
                rnd_baseline = vapply(valid_models, function(m) results_by_model[[m]]$rnd_baseline, numeric(1)),
                stringsAsFactors = FALSE
            )

            maj_ref <- base_df$maj_baseline[1L]
            rnd_ref <- base_df$rnd_baseline[1L]

            plot_state <- list(
                bars = bars_df,
                baselines = base_df,
                maj_ref = maj_ref,
                rnd_ref = rnd_ref,
                metric_levels = metric_labels,
                model_levels = valid_models,
                palette = self$options$colorPalette,
                y_label = .("Score"),
                x_label = if (length(valid_models) > 1L) .("Model") else .("Metric"),
                legend_title = .("Metric"),
                baseline_caption = .("Per-model baselines: dashed = majority class; dotted = random (1/K). Models with missing predictions may evaluate different cohorts."),
                maj_label = jmvcore::format(.("Majority baseline ({val})"), val = sprintf("%.2f", maj_ref)),
                rnd_label = jmvcore::format(.("Random baseline 1/K ({val})"), val = sprintf("%.2f", rnd_ref))
            )
            image$setState(plot_state)
        },

        .resolvePlotColors = function(palette, theme, n = 4L) {
            if (identical(palette, "jamovi")) {
                pal_name <- if (is.list(theme) && !is.null(theme$palette) &&
                                length(theme$palette) == 1L && nzchar(as.character(theme$palette))) {
                    as.character(theme$palette)
                } else {
                    "jmv"
                }
                cols <- tryCatch(
                    jmvcore::colorPalette(n, pal_name),
                    error = function(e) NULL
                )
                if (is.character(cols) && length(cols) >= n) {
                    return(cols[seq_len(n)])
                }
            }
            if (identical(palette, "colorblind")) {
                return(c("#0072B2", "#E69F00", "#009E73", "#CC79A7")[seq_len(n)])
            }
            c("#2E86AB", "#D95F02", "#1B9E77", "#7570B3")[seq_len(n)]
        },

        .benchmarkPlot = function(image, ggtheme, theme, ...) {
            plot_state <- image$state
            if (is.null(plot_state) || !is.data.frame(plot_state$bars) || nrow(plot_state$bars) == 0L)
                return(FALSE)

            bars <- plot_state$bars
            bars$metric <- factor(bars$metric, levels = plot_state$metric_levels)
            bars$model <- factor(bars$model, levels = plot_state$model_levels)

            cols <- private$.resolvePlotColors(plot_state$palette, theme, length(plot_state$metric_levels))
            names(cols) <- plot_state$metric_levels

            y_min <- min(0, min(bars$value, na.rm = TRUE) - 0.05)
            y_max <- 1.05
            maj_ref <- plot_state$maj_ref
            rnd_ref <- plot_state$rnd_ref

            if (length(plot_state$model_levels) == 1L) {
                p <- ggplot2::ggplot(
                    bars,
                    ggplot2::aes(x = .data$metric, y = .data$value, fill = .data$metric)
                ) +
                    ggplot2::geom_col(width = 0.6) +
                    ggplot2::geom_text(
                        ggplot2::aes(label = sprintf("%.3f", .data$value)),
                        vjust = ifelse(bars$value >= 0, -0.4, 1.3),
                        size = 3.5
                    ) +
                    ggplot2::labs(x = plot_state$x_label, y = plot_state$y_label) +
                    ggplot2::guides(fill = "none")
            } else {
                p <- ggplot2::ggplot(
                    bars,
                    ggplot2::aes(x = .data$model, y = .data$value, fill = .data$metric)
                ) +
                    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.78), width = 0.72) +
                    ggplot2::labs(
                        x = plot_state$x_label,
                        y = plot_state$y_label,
                        fill = plot_state$legend_title
                    )
            }

            if (length(plot_state$model_levels) > 1L && is.data.frame(plot_state$baselines)) {
                refs <- plot_state$baselines
                refs$x <- match(refs$model, plot_state$model_levels)
                p <- p +
                    ggplot2::geom_segment(
                        data = refs, inherit.aes = FALSE,
                        ggplot2::aes(x = .data$x - 0.4, xend = .data$x + 0.4,
                                     y = .data$maj_baseline, yend = .data$maj_baseline),
                        linetype = "dashed", color = "#64748b", linewidth = 0.6
                    ) +
                    ggplot2::geom_segment(
                        data = refs, inherit.aes = FALSE,
                        ggplot2::aes(x = .data$x - 0.4, xend = .data$x + 0.4,
                                     y = .data$rnd_baseline, yend = .data$rnd_baseline),
                        linetype = "dotted", color = "#b91c1c", linewidth = 0.7
                    ) +
                    ggplot2::labs(caption = plot_state$baseline_caption)
            } else {
                # Legacy saved states have only shared reference lines.
                p <- p +
                ggplot2::geom_hline(yintercept = maj_ref, linetype = "dashed", color = "#64748b", linewidth = 0.6) +
                ggplot2::geom_hline(yintercept = rnd_ref, linetype = "dotted", color = "#b91c1c", linewidth = 0.7) +
                ggplot2::annotate(
                    "text",
                    x = Inf, y = maj_ref,
                    label = plot_state$maj_label,
                    hjust = 1.05, vjust = -0.4, size = 3.0, color = "#64748b"
                ) +
                ggplot2::annotate(
                    "text",
                    x = Inf, y = rnd_ref,
                    label = plot_state$rnd_label,
                    hjust = 1.05, vjust = -0.4, size = 3.0, color = "#b91c1c"
                )
            }
            p <- p +
                ggplot2::coord_cartesian(ylim = c(y_min, y_max)) +
                ggtheme +
                ggplot2::scale_fill_manual(values = cols)

            print(p)
            TRUE
        }
    )
)
