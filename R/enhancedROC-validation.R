.enhancedROCValidation <- function(data, options) {
  # i18n-exempt: the stop() messages and table labels below are fixed English identifiers;
  #   enhancedROC shows each one through private$.frozenError() / private$.frozenRow(), which
  #   look it up and return its translation
  positive <- options$positiveClass
  negative <- options$validationNegative
  if (is.null(positive) || !nzchar(positive) || is.null(negative) || !nzchar(negative) || positive == negative) {
    stop("Select a positive reference level and choose a distinct negative reference level.")
  }
  if (options$direction == "auto") stop("Frozen-model evaluation requires an explicit score direction.")
  if (options$cohortRole == "frozen" &&
      (!nzchar(trimws(options$modelVersion)) || options$thresholdSource == "exploratory")) {
    stop("Frozen evaluation requires a model version and an independently selected threshold. Use Development / exploratory for data-selected thresholds.")
  }
  cutoffs <- .dvNumbers(options$impactCutoffs)
  if (!length(cutoffs)) stop("Enter at least one fixed score cutoff.")
  ref <- as.character(data[[options$outcome]])
  extra <- !is.na(ref) & !ref %in% c(positive, negative)
  if (any(extra)) stop(paste("Unmapped reference levels; explicitly recode before evaluation:",
                             paste(unique(ref[extra]), collapse = ", ")))
  score_list <- lapply(options$predictors, function(p) {
    v <- jmvcore::toNumeric(data[[p]])
    if (!is.numeric(v)) stop("Scores must be numeric.")
    as.numeric(v)
  })
  score <- do.call(cbind, score_list)
  colnames(score) <- options$predictors
  if (!is.numeric(score)) stop("Scores must be numeric.")
  n <- nrow(data)
  patient_selected <- !is.null(options$patientID) && nzchar(options$patientID)
  site_selected <- !is.null(options$siteID) && nzchar(options$siteID)
  partition_selected <- !is.null(options$partitionID) && nzchar(options$partitionID)
  identifier_labels <- function(x) {
    # Match native IDs before formatting. Preserve ordinary labels and seeded
    # resampling order, but use round-trip precision when labels would collide.
    ids <- unique(x)
    labels <- as.character(ids)
    if (is.numeric(ids) && anyDuplicated(labels)) {
      labels <- sprintf("%.17g", ids)
      labels[is.na(ids)] <- NA_character_
    }
    labels[match(x, ids)]
  }
  patient <- if (patient_selected) identifier_labels(data[[options$patientID]]) else as.character(seq_len(n))
  site <- if (site_selected) identifier_labels(data[[options$siteID]]) else rep("All", n)
  if (anyNA(patient) || any(!nzchar(patient))) stop("Patient IDs must be complete; none were silently dropped.")
  if (anyNA(site) || any(!nzchar(site))) stop("Site IDs must be complete; none were silently dropped.")
  if (partition_selected && !patient_selected) stop("A partition audit requires patient identifiers.")
  if (patient_selected) {
    groups <- split(seq_len(n), patient)
    if (any(vapply(groups, function(i) length(unique(ref[i][!is.na(ref[i])])) > 1, logical(1)))) {
      stop("Reference status is inconsistent within a patient.")
    }
    if (any(vapply(groups, function(i) length(unique(site[i])) > 1, logical(1)))) {
      stop("Patient IDs span sites; use globally unique patient IDs and resolve cross-site duplicates.")
    }
    if (partition_selected) {
      partition <- identifier_labels(data[[options$partitionID]])
      if (anyNA(partition) || any(!nzchar(partition))) stop("Partition labels must be complete.")
      if (any(vapply(groups, function(i) length(unique(partition[i])) > 1, logical(1)))) {
        stop("Patient overlap across partitions detected. Resolve leakage before evaluation.")
      }
    }
  }
  valid_scores <- apply(is.finite(score), 1, all)
  status <- ifelse(is.na(ref), "Missing reference",
                   ifelse(!valid_scores, "Missing / nonfinite score", "Analyzed common cases"))
  keep <- status == "Analyzed common cases"
  ledger <- data.frame(status = c("Input rows", "Missing reference", "Missing / nonfinite score",
                                 "Analyzed common cases", "Analyzed positive", "Analyzed negative"),
                       n = c(n, sum(status == "Missing reference"),
                             sum(status == "Missing / nonfinite score"), sum(keep),
                             sum(ref[keep] == positive), sum(ref[keep] == negative)))
  if (!any(keep)) stop("No complete reference and score rows remain.")
  y <- as.integer(ref[keep] == positive)
  single_class <- all(y == 1L) || all(y == 0L)
  partition_count <- if (partition_selected) length(unique(partition[keep])) else 0L
  score <- score[keep, , drop = FALSE]
  patient <- patient[keep]
  site <- site[keep]
  probability <- options$predictionScale == "probability"
  higher <- options$direction == "higher"
  if (probability && (any(score < 0 | score > 1) || !higher)) {
    stop("Probability inputs must be in [0,1] for the selected positive class; direction must be higher.")
  }
  # F-20: a setting still at its default is printed as the default, not as a user declaration
  # (an untouched panel read 'Sampling design = consecutive'; no calculation reads that option).
  declared <- function(value, name) {
    default <- tryCatch(options$option(name)$default, error = function(e) NULL)
    if (identical(value, default)) paste0(value, " (default setting)") else value
  }
  # F-47: metrics weight every analysed row equally, whatever the declared unit.
  unit <- if (length(options$analysisUnit) && nzchar(trimws(options$analysisUnit))) options$analysisUnit else "row"
  context <- c(
    "Cohort role (declared, not verified)" = declared(options$cohortRole, "cohortRole"),
    "Sampling design" = declared(options$samplingDesign, "samplingDesign"),
    "Model version" = options$modelVersion,
    "Reference standard" = options$referenceDescription,
    "Positive / negative" = paste(positive, "/", negative),
    "Threshold source" = declared(options$thresholdSource, "thresholdSource"),
    "Unit of observation" = declared(options$analysisUnit, "analysisUnit"),
    "Prediction scale" = options$predictionScale,
    "Analyzed independent units" = as.character(length(unique(patient))),
    "Positive independent units" = as.character(length(unique(patient[y == 1]))),
    "Negative independent units" = as.character(length(unique(patient[y == 0]))),
    "Resampling unit" = if (patient_selected) paste0("Patient; all of the patient's rows (", unit, ") retained") else "Row; independence assumed",
    "Site inference" = "Conditional on observed sites; no site-population extrapolation",
    "Partition audit" = if (partition_selected) "No patient overlap in supplied partition labels" else "Not assessed; no partition manifest",
    "Interpretation" = paste0("Frozen scores; no refitting or threshold optimization. Every analysed row (", unit, ") weighs equally in the metrics; paired differences use common cases."))
  indep_metrics <- c("auc", "ap", "pr_auc", "brier",
                     "calibration_intercept", "calibration_slope", "calibration_in_large")
  dep_metrics <- c("sensitivity", "specificity", "ppv", "npv", "f1", "flags_per_1000")
  cutoff_metrics <- function(yv, sv, cutoff) {
    z <- .dvCounts(yv, sv, cutoff, higher)
    div <- function(a, b) if (b > 0) unname(a / b) else NA_real_
    n1 <- sum(yv == 1)
    n0 <- sum(yv == 0)
    ans <- c(
      sensitivity = div(z['tp'], n1),
      specificity = div(z['tn'], n0),
      ppv = div(z['tp'], z['tp'] + z['fp']),
      npv = div(z['tn'], z['tn'] + z['fn']),
      f1 = div(2 * z['tp'], 2 * z['tp'] + z['fp'] + z['fn']),
      flags_per_1000 = 1000 * unname(z['tp'] + z['fp']) / length(yv)
    )
    if (n1 == 0 || n0 == 0) ans[c("ppv", "npv")] <- NA_real_
    ans
  }
  eval_subset_point <- function(yv, smat) {
    n_models <- ncol(smat)
    n_cuts <- length(cutoffs)
    indep_mat <- matrix(NA_real_, nrow = length(indep_metrics), ncol = n_models,
                        dimnames = list(indep_metrics, colnames(smat)))
    dep_arr <- array(NA_real_, dim = c(length(dep_metrics), n_cuts, n_models),
                     dimnames = list(dep_metrics, NULL, colnames(smat)))
    for (j in seq_len(n_models)) {
      first_all <- .dvScoreMetrics(yv, smat[, j], cutoffs[1L], higher, probability)
      indep_mat[, j] <- first_all[indep_metrics]
      dep_arr[, 1L, j] <- first_all[dep_metrics]
      if (n_cuts > 1L) {
        for (k in 2L:n_cuts) {
          dep_arr[, k, j] <- cutoff_metrics(yv, smat[, j], cutoffs[k])
        }
      }
    }
    list(indep = indep_mat, dep = dep_arr)
  }
  bootstrap_subset <- function(yv, smat, cluster, site_vec, draws, seed, confidence) {
    if (anyNA(cluster) || any(!nzchar(as.character(cluster)))) stop("Cluster IDs must be complete.")
    if (draws < 100 || confidence <= 0 || confidence >= 1) stop("Invalid bootstrap settings.")
    groups <- split(seq_along(yv), as.character(cluster))
    strata <- split(names(groups), vapply(groups, function(i) as.character(site_vec[i[1L]]), character(1)))
    pt <- eval_subset_point(yv, smat)
    n_models <- ncol(smat)
    n_cuts <- length(cutoffs)
    # Preserve both the caller's RNG state and its absence (matching .dvBootstrap).
    had_seed <- exists('.Random.seed', envir = .GlobalEnv, inherits = FALSE)
    if (had_seed) old_seed <- get('.Random.seed', envir = .GlobalEnv)
    on.exit(if (had_seed) assign('.Random.seed', old_seed, envir = .GlobalEnv)
            else if (exists('.Random.seed', envir = .GlobalEnv, inherits = FALSE))
              rm('.Random.seed', envir = .GlobalEnv), add = TRUE)
    set.seed(seed)
    boot_indep <- array(NA_real_, c(length(indep_metrics), n_models, draws))
    boot_dep <- array(NA_real_, c(length(dep_metrics), n_cuts, n_models, draws))
    for (b in seq_len(draws)) {
      picked <- unlist(lapply(strata, function(ids) ids[sample.int(length(ids), length(ids), TRUE)]),
                       use.names = FALSE)
      bidx <- unlist(groups[picked], use.names = FALSE)
      res_b <- eval_subset_point(yv[bidx], smat[bidx, , drop = FALSE])
      boot_indep[, , b] <- res_b$indep
      boot_dep[, , , b] <- res_b$dep
    }
    summarize <- function(values, estimate) {
      good <- is.finite(values)
      valid_n <- sum(good)
      limits <- c(NA_real_, NA_real_)
      status <- if (!is.finite(estimate)) "Metric undefined" else if (valid_n < max(100, .8 * draws))
        "Insufficient valid replicates" else if (diff(range(values[good])) < 1e-12)
          "Degenerate bootstrap; interval unavailable" else "Percentile; fixed model and sites"
      if (identical(status, "Percentile; fixed model and sites")) {
        limits <- unname(stats::quantile(values[good], c((1 - confidence) / 2, (1 + confidence) / 2)))
      }
      list(estimate = estimate, lower = limits[1L], upper = limits[2L],
           valid = valid_n, failed = draws - valid_n, status = status)
    }
    out_rows <- list()
    append_model <- function(label, indep_pt, indep_b, dep_pt, dep_b) {
      for (m in seq_along(indep_metrics)) {
        out_rows[[length(out_rows) + 1L]] <<- c(
          list(model = label, metric = indep_metrics[m], cutoff = NA_real_),
          summarize(indep_b[m, ], indep_pt[m]))
      }
      for (k in seq_len(n_cuts)) {
        for (m in seq_along(dep_metrics)) {
          out_rows[[length(out_rows) + 1L]] <<- c(
            list(model = label, metric = dep_metrics[m], cutoff = cutoffs[k]),
            summarize(dep_b[m, k, ], dep_pt[m, k]))
        }
      }
    }
    for (j in seq_len(n_models)) {
      append_model(colnames(smat)[j],
                   pt$indep[, j],
                   matrix(boot_indep[, j, ], nrow = length(indep_metrics), ncol = draws),
                   matrix(pt$dep[, , j], nrow = length(dep_metrics), ncol = n_cuts),
                   array(boot_dep[, , j, ], dim = c(length(dep_metrics), n_cuts, draws)))
    }
    if (n_models > 1L) {
      indep_b1 <- matrix(boot_indep[, 1L, ], nrow = length(indep_metrics), ncol = draws)
      dep_p1 <- matrix(pt$dep[, , 1L], nrow = length(dep_metrics), ncol = n_cuts)
      dep_b1 <- array(boot_dep[, , 1L, ], dim = c(length(dep_metrics), n_cuts, draws))
      for (j in 2L:n_models) {
        append_model(paste(colnames(smat)[j], "minus", colnames(smat)[1L]),
                     pt$indep[, j] - pt$indep[, 1L],
                     matrix(boot_indep[, j, ], nrow = length(indep_metrics), ncol = draws) - indep_b1,
                     matrix(pt$dep[, , j], nrow = length(dep_metrics), ncol = n_cuts) - dep_p1,
                     array(boot_dep[, , j, ], dim = c(length(dep_metrics), n_cuts, draws)) - dep_b1)
      }
    }
    do.call(rbind, lapply(out_rows, as.data.frame, stringsAsFactors = FALSE))
  }
  rows <- list()
  subsets <- list(All = seq_along(y))
  if (site_selected) for (s in unique(site)) subsets[[paste0("Site: ", s)]] <- which(site == s)
  for (s in names(subsets)) {
    idx <- subsets[[s]]
    enough_clusters <- all(vapply(split(patient[idx], site[idx]), function(z)
      length(unique(z)) >= 2L, logical(1)))
    if (options$validationBootstrap && enough_clusters) {
      result <- bootstrap_subset(y[idx], score[idx, , drop = FALSE], patient[idx], site[idx],
                                 options$validationDraws, options$seed, options$confidenceLevel / 100)
    } else {
      pt <- eval_subset_point(y[idx], score[idx, , drop = FALSE])
      n_models <- ncol(score)
      n_cuts <- length(cutoffs)
      make_block <- function(label, indep_vec, dep_mat) {
        blk <- data.frame(model = label, metric = indep_metrics, cutoff = NA_real_,
                          estimate = as.numeric(indep_vec), stringsAsFactors = FALSE)
        for (k in seq_len(n_cuts)) {
          blk <- rbind(blk, data.frame(model = label, metric = dep_metrics, cutoff = cutoffs[k],
                                       estimate = as.numeric(dep_mat[, k]), stringsAsFactors = FALSE))
        }
        blk
      }
      blocks <- lapply(seq_len(n_models), function(j)
        make_block(colnames(score)[j], pt$indep[, j], matrix(pt$dep[, , j], nrow = length(dep_metrics), ncol = n_cuts)))
      if (n_models > 1L) {
        for (j in 2L:n_models) {
          blocks[[length(blocks) + 1L]] <- make_block(
            paste(colnames(score)[j], "minus", colnames(score)[1L]),
            pt$indep[, j] - pt$indep[, 1L],
            matrix(pt$dep[, , j] - pt$dep[, , 1L], nrow = length(dep_metrics), ncol = n_cuts))
        }
      }
      result <- do.call(rbind, blocks)
      result$lower <- result$upper <- NA_real_
      result$valid <- result$failed <- 0L
      result$status <- ifelse(is.finite(result$estimate),
                              if (options$validationBootstrap) "Too few independent clusters per site" else "CI not requested",
                              "Metric undefined")
    }
    result$n <- length(idx)
    result$positives <- sum(y[idx])
    result$negatives <- sum(1 - y[idx])
    result$clusters <- length(unique(patient[idx]))
    result$site <- s
    rows[[length(rows) + 1L]] <- result
  }
  prevalence_warning <- NULL
  workload <- list()
  if (isTRUE(options$clinicalImpact)) {
    scenarios <- numeric()
    raw_scen <- options$prevalenceScenarios
    if (!is.null(raw_scen) && nzchar(trimws(raw_scen))) {
      parts <- trimws(strsplit(raw_scen, ",", fixed = TRUE)[[1L]])
      trailing_comma <- grepl(",$", trimws(raw_scen))
      non_empty <- parts[nzchar(parts)]
      parsed <- suppressWarnings(as.numeric(non_empty))
      valid <- is.finite(parsed) & parsed >= 0 & parsed <= 1
      has_invalid <- trailing_comma || any(!nzchar(parts)) || any(!valid)
      scenarios <- unique(parsed[valid])
      was_capped <- length(scenarios) > 100L
      if (was_capped) scenarios <- scenarios[seq_len(100L)]
      if (has_invalid || was_capped) {
        prevalence_warning <- list(raw = raw_scen, invalid = has_invalid, capped = was_capped)
      }
    }
    observed <- isTRUE(options$useObservedPrevalence)
    prev <- c(if (observed) mean(y) else options$prevalence, scenarios)
    for (j in seq_len(ncol(score))) for (cutoff in cutoffs) for (i in seq_along(prev)) {
      z <- .dvCounts(y, score[, j], cutoff, higher)
      se <- if (sum(y)) unname(z['tp']/sum(y)) else NA_real_
      sp <- if (sum(1-y)) unname(z['tn']/sum(1-y)) else NA_real_
      w <- .dvWorkload(se, sp, prev[i], if (i == 1 && observed) length(y) else
          options$workloadPopulationSize, options$utilityThreshold)
      # Keep estimable counts, including observed zeros, under the same reporting
      # rule as frozenMetrics. A single class cannot validate predictive values.
      if (single_class) w$ppv <- w$npv <- NA_real_
      workload[[length(workload)+1L]] <- cbind(data.frame(predictor = colnames(score)[j],
          cutoff = cutoff, source = if (i == 1 && observed) "Observed" else "Projected",
          unit = options$analysisUnit), w)
    }
  }
  list(workload = if (length(workload)) do.call(rbind, workload) else data.frame(),
       context = data.frame(setting = names(context), value = unname(context)),
       ledger = ledger, metrics = do.call(rbind, rows),
       positives = sum(y == 1L), negatives = sum(y == 0L), partitions = partition_count,
       scores = as.data.frame(score),   # the analysed rows: enhancedROC checks the cutoffs against them (F-09)
       prevalence_warning = prevalence_warning)
}
