.paReaderLayout <- function(o, prepared = NULL) {
  if (!is.null(prepared) && !isTRUE(prepared$ready)) {
    return(list(readerSettings = 1L, readerDataSummary = integer(0),
                readerAccuracyTable = integer(0), cutoffAgreementTable = integer(0),
                readerOriginalAgreement = integer(0), kappaBalancedTable = integer(0),
                cutoffDisagreementCases = integer(0), readerAvailability = integer(0),
                readerMapping = integer(0), readerReferenceExclusions = integer(0),
                readerObservedAgreement = integer(0), readerModalitySummary = integer(0),
                readerModalityContrast = integer(0), readerTransitionsTable = integer(0),
                readerTransitionMatrix = integer(0)))
  }
  vars <- if (isTRUE(prepared$ready)) prepared$vars else
    if (o$readerWorkflow == "numeric_cutoff") o$readerScores else o$vars
  np <- if (length(vars) >= 2L) {
    if (o$readerPairs == "selected") 1L else choose(length(vars), 2)
  } else 0L
  band <- (o$readerWorkflow == "numeric_cutoff" && nzchar(o$nearCutoffWidth)) ||
    (o$readerWorkflow == "ordinal_cutoff" && nzchar(o$nearCutoffLevels))
  pops <- if (o$readerPopulation == "both") 2L else 1L
  case_count <- 0L
  if (isTRUE(prepared$ready)) {
    case_count <- min(o$readerCaseLimit, sum(vapply(prepared$pairs, function(pair) {
      sum(prepared$calls[, pair[1]] != prepared$calls[, pair[2]], na.rm = TRUE)
    }, numeric(1))))
  }
  if (!is.null(prepared$long)) np <- 0L
  ref_ready <- if (isTRUE(prepared$ready)) isTRUE(prepared$reference_ready) else
    (isTRUE(o$referenceAccuracy) && length(o$referenceStandard) > 0L)
  advanced <- isTRUE(prepared$ready) && (isTRUE(o[["readerNondiagnostic"]]) || o$readerFormat == "long")
  mapping_n <- if (advanced) sum(vapply(prepared$original_raw,
    function(x) length(unique(.paReaderScoreText(x))), integer(1))) else 0L
  transitions <- if (isTRUE(prepared$ready) && isTRUE(o$readerTransitions))
    tryCatch(.paReaderTransitions(prepared), error = function(e) list()) else list()
  modality_k <- if (o$modalityPopulation == "all_observed") 4L else 3L
  modality_ready <- isTRUE(prepared$ready) && !is.null(prepared$long) &&
    o$readerModalityComparison && prepared$reference_ready
  groups <- if (ref_ready) 4L else 1L
  list(readerSettings = seq_len(24L), readerDataSummary = seq_len(length(vars) + as.integer(ref_ready)),
       readerAccuracyTable = seq_len(if (ref_ready) length(vars) * pops * 3L else 0L),
       cutoffAgreementTable = seq_len(np * (1L + band) * 5L),
       readerOriginalAgreement = seq_len(if (o$readerWorkflow == "ordinal_cutoff") np else 0L),
       kappaBalancedTable = if (isTRUE(o$showKappaBalanced) && o$readerFormat != "long" && is.null(prepared$long) && np > 0L) 1L else integer(0),
       cutoffDisagreementCases = seq_len(case_count),
       readerAvailability = seq_len(if (advanced) length(vars) * groups * 4L else 0L),
       readerMapping = seq_len(mapping_n),
       readerReferenceExclusions = seq_len(if (advanced && ref_ready)
         length(unique(prepared$reference_raw[prepared$reference_state != "eligible"])) else 0L),
       readerObservedAgreement = seq_len(if (advanced && o$readerAllObservedAgreement &&
         prepared$reference_ready) length(vars) * 4L else 0L),
       readerModalitySummary = seq_len(if (modality_ready) modality_k * 2L else 0L),
       readerModalityContrast = seq_len(if (modality_ready) modality_k else 0L),
       readerTransitionsTable = seq_len(NROW(transitions$readerTransitionsTable)),
       readerTransitionMatrix = seq_len(NROW(transitions$readerTransitionMatrix)))
}

.paReaderReport <- function(d, checkpoint = NULL) {
  o <- d$options
  . <- .callerTranslator(parent.frame())   # jmvcore's .() needs `self`; a file-level helper has none
  # Rows are accumulated in lists; this avoids quadratic rbind work for many pairs.
  output <- stats::setNames(lapply(names(.paReaderLayout(o, d)), function(x) list()),
                           names(.paReaderLayout(o, d)))
  add <- function(name, values) {
    output[[name]][[length(output[[name]]) + 1L]] <<- values
  }
  n <- nrow(d$calls)
  cluster_n <- function(idx) if (is.null(d$clusters)) length(idx) else length(unique(d$clusters[idx]))
  options_text <- function(x) if (length(x)) paste(x, collapse = ", ") else .("Not selected")
  setting <- function(label, value) add("readerSettings",
    list(setting = label, value = .diagCellText(as.character(value))))
  pending_pair <- o$readerWorkflow == "ordinal_cutoff" && o$readerFormat == "wide" &&
    o$readerTransitions && (!nzchar(o$transitionBaseline) || !nzchar(o$transitionComparison))
  setting(.("Status"), if (pending_pair)
    .("Enter both baseline and comparison reader column names to see ordinal transitions.")
    else .("Ready"))
  setting(.("Workflow"), switch(o$readerWorkflow, binary = .("Binary reader diagnostics"),
    numeric_cutoff = .("Numeric clinical cutoff"), ordinal_cutoff = .("Ordinal clinical cutoff")))
  setting(.("Readers"), options_text(d$vars))
  setting(.("Rule"), d$rule)
  setting(.("Reference"), d$reference_message)
  setting(.("Population"), switch(o$readerPopulation, available = .("Available for each reader"),
    shared = .("Shared across all readers"), both = .("Both populations")))
  setting(.("Ordinal order"), options_text(d$scale))
  long <- !is.null(d$long)
  wide_only <- .("Not applicable to long input")
  setting(.("Near-cutoff definition"), if (long) wide_only else if (!d$has_band) .("Not requested") else
    if (o$readerWorkflow == "numeric_cutoff")
      .pasteT(.("Either reader within {width} of cutoff (inclusive)"), width = o$nearCutoffWidth) else
        .pasteT(.("Either reader in: {levels}"), levels = gsub("\n", "; ", o$nearCutoffLevels, fixed = TRUE)))
  setting(.("Sampling unit"), if (is.null(d$clusters)) .("Independent case") else
    .pasteT(.("Cluster: {column}"), column = o$readerCluster))
  setting(.("Confidence level"), o$readerConfidence)
  setting(.("Bootstrap requested"), if (o$readerIntervals && o$readerBootstrap) .("Yes") else .("No"))
  setting(.("Bootstrap draws"), o$bootstrapSamples)
  setting(.("Seed"), o$seed)
  setting(.("Case rows"), n)
  setting(.("Metadata rows removed"), d$metadata_n)
  setting(.("Readers and weighting"), .("Fixed selected readers; specimen-weighted estimates"))
  pair_names <- .paPairNames(d$vars)
  setting(.("Pair selection"), if (long) wide_only else if (o$readerPairs == "all") .("All pairs") else
    paste(pair_names[d$pairs[[1]]], collapse = " vs "))
  setting(.("Display limit"), if (long) wide_only else o$readerCaseLimit)
  setting(.("Case identifier"), if (length(o$caseID)) o$caseID else .("Original row number"))
  setting(.("Reference interpretation"), switch(o$referenceType,
    legacy = .("Not specified; interpretation must be declared"),
    disease = .("Disease reference standard"), consensus = .("Expert consensus comparator"),
    method = .("Comparison method")))
  setting(.("Reference description"), o$referenceDescription)
  setting(.("Target definition"), o$targetDefinition)
  setting(.("Nondiagnostic label"), if (o$readerNondiagnostic) o$readerNondiagnosticLevel else .("Not declared"))
  setting(.("Input format"), if (long) .("Long: case, reader and modality") else .("Wide: one column per reader"))
  for (j in seq_along(d$vars)) {
    missing <- is.na(d$original_raw[[j]])
    add("readerDataSummary", list(reader = d$vars[j], total = n, missing = sum(missing),
      indeterminate = sum(!missing & is.na(d$calls[, j])), usable = sum(!is.na(d$calls[, j]))))
  }
  if (d$reference_ready) {
    add("readerDataSummary", list(reader = .("Reference"), total = n,
      missing = sum(is.na(d$reference_raw)),
      indeterminate = sum(!is.na(d$reference_raw) & is.na(d$reference)),
      usable = sum(!is.na(d$reference))))
  }

  intervals <- function(df, statistic, idx, point, binomial = list()) {
    result <- data.frame(metric = names(point), estimate = unname(point),
      lower = NA_real_, upper = NA_real_, attempted = 0L, valid = 0L,
      undefined = 0L, boundary = 0L, constant = FALSE,
      status = if (o$readerIntervals) .("Bootstrap not requested") else .("Intervals not requested"))
    result$status[!is.finite(point)] <- .("Point estimate is undefined")
    if (o$readerIntervals && o$readerBootstrap) {
      result <- .readerResample(df, statistic,
        clusters = if (is.null(d$clusters)) NULL else d$clusters[idx],
        samples = o$bootstrapSamples, confidence = o$readerConfidence,
        seed = o$seed, checkpoint = checkpoint)
      result$status <- .readerResampleStatusText(result$status, .)
    }
    # Exact intervals are appropriate only for independent Bernoulli cases.
    if (o$readerIntervals && is.null(d$clusters)) {
      for (metric in names(binomial)) {
        k <- match(metric, result$metric)
        counts <- binomial[[metric]]
        ci <- .paReaderExactCI(counts[1], counts[2], o$readerConfidence)
        result[k, c("lower", "upper")] <- ci
        result$status[k] <- if (all(is.finite(ci))) .("Exact binomial") else .("No eligible cases")
        result[k, c("attempted", "valid", "undefined", "boundary")] <- 0L
        result$constant[k] <- FALSE
      }
    } else if (o$readerIntervals && !o$readerBootstrap && !is.null(d$clusters)) {
      result$status[is.finite(point)] <- .("Cluster intervals require bootstrap")
    }
    result
  }
  ci_fields <- function(ci, k) as.list(ci[k, c("estimate", "lower", "upper", "attempted",
    "valid", "undefined", "boundary", "constant", "status"), drop = FALSE])
  if (d$reference_ready) {
    populations <- switch(o$readerPopulation, both = c("available", "shared"), o$readerPopulation)
    for (j in seq_along(d$vars)) for (population in populations) {
      idx <- which(if (population == "shared") d$shared else
        !is.na(d$calls[, j]) & !is.na(d$reference))
      df <- data.frame(call = d$calls[idx, j], gold = d$reference[idx])
      vals <- .paReaderAccuracy(df$call, df$gold)
      stat <- function(z) .paReaderAccuracy(z$call, z$gold)[c("sensitivity", "specificity", "balanced_accuracy")]
      ci <- intervals(df, stat, idx, stat(df), list(
        sensitivity = c(vals[["tp"]], vals[["tp"]] + vals[["fn"]]),
        specificity = c(vals[["tn"]], vals[["tn"]] + vals[["fp"]])))
      for (k in seq_len(nrow(ci))) add("readerAccuracyTable", c(list(
        reader = d$vars[j], population = population, n = length(idx), units = cluster_n(idx),
        excluded = n - length(idx), tp = vals[["tp"]], fn = vals[["fn"]],
        tn = vals[["tn"]], fp = vals[["fp"]], metric = if (o$referenceType %in% c("consensus", "method"))
          c(.("PPA"), .("NPA"), .("Mean PPA and NPA"))[k] else ci$metric[k],
        numerator = c(vals[["tp"]], vals[["tn"]], NA_real_)[k],
        denominator = c(vals[["tp"]] + vals[["fn"]], vals[["tn"]] + vals[["fp"]], NA_real_)[k]),
        ci_fields(ci, k)))
    }
  }
  for (pair in d$pairs) {
    if (!is.null(checkpoint)) checkpoint()
    i <- pair[1]; j <- pair[2]
    pair_name <- paste(pair_names[pair], collapse = " vs ")
    observed <- !is.na(d$calls[, i]) & !is.na(d$calls[, j])
    scopes <- if (d$has_band) c("all", "near") else "all"
    for (scope in scopes) {
      idx <- which(observed & if (scope == "near") (d$near[, i] | d$near[, j]) else TRUE)
      df <- data.frame(x = d$calls[idx, i], y = d$calls[idx, j])
      vals <- .paReaderAgreement(df$x, df$y)
      metrics <- c("observed_agreement", "discordance", "kappa", "positive_agreement", "negative_agreement")
      stat <- function(z) .paReaderAgreement(z$x, z$y)[metrics]
      ci <- intervals(df, stat, idx, stat(df), list(
        observed_agreement = c(vals[["both_positive"]] + vals[["both_negative"]], length(idx)),
        discordance = c(vals[["first_positive"]] + vals[["second_positive"]], length(idx))))
      for (k in seq_len(nrow(ci))) add("cutoffAgreementTable", c(list(
        pair = pair_name, population = if (scope == "near") .("Near cutoff") else .("All paired cases"),
        n = length(idx), units = cluster_n(idx),
        excluded = n - length(idx), both_positive = vals[["both_positive"]],
        first_positive = vals[["first_positive"]], second_positive = vals[["second_positive"]],
        both_negative = vals[["both_negative"]], metric = ci$metric[k]), ci_fields(ci, k)))
    }
    if (o$readerWorkflow == "ordinal_cutoff") {
      idx <- which(observed)
      add("readerOriginalAgreement", list(pair = pair_name, n = length(idx), weight = o$wght,
        kappa = .paReaderOrdinal(d$raw[[i]][idx], d$raw[[j]][idx], o$wght)))
    }
    disagree <- which(observed & d$calls[, i] != d$calls[, j])
    remaining <- max(0L, o$readerCaseLimit - length(output$cutoffDisagreementCases))
    for (row in utils::head(disagree, remaining)) {
      add("cutoffDisagreementCases", list(row = d$rows[row], case = .diagCellText(d$ids[row]),
        pair = .diagCellText(pair_name),
        score1 = .diagCellText(.paReaderScoreText(d$raw[[i]][row])),
        score2 = .diagCellText(.paReaderScoreText(d$raw[[j]][row])),
        call1 = if (d$calls[row, i]) .("Positive") else .("Negative"),
        call2 = if (d$calls[row, j]) .("Positive") else .("Negative"),
        near = if (!d$has_band) .("Not requested") else
          if (d$near[row, i] || d$near[row, j]) .("Yes") else .("No")))
    }
  }
  if (isTRUE(o$showKappaBalanced) && o$readerFormat != "long" && is.null(d$long) && length(d$pairs) > 0L) {
    if (o$readerPairs != "selected" || length(d$pairs) < 1L || !d$reference_ready ||
        !o$compositeReader %in% d$vars[d$pairs[[1]]]) {
      add("kappaBalancedTable", list(status = .("Select one reader pair, its accuracy reader, and reference labels.")))
    } else {
      pair <- d$pairs[[1]]
      idx <- which(stats::complete.cases(d$calls[, pair, drop = FALSE]) & !is.na(d$reference))
      r <- match(o$compositeReader, d$vars)
      df <- data.frame(x = d$calls[idx, pair[1]], y = d$calls[idx, pair[2]],
                       call = d$calls[idx, r], gold = d$reference[idx])
      acc <- .paReaderAccuracy(df$call, df$gold)
      kap <- .paReaderAgreement(df$x, df$y)[["kappa"]]
      stat <- function(z) c(kappa_balanced = .paReaderComposite(
        .paReaderAccuracy(z$call, z$gold)[["balanced_accuracy"]],
        .paReaderAgreement(z$x, z$y)[["kappa"]]))
      ci <- intervals(df, stat, idx, stat(df))
      add("kappaBalancedTable", c(list(reader = o$compositeReader,
        pair = paste(pair_names[pair], collapse = " vs "), n = length(idx),
        sensitivity = acc[["sensitivity"]], specificity = acc[["specificity"]],
        ba = acc[["balanced_accuracy"]], kappa = kap), ci_fields(ci, 1)))
    }
  }
  output <- lapply(output, function(rows) {
    if (!length(rows)) return(data.frame())
    do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
  })
  if (o$readerNondiagnostic || o$readerFormat == "long") {
    status_report <- .paReaderStatusReport(d, checkpoint)
    output[names(status_report)] <- status_report
  }
  modality <- .paReaderModalityReport(d, checkpoint)
  output[names(modality)] <- modality
  transitions <- .paReaderTransitions(d)
  output[names(transitions)] <- transitions
  .paReaderDisplay(output, .)
}

# Translate only known display columns, after estimation and resampling. Reader
# identifiers, category labels and raw scores can themselves look like keys.
.paReaderDisplay <- function(output, .) {
  labels <- c(
    positive = .("positive"), negative = .("negative"), missing = .("missing"),
    excluded_level = .("Excluded level"), determinate = .("determinate"),
    nondiagnostic = .("nondiagnostic"), unmapped = .("unmapped"),
    available = .("available"), shared = .("shared"), all_observed = .("All observed"),
    sensitivity = .("Sensitivity"), specificity = .("Specificity"),
    balanced_accuracy = .("Balanced accuracy"), observed_agreement = .("Observed agreement"),
    discordance = .("Discordance"), kappa = .("kappa"),
    positive_agreement = .("Positive specific agreement"),
    negative_agreement = .("Negative specific agreement"),
    unweighted = .("Unweighted"), equal = .("Linear"), squared = .("Quadratic")
  )
  display <- list(
    readerAvailability = c("reference", "result"), readerMapping = "status",
    readerReferenceExclusions = "status", readerAccuracyTable = c("population", "metric"),
    cutoffAgreementTable = "metric", readerOriginalAgreement = "weight",
    readerModalitySummary = "population", readerModalityContrast = "population",
    readerTransitionMatrix = c("baseline_status", "comparison_status")
  )
  for (name in names(display)) {
    if (!nrow(output[[name]])) next
    for (field in display[[name]]) {
      x <- output[[name]][[field]]
      hit <- x %in% names(labels)
      x[hit] <- unname(labels[x[hit]])
      output[[name]][[field]] <- x
    }
  }
  output
}
