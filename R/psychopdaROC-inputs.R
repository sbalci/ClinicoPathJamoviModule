# Parse free-text probabilities once, before computation or rendering.
.psychopdaProbabilityList <- function(text, endpoints = TRUE) {
  tokens <- trimws(strsplit(paste0(text, ","), ",", fixed = TRUE)[[1]])
  values <- suppressWarnings(as.numeric(tokens))
  valid <- is.finite(values) & if (endpoints) values >= 0 & values <= 1 else
    values > 0 & values < 1
  list(values = sort(unique(values[valid])), given = length(tokens),
    kept = sum(valid), duplicates = anyDuplicated(values[valid]) > 0L)
}

# Bound the number of points BEFORE allocating a user-specified threshold grid.
.psychopdaThresholdGrid <- function(from, to, step, max_points = 100L) {
  parts <- suppressWarnings(as.numeric(c(from, to, step)))
  valid <- length(parts) == 3L && all(is.finite(parts)) &&
    parts[1] > 0 && parts[2] < 1 && parts[1] <= parts[2] && parts[3] > 0
  if (!valid)
    return(list(values = seq(0.05, 0.5, by = 0.05), fallback = TRUE, capped = FALSE))
  count <- floor((parts[2] - parts[1]) / parts[3]) + 1
  capped <- !is.finite(count) || count > max_points
  values <- if (capped) seq(parts[1], parts[2], length.out = max_points) else
    seq(parts[1], parts[2], by = parts[3])
  list(values = unique(values), fallback = FALSE, capped = capped)
}

# Reserve the selected optimum and endpoints within the per-marker row limit.
.psychopdaThresholdIndices <- function(n, optimal, limit) {
  if (n <= limit) return(seq_len(n))
  selected <- unique(c(optimal, 1L, n))
  selected <- utils::head(selected, limit)
  remaining <- setdiff(seq_len(n), selected)
  slots <- limit - length(selected)
  if (slots > 0L)
    selected <- c(selected, remaining[round(seq(1, length(remaining), length.out = slots))])
  sort(unique(selected))
}

# Resolve both observed classes explicitly; extra levels never become controls implicitly.
.psychopdaClassCoding <- function(outcome, positive = NULL, negative = NULL) {
  values <- as.character(outcome)
  values[values %in% ""] <- NA_character_
  observed <- droplevels(factor(outcome, exclude = c(NA, "")))
  levels <- levels(observed)
  choice <- function(x) {
    if (!length(x) || is.na(x[1]) || !nzchar(x[1])) NULL else as.character(x[1])
  }
  positive <- choice(positive)
  negative <- choice(negative)
  status <- if (length(levels) < 2L) "single" else if
    (is.null(positive) || is.null(negative)) "unset" else if
    (identical(positive, negative)) "same" else if
    (!positive %in% levels) "invalid_positive" else if
    (!negative %in% levels) "invalid_negative" else "selected"
  included <- !is.na(values) & values %in% c(negative, positive)
  list(levels = levels, counts = as.integer(table(observed)), values = values,
    positive = positive, negative = negative, status = status, included = included,
    n_missing = sum(is.na(values)), n_other = sum(!is.na(values) & !included))
}

# IDs depend on pair positions, never on separators that can appear in marker names.
.psychopdaPairKey <- function(first, second) paste0("pair_", first, "_", second)

# Quoting and escaping each full name keeps a separator within a name unambiguous.
.psychopdaPairLabel <- function(first, second) {
  paste(encodeString(first, quote = '"'), "vs.", encodeString(second, quote = '"'))
}
.psychopdaAUCInference <- function(auc, se, method = "logit") {
  unavailable <- list(ci = c(NA_real_, NA_real_), p = NA_real_)
  if (!is.finite(auc) || !is.finite(se) || se <= 0 || auc <= 0 || auc >= 1)
    return(unavailable)
  if (identical(method, "delong")) {
    return(list(ci = pmax(0, pmin(1, auc + c(-1, 1) * stats::qnorm(.975) * se)),
      p = 2 * stats::pnorm(-abs((auc - .5) / se))))
  }
  # Delta-method logit interval and the matching test of logit(AUC) = 0.
  logit_se <- se / (auc * (1 - auc))
  list(ci = stats::plogis(stats::qlogis(auc) + c(-1, 1) * stats::qnorm(.975) * logit_se),
    p = 2 * stats::pnorm(-abs(stats::qlogis(auc) / logit_se)))
}

# Inverse-variance pooling of AUCs from independent cohorts on the logit scale: fixed effect and
# DerSimonian-Laird random effects, with Cochran's Q, I2 (Higgins & Thompson 2002) and tau2.
# The logit standard error is the delta-method se / (auc (1 - auc)), as in
# .psychopdaAUCInference(). A cohort whose AUC is 0 or 1, or whose standard error is missing or
# zero, has no finite logit or weight and is left out (`used`). Fewer than two usable cohorts
# gives NULL: one cohort is not a pool.
.psychopdaPoolAUC <- function(auc, se) {
  used <- is.finite(auc) & is.finite(se) & auc > 0 & auc < 1 & se > 0
  if (any(used)) {
    v_all <- rep(NA_real_, length(auc))
    v_all[used] <- (se[used] / (auc[used] * (1 - auc[used])))^2
    used <- used & is.finite(v_all) & v_all > 0
  }
  k <- sum(used)
  if (k < 2L) return(NULL)
  y <- stats::qlogis(auc[used])
  v <- (se[used] / (auc[used] * (1 - auc[used])))^2
  w <- 1 / v
  fixed <- sum(w * y) / sum(w)
  q <- sum(w * (y - fixed)^2)
  df <- k - 1L
  c_denom <- sum(w) - sum(w^2) / sum(w)
  tau2 <- if (is.finite(c_denom) && c_denom > 0) max(0, (q - df) / c_denom) else 0
  wr <- 1 / (v + tau2)
  z <- stats::qnorm(.975)
  model <- function(estimate, se) list(auc = stats::plogis(estimate),
    lower = stats::plogis(estimate - z * se), upper = stats::plogis(estimate + z * se))
  list(k = k, used = used,
    fixed = model(fixed, sqrt(1 / sum(w))),
    random = model(sum(wr * y) / sum(wr), sqrt(1 / sum(wr))),
    q = q, df = df, q_p = stats::pchisq(q, df, lower.tail = FALSE),
    i2 = if (q > 0) max(0, (q - df) / q) else 0, tau2 = tau2)
}

.psychopdaPatientData <- function(data, included, id, markers, outcome,
                                 subgroup = NULL, method = "rows") {
  if (!is.null(id) && nzchar(id) && id %in% c(markers, outcome, subgroup))
    stop("patient_id_role", call. = FALSE)
  # [.factor drops jamovi's numeric 'values' attribute. Convert the whole marker
  # before outcome filtering, subgrouping or patient aggregation can erase it.
  # Patient identifiers retain their original values throughout grouping.
  for (marker in unique(markers)) data[[marker]] <- jmvcore::toNumeric(data[[marker]])
  selected <- data[included, , drop = FALSE]
  if (is.null(id) || !nzchar(id)) {
    if (!identical(method, "rows"))
      stop("patient_id_required", call. = FALSE)
    return(list(data = selected, rows = nrow(selected), patients = NA_integer_))
  }
  # Keep the original values: formatting numeric IDs as text can merge distinct
  # large identifiers through rounding before grouping.
  ids <- data[[id]]
  if (anyNA(ids[included]) || any(!nzchar(trimws(as.character(ids[included])))))
    stop("patient_id_missing",
      call. = FALSE)
  selected_ids <- unique(ids[included])
  # Check all observed outcomes for included patients, including otherwise excluded levels,
  # consistently across independent-row and patient-summary modes.
  all_groups <- split(seq_len(nrow(data)), match(ids, selected_ids))
  for (idx in all_groups) {
    values <- unique(as.character(data[[outcome]][idx]))
    values[values == ""] <- NA_character_
    if (length(values[!is.na(values)]) > 1L)
      stop("patient_outcome",
        call. = FALSE)
  }
  if (identical(method, "rows")) {
    if (anyDuplicated(ids[included]))
      stop("patient_repeated",
        call. = FALSE)
    return(list(data = selected, rows = nrow(selected), patients = length(selected_ids)))
  }
  groups <- split(which(included), match(ids[included], selected_ids))
  if (!is.null(subgroup) && nzchar(subgroup)) {
    if (any(vapply(groups, function(idx) length(unique(data[[subgroup]][idx])) > 1L,
      logical(1))))
      stop("patient_subgroup",
        call. = FALSE)
  }
  result <- data[vapply(groups, `[`, integer(1), 1L), , drop = FALSE]
  summarize <- if (identical(method, "patientMedian")) stats::median else mean
  for (marker in unique(markers)) {
    result[[marker]] <- vapply(groups, function(idx) {
      values <- data[[marker]][idx]
      if (all(is.na(values))) NA_real_ else summarize(values, na.rm = TRUE)
    }, numeric(1))
  }
  rownames(result) <- NULL
  list(data = result, rows = nrow(selected), patients = nrow(result))
}
