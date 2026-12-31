# Options that name one of the selected readers. Empty is NULL in jamovi and "" in these files.
.paReaderNameOptions <- c("readerPair1", "readerPair2", "compositeReader",
                          "transitionBaseline", "transitionComparison")

# Input preparation for the opt-in reader diagnostic workflow. No row is dropped
# for another reader's missing value; estimators choose their own populations.
.paReaderDefaults <- function() {
  list(readerWorkflow = "off", vars = NULL, readerScores = NULL,
       referenceStandard = NULL, caseID = NULL, useMetadataRows = FALSE,
       readerCluster = NULL, readerPositive = "", readerNegative = "",
       referencePositive = "", referenceNegative = "", referenceAccuracy = TRUE,
       readerPopulation = "available", clinicalCutoff = "", positiveRule = "ge",
       nearCutoffWidth = "", ordinalCutoff = "", nearCutoffLevels = "",
       readerPairs = "all", readerPair1 = "", readerPair2 = "", readerCaseLimit = 50L,
       readerIntervals = TRUE, readerBootstrap = FALSE, readerConfidence = 0.95,
       bootstrapSamples = 1000L, seed = 42L, wght = "unweighted",
       showKappaBalanced = FALSE, compositeReader = "",
       referenceType = "legacy", referenceDescription = "", targetDefinition = "",
       readerNondiagnostic = FALSE, readerNondiagnosticLevel = "",
       readerAllObservedAgreement = FALSE, readerFormat = "wide",
       readerID = NULL, modality = NULL, rating = NULL,
       baselineModality = "", comparisonModality = "", readerModalityComparison = FALSE,
       modalityPopulation = "determinate", readerTransitions = FALSE,
       transitionBaseline = "", transitionComparison = "")
}

# Keep ordinary labels readable and quote both sides when a separator or
# quote occurs inside a name. Row keys never depend on these display labels.
.paPairNames <- function(x) {
  if (any(grepl(" vs | - | and ", x) | grepl('"', x, fixed = TRUE))) {
    encodeString(x, quote = '"')
  } else x
}

# Keep short decimal labels when they round-trip. A rounded string can otherwise
# hide a threshold crossing (for example, 0.3 versus 0.1 + 0.2).
.paReaderScoreText <- function(x) {
  if (!is.numeric(x)) return(as.character(x))
  # as.character() honors OutDec while numeric parsing always expects a dot.
  text <- sub(getOption("OutDec", "."), ".", as.character(x), fixed = TRUE)
  text[is.na(x)] <- NA_character_
  precise <- is.finite(x) & as.numeric(text) != x
  if (any(precise)) text[precise] <- .patientIDLabels(x[precise])
  text
}

.paReaderPrepare <- function(data, options) {
  o <- utils::modifyList(.paReaderDefaults(), options, keep.null = TRUE)
  . <- .callerTranslator(parent.frame())   # jmvcore's .() needs `self`; a file-level helper has none
  # NA factor levels carry integer codes; restore missing codes before cutoff
  # comparisons and status counts. Keep declared order and variable metadata.
  selected <- unique(c(o[["vars"]], o[["readerScores"]], o[["referenceStandard"]], o[["caseID"]],
                       o[["readerCluster"]], o[["readerID"]], o[["modality"]], o[["rating"]]))
  for (v in intersect(selected, names(data))) {
    x <- data[[v]]
    if (is.factor(x) && anyNA(levels(x))) {
      old_levels <- levels(x)
      values <- attr(x, "values", exact = TRUE)
      levels(x) <- old_levels
      if (!is.null(values) && length(values) == length(old_levels)) {
        attr(x, "values") <- values[!is.na(old_levels)]
      }
      data[[v]] <- x
    }
  }
  if (identical(o$readerFormat, "long")) return(.paReaderPrepareLong(data, o))
  pending <- function(message) list(ready = FALSE, message = message)
  numeric_mode <- identical(o$readerWorkflow, "numeric_cutoff")
  vars <- if (numeric_mode) o$readerScores else o$vars
  if (length(vars) < 2L) return(pending(.("Select at least two independent reader columns.")))
  if (anyDuplicated(vars)) stop(.("Select distinct reader columns."))
  if (o$referenceAccuracy && any(o$referenceStandard %in% vars)) {
    stop(.("The reference must be a separate column from the reader ratings."))
  }
  selected <- c(vars, o$referenceStandard, o$caseID, o$readerCluster)
  if (!all(selected %in% names(data))) stop(.("A selected column is not in the data."))
  if (!o$readerWorkflow %in% c("binary", "numeric_cutoff", "ordinal_cutoff")) {
    stop(.("Choose a reader workflow."))
  }
  rows <- seq_len(nrow(data))
  meta <- rep(FALSE, length(rows))
  if (o$useMetadataRows) {
    if (!length(o$caseID)) {
      return(pending(.("Metadata rows require a case ID variable. Select the variable containing META_ identifiers and run the analysis again.")))
    }
    meta <- grepl("^META_", as.character(data[[o$caseID]]), ignore.case = TRUE)
  }
  rows <- rows[!meta]
  raw <- data[rows, vars, drop = FALSE]
  # [.factor drops custom metadata when case rows are selected.
  for (v in vars) {
    attr(raw[[v]], "label") <- attr(data[[v]], "label", exact = TRUE)
    attr(raw[[v]], "values") <- attr(data[[v]], "values", exact = TRUE)
  }
  original_raw <- raw
  nd_match <- function(vec) {
    if (!isTRUE(o[["readerNondiagnostic"]])) return(rep(FALSE, length(vec)))
    nd_lbl <- o[["readerNondiagnosticLevel"]]
    hit <- !is.na(vec) & as.character(vec) == nd_lbl
    if (numeric_mode && is.numeric(vec)) {
      nd_num <- suppressWarnings(as.numeric(nd_lbl))
      if (length(nd_num) == 1L && is.finite(nd_num)) {
        hit <- hit | (!is.na(vec) & abs(vec - nd_num) <= 1e-12 * max(1, abs(nd_num)))
      }
    }
    hit
  }
  if (isTRUE(o[["readerNondiagnostic"]])) {
    if (!nzchar(o$readerNondiagnosticLevel)) return(pending(.("Enter the exact nondiagnostic label.")))
    if (numeric_mode) {
      nd_num <- suppressWarnings(as.numeric(trimws(o$readerNondiagnosticLevel)))
      if (length(nd_num) != 1L || is.na(nd_num) || !is.finite(nd_num)) {
        stop(.pasteT(.("For numeric cutoff workflows, the nondiagnostic code must be a single finite number (got '{level}')."),
                     level = o$readerNondiagnosticLevel))
      }
    }
    # One label is shared by every reader column, which a LevelSelector cannot list, so the
    # typed label is checked here: with factor readers it must be one of their levels. A
    # mistyped label would otherwise leave the real nondiagnostic level in the severity scale.
    nd_levels <- unique(unlist(lapply(raw, function(x) if (is.factor(x)) levels(x)), use.names = FALSE))
    if (all(vapply(raw, is.factor, logical(1))) && !o$readerNondiagnosticLevel %in% nd_levels) {
      stop(.pasteT(.("The nondiagnostic label must match a level of the reader columns. Available: {levels}"),
                   levels = paste(nd_levels, collapse = ", ")))
    }
    if (o$readerWorkflow == "binary" &&
        o$readerNondiagnosticLevel %in% c(o$readerPositive, o$readerNegative)) {
      stop(.("Nondiagnostic and positive/negative reader labels must differ."))
    }
    for (v in vars) {
      nd <- nd_match(raw[[v]])
      raw[[v]][nd] <- NA
      if (is.factor(raw[[v]])) {
        raw[[v]] <- factor(as.character(raw[[v]]),
          levels = setdiff(levels(raw[[v]]), o$readerNondiagnosticLevel),
          ordered = is.ordered(raw[[v]]))
      }
    }
  }
  # Remove metadata-only factor labels across all workflows (including
  # ordinal_cutoff) while preserving the declared order of case categories.
  only_meta <- setdiff(unlist(lapply(data[meta, vars, drop = FALSE], as.character)),
                       unlist(lapply(raw, as.character)))
  for (v in vars) {
    if (is.factor(raw[[v]]) && any(meta)) {
      raw[[v]] <- factor(as.character(raw[[v]]),
                        levels = setdiff(levels(raw[[v]]), only_meta),
                        ordered = is.ordered(raw[[v]]))
    }
  }
  if (!length(rows)) return(pending(.("No case rows remain after removing metadata.")))
  levels_for <- function(x) if (is.factor(x)) levels(x) else unique(as.character(x[!is.na(x)]))
  labels <- function(positive, negative, available, reader) {
    if (identical(positive, negative)) {
      stop(if (reader) .("Reader positive and negative labels must differ.")
           else .("Reference positive and negative labels must differ."))
    }
    if (!all(c(positive, negative) %in% available)) {
      stop(.pasteT(if (reader) .("Reader labels must match available levels: {levels}")
                   else .("Reference labels must match available levels: {levels}"),
                   levels = paste(available, collapse = ", ")))
    }
  }
  number <- function(x, message) {
    value <- suppressWarnings(as.numeric(x))
    if (length(value) != 1L || !is.finite(value)) stop(message)
    value
  }
  available <- unique(unlist(lapply(raw, levels_for), use.names = FALSE))
  calls <- near <- matrix(NA, nrow(raw), length(vars), dimnames = list(NULL, vars))
  near[,] <- FALSE
  has_band <- FALSE
  scale <- NULL
  if (o$readerWorkflow == "binary") {
    if (!nzchar(o$readerPositive) || !nzchar(o$readerNegative)) {
      return(pending(.pasteT(.("Specify positive and negative reader labels. Available: {levels}"),
                             levels = paste(available, collapse = ", "))))
    }
    # When nondiagnostic is active and non-factor readings are all ND/single-class,
    # an unobserved label is allowed; declared factor levels still reject typos.
    allowed <- if (isTRUE(o[["readerNondiagnostic"]]) &&
                   (!length(available) || !any(vapply(raw, is.factor, logical(1))))) {
      union(available, c(o$readerPositive, o$readerNegative))
    } else {
      available
    }
    labels(o$readerPositive, o$readerNegative, allowed, reader = TRUE)
    for (j in seq_along(vars)) {
      x <- as.character(raw[[j]])
      calls[, j] <- ifelse(x %in% c(o$readerPositive, o$readerNegative),
                          x == o$readerPositive, NA)
    }
    rule <- .pasteT(.("Positive: {positive} Negative: {negative}"),
                    positive = o$readerPositive, negative = o$readerNegative)
  } else {
    if (numeric_mode) {
      if (!all(vapply(raw, is.numeric, logical(1)))) stop(.("Numeric cutoff mode requires numeric scores."))
      if (any(vapply(raw, function(x) any(!is.finite(x) & !is.na(x)), logical(1)))) {
        stop(.("Reader scores contain infinite values. Correct them or mark them missing."))
      }
      if (!nzchar(o$clinicalCutoff)) return(pending(.("Enter the prespecified clinical cutoff.")))
      boundary <- number(o$clinicalCutoff, .("Clinical cutoff must be one finite number."))
      scores <- as.matrix(raw)
      if (nzchar(o$nearCutoffWidth)) {
        width <- number(o$nearCutoffWidth, .("Near-cutoff width must be one finite number."))
        if (width < 0) stop(.("Near-cutoff width must be nonnegative."))
        near <- abs(scores - boundary) <= width + 1e-12 * pmax(1, abs(boundary), abs(scores))
        has_band <- TRUE
      }
    } else {
      if (!all(vapply(raw, is.ordered, logical(1)))) {
        stop(.("Ordinal cutoff mode requires ordered factors with a common declared level order."))
      }
      # A reader who never used a grade lacks that level; put every reader on
      # the one order their levels determine, and name the cause when none exists.
      merge <- .paMergeOrdinalLevels(raw)
      detail <- merge$detail
      if (merge$status == "conflict") {
        stop(.pasteT(.("Ordinal cutoff mode needs one shared category order, but {rater1} places {level1} before {level2} while {rater2} places {level2} before {level1}."),
                     rater1 = detail$rater1, rater2 = detail$rater2, level1 = detail$level1, level2 = detail$level2))
      }
      if (merge$status == "undetermined") {
        stop(.pasteT(.("Ordinal cutoff mode needs one shared category order, but no reader used both {level1} and {level2}, so their order is not defined. Declare the full level order in every reader column."),
                     level1 = detail$level1, level2 = detail$level2))
      }
      if (merge$status == "cycle") {
        stop(.("Ordinal cutoff mode needs one shared category order, and the readers' category orders cannot be combined into one."))
      }
      raw <- merge$data
      scale <- levels(raw[[1]])
      if (length(scale) < 2L) stop(.("Ordinal cutoff mode needs at least two ordered categories."))
      if (!nzchar(o$ordinalCutoff)) return(pending(.("Enter the ordinal boundary category.")))
      boundary <- match(o$ordinalCutoff, scale)
      if (is.na(boundary)) stop(.pasteT(.("Unknown ordinal boundary. Available: {levels}"),
                                        levels = paste(scale, collapse = ", ")))
      scores <- matrix(vapply(raw, as.integer, integer(nrow(raw))), nrow = nrow(raw))
      if (nzchar(o$nearCutoffLevels)) {
        # The jamovi TextBox is single-line; R callers may also supply newlines.
        band <- if (o$nearCutoffLevels %in% scale) o$nearCutoffLevels else
          if (grepl("\n", o$nearCutoffLevels, fixed = TRUE))
            strsplit(o$nearCutoffLevels, "\n", fixed = TRUE)[[1]] else
              trimws(strsplit(o$nearCutoffLevels, ";", fixed = TRUE)[[1]])
        if (!all(band %in% scale)) stop(.("Every near-cutoff category must match a declared ordinal level."))
        near <- matrix(scores %in% match(band, scale), nrow(raw), length(vars))
        has_band <- TRUE
      }
    }
    calls <- switch(o$positiveRule, ge = scores >= boundary, gt = scores > boundary,
                    le = scores <= boundary, lt = scores < boundary,
                    stop(.("Unknown cutoff inequality.")))
    colnames(calls) <- vars
    signs <- c(ge = ">=", gt = ">", le = "<=", lt = "<")
    rule <- .pasteT(.("Positive when score {sign} {cutoff}"), sign = signs[[o$positiveRule]],
                    cutoff = if (numeric_mode) o$clinicalCutoff else o$ordinalCutoff)
  }
  near[is.na(near)] <- FALSE
  ref <- rep(NA, nrow(raw))
  ref_raw <- rep(NA_character_, nrow(raw))
  ref_ready <- FALSE
  ref_message <- .("Reference accuracy is off or no reference was selected.")
  if (o$referenceAccuracy && length(o$referenceStandard)) {
    ref_col <- data[[o$referenceStandard]]
    ref_raw <- as.character(ref_col[rows])
    ref_levels <- levels_for(ref_col[rows])
    if (any(meta) && is.factor(ref_col)) {
      only_meta_ref <- setdiff(as.character(ref_col[meta]), ref_raw)
      ref_levels <- setdiff(ref_levels, only_meta_ref)
    }
    if (!nzchar(o$referencePositive) || !nzchar(o$referenceNegative)) {
      ref_message <- .pasteT(.("Specify both reference labels. Available: {levels}"),
                             levels = paste(ref_levels, collapse = ", "))
    } else {
      labels(o$referencePositive, o$referenceNegative, ref_levels, reader = FALSE)
      ref <- ifelse(ref_raw %in% c(o$referencePositive, o$referenceNegative),
                    ref_raw == o$referencePositive, NA)
      ref_ready <- TRUE
      ref_message <- .pasteT(.("Column: {column} positive: {positive} negative: {negative}"),
        column = o$referenceStandard, positive = o$referencePositive, negative = o$referenceNegative)
    }
  }
  ids <- as.character(rows)
  if (length(o$caseID)) {
    supplied <- .patientIDLabels(data[[o$caseID]][rows])
    ok <- !is.na(supplied) & nzchar(supplied)
    ids[ok] <- supplied[ok]
  }
  clusters <- NULL
  if (length(o$readerCluster)) {
    clusters <- .patientIDLabels(data[[o$readerCluster]][rows])
    if (anyNA(clusters) || any(!nzchar(clusters))) stop(.("Every case row must have a patient/cluster ID."))
  }
  pairs <- utils::combn(seq_along(vars), 2, simplify = FALSE)
  if (o$readerPairs == "selected") {
    if (!nzchar(o$readerPair1) || !nzchar(o$readerPair2)) return(pending(.("Choose both readers of the selected pair.")))
    idx <- match(c(o$readerPair1, o$readerPair2), vars)
    if (anyNA(idx) || idx[1] == idx[2]) stop(.("The selected pair must name two distinct selected reader columns."))
    pairs <- list(idx)
  }
  status <- matrix("determinate", nrow(raw), ncol(raw), dimnames = dimnames(calls))
  for (j in seq_along(vars)) {
    status[is.na(calls[, j]), j] <- "unmapped"
    status[is.na(original_raw[[j]]), j] <- "missing"
    if (isTRUE(o[["readerNondiagnostic"]])) {
      nd <- nd_match(original_raw[[j]])
      status[nd, j] <- "nondiagnostic"
    }
  }
  if (isTRUE(o[["readerNondiagnostic"]]) && any(status == "unmapped")) {
    bad <- unique(unlist(lapply(seq_along(vars), function(j)
      as.character(original_raw[[j]][status[, j] == "unmapped"]))))
    stop(.pasteT(.("Unmapped reader labels: {labels} Map them explicitly; they are not nondiagnostic."),
                 labels = paste(bad, collapse = ", ")))
  }
  reference_state <- if (!ref_ready) {
    rep("inactive", nrow(raw))
  } else {
    ifelse(is.na(ref_raw), "missing", ifelse(is.na(ref), "excluded_level", "eligible"))
  }
  list(ready = TRUE, options = o, raw = raw, original_raw = original_raw,
       status = status, reference_state = reference_state, calls = calls, near = near,
       has_band = has_band, reference = ref, reference_raw = ref_raw,
       reference_ready = ref_ready, reference_message = ref_message,
       rows = rows, ids = ids, clusters = clusters, pairs = pairs, rule = rule,
       scale = scale, metadata_n = sum(meta), vars = vars,
       shared = stats::complete.cases(calls) & !is.na(ref))
}

# One ordered scale for raters who did not all use every grade.
#
# A jamovi column carries only the levels that occur in it, so a rater
# who never called "Absent" held a 3-level ordered factor beside the
# others' 4 levels. .commonOrdinalScale() then failed and weighted
# kappa, ordinal alpha, ICC and AC2 all fell back to nominal scoring
# (unweighted 0.377 for a quadratic-weighted 0.604 on the IHC example).
# When every rater is an ordered factor and the raters' level orders
# determine exactly ONE merged order - every rater's levels are a
# subsequence of it, or numeric labels that every rater orders by value -
# all columns are re-levelled to that order.
# Unordered data are returned unchanged. Orders that contradict each
# other, or leave two levels unordered, are reported, never guessed.
.paMergeOrdinalLevels <- function(df) {
    out <- list(data = df, status = "not_ordinal")
    if (ncol(df) == 0 || !all(vapply(df, is.ordered, logical(1)))) {
        return(out)
    }
    lv <- lapply(df, levels)
    if (all(vapply(lv, identical, logical(1), lv[[1]]))) {
        out$status <- "identical"
        return(out)
    }
    raters <- names(df)
    # Two raters that place a shared pair of levels in opposite order.
    for (i in seq_along(lv)) for (j in seq_along(lv)) {
        if (i >= j) next
        common <- intersect(lv[[i]], lv[[j]])
        if (length(common) < 2) next
        in_i <- common[order(match(common, lv[[i]]))]
        in_j <- common[order(match(common, lv[[j]]))]
        if (!identical(in_i, in_j)) {
            k <- which(in_i != in_j)[1]
            a <- in_i[k]
            b <- in_j[k]
            out$status <- "conflict"
            out$detail <- list(rater1 = raters[i], rater2 = raters[j], level1 = a, level2 = b)
            return(out)
        }
    }
    nodes <- unique(unlist(lv, use.names = FALSE))
    # Integer-coded scores (IHC 0/1/2/3) fix the order by their values: a
    # rater who used {0, 3} beside {0, 1, 2} leaves no ambiguity, though
    # the precedence edges alone do. Only when every rater's levels
    # increase numerically; a reverse-coded rater goes to the sort below.
    num <- suppressWarnings(as.numeric(nodes))
    numeric_scale <- all(is.finite(num)) && !anyDuplicated(num) &&
        all(vapply(lv, function(l) !is.unsorted(as.numeric(l), strictly = TRUE), logical(1)))
    # Kahn's topological sort over "a directly precedes b" edges; the
    # merged order is accepted only when it is unique.
    edges <- do.call(rbind, lapply(lv, function(l) {
        if (length(l) > 1) cbind(utils::head(l, -1), l[-1]) else NULL
    }))
    merged <- if (numeric_scale) nodes[order(num)] else character()
    remaining <- if (numeric_scale) character() else nodes
    while (length(remaining) > 0) {
        blocked <- if (is.null(edges)) character() else
            edges[edges[, 1] %in% remaining & edges[, 2] %in% remaining, 2]
        ready <- remaining[!remaining %in% blocked]
        if (length(ready) != 1) {
            out$status <- if (length(ready) == 0) "cycle" else "undetermined"
            if (length(ready) > 1) {
                out$detail <- list(level1 = ready[1], level2 = ready[2])
            }
            return(out)
        }
        merged <- c(merged, ready)
        remaining <- setdiff(remaining, ready)
    }
    for (col in names(df)) {
        label <- attr(df[[col]], "label", exact = TRUE)
        df[[col]] <- factor(as.character(df[[col]]), levels = merged, ordered = TRUE)
        attr(df[[col]], "label") <- label
    }
    out$data <- df
    out$status <- "merged"
    out$scale <- merged
    out$missing <- lapply(lv, function(l) setdiff(merged, l))
    out
}
