# Joint resampling for fixed readers. Estimands retain their own masks within
# each resampled whole case/cluster. Invalid draws are reported, never removed.
.readerResample <- function(data, statistic, clusters = NULL, samples = 1000L,
                            confidence = 0.95, seed = 42L, checkpoint = NULL) {
  # i18n-exempt: `status` values are identifiers compared in code (below, and by name in
  #   wsiaccuracy-metrics.R); callers translate them for display, pathagreement with
  #   .readerResampleStatusText(). The stop() messages are internal argument checks.
  stopifnot(is.data.frame(data), is.function(statistic), length(samples) == 1L,
            is.finite(samples), samples >= 20,
            length(confidence) == 1L, is.finite(confidence), confidence > 0, confidence < 1)
  samples <- as.integer(round(samples))
  seed <- as.integer(round(seed))
  point <- statistic(data)
  if (is.null(names(point)) || anyDuplicated(names(point))) stop("Statistics need unique names.")
  n <- nrow(data)
  if (!is.null(clusters)) {
    if (length(clusters) != n || anyNA(clusters) || any(!nzchar(as.character(clusters)))) {
      stop("Cluster IDs must be present for every resampled row.")
    }
  }
  groups <- if (is.null(clusters)) as.list(seq_len(n)) else split(seq_len(n), clusters, drop = TRUE)
  units <- length(groups)
  out <- data.frame(metric = names(point), estimate = unname(point),
                    lower = NA_real_, upper = NA_real_, attempted = 0L, valid = 0L,
                    undefined = 0L, boundary = 0L, constant = FALSE,
                    status = "Fewer than two sampling units", stringsAsFactors = FALSE)
  if (units < 2L) return(out)
  withr::local_seed(seed)
  draws <- matrix(NA_real_, samples, length(point))
  for (b in seq_len(samples)) {
    if (!is.null(checkpoint) && b %% 25L == 0L) checkpoint()
    idx <- unlist(groups[sample.int(units, units, replace = TRUE)], use.names = FALSE)
    value <- statistic(data[idx, , drop = FALSE])
    if (!identical(names(value), names(point))) stop("Resampled statistics changed names.")
    draws[b, ] <- value
  }
  alpha <- (1 - confidence) / 2
  for (j in seq_along(point)) {
    x <- draws[, j]
    ok <- is.finite(x)
    out$attempted[j] <- samples
    out$valid[j] <- sum(ok)
    out$undefined[j] <- sum(!ok)
    nm <- names(point)[j]
    # Kappa and modality differences span [-1, 1], where 0 is an interior value,
    # not a boundary; proportions and rates lie on [0, 1].
    out$boundary[j] <- if (grepl("kappa|difference", nm, ignore.case = TRUE)) {
      sum(abs(x[ok] - 1) <= 1e-12 | abs(x[ok] + 1) <= 1e-12)
    } else {
      sum(abs(x[ok]) <= 1e-12 | abs(x[ok] - 1) <= 1e-12)
    }
    out$constant[j] <- all(ok) && diff(range(x)) < .Machine$double.eps^0.5
    out$status[j] <- if (!is.finite(point[j])) "Point estimate is undefined" else
      if (any(!ok)) "Undefined bootstrap draws; CI unavailable" else
      if (out$constant[j]) "Constant bootstrap distribution; CI unavailable" else "Percentile bootstrap"
    if (identical(out$status[j], "Percentile bootstrap")) {
      out[j, c("lower", "upper")] <- stats::quantile(x, c(alpha, 1 - alpha), names = FALSE)
    }
  }
  out
}

# Display text for the status identifiers of .readerResample(). `.` is the caller's
# translator (from .callerTranslator()), passed in so that a call from inside a closure is
# translated too.
.readerResampleStatusText <- function(status, .) {
  # i18n-exempt: the names are the English identifiers being looked up; every value is translated
  text <- c("Fewer than two sampling units" = .("Fewer than two sampling units"),
            "Point estimate is undefined" = .("Point estimate is undefined"),
            "Undefined bootstrap draws; CI unavailable" = .("Undefined bootstrap draws; CI unavailable"),
            "Constant bootstrap distribution; CI unavailable" = .("Constant bootstrap distribution; CI unavailable"),
            "Percentile bootstrap" = .("Percentile bootstrap"))
  shown <- unname(text[status])
  ifelse(is.na(shown), status, shown)
}
