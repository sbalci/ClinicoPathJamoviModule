# Observed-time state probabilities, with a common risk set for every cause.
.observedCifReport <- function(time, status, cutpoints, group = NULL,
                               conf.type = "log-log",
                               extend_exhausted = FALSE) {
  if (is.null(group)) group <- rep("Overall", length(time))
  if (length(time) != length(status) || length(time) != length(group) ||
      anyNA(time) || anyNA(status) || anyNA(group) ||
      any(!is.finite(time) | time < 0) || any(!status %in% 0:2)) {
    stop("Cumulative incidence requires complete finite times and event codes 0, 1, 2.")
  }
  cutpoints <- sort(unique(cutpoints[is.finite(cutpoints) & cutpoints >= 0]))
  rows <- list()
  omitted <- character()
  group_levels <- if (is.factor(group)) levels(droplevels(group)) else unique(as.character(group))
  for (g in group_levels) {
    keep <- as.character(group) == g
    d <- data.frame(time = time[keep], status = status[keep])
    max_t <- max(d$time)
    tail_status <- d$status[d$time == max_t]
    exhausted <- isTRUE(extend_exhausted) &&
      length(tail_status) > 0 && all(tail_status != 0)
    times <- if (exhausted) cutpoints else cutpoints[cutpoints <= max_t]
    if (!exhausted && any(cutpoints > max_t)) omitted <- c(omitted, g)
    if (!length(times)) next
    d$state <- factor(d$status, levels = 0:2,
                      labels = c("censored", "target", "competing"))
    if (any(d$status != 0)) {
      fit <- survival::survfit(survival::Surv(time, state) ~ 1, data = d,
                               conf.type = conf.type)
      s <- summary(fit, times = times, extend = TRUE)
      estimate <- s$pstate[, match(c("(s0)", "target", "competing"), s$states),
                           drop = FALSE]
      lower <- s$lower[, match(c("(s0)", "target", "competing"), s$states),
                       drop = FALSE]
      upper <- s$upper[, match(c("(s0)", "target", "competing"), s$states),
                       drop = FALSE]
    } else {
      estimate <- cbind(rep(1, length(times)), 0, 0)
      lower <- upper <- matrix(NA_real_, nrow = length(times), ncol = 3)
    }
    boundary <- estimate <= 0 | estimate >= 1
    lower[boundary] <- upper[boundary] <- NA_real_
    for (j in seq_along(times)) {
      for (k in 1:3) {
        rows[[length(rows) + 1L]] <- data.frame(
          group = g, time = times[j],
          cause = c("Event-free", "Event of interest", "Competing event(s)")[k],
          estimate = estimate[j, k], lower = lower[j, k], upper = upper[j, k],
          n_risk = sum(d$time >= times[j]),
          n_events = sum(d$time <= times[j] &
            if (k == 1) d$status != 0 else d$status == k - 1L),
          n_censored = sum(d$time <= times[j] & d$status == 0),
          stringsAsFactors = FALSE
        )
      }
    }
  }
  list(table = if (length(rows)) do.call(rbind, rows) else data.frame(),
       omitted = omitted)
}

# One row per group, time point and state. All three are known before the calculation, so .init() lays
# the rows out and .populateObservedCif() fills them.
.observedCifStates <- function(translate) {
  . <- translate
  # The report keeps English keys; the row label is what the user reads.
  c("Event-free" = .("Event-free"), "Event of interest" = .("Event of interest"),
    "Competing event(s)" = .("Competing event(s)"))
}
.observedCifKey <- function(group, time, state) paste(group, time, state, sep = "|")

.layoutObservedCif <- function(table, groups, cutpoints) {
  . <- .callerTranslator(parent.frame())
  states <- .observedCifStates(.)
  rows <- expand.grid(state = names(states),
                      time = sort(unique(cutpoints[is.finite(cutpoints) & cutpoints >= 0])),
                      group = as.character(groups), stringsAsFactors = FALSE)
  if (nrow(rows) == 0 || nrow(rows) > 200) return(invisible(table))
  .layoutRows(table, .observedCifKey(rows$group, rows$time, rows$state),
              lapply(seq_len(nrow(rows)), function(i) list(
                group = .rocLabel(rows$group[i], note = FALSE), time = rows$time[i],
                cause = unname(states[rows$state[i]]))))
}

.populateObservedCif <- function(table, time, status, cutpoints, group = NULL,
                                 conf.type = "log-log",
                                 extend_exhausted = FALSE) {
  . <- .callerTranslator(parent.frame())   # jmvcore's .() needs `self`; a file-level helper has none
  result <- .observedCifReport(time, status, cutpoints, group,
                               conf.type = conf.type,
                               extend_exhausted = extend_exhausted)
  cause_label <- .observedCifStates(.)
  filled <- character()
  for (i in seq_len(nrow(result$table))) {
    row <- as.list(result$table[i, ])
    key <- .observedCifKey(row$group, row$time, row$cause)
    row$group <- .rocLabel(row$group, note = FALSE)
    row$cause <- unname(cause_label[as.character(row$cause)])
    .fillRow(table, key, row)
    filled <- c(filled, key)
    # A probability of exactly 0 or 1 has no interval; a numeric NA would be drawn as "NaN".
    .footnoteMissingCells(table, key, row[c("lower", "upper")],
                          .("No confidence interval: the estimate is exactly 0% or 100% at this time."))
  }
  for (key in setdiff(unlist(table$rowKeys), filled)) {
    observed <- any(startsWith(key, paste0(unique(as.character(group)), "|")))
    for (col in c("estimate", "lower", "upper", "n_risk", "n_events", "n_censored"))
      table$setCell(rowKey = key, col = col, value = "")
    table$addFootnote(rowKey = key, col = "estimate",
      if (is.null(group) || observed) .("Beyond the observed follow-up of this group.")
      else .("No patients remain in this group after exclusions."))
  }
  table$setNote("estimand", .("Aalen\u2013Johansen estimates within each group's observed follow-up. Event-free probability and both cumulative incidences sum to one. Competing events are pooled according to the selected outcome mapping. Risk counts are just before the stated time; event and censoring counts are cumulative through that time. Event-free rows count all terminal events. Boundary confidence intervals are unavailable. A late plateau does not establish cure."))
  table$setNote("support", if (length(result$omitted)) .pasteT(.("Time points beyond observed follow-up have no estimate for: {omitted}."), omitted = paste(.rocLabel(result$omitted, note = TRUE), collapse = ", ")) else NULL)
  invisible(result)
}
