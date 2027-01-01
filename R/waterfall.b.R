#' @title Treatment Response Analysis (Waterfall) Class
#'
#' @description R6 class for performing treatment response analysis using waterfall plots.
#' @name waterfallClass
#' @importFrom R6 R6Class
#' @importFrom withr local_seed
#' @import jmvcore
#' @return An \code{R6} class generator object for the \code{waterfallClass} backend; used internally by the jamovi analysis wrapper and not called directly.
waterfallClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "waterfallClass",
    inherit = waterfallBase,
    private = list(

        # Numeric NA is serialized as NaN by this jmvcore build. At the table
        # boundary, preserve named entries but encode unavailable cells as NULL.
        .tableValues = function(values) {
            lapply(values, function(value) {
                if (is.numeric(value) && length(value) == 1L && is.na(value))
                    NULL else value
            })
        },

        # Keep the usual one decimal for times unless a small positive value
        # (e.g. one day in years) would lose precision. Numeric cells stay unrounded.
        .timeText = function(x) {
          if (is.na(x)) return("")
          if (x != 0 && abs(x) < 0.1) sprintf("%.3g", x) else sprintf("%.1f", x)
        },

        # Only working frames use these aliases; options and source data retain user names.
        .columnMap = NULL,
        .processedName = function(name) {
            if (is.null(name) || length(name) == 0 || is.null(private$.columnMap)) return(name)
            alias <- unname(private$.columnMap[name])
            if (length(alias) == 1 && !is.na(alias)) alias else name
        },

        # RECIST v1.1 Constants ----
        RECIST_CR_THRESHOLD = -100,  # Complete Response threshold (\u2264-100%)
        RECIST_PR_THRESHOLD = -30,   # Partial Response threshold (\u2264-30%)
        RECIST_PD_THRESHOLD = 20,    # Progressive Disease threshold (\u2265+20%, inclusive)
        RECIST_SD_MIN = -30,         # Stable Disease minimum (-30%)
        RECIST_SD_MAX = 20,          # Stable Disease maximum (20%)
        # Tolerance for the inclusive thresholds. Percent changes computed from raw
        # sums carry rounding error (a sum of exactly 1.2 x the nadir gave a +19.99999999999999%
        # increase), which silently dropped ~40% of exact-boundary progressions.
        RECIST_TOL = 1e-8,

        # Get validation messages for the basic-data / column checks. The
        # per-scenario messages that used to live here are built inline (with
        # sprintf + .()) at their single call sites in .validateData.
        .getValidationMessages = function() {
          list(
            no_data = .("Error: No data provided or data is empty."),
            missing_columns = .("Error: Missing required columns:"),
            available_columns = .("Available columns:")
          )
        },

        # HTML sanitization for security
        .safeHtmlOutput = function(text) {
          if (is.null(text) || length(text) == 0) return("")
          text <- as.character(text)
          # Sanitize potentially dangerous characters
          text <- gsub("&", "&amp;", text, fixed = TRUE)
          text <- gsub("<", "&lt;", text, fixed = TRUE)
          text <- gsub(">", "&gt;", text, fixed = TRUE)
          text <- gsub("\"", "&quot;", text, fixed = TRUE)
          # Only the five named structural entities survive jamovi's renderer and
          # Word/PDF export; numeric references (&#x27;) and escaped slashes do not.
          text <- gsub("'", "&apos;", text, fixed = TRUE)
          return(text)
        },

        # Initialize notice collection list
        .noticeList = list(),
        # Patients whose change below -100% was capped this run (for the report text)
        .nCapped = 0L,
        # Patients whose category came from the category-override variable this run
        .nOverridden = 0L,
        # Several rows per patient without a time variable (baseline rows compete)
        .multiNoTime = FALSE,
        # Patients with any change below -100% (capped) this run
        .cappedIds = NULL,

        # Add a notice to the collection
        # Native jmvcore::Notice banners for every message (decision of 2026-12-30); the drawn HTML panel is
        # gone. One line each, "title: content". Renderer: R/utils-native-notices.R. Guide section 13.
        .addNotice = function(type, title, content) {
          private$.noticeList <- c(private$.noticeList,
                                     list(list(type = type, title = title, content = content)))
        },

        .renderNotices = function() {
          .renderNativeNotices(self, private$.noticeList)
        },

        # Calculate statistical power for response rates
        # `min_abs` is the RECIST v1.1 5 mm absolute increase expressed in
        # percentage points of this patient's baseline (500 / baseline in mm); NA
        # when the size is unknown (percentage input, or no unit stated).
        .progressionTimes = function(times, values, after_time, min_abs = NA_real_,
                                     supplied_visit_times = numeric(0)) {
          ok <- !is.na(times) & !is.na(values) & times >= 0
          times <- times[ok]
          values <- values[ok]
          if (length(times) == 0) return(numeric(0))

          # Rows at the same time are one visit: the larger value goes first, so
          # two rows of one visit can never read as a rise over each other, and
          # the result does not depend on the row order (R74).
          ord <- order(times, -values)
          times <- times[ord]
          values <- values[ord]

          burden <- 100 + values
          nadir_burden <- pmin(100, cummin(burden))
          # After a complete response the nadir is zero, so a relative increase is
          # undefined; any burden above zero is then the lesion reappearing, which
          # RECIST v1.1 counts as progression. (Returning NA here censored every
          # relapsing CR and pushed the KM median to "not reached".)
          rel_increase <- ifelse(nadir_burden > 0,
                                 (burden - nadir_burden) / nadir_burden * 100,
                                 ifelse(burden > 0, Inf, NA_real_))

          # RECIST v1.1 PD needs BOTH >= 20% over the nadir AND >= 5 mm absolute.
          # Without the absolute rule a small sum (3 mm on a 10 mm nadir) is PD.
          abs_ok <- is.infinite(rel_increase) | is.na(min_abs) |
            (burden - nadir_burden) >= min_abs - private$RECIST_TOL
          times[!is.na(rel_increase) &
                  rel_increase >= private$RECIST_PD_THRESHOLD - private$RECIST_TOL &
                  abs_ok & times > after_time & !(times %in% supplied_visit_times)]
        },

        # Time of the first progression over the nadir, the baseline included (an
        # implicit 0% at time 0 when the patient has no time-0 row, as percent-change
        # data often lack one). Inf when the patient never progressed. RECIST v1.1:
        # a progression precludes a later CR, PR or SD, so assessments after this
        # time do not count towards the best response.
        .firstProgression = function(times, values, min_abs = NA_real_,
                                     supplied_visit_times = numeric(0)) {
          ok <- !is.na(times) & !is.na(values) & times >= 0
          t <- times[ok]; v <- values[ok]
          if (!any(t == 0)) { t <- c(0, t); v <- c(0, v) }
          pt <- private$.progressionTimes(t, v, 0, min_abs, supplied_visit_times)
          if (length(pt) > 0) min(pt) else Inf
        },

        # Calculate time-to-event metrics
        #
        # One record per patient from their measured assessments:
        #   - time to first response: first post-baseline assessment at PR or better
        #   - duration of response: from first response to progression over the
        #     NADIR (RECIST v1.1: ">=20% increase taking as reference the smallest
        #     sum on study"; reappearance after CR is progression), or censored at
        #     the last MEASURED assessment - a scheduled visit without a measurement
        #     is not follow-up in response.
        # Responders are the patients whose FINAL category (after demotions and the
        # category override) is CR/PR, so TTR/DoR describe the same patients as the
        # ORR numerator. `final_categories` is data.frame(<patientID>, category).
        .calculateTimeToEventMetrics = function(df, patientID, timeVar, responseVar,
                                                final_categories = NULL,
                                                categoryVar = self$options$responseCategoryVar) {
          if (is.null(timeVar) || !timeVar %in% names(df)) {
            return(NULL)
          }

          tryCatch({
            times_all <- jmvcore::toNumeric(df[[timeVar]])
            values_all <- jmvcore::toNumeric(df[[responseVar]])
            pr_thr <- private$RECIST_PR_THRESHOLD + private$RECIST_TOL

            min_abs_all <- if ("min_abs_pct" %in% names(df)) df$min_abs_pct else rep(NA_real_, nrow(df))
            cats_all <- if (".cat_override_norm" %in% names(df)) {
              df$.cat_override_norm
            } else if (!is.null(categoryVar) && categoryVar %in% names(df) &&
                       !identical(categoryVar, responseVar)) {
              private$.normaliseCategory(df[[categoryVar]])
            } else {
              rep(NA_character_, nrow(df))
            }
            recognised_cats <- c("CR", "PR", "SD", "PD", "UNKNOWN")
            ids <- df[[patientID]]
            keep_id <- private$.hasPatientID(ids)
            kept <- which(keep_id)
            patient_ids <- unique(ids[keep_id])
            patient_groups <- split(kept, factor(match(ids[keep_id], patient_ids),
                                                levels = seq_along(patient_ids)))
            # Detect per-visit categories at the dataset level from distinct
            # evaluable post-baseline categories (CR/PR/SD/PD), so a static BOR
            # repeated across visits is not flipped by a single NE row.
            eval_cats <- c("CR", "PR", "SD", "PD")
            dataset_per_visit <- any(vapply(patient_groups, function(i) {
              ti <- times_all[i]; ci <- cats_all[i]
              ok_c <- !is.na(ti) & ti > 0 & !is.na(ci) & ci %in% eval_cats
              length(unique(ci[ok_c])) > 1L
            }, logical(1)))
            one_patient <- function(t, v, m, c_vec) {
              m <- m[!is.na(m)][1]
              ok <- !is.na(t) & (!is.na(v) | (!is.na(c_vec) & c_vec %in% recognised_cats))
              t <- t[ok]; v <- v[ok]; c_vec <- c_vec[ok]
              o <- order(t, ifelse(is.na(v), Inf, -v))
              t <- t[o]; v <- v[o]; c_vec <- c_vec[o]   # same tie rule as .progressionTimes
              per_visit_cats <- dataset_per_visit
              has_visit_cat <- per_visit_cats & !is.na(c_vec) & c_vec %in% recognised_cats
              # An NE/UNKNOWN visit (even if it carries a partial measurement)
              # is not an adequate assessment and must not affect nadir,
              # progression, best response, or censoring time.
              is_ne_visit <- !is.na(c_vec) & c_vec == "UNKNOWN"
              t_adq <- t[!is_ne_visit]
              v_adq <- v[!is_ne_visit]
              c_adq <- c_vec[!is_ne_visit]
              supplied_visit_times <- if (per_visit_cats) {
                t_adq[t_adq > 0 & !is.na(c_adq) & c_adq %in% eval_cats]
              } else {
                numeric(0)
              }
              num_first_pd <- private$.firstProgression(t_adq[!is.na(v_adq)], v_adq[!is.na(v_adq)], m,
                                                        supplied_visit_times)
              cat_first_pd <- if (per_visit_cats && any(t_adq > 0 & !is.na(c_adq) & c_adq == "PD"))
                min(t_adq[t_adq > 0 & !is.na(c_adq) & c_adq == "PD"]) else Inf
              first_pd <- min(num_first_pd, cat_first_pd)
              post <- t > 0 & !is_ne_visit & t <= first_pd
              # When a progression (supplied or numeric) occurs at a duplicated
              # timestamp, PD takes precedence over a conflicting row at that visit.
              if (is.finite(first_pd)) {
                post <- post & t < first_pd
              }
              post_v <- post & !is.na(v)
              best <- if (any(post_v)) min(v[post_v]) else NA_real_
              ttb <- if (any(post_v)) t[post_v][which.min(v[post_v])] else NA_real_
              t_meas <- t_adq[!is.na(v_adq) & t_adq >= 0]
              # An NE/unknown visit (with or without a measurement) is not an
              # adequate assessment, so it cannot extend censoring or follow-up.
              t_nonneg <- t_adq[t_adq >= 0 & (!is.na(v_adq) | (!is.na(c_adq) & c_adq %in% eval_cats))]
              last <- if (per_visit_cats && length(t_nonneg) > 0L) {
                max(t_nonneg)
              } else if (length(t_meas) > 0L) {
                max(t_meas)
              } else if (length(t_nonneg) > 0L) {
                max(t_nonneg)
              } else {
                NA_real_
              }
              # Use the numeric threshold only at visits with no supplied
              # category. A conflicting response at a supplied or numeric PD
              # visit cannot start a response, even when it appears on an earlier row.
              numeric_response <- !is_ne_visit & !(t %in% supplied_visit_times) & !is.na(v) & v <= pr_thr
              supplied_response <- has_visit_cat & !is_ne_visit & c_vec %in% c("CR", "PR")
              resp <- post & (supplied_response | numeric_response)
              if (!any(resp)) {
                return(c(ttr = NA_real_, dor = NA_real_, event = NA_real_,
                         best = best, ttb = ttb, last = last))
              }
              first <- min(t[resp])
              if (is.na(last) || last < first) last <- first
              t_num <- t_adq[!is.na(v_adq)]
              v_num <- v_adq[!is.na(v_adq)]
              # Match .firstProgression(): inject implicit (0, 0) baseline when absent
              if (length(t_num) > 0L && !any(t_num == 0)) {
                t_num <- c(0, t_num)
                v_num <- c(0, v_num)
              }
              prog_num <- private$.progressionTimes(t_num, v_num, first, m, supplied_visit_times)
              prog_cat <- if (per_visit_cats) t_adq[t_adq > first & !is.na(c_adq) & c_adq == "PD"] else numeric(0)
              prog <- sort(unique(c(prog_num, prog_cat)))
              if (length(prog) > 0)
                c(ttr = first, dor = min(prog) - first, event = 1, best = best, ttb = ttb, last = last)
              else
                c(ttr = first, dor = last - first, event = 0, best = best, ttb = ttb, last = last)
            }

            per <- lapply(patient_groups,
                          function(i) one_patient(times_all[i], values_all[i], min_abs_all[i], cats_all[i]))
            all_patients <- data.frame(
              pid = patient_ids,
              time_to_first_response = vapply(per, `[[`, numeric(1), "ttr"),
              duration_of_response = vapply(per, `[[`, numeric(1), "dor"),
              duration_censored = vapply(per, `[[`, numeric(1), "event"),
              best_response = vapply(per, `[[`, numeric(1), "best"),
              time_to_best_response = vapply(per, `[[`, numeric(1), "ttb"),
              last_assessment = vapply(per, `[[`, numeric(1), "last"),
              stringsAsFactors = FALSE, row.names = NULL
            )
            names(all_patients)[1] <- patientID

            # Responders: final category CR/PR and a measured response time.
            final_responder <- if (!is.null(final_categories)) {
              resp_ids <- final_categories[[1]][
                final_categories$category %in% c("CR", "PR")]
              all_patients[[patientID]] %in% resp_ids
            } else {
              rep(TRUE, nrow(all_patients))
            }
            metrics <- all_patients[final_responder &
                                      !is.na(all_patients$time_to_first_response), , drop = FALSE]
            n_without_time <- if (!is.null(final_categories))
              sum(final_categories$category %in% c("CR", "PR")) - nrow(metrics) else 0L

            # Kaplan-Meier median duration of response (censoring-aware), with its
            # 95% CI. The crude median ignores responders still in response.
            km_median_dor <- NA_real_; km_lcl <- NA_real_; km_ucl <- NA_real_
            n_dor_events <- if (nrow(metrics) > 0) sum(metrics$duration_censored == 1) else 0L
            if (nrow(metrics) >= 2 && requireNamespace("survival", quietly = TRUE)) {
              km <- tryCatch({
                fit <- survival::survfit(
                  survival::Surv(metrics$duration_of_response, metrics$duration_censored) ~ 1)
                tbl <- summary(fit)$table
                pick_col <- function(pat) {
                  hit <- grep(pat, names(tbl), ignore.case = TRUE, value = TRUE)
                  if (length(hit) == 0L) NA_real_ else suppressWarnings(as.numeric(unname(tbl[[hit[[1]]]])))
                }
                c(pick_col("^median$"), pick_col("LCL|lower"), pick_col("UCL|upper"))
              }, error = function(e) c(NA_real_, NA_real_, NA_real_))
              km_median_dor <- unname(km[1]); km_lcl <- unname(km[2]); km_ucl <- unname(km[3])
            }

            summary_stats <- list(
              median_time_to_response = if (nrow(metrics)) stats::median(metrics$time_to_first_response) else NA_real_,
              median_duration_of_response = if (nrow(metrics)) stats::median(metrics$duration_of_response) else NA_real_,
              km_median_duration_of_response = km_median_dor,
              km_median_lcl = km_lcl,
              km_median_ucl = km_ucl,
              n_duration_events = n_dor_events,
              median_time_to_best_response = if (nrow(metrics)) stats::median(metrics$time_to_best_response, na.rm = TRUE) else NA_real_,
              n_responders = nrow(metrics),
              n_with_duration_data = sum(!is.na(metrics$duration_of_response)),
              n_responders_without_time = max(0L, as.integer(n_without_time)),
              any_followup_after_response = nrow(metrics) > 0 &&
                any(metrics$duration_of_response > 0, na.rm = TRUE)
            )

            list(
              by_patient = metrics,
              all_patients = all_patients,
              summary = summary_stats
            )
          }, error = function(e) {
            # Never fail silently: without this the TTR/DoR rows and the
            # response-duration table simply vanish with no explanation.
            private$.addNotice(
              type = "WARNING",
              title = .("Time-to-event calculation failed"),
              content = sprintf(
                .("Time to response and duration of response could not be computed (%s). The related rows and the Time-to-Response & Duration of Response table are omitted."),
                conditionMessage(e))
            )
            NULL
          })
        },

        # --- Issue #1 enhancements: baseline line + annotation markers ---

        # Vectorized isTRUE (NA -> FALSE)
        .isTrueVec = function(x) !is.na(x) & x,

        # Coerce an arbitrary vector to a logical "ongoing / on-treatment" flag
        .coerceOngoing = function(x) {
          if (is.logical(x)) return(ifelse(is.na(x), FALSE, x))
          if (is.numeric(x)) return(!is.na(x) & x != 0)
          xs <- tolower(trimws(as.character(x)))
          !is.na(xs) & xs %in% c("yes", "y", "true", "on", "ongoing", "1")
        },

        # Attach optional per-patient annotation columns to the waterfall data.
        # Matches by patient-ID VALUE, so it is robust to escaped column names.
        .attachAnnotations = function(wdf, source_df, pidCol, confVar, ongVar) {
          if (is.null(source_df) || is.null(pidCol) || !(pidCol %in% names(wdf)))
            return(wdf)
          src_pid_name <- self$options$patientID
          if (is.null(src_pid_name) || !(src_pid_name %in% names(source_df)))
            return(wdf)
          # First non-missing value per patient (in time order), not the first row.
          timeVar <- self$options$timeVar
          patient_value <- function(var, which) {
            f <- private$.resolvePatientField(source_df, src_pid_name, var, timeVar, which = which)
            attr(f$value, "conflicts") <- f$conflicts
            f$value[match(wdf[[pidCol]], f$ids)]
          }
          if (!is.null(confVar) && confVar %in% names(source_df)) {
            f <- private$.resolvePatientField(source_df, src_pid_name, confVar, timeVar)
            wdf$confirm_status <- as.character(
              f$value[match(wdf[[pidCol]], f$ids)])
            if (length(f$conflicts) > 0) {
              private$.addNotice("WARNING", .("Conflicting confirmation values"), sprintf(
                .("%d patient(s) have more than one confirmation value across their rows: %s. The first recorded value is used for the marker."),
                length(f$conflicts), paste(utils::head(f$conflicts, 10), collapse = ", ")))
            }
          }
          # On-treatment / ongoing status is a status AT the last assessment, so the
          # latest recorded value is used (a per-visit "Yes ... No" means stopped).
          if (!is.null(ongVar) && ongVar %in% names(source_df))
            wdf$ongoing_flag <- private$.coerceOngoing(patient_value(ongVar, "last"))
          wdf
        },

        # Override computed RECIST category with a user-supplied category variable.
        # Matches by patient-ID VALUE; only rows with a supplied value are changed.
        # Expected values: CR / PR / SD / PD (case-insensitive).
        .applyCategoryOverride = function(wdf, source_df, pidCol, categoryVar, timeVar = NULL) {
          if (is.null(categoryVar) || is.null(source_df) ||
              !(categoryVar %in% names(source_df)) || !(pidCol %in% names(wdf)) ||
              !("recist_category" %in% names(wdf)))
            return(wdf)
          src_pid_name <- self$options$patientID
          if (is.null(src_pid_name) || !(src_pid_name %in% names(source_df)))
            return(wdf)

          # recist_category is a factor with levels CR/PR/SD/PD/Unknown. Assigning
          # a label outside that set silently produced NA (with an "invalid factor
          # level" warning), and if EVERY row was overridden the whole column went
          # NA, after which downstream `if (orr > ...)` tests aborted the run with
          # "missing value where TRUE/FALSE needed". Accept only known labels and
          # say which ones were rejected.
          valid <- c("CR", "PR", "SD", "PD", "Unknown")
          recognised <- toupper(valid)
          ids_all <- source_df[[src_pid_name]]
          cat_raw_norm <- private$.normaliseCategory(source_df[[categoryVar]])
          bad_entries <- !is.na(ids_all) & !is.na(cat_raw_norm) & cat_raw_norm != "" &
            !(cat_raw_norm %in% recognised)
          rejected <- unique(cat_raw_norm[bad_entries])
          norm_recognised <- function(x) {
            v <- private$.normaliseCategory(x)
            v[!is.na(v) & v != "" & !(v %in% recognised)] <- NA_character_
            v
          }

          # Patient-level value: the first non-missing recognized one in time order.
          # match() on the patient ID read only the patient's FIRST row, so an override
          # recorded on a follow-up row (e.g. a new lesion at week 12) was ignored.
          cat_all <- norm_recognised(source_df[[categoryVar]])
          source_clean <- source_df
          source_clean[[categoryVar]] <- cat_all
          field <- private$.resolvePatientField(source_clean, src_pid_name, categoryVar, timeVar,
                                                normalize = norm_recognised)
          idx <- match(wdf[[pidCol]], field$ids)
          user_cat <- norm_recognised(as.character(field$value)[idx])

          # Values that differ within a patient are per-visit (timepoint)
          # responses, as in long trial data. Taking the earliest one made a
          # patient with SD, PR, PR an SD. Derive the best response from them
          # instead: in time order up to and including the first PD, the best of
          # CR > PR > SD > PD; NE / Unknown visits do not count.
          # When a time variable is present, only post-baseline (t > 0) rows
          # participate in per-visit derivation so a baseline (t = 0) SD or NE
          # cannot override a post-baseline PD or trigger a false multi-category
          # warning. Static patient-level labels can be recorded on any row
          # only when the column is not being read as per-visit responses.
          has_time <- !is.null(timeVar) && timeVar %in% names(source_df)
          tv_num <- if (has_time) jmvcore::toNumeric(source_df[[timeVar]]) else NULL
          # Invalid raw patients are also absent from the duration analysis.
          # Their labels must not switch the entire cohort to per-visit mode.
          keep <- private$.hasPatientID(ids_all) &
            !(ids_all %in% attr(wdf, "bad_raw_ids")) &
            !is.na(cat_all) & cat_all != "" &
            (if (has_time) (!is.na(tv_num) & tv_num > 0) else rep(TRUE, length(ids_all)))
          # Treat a supplied PD as the progression at its visit, even if a
          # duplicate row at that same time carries a conflicting category.
          o <- if (has_time) order(tv_num, !(cat_all %in% "PD"), na.last = TRUE)
               else seq_along(ids_all)
          o <- o[keep[o]]
          u <- unique(ids_all[o])
          seqs <- split(cat_all[o], factor(match(ids_all[o], u), levels = seq_along(u)))
          seq_times <- if (has_time) {
            split(tv_num[o], factor(match(ids_all[o], u), levels = seq_along(u)))
          } else NULL
          multi <- vapply(seqs, function(s) length(unique(s[s %in% c("CR", "PR", "SD", "PD")])) > 1L, logical(1))
          # The same column-wide rule governs progression and duration. In
          # per-visit mode a patient without an eligible label must keep the
          # computed category, never a label from a baseline or untimed row.
          if (has_time && any(multi)) user_cat[] <- NA_character_
          num_first_pd <- attr(wdf, "num_first_pd")
          ranks <- c("CR", "PR", "SD", "PD")
          derive <- function(s) {
            s_eval <- s[s %in% ranks]
            if (length(s_eval) == 0L) {
              return(if ("UNKNOWN" %in% s) "UNKNOWN" else NA_character_)
            }
            pd <- match("PD", s_eval)
            if (!is.na(pd)) s_eval <- s_eval[seq_len(pd)]
            ranks[ranks %in% s_eval][1]
          }
          if (length(u) > 0L) {
            derived_all <- vapply(seq_along(u), function(k) {
              s <- seqs[[k]]
              # Align with .processData()'s first-progression cutoff when
              # per-visit categories are active so a post-PD PR cannot color a
              # progression bar as PR.
              if (has_time && any(multi) && !is.null(num_first_pd)) {
                pd_cut <- num_first_pd$time[match(u[k], num_first_pd$id)]
                if (is.finite(pd_cut)) s <- s[seq_times[[k]] <= pd_cut]
              }
              derive(s)
            }, character(1))
            # Apply post-baseline derived category whenever has_time is TRUE
            # (preventing t <= 0 baseline labels from winning over t > 0 visits)
            # or when multiple distinct categories appear within a patient.
            apply_mask <- if (has_time) rep(TRUE, length(u)) else multi
            if (any(apply_mask)) {
              j <- match(wdf[[pidCol]], u[apply_mask])
              use <- !is.na(j)
              user_cat[use] <- derived_all[apply_mask][j[use]]
            }
          }
          if (any(multi)) {
            private$.addNotice(
              type = "WARNING",
              title = .("Several response categories per patient"),
              content = sprintf(
                if (has_time)
                  .("%d patient(s) have more than one supplied response category across their rows: %s. They were read as per-visit responses: each patient's category is the best one in time order up to and including the first PD (CR, then PR, then SD, then PD); NE or Unknown visits do not count, and responses are not confirmed. If the values are not per-visit responses, enter one category per patient.")
                else
                  .("%d patient(s) have more than one supplied response category across their rows: %s. They were read as per-visit responses in row order (no time variable is selected): each patient's category is the best one up to and including the first PD (CR, then PR, then SD, then PD); NE or Unknown visits do not count, and responses are not confirmed. Select the time variable, or enter one category per patient."),
                sum(multi), paste(utils::head(.patientIDLabels(u[multi]), 10), collapse = ", "))
            )
          }

          ok <- !is.na(user_cat) & user_cat != "" & user_cat %in% recognised
          if (length(rejected) > 0) {
            private$.addNotice(
              type = "WARNING",
              title = .("Response category override ignored"),
              content = sprintf(
                .("The response category override contained %d unrecognized label(s): %s. Only CR, PR, SD, PD (or their full names, such as Partial response) and NE or Unknown are accepted. Those patients keep their computed category; no patient was dropped."),
                length(rejected), paste(rejected, collapse = ", "))
            )
          }

          if (any(ok)) {
            # Match back to the canonical capitalisation of the factor levels.
            wdf$recist_category[ok] <- valid[match(user_cat[ok], recognised)]
          }
          # A supplied NE makes the patient not evaluable; name them, so the
          # "reasons in the notices" of the copy-ready text holds.
          ne <- ok & user_cat == "UNKNOWN"
          if (any(ne)) {
            private$.addNotice(
              type = "INFO",
              title = .("Not evaluable by supplied category"),
              content = sprintf(
                .("%d patient(s) have a supplied category of NE or Unknown and are reported as not evaluable: %s."),
                sum(ne), paste(utils::head(.patientIDLabels(wdf[[pidCol]][ne]), 10), collapse = ", ")))
          }
          # Which patients' categories were supplied; counted (evaluable ones
          # only) after the invalid-raw reset in .accountForUnevaluablePatients.
          attr(wdf, "overridden_ids") <- wdf[[pidCol]][ok]
          attr(wdf, "ne_override_ids") <- wdf[[pidCol]][ne]
          wdf
        },

        # Annotation tracks drawn beneath the waterfall bars.
        #
        # Design credit: the idea of pairing the waterfall with aligned covariate
        # tiles underneath, combined via patchwork with a collected x axis, is taken
        # from the Jamovi-TrialPlots module by highwindmx (LGPL):
        #   https://github.com/highwindmx/Jamovi-TrialPlots
        # This is an independent implementation against our own data pipeline; only
        # the figure design is borrowed. LGPL is compatible with this package's GPL-2.
        #
        # `df` must already be in final bar order: the tiles use the same
        # factor(seq_len(nrow(df))) x positions, which is what keeps the two panels
        # aligned no matter how the user sorted the bars.
        .annotationTrack = function(df, plotData) {
            vars <- plotData$options$annotationVars
            if (is.null(vars) || length(vars) == 0) return(NULL)
            if (!requireNamespace("patchwork", quietly = TRUE)) return(NULL)

            pid <- plotData$options$patientID
            if (is.null(pid) || !pid %in% names(df)) return(NULL)

            src <- self$data
            vars <- vars[vars %in% names(src)]
            if (length(vars) == 0) return(NULL)

            # One value per patient: the first non-missing one in time order (a
            # value on a follow-up row was lost when only the first row was read).
            long <- do.call(rbind, lapply(vars, function(v) {
                f <- private$.resolvePatientField(src, plotData$options$sourcePatientID %||% pid, v,
                                                 plotData$options$sourceTimeVar %||% plotData$options$timeVar)
                data.frame(
                    bar   = seq_len(nrow(df)),
                    track = v,
                    value = as.character(f$value)[match(df[[pid]], f$ids)],
                    stringsAsFactors = FALSE
                )
            }))
            if (nrow(long) == 0 || all(is.na(long$value))) return(NULL)

            # Keep the user's variable order, top to bottom.
            long$track <- factor(long$track, levels = rev(vars))
            long$bar <- factor(long$bar, levels = seq_len(nrow(df)))

            ggplot2::ggplot(long, ggplot2::aes(x = .data$bar, y = .data$track,
                                               fill = .data$value)) +
                ggplot2::geom_tile(width = 0.9, height = 0.9, colour = "white",
                                   linewidth = 0.2) +
                ggplot2::scale_x_discrete(drop = FALSE) +
                ggplot2::labs(x = NULL, y = NULL, fill = NULL) +
                ggplot2::theme_minimal() +
                ggplot2::theme(
                    axis.text.x     = ggplot2::element_blank(),
                    axis.ticks.x    = ggplot2::element_blank(),
                    panel.grid      = ggplot2::element_blank(),
                    legend.position = "bottom"
                )
        },

        # Add a Y = 0 baseline reference line
        .addBaseline = function(plot, show_baseline) {
          if (isTRUE(show_baseline)) {
            plot + ggplot2::geom_hline(yintercept = 0, color = "black", linewidth = 0.5)
          } else {
            plot
          }
        },

        # Draw per-bar annotation markers: confirmation shapes + ongoing arrows.
        # x-positions match the bar index used in the base plot (seq_len(nrow(df))).
        .addAnnotationMarkers = function(plot, df, plotData) {
          n <- nrow(df)
          # Confirmation: a point at each bar tip, shape mapped by level
          if (!is.null(plotData$options$confirmationVar) && "confirm_status" %in% names(df)) {
            keep <- !is.na(df$confirm_status) & !is.na(df$response)
            if (any(keep)) {
              marker_df <- data.frame(
                xpos = which(keep),
                ypos = df$response[keep],
                confirm_status = df$confirm_status[keep],
                stringsAsFactors = FALSE
              )
              nlev <- length(unique(marker_df$confirm_status))
              # Guard against confirmation variables with many levels: a manual
              # scale must supply at least one shape per level or ggplot errors
              # ("Insufficient values in manual scale"). Recycle a pool of distinct
              # shapes to exactly nlev values; warn when levels exceed the pool.
              shape_pool <- c(16, 1, 17, 2, 15, 0)   # six distinct shapes (see .generateVisualizations)
              shape_values <- rep(shape_pool, length.out = max(1, nlev))
              plot <- plot +
                ggplot2::geom_point(
                  data = marker_df,
                  mapping = ggplot2::aes(
                    x = factor(xpos, levels = seq_len(n)),
                    y = ypos,
                    shape = confirm_status
                  ),
                  size = 2.5, colour = "black", inherit.aes = FALSE
                ) +
                ggplot2::scale_shape_manual(
                  name = .("Confirmation"),
                  values = shape_values
                )
            }
          }
          # Ongoing: an arrow drawn outward from each ongoing bar tip
          if (!is.null(plotData$options$ongoingVar) && "ongoing_flag" %in% names(df)) {
            on_idx <- which(private$.isTrueVec(df$ongoing_flag) & !is.na(df$response))
            if (length(on_idx) > 0) {
              on_df <- data.frame(
                xpos = on_idx,
                ystart = df$response[on_idx],
                stringsAsFactors = FALSE
              )
              on_df$yend <- on_df$ystart + ifelse(on_df$ystart >= 0, 1, -1) *
                max(diff(range(df$response, na.rm = TRUE)) * 0.05, 8)
              plot <- plot +
                ggplot2::geom_segment(
                  data = on_df,
                  mapping = ggplot2::aes(
                    x = factor(xpos, levels = seq_len(n)),
                    xend = factor(xpos, levels = seq_len(n)),
                    y = ystart, yend = yend
                  ),
                  arrow = ggplot2::arrow(length = ggplot2::unit(0.15, "cm"), type = "closed"),
                  colour = "black", linewidth = 0.5, inherit.aes = FALSE
                )
            }
          }
          plot
        },

            # Enforce the two physical limits on tumour measurements, at the single
            # point where every processing path converges.
            #
            # 1. A tumour cannot shrink by more than 100%: -100% IS complete
            #    disappearance. The Response Value option text has always promised
            #    "values will be automatically capped at -100% for analysis" and the
            #    code never did it, so a data-entry slip of -150% flowed into the
            #    plot and the median unchanged.
            # 2. A raw measurement cannot be negative. A negative baseline flips the
            #    sign of ((current - baseline) / baseline), so a GROWING tumour is
            #    reported as a response. That is silent and inverted, so those
            #    patients are made unevaluable rather than guessed at.
            .enforceMeasurementLimits = function(waterfall_data, source_df, patientID,
                                                 responseVar, inputType) {
                working_id <- private$.processedName(patientID)
                if (is.null(waterfall_data) || !is.data.frame(waterfall_data) ||
                    nrow(waterfall_data) == 0 || !"response" %in% names(waterfall_data)) {
                    return(waterfall_data)
                }

                # --- negative raw measurements ------------------------------------
                if (identical(inputType, "raw") && !is.null(source_df) &&
                    !is.null(responseVar) && responseVar %in% names(source_df) &&
                    !is.null(patientID) && patientID %in% names(source_df) &&
                    working_id %in% names(waterfall_data)) {

                    vals <- jmvcore::toNumeric(source_df[[responseVar]])
                    bad <- !is.na(vals) & vals < 0
                    if (any(bad)) {
                        bad_ids <- unique(source_df[[patientID]][bad])
                        attr(waterfall_data, "bad_raw_ids") <- bad_ids
                        idx <- which(waterfall_data[[working_id]] %in% bad_ids)
                        if (length(idx) > 0) {
                            waterfall_data$response[idx] <- NA_real_
                            waterfall_data$recist_category <-
                                private$.categorizeRECIST(waterfall_data$response, waterfall_data$min_abs_pct)
                        }
                        private$.addNotice(
                            # the run proceeds without them: a warning, not an error
                            "STRONG_WARNING", .("Negative tumor measurements"),
                            sprintf(
                                .("%d patient(s) have a negative raw measurement, which is not a possible tumor size: %s. A negative baseline inverts the sign of the percent change, so a growing tumor would be reported as a response. These patients are reported as \"Unknown\" rather than guessed at. Check the measurement column for data-entry errors."),
                                length(bad_ids),
                                paste(.patientIDLabels(utils::head(bad_ids, 10)), collapse = ", "))
                        )
                    }
                }

                # --- shrinkage beyond -100% ---------------------------------------
                # Read the SOURCE values, not the processed ones: .validateData
                # already caps at -100, so by this point there is nothing left to
                # detect. It records the capping in the validation panel, but that
                # panel is cleared and hidden whenever validation otherwise passes
                # (see "Clear todo messages for successful validation"), so the user
                # was never actually told. Reporting it here puts it in the
                # always-visible notices panel, which is what the option text
                # promising the cap implies.
                # self$data is the untouched dataset; source_df has already been
                # through .validateData, which caps at -100 before we ever see it.
                raw_df <- self$data
                raw_has_pid <- if (!is.null(raw_df) && !is.null(patientID) &&
                                   patientID %in% names(raw_df))
                    private$.hasPatientID(raw_df[[patientID]]) else logical(0)
                src_vals <- if (!is.null(raw_df) && !is.null(responseVar) &&
                                identical(inputType, "percentage") &&
                                responseVar %in% names(raw_df))
                    jmvcore::toNumeric(raw_df[[responseVar]]) else numeric(0)
                src_bad <- !is.na(src_vals) & src_vals < -100 &
                    (if (length(raw_has_pid) == length(src_vals)) raw_has_pid else TRUE)

                too_small <- !is.na(waterfall_data$response) & waterfall_data$response < -100
                if (any(too_small) || any(src_bad)) {
                    ids <- if (any(src_bad) && !is.null(patientID) &&
                               patientID %in% names(raw_df))
                        unique(raw_df[[patientID]][src_bad]) else
                        waterfall_data[[working_id]][too_small]
                    ids <- ids[!is.na(ids)]
                    worst <- min(c(src_vals[src_bad], waterfall_data$response[too_small]),
                                 na.rm = TRUE)
                    waterfall_data$response[too_small] <- -100
                    private$.nCapped <- length(ids)
                    private$.cappedIds <- ids
                    waterfall_data$recist_category <-
                        private$.categorizeRECIST(waterfall_data$response, waterfall_data$min_abs_pct)
                    private$.addNotice(
                        "WARNING", .("Impossible shrinkage capped"),
                        sprintf(
                            .("%d patient(s) had a change below -100%%, which is not physically possible: -100%% already means the tumor has disappeared completely. The most extreme was %.1f%%. These values were capped at -100%% in the analysis and the plot; such a patient counts as a complete response only when a capped value is their best response: %s. Check the response column for data-entry errors."),
                            length(ids), worst,
                            paste(.patientIDLabels(utils::head(ids, 10)), collapse = ", "))
                    )
                }

                waterfall_data
            },

        # Reconcile the patients that entered the analysis against those that made
        # it into the waterfall, and mark response-unevaluable patients as such.
        #
        # Two situations previously passed silently:
        #  1. A patient whose baseline is missing or zero yields response = NA and
        #     is filtered out. The cohort simply got smaller with no explanation.
        #  2. With a time variable, a patient having only a baseline scan produced
        #     ((baseline - baseline) / baseline) * 100 = 0, i.e. a 0% change, and
        #     was categorised SD. A patient with no post-baseline assessment is not
        #     response-evaluable and certainly not stable disease; counting them as
        #     SD inflates the disease control rate.
        .accountForUnevaluablePatients = function(waterfall_data, source_df,
                                                  patientID, timeVar,
                                                  responseVar = NULL,
                                                  inputType = "percentage",
                                                  analysis_data = NULL,
                                                  categoryVar = NULL) {
          working_id <- private$.processedName(patientID)
          if (is.null(waterfall_data) || !is.data.frame(waterfall_data) ||
              is.null(patientID) || is.null(source_df) ||
              !patientID %in% names(source_df)) {
            return(waterfall_data)
          }

          all_ids <- unique(source_df[[patientID]])
          all_ids <- all_ids[!is.na(all_ids)]
          # An empty frame still needs explaining, so handle it before requiring
          # the patient column to be present.
          kept_ids <- if (nrow(waterfall_data) > 0 &&
                          working_id %in% names(waterfall_data))
            unique(waterfall_data[[working_id]]) else character(0)
          dropped <- setdiff(all_ids, kept_ids)

          # Nothing can be computed: a fatal stop, not an ERROR banner over a run
          # that went on to show zero-count tables and an empty person-time table.
          no_evaluable_notice <- function() {
            private$.rejectRun(sprintf(
                .("None of the %d patients supplied could be evaluated for response. Every response value was missing, non-numeric, lacked a usable baseline, or had no post-baseline assessment, so no rates or categories can be produced. Check that the response variable holds numeric values and, for raw measurements, that each patient has a time = 0 baseline and at least one later measurement."),
                length(all_ids)))
          }

          if (length(kept_ids) == 0) {
            no_evaluable_notice()
            return(waterfall_data)
          }

          # Patients with no post-baseline ASSESSMENT: a later row counts only when
          # its measurement is present. Counting rows by time alone let a scheduled
          # visit with a missing measurement pass, and the patient became SD at 0%.
          no_post_idx <- integer(0)
          if (!is.null(timeVar) && timeVar %in% names(source_df)) {
            tv <- jmvcore::toNumeric(source_df[[timeVar]])
            measured <- if (!is.null(responseVar) && responseVar %in% names(source_df))
              !is.na(jmvcore::toNumeric(source_df[[responseVar]])) else rep(TRUE, length(tv))
            # Grouped by exact value: aggregate() keys on as.character(), which
            # merges numeric IDs that differ past the 15th digit (R76).
            pid_all <- source_df[[patientID]]
            u_pid <- unique(pid_all)
            g_pid <- match(pid_all, u_pid)
            n_post <- tabulate(g_pid[!is.na(tv) & tv > 0 & measured], nbins = length(u_pid))
            n_untimed <- tabulate(g_pid[is.na(tv) & measured], nbins = length(u_pid))
            no_post <- u_pid[n_post == 0]
            untimed_only <- u_pid[n_post == 0 & n_untimed > 0]
            no_post_idx <- which(waterfall_data[[working_id]] %in% no_post)
            if (length(no_post_idx) > 0) {
              waterfall_data$response[no_post_idx] <- NA_real_
              waterfall_data$recist_category <- private$.categorizeRECIST(
                waterfall_data$response, waterfall_data$min_abs_pct)
            }
          }

          # Apply user-supplied RECIST category override before emitting
          # unevaluable notices, so patients with a baseline scan only who are
          # explicitly coded as PD (e.g. clinical progression, new lesions, or
          # death before first follow-up scan) are counted as evaluable PD
          # rather than announced as "Unknown" and then overridden.
          bad_raw_ids <- attr(waterfall_data, "bad_raw_ids")
          if (!is.null(categoryVar) && !is.null(analysis_data)) {
            waterfall_data <- private$.applyCategoryOverride(
              waterfall_data, analysis_data, working_id, categoryVar, timeVar)
            if (length(bad_raw_ids) > 0) {
              bad_idx <- which(waterfall_data[[working_id]] %in% bad_raw_ids)
              if (length(bad_idx) > 0) {
                waterfall_data$recist_category[bad_idx] <- "Unknown"
              }
            }
            # The methods text must say which reported categories were supplied:
            # only overrides that END in an evaluable category count. An override
            # to "Unknown", or one reset for an invalid raw value, is not a
            # supplied category of anyone in the rates.
            ov <- attr(waterfall_data, "overridden_ids")
            private$.nOverridden <- sum(waterfall_data[[working_id]] %in% ov &
              as.character(waterfall_data$recist_category) %in% c("CR", "PR", "SD", "PD"))
          }

          if (length(no_post_idx) > 0) {
            ne_override_ids <- attr(waterfall_data, "ne_override_ids")
            uneval_idx <- no_post_idx[
              as.character(waterfall_data$recist_category[no_post_idx]) == "Unknown" &
              !(waterfall_data[[working_id]][no_post_idx] %in% c(bad_raw_ids, ne_override_ids))
            ]
            # Measured follow-ups with a blank time are a different reason from
            # missing measurements, and the notice used to blame the latter.
            untimed_idx <- uneval_idx[waterfall_data[[working_id]][uneval_idx] %in% untimed_only]
            uneval_idx <- setdiff(uneval_idx, untimed_idx)
            if (length(untimed_idx) > 0) {
              private$.addNotice(
                type = "WARNING",
                title = .("Not response-evaluable"),
                content = sprintf(
                  .("%d patient(s) have no timed, measured post-baseline assessment, and some of their measured rows have no time, so they are not response-evaluable: %s. They are reported as \"Unknown\". Fill in the visit times to include them."),
                  length(untimed_idx),
                  paste(utils::head(.patientIDLabels(waterfall_data[[working_id]][untimed_idx]), 10),
                        collapse = ", "))
              )
            }
            if (length(uneval_idx) > 0) {
              private$.addNotice(
                type = "WARNING",
                title = .("Not response-evaluable"),
                content = sprintf(
                  .("%d patient(s) have a baseline but no post-baseline measurement (no later row, or the later measurements are missing) and are therefore not response-evaluable: %s. They are reported as \"Unknown\" rather than as stable disease, so they do not inflate the disease control rate."),
                  length(uneval_idx),
                  paste(utils::head(.patientIDLabels(waterfall_data[[working_id]][uneval_idx]), 10),
                        collapse = ", "))
              )
            }
          }

          n_evaluable <- sum(waterfall_data$recist_category %in% c("CR", "PR", "SD", "PD"),
                             na.rm = TRUE)

          # Reported after the demotions so the stated denominator is the one the
          # rates use (patients shown as Unknown are not in it).
          if (length(dropped) > 0) {
            # The reason depends on the input type: raw measurements need a usable
            # time = 0 baseline, while a percentage patient is dropped only when
            # every response value is missing.
            template <- if (identical(inputType, "raw"))
              .("%d of %d patients were excluded from the response analysis because a usable baseline could not be established (baseline missing, zero, or non-numeric). Excluded: %s. Primary rates use the %d evaluable patients. The all-patient ORR and DCR rows count excluded and non-evaluable patients as having neither response nor disease control.")
            else
              .("%d of %d patients were excluded from the response analysis because they have no non-missing response value. Excluded: %s. Primary rates use the %d evaluable patients. The all-patient ORR and DCR rows count excluded and non-evaluable patients as having neither response nor disease control.")
            private$.addNotice(
              type = "WARNING",
              title = .("Patients excluded"),
              content = sprintf(template,
                length(dropped), length(all_ids),
                paste(utils::head(.patientIDLabels(dropped), 10), collapse = ", "),
                n_evaluable)
            )
          }

          # Checked after the demotions: a cohort can have rows for every patient
          # and still leave nobody evaluable.
          if (n_evaluable == 0) {
            no_evaluable_notice()
          }

          # (Small-cohort messaging lives in .processAndAnalyzeData, which runs
          # after the demotions above and counts evaluable patients.)

          waterfall_data
        },

        # Scale diagnostics for percentage input. Each mistake below runs silently and
        # produces confident but wrong categories:
        #   - proportions (Excel percent format): -0.35 for -35%, so every patient is SD
        #   - values multiplied by 100: -3500 for -35%, capped to -100% = CR
        #   - raw measurements left under the default "Percentage Changes" input
        .checkPercentageScale = function(df, patientID, responseVar, timeVar = NULL) {
          v <- jmvcore::toNumeric(df[[responseVar]])
          x <- v[!is.na(v)]
          if (length(x) < 3) return(invisible(NULL))
          nz <- x[x != 0]

          small <- abs(nz) <= 1
          # A partial mix counts only strictly fractional values: rounded percent
          # data legitimately contain integer changes of -1 and +1.
          fractional <- abs(nz) < 1
          if (length(nz) >= 3 && all(small)) {
            private$.addNotice("STRONG_WARNING", .("Percent change looks like proportions"),
              .("Every response value lies between -1 and 1. Percent change must be entered as -35 for a 35% decrease; these look like proportions (for example from a spreadsheet percent format), which makes every patient stable disease. Multiply the values by 100."))
          } else if (sum(fractional) >= 3 && mean(fractional) >= 0.25) {
            private$.addNotice("WARNING", .("Some values look like proportions"),
              sprintf(.("%d of %d non-zero response values lie strictly between -1 and 1, while the others look like percentages. If some rows were entered as proportions (-0.35 for -35%%), multiply those rows by 100."),
                      sum(fractional), length(nz)))
          }

          # Needs a value below -100 (impossible shrinkage) as well as a large typical
          # magnitude; progression-heavy data alone (+110 .. +240) are not "x100".
          if (length(nz) >= 3 &&
              ((any(x < -100) && stats::median(abs(nz)) > 100) || mean(x < -100 | x > 500) >= 0.25)) {
            private$.addNotice("STRONG_WARNING", .("Percent change looks multiplied by 100"),
              sprintf(.("The typical absolute response value is %.0f, and a tumor cannot shrink by more than 100%%. The values look multiplied by 100 (for example -3500 for -35%%); values below -100 are capped to -100%% and counted as complete responses. Check the scale of the response column."),
                      stats::median(abs(nz))))
          }

          # Baseline rows coded at the first visit (study day 1, visit 1) instead of
          # time 0 are read as assessments, so their 0% takes part in the best response.
          if (!is.null(timeVar) && timeVar %in% names(df)) {
            tvv <- jmvcore::toNumeric(df[[timeVar]])
            okr <- !is.na(tvv) & !is.na(v) & !is.na(df[[patientID]])
            if (any(okr)) {
              ord <- order(tvv[okr])
              pid_o <- df[[patientID]][okr][ord]
              first_row <- !duplicated(pid_o)
              t_first <- tvv[okr][ord][first_row]
              v_first <- v[okr][ord][first_row]
              if (length(t_first) >= 2 && all(v_first == 0) && all(t_first != 0)) {
                private$.addNotice("STRONG_WARNING", .("Baseline not at time 0"),
                  sprintf(.("Every patient's earliest row is 0%% at time %s rather than time 0. If these rows are baselines, recode the baseline time as 0: rows after time 0 are treated as assessments, so a 0%% baseline row takes part in the best response and hides progression."),
                          paste(unique(t_first), collapse = ", ")))
              }
            }
          }

          raw_like <- FALSE
          zero_baseline <- FALSE
          if (!is.null(timeVar) && timeVar %in% names(df)) {
            tv <- jmvcore::toNumeric(df[[timeVar]])
            at0 <- !is.na(tv) & tv == 0 & !is.na(v)
            # A percent change at the time = 0 baseline is 0 by definition.
            raw_like <- sum(at0) >= 2 && mean(v[at0] != 0) >= 0.5
            # Explicit 0% baseline rows show the column IS percent change, so
            # values that are all >= 0 are genuine growth, not a scale mix-up.
            zero_baseline <- any(at0 & v == 0)
          }
          if (raw_like) {
            # Fatal: every category and rate computed from raw sizes read as
            # percentages is wrong (an example saved this way showed ORR 0%).
            private$.rejectRun(.("The data input type is Percentage changes, but the time = 0 values are not 0%: these look like raw tumor measurements. Set Input type to Raw measurements so percent changes are computed from the baseline."))
          } else {
            if (!is.null(timeVar) && timeVar %in% names(df)) {
              tv <- jmvcore::toNumeric(df[[timeVar]])
              at0_nonzero <- !is.na(tv) & tv == 0 & !is.na(v) & v != 0
              if (any(at0_nonzero)) {
                nz_ids <- unique(.patientIDLabels(df[[patientID]][at0_nonzero]))
                private$.addNotice("WARNING", .("Non-zero values at time = 0"),
                  sprintf(.("%d patient(s) have a non-zero percent change at time = 0 (%s). In percentage mode, time = 0 is the baseline (0%% by definition); non-zero values at time = 0 are excluded from post-baseline best response. Negative values can lower the progression nadir and trigger premature progression; positive values are capped at the 100%% baseline nadir."),
                          length(nz_ids), paste(utils::head(nz_ids, 10), collapse = ", ")))
              }
            }
            if (!zero_baseline && all(x >= 0) && any(x > 0)) {
              # Also with a time variable: long data with no time = 0 row escaped the
              # raw_like test above, and "percent of baseline" values (100 = no
              # change) made every patient PD with nothing said.
              # (>= 0: raw sizes include 0 mm for a complete response)
              private$.addNotice("STRONG_WARNING", .("No value below zero"),
                .("Every response value is 0 or above. Read as percent changes, no tumor shrank, so no patient can be a complete or partial response. If 100 means no change (tumor size as a percent of baseline), subtract 100 from every value. If these are raw tumor sizes, set Input type to Raw measurements with a time variable whose baseline is 0. If they are genuine percent changes, the categories stand."))
            }
          }
          invisible(NULL)
        },

        # The best-response rule as applied in this run, as complete sentences.
        # Shared by the always-on notice and the glossary so they cannot drift
        # from what was computed (R69/R75: they described the smallest change
        # over ALL assessments while a time variable cuts at the first
        # progression, and ignored supplied categories; R68: they said the
        # missing 5 mm rule makes progression under-detected - it over-calls it).
        # TRUE when the RECIST 5 mm absolute rule ran (raw input, unit stated).
        .absRuleApplied = function() {
          identical(self$options$inputType, "raw") &&
            (self$options$measurementUnit %||% "unspecified") %in% c("mm", "cm")
        },

        .bestResponseRule = function() {
          has_time <- !is.null(self$options$timeVar) && nzchar(self$options$timeVar)
          abs_rule <- private$.absRuleApplied()
          c(
            if (has_time)
              .("Best response is the smallest post-baseline change up to and including the first progression (at least 20% over the nadir, or regrowth after a complete response); later assessments are not used.")
            else if (private$.multiNoTime)
              .("Without a time variable, best response is the smallest value over all of a patient's rows, so a 0% baseline row takes part in it.")
            else
              .("Best response is the smallest post-baseline change."),
            if (abs_rule)
              .("Progression also requires the RECIST v1.1 absolute increase of at least 5 mm from a positive nadir. After a zero measurement, this analysis counts any regrowth as progression.")
            else
              .("The RECIST v1.1 requirement of an absolute increase of at least 5 mm is not applied, so with small tumor sums or after deep responses progression is called more often than RECIST v1.1 would; unseen new or non-target lesions push the other way."),
            if (private$.nOverridden > 0)
              sprintf(.("Categories for %d patient(s) were taken from the response-category variable, not derived from the thresholds."),
                      private$.nOverridden))
        },

        # A supplied category as the analysis reads it: upper case, and the RECIST
        # "not evaluable" spellings mapped to Unknown (a supplied NE used to be
        # rejected, so the patient kept a threshold category and could count as a
        # responder; release review WF-2).
        .normaliseCategory = function(x) {
          u <- toupper(trimws(as.character(x)))
          u[!is.na(u) & u %in% c("NE", "N/E", "NOT EVALUABLE", "NOT EVALUATED", "UNK", "UNKNOWN")] <- "UNKNOWN"
          # The full names, as Swimmer Plot reads them.
          u[!is.na(u) & u %in% c("COMPLETE RESPONSE", "COMPLETE REMISSION")] <- "CR"
          u[!is.na(u) & u %in% c("PARTIAL RESPONSE", "PARTIAL REMISSION")] <- "PR"
          u[!is.na(u) & u %in% c("STABLE DISEASE")] <- "SD"
          u[!is.na(u) & u %in% c("PROGRESSIVE DISEASE")] <- "PD"
          u
        },

        # Every fatal stop goes through here, so the guided panel shows STOPPED
        # with the reason instead of "[READY] Ready to run!" beside the error
        # (R83). "{}" + msg= keeps data-dependent text out of the format
        # template. Never call this inside a catch-all tryCatch.
        .rejectRun = function(msg, code = NULL) {
          if (isTRUE(self$options$enableGuidedMode))
            private$.generateGuidedAnalysis(problem = msg)
          jmvcore::reject("{}", code = code, msg = msg)
        },

        # Single source of truth for threshold-based response categories. Every
        # other code path routes here so the three former copies cannot drift.
        #
        # Boundary conventions follow RECIST v1.1 wording, which is inclusive on
        # BOTH sides:
        #   PR "at least a 30% decrease" -> exactly -30 is PR
        #   PD "at least a 20% increase" -> exactly +20 is PD
        # The PD boundary was previously exclusive (> 20), so a change of exactly
        # +20% was reported as SD. That is reachable whenever percentages are
        # pre-rounded, which is common when inputType = "percentage".
        # `min_abs`: the 5 mm absolute rule in percentage points of baseline
        # (see .progressionTimes); NA or NULL leaves the relative rule alone.
        .categorizeRECIST = function(response, min_abs = NULL) {
          tol <- private$RECIST_TOL
          cr <- private$RECIST_CR_THRESHOLD + tol
          pr <- private$RECIST_PR_THRESHOLD + tol
          pd <- private$RECIST_PD_THRESHOLD - tol
          if (is.null(min_abs) || length(min_abs) != length(response))
            min_abs <- rep(NA_real_, length(response))
          abs_ok <- is.na(min_abs) | response >= min_abs - tol
          factor(
            dplyr::case_when(
              is.na(response) ~ "Unknown",
              response <= cr ~ "CR",
              response <= pr ~ "PR",
              response < pd ~ "SD",
              response >= pd & !abs_ok ~ "SD",
              response >= pd ~ "PD",
              TRUE ~ "Unknown"
            ),
            levels = c("CR", "PR", "SD", "PD", "Unknown")
          )
        },

        # Basic data existence check
      .validateBasicData = function(df) {
        msgs <- private$.getValidationMessages()
        if (is.null(df) || nrow(df) == 0) {
          return(list(
            valid = FALSE,
            message = paste0("<br>", msgs$no_data)
          ))
        }
        return(list(valid = TRUE, message = ""))
      },
      
      # Column existence validation
      .validateColumns = function(df, patientID, responseVar, timeVar = NULL) {
        msgs <- private$.getValidationMessages()
        required_columns <- c(patientID, responseVar)
        if (!is.null(timeVar)) {
          required_columns <- c(required_columns, timeVar)
        }

        missing_columns <- required_columns[!required_columns %in% names(df)]
        if (length(missing_columns) > 0) {
          return(list(
            valid = FALSE,
            message = paste0(
              "<br>", msgs$missing_columns, " ", paste(htmltools::htmlEscape(missing_columns), collapse = ", "),
              "<br>", msgs$available_columns, " ", paste(htmltools::htmlEscape(names(df)), collapse = ", ")
            )
          ))
        }
        return(list(valid = TRUE, message = ""))
      },
      
      # Main validation coordinator
      .validateData = function(df, patientID, inputType, responseVar, timeVar = NULL) {


        validation_messages <- character()
        data_valid <- TRUE

        # Basic data validation
        basic_check <- private$.validateBasicData(df)
        if (!basic_check$valid) {
          attr(df, "validation_messages") <- basic_check$message
          attr(df, "data_valid") <- FALSE
          return(df)
        }

        # Column validation
        column_check <- private$.validateColumns(df, patientID, responseVar, timeVar)
        if (!column_check$valid) {
          validation_messages <- c(validation_messages, column_check$message)
          data_valid <- FALSE
        }


        for (variable in unique(c(responseVar, timeVar))) {
          if (!variable %in% names(df)) next
          values <- jmvcore::toNumeric(df[[variable]])
          bad_rows <- which(is.infinite(values))
          if (length(bad_rows)) {
            private$.rejectRun(sprintf(
              .("Infinite response or time values in variable '%s', analysis row(s) %s. Enter finite values or mark unavailable values as missing."),
              variable, paste(utils::head(bad_rows, 10), collapse = ", ")),
              code = "nonfinite_measurements")
          }
        }

        # Check minimum number of patients
        if (patientID %in% names(df)) {
          n_patients <- length(unique(df[[patientID]]))
          if (n_patients < 2) {
            validation_messages <- c(validation_messages, paste0(
              "<br>",
              sprintf(.("Warning: Only %d patient found. Waterfall plots are more meaningful with multiple patients."),
                      n_patients)
            ))
          }
        }

        # Check for missing response values
        if (responseVar %in% names(df)) {
          missing_responses <- sum(is.na(df[[responseVar]]))
          if (missing_responses > 0) {
            validation_messages <- c(validation_messages, paste0(
              "<br>",
              # A supplied response category still counts a patient with no value.
              sprintf(.("Warning: %d missing response values found. Those rows take no part in best response; a patient with no value at all is excluded unless a response category is supplied for them."),
                      missing_responses)
            ))
          }
        }

        # For raw measurements validation
        if (inputType == "raw") {
          if (is.null(timeVar)) {
            validation_messages <- c(validation_messages, paste0(
              "<br>", .("Time variable required for raw measurements:"),
              "<br>", .("When using raw tumor measurements, a time variable is essential to:"),
              "<br>- ", .("Identify baseline measurements (time = 0)"),
              "<br>- ", .("Calculate accurate percentage changes"),
              "<br>- ", .("Track response progression over time"),
              "<br><br>", .("Recommended Data Format:"),
              "<br>PatientID  Time  Measurement",
              "<br>", .("PT1        0     50          (baseline)"),
              "<br>", .("PT1        2     25          (2 months)"),
              "<br>", .("PT1        4     10          (4 months)")
            ))
            data_valid <- FALSE
          } else {
            # Check time variable exists
            if (!timeVar %in% names(df)) {
              validation_messages <- c(validation_messages, paste0(
                "<br>",
                sprintf(.("Time variable '%s' not found in the data. Please ensure the time variable is correctly specified."),
                        htmltools::htmlEscape(timeVar))
              ))
              data_valid <- FALSE
            } else {
              # Convert and validate time values
              df[[timeVar]] <- jmvcore::toNumeric(df[[timeVar]])
              # Use base-R split instead of dplyr::summarise(n_baseline = ...) /
              # has_baseline = ... so a patientID column literally named
              # "n_baseline" or "has_baseline" cannot be overwritten.
              pid_vec <- df[[patientID]]
              tv_vec <- df[[timeVar]]
              pid_levels <- unique(pid_vec)
              is_base_row <- !is.na(tv_vec) & tv_vec == 0
              base_counts <- vapply(pid_levels, function(p) {
                sum(is_base_row[if (is.na(p)) is.na(pid_vec) else (!is.na(pid_vec) & pid_vec == p)])
              }, integer(1))
              dup_baseline <- pid_levels[base_counts > 1L]
              if (length(dup_baseline) > 0) {
                validation_messages <- c(validation_messages, paste0(
                  "<br>",
                  sprintf(.("Error: %d patient(s) have more than one baseline (time = 0) row: %s. Each patient must have exactly one baseline; duplicate baselines multiply that patient's visit rows in the join and produce conflicting percent changes. Keep a single time = 0 measurement per patient."),
                          length(dup_baseline),
                          paste(htmltools::htmlEscape(.patientIDLabels(utils::head(dup_baseline, 10))), collapse = ", "))
                ))
                data_valid <- FALSE
              }
              # Check for baseline measurements
              patients_without_baseline <- pid_levels[base_counts == 0L]
              if (length(patients_without_baseline) > 0) {
                # Escape user-supplied patient IDs before HTML interpolation
                safe_missing_baseline_ids <- paste(
                  htmltools::htmlEscape(.patientIDLabels(patients_without_baseline)),
                  collapse = ", "
                )
                validation_messages <- c(validation_messages, paste0(
                  "<br>", .("Missing Baseline Measurements:"),
                  sprintf("<br>%s %s",
                          .("The following patients lack baseline (time = 0) measurements:"),
                          safe_missing_baseline_ids),
                  "<br><br>", .("Why this matters:"),
                  "<br>- ", .("Baseline measurements are the reference point for calculating changes"),
                  "<br>- ", .("Without baseline values, percentage changes cannot be calculated accurately"),
                  "<br><br>", .("Recommended actions:"),
                  "<br>1. ", .("Add time=0 measurements for each patient, OR"),
                  "<br>2. ", .("Switch to 'Percentage changes' input format if changes are pre-calculated, OR"),
                  "<br>3. ", .("Remove patients without baseline from analysis"),
                  "<br><br>", .("Example data format with baseline:"),
                  "<br>PatientID  Time  Measurement",
                  "<br>", .("PT1        0     50          (baseline required)"),
                  "<br>", .("PT1        2     25          (follow-up)")
                ))
                data_valid <- FALSE
              }
            }
          }
        }

        # For percentage data, handle invalid shrinkage, duplicate time=0, and large growth
        if (inputType == "percentage") {
          df[[responseVar]] <- jmvcore::toNumeric(df[[responseVar]])

          if (!is.null(timeVar) && timeVar %in% names(df)) {
            pid_vec <- df[[patientID]]
            tv_vec <- jmvcore::toNumeric(df[[timeVar]])
            pid_levels <- unique(pid_vec)
            is_base_row <- !is.na(tv_vec) & tv_vec == 0
            base_counts <- vapply(pid_levels, function(p) {
              sum(is_base_row[if (is.na(p)) is.na(pid_vec) else (!is.na(pid_vec) & pid_vec == p)])
            }, integer(1))
            dup_baseline <- pid_levels[base_counts > 1L]
            if (length(dup_baseline) > 0) {
              validation_messages <- c(validation_messages, paste0(
                "<br>",
                sprintf(.("Error: %d patient(s) have more than one baseline (time = 0) row: %s. Each patient must have exactly one baseline row. Keep a single time = 0 value per patient."),
                        length(dup_baseline),
                        paste(htmltools::htmlEscape(.patientIDLabels(utils::head(dup_baseline, 10))), collapse = ", "))
              ))
              data_valid <- FALSE
            }
          }

          # Check for invalid shrinkage (< RECIST CR threshold)
          invalid_shrinkage <- df %>%
            dplyr::filter(.data[[responseVar]] < private$RECIST_CR_THRESHOLD) %>%
            dplyr::select(!!patientID, !!responseVar)

          if (nrow(invalid_shrinkage) > 0) {
            # Reported once, by the IMPOSSIBLE SHRINKAGE CAPPED notice, which
            # names the patients; this panel copy said it a second time (R89).
            # Cap shrinkage values at RECIST CR threshold
            df[[responseVar]] <- pmax(df[[responseVar]], private$RECIST_CR_THRESHOLD)
          }

          # Check for unusually large growth (> 200%)
          large_growth <- df %>%
            dplyr::filter(.data[[responseVar]] > 200) %>%
            dplyr::select(!!patientID, !!responseVar)

          if (nrow(large_growth) > 0) {
          # "patient (value%)" pairs, escaped before HTML interpolation; a
          # printed data frame put row numbers and column headers in the notice.
          safe_large_growth <- paste(
              htmltools::htmlEscape(sprintf("%s (%s%%)",
                  .patientIDLabels(large_growth[[patientID]]),
                  format(large_growth[[responseVar]], trim = TRUE))),
              collapse = ", "
          )
          validation_messages <- c(validation_messages, paste0(
              "<br>", .("Unusually Large Growth Values Detected:"),
              "<br>", .("The following measurements show >200% growth:"),
              " ", safe_large_growth,
              "<br><br>", .("While such large increases are possible, please verify:"),
              "<br>- ", .("Measurement accuracy"),
              "<br>- ", .("Calculation methods"),
              "<br>- ", .("Any additional clinical factors"),
              "<br><br>", .("These values will be included in the analysis but may affect scaling.")
            ))
          }
        }

        # Set attributes for validation results
        attr(df, "validation_messages") <- validation_messages
        attr(df, "data_valid") <- data_valid




        # (Sample size is reported once, on the EVALUABLE count, by the SMALL SAMPLE
        # notices in .processAndAnalyzeData; a second message here counted rows'
        # patients before exclusions and repeated it.)

        # Add checks for unrealistic values if response data is available
        if (responseVar %in% names(df)) {
          # toNumeric(): a jamovi Nominal-Integer column is a factor with values,
          # and `<` on a factor is NA, so the negative-size check never ran.
          rv_all <- jmvcore::toNumeric(df[[responseVar]])
          response_values <- rv_all[!is.na(rv_all)]
          if (length(response_values) > 0) {
            if (inputType == "percentage") {
              # For percentage data, check for extreme positive growth
              # (shrinkage below -100% was already capped above and is disclosed by
              # .enforceMeasurementLimits()).
              if (any(response_values > 500, na.rm = TRUE)) {
                validation_messages <- c(validation_messages,
                  sprintf("<br>%s", sprintf(.("Warning: Some percentage changes are outside typical range (%d%% to +500%%). Please verify data."), private$RECIST_CR_THRESHOLD)))
              }
            } else {
              # A measurement of 0 is a legitimate complete disappearance; only a
              # negative size is impossible (a zero BASELINE is handled as an
              # exclusion with its own notice).
              if (any(response_values < 0, na.rm = TRUE)) {
                # Make the exclusion available before .processData() infers
                # visit-level coding and computes the progression cutoff.
                attr(df, "bad_raw_ids") <- unique(df[[patientID]][which(rv_all < 0)])
                validation_messages <- c(validation_messages,
                  paste0("<br>", .("Warning: Some measurements are negative, which is not a possible tumor size. Please verify these values.")))
              }
            }
          }
        }

        # Add check for time variable if provided
        if (!is.null(timeVar) && timeVar %in% names(df)) {
          # Convert via toNumeric() in percentage mode too (jamovi Nominal/Ordinal
          # integer columns arrive as factors with a values attribute).
          tv_num_chk <- jmvcore::toNumeric(df[[timeVar]])
          time_values <- tv_num_chk[!is.na(tv_num_chk)]
          if (length(time_values) > 0) {
            # Check if baseline (time = 0) measurements exist for raw data
            if (inputType == "raw" && !any(time_values == 0)) {
              validation_messages <- c(validation_messages,
                paste0("<br>", .("Warning: No baseline measurements (time=0) found. Percentage changes may be incorrect.")))
            }
            # Check for negative time values
            if (any(time_values < 0, na.rm = TRUE)) {
              validation_messages <- c(validation_messages,
                paste0("<br>", .("Warning: Negative time values detected. Please verify time measurements.")))
            }
          }
        }




        # Re-set attributes for validation results (include late warnings)
        attr(df, "validation_messages") <- validation_messages
        attr(df, "data_valid") <- data_valid

        # Return modified dataframe with validation attributes
        validated_df <- df # Assign df to validated_df to make the return syntactically correct
        return(validated_df)
      },

      # One level order for both plots. Each renderer used unique() in its own
      # row order, so the same group was cyan in the waterfall and red in the
      # spider plot (R88). The factor's levels are fixed in .processData.
      .groupLevels = function(g) {
        # Full levels, not droplevels(): a group whose patients are all not
        # evaluable has no waterfall bar, and dropping it shifted the palette.
        if (is.factor(g)) levels(g) else sort(unique(as.character(g[!is.na(g)])))
      },

      .generateGroupColors = function(group_levels, color_scheme, theme = NULL) {
        # Generate colors for group-based coloring
        # @param group_levels: unique levels/groups to assign colors
        # @param color_scheme: "colorful", "jamovi", "classic", "vivid", "colorblind", etc.
        # @param theme: jamovi document theme (only "jamovi" consults it)
        # @return: named vector of colors

        n_groups <- length(group_levels)
        if (n_groups == 0L) return(character(0))

        if (color_scheme == "jamovi") {
          # Follow the document's global palette. "jamovi" used to mean a fixed RColorBrewer
          # Set2 here, which was indistinguishable from the fall-through below; the name now
          # carries its usual meaning across this module.
          colors <- jmvcore::colorPalette(n_groups, theme$palette %||% "jmv")
        } else if (color_scheme == "colorful") {
          # Use rainbow colors for better distinction
          colors <- rainbow(n_groups)
        } else if (color_scheme == "colorblind") {
          # Use Okabe-Ito colorblind-safe palette
          okabe_ito <- c("#009E73", "#56B4E9", "#E69F00", "#CC79A7", "#F0E442", "#0072B2", "#D55E00", "#999999")
          if (n_groups <= length(okabe_ito)) {
            colors <- okabe_ito[seq_len(n_groups)]
          } else {
            # Fall back to colorblind-safe qualitative palette for more groups
            colors <- grDevices::hcl.colors(n_groups, palette = "Cividis")
          }
        } else {
          # Classic/default style (RColorBrewer Dark2 or Set2). The waterfall's
          # category schemes (recist, simple) have no group colours; they take the
          # spider plot's default (classic), so the two plots agree by default.
          palette_name <- if (color_scheme %in% c("classic", "recist", "simple")) "Dark2" else "Set2"
          if (n_groups <= 8) {
            colors <- RColorBrewer::brewer.pal(max(3, n_groups), palette_name)[seq_len(n_groups)]
          } else {
            colors <- rainbow(n_groups)
          }
        }

        # Name the colors with group levels
        names(colors) <- group_levels
        return(colors)
      }



      ,
      # addNA() makes a missing label an ordinary factor code. Check the
      # decoded label too, retaining the literal string "NA" as a valid ID.
      .hasPatientID = function(ids) {
        labels <- trimws(as.character(ids))
        !is.na(ids) & !is.na(labels) & nzchar(labels)
      },

      # One value per patient for a patient-level field (group, category override,
      # confirmation, ongoing flag). The FIRST non-missing value in time order is used,
      # so a value recorded on a follow-up row is not lost behind an empty baseline
      # row; patients whose non-missing values disagree are returned in $conflicts.
      .resolvePatientField = function(df, patientID, var, timeVar = NULL,
                                      which = c("first", "last"), normalize = NULL) {
        which <- match.arg(which)
        ids <- df[[patientID]]
        v <- df[[var]]
        keep <- private$.hasPatientID(ids) &
                !is.na(v) & trimws(as.character(v)) != ""
        o <- if (!is.null(timeVar) && timeVar %in% names(df))
          order(jmvcore::toNumeric(df[[timeVar]]), na.last = TRUE) else seq_along(ids)
        o <- o[keep[o]]
        pick <- !duplicated(ids[o], fromLast = identical(which, "last"))
        # Conflicts are judged on the normalised value (e.g. "PD" and "pd " agree).
        key <- as.character(v[keep])
        if (!is.null(normalize)) key <- normalize(key)
        group_ids <- unique(ids[keep])
        n_distinct <- vapply(split(key, factor(match(ids[keep], group_ids),
                                              levels = seq_along(group_ids))),
                             function(x) length(unique(x)), integer(1))
        list(
          ids = ids[o][pick],
          value = v[o][pick],
          conflicts = .patientIDLabels(group_ids[n_distinct > 1])
        )
      },

      # process validated data ----
      #
      # One processing path for every cohort size. There used to be a separate
      # "large dataset" path above 100 rows with its own copy of the best-response
      # and group logic; the copies drifted (patients duplicated when their group
      # changed between rows, a numeric group crashing the plot), and the vectorised
      # dplyr code below handles tens of thousands of rows in well under a second.
      .processData = function(df, patientID, inputType, responseVar, timeVar = NULL, groupVar = NULL) {

        if (is.null(patientID) || is.null(responseVar)) {
          return(list(
            error = TRUE,
            message = .("Patient ID and response variables are required")
          ))
        }

        # Protect every source column that could be overwritten by processing or plotting.
        # Fresh aliases are checked against ALL source names, including unused columns.
        source_names <- names(df)
        reserved <- c("response", "min_abs_pct", "recist_category", ".cat_override_norm",
                      "patient_group", "confirm_status", "ongoing_flag", "responder_status",
                      ".bar_x")
        identity_fields <- c("time", "time_to_first_response", "duration_of_response",
                             "duration_censored", "best_response", "time_to_best_response",
                             "last_assessment", "response_cat", "follow_up_time",
                             "time_to_best", "time_in_response", "dor_event")
        if (patientID %in% identity_fields) reserved <- c(reserved, patientID)
        hit <- which(source_names %in% reserved)
        aliases <- source_names
        if (length(hit)) {
          fresh <- tail(make.unique(c(source_names, paste0(".waterfall.source.", hit))), length(hit))
          aliases[hit] <- fresh
        }
        private$.columnMap <- stats::setNames(aliases, source_names)
        names(df) <- aliases
        patientID <- private$.processedName(patientID)
        responseVar <- private$.processedName(responseVar)
        timeVar <- private$.processedName(timeVar)
        groupVar <- private$.processedName(groupVar)

        has_time <- !is.null(timeVar) && timeVar %in% names(df)
        df[[responseVar]] <- jmvcore::toNumeric(df[[responseVar]])
        if (has_time) df[[timeVar]] <- jmvcore::toNumeric(df[[timeVar]])

        if (inputType == "raw") {
          if (has_time) {
            # Match on patient identity without joining helper columns into
            # user data. Common names such as baseline/response remain valid.
            baseline_rows <- which(df[[timeVar]] == 0 & !is.na(df[[timeVar]]))
            baseline_values <- df[[responseVar]][baseline_rows]
            baseline_ids <- df[[patientID]][baseline_rows]
            baseline <- baseline_values[match(df[[patientID]], baseline_ids)]
          } else {
            # Validation requires time for raw input; retain the direct-call path.
            baseline <- df[[responseVar]][match(df[[patientID]], df[[patientID]])]
          }
          response <- ifelse(!is.na(baseline) & baseline != 0,
                             ((df[[responseVar]] - baseline) / baseline) * 100,
                             NA_real_)
          processed_df <- df
          processed_df$response <- response
          # The RECIST v1.1 5 mm absolute rule in percentage points of this
          # patient's baseline - only when the unit of the measurements is stated.
          mm_per_unit <- switch(self$options$measurementUnit %||% "unspecified",
                                mm = 1, cm = 10, NA_real_)
          processed_df$min_abs_pct <- ifelse(!is.na(baseline) & baseline > 0 & !is.na(mm_per_unit),
                                             500 / (baseline * mm_per_unit), NA_real_)

          if (nrow(processed_df) == 0) {
            return(list(
              error = TRUE,
              message = .("No data remaining after processing. Check baseline measurements and data format.")
            ))
          }
        } else {
          processed_df <- df
          processed_df$response <- df[[responseVar]]
          processed_df$min_abs_pct <- NA_real_   # sizes unknown: 5 mm rule cannot apply
        }

        cat_var <- private$.processedName(self$options$responseCategoryVar)
        cv_df <- if (!is.null(cat_var) && cat_var %in% names(df)) {
          private$.normaliseCategory(df[[cat_var]])
        } else {
          NULL
        }
        if (!is.null(cv_df)) {
          processed_df$.cat_override_norm <- cv_df
        }

        # Best response = the most negative change over POST-BASELINE assessments.
        # With a time variable the time = 0 row is the baseline itself (0% by
        # definition for raw input, and the format the welcome text suggests for
        # percentage input). Letting it compete in the minimum capped every
        # patient's best response at 0%, so a tumour that only grew was reported as
        # SD, PD could not occur and the disease control rate was inflated.
        post <- !is.na(processed_df$response)
        num_pd_by_id <- NULL
        if (has_time) {
          tv <- processed_df[[timeVar]]
          post <- post & !is.na(tv) & tv > 0
          # ...and only up to the first progression (RECIST v1.1: a progression
          # precludes a later CR, PR or SD). A patient who progressed at the first
          # scan and shrank later was scored SD or PR.
          unique_pids <- unique(processed_df[[patientID]])
          patient_group <- match(processed_df[[patientID]], unique_pids)
          recognised_cats <- c("CR", "PR", "SD", "PD", "UNKNOWN")
          eval_cats <- c("CR", "PR", "SD", "PD")
          dataset_per_visit <- FALSE
          bad_ids <- attr(processed_df, "bad_raw_ids")
          if (!is.null(cv_df)) {
            in_valid_pt <- if (length(bad_ids) > 0) !(processed_df[[patientID]] %in% bad_ids) else rep(TRUE, nrow(processed_df))
            post_c_ok <- in_valid_pt & !is.na(tv) & tv > 0 & !is.na(cv_df) & cv_df %in% eval_cats
            if (any(post_c_ok)) {
              per_pt_n <- vapply(split(cv_df[post_c_ok], patient_group[post_c_ok]),
                                 function(x) length(unique(x)), integer(1))
              dataset_per_visit <- any(per_pt_n > 1L)
            }
          }
          is_ne_visit <- if (!is.null(cv_df)) !is.na(cv_df) & cv_df == "UNKNOWN" else rep(FALSE, nrow(processed_df))
          grp_splits <- split(seq_len(nrow(processed_df)), patient_group)
          num_pd_vec <- vapply(grp_splits, function(i) {
            i_adq <- i[!is_ne_visit[i]]
            # Supplied categories take precedence at their own visits. Keep
            # using the numerical rule where no recognized category is supplied.
            supplied_visit_times <- if (dataset_per_visit) {
              tv[i_adq][!is.na(tv[i_adq]) & tv[i_adq] > 0 & cv_df[i_adq] %in% eval_cats]
            } else numeric(0)
            private$.firstProgression(tv[i_adq], processed_df$response[i_adq],
                                      processed_df$min_abs_pct[i_adq][!is.na(processed_df$min_abs_pct[i_adq])][1],
                                      supplied_visit_times)
          }, numeric(1))
          num_pd_by_id <- list(id = unique_pids[as.integer(names(num_pd_vec))], time = unname(num_pd_vec))
          first_pd <- vapply(names(grp_splits), function(gn) {
            i <- grp_splits[[gn]]
            pd_t <- num_pd_vec[[gn]]
            if (dataset_per_visit) {
              c_i <- cv_df[i]
              pd_times <- tv[i][!is.na(tv[i]) & tv[i] > 0 & c_i %in% "PD"]
              if (length(pd_times) > 0) pd_t <- min(pd_t, min(pd_times))
            }
            pd_t
          }, numeric(1))
          names(first_pd) <- names(grp_splits)
          fpd_row <- first_pd[as.character(patient_group)]
          # Exclude NE visits carrying measurements from competing for the best bar.
          post <- post & !is_ne_visit & tv <= fpd_row
          # At a duplicated timestamp where numeric PD occurs, keep only the
          # largest value at first_pd when no earlier post-baseline visit exists;
          # otherwise drop conflicting rows at first_pd so PD takes precedence.
          if (any(is.finite(fpd_row) & post & tv == fpd_row)) {
            keep_tie <- rep(TRUE, length(post))
            for (gn in names(grp_splits)) {
              fpd_g <- first_pd[[gn]]
              if (!is.finite(fpd_g)) next
              i <- grp_splits[[gn]]
              i_post <- i[post[i]]
              if (any(tv[i_post] < fpd_g)) {
                keep_tie[i_post[tv[i_post] == fpd_g]] <- FALSE
              } else if (sum(tv[i_post] == fpd_g) > 1L) {
                i_at <- i_post[tv[i_post] == fpd_g]
                max_pos <- which.max(processed_df$response[i_at])
                keep_tie[i_at[-max_pos]] <- FALSE
              }
            }
            post <- post & keep_tie
          }
        }
        df_waterfall <- processed_df[post, , drop = FALSE] %>%
          dplyr::group_by(!!rlang::sym(patientID)) %>%
          dplyr::slice_min(response, with_ties = FALSE, n = 1) %>%
          dplyr::ungroup()
        if (!is.null(num_pd_by_id)) {
          attr(df_waterfall, "num_first_pd") <- num_pd_by_id
        }

        # A patient with a usable value but no post-baseline one (a baseline row
        # only, or follow-up rows whose measurement is missing) is not
        # response-evaluable: keep them as "Unknown" instead of dropping them.
        # Patients with no usable value at all are reported as excluded later.
        with_value <- unique(processed_df[[patientID]][!is.na(processed_df$response)])
        no_post <- setdiff(with_value, df_waterfall[[patientID]])
        # A patient with NO value at all but a supplied CR/PR/SD/PD/NE category -
        # clinical progression or death before the first scan, the documented use
        # of the override - is kept too, so the override can classify them. They
        # used to be dropped as "excluded": six patients gave DCR 100% (4/4) with
        # one row per patient and 66.7% (4/6) in long format (release review WF-1).
        if (!is.null(cv_df)) {
          supplied <- unique(df[[patientID]][!is.na(cv_df) & cv_df %in% c("CR", "PR", "SD", "PD", "UNKNOWN")])
          no_post <- union(no_post, setdiff(supplied, df_waterfall[[patientID]]))
        }
        if (length(no_post) > 0) {
          unevaluable <- data.frame(no_post, response = NA_real_, stringsAsFactors = FALSE)
          names(unevaluable)[1] <- patientID
          df_waterfall <- dplyr::bind_rows(df_waterfall, unevaluable)
        }

        if (nrow(df_waterfall) == 0) {
          return(list(
            error = TRUE,
            message = .("No patients with valid response data found.")
          ))
        }

        df_waterfall$recist_category <- private$.categorizeRECIST(df_waterfall$response,
                                                                  df_waterfall$min_abs_pct)

        # Several rows per patient are reduced to one value; say so when the data
        # give no time order to explain it (or repeat a visit time).
        valued <- processed_df[!is.na(processed_df$response), , drop = FALSE]
        if (!has_time) {
          # Exact values: table() keys on as.character(), which merged numeric
          # IDs past the 15th digit into one phantom '1e+15' patient (R76).
          u_ids <- unique(valued[[patientID]])
          n_rows <- tabulate(match(valued[[patientID]], u_ids), nbins = length(u_ids))
          multi <- .patientIDLabels(u_ids[n_rows > 1])
          private$.multiNoTime <- length(multi) > 0
          if (length(multi) > 0) {
            # Without a time order a 0% baseline row cannot be told apart from a
            # follow-up, so it competes in the minimum and hides progression.
            private$.addNotice(
              type = "STRONG_WARNING",
              title = .("Several rows per patient"),
              content = paste(sprintf(
                .("%d patient(s) have more than one row but no time variable is selected: %s. The smallest value was used as each patient's best response. If the rows are visits, a 0%% baseline row takes part in that minimum, so a tumor that only grew is scored SD instead of PD. Select the visit time as the Time Variable."),
                length(multi), paste(utils::head(multi, 10), collapse = ", ")),
                .("If the rows are lesions, the smallest lesion change is not the patient's response: sum the target-lesion diameters per visit first."))
            )
          }
        } else {
          # A measured row with no time cannot be placed in the sequence, so it
          # takes no part in best response, progression or duration of response.
          # It used to be dropped in silence: a -60% scan with a blank time left
          # the patient SD and lowered the ORR.
          untimed <- is.na(valued[[timeVar]])
          if (any(untimed)) {
            untimed_ids <- .patientIDLabels(unique(valued[[patientID]][untimed]))
            private$.addNotice(
              type = "WARNING",
              title = .("Assessments without a time"),
              content = sprintf(
                .("%d assessment(s) for %d patient(s) have a response value but no time, so they were not used for best response, progression or duration of response: %s. Fill in the visit time to include them."),
                sum(untimed), length(untimed_ids),
                paste(utils::head(untimed_ids, 10), collapse = ", "))
            )
          }
          timed <- valued[!untimed, , drop = FALSE]
          dup_visit <- duplicated(timed[, c(patientID, timeVar)])
          if (any(dup_visit)) {
            dup_ids <- .patientIDLabels(unique(timed[[patientID]][dup_visit]))
            # One row per lesion is the usual cause, and then each patient is
            # categorized from a single lesion's extreme value (largest row for
            # progression, smallest for best response): -50%/+10% lesions read
            # PR where the summed change is SD (WF-R1, 2026-12-23).
            n_pat_timed <- length(unique(timed[[patientID]]))
            per_lesion_likely <- length(dup_ids) > n_pat_timed / 2
            private$.addNotice(
              type = if (per_lesion_likely) "STRONG_WARNING" else "WARNING",
              title = .("Repeated visit times"),
              content = paste(sprintf(
                .("%d patient(s) have more than one assessment at the same time point: %s. Rows at one time point are read as one visit, largest value first, so the result does not depend on the row order and a repeated row cannot by itself count as progression."),
                length(dup_ids), paste(utils::head(dup_ids, 10), collapse = ", ")),
                .("If the data hold one row per lesion, each patient is categorized from a single lesion's extreme value and the categories are not valid: sum the target-lesion diameters per visit first (or enter one percent change per patient and visit). Otherwise check for duplicated rows."))
            )
          }
        }

        # One group per patient: the first non-missing value in time order. Joining
        # on distinct (patient, group) pairs made a patient whose group changed
        # between rows appear once per group. Read from `df` rather than
        # `processed_df` so a group column named "response" is not shadowed by the
        # calculated numeric response column.
        df_spider <- processed_df
        if (!is.null(groupVar) && groupVar %in% names(df)) {
          g <- private$.resolvePatientField(df, patientID, groupVar,
                                            if (has_time) timeVar)
          group_levels <- levels(factor(g$value))
          df_waterfall$patient_group <- factor(
            as.character(g$value)[match(df_waterfall[[patientID]], g$ids)],
            levels = group_levels)
          df_spider$patient_group <- factor(
            as.character(g$value)[match(df_spider[[patientID]], g$ids)],
            levels = group_levels)
          if (length(g$conflicts) > 0) {
            private$.addNotice(
              type = "WARNING",
              title = .("Group changes within patient"),
              content = sprintf(
                .("%d patient(s) have more than one value of the group variable across their rows: %s. Each patient is counted once, in the group of their first recorded value. Check the group column."),
                length(g$conflicts), paste(utils::head(g$conflicts, 10), collapse = ", "))
            )
          }
        }

        attr(df_waterfall, "input_type") <- inputType
        attr(df_spider, "input_type") <- inputType
        if (has_time) {
          attr(df_spider, "time_variable") <- timeVar
        }

        return(list(
          waterfall = df_waterfall,
          spider = df_spider
        ))
      }

      ,
      # calculate clinical metrics ----
      .calculateMetrics = function(df) {
        ## Calculate response rates using RECIST categories ----
        cats <- c("CR", "PR", "SD", "PD")

        # Use recist_category for detailed analysis
        summary_table <- data.frame(
          category = cats,
          n = sapply(cats, function(x) sum(df$recist_category == x, na.rm = TRUE)),
          stringsAsFactors = FALSE
        )

        total_n <- sum(summary_table$n)
        if (total_n > 0) {
          summary_table$percent <- summary_table$n / total_n
        } else {
          summary_table$percent <- rep(NA_real_, length(cats))   # 0/0 is not 0%
        }

        ## Calculate ORR and DCR ----
        if (total_n > 0) {
          ORR <- round(sum(summary_table$n[summary_table$category %in% c("CR", "PR")]) /
                         total_n * 100, 1)

          DCR <- round(sum(summary_table$n[summary_table$category %in% c("CR", "PR", "SD")]) /
                         total_n * 100, 1)
        } else {
          ORR <- NA_real_
          DCR <- NA_real_
        }

        return(list(
          summary = summary_table,
          ORR = ORR,
          DCR = DCR,
          n = total_n,
          # patients in the waterfall but not in any evaluable category
          n_unknown = sum(is.na(df$recist_category) | df$recist_category == "Unknown")
        ))

      }


      ,
      # Calculate person-time metrics for enhanced analysis
      #
      # Per patient: follow-up = last measured assessment; time in response = the
      # duration of response from .calculateTimeToEventMetrics (first response to
      # nadir-referenced progression, else to the last measured assessment), so it
      # stops at progression. Each patient's category is their FINAL category from
      # the waterfall (after demotions and the override), so this table cannot
      # disagree with the Response Categories table; patients who are not
      # evaluable are left out and counted in `n_excluded`.
      .calculatePersonTimeMetrics = function(df, patientID, timeVar, responseVar,
                                             final_categories = NULL, tte = NULL,
                                             n_supplied = NULL) {
        if (is.null(timeVar) || !timeVar %in% names(df))
          return(NULL)
        if (!patientID %in% names(df) || nrow(df) == 0)
          return(NULL)
        if (is.null(final_categories) || is.null(tte) || is.null(tte$all_patients))
          return(NULL)

        ap <- tte$all_patients
        cats <- data.frame(pid = final_categories[[1]],
                           category = as.character(final_categories$category),
                           stringsAsFactors = FALSE)
        evaluable <- cats$pid[cats$category %in% c("CR", "PR", "SD", "PD")]
        n_excluded <- max(length(setdiff(cats$pid, evaluable)),
                          as.integer((n_supplied %||% length(cats$pid)) - length(evaluable)))

        pt_by_patient <- ap[ap[[patientID]] %in% evaluable, , drop = FALSE]
        if (nrow(pt_by_patient) == 0)
          return(NULL)
        pt_by_patient$response_cat <- factor(
          cats$category[match(pt_by_patient[[patientID]], cats$pid)],
          levels = c("CR", "PR", "SD", "PD"))
        pt_by_patient$follow_up_time <- pt_by_patient$last_assessment
        pt_by_patient$time_to_best <- pt_by_patient$time_to_best_response
        # Nonresponders contribute zero. Keep unknown durations missing for
        # supplied CR/PR categories without an identifiable response onset.
        is_resp <- pt_by_patient$response_cat %in% c("CR", "PR")
        pt_by_patient$time_in_response <- ifelse(is_resp, pt_by_patient$duration_of_response, 0)
        pt_by_patient$dor_event <- ifelse(is_resp, pt_by_patient$duration_censored, NA_real_)

        total_patients <- nrow(pt_by_patient)
        total_person_time <- sum(pt_by_patient$follow_up_time, na.rm = TRUE)
        # Count against all final responders, including those absent from the timing data.
        total_response_time <- if (isTRUE(tte$summary$n_responders_without_time > 0L))
          NA_real_ else sum(pt_by_patient$time_in_response)

        km_median <- function(time, event) {
          ok <- !is.na(time) & !is.na(event)
          if (sum(ok) < 2 || !requireNamespace("survival", quietly = TRUE)) return(NA_real_)
          tryCatch(unname(summary(survival::survfit(
            survival::Surv(time[ok], event[ok]) ~ 1))$table["median"]),
            error = function(e) NA_real_)
        }
        safe_median <- function(x) if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE)

        pt_by_category <- do.call(rbind, lapply(levels(pt_by_patient$response_cat), function(k) {
          sub <- pt_by_patient[pt_by_patient$response_cat == k, , drop = FALSE]
          responder <- k %in% c("CR", "PR")
          # Only responders with a MEASURED response have a time to response and a
          # duration of response (a responder by category override has neither).
          measured <- responder & !is.na(sub$dor_event)
          data.frame(
            response_cat = k,
            patients = nrow(sub),
            person_time = sum(sub$follow_up_time, na.rm = TRUE),
            median_time_to_response = if (any(measured)) safe_median(sub$time_to_best[measured]) else NA_real_,
            median_duration = if (responder) km_median(sub$time_in_response, sub$dor_event) else NA_real_,
            n_dor = if (any(measured) && any(sub$time_in_response[measured] > 0)) sum(measured) else 0L,
            n_dor_events = if (responder) sum(sub$dor_event == 1, na.rm = TRUE) else NA_integer_,
            stringsAsFactors = FALSE
          )
        }))
        pt_by_category$response_cat <- factor(pt_by_category$response_cat, levels = c("CR", "PR", "SD", "PD"))
        pt_by_category$pct_patients <- pt_by_category$patients / total_patients
        pt_by_category$pct_time <- if (total_person_time > 0)
          pt_by_category$person_time / total_person_time else 0

        response_rate <- if (total_person_time > 0) total_response_time / total_person_time * 100 else NA_real_

        list(
          by_patient = pt_by_patient,
          by_category = pt_by_category,
          summary = list(
            total_patients = total_patients,
            total_person_time = total_person_time,
            total_response_time = total_response_time,
            response_rate_per_100 = response_rate,
            n_excluded = n_excluded
          )
        )
      }

      ,
      # Initialize analysis and show guidance ----
      .initializeAnalysis = function() {
        

        ## Show guided analysis first if enabled ----
        if (isTRUE(self$options$enableGuidedMode)) {
          private$.generateGuidedAnalysis()
          return()
        }

        ## Show welcome text ----
        private$.generateWelcomeText()
      }

      ,
      # Generate welcome text for non-guided mode ----
      .generateWelcomeText = function() {
        todo <- paste0(
          "<br>", .("Welcome to Treatment Response: Patient-Level Burden"),
          "<br><br>",
          .("This tool creates waterfall and spider plots from ONE tumor burden value per patient (or per visit). Response categories use percent-change thresholds adapted from RECIST v1.1, but this is not a RECIST v1.1 implementation: it never sees individual lesions, so it cannot sum target lesions, detect new lesions, or judge non-target progression. If your data list each lesion separately, sum the target lesions per patient and visit first."),
          "<br><br>",
          "<b> ", .("Visualization Types:"), "</b>",
          "<br><br>",
          "<b>1. ", .("Waterfall Plot"), "</b>",
          "<br>- ", .("Shows best response for each patient as vertical bars"),
          "<br>- ", .("Requires one measurement per patient (for single timepoint data)"),
          "<br>- ", .("Colors bars by RECIST categories (CR/PR/SD/PD) or patient groups"),
          "<br><br>",
          "<b>2. ", .("Spider Plot"), "</b>",
          "<br>- ", .("Shows response trajectories over time as connected lines"),
          "<br>- ", .("Requires multiple measurements per patient with time variable"),
          "<br>- ", .("Best for longitudinal follow-up data"),
          "<br><br>",
          "<b> ", .("Data Input Options:"), "</b>",
          "<br><br>",
          "<b>", .("Percentage changes:"), "</b>",
          "<br>- ", .("Pre-calculated percent changes from baseline"),
          "<br>- ", .("Negative values = tumor shrinkage (improvement)"),
          "<br>- ", .("Example: -30 means 30% decrease from baseline"),
          "<br><br>",
          "<b>", .("Raw measurements:"), "</b>",
          "<br>- ", .("Actual tumor measurements (mm, cm, sum of diameters)"),
          "<br>- ", .("Tool automatically calculates percent changes"),
          "<br>- ", .("Baseline assumed at Time = 0"),
          "<br><br>",
          "<b> ", .("Response categories (thresholds adapted from RECIST v1.1):"), "</b>",
          # Complete sentences per .() (no gluing single words), and the PD
          # boundary matches the classifier: exactly +20% IS PD (inclusive).
          "<br>- ", sprintf(.("Complete Response (CR): a change of %d%% (complete disappearance)"), private$RECIST_CR_THRESHOLD),
          "<br>- ", sprintf(.("Partial Response (PR): a decrease of %d%% or more"), private$RECIST_PR_THRESHOLD),
          "<br>- ", sprintf(.("Stable Disease (SD): a change between %d%% and +%d%%"), private$RECIST_PR_THRESHOLD, private$RECIST_PD_THRESHOLD),
          "<br>- ", sprintf(.("Progressive Disease (PD): an increase of +%d%% or more"), private$RECIST_PD_THRESHOLD),
          "<br><br>",
          "<b>", .("Required Variables:"), "</b>",
          "<br>- <b>", .("Patient ID:"), "</b> ", .("Unique identifier for each patient"),
          "<br>- <b>", .("Response Measurement:"), "</b> ", .("Either percentage change or raw measurements"),
          "<br>- <b>", .("Time Variable (if used):"), "</b> ", .("Required for raw measurements, for several rows per patient (visits), and for the spider plot (e.g., months from baseline)"),
          "<br><br>",
          "<b>", .("Data Format Examples:"), "</b>
        <pre>
        1. Using Percentage Changes:        2. Using Raw Measurements:
        PatientID Time Response            PatientID Time Measurement
        PT1      0     0                  PT1      0    50
        PT1      2    -45                 PT1      2    27.5
        PT1      4    -80                 PT1      4    10
        PT2      0     0                  PT2      0    40
        PT2      2    -20                 PT2      2    32
        </pre>
        <hr>
        "
        )

        self$results$todo$setContent(todo)
        return(todo)
      }

      ,
      # Validate inputs and data availability ----
      .validateInputsAndData = function() {
        # Get welcome text for potential error messages
        todo <- if (!isTRUE(self$options$enableGuidedMode)) {
          private$.generateWelcomeText()
        } else {
          ""
        }

        # Check if data is loaded
        if (is.null(self$data)) {
          if (!isTRUE(self$options$enableGuidedMode)) {
            self$results$todo$setContent(todo)
          }
          return(FALSE)
        }

        ## Validate required inputs ----
        # Setting up an analysis is not an error. Nothing assigned emits no notice - the todo panel below
        # already says what to select. A partial selection gets an INFO naming the box that is still empty. The
        # red ERROR that used to sit here fired on open, before the user had done anything.
        if (is.null(self$options$patientID) || is.null(self$options$responseVar)) {
          if (!is.null(self$options$patientID) || !is.null(self$options$responseVar)) {
            still_empty <- c(
              if (is.null(self$options$patientID)) .("Patient ID is still empty."),
              if (is.null(self$options$responseVar)) .("Response Measurement is still empty.")
            )
            private$.addNotice("INFO", .("Keep going - a few variables to add"),
              paste(c(still_empty,
                      .("Fill them in and the waterfall plot will appear.")),
                    collapse = " "))
          }
          if (!isTRUE(self$options$enableGuidedMode)) {
            todo <- paste0(todo,
                           paste0("<br><br>",
                           .("To start analysis select <b>Patient ID</b> and <b>Response Measurement</b>"))
            )
            self$results$todo$setContent(todo)
          }
          return(FALSE)
        }

        ## Validate data availability ----
        # Variables assigned but no rows (an empty dataset, or a filter that
        # excludes every row): stay idle, as for an incomplete selection, but say
        # why nothing appears.
        if (nrow(self$data) == 0) {
          no_rows <- .("The dataset contains no rows. Add data (or clear the active filter) and re-run.")
          private$.addNotice("WARNING", .("Data contains no rows"), no_rows)
          if (isTRUE(self$options$enableGuidedMode))
            private$.generateGuidedAnalysis(problem = no_rows)
          return(FALSE)
        }

        return(TRUE)
      },


      # Process and analyze data ----
      .processAndAnalyzeData = function() {
        ## Validate data ----
        private$.checkpoint()  # Checkpoint        # Validate data structure and content

        # Use RAW variable names as data-frame keys. jamovi delivers self$data with
        # the ORIGINAL variable names, so make.names()-escaping (e.g. "Patient ID"
        # -> "Patient.ID") breaks column lookups and grouping. No R formula is
        # constructed anywhere here, so escaping provides no benefit.
        safe_patientID <- self$options$patientID
        safe_responseVar <- self$options$responseVar
        safe_timeVar <- self$options$timeVar
        safe_groupVar <- self$options$groupVar

        # Rows without a patient ID cannot belong to a patient. Grouped by an NA
        # key they became one phantom "NA" patient counted in ORR/DCR (and named
        # "NA" by the duplicate-baseline check), so drop and report them first.
        analysis_data <- self$data
        if (!is.null(safe_patientID) && safe_patientID %in% names(analysis_data)) {
          ids <- analysis_data[[safe_patientID]]
          no_id <- !private$.hasPatientID(ids)
          if (any(no_id)) {
            analysis_data <- analysis_data[!no_id, , drop = FALSE]
            private$.addNotice(
              type = "WARNING",
              title = .("Rows without patient ID"),
              content = sprintf(
                .("%d row(s) with no patient ID were excluded from the analysis; they cannot be assigned to a patient. Fill in the patient ID if they belong to a patient."),
                sum(no_id))
            )
          }
        }

        validated_data <- private$.validateData(
          analysis_data,
          safe_patientID,
          self$options$inputType,
          safe_responseVar,
          safe_timeVar
        )
        # Update self$data with validated version (includes type conversions)
        # self$data <- validated_data


        ### Check for validation messages ----
        validation_messages <- attr(validated_data, "validation_messages")
        data_valid_flag <- isTRUE(attr(validated_data, "data_valid"))

        # Fatal: jamovi's error banner shows the message, so the welcome panel goes.
        if (!data_valid_flag && !isTRUE(self$options$enableGuidedMode)) {
          self$results$todo$setVisible(FALSE)
        }

        ## Continue with analysis if data is valid; abort only on critical errors ----
        if (!data_valid_flag) {
          plain_message <- .("Data validation failed.")
          if (length(validation_messages) > 0) {
            plain_message <- gsub("</?(br|b|strong|i|em|p|div|span|ul|ol|li|hr|pre|small|h[1-6])\\b[^>]*>", " ", paste(validation_messages, collapse = " "), ignore.case = TRUE)
            # the messages were built HTML-escaped; reject() shows plain text,
            # so "A&B" was printed as "A&amp;B"
            for (e in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                           c("&apos;", "'"), c("&amp;", "&")))
              plain_message <- gsub(e[1], e[2], plain_message, fixed = TRUE)
            plain_message <- trimws(gsub("[[:space:]]+", " ", plain_message))
            if (plain_message == "") {
              plain_message <- .("Data validation failed.")
            }
          }

          private$.rejectRun(plain_message)
          return(NULL)
        }

        # Non-fatal validation warnings are raised as a notice.
        if (length(validation_messages) > 0) {
          plain <- gsub("<br>", " ", paste(validation_messages, collapse = " "), fixed = TRUE)
          # Strip known tags only: messages quote "<-100%" and ">200%" as text, and
          # "<[^>]+>" swallowed everything between them.
          plain <- gsub("</?(br|b|strong|i|em|p|div|span|ul|ol|li|hr|pre|small|h[1-6])\\b[^>]*>", " ", plain, ignore.case = TRUE)
          # the messages were built HTML-escaped; undo that for the notice,
          # which escapes its own content on render
          plain <- gsub("&lt;", "<", plain, fixed = TRUE)
          plain <- gsub("&gt;", ">", plain, fixed = TRUE)
          plain <- gsub("&quot;", "\"", plain, fixed = TRUE)
          plain <- gsub("&apos;", "'", plain, fixed = TRUE)
          plain <- gsub("&#39;", "'", plain, fixed = TRUE)
          plain <- gsub("&amp;", "&", plain, fixed = TRUE)
          plain <- trimws(gsub("[[:space:]]+", " ", plain))
          if (nzchar(plain)) {
            private$.addNotice(
              type = "WARNING",
              title = .("Data validation warnings"),
              content = plain
            )
          }
        }

        # Clear todo messages for successful validation
        if (!isTRUE(self$options$enableGuidedMode)) {
          self$results$todo$setVisible(FALSE)
        }

        # Process data
        # private$.checkpoint()  # Checkpoint before data processing

        # Scale diagnostics for percentage input, on the UNCAPPED values (validation
        # has already capped anything below -100).
        if (identical(self$options$inputType, "percentage")) {
          private$.checkPercentageScale(analysis_data, safe_patientID, safe_responseVar,
                                        safe_timeVar)
        }

        # Patients supplied = distinct IDs after dropping rows without an ID. Every
        # panel states the cohort from this one number.
        n_supplied <- length(unique(analysis_data[[safe_patientID]]))

        processed_data <- private$.processData(

          validated_data,
          safe_patientID,
          self$options$inputType,
          safe_responseVar,
          safe_timeVar,
          safe_groupVar
        )

        # Account for every patient that entered the analysis but does not appear
        # in the waterfall, and demote patients with no post-baseline assessment
        # to "Unknown".
        if (!is.null(processed_data) && !is.null(processed_data$waterfall)) {
          processed_data$waterfall <- private$.enforceMeasurementLimits(
            processed_data$waterfall, validated_data, safe_patientID,
            safe_responseVar, self$options$inputType)

          working_id <- private$.processedName(safe_patientID)
          bad_raw_ids <- attr(processed_data$waterfall, "bad_raw_ids")
          if (length(bad_raw_ids) > 0 && !is.null(processed_data$spider) &&
              working_id %in% names(processed_data$spider)) {
            s_idx <- which(processed_data$spider[[working_id]] %in% bad_raw_ids)
            if (length(s_idx) > 0) {
              processed_data$spider <- processed_data$spider[-s_idx, , drop = FALSE]
            }
          }

          processed_data$waterfall <- private$.accountForUnevaluablePatients(
            processed_data$waterfall, validated_data, safe_patientID, safe_timeVar,
            safe_responseVar, self$options$inputType,
            analysis_data = analysis_data,
            categoryVar = self$options$responseCategoryVar)
        }

        # A processing error ends the run here, before the method disclaimers (they
        # describe results that were not produced). One ERROR notice; the guided
        # panel is updated so it no longer says results will appear.
        # A processing failure is fatal, so it uses jamovi's own presentation for one - jmvcore::reject() greys
        # the results and shows an analysis-level error - instead of an ERROR banner above a pane that still
        # looks like a normal, if empty, set of results. The guided panel is still updated, before the reject.
        # "{}" + msg= keeps the message out of the format template: it carries data-dependent text and a literal
        # brace in it would otherwise be read as a placeholder.
        if (!is.null(processed_data$error) && processed_data$error) {
          private$.rejectRun(as.character(processed_data$message))
        }

        # One factual statement of what the categories are and are not. It replaces
        # three overlapping always-on notices ("REGULATORY USE PROHIBITED", "RECIST
        # COMPLIANCE LIMITATION", "CONFIRMATION NOT REQUIRED") that repeated each
        # other, named regulators and "certified platforms", and contradicted the
        # glossary. WARNING rather than STRONG_WARNING: it is shown on every run.
        private$.addNotice(
          type = "WARNING",
          title = .("Exploratory response categories"),
          # The rule actually applied: the first-progression window (with a time
          # variable), whether the 5 mm rule ran, and any supplied categories.
          content = paste(c(
            .("Thresholds for one burden value per patient and visit are disappearance for CR, at least a 30% decrease from baseline for PR short of CR, and at least a 20% increase for PD."),
            private$.bestResponseRule(),
            .("This is not a RECIST v1.1 assessment: there is no target-lesion summation, no new-lesion or non-target assessment, no confirmation of response and no minimum duration for stable disease, so threshold-derived ORR and DCR are unconfirmed. Use the results for exploratory description; trial endpoints need a lesion-level RECIST v1.1 assessment.")),
            collapse = " ")
        )

        # Explain the unit of analysis before interpreting lesion-level input.
        if (self$options$inputType == "raw") {
          private$.addNotice(
            type = "WARNING",
            title = .("One measurement per visit"),
            content = .("Enter one burden value per patient per visit. If you record individual target lesions, sum their diameters for each patient and visit before analysis. This module cannot evaluate lesion selection or non-target disease.")
          )
        }

        # A spider plot is a trajectory over time; without a time variable there
        # is nothing to plot, and the checkbox previously just did nothing.
        if (isTRUE(self$options$showSpiderPlot) &&
            (is.null(self$options$timeVar) || identical(self$options$timeVar, ""))) {
          private$.addNotice(
            type = "WARNING",
            title = .("Spider plot needs a time variable"),
            content = .("The spider plot draws each patient's tumor trajectory over time, so it requires a Time Variable. None is selected, so no spider plot can be produced. Assign the visit/assessment time column to \"Time Variable\" to enable it.")
          )
        }

        # Same failure mode for the TTR/DoR table: previously it just sat empty.
        if (isTRUE(self$options$showResponseDuration) &&
            (is.null(self$options$timeVar) || identical(self$options$timeVar, ""))) {
          private$.addNotice(
            type = "WARNING",
            title = .("Response duration needs a time variable"),
            content = .("Time to response and duration of response are computed from per-visit assessment times, so they require a Time Variable. None is selected, so the Time-to-Response & Duration of Response table cannot be populated.")
          )
        }

        # Warning #4: Time-to-Event Methodology Limitations (MEDIUM)
        # (Progression IS nadir-referenced - .progressionTimes uses the running
        # minimum burden - so the former claim that it was baseline-referenced
        # was stale and mis-described the method.)
        if (!is.null(self$options$timeVar) && self$options$timeVar != "") {
          private$.addNotice(
            type = "WARNING",
            title = .("Time-to-event limitations"),
            content = .("The Kaplan-Meier median duration of response accounts for censoring. The crude median treats censored durations as complete and can underestimate duration. The analysis has no death input. Check the last adequate assessment and progression rules before comparing these estimates with a trial endpoint.")
          )
        }

        # Warning #5: Baseline Validation (for raw measurements)
        if (self$options$inputType == "raw" && !is.null(self$options$timeVar) && self$options$timeVar != "") {
          private$.addNotice(
            type = "INFO",
            title = .("Baseline assumption"),
            content = .("Use exactly one pretreatment baseline row at time 0 per patient. A missing or zero baseline value prevents calculation of percentage change. A supplied response category can still contribute to response rates without a measurable change.")
          )
        }

        # ============================================================================
        # DATA QUALITY VALIDATION
        # ============================================================================

        # Check for small sample size (if processed_data is available)
        if (!is.null(processed_data) && !is.null(processed_data$waterfall)) {
          # Count EVALUABLE patients (CR/PR/SD/PD after demotions and category
          # overrides), matching the ORR/DCR denominator in .calculateMetrics().
          n_patients <- sum(processed_data$waterfall$recist_category %in% c("CR", "PR", "SD", "PD"),
                            na.rm = TRUE)

          # Warning #6: Small Sample Size
          if (n_patients > 0 && n_patients < 10) {
            private$.addNotice(
              type = "STRONG_WARNING",
              title = .("Very small sample"),
              content = sprintf(
                .("Only n=%d evaluable patients: a single patient changes each rate by %.0f percentage points and the confidence intervals are very wide. Treat the rates as descriptive."),
                n_patients, 100 / n_patients)
            )
          } else if (n_patients > 0 && n_patients < 20) {
            # (n = 0 is reported once, as NO EVALUABLE PATIENTS.)
            private$.addNotice(
              type = "WARNING",
              title = .("Small sample"),
              content = sprintf(
                .("n=%d evaluable patients: the confidence intervals for ORR and DCR are wide. Interpret the rates with their intervals."),
                n_patients)
            )
          }

          # Warning #7: extreme growth, for RAW input only. Percentage input is
          # checked on the source values during validation, and shrinkage below
          # -100% has its own capping notice; the shrinkage branch here could
          # never fire, because the values are already capped (R89).
          if ("response" %in% names(processed_data$waterfall) &&
              identical(self$options$inputType, "raw")) {
            n_growth <- sum(processed_data$waterfall$response > 200, na.rm = TRUE)
            if (n_growth > 0) {
              private$.addNotice(
                type = "WARNING",
                title = .("Extreme values detected"),
                content = paste(
                  sprintf(.("%d patient(s) with tumor growth >200%% (verify data accuracy)."), n_growth),
                  .("Possible causes: (1) Data entry errors; (2) Multi-lesion summation issues; (3) New lesions added during followup; (4) Measurement variability. Verify raw data before interpreting results. Extreme values can distort plot scaling and statistical summaries.")))
            }
          }
        }

        processed_data$n_supplied <- n_supplied
        return(processed_data)
      },



      # Generate tables and results ----
      .generateTablesAndResults = function(processed_data) {
        # Use RAW variable names as data-frame keys (jamovi delivers self$data with
        # original names; make.names()-escaping breaks lookups for names with spaces).
        safe_patientID <- private$.processedName(self$options$patientID)
        safe_responseVar <- private$.processedName(self$options$responseVar)
        safe_timeVar <- private$.processedName(self$options$timeVar)
        safe_groupVar <- private$.processedName(self$options$groupVar)

        # Extract data
        df_waterfall <- processed_data$waterfall


        ## Calculate metrics ----
        private$.checkpoint()  # Checkpoint before metrics calculation
        metrics <- private$.calculateMetrics(processed_data$waterfall)
        

        
        
        ## Populate tables ----
        # 1. Response Summary Table
        table <- self$results$summaryTable



        ## Update results tables ----
        private$.checkpoint()  # Checkpoint before summary table population
        if ((is.null(metrics$n_unknown) || metrics$n_unknown == 0) &&
            "recist_Unknown" %in% self$results$summaryTable$rowKeys) {
          .deleteTableRows(self$results$summaryTable)
          self$results$summaryTable$setNote("unknown", NULL)
        }
        # The four category rows are created in .init() (fixed row set); fill
        # them with setRow so the table does not restructure on every run. The
        # rowKeys fallback covers a run without a prior init cycle.
        for(i in seq_len(nrow(metrics$summary))) {
          row_key <- sprintf("recist_%s", metrics$summary$category[i])
          percent_value <- metrics$summary$percent[i]
          percent_display <- if (!is.na(percent_value)) percent_value else NA_real_

          values <- list(
            category = metrics$summary$category[i],
            n = metrics$summary$n[i],
            percent = percent_display
          )
          if (row_key %in% self$results$summaryTable$rowKeys)
            self$results$summaryTable$setRow(rowKey = row_key, values = private$.tableValues(values))
          else
            self$results$summaryTable$addRow(rowKey = row_key, values = private$.tableValues(values))
        }

        # Patients excluded before the waterfall (no usable value or baseline)
        # are in no row; say how many, so the rows reconcile with the cohort
        # (release review WF-4).
        n_excl <- (processed_data$n_supplied %||% 0) - nrow(processed_data$waterfall)
        self$results$summaryTable$setNote("excluded", if (n_excl > 0)
          sprintf(.("%d further patient(s) could not be analyzed (no usable value or baseline) and are in no row of this table; the notices name them."), n_excl)
          else NULL)

        # Patients in the waterfall but not evaluable (all-missing responses,
        # negative measurements, baseline-only follow-up) used to vanish from
        # this table entirely, so its n never reconciled with the cohort.
        if (!is.null(metrics$n_unknown) && metrics$n_unknown > 0) {
          unknown_values <- list(
            category = .("Unknown / not evaluable"),
            n = metrics$n_unknown,
            percent = NA_real_
          )
          # rows-in-run: summaryTable the "Unknown / not evaluable" row appears only when the data hold a
          #   patient who cannot be classified; the four response categories are laid out in .init().
          # addRow() on a re-run would append a second copy.
          if ("recist_Unknown" %in% self$results$summaryTable$rowKeys)
            self$results$summaryTable$setRow(rowKey = "recist_Unknown", values = private$.tableValues(unknown_values))
          else
            self$results$summaryTable$addRow(rowKey = "recist_Unknown", values = private$.tableValues(unknown_values))
          self$results$summaryTable$setNote("unknown",
            .("Percentages and primary rates use evaluable patients (CR/PR/SD/PD). The all-patient ORR and DCR rows count excluded and non-evaluable patients as having neither response nor disease control. See the notices for exclusions."))
        }



            self$results$summaryTable$addFootnote(
              rowNo = 1,
              col = "category",
              .("CR means a 100% decrease in measured burden here. RECIST v1.1 can classify a complete response with a nonzero sum when residual target lymph nodes have short axes below 10 mm. Review nodal disease separately.")
            )

            self$results$summaryTable$addFootnote(
              rowNo = 2,
              col = "category",
              .("PR: best change of -30% or less, above -100%.")
            )

            self$results$summaryTable$addFootnote(
              rowNo = 3,
              col = "category",
              if (private$.absRuleApplied())
                .("SD: best change above -30%, and below +20% or +20% or more with an increase under 5 mm; no minimum duration is required.")
              else
                .("SD: best change above -30% and below +20%; no minimum duration is required.")
            )

            self$results$summaryTable$addFootnote(
              rowNo = 4,
              col = "category",
              if (identical(self$options$inputType, "raw") &&
                  (self$options$measurementUnit %||% "unspecified") %in% c("mm", "cm"))
                .("PD: best change of +20% or more from baseline and an increase of at least 5 mm (no new-lesion assessment).")
              else
                .("PD: best change of +20% or more from baseline; the 5 mm absolute rule and new-lesion assessment are not applied.")
            )


        # rows-in-run: clinicalMetrics the two all-patient rates appear only when the data hold a patient
        #   who was excluded or not evaluable; every other row is laid out in .init().
        n_supplied <- processed_data$n_supplied %||% metrics$n
        metric_labels <- private$.layoutMetrics(if (!is.na(metrics$ORR) && n_supplied > metrics$n) n_supplied)
        add_metric_row <- function(key, value) self$results$clinicalMetrics$setRow(rowKey = key,
          values = list(metric = metric_labels[[key]], value = value))
        blank_metric <- function(key, note) .blankRow(self$results$clinicalMetrics, key,
          list(metric = metric_labels[[key]]), "metric", note)

        # Add Evaluable Patients (metrics$n excludes Unknown/NA-response patients,
        # so label it as evaluable-n to avoid confusion with the full cohort size
        # used elsewhere in CIs/summaries).
        add_metric_row("evaluable", as.character(metrics$n))

        # Rates with their exact (Clopper-Pearson) 95% CI. The value cells used to
        # carry a verdict ("Excellent disease control", "Promising activity")
        # graded on the point estimate alone; the interval is what a reader needs
        # to judge a rate, and the benchmark depends on the tumour and setting.
        rate_with_ci <- function(k, n, rate) {
          ci <- tryCatch(stats::binom.test(k, n)$conf.int * 100, error = function(e) c(NA, NA))
          if (any(is.na(ci))) sprintf("%.1f%%", rate)
          else sprintf(.("%.1f%% (95%% CI %.1f-%.1f%%)"), rate, ci[1], ci[2])
        }
        n_resp <- sum(metrics$summary$n[metrics$summary$category %in% c("CR", "PR")])
        n_ctrl <- sum(metrics$summary$n[metrics$summary$category %in% c("CR", "PR", "SD")])

        no_evaluable <- .("Not estimated: no patient is evaluable for response.")
        if (!is.na(metrics$ORR)) add_metric_row("orr", rate_with_ci(n_resp, metrics$n, metrics$ORR))
        else blank_metric("orr", no_evaluable)
        if (!is.na(metrics$DCR)) add_metric_row("dcr", rate_with_ci(n_ctrl, metrics$n, metrics$DCR))
        else blank_metric("dcr", no_evaluable)

        # RECIST reporting puts every patient in the denominator and counts a patient
        # who could not be assessed as a non-responder; the rates above are over
        # evaluable patients only. Shown when the two differ.
        if (!is.na(metrics$ORR) && n_supplied > metrics$n) {
          add_metric_row("orr_all", rate_with_ci(n_resp, n_supplied, n_resp / n_supplied * 100))
          add_metric_row("dcr_all", rate_with_ci(n_ctrl, n_supplied, n_ctrl / n_supplied * 100))
        }

        # No post-hoc ("observed") power row here, deliberately. Power computed from
        # the OBSERVED response rate is a deterministic function of the p-value
        # (Hoenig & Heisey 2001, The Abuse of Power): it restates the test result
        # instead of informing it, and reporting it as an adequacy verdict is
        # circular - a trial that happens to succeed gets called well powered and
        # one that fails gets called underpowered, at identical sample size.
        # Power belongs in a DESIGN calculation before the trial; see the
        # Group-Sequential Design & Sample Size analysis.

        # Each patient's FINAL category (after demotions and the override): the
        # time-to-event and person-time figures describe exactly these patients.
        final_categories <- data.frame(
          pid = processed_data$waterfall[[safe_patientID]],
          category = as.character(processed_data$waterfall$recist_category),
          stringsAsFactors = FALSE)

        # Time to response and duration of response ----
        tte_metrics <- NULL
        if (!is.null(self$options$timeVar) && !is.null(processed_data$spider) &&
            safe_timeVar %in% names(processed_data$spider)) {
          tte_metrics <- private$.calculateTimeToEventMetrics(
            processed_data$spider, safe_patientID, safe_timeVar, "response", final_categories)
        }

        no_timing <- .("Time to response and duration of response could not be computed; the notices give the reason.")
        if (is.null(tte_metrics)) for (key in intersect(c("ttr", "dor"), names(metric_labels)))
          blank_metric(key, no_timing)
        if (!is.null(tte_metrics)) {
          s <- tte_metrics$summary
          unit <- switch(self$options$timeUnitLabel %||% "generic",
                         days = .("days"), weeks = .("weeks"), months = .("months"),
                         years = .("years"), .("time units"))
          # A missing Kaplan-Meier limit is spelled out (it was an undefined,
          # untranslated "NR"); a not-reached median keeps its finite lower limit.
          fmt_lim <- function(x) if (is.na(x)) .("not estimable") else private$.timeText(x)
          ci_text <- sprintf(.("95%% CI %s to %s"), fmt_lim(s$km_median_lcl), fmt_lim(s$km_median_ucl))
          # No responder was assessed after their first response: every DoR is 0,
          # censored. The naive median is then unknown, not 0, for any number of
          # responders; the Kaplan-Meier wording keeps its own 2-responder rule.
          no_followup_any <- s$n_responders > 0 && !isTRUE(s$any_followup_after_response)
          no_followup <- s$n_responders >= 2 && no_followup_any
          km_text <- if (no_followup) {
            sprintf(.("not estimable (no assessment after the first response for any of the %d responders)"),
                    s$n_responders)
          } else if (!is.na(s$km_median_duration_of_response)) {
            sprintf(.("%s %s (%s, %d of %d responders progressed)"),
                    private$.timeText(s$km_median_duration_of_response), unit, ci_text,
                    s$n_duration_events, s$n_responders)
          } else if (s$n_responders >= 2 && !is.na(s$km_median_lcl)) {
            sprintf(.("not reached (95%% CI lower limit %s %s, %d of %d responders progressed)"),
                    private$.timeText(s$km_median_lcl), unit, s$n_duration_events, s$n_responders)
          } else if (s$n_responders >= 2) {
            sprintf(.("not reached (%d of %d responders progressed)"),
                    s$n_duration_events, s$n_responders)
          } else NULL

          no_responder <- if (s$n_responders_without_time > 0L)
            .("Not estimated: no responder has a known response onset.")
            else .("No patient reached a response (PR or better, <= -30%) after baseline, so time to response and duration of response are not estimable.")
          if (s$n_responders > 0 && !is.na(s$median_time_to_response)) {
            add_metric_row("ttr", sprintf(.("%s %s (n=%d responders)"),
                                          private$.timeText(s$median_time_to_response), unit, s$n_responders))
          } else blank_metric("ttr", no_responder)
          # The headline duration of response is the Kaplan-Meier median: the crude
          # median ignores responders still in response and understates DoR.
          if (!is.null(km_text)) {
            add_metric_row("dor", km_text)
          } else blank_metric("dor", if (s$n_responders == 0) no_responder
                                     else .("Not estimable with fewer than 2 responders"))

          # Dedicated TTR / DoR table
          if (isTRUE(self$options$showResponseDuration) &&
              !is.null(self$results$responseDurationTable)) {
            rdt <- self$results$responseDurationTable
            if (s$n_responders == 0) {
              rdt$setNote("none", if (s$n_responders_without_time > 0L) NULL else
                .("No patient reached a response (PR or better, <= -30%) after baseline, so time to response and duration of response are not estimable."))
              rdt$setNote("dor", NULL)
              rdt$setNote("needs_time", NULL)
              rdt$setRow(rowKey = "ttr", values = private$.tableValues(list(
                metric = .("Median time to first response (TTR)"),
                value = NaN,
                detail = "")))
              rdt$setRow(rowKey = "dor_naive", values = private$.tableValues(list(
                metric = .("Median duration of response (naive)"),
                value = NaN,
                detail = "")))
              rdt$setRow(rowKey = "dor_km", values = private$.tableValues(list(
                metric = .("Median duration of response (Kaplan-Meier)"),
                value = NaN,
                detail = "")))
            } else {
              rdt$setNote("none", NULL)
              rdt$setNote("needs_time", NULL)
              rdt$setRow(rowKey = "ttr", values = private$.tableValues(list(
                metric = .("Median time to first response (TTR)"),
                value = s$median_time_to_response,
                detail = sprintf(.("RECIST PR or better; %s; n=%d responders"), unit, s$n_responders))))
              rdt$setRow(rowKey = "dor_naive", values = private$.tableValues(list(
                metric = .("Median duration of response (naive)"),
                value = if (no_followup_any) "" else s$median_duration_of_response,
                detail = if (no_followup_any)
                  .("Not estimable: no responder has an assessment after the first response")
                else
                  sprintf(.("Ignores censoring; %s; n=%d with duration data"),
                          unit, s$n_with_duration_data))))
              rdt$setRow(rowKey = "dor_km", values = private$.tableValues(list(
                metric = .("Median duration of response (Kaplan-Meier)"),
                value = s$km_median_duration_of_response,
                detail = if (s$n_responders < 2)
                  .("Not estimable with fewer than 2 responders")
                else if (no_followup)
                  .("Not estimable: no responder has an assessment after the first response")
                else if (is.na(s$km_median_duration_of_response))
                  sprintf(.("Median not reached (only %d of %d responders progressed); %s"),
                          s$n_duration_events, s$n_responders, ci_text)
                else
                  sprintf(.("Censoring-aware; %d progression events; %s"),
                          s$n_duration_events, ci_text))))
              rdt$setNote("dor",
                sprintf(.("Time values are in %s. DoR is measured from first response to progression over the nadir (reappearance after a complete response counts as progression); responders still in response are censored at their last measured assessment. There is no death input, so deaths without progression are censored rather than counted as events, and DoR can be longer than under the standard progression-or-death definition. The Kaplan-Meier median accounts for this censoring and is the preferred summary."), unit))
            }
            if (s$n_responders_without_time > 0) {
              rdt$setNote("override",
                sprintf(.("%d responder(s) by category override have no measured response time and are not included here."),
                        s$n_responders_without_time))
            } else {
              rdt$setNote("override", NULL)
            }
          }
        } else if (isTRUE(self$options$showResponseDuration) &&
                   !is.null(self$results$responseDurationTable)) {
          rdt <- self$results$responseDurationTable
          # With a time variable the computation itself failed (its notice says why).
          rdt$setNote("needs_time", if (!is.null(self$options$timeVar) && nzchar(self$options$timeVar))
            no_timing
          else
            .("A Time Variable is required to compute time to response and duration of response."))
          rdt$setNote("none", NULL)
          rdt$setNote("dor", NULL)
          rdt$setNote("override", NULL)
          rdt$setRow(rowKey = "ttr", values = private$.tableValues(list(value = NaN, detail = "")))
          rdt$setRow(rowKey = "dor_naive", values = private$.tableValues(list(value = NaN, detail = "")))
          rdt$setRow(rowKey = "dor_km", values = private$.tableValues(list(value = NaN, detail = "")))
        }

        # Person-time ----
        # (visibility is declarative in the r.yaml: timeVar && inputType:raw)
        personTimeVisible <- !is.null(self$options$timeVar) && self$options$inputType == "raw"
        person_time_metrics <- NULL
        if (personTimeVisible) {
          private$.checkpoint()  # Checkpoint before person-time calculations
          person_time_metrics <- tryCatch({
            private$.calculatePersonTimeMetrics(
              processed_data$spider, safe_patientID, safe_timeVar, safe_responseVar,
              final_categories, tte_metrics,
              n_supplied = processed_data$n_supplied)
          }, error = function(e) {
            private$.addNotice(
              type = "WARNING",
              title = .("Person-time analysis failed"),
              content = sprintf(
                .("Person-time metrics could not be computed (%s). The rows of the Person-Time Analysis table are left blank."),
                e$message)
            )
            return(NULL)
          })
        }

        if (!is.null(person_time_metrics) && personTimeVisible) {
          response_rate_value <- person_time_metrics$summary$response_rate_per_100
          n_untimed <- tte_metrics$summary$n_responders_without_time
          if (n_untimed > 0L) {
            private$.addNotice("WARNING", .("Response onset unavailable"), sprintf(
              .("A supplied category identifies %d responder(s) without a known response onset. They count toward ORR. Time in response per 100 person-time units cannot be estimated for the cohort. Timing summaries use only responders with a known onset."),
              n_untimed))
          }
          add_metric_row("time_in_response",
                         if (!is.na(response_rate_value)) sprintf("%.2f", response_rate_value) else .("Not estimable"))

          if (!is.null(self$results$personTimeTable)) {
            private$.checkpoint()  # Checkpoint before person-time table population
            pt <- self$results$personTimeTable
            by_cat <- person_time_metrics$by_category
            for (i in seq_len(nrow(by_cat))) {
              cat_i <- as.character(by_cat$response_cat[i])
              # "Median time to best response" and the DoR are meaningless for
              # SD/PD rows; leave those blank.
              is_responder_cat <- cat_i %in% c("CR", "PR")
              pt$setRow(rowKey = i, values = private$.tableValues(list(
                category = cat_i,
                patients = by_cat$patients[i],
                # Numbers in `format: pc` columns, not text
                patient_pct = by_cat$pct_patients[i],
                person_time = private$.timeText(by_cat$person_time[i]),
                time_pct = by_cat$pct_time[i],
                median_time = if (is_responder_cat) private$.timeText(by_cat$median_time_to_response[i]) else "",
                median_duration = if (is_responder_cat) {
                  # "not reached" only when it is estimable (>= 2 measured responders)
                  if (by_cat$n_dor[i] < 2) ""
                  else if (is.na(by_cat$median_duration[i])) .("not reached")
                  else private$.timeText(by_cat$median_duration[i])
                } else ""
              )))
            }
            pt$setRow(rowKey = 5L, values = private$.tableValues(list(
              category = .("Total"),
              patients = person_time_metrics$summary$total_patients,
              patient_pct = if (person_time_metrics$summary$total_patients > 0) 1 else 0,
              person_time = private$.timeText(person_time_metrics$summary$total_person_time),
              time_pct = if (person_time_metrics$summary$total_person_time > 0) 1 else 0,
              median_time = "",
              median_duration = ""
            )))
            pt$setNote("dor",
              sprintf(.("Time values are in %s. Categories are the final response categories (same as the Response Categories table). Person-time is follow-up to the last measured assessment. The DoR column is the Kaplan-Meier median duration of response within the category."), unit))
            if (person_time_metrics$summary$n_excluded > 0) {
              pt$setNote("excluded",
                sprintf(.("%d patient(s) not evaluable for response are not included."),
                        person_time_metrics$summary$n_excluded))
            }
          }
        } else if (personTimeVisible) {
          no_person_time <- .("Not computed: no evaluable patient has the times that person-time needs.")
          blank_metric("time_in_response", no_person_time)
          pt_labels <- c("CR", "PR", "SD", "PD", .("Total"))
          for (i in 1:5)
            .blankRow(self$results$personTimeTable, i, list(category = pt_labels[i]), "category", no_person_time)
        }

        # Generate clinical summary ----
        self$results$clinicalSummary$setContent("")
        # "Analysis explanations" shows these same two canonical panels; its own
        # builder repeated their content in two more panels (R89).
        if (isTRUE(self$options$showClinicalSummary) || isTRUE(self$options$showExplanations))
          private$.generateClinicalSummary(processed_data, metrics, person_time_metrics)


        # Generate group comparison analysis ----
        private$.generateGroupComparison(processed_data)


        # Generate about analysis panel ----
        self$results$aboutAnalysis$setContent("")
        if (isTRUE(self$options$showAboutAnalysis) || isTRUE(self$options$showExplanations))
          private$.generateAboutAnalysis()

        return(list(metrics = metrics, person_time_metrics = person_time_metrics))
      },


      # Generate visualizations ----
      .generateVisualizations = function(processed_data, metrics) {
        # Use RAW variable names as data-frame keys (jamovi delivers self$data with
        # original names; make.names()-escaping breaks lookups for names with spaces).
        safe_patientID <- private$.processedName(self$options$patientID)
        safe_responseVar <- private$.processedName(self$options$responseVar)
        safe_timeVar <- private$.processedName(self$options$timeVar)
        safe_groupVar <- private$.processedName(self$options$groupVar)

        # Attach optional confirmation / ongoing annotations (issue #1 markers).
        # Baked into the waterfall data so the plot state carries them to render.
        if (!is.null(processed_data$waterfall)) {
          processed_data$waterfall <- private$.attachAnnotations(
            processed_data$waterfall, self$data, safe_patientID,
            self$options$confirmationVar, self$options$ongoingVar)
        }

        # Notices cannot be added from a renderer (they are rendered by then), so the
        # marker-shape recycling note is decided here from the attached levels.
        if (isTRUE(self$options$showWaterfallPlot) &&
            "confirm_status" %in% names(processed_data$waterfall)) {
          nlev <- length(unique(stats::na.omit(processed_data$waterfall$confirm_status)))
          if (nlev > 6) {
            private$.addNotice("INFO", .("Marker shapes reused"), sprintf(
              .("Confirmation variable has %d levels; markers reuse shapes beyond %d distinct symbols."),
              nlev, 6L))
          }
        }

        # Annotation tracks show one value per patient (the first non-missing one);
        # the renderer cannot add notices, so conflicting per-visit values are
        # reported here.
        ann_vars <- tryCatch(self$options$annotationVars, error = function(e) NULL)
        if (isTRUE(self$options$showWaterfallPlot) && length(ann_vars) > 0) {
          conflicts <- unlist(lapply(ann_vars[ann_vars %in% names(self$data)], function(v) {
            f <- private$.resolvePatientField(self$data, self$options$patientID, v, self$options$timeVar)
            if (length(f$conflicts)) sprintf("%s (%s)", v, paste(utils::head(f$conflicts, 5), collapse = ", "))
          }))
          if (length(conflicts) > 0) {
            private$.addNotice("INFO", .("Conflicting annotation values"), sprintf(
              .("Some annotation variables have more than one value for a patient across rows: %s. The track shows the first recorded value."),
              paste(conflicts, collapse = "; ")))
          }
        }

        # Plot states carry small plot-ready frames only (they are saved in the
        # .omv): the waterfall needs one row per patient, the spider plot the
        # per-visit trajectory columns. Metrics are not read by either renderer.
        w_cols <- intersect(c(safe_patientID, "response", "recist_category", "patient_group",
                              "confirm_status", "ongoing_flag"), names(processed_data$waterfall))
        waterfall_frame <- as.data.frame(processed_data$waterfall)[, w_cols, drop = FALSE]
        spider_frame <- NULL
        if (!is.null(processed_data$spider)) {
          s_cols <- intersect(c(safe_patientID, safe_timeVar, "response", "patient_group"),
                              names(processed_data$spider))
          spider_frame <- as.data.frame(processed_data$spider)[, s_cols, drop = FALSE]
        }

        n_excluded_pre <- max(0L, as.integer((processed_data$n_supplied %||% nrow(waterfall_frame)) - nrow(waterfall_frame)))
        plotData <- list(
          "data" = list(waterfall = waterfall_frame),
          options = list(
            "patientID" = safe_patientID,
            "sourcePatientID" = self$options$patientID,
            "sourceTimeVar" = self$options$timeVar,
            "response" = safe_responseVar,
            "timeVar" = safe_timeVar,
            "nExcludedPre" = n_excluded_pre,
            "sortBy" = self$options$sortBy,
            "sortDirection" = self$options$sortDirection,
            "showThresholds" = self$options$showThresholds,
            "labelOutliers" = self$options$labelOutliers,
            "colorScheme" = self$options$colorScheme,
            "colorBy" = self$options$colorBy,
            "groupVar" = safe_groupVar,
            "barWidth" = self$options$barWidth,
            "barAlpha" = self$options$barAlpha,
            "showMedian" = self$options$showMedian,
            "showCI" = self$options$showCI,
            "seed" = self$options$seed,
            "showBaseline" = self$options$showBaseline,
            "confirmationVar" = self$options$confirmationVar,
            "ongoingVar" = self$options$ongoingVar,
            "minResponseForLabel" = self$options$minResponseForLabel,
            "spiderColorBy" = self$options$spiderColorBy,
            "spiderColorScheme" = self$options$spiderColorScheme,
            "timeUnitLabel" = self$options$timeUnitLabel,
            # tryCatch guards the window before jmvtools::prepare() regenerates the
            # header: jmvcore errors on an option the compiled .h.R does not carry.
            "annotationVars" = tryCatch(self$options$annotationVars,
                                       error = function(e) NULL),
            "showCategoryLabels" = tryCatch(self$options$showCategoryLabels,
                                            error = function(e) FALSE),
            "showSpiderLabels" = tryCatch(self$options$showSpiderLabels,
                                          error = function(e) FALSE)
          )
        )

        # Add checkpoint for performance monitoring
        private$.checkpoint()

        # The bootstrap median CI needs enough patients to be meaningful; the
        # renderer used to say so only via message(), which jamovi never shows.
        if (isTRUE(self$options$showCI) && isTRUE(self$options$showWaterfallPlot) &&
            !is.null(processed_data$waterfall)) {
          # Bars drawn = measured AND evaluable (a supplied NE has no bar).
          n_ci <- sum(!is.na(processed_data$waterfall$response) &
                        as.character(processed_data$waterfall$recist_category) != "Unknown")
          if (n_ci < 10) {
            # Same quantity the renderer tests (evaluable patients), so the notice
            # cannot promise an interval the plot then leaves out.
            private$.addNotice(
              type = "WARNING",
              title = .("Median CI not drawn"),
              content = sprintf(
                .("The bootstrap confidence interval for the median response requires at least 10 evaluable patients; only %d are available, so no CI annotation is drawn on the waterfall plot."),
                n_ci)
            )
          } else if (n_ci < 20) {
            private$.addNotice(
              type = "INFO",
              title = .("Bootstrap CI stability"),
              content = sprintf(
                .("The bootstrap confidence interval for the median response is computed from %d evaluable patients; below 20 it can be unstable, so interpret it with caution."),
                n_ci)
            )
          }
        }

        # Initialize waterfall plot if visible
        if (isTRUE(self$options$showWaterfallPlot)) {
          self$results$waterfallplot$setState(plotData)
        }

        # Initialize spider plot with validation
        if (isTRUE(self$options$showSpiderPlot) && !is.null(self$options$timeVar)) {
          # Validate spider plot requirements
          if (self$options$inputType == "percentage") {
            private$.addNotice(
              type = "INFO",
              title = .("Spider plot with percentage data"),
              content = .("With percentage input the spider plot connects the pre-calculated percent changes at each visit. If you have raw per-visit measurements, the raw input type gives trajectories computed against the time = 0 baseline.")
            )
          }

          plotData$timeVar <- safe_timeVar
          plotData$data <- list(spider = spider_frame)
          self$results$spiderplot$setState(plotData)
        }
      },


      # Generate reports and supplementary content ----
      .generateReportsAndContent = function(processed_data, metrics, person_time_metrics) {
        # Use RAW variable names as data-frame keys (jamovi delivers self$data with
        # original names; make.names()-escaping breaks lookups for names with spaces).
        safe_patientID <- private$.processedName(self$options$patientID)
        safe_responseVar <- private$.processedName(self$options$responseVar)
        safe_timeVar <- private$.processedName(self$options$timeVar)
        safe_groupVar <- private$.processedName(self$options$groupVar)

        # Generate enhanced clinical metrics with confidence intervals ----
        private$.wideIntervalNotice(processed_data, metrics)
        if (isTRUE(self$options$showConfidenceIntervals)) {
          private$.generateEnhancedClinicalMetrics(processed_data, metrics)
        }

        # Generate copy-ready report ----
        if (isTRUE(self$options$generateCopyReadyReport)) {
          private$.generateCopyReadyReport(processed_data, metrics, person_time_metrics)
        }

        # Show clinical significance assessment ----
        if (isTRUE(self$options$showClinicalSignificance)) {
          # metrics$n is the evaluable count every rate on that panel uses;
          # nrow(waterfall) also counted Unknown patients.
          private$.generateClinicalSignificance(metrics, metrics$n)
          private$.generateClinicalGlossary()
        }

        ## Add response category to data ----
        if (isTRUE(self$options$addResponseCategory) &&
            self$results$addResponseCategory$isNotFilled() &&
            !is.null(processed_data$waterfall) &&
            safe_patientID %in% names(processed_data$waterfall)) {

          # Map each source row back to its patient's category BY PATIENT ID.
          #
          # The previous no-timeVar branch used rownames(processed_data$waterfall)
          # as dataset row numbers. That frame is a dplyr tibble (so its rownames
          # are always "1".."k", never the source row numbers) and it has been
          # collapsed to one row per patient and re-sorted into patient-ID order.
          # jmvcore ships those values to the literal dataset rows, so every
          # patient's exported category was written against the wrong patient --
          # silent, unflagged corruption of a column users then analyse further.
          cats <- processed_data$waterfall %>%
            dplyr::select(!!rlang::sym(safe_patientID), recist_category) %>%
            dplyr::distinct()

          idx <- match(self$data[[self$options$patientID]], cats[[safe_patientID]])
          values <- cats$recist_category[idx]
          # Keep the full level set even when a category is absent, so the
          # exported column is a stable factor rather than one whose levels
          # depend on which categories happen to occur.
          values <- factor(as.character(values),
                           levels = levels(cats$recist_category))

          row_nums <- suppressWarnings(as.integer(rownames(self$data)))
          if (anyNA(row_nums)) row_nums <- seq_len(nrow(self$data))
          self$results$addResponseCategory$setRowNums(row_nums)
          self$results$addResponseCategory$setValues(values)
        }
      },


      # Populate fixed table structure. Rows whose set is known up front belong
      # here (library-review gate): the table skeleton is stable and .run()
      # fills values with setRow, so nothing visibly restructures each cycle.
      .init = function() {
        if (self$results$summaryTable$rowCount == 0) {
          for (cat in c("CR", "PR", "SD", "PD"))
            self$results$summaryTable$addRow(
              rowKey = sprintf("recist_%s", cat),
              values = private$.tableValues(list(category = cat)))
        }
        if (self$results$enhancedClinicalMetrics$rowCount == 0) {
          self$results$enhancedClinicalMetrics$addRow(rowKey = 1, values = private$.tableValues(list()))
          self$results$enhancedClinicalMetrics$addRow(rowKey = 2, values = private$.tableValues(list()))
        }
        if (self$results$responseDurationTable$rowCount == 0) {
          self$results$responseDurationTable$addRow(
            rowKey = "ttr",
            values = private$.tableValues(list(metric = .("Median time to first response (TTR)"))))
          self$results$responseDurationTable$addRow(
            rowKey = "dor_naive",
            values = private$.tableValues(list(metric = .("Median duration of response (naive)"))))
          self$results$responseDurationTable$addRow(
            rowKey = "dor_km",
            values = private$.tableValues(list(metric = .("Median duration of response (Kaplan-Meier)"))))
        }
        private$.layoutOptionRows()
      },

      # Labels of the clinical-metric rows, in row order. `n_all` adds the two all-patient rates.
      .metricLabels = function(n_all = NULL) {
        o <- self$options
        if (is.null(o$patientID) || is.null(o$responseVar)) return(character(0))
        c(evaluable = .("Evaluable Patients"),
          orr = .("Objective Response Rate (CR+PR)"),
          dcr = .("Disease Control Rate (CR+PR+SD)"),
          if (!is.null(n_all)) c(
            orr_all = sprintf(.("Objective Response Rate, all %d patients (not evaluable counted as non-responders)"), n_all),
            dcr_all = sprintf(.("Disease Control Rate, all %d patients (not evaluable counted as without disease control)"), n_all)),
          if (!is.null(o$timeVar)) c(
            ttr = .("Median Time to First Response"),
            dor = .("Median duration of response (Kaplan-Meier)")),
          if (!is.null(o$timeVar) && o$inputType == "raw") c(
            time_in_response = .("Time in response per 100 person-time units (DoR-based, exploratory)")))
      },

      .layoutMetrics = function(n_all = NULL) {
        labels <- private$.metricLabels(n_all)
        .layoutRows(self$results$clinicalMetrics, names(labels),
                    lapply(unname(labels), function(x) list(metric = x)))
        labels
      },

      # Rows that follow from the options or the levels of the group variable are laid out by .init() and filled
      # by .run(). A text group variable has no levels before the data are read, so .run() adds its groups.
      .layoutOptionRows = function() {
        o <- self$options
        private$.layoutMetrics()
        if (is.null(o$patientID) || is.null(o$responseVar)) return()
        if (!is.null(o$timeVar) && o$inputType == "raw")
          .layoutRows(self$results$personTimeTable, 1:5,
                      lapply(c("CR", "PR", "SD", "PD", .("Total")), function(x) list(category = x)))
        if (is.null(o$groupVar)) return()
        groups <- levels(self$data[[o$groupVar]])
        groups <- groups[trimws(groups) != ""]
        if (length(groups) <= 200)
          .layoutRows(self$results$groupComparisonTable, groups,
                      lapply(.rocLabel(groups, note = FALSE), function(x) list(group = x)))
        .layoutRows(self$results$groupComparisonTest, 1:2, lapply(private$.testLabels(), function(x) list(comparison = x)))
      },

      .testLabels = function() c(.("Objective Response Rate (ORR)"), .("Disease Control Rate (DCR)")),

      # Rows of the group comparison that have nothing to report, with the reason.
      .blankGroupRows = function(filled, note) {
        table <- self$results$groupComparisonTable
        for (k in setdiff(unlist(table$rowKeys), filled))
          .blankRow(table, k, list(group = .rocLabel(k, note = FALSE)), "group", note)
      },
      .blankTestRow = function(k, note)
        .blankRow(self$results$groupComparisonTest, k, list(comparison = private$.testLabels()[k]), "comparison", note),

      # Refactored run method ----
      .run = function() {
        private$.columnMap <- NULL

        # Reset accumulated notices at the start of every run. jamovi reuses the
        # analysis R6 instance across re-runs within a session, so without this
        # reset .addNotice() would append to the prior run's list and .renderNotices()
        # would emit each notice 2x, 3x, ... on successive runs.
        private$.noticeList <- list()
        private$.nCapped <- 0L
        private$.nOverridden <- 0L
        private$.multiNoTime <- FALSE
        private$.cappedIds <- NULL

        # Step 1: Initialize analysis and show guidance
        private$.initializeAnalysis()

        # Steps 2 and 3: Validate inputs and data, process and analyze data
        # Every reject() comes before the first write, so a refused run leaves the previous results for jamovi
        # to grey. A refusal writes only to the setup panels (guided mode, welcome text).
        configured <- private$.validateInputsAndData()
        if (configured) processed_data <- private$.processAndAnalyzeData()

        # From here on, render whatever notices accumulated however this run ends
        # (early return or crash). jamovi shows the message of a refused run itself.
        on.exit(private$.renderNotices(), add = TRUE)

        # jamovi reuses this instance, and Table$addRow() never checks for an
        # existing rowKey, so a re-run that does not trip clearWith doubled
        # every row in the addRow-populated tables. Clear them here, once;
        # summaryTable, enhancedClinicalMetrics and responseDurationTable keep their .init() skeleton
        # and are filled with setRow.
        for (tbl in c("clinicalMetrics", "personTimeTable",
                      "groupComparisonTable", "groupComparisonTest")) {
          .deleteTableRows(self$results[[tbl]])
        }
        private$.layoutOptionRows()

        if (!configured || is.null(processed_data)) {
          return()
        }

        # Step 4: Generate tables and calculate results
        results <- private$.generateTablesAndResults(processed_data)
        if (is.null(results)) {
          return()
        }

        # Step 5: Generate visualizations
        private$.generateVisualizations(processed_data, results$metrics)
        

        # Step 6: Generate reports and supplementary content
        private$.generateReportsAndContent(processed_data, results$metrics, results$person_time_metrics)


        # (Notices render via the on.exit() registered in .run().)

      },



      # Waterfall plot ----
      .waterfallplot = function(imageWaterfall, ggtheme, theme, ...) {
        if (!self$options$showWaterfallPlot) return(FALSE)

        private$.checkpoint()  # Checkpoint before plot generation

        # Renderers run on resize and on .omv reload before .run() has set any
        # state; guard BEFORE any read and return FALSE (clean empty panel).
        plotData <- imageWaterfall$state
        if (is.null(plotData) || is.null(plotData$data) || is.null(plotData$data$waterfall))
          return(FALSE)
        options <- plotData$options

        df <- plotData$data$waterfall

        # Sort data
        if (plotData$options$sortBy == "response") {
          # conventional oncology waterfall: worst (highest) on left, best (lowest) on right
          decreasing <- !identical(plotData$options$sortDirection, "reverse")
          df <- df[order(df$response, decreasing = decreasing, na.last = TRUE),]
        } else if (plotData$options$sortBy == "id") {
          # Natural order (PT2 before PT10), not lexicographic.
          ids <- df[[plotData$options$patientID]]
          if (is.numeric(ids)) {
            # as.character(100000) is "1e+05": order numbers by value
            df <- df[order(ids, na.last = TRUE),]
          } else {
            ids_chr <- as.character(ids)
            id_num <- suppressWarnings(as.numeric(sub("^\\D*(\\d+).*$", "\\1", ids_chr)))
            df <- df[order(sub("\\d.*$", "", ids_chr), id_num, ids_chr, na.last = TRUE),]
          }
        }

        # A not-evaluable patient has no bar. Kept in the frame, each took an
        # empty, unlabelled slot beside the complete responses (R72); drop them
        # before the x positions are assigned and say so in the caption.
        # A patient with a supplied category but no measured change is evaluable
        # (in the rates) and still has no bar: captioned separately.
        # A patient made not evaluable by a supplied NE keeps a measured value;
        # it is dropped too, so it is neither a bar nor part of the median.
        na_resp <- is.na(df$response)
        cat_chr <- if ("recist_category" %in% names(df)) as.character(df$recist_category) else rep(NA_character_, nrow(df))
        unk <- !is.na(cat_chr) & cat_chr == "Unknown"
        drop_bar <- na_resp | unk
        n_excluded_pre <- as.integer(plotData$options$nExcludedPre %||% 0L)
        n_not_shown <- sum(unk | (na_resp & is.na(cat_chr))) + n_excluded_pre
        n_supplied_nobar <- sum(drop_bar) - (n_not_shown - n_excluded_pre)
        df <- df[!drop_bar, , drop = FALSE]
        if (nrow(df) == 0) return(FALSE)

        # Define colorblind-safe color schemes
        recistColors <- c(
          "CR" = "#1b9e77",  # teal - colorblind safe
          "PR" = "#7570b3",  # purple - colorblind safe
          "SD" = "#e7298a",  # magenta - colorblind safe
          "PD" = "#e66101",  # orange - colorblind safe
          "NA" = "#666666"   # gray
        )

        simpleColors <- c(
          "CR" = "#1b9e77",  # teal for positive response
          "PR" = "#1b9e77",  # same teal for positive response
          "SD" = "#666666",  # gray for stable
          "PD" = "#e66101",  # orange for progression
          "NA" = "#999999"   # lighter gray
        )

        # Okabe-Ito colorblind-safe palette
        colorblindColors <- c(
          "CR" = "#009E73",  # bluish green
          "PR" = "#56B4E9",  # sky blue
          "SD" = "#E69F00",  # orange
          "PD" = "#CC79A7",  # reddish purple
          "NA" = "#999999"   # gray
        )

        # Check if group-based coloring is requested and group variable exists
        useGroupColoring <- !is.null(plotData$options$colorBy) &&
                           plotData$options$colorBy == "group" &&
                           "patient_group" %in% names(df)

        if (useGroupColoring) {
          # Generate distinct colors for groups using reusable method
          group_levels <- private$.groupLevels(df$patient_group)
          colors <- private$.generateGroupColors(group_levels, plotData$options$colorScheme, theme)
          fill_var <- "patient_group"
          legend_name <- .("Patient Group")
        } else {
          # Use RECIST coloring based on selected scheme
          colors <- switch(plotData$options$colorScheme,
            "simple" = simpleColors,
            "colorblind" = colorblindColors,
            "recist" = recistColors,
            "jamovi" = stats::setNames(
              jmvcore::colorPalette(5, theme$palette %||% "jmv"),
              c("CR", "PR", "SD", "PD", "NA")
            ),
            recistColors  # default fallback
          )
          fill_var <- "recist_category"
          legend_name <- .("Response category")
        }

        # Create base plot using explicit internal x factor so a patientID
        # column named "df" cannot shadow the plot data frame inside aes().
        bar_levels <- as.character(seq_len(nrow(df)))
        df$.bar_x <- factor(bar_levels, levels = bar_levels)
        p <- ggplot2::ggplot(df, ggplot2::aes(
          x = .data$.bar_x,
          y = .data$response
        )) +
          ggplot2::geom_bar(
            stat = "identity",
            ggplot2::aes(fill = !!rlang::sym(fill_var)),
            width = plotData$options$barWidth,
            alpha = plotData$options$barAlpha
          ) +
          # ggtheme is a COMPLETE theme plus discrete fill/colour scales, so it
          # replaces anything added before it. It must come BEFORE the palette
          # below or the clinical RECIST colours are silently discarded.
          ggtheme +
          ggplot2::scale_fill_manual(
            name = legend_name,
            values = colors,
            na.value = "#808080",
            drop = FALSE
          ) +
          ggplot2::labs(
            x = .("Patients"),
            y = .("Best change from baseline (%)")
          )

        # Add RECIST thresholds
        if (plotData$options$showThresholds) {
          p <- p +
            ggplot2::geom_hline(
              yintercept = c(private$RECIST_PR_THRESHOLD, private$RECIST_PD_THRESHOLD),
              linetype = "dashed",
              color = c("#4169E1", "#FF0000"),
              alpha = 0.5
            )
        }

        # Response category above each bar (PD / SD / PR / CR), the convention
        # in published waterfall figures: the reader gets the category without
        # having to map bar colour back to a legend.
        # Design credit: Jamovi-TrialPlots by highwindmx (LGPL),
        # https://github.com/highwindmx/Jamovi-TrialPlots
        if (isTRUE(plotData$options$showCategoryLabels) &&
            "recist_category" %in% names(df)) {
          cats <- as.character(df$recist_category)
          keep <- !is.na(cats) & cats != "Unknown"
          if (any(keep)) {
            p <- p +
              ggplot2::annotate(
                "text",
                x = which(keep),
                y = df$response[keep],
                label = cats[keep],
                vjust = ifelse(df$response[keep] >= 0, -0.6, 1.4),
                size = 3.2
              )
          }
        }

        # Add labels for large changes (inclusive threshold so setting 100 labels
        # -100% CRs; explicit data frame so a patientID column named "labels"
        # cannot shadow the outer label vector inside aes()).
        if (plotData$options$labelOutliers) {
          threshold <- plotData$options$minResponseForLabel
          keep_out <- !is.na(df$response) &
            abs(df$response) >= threshold - private$RECIST_TOL

          if (any(keep_out)) {
            cat_on <- isTRUE(plotData$options$showCategoryLabels) &&
              "recist_category" %in% names(df)
            out_df <- data.frame(
              .x = factor(which(keep_out), levels = bar_levels),
              .y = df$response[keep_out],
              .lab = sprintf("%.1f%%", df$response[keep_out]),
              stringsAsFactors = FALSE
            )
            p <- p +
              ggplot2::geom_text(
                data = out_df,
                mapping = ggplot2::aes(
                  x = .data$.x,
                  y = .data$.y,
                  label = .data$.lab
                ),
                vjust = ifelse(
                  out_df$.y >= 0,
                  if (cat_on) -1.8 else -0.5,
                  if (cat_on) 2.6 else 1.5
                ),
                size = 3,
                inherit.aes = FALSE
              )
          }
        }

        # Add median line
        if (plotData$options$showMedian) {
          med <- median(df$response, na.rm=TRUE)
          p <- p +
            ggplot2::geom_hline(
              yintercept = med,
              linetype = "dotted",
              color = "darkgray"
            ) +
            ggplot2::annotate(
              "text",
              x = nrow(df),
              y = med,
              label = sprintf(.("Median: %.1f%%"), med),
              hjust = 1,
              vjust = -0.5,
              size = 3
            )
        }

        # Add confidence interval - FIXED: Bootstrap percentile CI for median
        ci_state <- new.env(parent = emptyenv())
        if (plotData$options$showCI && sum(!is.na(df$response)) >= 10) {
          # REPLACED: t.test CI is inappropriate for skewed response data and computes CI for MEAN not MEDIAN
          # NEW: Bootstrap percentile CI for median (appropriate for skewed/ordinal data)
          tryCatch({
            # REPRODUCIBILITY: user-configurable seed for reproducible bootstrap
            # results (defaults to 123 when unset).
            # local_seed() restores the session's RNG stream when this renderer returns; set.seed() left it
            # fixed for the next analysis
            seed_val <- plotData$options$seed
            if (is.null(seed_val)) seed_val <- 123
            withr::local_seed(seed_val)

            # Resample the NON-MISSING responses only: drawing from the full
            # vector including NAs made each replicate's effective n random
            # (below n_data), subtly distorting the interval whenever Unknown
            # patients were present. (Stability guidance for small n is issued
            # as a notice at run time, where the user can actually see it.)
            # Sort before resampling so changing visual sortBy/sortDirection
            # cannot alter the bootstrap median CI for the same seed.
            boot_values <- sort(df$response[!is.na(df$response)])
            n_data <- length(boot_values)

            # Use more iterations for small samples to improve stability
            n_boot <- ifelse(n_data < 30, 2000, 1000)

            boot_medians <- replicate(n_boot, {
              median(sample(boot_values, size = n_data, replace = TRUE))
            })
            # Percentile method: 2.5th and 97.5th percentiles
            ci <- quantile(boot_medians, probs = c(0.025, 0.975), na.rm = TRUE)

            p <- p +
              ggplot2::annotate(
                "text",
                x = nrow(df),
                y = max(0, max(df$response, na.rm = TRUE)),
                label = sprintf(
                  .("95%% CI (Median): (%.1f%%, %.1f%%)"),
                  ci[1],
                  ci[2]
                ),
                hjust = 1,
                vjust = -0.5,
                size = 3
              )
            # the interval is a bootstrap: name the seed that drew it
            p <- p + ggplot2::labs(caption = .fmt(.("Random seed: {seed}"), seed = seed_val))
          }, error = function(e) {
            # No CI annotation; say so on the plot (notices are already rendered
            # by the time a renderer runs, and jamovi hides warning()).
            ci_state$failed <- TRUE
          })
        }
        if (isTRUE(ci_state$failed)) {
          p <- p + ggplot2::labs(caption = .("Bootstrap CI for the median could not be computed."))
        }
        if (n_not_shown > 0 || n_supplied_nobar > 0) {
          extra <- paste(c(
            if (n_not_shown > 0) sprintf(.("%d not-evaluable patient(s) are not shown."), n_not_shown),
            if (n_supplied_nobar > 0) sprintf(.("%d patient(s) with a supplied category but no measured change are not shown."), n_supplied_nobar)),
            collapse = " ")
          old <- p$labels$caption
          p <- p + ggplot2::labs(caption = if (is.null(old)) extra else paste(old, extra, sep = "\n"))
        }

        # Theme tweaks (ggtheme itself was applied with the base plot above).
        p <- p +
          ggplot2::theme(
            axis.text.x = ggplot2::element_blank(),
            axis.ticks.x = ggplot2::element_blank(),
            panel.grid.major.x = ggplot2::element_blank(),
            panel.grid.minor.x = ggplot2::element_blank(),
            legend.position = "right"
          )
        # Sorted by patient ID: draw the IDs, or the order cannot be read (WF-R3).
        if (identical(plotData$options$sortBy, "id")) {
          p <- p +
            ggplot2::scale_x_discrete(labels = stats::setNames(
              .patientIDLabels(df[[plotData$options$patientID]]), levels(df$.bar_x))) +
            ggplot2::theme(axis.text.x = ggplot2::element_text(
              angle = 90, hjust = 1, vjust = 0.5, size = 7))
        }




        # Issue #1: baseline reference line + confirmation/ongoing markers
        p <- private$.addBaseline(p, isTRUE(plotData$options$showBaseline))
        p <- private$.addAnnotationMarkers(p, df, plotData)

        # Stack the annotation tracks under the bars, sharing the x axis. `df` is
        # already in bar order here, so the two panels line up patient for patient.
        track <- private$.annotationTrack(df, plotData)
        if (!is.null(track)) {
            fig_caption <- p$labels$caption
            p <- p + ggplot2::labs(caption = NULL) +
                ggplot2::theme(axis.title.x = ggplot2::element_blank())
            n_tracks <- length(plotData$options$annotationVars)
            p <- patchwork::wrap_plots(
                p, track,
                ncol = 1,
                heights = c(1, min(0.5, 0.09 * n_tracks))
            )
            if (!is.null(fig_caption) && nzchar(fig_caption)) {
                p <- p + patchwork::plot_annotation(caption = fig_caption)
            }
        }

        print(p)
        TRUE
      },





      # spider plot ----
      .spiderplot = function(imagespider, ggtheme, theme, ...) {
        private$.checkpoint()  # Checkpoint before spider plot generation

        # Check conditions for showing the information message
        if (is.null(self$options$timeVar) || !self$options$showSpiderPlot) {
          # Informative placeholder. Each .() wraps one complete sentence; the
          # layout newlines live OUTSIDE the translatable strings.
          text_warning <- paste(
            .("Spider Plot Requirements and Guidelines"),
            "",
            .("This visualization requires a time variable (to draw response trajectories) and the 'Spider plot' option to be enabled."),
            "",
            .("A spider plot shows how each patient's response changes over time: each line is one patient's treatment journey, which makes response patterns and outcome types easy to see."),
            "",
            .("To generate the plot, add a time variable (such as months from baseline, starting at 0) and enable 'Spider plot' in the options panel."),
            "",
            .("Example data format:"),
            "PatientID   Time   Measurement",
            "PT1         0      50",
            "PT1         2      25",
            "PT1         4      10",
            sep = "\n"
          )

          # Create a new page
          grid::grid.newpage()

          # Create a viewport with margins for better readability
          vp <- grid::viewport(
            width = 0.9,    # Wider viewport for left-aligned text
            height = 0.9,   # Keep reasonable margins
            x = 0.5,        # Center the viewport
            y = 0.5         # Center the viewport
          )
          grid::pushViewport(vp)

          # Add the text with left alignment
          grid::grid.text(
            text_warning,
            x = 0.05,           # Move text to the left (5% margin)
            y = 0.95,           # Start from top (5% margin)
            just = c("left", "top"),  # Left align and top justify
            gp = grid::gpar(
              fontsize = 11,        # Maintain readable size
              fontface = "plain",   # Regular font
              lineheight = 1.3      # Slightly increased line spacing for readability
            )
          )

          # Reset viewport
          grid::popViewport()

          return(TRUE)
        }

        # Get plot data from state. Renderers run on resize and on .omv reload
        # before .run() has set any state; guard BEFORE any field read.
        plotData <- imagespider$state
        if (is.null(plotData) || is.null(plotData$data) || is.null(plotData$data$spider))
          return(FALSE)

        # Extract data and options
        df <- plotData$data$spider
        options <- plotData$options

        if (is.null(df) || nrow(df) == 0)
          return(FALSE)

        # Validate required variables exist
        required_vars <- c(options$timeVar, options$patientID)
        missing_vars <- required_vars[!required_vars %in% names(df)]
        if (length(missing_vars) > 0)
          return(FALSE)

        # Convert variables to numeric explicitly
        df$time <- jmvcore::toNumeric(df[[options$timeVar]])
        
        # Check if response column exists, if not create it from the response variable
        if ("response" %in% names(df)) {
          df$response <- jmvcore::toNumeric(df$response)
        } else if ("percentage_change" %in% names(df)) {
          df$response <- jmvcore::toNumeric(df$percentage_change)
        } else {
          # Fallback to the raw response column. The plotData options list packs
          # the response-variable NAME under the key "response" (there is no
          # "responseVar" key - reading it returned NULL and df[[NULL]] threw).
          df$response <- jmvcore::toNumeric(df[[options$response]])
        }

        # Remove any rows with NA values in required columns
        df <- df[complete.cases(df[c("time", "response")]), ]
        if (nrow(df) == 0)
          return(FALSE)

        # Sort data by patient and time
        # same within-visit order as the progression rule (largest value first)
        df <- df[order(df[[options$patientID]], df$time, -df$response), ]
        
        # Determine coloring method (backward compatible, defaults to response)
        spiderColorBy <- options$spiderColorBy %||% "response"
        spiderColorScheme <- options$spiderColorScheme %||% "classic"
        useGroupColoring <- spiderColorBy == "group" && "patient_group" %in% names(df)

        # Set up color variables and schemes
        if (useGroupColoring) {
          # Group-based coloring using reusable method
          group_levels <- private$.groupLevels(df$patient_group)
          line_colors <- private$.generateGroupColors(group_levels, spiderColorScheme, theme)
          point_colors <- line_colors  # Use same colors for lines and points
          
          # Create the spider plot with group coloring
          p <- ggplot2::ggplot(df) +
            # Add lines connecting points for each patient, colored by group
            ggplot2::geom_line(
              mapping = ggplot2::aes(
                x = time,
                y = response,
                group = .data[[options$patientID]],
                color = patient_group
              ),
              linewidth = 1,
              alpha = 0.7
            ) +
            # Add points at each measurement, colored by group
            ggplot2::geom_point(
              mapping = ggplot2::aes(
                x = time,
                y = response,
                fill = patient_group
              ),
              size = 3,
              shape = 21,
              color = "black",
              alpha = 0.8
            ) +
            # ggtheme carries discrete fill/colour scales, so it must precede the
            # palette below (see .waterfallplot).
            ggtheme +
            # Define colors
            ggplot2::scale_color_manual(
              name = .("Patient Group"),
              values = line_colors,
              na.value = "#808080"
            ) +
            ggplot2::scale_fill_manual(
              name = .("Patient Group"),
              values = point_colors,
              na.value = "#808080"
            )
        } else {
          # Response-based coloring (default for backward compatibility)
          # Create categorical responder variable with proper labels
          # Map the fill to an UNTRANSLATED key: the colour vector below is named
          # "Responder"/"Non-responder", so a translated value matched no colour and
          # every point turned grey with an empty legend in any other language.
          df$responder_status <- private$.spiderResponderKey(df$response)

          # Colorblind-safe responder colors
          responder_colors <- switch(spiderColorScheme,
            "classic" = c("Non-responder" = "#e66101", "Responder" = "#1b9e77"),  # orange vs teal
            "vivid" = c("Non-responder" = "#d95f02", "Responder" = "#7570b3"),  # orange vs purple
            "colorblind" = c("Non-responder" = "#CC79A7", "Responder" = "#009E73"),  # Okabe-Ito reddish purple vs bluish green
            "colorful" = c("Non-responder" = "#e66101", "Responder" = "#1b9e77"),  # same as classic for responder status
            "jamovi" = stats::setNames(
              rev(jmvcore::colorPalette(2, theme$palette %||% "jmv")),
              c("Non-responder", "Responder")
            ),
            c("Non-responder" = "#e66101", "Responder" = "#1b9e77")  # default fallback
          )

          # Create the spider plot with response coloring
          p <- ggplot2::ggplot(df) +
            # Add lines connecting points for each patient
            ggplot2::geom_line(
              mapping = ggplot2::aes(
                x = time,
                y = response,
                group = .data[[options$patientID]]
              ),
              linewidth = 1,
              color = "gray50"
            ) +
            # Add points at each measurement
            ggplot2::geom_point(
              mapping = ggplot2::aes(
                x = time,
                y = response,
                fill = responder_status
              ),
              size = 3,
              shape = 21,
              color = "black"
            ) +
            ggtheme +
            # Define colors for response categories
            ggplot2::scale_fill_manual(
              # Each POINT is coloured by that one assessment, so the legend
              # must not say "Responder": the patient's category is another
              # thing, and a baseline point is not a non-responder (R71).
              name = .("Assessment change from baseline"),
              values = responder_colors,
              breaks = c("Responder", "Non-responder"),
              labels = c(.("-30% or less"), .("above -30%"))
            )
        }
        
        # Configure x-axis label based on user-selected time unit label
        x_unit_label <- switch(options$timeUnitLabel %||% "generic",
          "days"   = .("Days from Baseline"),
          "weeks"  = .("Weeks from Baseline"),
          "months" = .("Months from Baseline"),
          "years"  = .("Years from Baseline"),
          .("Time from Baseline")
        )

        # RECIST threshold lines, like their labels below, follow "Show RECIST
        # thresholds" (they were drawn unconditionally).
        if (isTRUE(options$showThresholds)) {
          p <- p +
            ggplot2::geom_hline(
              yintercept = c(private$RECIST_PR_THRESHOLD, private$RECIST_PD_THRESHOLD),
              linetype = "dashed",
              color = "gray50",
              alpha = 0.5
            )
        }
        p <- p +
          ggplot2::labs(
            x = x_unit_label,
            y = .("Change in Tumor Size (%)"),
            title = .("Spider Plot of Tumor Response")
          )

        # Label each trajectory at its last point, so an outlier line can be
        # traced back to a patient without reading a legend of 40 colours.
        # Design credit: Jamovi-TrialPlots by highwindmx (LGPL),
        # https://github.com/highwindmx/Jamovi-TrialPlots
        if (isTRUE(options$showSpiderLabels) && options$patientID %in% names(df)) {
          ends <- df[!is.na(df$time) & !is.na(df$response), , drop = FALSE]
          if (nrow(ends) > 0) {
            ends <- ends[order(ends[[options$patientID]], ends$time), ]
            last <- !duplicated(ends[[options$patientID]], fromLast = TRUE)
            ends <- ends[last, , drop = FALSE]
            lab_fn <- if (requireNamespace("ggrepel", quietly = TRUE))
              ggrepel::geom_text_repel else ggplot2::geom_text
            p <- p + lab_fn(
              data = ends,
              mapping = ggplot2::aes(x = .data$time, y = .data$response,
                                     label = .patientIDLabels(.data[[options$patientID]])),
              size = 2.8, show.legend = FALSE, inherit.aes = FALSE
            )
          }
        }

        # Theme tweaks (ggtheme itself was applied with the base plot above).
        p <- p +
          ggplot2::theme(
            legend.position = "right",
            panel.grid.minor = ggplot2::element_blank(),
            axis.text = ggplot2::element_text(size = 10),
            axis.title = ggplot2::element_text(size = 12),
            plot.title = ggplot2::element_text(size = 14, face = "bold")
          )

        # Optional annotations
        if (options$showThresholds) {
          # Add threshold annotations
          p <- p +
            ggplot2::annotate(
              "text",
              x = min(df$time),
              y = c(private$RECIST_PR_THRESHOLD, private$RECIST_PD_THRESHOLD),
              label = c(sprintf(.("%d%% from baseline"), private$RECIST_PR_THRESHOLD),
                       sprintf(.("+%d%% from baseline"), private$RECIST_PD_THRESHOLD)),
              hjust = 0,
              vjust = c(1.5, -0.5),
              size = 3,
              color = "gray50"
            ) +
            ggplot2::labs(caption = paste(strwrap(
              .("Progression is judged against each patient's nadir, not against the +20% line from baseline."),
              width = 60), collapse = "\n")) +
            ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0),
                           plot.caption.position = "plot")
        }

        # No median line on the spider plot (R73): a median per exact time value
        # joined single patients' values whenever visit days differed, and later
        # medians covered only the patients still being scanned. The waterfall
        # keeps its median.

        # Try to print the plot with error handling
        tryCatch({
          print(p)
          TRUE
        }, error = function(e) {
          # A renderer cannot add a notice, and warning() only reaches the generic
          # Analysis Notes; say it on the plot area instead.
          grid::grid.newpage()
          grid::grid.text(sprintf(.("The spider plot could not be drawn: %s"), conditionMessage(e)),
                          gp = grid::gpar(fontsize = 11))
          TRUE
        })
      }

      ,
      # Responder key for the spider plot, in untranslated labels.
      .spiderResponderKey = function(response) {
        factor(ifelse(response <= private$RECIST_PR_THRESHOLD + private$RECIST_TOL,
                      "Responder", "Non-responder"),
               levels = c("Responder", "Non-responder"))
      },

      # Generate clinical summary ----
      .generateClinicalSummary = function(processed_data, metrics, person_time_metrics = NULL) {

        # Extract key metrics. n_eval (metrics$n) is the ONE denominator used
        # for every rate and percentage in this panel - it previously mixed
        # nrow() (including Unknown patients) for the distribution with the
        # evaluable-only ORR/DCR, so the same panel contradicted itself.
        n_total <- processed_data$n_supplied %||% nrow(processed_data$waterfall)
        n_eval <- metrics$n
        n_unknown <- max(0L, as.integer(n_total - n_eval), as.integer(metrics$n_unknown %||% 0L))
        orr <- metrics$ORR
        dcr <- metrics$DCR

        # NA-safe display: with zero evaluable patients (all demoted to
        # Unknown) ORR/DCR are NA - the raw `orr >= 30` test here crashed the
        # whole run with "missing value where TRUE/FALSE needed".
        fmt_rate <- function(x) if (is.null(x) || is.na(x)) .("not estimable") else sprintf("%.1f%%", x)
        pct_of_eval <- function(k) if (n_eval > 0) k / n_eval * 100 else 0

        count_of <- function(cat) {
          n <- metrics$summary$n[metrics$summary$category == cat]
          if (length(n) == 0 || is.na(n[1])) 0L else as.integer(n[1])
        }
        cr_count <- count_of("CR")
        pr_count <- count_of("PR")
        sd_count <- count_of("SD")
        pd_count <- count_of("PD")

        # Generate natural language summary
        summary_text <- paste0(
          "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border-left: 4px solid #1b9e77; margin: 10px 0; color: inherit;'>",
          "<h4 style='color: inherit; margin-top: 0;'>", .("Treatment Response Summary"), "</h4>",

          "<p><strong>", .("Analysis Overview:"), "</strong> ",
          sprintf(.("Response analysis of %d patients (%d evaluable) using threshold-based categories adapted from RECIST v1.1; this is not a full RECIST v1.1 assessment."),
                  n_total, n_eval), "</p>",

          "<p><strong>", .("Key Findings:"), "</strong></p>",
          "<ul>",
          "<li><strong>", .("Objective Response Rate (ORR):"), "</strong> ", fmt_rate(orr), " ",
          sprintf(.("(%d of %d evaluable patients achieved complete or partial response)"), cr_count + pr_count, n_eval), "</li>",
          "<li><strong>", .("Disease Control Rate (DCR):"), "</strong> ", fmt_rate(dcr), " ",
          sprintf(.("(%d of %d evaluable patients achieved response or stable disease)"), cr_count + pr_count + sd_count, n_eval), "</li>",
          "</ul>",

          "<p><strong>", .("Response Distribution:"), "</strong></p>",
          "<ul>",
          if (cr_count > 0) paste0("<li>", sprintf(.("Complete response: n = %d (%.1f%%)"), cr_count, pct_of_eval(cr_count)), "</li>") else "",
          if (pr_count > 0) paste0("<li>", sprintf(.("Partial response: n = %d (%.1f%%)"), pr_count, pct_of_eval(pr_count)), "</li>") else "",
          if (sd_count > 0) paste0("<li>", sprintf(.("Stable disease: n = %d (%.1f%%)"), sd_count, pct_of_eval(sd_count)), "</li>") else "",
          if (pd_count > 0) paste0("<li>", sprintf(.("Progressive disease: n = %d (%.1f%%)"), pd_count, pct_of_eval(pd_count)), "</li>") else "",
          if (n_unknown > 0) paste0("<li>", sprintf(.("Unknown / not evaluable: n = %d (excluded from percentages)"), n_unknown), "</li>") else "",
          "</ul>"
        )

        # Add clinical interpretation (NA-safe, shared benchmark wording)
        interpretation <- private$.interpretORR(orr, cr_count + pr_count, n_eval)

        # Only describe the time-in-response ratio when it could be estimated.
        if (!is.null(person_time_metrics) &&
            is.finite(person_time_metrics$summary$response_rate_per_100)) {
          summary_text <- paste0(summary_text,
            "<p><em>", .("Methods note:"), " ",
            .("Person-time metrics summarize the total time patients spend in response relative to total follow-up, reported here as response time per 100 person-time units."),
            "</em></p>")
        }

        summary_text <- paste0(summary_text,
          "<p><strong>", .("Clinical Interpretation:"), "</strong> ", interpretation, "</p>",
          "</div>"
        )
        
        # Set the content
        self$results$clinicalSummary$setContent(summary_text)
      }

      ,
      # Generate about analysis panel ----
      .generateAboutAnalysis = function() {
        about_text <- paste0(
          "<div style='background-color: rgba(33, 152, 255, 0.07); padding: 15px; border: 1px solid #d1ecf1; border-radius: 5px; margin: 10px 0; color: inherit;'>",
          "<h4 style='color: inherit; margin-top: 0;'>", .("What This Analysis Does"), "</h4>",

          "<p>", .("Treatment Response: Patient-Level Burden creates waterfall and spider plots using threshold-based response categories adapted from RECIST v1.1 (not a full RECIST v1.1 assessment)."), "</p>",
          
          "<h5>", .("Visualization Types:"), "</h5>",
          "<ul>",
          "<li><strong>", .("Waterfall Plot:"), "</strong> ", .("Shows best response for each patient as vertical bars, ideal for single timepoint or best response data."), "</li>",
          "<li><strong>", .("Spider Plot:"), "</strong> ", .("Shows response trajectories over time as connected lines, requires time variable for longitudinal data."), "</li>",
          "</ul>",
          
          "<h5>", .("When to Use This Analysis:"), "</h5>",
          "<ul>",
          "<li>", .("Oncology clinical trials and treatment response studies"), "</li>",
          "<li>", .("Exploratory description of treatment activity"), "</li>",
          "<li>", .("Tumor response monitoring"), "</li>",
          "<li>", .("Biomarker correlation studies"), "</li>",
          "</ul>",
          
          "<h5>", .("Data Requirements:"), "</h5>",
          "<ul>",
          "<li><strong>", .("Patient ID:"), "</strong> ", .("Unique identifier for each patient"), "</li>",
          "<li><strong>", .("Response Data:"), "</strong> ", .("Either percentage changes from baseline or raw tumor measurements"), "</li>",
          "<li><strong>", .("Time Variable:"), "</strong> ", .("Required for raw measurements, for several rows per patient (visits), and for the spider plot (e.g., months from baseline)"), "</li>",
          "</ul>",
          
          "<h5>", .("Key Assumptions & Limitations:"), "</h5>",
          "<ul>",
          sprintf("<li>%s CR \u2264%d%%, PR \u2264%d%%, PD \u2265+%d%%</li>", .("Thresholds adapted from RECIST v1.1 (not a lesion-level assessment):"), private$RECIST_CR_THRESHOLD, private$RECIST_PR_THRESHOLD, private$RECIST_PD_THRESHOLD),
          "<li>", .("For raw measurements, baseline assumed at time = 0"), "</li>",
          "<li>", .("Waterfall plot shows each patient's best response (see the rule in the notices)"), "</li>",
          "<li>", .("Missing values are excluded from analysis"), "</li>",
          "</ul>",
          
          "<p><em>", .("Tip: Start with percentage data if available, or use raw measurements with proper time variables for automatic calculation."), "</em></p>",
          
          "</div>"
        )
        
        self$results$aboutAnalysis$setContent(about_text)
      }

      ,
      # Generate enhanced clinical metrics with confidence intervals ----
      # A precision warning for ORR and DCR. It runs whatever the optional
      # confidence-interval table shows: unticking that table used to drop the
      # only wide-CI warning (R87), and the DCR width was computed and never
      # tested (R84).
      .wideIntervalNotice = function(processed_data, metrics) {
        cats <- processed_data$waterfall$recist_category
        n <- sum(cats %in% c("CR", "PR", "SD", "PD"), na.rm = TRUE)
        if (n == 0) return(invisible(NULL))
        ci <- function(k) tryCatch(stats::binom.test(k, n)$conf.int * 100,
                                   error = function(e) c(NA_real_, NA_real_))
        rates <- list(
          list(name = .("ORR"), ci = ci(sum(cats %in% c("CR", "PR"), na.rm = TRUE))),
          list(name = .("DCR"), ci = ci(sum(cats %in% c("CR", "PR", "SD"), na.rm = TRUE))))
        parts <- character(0)
        for (r in rates) {
          w <- r$ci[2] - r$ci[1]
          if (!is.na(w) && w > 40)
            parts <- c(parts, sprintf(.("The %s 95%% CI spans %.1f percentage points (%.1f-%.1f%%)."),
                                      r$name, w, r$ci[1], r$ci[2]))
        }
        if (length(parts) > 0)
          private$.addNotice(
            type = "STRONG_WARNING",
            title = .("Very wide confidence interval"),
            content = paste(c(parts, .("The data are compatible with rates anywhere in such a range. Report the interval with the rate.")),
                            collapse = " "))
        invisible(NULL)
      },

      .generateEnhancedClinicalMetrics = function(processed_data, metrics) {
        n_responders <- sum(processed_data$waterfall$recist_category %in% c("CR", "PR"), na.rm = TRUE)
        n_dcr <- sum(processed_data$waterfall$recist_category %in% c("CR", "PR", "SD"), na.rm = TRUE)
        # Must be the SAME denominator .calculateMetrics used for the point
        # estimate. It counts only CR/PR/SD/PD, so "Unknown"/unevaluable patients
        # are excluded; nrow() includes them. With the two out of step the printed
        # rate could fall outside its own confidence interval (e.g. ORR 50.0%
        # displayed with a 95% CI of 28.8-46.8%).
        n_total <- if (!is.null(metrics$n) && metrics$n > 0) metrics$n else
          sum(processed_data$waterfall$recist_category %in% c("CR", "PR", "SD", "PD"),
              na.rm = TRUE)

        # Calculate exact binomial confidence intervals with edge case handling
        orr_ci <- tryCatch({
          if (n_total == 0) {
            c(NA_real_, NA_real_)  # no evaluable patient: no interval (0-100% read as a real CI)
          } else if (n_responders == 0) {
            # Use exact method for 0 events
            binom.test(0, n_total, conf.level = 0.95)$conf.int
          } else if (n_responders == n_total) {
            # Use exact method for 100% response
            binom.test(n_total, n_total, conf.level = 0.95)$conf.int
          } else {
            binom.test(n_responders, n_total, conf.level = 0.95)$conf.int
          }
        }, error = function(e) {
          c(NA, NA)
        })

        dcr_ci <- tryCatch({
          if (n_total == 0) {
            c(NA_real_, NA_real_)  # no evaluable patient: no interval (0-100% read as a real CI)
          } else if (n_dcr == 0) {
            # Use exact method for 0 events
            binom.test(0, n_total, conf.level = 0.95)$conf.int
          } else if (n_dcr == n_total) {
            # Use exact method for 100% disease control
            binom.test(n_total, n_total, conf.level = 0.95)$conf.int
          } else {
            binom.test(n_dcr, n_total, conf.level = 0.95)$conf.int
          }
        }, error = function(e) {
          c(NA, NA)
        })

        # Fill the two rows created in .init() (setRow when they exist, addRow
        # as fallback for a cycle without a prior init).
        ecm <- self$results$enhancedClinicalMetrics
        orr_values <- list(
          metric = .("Objective Response Rate (ORR)"),
          value = n_responders / n_total,
          ci_lower = orr_ci[1],
          ci_upper = orr_ci[2],
          interpretation = private$.interpretORR(metrics$ORR, n_responders, n_total)
        )
        dcr_values <- list(
          metric = .("Disease Control Rate (DCR)"),
          value = n_dcr / n_total,
          ci_lower = dcr_ci[1],
          ci_upper = dcr_ci[2],
          interpretation = private$.interpretDCR(metrics$DCR, n_dcr, n_total)
        )
        if (1 %in% ecm$rowKeys) ecm$setRow(rowKey = 1, values = private$.tableValues(orr_values))
        else ecm$addRow(rowKey = 1, values = private$.tableValues(orr_values))
        if (2 %in% ecm$rowKeys) ecm$setRow(rowKey = 2, values = private$.tableValues(dcr_values))
        else ecm$addRow(rowKey = 2, values = private$.tableValues(dcr_values))
      }

      ,
      # Generate copy-ready report sentences ----
      .generateCopyReadyReport = function(processed_data, metrics, person_time_metrics = NULL) {
        # With zero evaluable patients there is no rate to report; say so
        # instead of pasting "ORR was NA%" into someone's manuscript.
        if (is.null(metrics$n) || metrics$n == 0 || is.na(metrics$ORR)) {
          self$results$copyReadyReport$setContent(paste0(
            "<div style='background-color: rgba(33, 166, 255, 0.07); padding: 15px; border: 1px solid #0369a1; border-radius: 5px; margin: 10px 0; color: inherit;'>",
            "<h4 style='color: inherit; margin-top: 0;'>", .("Copy-Ready Report Sentences"), "</h4>",
            "<p>", .("No evaluable patients: response rates cannot be reported. The notices above say why patients were not evaluable."), "</p>",
            "</div>"))
          return()
        }

        # Same evaluable denominator the point estimates use, so the sentence a
        # user pastes into a manuscript cannot quote a rate and an interval that
        # were computed over different cohorts.
        n_patients <- metrics$n

        # Count responses by category
        response_counts <- processed_data$waterfall %>%
          dplyr::count(recist_category) %>%
          dplyr::mutate(percent = round(n / sum(n) * 100, 1))

        # dplyr::count() drops unobserved factor levels, so subsetting for an
        # absent category yields integer(0) -- not NULL, so `%||% 0` never fired.
        # sprintf() with a zero-length argument returns character(0), which paste0
        # silently collapses away: with no CR patients the entire "Main Results"
        # sentence rendered as an empty paragraph.
        count_for <- function(cat) {
          n <- response_counts$n[response_counts$recist_category == cat]
          if (length(n) == 0 || is.na(n[1])) 0L else as.integer(n[1])
        }
        cr_count <- count_for("CR")
        pr_count <- count_for("PR")

        n_responders <- cr_count + pr_count
        n_control <- n_responders + count_for("SD")
        exact_ci <- function(k) tryCatch(stats::binom.test(k, n_patients)$conf.int * 100,
                                         error = function(e) c(NA_real_, NA_real_))
        orr_ci <- exact_ci(n_responders)
        dcr_ci <- exact_ci(n_control)
        n_supplied <- processed_data$n_supplied %||% n_patients

        # Rates are unconfirmed, over evaluable patients only, with exact CIs for
        # both; "n = k" reads correctly for one patient and for many.
        # "Unconfirmed" describes threshold-derived categories; when every
        # evaluable category was supplied by the user it is not this text's claim.
        n_not_eval <- n_supplied - n_patients
        all_overridden <- n_patients > 0 && private$.nOverridden >= n_patients
        if (n_not_eval > 0) {
          main_template <- if (all_overridden)
            .("Of %d patients, %d were evaluable for response (%d not evaluable; reasons in the notices). The objective response rate (ORR) was %.1f%% (95%% CI %.1f-%.1f%%; complete response n = %d, partial response n = %d), and the disease control rate (DCR) was %.1f%% (95%% CI %.1f-%.1f%%).")
          else
            .("Of %d patients, %d were evaluable for response (%d not evaluable; reasons in the notices). The unconfirmed objective response rate (ORR) was %.1f%% (95%% CI %.1f-%.1f%%; complete response n = %d, partial response n = %d), and the disease control rate (DCR) was %.1f%% (95%% CI %.1f-%.1f%%).")
          main_results <- sprintf(main_template,
            n_supplied, n_patients, n_not_eval, metrics$ORR, orr_ci[1], orr_ci[2],
            cr_count, pr_count, metrics$DCR, dcr_ci[1], dcr_ci[2])
        } else {
          main_template <- if (all_overridden)
            .("All %d patients were evaluable for response. The objective response rate (ORR) was %.1f%% (95%% CI %.1f-%.1f%%; complete response n = %d, partial response n = %d), and the disease control rate (DCR) was %.1f%% (95%% CI %.1f-%.1f%%).")
          else
            .("All %d patients were evaluable for response. The unconfirmed objective response rate (ORR) was %.1f%% (95%% CI %.1f-%.1f%%; complete response n = %d, partial response n = %d), and the disease control rate (DCR) was %.1f%% (95%% CI %.1f-%.1f%%).")
          main_results <- sprintf(main_template,
            n_patients, metrics$ORR, orr_ci[1], orr_ci[2],
            cr_count, pr_count, metrics$DCR, dcr_ci[1], dcr_ci[2])
        }
        # A capped value is a complete response only where it IS the best
        # response and the final category is CR (R77): a capped scan after a
        # progression, or under a category override, is not counted as one.
        wf <- processed_data$waterfall
        pid_col <- private$.processedName(self$options$patientID)
        n_capped_cr <- if (length(private$.cappedIds) > 0 && pid_col %in% names(wf))
          sum(wf[[pid_col]] %in% private$.cappedIds &
                !is.na(wf$response) & wf$response <= -100 + private$RECIST_TOL &
                as.character(wf$recist_category) == "CR") else 0L
        if (n_capped_cr > 0) {
          main_results <- paste(main_results, sprintf(
            .("For %d patient(s) a change below -100%%, which is not possible, was capped at -100%% and counted as a complete response; check the data before reporting."),
            n_capped_cr))
        }

        # Methods as computed (R69): the first-progression window with a time
        # variable, the 5 mm rule when it ran, and categories supplied by the user.
        has_time <- !is.null(self$options$timeVar) && nzchar(self$options$timeVar)
        abs_rule <- identical(self$options$inputType, "raw") &&
          (self$options$measurementUnit %||% "unspecified") %in% c("mm", "cm")
        methods_text <- paste(c(
          if (has_time)
            .("Best response was the smallest percent change in tumor burden from baseline over the post-baseline assessments up to and including the first progression (at least 20% over the nadir, or regrowth after a complete response); later assessments were not used.")
          else if (private$.multiNoTime)
            .("Without a time variable, best response was the smallest value over all of each patient's rows, a 0% baseline row included.")
          else
            .("Best response was the smallest percent change in tumor burden from baseline over the post-baseline assessments."),
          if (abs_rule)
            .("The burden rules used disappearance for CR and a decrease of at least 30% short of disappearance for PR. PD required an increase of at least 20% and 5 mm from a positive nadir or regrowth from zero.")
          else
            .("The burden rules used disappearance for CR, a decrease of at least 30% short of disappearance for PR and an increase of at least 20% or regrowth from zero for PD. The 5 mm absolute rule was not applied."),
          if (private$.nOverridden > 0)
            sprintf(.("For %d patient(s) the category was taken from a supplied response-category variable."), private$.nOverridden),
          .("This is not a RECIST v1.1 assessment: there was no target-lesion summation and no new-lesion or non-target assessment, and threshold-derived categories were not confirmed. Response rates were computed over evaluable patients with exact (Clopper-Pearson) 95% confidence intervals.")),
          collapse = " ")

        # Generate publication-ready sentences
        report_text <- paste0(
          "<div style='background-color: rgba(33, 166, 255, 0.07); padding: 15px; border: 1px solid #0369a1; border-radius: 5px; margin: 10px 0; color: inherit;'>",
          "<h4 style='color: inherit; margin-top: 0;'>", .("Copy-Ready Report Sentences"), "</h4>",

          "<div style='background-color: rgba(138, 155, 172, 0.08); padding: 10px; border-radius: 3px; margin: 10px 0; color: inherit;'>",
          "<h5>", .("Main Results:"), "</h5>",
          "<p style='font-family: monospace; background-color: rgba(138, 155, 172, 0.06); padding: 8px; border-radius: 3px; color: inherit;'>",
          main_results,
          "</p>",
          "</div>",

          "<div style='background-color: rgba(138, 155, 172, 0.08); padding: 10px; border-radius: 3px; margin: 10px 0; color: inherit;'>",
          "<h5>", .("Methods Description:"), "</h5>",
          "<p style='font-family: monospace; background-color: rgba(138, 155, 172, 0.06); padding: 8px; border-radius: 3px; color: inherit;'>",
          methods_text,
          "</p>",
          "</div>",

          "<p><small>", .("Copy these sentences directly into your manuscript or clinical report. Modify as needed for your specific context."), "</small></p>",
          "</div>"
        )

        self$results$copyReadyReport$setContent(report_text)
      }


      ,
      # Generate group comparison analysis ----
        .tryFisherTest = function(contingency, outcome) {
            result <- tryCatch(stats::fisher.test(contingency), error = function(e) e)
            if (inherits(result, "error")) {
                message <- sprintf(
                    .("Fisher's exact test for %s could not be computed: %s. No p-value is reported. Review the group counts or combine groups only when clinically justified."),
                    outcome, gsub("[\r\n]+", " ", conditionMessage(result)))
                private$.addNotice("WARNING", .("Group comparison could not be computed"), message)
                self$results$groupComparisonTest$setNote(paste0("fisher_error_", outcome), message)
            }
            result
        },

      .generateGroupComparison = function(processed_data) {
        for (key in c("fisher_error_ORR", "fisher_error_DCR", "skipped", "multiplicity", "missing_group"))
          self$results$groupComparisonTest$setNote(key, NULL)
        for (key in c("missing_group", "denom")) self$results$groupComparisonTable$setNote(key, NULL)
        if (is.null(self$options$groupVar) || !"patient_group" %in% names(processed_data$waterfall)) {
          return()
        }

        # EVALUABLE patients only, matching the overall ORR/DCR denominator.
        # Counting all rows put Unknown patients in the per-group denominators
        # (and the Fisher tests scored them as non-responders), so the group
        # rates could not reconcile with the headline rate.
        df <- processed_data$waterfall
        df <- df[!is.na(df$recist_category) &
                   df$recist_category %in% c("CR", "PR", "SD", "PD"), , drop = FALSE]
        # Patients without a group value cannot be compared. They showed up as an
        # "NA" group row while fisher.test() silently dropped them.
        n_missing_group <- sum(is.na(df$patient_group))
        df <- df[!is.na(df$patient_group), , drop = FALSE]
        no_group_patient <- .("Not estimated: no patient in this group is evaluable for response.")
        too_few_groups <- .("Group comparison tests need at least two groups, each with at least one evaluable patient.")
        if (nrow(df) == 0) {
          private$.blankGroupRows(character(0), no_group_patient)
          for (k in 1:2) private$.blankTestRow(k, too_few_groups)
          # Both tables are visible; empty with nothing said was the old result (R82).
          if (n_missing_group > 0) {
            msg <- sprintf(.("All %d evaluable patients have a missing value for the group variable, so no group comparison is possible."),
                           n_missing_group)
            self$results$groupComparisonTable$setNote("missing_group", msg)
            self$results$groupComparisonTest$setNote("missing_group", msg)
            private$.addNotice("WARNING", .("No group comparison"), msg)
          }
          return()
        }
        df$patient_group <- droplevels(factor(df$patient_group))
        if (n_missing_group > 0) {
          missing_note <- sprintf(
            .("%d patient(s) with a missing group value are excluded from the group comparison."),
            n_missing_group)
          self$results$groupComparisonTable$setNote("missing_group", missing_note)
          self$results$groupComparisonTest$setNote("missing_group", missing_note)
        }

        # Calculate statistics by group
        group_stats <- df %>%
          dplyr::group_by(patient_group) %>%
          dplyr::summarise(
            n_patients = dplyr::n(),
            n_responders = sum(recist_category %in% c("CR", "PR"), na.rm = TRUE),
            n_dcr = sum(recist_category %in% c("CR", "PR", "SD"), na.rm = TRUE),
            orr = n_responders / n_patients,
            dcr = n_dcr / n_patients,
            .groups = "drop"
          )

        # Calculate confidence intervals for each group
        exact_ci <- function(k, n) tryCatch(stats::binom.test(k, n)$conf.int,
                                            error = function(e) c(NA_real_, NA_real_))

        # Populate group comparison table
        for (i in seq_len(nrow(group_stats))) {
          orr_ci <- exact_ci(group_stats$n_responders[i], group_stats$n_patients[i])
          dcr_ci <- exact_ci(group_stats$n_dcr[i], group_stats$n_patients[i])
          .fillRow(self$results$groupComparisonTable, as.character(group_stats$patient_group[i]), private$.tableValues(list(
            group = .rocLabel(group_stats$patient_group[i], note = FALSE),
            n_patients = group_stats$n_patients[i],
            orr = group_stats$orr[i],
            orr_ci_lower = orr_ci[1],
            orr_ci_upper = orr_ci[2],
            dcr = group_stats$dcr[i],
            dcr_ci_lower = dcr_ci[1],
            dcr_ci_upper = dcr_ci[2]
          )))
        }
        # A level that no evaluable patient has keeps its row.
        private$.blankGroupRows(as.character(group_stats$patient_group), no_group_patient)
        self$results$groupComparisonTable$setNote("denom",
          .("N and all rates count evaluable patients only (CR/PR/SD/PD), the same denominator as the overall ORR/DCR; patients with an unknown category are excluded."))

        # Perform statistical tests if we have 2+ groups with sufficient data
        if (nrow(group_stats) >= 2 && all(group_stats$n_patients >= 1)) {

          # Fisher's exact test for ORR comparison
          orr_contingency <- df %>%
            dplyr::mutate(
              responder = recist_category %in% c("CR", "PR")
            ) %>%
            dplyr::select(patient_group, responder) %>%
            table()

          orr_test <- if (nrow(orr_contingency) >= 2 && ncol(orr_contingency) >= 2) {
            private$.tryFisherTest(orr_contingency, "ORR")
          } else NULL

          # Fisher's exact test for DCR comparison
          dcr_contingency <- df %>%
            dplyr::mutate(
              disease_control = recist_category %in% c("CR", "PR", "SD")
            ) %>%
            dplyr::select(patient_group, disease_control) %>%
            table()

          dcr_test <- if (nrow(dcr_contingency) >= 2 && ncol(dcr_contingency) >= 2) {
            private$.tryFisherTest(dcr_contingency, "DCR")
          } else NULL

          # The odds ratio of a 2x2 table (rows = groups, columns = no/yes) is the
          # odds of the outcome in the SECOND group over the FIRST. Printed bare
          # ("OR = 0.06") it read as a large effect in either direction.
          group_levels <- levels(df$patient_group)
          # cells parse HTML: a "<5 cm" level would render blank
          lv_cell <- .rocLabel(group_levels, note = FALSE)
          or_label <- function(test) {
            if (is.null(test$estimate) || length(group_levels) != 2)
              return(.("Fisher's exact test"))
            # A zero cell makes the conditional estimate 0 or infinite; "Inf"
            # in a cell is not a number a reader can use.
            if (!is.finite(test$estimate) || test$estimate == 0 || !all(is.finite(test$conf.int)))
              return(sprintf(.("Fisher's exact test; OR (%s vs %s) not estimable: a group has no patients, or only patients, with the outcome"),
                             lv_cell[2], lv_cell[1]))
            sprintf(.("Fisher's exact test; OR (%s vs %s) = %.2f (95%% CI %.2f-%.2f)"),
                    lv_cell[2], lv_cell[1], test$estimate,
                    test$conf.int[1], test$conf.int[2])
          }

          # Both tests keep their row; one that was not run says why.
          for (k in 1:2) {
            test <- list(orr_test, dcr_test)[[k]]
            if (!inherits(test, "htest")) private$.blankTestRow(k, if (is.null(test))
              .("A Fisher's exact test was not run where every patient fell into the same class (e.g. no responders in any group), so there is no contrast to test.")
              else .("Fisher's exact test could not be computed; the notes and notices give the reason."))
          }

          if (inherits(orr_test, "htest")) {
            orr_interpretation <- if (orr_test$p.value < 0.05) {
              .("Statistically significant difference in response rates between groups")
            } else {
              .("No statistically significant difference in response rates was detected; this does not establish that the rates are equal")
            }

            self$results$groupComparisonTest$setRow(rowKey = 1L, values = private$.tableValues(list(
              comparison = .("Objective Response Rate (ORR)"),
              # fisher.test() returns an odds ratio only for a 2x2 table; with
              # 3+ groups this printed "OR = NA".
              test_statistic = or_label(orr_test),
              p_value = orr_test$p.value,
              interpretation = orr_interpretation
            )))
          }

          if (inherits(dcr_test, "htest")) {
            dcr_interpretation <- if (dcr_test$p.value < 0.05) {
              .("Statistically significant difference in disease control rates between groups")
            } else {
              .("No statistically significant difference in disease control rates was detected; this does not establish that the rates are equal")
            }

            self$results$groupComparisonTest$setRow(rowKey = 2L, values = private$.tableValues(list(
              comparison = .("Disease Control Rate (DCR)"),
              test_statistic = or_label(dcr_test),
              p_value = dcr_test$p.value,
              interpretation = dcr_interpretation
            )))
          }

          if (inherits(orr_test, "htest") && inherits(dcr_test, "htest")) {
            self$results$groupComparisonTest$setNote("multiplicity",
              .("Two Fisher's exact tests (ORR and DCR) are reported with unadjusted p-values; interpret them jointly rather than as independent evidence."))
          }

          # A skipped test used to leave a silent gap in the table.
          if (is.null(orr_test) || is.null(dcr_test)) {
            self$results$groupComparisonTest$setNote("skipped",
              .("A Fisher's exact test was not run where every patient fell into the same class (e.g. no responders in any group), so there is no contrast to test."))
          }
        } else {
          self$results$groupComparisonTest$setNote("skipped", too_few_groups)
          for (k in 1:2) private$.blankTestRow(k, too_few_groups)
        }
      }

      ,
      # Generate enhanced clinical glossary ----
      .generateClinicalGlossary = function() {
        glossary_text <- paste0(
          "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border: 1px solid #dee2e6; border-radius: 5px; margin: 10px 0; color: inherit;'>",
          "<h4 style='color: inherit; margin-top: 0;'>", .("Clinical Terms & Definitions"), "</h4>",

          "<div style='display: grid; grid-template-columns: 1fr 1fr; gap: 15px;'>",

          "<div>",
          "<h5 style='color: inherit; margin-bottom: 10px;'>", .("Response Metrics"), "</h5>",
          "<ul style='margin: 0; padding-left: 15px; line-height: 1.6;'>",
          "<li><strong>", .("ORR (Objective Response Rate - Unconfirmed):"), "</strong> ", .("Percentage of patients achieving threshold-based CR (\u2264-100%) or PR (\u2264-30%) without RECIST v1.1 confirmation requirement. May overestimate true confirmed ORR."), "</li>",
          "<li><strong>", .("DCR (Disease Control Rate - Unconfirmed):"), "</strong> ", .("Percentage achieving threshold-based response or stable disease (CR + PR + SD) without confirmation. Exploratory endpoint only."), "</li>",
          "<li><strong>", .("Best response (simplified):"), "</strong> ", paste(c(private$.bestResponseRule()[1], .("Not equivalent to RECIST v1.1 'Best Overall Response', which combines target, non-target and new-lesion assessments and, in non-randomized trials with response as the primary endpoint, requires confirmation.")), collapse = " "), "</li>",
          "<li><strong>", .("Person-Time:"), "</strong> ", .("Total time patients are followed, accounting for different follow-up durations"), "</li>",
          "</ul>",
          "</div>",

          "<div>",
          "<h5 style='color: inherit; margin-bottom: 10px;'>", .("Response Categories (Simplified Threshold-Based)"), "</h5>",
          "<ul style='margin: 0; padding-left: 15px; line-height: 1.6;'>",
          "<li><strong>", .("CR (Complete Response - Threshold):"), "</strong> ", .("\u2264-100% change from baseline (simplified criterion, NOT full RECIST CR which requires disappearance of ALL lesions including non-target)"), "</li>",
          "<li><strong>", .("PR (Partial Response - Threshold):"), "</strong> ", .("\u2264-30% change from baseline (simplified criterion, NOT full RECIST PR which requires target lesion sum calculation and no new lesions)"), "</li>",
          "<li><strong>", .("SD (Stable Disease - Threshold):"), "</strong> ", if (private$.absRuleApplied()) .("Between -30% and +20% change, or +20% or more with an increase under 5 mm (simplified criterion)") else .("Between -30% and +20% change (simplified criterion)"), "</li>",
          "<li><strong>", .("PD (Progressive Disease - Threshold):"), "</strong> ", if (private$.absRuleApplied()) .("\u2265+20% change from baseline and an increase of at least 5 mm (simplified criterion, NOT full RECIST PD which includes new lesion detection and non-target progression)") else .("\u2265+20% change from baseline (simplified criterion, NOT full RECIST PD which includes new lesion detection and non-target progression)"), "</li>",
          "</ul>",
          "</div>",

          "</div>",

          "<div style='margin-top: 15px;'>",
          "<h5 style='color: inherit; margin-bottom: 10px;'>", .("Statistical Terms"), "</h5>",
          "<ul style='margin: 0; padding-left: 15px; line-height: 1.6;'>",
          "<li><strong>", .("95% CI (Confidence Interval):"), "</strong> ", .("Range of values compatible with the observed data; over repeated studies, 95% of such intervals contain the true population parameter"), "</li>",
          "<li><strong>", .("Fisher's Exact Test:"), "</strong> ", .("Statistical test for comparing response rates between groups"), "</li>",
          "<li><strong>", .("Binomial CI:"), "</strong> ", .("Exact confidence interval for proportions (more accurate than normal approximation)"), "</li>",
          "<li><strong>", .("Waterfall Plot:"), "</strong> ", .("Bar chart showing best response for each patient, sorted by magnitude"), "</li>",
          "<li><strong>", .("Spider Plot:"), "</strong> ", .("Line graph showing individual patient response trajectories over time"), "</li>",
          "</ul>",
          "</div>",

          "<div style='margin-top: 15px; padding: 10px; background-color: rgba(33, 152, 239, 0.13); border-radius: 3px; color: inherit;'>",
          "<small><strong>", .("Clinical Context:"), "</strong> ",
          .("ORR and DCR are standard summaries in oncology studies. The threshold-based, unconfirmed versions computed here are for exploratory description, not for trial endpoints."),
          "</small>",
          "</div>",

          "</div>"
        )

        self$results$clinicalGlossary$setContent(glossary_text)
      }

      ,
      # Generate clinical significance assessment ----
      .generateClinicalSignificance = function(metrics, n_patients) {
        n_of <- function(cats) sum(metrics$summary$n[metrics$summary$category %in% cats])
        orr_interpretation <- private$.interpretORR(metrics$ORR, n_of(c("CR", "PR")), metrics$n)
        dcr_interpretation <- private$.interpretDCR(metrics$DCR, n_of(c("CR", "PR", "SD")), metrics$n)
        # NA-safe display (all patients unevaluable -> ORR/DCR are NA)
        orr_display <- if (is.na(metrics$ORR)) .("not estimable") else paste0(metrics$ORR, "%")
        dcr_display <- if (is.na(metrics$DCR)) .("not estimable") else paste0(metrics$DCR, "%")

        # Sample size adequacy assessment
        # Same bands as the SMALL SAMPLE notices (n < 10 very small, n < 20 small).
        sample_size_assessment <- if (n_patients < 10) {
          .("Very small sample (n<10): a single patient changes each rate substantially; the confidence intervals are very wide.")
        } else if (n_patients < 20) {
          .("Small sample (n<20): the confidence intervals are wide.")
        } else if (n_patients < 50) {
          .("Small sample size (n<50): Results provide preliminary evidence but should be confirmed in larger studies.")
        } else if (n_patients < 100) {
          .("Moderate sample size: Results provide reasonable evidence for preliminary conclusions.")
        } else {
          .("Adequate sample size (n>=100): confidence intervals for ORR and DCR will be comparatively narrow.")
        }

        significance_text <- paste0(
          "<div style='background-color: rgba(251, 207, 33, 0.25); padding: 15px; border-left: 4px solid #f59e0b; margin: 10px 0; color: inherit;'>",
          "<h4 style='color: inherit; margin-top: 0;'>", .("Clinical Significance Assessment"), "</h4>",

          "<h5>", .("Response Rate Interpretation:"), "</h5>",
          "<ul>",
          "<li><strong>", .("ORR"), " (", orr_display, "): </strong>", orr_interpretation, "</li>",
          "<li><strong>", .("DCR"), " (", dcr_display, "): </strong>", dcr_interpretation, "</li>",
          "</ul>",

          "<h5>", .("Sample Size Adequacy:"), "</h5>",
          "<p>", sample_size_assessment, "</p>",

          "<h5>", .("Clinical Context:"), "</h5>",
          "<ul>",
          "<li>", .("Judge the response rate against the rate expected without benefit in your tumor type and line of therapy (the null rate of your study design), using the confidence interval above, rather than against generic cut-offs."), "</li>",
          "<li>",
          if (n_patients > 0 && private$.nOverridden >= n_patients)
            .("ORR and DCR here are computed over evaluable patients using the supplied response categories.")
          else
            .("ORR and DCR here are unconfirmed, threshold-based rates over evaluable patients."),
          "</li>",
          "</ul>",

          "</div>"
        )

        self$results$clinicalSignificance$setContent(significance_text)
      }

      ,
      # Generate guided analysis steps ----
      .generateGuidedAnalysis = function(problem = NULL) {
        # Check current state and provide guidance
        has_patient_id <- !is.null(self$options$patientID)
        has_response <- !is.null(self$options$responseVar)
        has_time <- !is.null(self$options$timeVar)
        input_type <- self$options$inputType
        # Status tags: the words translate, the brackets do not.
        tag <- function(word) paste0("[", word, "]")
        tag_done <- tag(.("DONE")); tag_todo <- tag(.("TODO")); tag_info <- tag(.("Info"))
        tag_optional <- tag(.("OPTIONAL")); tag_ready <- tag(.("READY"))
        tag_stopped <- tag(.("STOPPED")); tag_waiting <- tag(.("WAITING"))

        guided_text <- paste0(
          "<div style='background-color: rgba(33, 225, 92, 0.07); padding: 15px; border: 1px solid #16a34a; border-radius: 5px; margin: 10px 0; color: inherit;'>",
          "<h4 style='color: inherit; margin-top: 0;'>", .("Guided Analysis"), "</h4>",

          "<div style='margin: 15px 0;'>",
          "<h5>", .("Step-by-Step Progress:"), "</h5>",
          "<ol style='margin-left: 20px;'>",

          # Step 1: Patient ID
          "<li style='margin: 5px 0;'>",
          if (has_patient_id) tag_done else tag_todo,
          " <strong>", .("Select Patient ID variable"), "</strong>",
          if (!has_patient_id) {
            paste0("<br><small style='color: #dc2626;'>", .("Required: Choose a variable that uniquely identifies each patient"), "</small>")
          } else {
            paste0("<br><small style='color: inherit;'>", .("Patient ID selected"), "</small>")
          },
          "</li>",

          # Step 2: Response Measurement
          "<li style='margin: 5px 0;'>",
          if (has_response) tag_done else tag_todo,
          " <strong>", .("Select Response Measurement"), "</strong>",
          if (!has_response) {
            paste0("<br><small style='color: #dc2626;'>", .("Required: Choose tumor measurements or percentage changes"), "</small>")
          } else {
            paste0("<br><small style='color: inherit;'>", .("Response measurement selected"), "</small>")
          },
          "</li>",

          # Step 3: Input Type
          "<li style='margin: 5px 0;'>",
          tag_info, " <strong>", .("Choose Input type"), "</strong>",
          "<br><small>",
          if (input_type == "percentage") {
            .("Percentage changes selected - good for most analyses")
          } else {
            .("Raw measurements selected - make sure you have a time variable")
          },
          "</small></li>",

          # Step 4: Time Variable (conditional)
          "<li style='margin: 5px 0;'>",
          if (input_type == "raw" || !is.null(self$options$timeVar)) {
            if (has_time) tag_done else tag_todo
          } else tag_optional,
          " <strong>", .("Time Variable (if used)"), "</strong>",
          if (input_type == "raw" && !has_time) {
            paste0("<br><small style='color: #dc2626;'>", .("Required for raw measurements: Select time variable with baseline = 0"), "</small>")
          } else if (has_time) {
            paste0("<br><small style='color: inherit;'>", .("Time variable selected - enables spider plots"), "</small>")
          } else {
            paste0("<br><small style='color: inherit;'>", .("Optional for percentage data"), "</small>")
          },
          "</li>",

          # Step 5: Run Analysis
          "<li style='margin: 5px 0;'>",
          if (!is.null(problem)) tag_stopped else if (has_patient_id && has_response) tag_ready else tag_waiting,
          " <strong>", .("Run Analysis"), "</strong>",
          if (!is.null(problem)) {
            paste0("<br><small style='color: inherit;'>", .("The analysis stopped:"), " ",
                   htmltools::htmlEscape(as.character(problem)), "</small>")
          } else if (has_patient_id && has_response) {
            paste0("<br><small style='color: inherit;'>", .("Ready to run! Results will appear below."), "</small>")
          } else {
            paste0("<br><small style='color: inherit;'>", .("Complete required steps above"), "</small>")
          },
          "</li>",
          "</ol>",
          "</div>",

          "<div style='background-color: rgba(33, 126, 249, 0.16); padding: 10px; border-radius: 3px; margin: 10px 0; color: inherit;'>",
          "<h5 style='margin-top: 0;'>", .("Quick Tips:"), "</h5>",
          "<ul style='margin: 5px 0; margin-left: 20px;'>",
          "<li>", .("Most studies use 'Percentage changes' format"), "</li>",
          "<li>", .("Keep 'RECIST thresholds' on to see the -30% and +20% lines on the plots"), "</li>",
          "<li>", .("Use a group variable to compare biomarker-defined cohorts"), "</li>",
          "<li>", .("Report each response rate with the confidence interval shown in Clinical Response Metrics"), "</li>",
          "</ul>",

          "</div>",

          "</div>"
        )

        self$results$guidedAnalysis$setContent(guided_text)
      }

      ,
      # Helper functions for interpretation ----
      .interpretORR = function(orr, k = NULL, n = NULL) {
        private$.interpretRate(orr, k, n,
          .("Response rates from %.1f%% to %.1f%% are compatible with these data (exact 95%% CI). There is no universal benchmark: compare them with the response rate expected in your tumor type and treatment setting."))
      },

      .interpretDCR = function(dcr, k = NULL, n = NULL) {
        private$.interpretRate(dcr, k, n,
          .("Disease control rates from %.1f%% to %.1f%% are compatible with these data (exact 95%% CI). Disease control has no conventional benchmark; interpret it against the expected course of the disease."))
      },

      # The interpretation is the confidence interval, stated in words. Grading the
      # point estimate ("Promising activity", "Excellent disease control") told
      # users the analysis had judged efficacy, which a single rate cannot do.
      .interpretRate = function(rate, k, n, template) {
        if (is.null(rate) || is.na(rate)) return(.("Not available"))
        ci <- if (!is.null(k) && !is.null(n) && isTRUE(n > 0))
          tryCatch(stats::binom.test(k, n)$conf.int * 100, error = function(e) NULL)
        if (is.null(ci)) return(.("No universal benchmark: compare the rate with the rate expected in your tumor type and treatment setting."))
        sprintf(template, ci[1], ci[2])
      }


    ), # End of private list
    public = list(
      #' @description
      #' Generate R source code for Waterfall Plot analysis
      #' @return Character string with R syntax for reproducible analysis
      asSource = function() {
          responseVar <- self$options$responseVar

          if (is.null(self$options$patientID) || is.null(responseVar))
              return('')

          # Build the argument list in option-declaration order.
          #
          # Every variable-name option (single OptionVariable or multi-variable
          # OptionVariables) is emitted as a deparse()'d string literal. deparse()
          # produces valid, fully-escaped R for names containing spaces, quotes or
          # backslashes (e.g. `Tumor Grade`); jmvcore's default sourcify would emit
          # some of these as bare, unquoted symbols and yield invalid syntax.
          # Detecting the option by CLASS (not by name) means any variable option
          # added later is escaped automatically.
          #
          # Variables are NOT re-emitted through private$.asArgs() - doing so
          # previously duplicated them in the generated syntax (the "double
          # variables" bug). All non-variable options keep jmvcore's per-option
          # sourcify so formatting stays consistent with jamovi.
          args <- character(0)
          for (option in private$.options$options) {
              if (option$name == 'data')
                  next
              if (inherits(option, 'OptionVariable') || inherits(option, 'OptionVariables')) {
                  val <- option$value
                  if (!is.null(val) && length(val) > 0)
                      args <- c(args, paste0(option$name, ' = ',
                                             paste0(deparse(val), collapse = '')))
              } else {
                  as <- private$.sourcifyOption(option)
                  if (!identical(as, ''))
                      args <- c(args, as)
              }
          }

          # Get package name dynamically
          pkg_name <- utils::packageName()
          if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

          # Build complete function call
          paste0(pkg_name, '::waterfall(\n    data = data,\n    ',
                 paste(args, collapse = ',\n    '), ')')
      }
    ) # End of public list
)
