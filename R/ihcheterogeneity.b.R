# This file is a generated template, your changes will not be overwritten

# The analysis calls jmvcore's .() on nearly every line. A submodule that ships
# only analyses without this tag (JamoviTest with waterfall + ihcheterogeneity)
# otherwise gets no jmvcore import and every .() fails at run time.
#' @import jmvcore
#' @noRd
ihcheterogeneityClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "ihcheterogeneityClass",
    inherit = ihcheterogeneityBase,
    private = list(
        # Numeric NA is serialized as NaN by this jmvcore build. At the table
        # boundary, preserve named entries but encode unavailable cells as NULL.
        .tableValues = function(values) {
            lapply(values, function(value) {
                if (is.numeric(value) && length(value) == 1L && is.na(value))
                    NULL else value
            })
        },
        # Minimum sizes, the materiality margin and the CV floor, in one place.
        .CLINICAL_CONSTANTS = list(
            # Cases for the analysis, pairs for a correlation, complete cases for
            # the ICC and the variance components.
            MIN_CASES_ANALYSIS = 5,
            # Cases per spatial compartment - the same minimum in every compartment
            # table and in the spatial plot, so they always cover the same compartments.
            MIN_CASES_COMPARTMENT = 3,
            # Paired values for a row of the sampling-bias table.
            MIN_PAIRS_BIAS = 3,
            # CV = SD / mean is unstable near zero: a Ki67 case scored (0, 1, 0) has
            # CV 173% for a one-point disagreement. Cases whose mean is below
            # CV_FLOOR_FRACTION x the CV_FLOOR_QUANTILE of all absolute values are
            # left out of CV averages - a quantile, not the maximum, so one mistyped
            # value cannot move the floor and drop a whole low-expression stratum.
            CV_FLOOR_FRACTION = 0.02,
            CV_FLOOR_QUANTILE = 0.95,
            # Cases below LOW_LEVEL_FRACTION x the same quantile are kept in the CV,
            # but when they carry more than LOW_LEVEL_SHARE of the squared-CV mass
            # the within-case CV reflects the low level, not disagreement (a Ki67
            # 0-6% study: 4 of 40 cases moved the graded CV from 21% to 49%).
            LOW_LEVEL_FRACTION = 0.10,
            LOW_LEVEL_SHARE = 0.50,
            # An ordinal score (HER2 0-3+): every measurement whole-numbered with at
            # most this many distinct values ...
            ORDINAL_MAX_VALUES = 5,
            # ... or a bounded score such as Allred (0, 2-8): at most this many
            # whole-number values, all between 0 and ORDINAL_BOUNDED_MAX. Allred
            # scores with ER-negative cases were graded INADEQUATE by the CV of
            # their codes beside a weighted kappa of 0.98.
            ORDINAL_BOUNDED_MAX_VALUES = 9,
            ORDINAL_BOUNDED_MAX = 12
        ),

        # Per-run caches, reset at the top of .run().
        .repro_stats = NULL,
        .bias_stats = NULL,
        .icc_info = NULL,
        .cv_floor = 0,
        .vc_done = FALSE,
        .vc_shares = NULL,
        .ss_done = FALSE,
        .ordinal = FALSE,
        .noticeList = list(),
        .checking = FALSE,   # TRUE while .run() validates: a refused run must not show its warnings

        # Native jmvcore::Notice banners for every message (decision of 2026-12-30); the drawn HTML panel is
        # gone. One line each, "title: content". Renderer: R/utils-native-notices.R. Guide section 13.
        .addNotice = function(type, title, content) {
            private$.noticeList <- c(private$.noticeList,
                                     list(list(type = type, title = title, content = content)))
            # Render immediately so a notice added before an early return survives.
            if (!private$.checking) private$.renderNotices()
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        # One paired comparison: x minus y, as a percentage of the mean of z - the
        # reference (z = y), or for a pair of regions without a reference the mean
        # of the two, so that swapping the regions mirrors the result.
        #
        # Never errors. A zero-variance difference vector - every case offset by
        # the same amount, routine when scores are binned to whole percentages -
        # leaves the precision of the offset unestimable: no p-value, effect size,
        # CI or limits of agreement, and it is never ruled out. (Its CI used to be
        # the point itself, which ruled out a one-bin offset on 12 binned cases.)
        #
        # `level` (optional, same length as x; NA where unknown) is the level a
        # difference may change with (proportional bias): see .levelFit().
        # `bounds = TRUE` also fits the slope on y (the reference, or the second
        # region of a pair) and on x (the region), which .analyzeSamplingBias
        # requires to agree with the slope on `level` before a difference changes
        # with the level.
        .biasRow = function(x, y, level = NULL, z = y, bounds = FALSE) {
            d <- x - y
            n <- length(d)
            md <- mean(d)
            sdd <- if (n >= 2) stats::sd(d) else NA_real_
            constant <- n >= 2 && sdd <= sqrt(.Machine$double.eps) * max(1, abs(md))
            p <- NA_real_
            ci <- c(NA_real_, NA_real_)
            g <- NA_real_
            if (!constant && n >= 2) {
                tt <- tryCatch(stats::t.test(d), error = function(e) NULL)
                if (!is.null(tt)) {
                    p <- tt$p.value
                    ci <- as.numeric(tt$conf.int)
                }
                # Hedges' g for paired data: d_z times J = 1 - 3 / (4 df - 1),
                # df = n - 1, applied at EVERY n (it used to switch off at n = 50,
                # a ~1.6% jump in the reported value).
                g <- md / sdd * (1 - 3 / (4 * n - 5))
            }
            no_spread <- is.na(sdd) || constant
            loa <- if (no_spread) c(NA_real_, NA_real_) else md + c(-1, 1) * 1.96 * sdd
            # 95% CI of each limit, approximate SE of Bland & Altman (1999):
            # SD * sqrt(1/n + 1.96^2 / (2 (n - 1))). Rows: lower limit, upper limit.
            loa_ci <- if (no_spread) matrix(NA_real_, 2, 2) else {
                half <- stats::qt(0.975, n - 1) * sdd * sqrt(1 / n + 1.96^2 / (2 * (n - 1)))
                rbind(loa[1] + c(-1, 1) * half, loa[2] + c(-1, 1) * half)
            }
            ref_mean <- mean(z)
            rel <- if (abs(ref_mean) < 1e-6) NA_real_ else md / abs(ref_mean) * 100
            # An ordinal score (HER2 0-3+) has no meaningful slope. The mean of two
            # such scores has half-steps, so the scores themselves are counted: no
            # slope when both have fewer than 5 values. (One alone is not enough: a
            # region stuck at one value against a varying reference plainly changes
            # with the level.)
            few_values <- private$.fewValues
            fit_on <- !constant && !isTRUE(private$.ordinal) && !is.null(level) && !(few_values(x) && few_values(y))
            ok <- if (fit_on) is.finite(level)
            prop <- if (fit_on) private$.levelFit(d[ok], level[ok])
            # Fit the Krouwer direction-check slopes whenever a variable is not
            # constant (>= 2 distinct values), so 2-4 distinct levels cannot
            # silently bypass the three-slope unequal-error guard.
            prop_ref <- if (fit_on && bounds) private$.levelFit(d[ok], y[ok], min_distinct = 2L)
            prop_reg <- if (fit_on && bounds) private$.levelFit(d[ok], x[ok], min_distinct = 2L)
            list(n = n, mean_diff = md, sd = sdd, ci = ci, loa = loa, loa_ci = loa_ci, p = p, g = g,
                 constant = constant, rel = rel, ref_mean = ref_mean,
                 # Moments of the ratio mean(d) / mean(z) for its Fieller interval.
                 var_z = if (n >= 2) stats::var(z) else NA_real_,
                 cov_dz = if (n >= 2) stats::cov(d, z) else NA_real_,
                 d = d, z = z,
                 prop = prop, prop_ref = prop_ref, prop_reg = prop_reg,
                 fit_d = if (fit_on) d[ok], fit_L = if (fit_on) level[ok],
                 few_x = few_values(x), few_y = few_values(y),
                 const_x = private$.isConstant(x), const_y = private$.isConstant(y))
        },

        # Fewer than 5 distinct values (to 10 significant digits): no slope.
        .fewValues = function(v) length(unique(signif(v[!is.na(v)], 10))) < 5,

        # Proportional bias: does the difference d change with the level L?
        # Bland & Altman (1995, 1999) regress d on the mean of the two measurements
        # compared, L = (x + y) / 2, in both designs. Any other level shares an error
        # with one reading and builds in a slope (regression to the mean): the
        # reference, with reference SD s, gave -s^2 / var(reference), so an unbiased
        # region "changed with the level" in 20 of 20 simulated studies at n = 1500
        # (audit 2026-10-19); the other regions' mean carried a shared site effect
        # and made unbiased regions MATERIAL (release review 2026-09-19). The pair
        # mean is free of both when the two errors are equal, but unequal error
        # variances still give a slope of (sx^2 - sy^2) / (2 var(L)) that cannot be
        # told from a real one (Dunn 2004): with a precise reference (SD 1 vs 5) an
        # unbiased core "changed with the level" in 64% of studies at n = 300
        # (release review 2026-10-19, Krouwer 2008). The slope must therefore agree
        # in direction on both measurements and on their mean (.analyzeSamplingBias):
        # error alone tilts the slope on the second measurement down and on the
        # first up, so all three agree only when the scales differ. That holds for a
        # pair of regions as for a region and the reference: a precise and a noisy
        # region "changed with the level" in 70% of studies at n = 300 when only the
        # pair-mean slope was read (review 2026-11-07). A slope only ever stops a
        # difference from being ruled out.
        # Standard errors are HC3 (heteroscedasticity-consistent, MacKinnon & White
        # 1985): IHC error grows with the level, and plain OLS errors flagged a slope
        # in 33-48% of simulated studies with none (review 2026-09-19).
        # NULL when the slope cannot be estimated: fewer than 5 cases or 5 distinct
        # levels (.biasRow also skips two measurements with fewer than 5 values),
        # counted to 10 significant digits - averages that differ only in rounding
        # residue passed as 5 levels, left a leverage of 1 and aborted the analysis.
        .levelFit = function(d, L, min_distinct = 5L) {
            n <- length(d)
            if (n < private$.CLINICAL_CONSTANTS$MIN_CASES_ANALYSIS || length(unique(signif(L, 10))) < min_distinct) return(NULL)
            # The cases with a known level can share one exact offset although the
            # row does not: the residue of sum(Lc) then passes for a slope.
            if (private$.isConstant(d)) return(NULL)
            lbar <- mean(L)
            Lc <- L - lbar
            sxx <- sum(Lc^2)
            a <- mean(d)
            b <- sum(Lc * d) / sxx
            e <- d - a - b * Lc
            # An exact linear relation (e.g. a region stored as a formula of the
            # reference or a stuck-constant region against a varying reference)
            # leaves no residual: flag exact_linear instead of returning NULL so
            # proportional bias is not silently bypassed as "ruled out".
            if (sum(e^2) <= 1e-12 * max(sum((d - a)^2), .Machine$double.eps)) {
                ends <- stats::quantile(L, c(0.05, 0.95), names = FALSE)
                dl <- ends - lbar
                if (abs(b) > 1e-12) {
                    return(list(n = n, slope = b, se = NA_real_, p = 0, df = n - 2,
                                ends = ends, fit = a + b * dl, se_fit = c(0, 0),
                                exact_linear = TRUE))
                }
                return(list(n = n, slope = 0, se = NA_real_, p = 1, df = n - 2,
                            ends = ends, fit = c(a, a), se_fit = c(0, 0),
                            exact_constant_diff = TRUE))
            }
            h <- 1 / n + Lc^2 / sxx
            if (max(h) >= 1 - 1e-8) return(NULL)
            e3 <- e / (1 - h)
            var_b <- sum(Lc^2 * e3^2) / sxx^2
            var_a <- sum(e3^2) / n^2
            cov_ab <- sum(Lc * e3^2) / (n * sxx)
            se_b <- sqrt(var_b)
            if (!is.finite(se_b)) return(NULL)
            p <- if (se_b > 0) 2 * stats::pt(-abs(b / se_b), n - 2) else if (b != 0) 0 else 1
            # Judged at the 5th and 95th percentiles of the level: a straight line
            # with a CI band that widens away from the mean is inside a margin on
            # the whole interval once it is inside at both ends.
            ends <- stats::quantile(L, c(0.05, 0.95), names = FALSE)
            dl <- ends - lbar
            list(n = n, slope = b, se = se_b, p = p, df = n - 2, ends = ends,
                 fit = a + b * dl, se_fit = sqrt(pmax(var_a + dl^2 * var_b + 2 * dl * cov_ab, 0)))
        },

        # For each end (low, high): is the 90% CI of the fitted difference beyond
        # the margin, with the slope gate passed, in every leave-one-out refit?
        .looBeyond = function(d, L, margin_abs, slope_gate) {
            keep <- c(TRUE, TRUE)
            for (i in seq_along(d)) {
                f <- private$.levelFit(d[-i], L[-i])
                if (is.null(f) || !(isTRUE(f$exact_linear) || isTRUE(f$p < slope_gate))) return(c(FALSE, FALSE))
                e <- private$.endCI(f, 0.90)
                keep <- keep & (e[, 1] > margin_abs | e[, 2] < -margin_abs)
                if (!any(keep)) break
            }
            keep
        },

        # 2 x 2 matrix of CIs of the fitted difference at the two ends (rows: low
        # end, high end), in raw units.
        .endCI = function(prop, level) {
            half <- stats::qt((1 + level) / 2, prop$df) * prop$se_fit
            cbind(prop$fit - half, prop$fit + half)
        },

        # jmvcore passes a table note through the translator again, which reads a
        # " [..]" as a translation context and drops everything from it: a region
        # called "Ki67 [core 3]" cut its note short. A no-break space before the
        # bracket keeps the text identical on screen.
        .noteSafe = function(x) private$.cellSafe(gsub(" [", "\u00a0[", x, fixed = TRUE)),

        # Table text cells are parsed as HTML by the jamovi client, which drops
        # unknown tags: a region called '<IF' rendered blank. A space after '<'
        # keeps the label readable; apply it at the cell only, never to values
        # used for matching.
        .cellSafe = function(x) gsub("<(?=[A-Za-z/!?])", "< ", x, perl = TRUE),

        # Fisher-z 95% CI for a Spearman correlation with the variance of Bonett &
        # Wright (2000), (1 + r^2 / 2) / (n - 3). The 1.06 / (n - 3) of Fieller,
        # Hartley & Pearson covered only 85-92% at r = 0.90-0.95, the range of
        # agreement studies. No interval for |r| of 1 (up to rounding).
        .spearmanCI = function(r, n) {
            if (is.na(r) || n <= 3 || abs(r) >= 1 - 1e-8) return(c(NA_real_, NA_real_))
            tanh(atanh(r) + c(-1, 1) * stats::qnorm(0.975) * sqrt((1 + r^2 / 2) / (n - 3)))
        },

        # CI of a bias row at any confidence level, as a percentage of the
        # comparison mean: the Fieller interval of the ratio mean(d) / mean(z). It
        # allows for the uncertainty in the comparison mean and its covariance with
        # the difference; dividing the CI of the difference by the sample mean did
        # not, and ruled out about twice the nominal 5% at a 20% margin. At 90% its
        # inversion is the paired ratio TOST. An identical nonzero difference
        # can still have a ratio interval because the comparison mean varies.
        # NA when the ratio residual is constant or the set is unbounded.
        .relCI = function(r, level) {
            if (is.na(r$rel) || is.na(r$sd) || r$n < 3) {
                return(structure(c(NA_real_, NA_real_), reason = "zero_mean"))
            }
            n <- r$n
            dbar <- r$mean_diff
            zbar <- r$ref_mean
            # An exact proportional offset (d_i = c * z_i in every case) has
            # zero residual variance in the ratio, leaving no estimable CI.
            if (!is.null(r$d) && !is.null(r$z) && abs(zbar) >= 1e-6) {
                ratio_resid <- r$d - (dbar / zbar) * r$z
                if (stats::sd(ratio_resid) <= sqrt(.Machine$double.eps) * max(1, abs(dbar)))
                    return(structure(c(NA_real_, NA_real_), reason = "exact_proportional"))
            }
            q2 <- stats::qt((1 + level) / 2, n - 1)^2
            a <- zbar^2 - q2 * r$var_z / n
            b <- -2 * (dbar * zbar - q2 * r$cov_dz / n)
            cc <- dbar^2 - q2 * r$sd^2 / n
            if (!is.finite(a) || a <= 0) {
                return(structure(c(NA_real_, NA_real_), reason = "zero_mean"))
            }
            root <- sqrt(max(b^2 - 4 * a * cc, 0))
            sort(sign(zbar) * c(-b - root, -b + root) / (2 * a)) * 100
        },

        # A confidence level for text: 0.9 -> "90", 1 - 0.1/3 -> "96.7".
        .levelText = function(level) {
            # Keep the usual single decimal unless it would round a finite CI to 100%.
            percent <- level * 100
            digits <- 1L
            while (percent < 100 && round(percent, digits) == 100 && digits < 15L)
                digits <- digits + 1L
            format(round(percent, digits), digits = 15, trim = TRUE)
        },

        # Relative error of ONE regional measurement, for the regions-per-case
        # advice. The per-case CV is the spread of the reference and all regions
        # together - not the error of a single region (it read 16% where a single
        # region deviated from the reference by 29%). Reference design: root-mean-
        # square relative difference region - reference; inter-regional: root-mean-
        # square within-case CV (the sample variance is unbiased, mean(s / m) is not).
        .singleMeasurementCV = function(whole_section, biopsy_data, has_reference) {
            X <- as.matrix(biopsy_data)
            storage.mode(X) <- "double"
            floor_value <- max(private$.cv_floor, 1e-6)
            if (has_reference) {
                ok <- !is.na(whole_section) & abs(whole_section) >= floor_value
                if (!any(ok)) return(NA_real_)
                rel <- (X[ok, , drop = FALSE] - whole_section[ok]) / abs(whole_section[ok])
                rel <- rel[!is.na(rel)]
                if (length(rel) < 2) return(NA_real_)
                sqrt(mean(rel^2)) * 100
            } else {
                cv2 <- apply(X, 1, function(v) {
                    v <- v[!is.na(v)]
                    if (length(v) < 2 || abs(mean(v)) < floor_value) NA_real_ else (stats::sd(v) / abs(mean(v)))^2
                })
                cv2 <- cv2[!is.na(cv2)]
                if (length(cv2) < 2) return(NA_real_)
                sqrt(mean(cv2)) * 100
            }
        },

        # Where a material difference sits: region names (variable names only, so
        # nothing translated is spliced into a sentence), whether the mean of all
        # regions is affected, and whether regional offsets point both ways.
        # Without a reference the unit is the PAIR: `pairs` names the material
        # pairs, and `culprit` the one region they implicate, when there is one.
        .materialInfo = function(rows) {
            material <- Filter(function(r) isTRUE(r$material), rows)
            paired <- any(vapply(rows, function(r) isTRUE(r$pair), logical(1)))
            regions <- Filter(function(r) !r$pooled, material)
            signs <- sign(vapply(regions, function(r) r$rel, numeric(1)))
            list(any = length(material) > 0,
                 rows = material,
                 paired = paired,
                 regions = if (!paired && length(regions) > 0)
                     paste(sprintf("'%s'", vapply(regions, function(r) r$name, "")), collapse = ", ") else "",
                 pairs = if (paired && length(material) > 0)
                     paste(vapply(material, function(r) sprintf("'%s' vs '%s'", r$name, r$comparator), ""), collapse = ", ") else "",
                 culprit = if (paired) private$.offsetRegion(rows) else NULL,
                 pooled = any(vapply(material, function(r) isTRUE(r$pooled), logical(1))),
                 opposite = !paired && length(unique(signs[signs != 0])) > 1)
        },

        # Without a reference a single region is named only when it differs
        # materially, in the same direction, from every other region while every
        # remaining pair is ruled out; otherwise the data show which pairs
        # disagree, not which region is wrong. NULL also when a planned pair could
        # not be compared.
        .offsetRegion = function(rows) {
            if (length(private$.bias_stats$skipped) > 0) return(NULL)
            pairs <- Filter(function(r) isTRUE(r$pair), rows)
            regions <- unique(c(vapply(pairs, function(r) r$name, ""), vapply(pairs, function(r) r$comparator, "")))
            if (length(regions) < 3) return(NULL)
            hits <- Filter(function(g) {
                involves <- vapply(pairs, function(r) g %in% c(r$name, r$comparator), logical(1))
                mine <- pairs[involves]
                direction <- vapply(mine, function(r) if (identical(r$name, g)) sign(r$rel) else -sign(r$rel), numeric(1))
                all(vapply(mine, function(r) isTRUE(r$material), logical(1))) &&
                    all(is.finite(direction)) && length(unique(direction)) == 1 && direction[1] != 0 &&
                    all(vapply(pairs[!involves], function(r) isTRUE(r$equivalent), logical(1)))
            }, regions)
            if (length(hits) == 1) hits else NULL
        },

        # Where the full assessment is. The panel is opt-in, and "see the Clinical
        # Assessment" led nowhere in the default view.
        .assessmentPointer = function() {
            if (isTRUE(self$options$showInterpretation)) .("See the Clinical Assessment.")
            else .("Tick Clinical interpretation under Output Options for the full assessment.")
        },

        # What the level check found, for texts that report agreement. NULL when a
        # difference that changes with the level was judged at both ends (the
        # 90% CI sentence then covers it).
        .levelCheckSentence = function(rows) {
            rows <- Filter(function(r) !is.na(r$rel), rows)
            # A difference that is the same in every case cannot change with the level.
            checked <- Filter(function(r) !is.null(r$prop) || isTRUE(r$constant), rows)
            if (length(checked) == 0)
                return(.("Whether a difference changes with the level was not assessed (too few cases or distinct values)."))
            # Comparisons left out are named, so "not detected" is never read as
            # covering them.
            # (The mean of all regions uses the regions' level, so it is unchecked
            # only when they are.)
            unchecked <- Filter(function(r) is.null(r$prop) && !isTRUE(r$constant) && !r$pooled, rows)
            skipped <- if (length(unchecked) > 0)
                sprintf(.("Not checked for a difference that changes with the level (too few cases or distinct values): %s."),
                        paste(vapply(unchecked, function(r) if (isTRUE(r$pair)) sprintf("'%s' vs '%s'", r$name, r$comparator)
                                                            else sprintf("'%s'", r$name), ""), collapse = ", "))
            if (all(vapply(checked, function(r) isTRUE(r$constant), logical(1))) ||
                any(vapply(checked, function(r) isTRUE(r$prop_shown), logical(1)))) return(skipped)
            c(.("No difference that changes with the level was detected; this does not show that there is none."), skipped)
        },

        # How the level check works in this design, for the table note and the
        # methodology panel (present tense; the report has its own past tense).
        .levelMethodText = function(has_reference) {
            if (has_reference)
                .("Slope of the difference on the mean of the two measurements (the region and the reference), with heteroscedasticity-robust (HC3) standard errors; p is unadjusted. Measurement error alone tilts a slope on the reference value downwards and a slope on the region value upwards, so a difference is treated as changing with the level only when its slope differs from zero (p below 0.05 divided by the number of comparisons) in the same direction on all three: the reference value, the region value and their mean (Krouwer 2008). Such a difference is judged at the 5th and 95th percentiles of the mean, against the margin at the comparison mean taken as fixed; it can stop a difference from being ruled out but never shows it to be material (Bland & Altman 1995, 1999).")
            else
                .("Slope of the difference on the mean of the two regions compared, with heteroscedasticity-robust (HC3) standard errors; p is unadjusted. Measurement error alone tilts a slope on the second region of a pair downwards and a slope on the first region upwards, so a difference is treated as changing with the level only when its slope differs from zero (p below 0.05 divided by the number of comparisons) in the same direction on all three: each of the two regions and their mean (Krouwer 2008). Such a difference is judged at the 5th and 95th percentiles of the mean, against the margin at the comparison mean taken as fixed; it can stop a difference from being ruled out but never shows it to be material (Bland & Altman 1999).")
        },

        .materialWhereSentence = function(info) {
            if (isTRUE(info$paired)) {
                if (!is.null(info$culprit))
                    return(sprintf(.("Region '%s' differs from every other region, and the other regions agree with one another."), info$culprit))
                return(sprintf(.("It affects the pair(s) %s."), info$pairs))
            }
            if (nzchar(info$regions) && info$pooled)
                sprintf(.("It affects region(s) %s and the mean of all regions."), info$regions)
            else if (nzchar(info$regions))
                sprintf(.("It affects region(s) %s."), info$regions)
            else
                .("It affects the mean of all regions, although no single region is materially offset on its own.")
        },

        # Names of regions not assessed (correlation or bias), for the texts.
        .unassessedText = function(metrics) {
            if (length(metrics$unassessed) == 0) return(NULL)
            sprintf(.("Not assessed (too few paired values or the same value in every case): %s."),
                    paste(sprintf("'%s'", metrics$unassessed), collapse = ", "))
        },

        # Regions (or pairs of regions) below the correlation threshold as a point
        # estimate but not shown to be below it: they stop "met".
        .pointBelowText = function(metrics, threshold) {
            pb <- metrics$point_below
            if (length(pb) == 0) return(NULL)
            sprintf(if (isTRUE(metrics$has_reference))
                        .("The correlation of region(s) %s with the reference is below the %s threshold as a point estimate, although not shown to be below it.")
                    else
                        .("The correlation of the region pair(s) %s is below the %s threshold as a point estimate, although not shown to be below it."),
                    paste(sprintf("'%s'", pb), collapse = ", "), threshold)
        },

        # The region whose limits of agreement reach furthest from zero.
        .widestLoA = function(rows) {
            regions <- Filter(function(r) !r$pooled && all(is.finite(r$loa)), rows)
            if (length(regions) == 0) return(NULL)
            regions[[which.max(vapply(regions, function(r) max(abs(r$loa)), numeric(1)))]]
        },

        # Names what the region was compared with: in the inter-regional design
        # the sentence used to say "differ from the reference", in copy-ready text
        # too, where no reference exists.
        .loaSentence = function(rows) {
            w <- private$.widestLoA(rows)
            if (is.null(w)) return(NULL)
            lo <- sprintf("%.2f", w$loa[1])
            hi <- sprintf("%.2f", w$loa[2])
            if (!isTRUE(w$pair))
                sprintf(.("The 95%% limits of agreement extending furthest from zero are %s to %s (region '%s'): an individual case can differ from the reference by about this much."), lo, hi, w$name)
            else
                sprintf(.("The 95%% limits of agreement extending furthest from zero are %s to %s (region '%s'): in an individual case this region can differ from region '%s' by about this much."), lo, hi, w$name, w$comparator)
        },

        # Thresholds in text: 15 / 2 is 7.5, not "8" (sprintf "%.0f" rounded the
        # band edges the analysis actually uses).
        .fmtNum = function(x) as.character(round(x, 2)),

        # Fewest decimals (from d0) at which every value, rounded, stays on the same
        # side of every edge (a threshold, margin or band limit), the edges rounded
        # alike: 0.8996 printed "0.900" beside "below the 0.9 threshold".
        .sideDigits = function(x, edges, d0, dmax = 10) {
            x <- x[is.finite(x)]
            for (d in d0:dmax) {
                if (all(vapply(edges, function(e) all(sign(round(x, d) - round(e, d)) == sign(x - e)), logical(1))))
                    return(d)
            }
            dmax
        },

        # A value printed beside the edge(s) it was judged against, with the
        # decimals that keep it on its true side (0.7996 is not "0.800" beside a
        # 0.80 threshold). A vector shares one precision (a CI pair).
        .fmtEdge = function(x, edges, d0) {
            sprintf("%.*f", private$.sideDigits(x, edges, d0), x)
        },

        # The fitted difference at the two ends of the level (signed), its 90% CIs
        # (rows: low end, high end), the levels and the margin, in the marker's
        # units with one precision per row: two significant digits of the margin
        # (a 3.28-point margin gives 1 decimal, a 0.65-point one 2).
        .endValues = function(r) {
            digits <- min(6, max(0, 1 - floor(log10(r$margin_abs))))
            # A CI bound and the margin must not print alike (2.46 and 2.47 as "2.5")
            if (!is.null(r$end_ci90))
                digits <- private$.sideDigits(r$end_ci90, c(r$margin_abs, -r$margin_abs), digits)
            f <- function(x, signed = FALSE) sprintf(paste0(if (signed) "%+." else "%.", digits, "f"), x)
            ci <- if (is.null(r$end_ci90)) matrix(NA_real_, 2, 2) else r$end_ci90
            list(fit = f(r$prop$fit, signed = TRUE), at = f(r$prop$ends), margin = f(r$margin_abs),
                 ci = matrix(f(ci), 2))
        },

        # A difference that changes with the level (three-slope gate passed) and
        # whose 90% CI at the low and/or high end of the level lies entirely
        # beyond the margin; not material. Which end: "low", "high", "both" or NULL.
        .beyondEnd = function(r) {
            if (!isTRUE(r$prop_shown) || isTRUE(r$material) || length(r$end_beyond) != 2) return(NULL)
            b <- r$end_beyond
            if (isTRUE(b[1]) && isTRUE(b[2])) "both" else if (isTRUE(b[1])) "low" else if (isTRUE(b[2])) "high" else NULL
        },
        .levelBeyond = function(r) !is.null(private$.beyondEnd(r)),

        # Second sentence for such a difference: where it lies beyond the margin.
        .beyondSentence = function(r, table = FALSE) {
            m <- private$.endValues(r)$margin
            switch(private$.beyondEnd(r),
                low = if (table) sprintf(.("Beyond the \u00b1%s margin at the low end of the observed range; agreement across the range is not supported (a slope alone is not graded material)."), m)
                      else sprintf(.("It lies beyond the \u00b1%s margin at the low end of the observed range, so agreement across the range is not supported. A slope alone is not graded as material, because unequal measurement error can exaggerate it."), m),
                high = if (table) sprintf(.("Beyond the \u00b1%s margin at the high end of the observed range; agreement across the range is not supported (a slope alone is not graded material)."), m)
                       else sprintf(.("It lies beyond the \u00b1%s margin at the high end of the observed range, so agreement across the range is not supported. A slope alone is not graded as material, because unequal measurement error can exaggerate it."), m),
                both = if (table) sprintf(.("Beyond the \u00b1%s margin at both ends of the observed range; agreement across the range is not supported (a slope alone is not graded material)."), m)
                       else sprintf(.("It lies beyond the \u00b1%s margin at both ends of the observed range, so agreement across the range is not supported. A slope alone is not graded as material, because unequal measurement error can exaggerate it."), m))
        },

        # Regions (or pairs of regions) whose correlation meets the threshold as a
        # point estimate while the lower 95% limit does not. With several regions
        # the mean has no CI, so the caveat names each one (it used to test the
        # CI of the mean, which exists only for one region, and never fired).
        .ciBelowText = function(metrics, threshold) {
            corr <- if (isTRUE(metrics$has_reference)) metrics$ref_corr else metrics$pair_corr
            cis <- if (isTRUE(metrics$has_reference)) metrics$ref_ci else metrics$pair_ci
            if (length(corr) < 2 || is.null(cis)) return(NULL)
            hit <- Filter(function(nm) {
                ci <- cis[[nm]]
                !is.na(corr[[nm]]) && corr[[nm]] >= threshold && !is.null(ci) && !is.na(ci[1]) && ci[1] < threshold
            }, names(corr))
            if (length(hit) == 0) return(NULL)
            items <- paste(vapply(hit, function(nm) {
                lo <- cis[[nm]][1]
                sprintf("'%s' (%s)", nm, sprintf("%.*f", private$.sideDigits(lo, threshold, 3L), lo))
            }, ""), collapse = ", ")
            if (isTRUE(metrics$has_reference)) {
                if (length(hit) == 1)
                    sprintf(.("The lower 95%% confidence limit of the correlation of region %s with the reference is below the %s threshold, although the point estimate meets it."), items, threshold)
                else
                    sprintf(.("The lower 95%% confidence limits of the correlations of regions %s with the reference are below the %s threshold, although the point estimates meet it."), items, threshold)
            } else {
                if (length(hit) == 1)
                    sprintf(.("The lower 95%% confidence limit of the correlation of the region pair %s is below the %s threshold, although the point estimate meets it."), items, threshold)
                else
                    sprintf(.("The lower 95%% confidence limits of the correlations of the region pairs %s are below the %s threshold, although the point estimates meet it."), items, threshold)
            }
        },

        # A CV for text, with enough decimals that rounding never moves it across
        # a band edge (half the threshold, the threshold): 10.04 printed as
        # "10.0" beside "Moderate" read as a contradiction.
        .fmtCV = function(x, threshold) {
            band <- function(v) if (v <= threshold / 2) 1L else if (v <= threshold) 2L else 3L
            if (!is.finite(x)) return(sprintf("%.1f", x))
            for (d in 1:10) if (band(round(x, d)) == band(x)) return(sprintf(paste0("%.", d, "f"), x))
            format(x, digits = 15)
        },

        # Any regional slot (1-4) or the Additional list starts the analysis: a
        # variable in slot 2 with slot 1 empty used to be ignored without a word.
        .hasRegionalMeasurement = function() {
            slots <- list(self$options$biopsy1, self$options$biopsy2,
                          self$options$biopsy3, self$options$biopsy4)
            any(!vapply(slots, is.null, logical(1))) || length(self$options$biopsies) > 0
        },

        # Same value in every non-missing position (up to rounding).
        .isConstant = function(v) {
            v <- v[!is.na(v)]
            length(v) >= 2 && stats::sd(v) <= sqrt(.Machine$double.eps) * max(1, abs(mean(v)))
        },

        # Per-case coefficient of variation - ONE definition, used by every table,
        # sentence and plot. When a reference exists it is included: the question
        # is whether a region reproduces the reference, so excluding it would make
        # a systematic under-read invisible. `floor` is required (the CV floor
        # of this run); the plot states carry CVs computed with it.
        .perCaseCV = function(whole_section, biopsy_data, has_reference, floor, with_status = FALSE) {
            m <- as.matrix(biopsy_data)
            storage.mode(m) <- "double"
            if (has_reference && !is.null(whole_section)) m <- cbind(as.numeric(whole_section), m)
            if (nrow(m) == 0) return(numeric(0))
            out <- vapply(seq_len(nrow(m)),
                          function(i) private$.calculateRobustCV(m[i, ], floor), numeric(1))
            if (with_status) {
                n_values <- rowSums(!is.na(m))
                identical_values <- vapply(seq_len(nrow(m)), function(i) {
                    v <- m[i, !is.na(m[i, ])]
                    length(v) >= 2 && all(v == v[1])
                }, logical(1))
                attr(out, "status") <- ifelse(n_values < 2, "short",
                                        ifelse(!is.na(out), "ok",
                                        ifelse(identical_values, "floor_identical", "floor")))
            }
            out
        },

        # Within-case CV over cases: the root mean square of the per-case CVs
        # (Bland). The plain average of SD / mean is biased low by the c4 factor
        # of each case's SD - a true 15% read 11.8% with 2 values per case, about
        # 6% low with 5 - so a design with FEWER regions passed the threshold more
        # easily. The sample variance is unbiased, so the root mean square is free of that bias.
        .rmsCV = function(cv) {
            if (any(!is.na(cv))) sqrt(mean(cv^2, na.rm = TRUE)) else NA_real_
        },

        .calculateRobustCV = function(values, floor = 0) {
            values <- values[!is.na(values)]
            if (length(values) < 2) return(NA_real_)
            mean_val <- mean(values)
            # Near-zero cases are left out WHATEVER their spread. Keeping only the
            # ones that happen to agree exactly (an all-zero ER-negative case) and
            # dropping those with a 0.1-point disagreement selected on the outcome
            # and pulled the mean CV down (and flipped the verdict).
            if (abs(mean_val) < max(floor, 1e-6)) return(NA_real_)
            sd_val <- stats::sd(values)
            if (sd_val <= sqrt(.Machine$double.eps) * abs(mean_val)) return(0)
            # A finite CV is always reported. The former ">500% = NA" cap dropped
            # the MOST heterogeneous cases, biasing the mean in exactly the
            # direction this analysis exists to detect.
            cv <- sd_val / abs(mean_val) * 100
            if (!is.finite(cv)) NA_real_ else cv
        },

        # Mean squares of a complete n x k matrix (cases x methods), in closed
        # form. The variance components and both ICCs used to come from two
        # dense aov() fits whose case factor had n levels - an nk x (n+k) model
        # matrix and O(n^3 k) work: 10 s at n = 1000, 73 s at n = 2000.
        .meanSquares = function(Y) {
            n <- nrow(Y)
            k <- ncol(Y)
            grand <- mean(Y)
            ss_rows <- k * sum((rowMeans(Y) - grand)^2)
            ss_cols <- n * sum((colMeans(Y) - grand)^2)
            ss_total <- sum((Y - grand)^2)
            ss_error <- ss_total - ss_rows - ss_cols
            # Rounding residue (an exact constant offset leaves ~1e-13, which was
            # reported as "within-case variance") is zero.
            if (ss_error <= 1e-12 * ss_total) ss_error <- 0
            list(n = n, k = k,
                 msr = ss_rows / (n - 1),
                 msc = ss_cols / (k - 1),
                 mse = ss_error / ((n - 1) * (k - 1)),
                 sst = ss_total)
        },

        # ICC(A,1) (absolute agreement, two-way random) and ICC(C,1)
        # (consistency) with the F-based 95% CIs of McGraw & Wong (1996) - the
        # same formulas psych::ICC() uses for its ICC2 and ICC3 rows. Returns NULL
        # when the matrix has no variability (the ICC is 0/0).
        .iccFromMatrix = function(Y, alpha = 0.05) {
            n <- nrow(Y)
            k <- ncol(Y)
            if (n < 2 || k < 2) return(NULL)
            ms <- private$.meanSquares(Y)
            if (ms$sst <= 1e-12 * max(1, sum(Y^2))) return(NULL)
            msr <- ms$msr
            msc <- ms$msc
            mse <- ms$mse
            den_a <- msr + (k - 1) * mse + k * (msc - mse) / n
            den_c <- msr + (k - 1) * mse
            if (!isTRUE(den_a > 0) || !isTRUE(den_c > 0)) return(NULL)
            icc_a <- (msr - mse) / den_a
            icc_c <- (msr - mse) / den_c

            q <- 1 - alpha / 2
            ci_a <- c(NA_real_, NA_real_)
            ci_c <- c(NA_real_, NA_real_)
            v <- NA_real_
            if (mse > 0) {
                f <- msr / mse
                df1 <- n - 1
                df2 <- (n - 1) * (k - 1)
                if (msr > 1e-12 * ms$sst) {
                    fl <- f / stats::qf(q, df1, df2)
                    fu <- f * stats::qf(q, df2, df1)
                    cand_c <- c((fl - 1) / (fl + k - 1), (fu - 1) / (fu + k - 1))
                    if (all(is.finite(cand_c)) && cand_c[2] > cand_c[1] + 1e-8)
                        ci_c <- cand_c
                }
                fj <- msc / mse
                vn <- (k - 1) * (n - 1) * (k * icc_a * fj + n * (1 + (k - 1) * icc_a) - k * icc_a)^2
                vd <- (n - 1) * k^2 * icc_a^2 * fj^2 + (n * (1 + (k - 1) * icc_a) - k * icc_a)^2
                v <- vn / vd
            }
            # No residual variance (identical differences in every case, routine
            # with binned scores) leaves no interval: the 1-to-1 limits that used to
            # be shown are not sampling uncertainty but its absence in this sample.
            # When between-case variance is zero/near-zero or Satterthwaite df v < 1,
            # the F pivot degenerates (overflows, inverts, or collapses to zero width).
            if (msr > 1e-12 * ms$sst && is.finite(v) && v >= 1) {
                f3u <- suppressWarnings(stats::qf(q, n - 1, v))
                f3l <- suppressWarnings(stats::qf(q, v, n - 1))
                if (is.finite(f3u) && is.finite(f3l)) {
                    cand <- c(n * (msr - f3u * mse) / (f3u * (k * msc + (k * n - k - n) * mse) + n * msr),
                              n * (f3l * msr - mse) / (k * msc + (k * n - k - n) * mse + n * f3l * msr))
                    if (all(is.finite(cand)) && cand[1] <= icc_a + 1e-8 && cand[2] >= icc_a - 1e-8 &&
                        cand[2] > cand[1] + 1e-8)
                        ci_a <- cand
                }
            }
            list(n = n, k = k, ms = ms,
                 agreement = list(value = icc_a, lower = ci_a[1], upper = ci_a[2]),
                 consistency = list(value = icc_c, lower = ci_c[1], upper = ci_c[2]))
        },

        # The complete-case matrix shared by the ICC and the variance components:
        # the reference (if any) plus every region measured in at least min_n
        # cases. A sparse optional region used to cut the complete-case set below
        # 3, which silently replaced the ICC with a mean correlation; such regions
        # are left out and named, with their counts. Nothing else is dropped: if
        # the remaining regions share too few complete cases, the ICC is reported
        # as not estimable rather than computed on a subset of regions chosen by
        # value counts (which once dropped a biased region with 6 values and
        # reported the remaining pair as "Excellent reliability").
        .iccMatrix = function(whole_section, biopsy_data, min_n) {
            X <- as.matrix(biopsy_data)
            storage.mode(X) <- "double"
            n_values <- colSums(!is.na(X))
            sparse <- n_values < min_n
            dropped <- if (any(sparse)) sprintf("%s (n = %d)", colnames(X)[sparse], n_values[sparse]) else character(0)
            X <- X[, !sparse, drop = FALSE]
            Y <- if (!is.null(whole_section)) cbind(Reference = as.numeric(whole_section), X) else X
            cc <- stats::complete.cases(Y)
            list(Y = Y[cc, , drop = FALSE], dropped = dropped, n_incomplete = sum(!cc))
        },

        .calculateICC = function(whole_section, biopsy_data,
                                 min_n = private$.CLINICAL_CONSTANTS$MIN_CASES_ANALYSIS) {
            mat <- private$.iccMatrix(whole_section, biopsy_data, min_n)
            Y <- mat$Y
            result <- NULL
            reason <- NULL
            if (ncol(Y) < 2) {
                reason <- .("An ICC needs at least two measurements per case, each available in enough cases.")
            } else if (nrow(Y) < min_n) {
                reason <- sprintf(.("Only %d cases have every measurement; the ICC needs at least %d. Regions measured in different subsets of cases reduce this number."), nrow(Y), min_n)
            } else {
                result <- private$.iccFromMatrix(Y)
                if (is.null(result))
                    reason <- .("The measurements show no variability, so the ICC is not defined.")
            }
            list(result = result, reason = reason, dropped = mat$dropped,
                 n = nrow(Y), k = ncol(Y), Y = Y, n_incomplete = mat$n_incomplete)
        },

        # Koo & Li (2016) reliability bands, used by the table, the summary and
        # the glossary alike (the table used to stop at "Good" while the summary
        # said "Excellent" for the same value).
        .iccBand = function(icc) {
            if (icc > 0.90) "excellent" else if (icc >= 0.75) "good" else if (icc >= 0.50) "moderate" else "poor"
        },

        .init = function() {
            # Welcome screen: whole translatable sentences, no literal HTML text.
            self$results$welcome$setContent(paste0(
                "<div class='jmv-welcome' style='padding: 20px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #007bff; color: inherit;'>",
                "<h3 style='margin-top: 0;'>", .("IHC Heterogeneity Analysis"), "</h3>",
                "<p><strong>", .("Get started:"), "</strong></p><ol>",
                "<li>", .("Select at least one regional measurement (Regional Measurement 1 to 4, or Additional Regional Measurements)."), "</li>",
                "<li>", .("Optionally add a reference measurement (whole slide, hotspot or overall score); without one, select at least two regional measurements."), "</li>",
                "<li>", .("Optionally add a Spatial Region ID: the compartment each case was sampled from, with one row per case."), "</li>",
                "</ol><p style='margin-bottom: 0;'><em>", .("Set the CV and correlation thresholds and the systematic difference margin before looking at the results."), "</em></p></div>"))

            # Hide the welcome screen whenever any regional measurement is
            # supplied. The plural 'biopsies' list cannot be referenced from the
            # r.yaml 'visible' expression, so drive visibility here instead.
            has_regional <- private$.hasRegionalMeasurement()
            self$results$welcome$setVisible(!has_regional)

            # Fixed row structure for the variance component table: three
            # components plus a total, every run. The method label depends on
            # whether a reference measurement was supplied, which is an option,
            # not a result - so the whole structure belongs here. The case row is
            # the two-way case component in both designs (it is not the variance
            # of the case-wise regional means, which also carries error / k).
            has_reference <- !is.null(self$options$wholesection)
            if (!has_reference)
                self$results$samplingbiastable$getColumn("mean_diff")$setTitle(
                    .("Mean Difference (Region - Comparator)"))
            private$.layoutDesignRows()

            if (self$options$showGlossary) private$.populateGlossary()
            private$.layoutCompartmentRows()
        },

        # The regions .run() analyzes: each variable once, never the reference itself. None until the
        # selection is complete.
        .designRegions = function() {
            o <- self$options
            regions <- setdiff(unique(c(o$biopsy1, o$biopsy2, o$biopsy3, o$biopsy4, o$biopsies)), o$wholesection)
            if (length(regions) < if (is.null(o$wholesection)) 2L else 1L) character(0) else regions
        },

        # "A / B" for every pair of regions, in the order of combn(). The labels are quoted when the
        # separator occurs in a name, so "A / B" with "C" stays distinct from "A" with "B / C".
        .pairNames = function(regions) {
            if (length(regions) < 2) return(character(0))
            if (any(grepl(" / ", regions, fixed = TRUE))) regions <- encodeString(regions, quote = '"')
            utils::combn(regions, 2, paste, collapse = " / ")
        },

        # Labels of the reproducibility rows, named by row key.
        .reproLabels = function(regions, has_reference) {
            pairs <- private$.pairNames(regions)
            k <- length(regions)
            c(if (has_reference) c("1" = .("Mean Regional-Reference Correlation")),
              if (has_reference && k > 1) stats::setNames(
                  sprintf(.("Spearman correlation: %s vs reference"), private$.cellSafe(regions)), 100 + seq_len(k)),
              "2" = .("ICC(2,1) - absolute agreement"),
              "21" = .("ICC(3,1) - consistency (bias-blind)"),
              if (k > 1) c("3" = .("Mean Inter-Regional Correlation")),
              if (!has_reference && length(pairs) > 1) stats::setNames(
                  sprintf(.("Spearman correlation: %s"), private$.cellSafe(pairs)), 300 + seq_along(pairs)),
              "4" = if (has_reference) .("Within-case CV (%) - reference and regions")
                    else .("Within-case CV (%) - between regions"),
              "5" = .("Median per-case CV (%)"))
        },

        # Labels of the planned sampling-bias comparisons, in row order.
        .biasLabels = function(regions, has_reference) {
            if (has_reference)
                return(c(sprintf(.("%s vs reference"), private$.cellSafe(regions)),
                         if (length(regions) > 1) .("Mean of all regions vs reference")))
            # Keep the names distinct when a name contains the comparison separator.
            if (any(grepl(" vs ", regions, fixed = TRUE))) regions <- encodeString(regions, quote = '"')
            utils::combn(private$.cellSafe(regions), 2, function(p) sprintf(.("%s vs %s"), p[2], p[1]))
        },

        .sampleSizeLabels = function() {
            c(.("Planning ICC 0.75 (lower limit of good reliability)"),
              .("Planning ICC 0.90 (lower limit of excellent reliability)"),
              .("Observed ICC(3,1), consistency"))
        },

        # The rows follow from the selected measurements, so .init() lays them out and .run() fills them. Above
        # 200 rows .run() adds them.
        .layoutDesignRows = function() {
            has_reference <- !is.null(self$options$wholesection)
            components <- c(.("Between-Case Variance"), .("Within-Case Variance (Sampling)"),
                if (has_reference) .("Method Variance") else .("Regional Method Variance"),
                .("Total Variance"))
            .layoutRows(self$results$variancetable, 1:4, lapply(components, function(x) list(component = x)))
            regions <- private$.designRegions()
            if (length(regions) == 0) return()
            lay <- function(table, keys, labels, column) if (length(keys) <= 200)
                .layoutRows(table, keys, lapply(unname(labels), function(x) stats::setNames(list(x), column)))
            repro <- private$.reproLabels(regions, has_reference)
            lay(self$results$reproducibilitytable, as.numeric(names(repro)), repro, "metric")
            bias <- private$.biasLabels(regions, has_reference)
            lay(self$results$samplingbiastable, seq_along(bias), bias, "comparison")
            sizes <- private$.sampleSizeLabels()
            lay(self$results$samplesizetable, seq_along(sizes), sizes, "scenario")
        },

        # One row per level of the Spatial Region ID, laid out in .init(); .run() only fills them, and a
        # compartment that is too small keeps a blank row.
        .layoutCompartmentRows = function() {
            regions <- private$.compartmentLevels()
            if (length(regions) == 0) return()
            .layoutRows(self$results$spatialanalysistable, regions,
                        lapply(regions, function(region) list(region = private$.cellSafe(region))))
            if (self$options$compareCompartments) {
                metrics <- private$.compartmentMetrics()
                rows <- expand.grid(metric = names(metrics), region = regions, stringsAsFactors = FALSE)
                .layoutRows(self$results$compartmentComparison, paste(rows$metric, rows$region, sep = "|"),
                            Map(function(metric, region) list(metric = metrics[[metric]], compartment = private$.cellSafe(region)),
                                rows$metric, rows$region))
            }
            if (self$options$compartmentTests) {
                tests <- private$.compartmentTestLabels()
                .layoutRows(self$results$compartmentTests, names(tests),
                            lapply(tests, function(label) list(test_type = label)))
            }
        },

        .clearRunResults = function() {
            # Data edits can rerun without clearWith.
            self$results$interpretation$setContent("<div></div>")
            self$results$report_sentences$setContent("<div></div>")
            self$results$assumptions$setContent("<div></div>")
            self$results$summary$setContent("<div></div>")
            tables <- list(self$results$reproducibilitytable, self$results$samplingbiastable,
                           self$results$variancetable, self$results$samplesizetable,
                           self$results$spatialanalysistable, self$results$compartmentComparison,
                           self$results$compartmentTests)
            for (table in tables) {
                .deleteTableRows(table)
                for (key in names(table$notes)) table$setNote(key, NULL)
            }
            private$.layoutDesignRows()
            private$.layoutCompartmentRows()
            self$results$biopsyplot$setState(NULL)
            self$results$variabilityplot$setState(NULL)
            self$results$spatialplot$setState(NULL)
        },

        # Every reject() of the analysis. NULL: the selection is not complete yet.
        .checkMeasurements = function() {
            if (!private$.hasRegionalMeasurement()) {
                if (!is.null(self$options$wholesection))
                    private$.addNotice("INFO", .("Complete the measurement selection"),
                        .("Select at least one regional measurement to compare with the reference."))
                return(NULL)
            }

            regional_count <- sum(!sapply(list(self$options$biopsy1, self$options$biopsy2,
                                             self$options$biopsy3, self$options$biopsy4), is.null))
            if (!is.null(self$options$biopsies)) {
                regional_count <- regional_count + length(self$options$biopsies)
            }

            # An inter-regional study needs >= 2 regions (there is nothing to
            # compare otherwise). A reference-based study is meaningful with a
            # single region: one biopsy against the whole section is the classic
            # agreement/bias design.
            if (is.null(self$options$wholesection) && regional_count < 2) {
                private$.addNotice("INFO", .("Complete the measurement selection"),
                    .("Select a reference measurement or a second distinct regional measurement to start the analysis."))
                return(NULL)
            }

            data <- self$data
            if (nrow(data) == 0) {
                jmvcore::reject(.("The dataset contains no rows. Add data (or clear the active filter) and re-run."))
            }

            whole_section <- if (!is.null(self$options$wholesection)) {
                private$.toNumeric(data[[self$options$wholesection]])
            } else {
                NULL
            }
            biopsy_data <- private$.extractRegionalData(data)
            has_reference <- !is.null(whole_section)
            measurements <- as.matrix(biopsy_data)
            if (has_reference) {
                measurements <- cbind(whole_section, measurements)
                colnames(measurements)[1] <- self$options$wholesection
            }
            infinite <- is.infinite(measurements)
            if (any(infinite)) {
                bad_vars <- colnames(measurements)[colSums(infinite) > 0]
                bad_rows <- which(rowSums(infinite) > 0)
                jmvcore::reject("{}", code = "nonfinite_measurements", msg = sprintf(
                    .("Infinite biomarker measurements in variable(s) %s, analysis row(s) %s. Enter finite measurements or mark unavailable values as missing."),
                    paste(bad_vars, collapse = ", "),
                    paste(utils::head(bad_rows, 10), collapse = ", ")))
            }
            # A variable selected twice is analysed once, which can leave an
            # inter-regional design with a single region.
            if (!has_reference && ncol(biopsy_data) < 2) {
                private$.addNotice("INFO", .("Complete the measurement selection"),
                    .("Select a reference measurement or a second distinct regional measurement to start the analysis."))
                return(NULL)
            }
            min_cases <- private$.CLINICAL_CONSTANTS$MIN_CASES_ANALYSIS

            # The unit of analysis is a case that can contribute to the design: a
            # reference value and at least one region (reference-based), or at
            # least two regions (inter-regional). The gate, the small-sample
            # notice, the Study Design line and every table use this one count.
            # The gate used to count ROWS - including rows whose reference was
            # missing - so a reference scored in 3 of 30 cases produced a full
            # verdict, with no small-sample notice, from 3 pairs.
            n_regions_present <- rowSums(!is.na(biopsy_data))
            usable <- if (has_reference) {
                !is.na(whole_section) & n_regions_present >= 1
            } else {
                n_regions_present >= 2
            }
            n_usable <- sum(usable)

            if (has_reference && n_usable == 0 && any(n_regions_present >= 1)) {
                # "{}" + argument: reject() formats its message, which turned a name
                # such as "Ki67 {core}" into "Ki67 ...".
                jmvcore::reject("{}", msg = sprintf(
                    .("The reference variable '%s' has no values in the cases that have regional measurements. Remove it to run an inter-regional analysis, or check the data."),
                    self$options$wholesection))
            }
            if (n_usable < min_cases) {
                jmvcore::reject(sprintf(
                    if (has_reference)
                        .("Insufficient data for reference-based heterogeneity analysis. At least 5 complete cases (a reference value and at least one regional measurement) are required; %d case(s) qualify.")
                    else
                        .("Insufficient data for inter-regional heterogeneity analysis. At least 5 complete cases (at least 2 regional measurements each) are required; %d case(s) qualify."),
                    n_usable))
            }

            spatial_regions <- NULL
            if (!is.null(self$options$spatial_id)) {
                spatial_id_var <- self$options$spatial_id
                if (spatial_id_var %in% names(data)) {
                    spatial_regions <- droplevels(as.factor(data[[spatial_id_var]][usable]))
                } else {
                    # reject() content renders as plain text (jamovi escapes it), so no htmlEscape needed.
                    jmvcore::reject("{}", msg = sprintf(.("Spatial ID variable '%s' not found in data."), self$options$spatial_id))
                }
            }

            n_rows <- nrow(data)
            if (has_reference) whole_section <- whole_section[usable]
            biopsy_data <- biopsy_data[usable, , drop = FALSE]
            if (n_rows > n_usable) {
                private$.addNotice("INFO", .("Cases not analyzed"), sprintf(
                    if (has_reference)
                        .("%d of %d rows were not analyzed because they lack a reference value or any regional measurement.")
                    else
                        .("%d of %d rows were not analyzed because they have fewer than 2 regional measurements."),
                    n_rows - n_usable, n_rows))
            }
            list(whole_section = whole_section, biopsy_data = biopsy_data,
                 spatial_regions = spatial_regions)
        },

        .run = function() {
            private$.noticeList <- list()

            # Reset per-run caches so a run that takes another path never shows
            # values from the previous run.
            private$.repro_stats <- NULL
            private$.bias_stats <- NULL
            private$.icc_info <- NULL
            private$.vc_done <- FALSE
            private$.vc_shares <- NULL
            private$.ss_done <- FALSE
            private$.ordinal <- FALSE

            # Every reject() comes before the first write, so a refused run leaves the previous results for
            # jamovi to grey.
            private$.checking <- TRUE
            checked <- private$.checkMeasurements()
            private$.checking <- FALSE

            private$.clearRunResults()
            private$.renderNotices()
            # Unset Variable options cannot be tested reliably with a leading `!`
            # in r.yaml (the expression is silently treated as always visible).
            # Keep the welcome panel synchronized here on every option change.
            self$results$welcome$setVisible(!private$.hasRegionalMeasurement())
            if (is.null(checked)) return()

            whole_section <- checked$whole_section
            biopsy_data <- checked$biopsy_data
            spatial_regions <- checked$spatial_regions
            has_reference <- !is.null(whole_section)

            all_values <- abs(c(whole_section, as.matrix(biopsy_data)))
            all_values <- all_values[!is.na(all_values)]
            q95 <- as.numeric(stats::quantile(all_values, private$.CLINICAL_CONSTANTS$CV_FLOOR_QUANTILE, names = FALSE))
            max_val <- if (length(all_values) > 0) max(all_values) else 0
            if (length(all_values) > 0 && q95 <= 0.01 * max_val) {
                nz_vals <- all_values[all_values > 0]
                if (length(nz_vals) > 0) {
                    q95 <- as.numeric(stats::quantile(nz_vals, private$.CLINICAL_CONSTANTS$CV_FLOOR_QUANTILE, names = FALSE))
                }
            }
            private$.cv_floor <- private$.CLINICAL_CONSTANTS$CV_FLOOR_FRACTION * q95

            # An ordinal score (HER2 0-3+) read as a ratio scale gave a CV of 93% and
            # "INADEQUATE SAMPLING" where the weighted kappa was 0.88 (release review
            # IH-3). Every measurement must look ordinal; the verdict is then withheld.
            # A percentage recorded in coarse steps (Ki67 0/5/10/15/20) looks the
            # same, so the texts say "ordinal score or coarsely binned values".
            cc <- private$.CLINICAL_CONSTANTS
            ord_cols <- Filter(function(v) any(!is.na(v)),
                               c(if (has_reference) list(whole_section), as.list(biopsy_data)))
            all_ord <- unlist(ord_cols, use.names = FALSE)
            all_ord <- all_ord[!is.na(all_ord)]
            n_pooled <- length(unique(all_ord))
            pooled_bounded <- length(all_ord) > 0 && min(all_ord) >= 0 && max(all_ord) <= cc$ORDINAL_BOUNDED_MAX
            pooled_ok <- length(all_ord) > 0 && all(all_ord == round(all_ord)) &&
                ((n_pooled <= cc$ORDINAL_MAX_VALUES && (n_pooled < length(all_ord) || pooled_bounded)) ||
                 (n_pooled <= cc$ORDINAL_BOUNDED_MAX_VALUES && pooled_bounded))
            private$.ordinal <- length(ord_cols) > 0 && pooled_ok && all(vapply(ord_cols, function(v) {
                v <- v[!is.na(v)]
                n_values <- length(unique(v))
                bounded <- min(v) >= 0 && max(v) <= cc$ORDINAL_BOUNDED_MAX
                all(v == round(v)) &&
                    (n_values < length(v) || bounded) &&
                    (n_values <= cc$ORDINAL_MAX_VALUES ||
                     (n_values <= cc$ORDINAL_BOUNDED_MAX_VALUES && bounded))
            }, logical(1)))
            if (private$.ordinal)
                private$.addNotice("STRONG_WARNING", .("Ordinal score or binned values"),
                    .("Every measurement takes only a few whole-number values (at most 5, or at most 9 between 0 and 12), so the measurements look like an ordinal score (for example HER2 0 to 3+ or an Allred score) or coarsely binned values. The CV, the percentage differences and their grades assume a finely measured continuous scale and are not meaningful here, so no sampling verdict is given. Assess agreement of an ordinal score with weighted kappa or the proportion of cases in the same category; record binned values more finely."))

            # Data-quality checks go to the notices panel with every other warning
            # (they used to sit in a separate box at the top of the interpretation).
            for (w in private$.detectMisuse(whole_section, biopsy_data))
                private$.addNotice("WARNING", .("Data quality"), w)

            study_design <- if (has_reference) "reference_based" else "inter_regional"

            private$.performHeterogeneityAnalysis(
                whole_section = whole_section,
                biopsy_data = biopsy_data,
                spatial_regions = spatial_regions,
                study_design = study_design
            )

            # The options decide what is visible (`visible:` in the .r.yaml). A plot the data cannot fill stays
            # without an image, and a notice says why.
            show_plots <- self$options$show_variability_plots ||
                self$options$analysis_type %in% c("variability", "comprehensive")
            if (show_plots && !any(!is.na(private$.repro_stats$case_cv)))
                private$.addNotice("INFO", .("Variability plot not drawn"),
                    .("No case has a computable coefficient of variation (every case mean is zero or near zero), so the variability plot is not shown."))

            # The spatial plot covers the compartments the tables cover; with
            # fewer than two of them there is nothing to draw.
            if (show_plots && !is.null(spatial_regions)) {
                groups <- private$.compartments(spatial_regions)
                if (length(groups$keep) < 2)
                    private$.addNotice("INFO", .("Spatial plot not drawn"), sprintf(
                        .("Spatial analysis needs at least 2 compartments with %d or more cases each; the Spatial Region ID variable supplies %d."),
                        groups$min_n, length(groups$keep)))
            }

            private$.generateHeterogeneityPlots(whole_section, biopsy_data, spatial_regions, study_design)
            private$.generateHeterogeneityInterpretation(whole_section, biopsy_data, study_design)
        },

        # jamovi hands a nominal variable with an integer/decimal data type
        # back as a factor carrying a 'values' attribute. permitted: numeric
        # admits it, and without this unwrap the arithmetic aborted with a raw
        # "non-numeric argument to binary operator".
        .toNumeric = function(x) {
            x <- jmvcore::toNumeric(x)
            if (is.factor(x)) x <- suppressWarnings(as.numeric(as.character(x)))
            x
        },

        # Regional measurement columns, all rows, named by their variables so
        # every table and plot can say WHICH region (they used to read "Region 2"
        # for the variable in slot 3 once empty slots were compacted).
        .extractRegionalData = function(data) {
            individual_biopsies <- list(self$options$biopsy1, self$options$biopsy2,
                                       self$options$biopsy3, self$options$biopsy4)
            individual_biopsies <- individual_biopsies[!sapply(individual_biopsies, is.null)]
            additional_cols <- if (!is.null(self$options$biopsies)) self$options$biopsies else c()
            biopsy_columns <- c(unlist(individual_biopsies), additional_cols)

            # A variable selected twice agrees perfectly with itself and would
            # inflate every agreement statistic (and broke the biopsy plot).
            # The reference itself among the regions would compare with itself.
            reference <- self$options$wholesection
            if (!is.null(reference) && reference %in% biopsy_columns) {
                private$.addNotice("WARNING", .("Variable selected twice"), sprintf(
                    .("%s is the reference measurement and was also selected as a regional measurement; it is analyzed as the reference only."),
                    reference))
                biopsy_columns <- setdiff(biopsy_columns, reference)
                if (length(biopsy_columns) == 0)
                    jmvcore::reject(.("Select at least one regional measurement other than the reference."))
            }
            repeated <- unique(biopsy_columns[duplicated(biopsy_columns)])
            if (length(repeated) > 0) {
                private$.addNotice("WARNING", .("Variable selected twice"), sprintf(
                    .("%s was selected more than once as a regional measurement and is analyzed once."),
                    paste(repeated, collapse = ", ")))
                biopsy_columns <- unique(biopsy_columns)
            }

            biopsy_data <- data[, biopsy_columns, drop = FALSE]
            biopsy_data[] <- lapply(biopsy_data, private$.toNumeric)
            names(biopsy_data) <- biopsy_columns
            biopsy_data
        },

        .performHeterogeneityAnalysis = function(whole_section, biopsy_data, spatial_regions = NULL, study_design = "reference_based") {
            cv_threshold <- self$options$cv_threshold
            correlation_threshold <- self$options$correlation_threshold
            analysis_type <- self$options$analysis_type

            private$.repro_stats <- private$.analyzeReproducibility(
                whole_section, biopsy_data, correlation_threshold, cv_threshold, study_design)

            private$.analyzeSamplingBias(whole_section, biopsy_data)

            if (self$options$variance_components ||
                analysis_type == "variability" ||
                analysis_type == "comprehensive") {
                private$.analyzeVarianceComponents(whole_section, biopsy_data)
                private$.vc_done <- TRUE
            }

            if (self$options$sample_size_planning || analysis_type == "comprehensive") {
                private$.performSampleSizePlanning()
            }

            if (!is.null(spatial_regions)) {
                private$.analyzeSpatialHeterogeneity(whole_section, biopsy_data, spatial_regions)
            }
            if (self$options$compareCompartments && !is.null(spatial_regions)) {
                private$.compareCompartments(whole_section, biopsy_data, spatial_regions)
            }
            if (self$options$compartmentTests && !is.null(spatial_regions)) {
                private$.performCompartmentTests(whole_section, biopsy_data, spatial_regions)
            }

            # The sampling strategy changes no computation - only this note. The
            # default ("Not specified") prints nothing: a warning on every default
            # run trained users to ignore warnings. The analysis-type notes are
            # gone too; the one for "Comprehensive" listed modules (bias, power)
            # that did not run in inter-regional designs.
            # It used to go only into the opt-in interpretation panel, so by default
            # the option had no visible effect.
            sampling_strategy <- self$options$sampling_strategy
            strategy_note <- if (sampling_strategy == "random") {
                .("Sampling strategy recorded as random, which matches the analysis's assumption that the regions are exchangeable samples of each case.")
            } else if (sampling_strategy == "systematic") {
                .("Sampling strategy recorded as systematic. The analysis treats the regions as exchangeable measurements of each case and applies no design-based adjustment; if the sampling pattern follows tissue architecture, the CV and ICC describe that pattern rather than the tumor as a whole.")
            } else if (sampling_strategy == "stratified") {
                .("Note: Stratified sampling was reported. This analysis applies NO design-based adjustment: all estimates treat the measurements as a simple sample, so stratification effects (if any) remain in the results.")
            }
            if (!is.null(strategy_note))
                private$.addNotice("INFO", .("Sampling strategy"), strategy_note)
        },

        .analyzeReproducibility = function(whole_section, biopsy_data, correlation_threshold = 0.80, cv_threshold = 20.0, study_design = "reference_based") {
            repro_table <- self$results$reproducibilitytable

            min_pairs <- private$.CLINICAL_CONSTANTS$MIN_CASES_ANALYSIS
            X <- as.matrix(biopsy_data)
            storage.mode(X) <- "double"
            region_names <- colnames(X)
            n_biopsies <- ncol(X)
            has_reference <- !is.null(whole_section) && study_design == "reference_based"
            labels <- private$.reproLabels(region_names, has_reference)
            fill <- function(key, values) .fillRow(repro_table, key,
                private$.tableValues(c(list(metric = labels[[as.character(key)]]), values)))
            blank <- function(key, note) if (key %in% repro_table$rowKeys)
                .blankRow(repro_table, key, list(metric = labels[[as.character(key)]]), "metric", note)
            no_correlation <- function(n) if (n < min_pairs)
                sprintf(.("Not estimated: fewer than %d cases have both measurements."), min_pairs)
              else .("Not estimated: a measurement with the same value in every paired case has no correlation.")
            is_constant <- private$.isConstant
            sparse <- character(0)
            constant <- character(0)
            # Constant within the paired cases although not overall: skipped, and
            # until now never named.
            constant_pairs <- character(0)
            unassessed_pairs <- character(0)

            # Correlations need at least 5 pairs. With pairwise-complete data and
            # no minimum, a region measured in 2 cases gave r = +/-1 exactly, and
            # that value entered the headline mean correlation.
            pair_names <- private$.pairNames(region_names)
            pair_n <- integer(0)
            inter_corr <- numeric(0)
            inter_n <- integer(0)
            if (n_biopsies >= 2) {
                for (a in 1:(n_biopsies - 1)) for (b in (a + 1):n_biopsies) {
                    pair_name <- pair_names[length(pair_n) + 1L]
                    ok <- !is.na(X[, a]) & !is.na(X[, b])
                    pair_n <- c(pair_n, sum(ok))
                    if (sum(ok) < min_pairs) {
                        sparse <- c(sparse, sprintf("%s (n = %d)", pair_name, sum(ok)))
                        unassessed_pairs <- c(unassessed_pairs, pair_name)
                        next
                    }
                    if (is_constant(X[ok, a]) || is_constant(X[ok, b])) {
                        if (!is_constant(X[, a]) && !is_constant(X[, b])) {
                            constant_pairs <- c(constant_pairs, pair_name)
                            unassessed_pairs <- c(unassessed_pairs, pair_name)
                        }
                        next
                    }
                    inter_corr[pair_name] <- stats::cor(X[ok, a], X[ok, b], method = "spearman")
                    inter_n[pair_name] <- sum(ok)
                }
            }
            mean_inter_biopsy <- if (length(inter_corr) > 0) mean(inter_corr) else NA_real_
            # Without a reference the pairs are graded as the regions are with one:
            # each pair gets its CI, and a pair SHOWN below the threshold sets the
            # verdict. Without CIs every pair under the threshold was said to be "not
            # shown to be below it", also when its whole CI lay below.
            pair_ci <- lapply(names(inter_corr), function(nm) private$.spearmanCI(inter_corr[[nm]], inter_n[[nm]]))
            names(pair_ci) <- names(inter_corr)
            mean_inter_ci <- if (length(pair_ci) == 1) pair_ci[[1]] else c(NA_real_, NA_real_)

            ref_corr <- stats::setNames(rep(NA_real_, n_biopsies), region_names)
            ref_n <- stats::setNames(integer(n_biopsies), region_names)
            if (has_reference) {
                if (is_constant(whole_section)) constant <- c(constant, self$options$wholesection)
                for (j in seq_len(n_biopsies)) {
                    ok <- !is.na(whole_section) & !is.na(X[, j])
                    ref_n[j] <- sum(ok)
                    if (ref_n[j] < min_pairs) {
                        sparse <- c(sparse, sprintf("%s (n = %d)", region_names[j], ref_n[j]))
                        next
                    }
                    if (is_constant(whole_section[ok]) || is_constant(X[ok, j])) {
                        if (!is_constant(whole_section) && !is_constant(X[, j]))
                            constant_pairs <- c(constant_pairs, sprintf("%s / %s", region_names[j], self$options$wholesection))
                        next
                    }
                    ref_corr[j] <- stats::cor(whole_section[ok], X[ok, j], method = "spearman")
                }
            }
            constant <- c(constant, region_names[vapply(seq_len(n_biopsies), function(j) is_constant(X[, j]), logical(1))])
            valid <- !is.na(ref_corr)
            correlations <- if (has_reference) ref_corr[valid] else inter_corr
            ref_ci <- lapply(seq_len(n_biopsies), function(j)
                if (valid[j]) private$.spearmanCI(ref_corr[[j]], ref_n[[j]]) else c(NA_real_, NA_real_))
            names(ref_ci) <- region_names
            # A region counts against the correlation criterion only when it is SHOWN
            # to be below the threshold (upper 95% limit below it, or exact r = -1
            # where Fisher z is undefined). The lowest point estimate of k equally
            # good regions falls as k grows, so grading the minimum penalised studies
            # for sampling more cores.
            is_shown <- function(r_val, ci) {
                (!is.na(ci[2]) && ci[2] < correlation_threshold) ||
                    (!is.na(r_val) && r_val <= -1 + 1e-8 && correlation_threshold > -1)
            }
            shown_below <- if (has_reference) region_names[valid & mapply(is_shown, ref_corr, ref_ci)]
                           else names(pair_ci)[mapply(is_shown, inter_corr, pair_ci)]
            # Below the threshold as a point estimate (regions, or pairs of regions
            # without a reference): "met" needs none, as "ruled out" needs the
            # whole CI inside the margin. Only the verdict "met" claims
            # "correlation >= threshold" for every region (release review IH-2: a
            # core at r = 0.74, CI 0.48-0.88, sat under "AGREEMENT THRESHOLDS MET").
            point_below <- if (has_reference) region_names[valid & ref_corr < correlation_threshold]
                           else names(inter_corr)[inter_corr < correlation_threshold]
            # Regions whose correlation could not be estimated are never silently
            # counted as agreeing.
            unassessed <- if (has_reference) region_names[!valid] else
                unique(c(region_names[vapply(seq_len(n_biopsies), function(j)
                    is_constant(X[, j]) || sum(!is.na(X[, j])) < min_pairs, logical(1))], unassessed_pairs))

            if (length(sparse) > 0) {
                repro_table$setNote("sparse_pairs", private$.noteSafe(sprintf(
                    .("Correlations from fewer than %d pairs are not reported: %s."),
                    min_pairs, paste(sparse, collapse = ", "))))
            }
            if (length(constant) > 0) {
                repro_table$setNote("constant", private$.noteSafe(sprintf(
                    .("Correlations involving a measurement with the same value in every case are not defined: %s."),
                    paste(unique(constant), collapse = ", "))))
            }
            if (length(constant_pairs) > 0) {
                repro_table$setNote("constant_pairs", private$.noteSafe(sprintf(
                    .("Correlations are not defined where one measurement has the same value in every paired case: %s."),
                    paste(constant_pairs, collapse = ", "))))
            }
            # Always present: the scope of every statistic below (it used to appear
            # only in opt-in panels).
            repro_table$setNote("scope", .("These statistics describe agreement in this dataset only: they are not an assay or external validation, and they do not describe agreement at the score cut-offs used to classify cases. Each row must be a different patient."))

            # Row 1: mean regional-reference correlation, graded against the
            # user's threshold. With several regions each region also gets a row:
            # a region SHOWN below the threshold sets the verdict's correlation
            # (an average of 0.99, 0.99, 0.99 and 0.72 used to pass a 0.80
            # threshold), and one below it as a point estimate only stops "met".
            mean_ref_ci <- c(NA_real_, NA_real_)
            if (has_reference) {
                if (any(valid)) {
                    r <- mean(ref_corr[valid])
                    if (sum(valid) == 1) mean_ref_ci <- ref_ci[[which(valid)]]
                    fill(1, list(
                        value = r, ci_lower = mean_ref_ci[1], ci_upper = mean_ref_ci[2],
                        interpretation = private$.corrGrade(r, correlation_threshold)))
                    repro_table$setNote("corr_ci", if (sum(valid) > 1)
                        .("Confidence intervals apply to individual Spearman correlations, using Fisher z with the variance of Bonett & Wright (2000). The mean of the correlations is descriptive; shared cases can make the correlations dependent.")
                      else
                        .("The confidence interval uses Fisher z with the Spearman variance of Bonett & Wright (2000). The interval is approximate and is omitted at perfect rank correlation."))
                } else {
                    fill(1, list(
                        value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_,
                        interpretation = .("Not estimable - see note")))
                }
                if (n_biopsies > 1) for (j in seq_len(n_biopsies)) {
                    if (!valid[j]) {
                        blank(100 + j, no_correlation(ref_n[[j]]))
                        next
                    }
                    cij <- ref_ci[[j]]
                    fill(100 + j, list(
                        value = ref_corr[[j]], ci_lower = cij[1], ci_upper = cij[2],
                        interpretation = private$.corrGrade(ref_corr[[j]], correlation_threshold)))
                }
            }

            # Row 2: ICC(2,1) absolute agreement - always written. It used to be
            # replaced by a mean Spearman correlation on five fallback paths, or
            # to vanish without a word when not even that was defined.
            icc <- private$.calculateICC(if (has_reference) whole_section else NULL, biopsy_data)
            private$.icc_info <- icc
            if (!is.null(icc$result)) {
                a <- icc$result$agreement
                fill(2, list(
                    value = a$value, ci_lower = a$lower, ci_upper = a$upper,
                    interpretation = switch(private$.iccBand(a$value),
                        excellent = .("Excellent reliability"), good = .("Good reliability"),
                        moderate = .("Moderate reliability"), poor = .("Poor reliability"))))
                # The consistency form beside it: the two differ exactly when there
                # is a systematic offset between measurements.
                cons <- icc$result$consistency
                fill(21, list(
                    value = cons$value, ci_lower = cons$lower, ci_upper = cons$upper,
                    interpretation = .("Ignores systematic offset; compare with absolute agreement above")))
                # The ICC pools every measurement column, so with several regions
                # it mostly reflects agreement among regions, not region vs reference.
                repro_table$setNote("icc_k", if (has_reference)
                    sprintf(.("The ICCs treat the reference and the %d regions as k = %d interchangeable measurements per case, so with several regions they mostly describe agreement among the regions; the per-region comparison with the reference is in the bias and Bland-Altman results."),
                            as.integer(icc$k) - 1L, as.integer(icc$k))
                else
                    sprintf(.("The ICCs treat the %d regions as k = %d interchangeable measurements per case."),
                            as.integer(icc$k), as.integer(icc$k)))
                repro_table$setNote("icc_bands", .("Reliability bands follow Koo & Li (2016): below 0.50 poor, 0.50 to 0.75 moderate, 0.75 to 0.90 good, above 0.90 excellent. Judge the band from the 95% CI as well as from the point estimate."))
                if (isTRUE(icc$result$ms$mse == 0))
                    repro_table$setNote("icc_no_residual", .("There is no residual variation (the measurements of every case differ by exactly the same amounts), so the ICC confidence intervals cannot be estimated."))
                else if (is.na(a$lower) || is.na(a$upper))
                    repro_table$setNote("icc_ci_unstable", .("The Satterthwaite approximation for the ICC(2,1) confidence interval is unstable for these data (typically when between-case variation is near zero or negative), so the interval is not reported."))
                # The ICCs use the complete cases only, which the graded rows did not
                # say: 6 of 30 cases were reported as 'Excellent reliability' with no
                # n anywhere near it, and the small-sample notice counted all 30.
                if (icc$n_incomplete > 0)
                    repro_table$setNote("icc_complete", sprintf(
                        .("The ICCs use the %d cases with every measurement; %d case(s) with an incomplete set were excluded."),
                        as.integer(icc$n), as.integer(icc$n_incomplete)))
                if (icc$n < 10 && icc$n < nrow(biopsy_data))
                    private$.addNotice("STRONG_WARNING", .("Small sample for the ICC"), sprintf(
                        .("The ICCs rest on only %d cases with every measurement (of %d analyzed); treat them as provisional."),
                        as.integer(icc$n), nrow(biopsy_data)))
            } else {
                fill(2, list(
                    value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_,
                    interpretation = .("Not estimable - see note")))
                blank(21, private$.noteSafe(icc$reason))
                repro_table$setNote("icc_not_estimable", private$.noteSafe(icc$reason))
                private$.addNotice("WARNING", .("ICC not estimable"), icc$reason)
            }
            if (length(icc$dropped) > 0) {
                repro_table$setNote("icc_dropped", private$.noteSafe(sprintf(
                    .("Regional measurements with fewer than %d values are left out of the ICC and the variance components: %s."),
                    min_pairs, paste(icc$dropped, collapse = ", "))))
            }

            # Row 3: mean inter-regional correlation, graded against the SAME
            # user threshold as row 1 (fixed 0.80/0.60 used to keep the
            # correlation_threshold option out of the inter-regional table).
            # Without a reference this is the graded correlation, so it carries a CI
            # and each pair gets its own row, as each region does with a reference.
            if (!is.na(mean_inter_biopsy)) {
                ci3 <- if (has_reference) c(NA_real_, NA_real_) else mean_inter_ci
                fill(3, list(
                    value = mean_inter_biopsy, ci_lower = ci3[1], ci_upper = ci3[2],
                    interpretation = private$.corrGrade(mean_inter_biopsy, correlation_threshold)))
                if (!has_reference)
                    repro_table$setNote("corr_ci", if (length(inter_corr) > 1)
                        .("Confidence intervals apply to individual Spearman correlations, using Fisher z with the variance of Bonett & Wright (2000). The mean of the correlations is descriptive; shared cases can make the correlations dependent.")
                      else
                        .("The confidence interval uses Fisher z with the Spearman variance of Bonett & Wright (2000). The interval is approximate and is omitted at perfect rank correlation."))
            } else if (!has_reference) {
                fill(3, list(
                    value = "", ci_lower = "", ci_upper = "",
                    interpretation = .("Not estimable - see note")))
            } else {
                blank(3, .("Not estimated: no pair of regions has a computable correlation."))
            }
            if (!has_reference && length(pair_names) > 1) for (i in seq_along(pair_names)) {
                nm <- pair_names[i]
                if (!(nm %in% names(inter_corr))) {
                    blank(300 + i, no_correlation(pair_n[i]))
                    next
                }
                fill(300 + i, list(
                    value = inter_corr[[nm]], ci_lower = pair_ci[[nm]][1], ci_upper = pair_ci[[nm]][2],
                    interpretation = private$.corrGrade(inter_corr[[nm]], correlation_threshold)))
            }

            # Rows 4/5: mean and median per-case CV (shared helper, so the table
            # and the narrative can never report different CVs).
            cv_values <- private$.perCaseCV(whole_section, biopsy_data, has_reference, private$.cv_floor, with_status = TRUE)
            status <- attr(cv_values, "status")
            within_cv <- private$.rmsCV(cv_values)
            median_cv <- if (any(!is.na(cv_values))) stats::median(cv_values, na.rm = TRUE) else NA_real_
            cv_grade <- function(x) if (is.na(x)) .("Not estimable") else
                if (private$.ordinal) .("Not graded: ordinal or binned values") else
                if (x <= cv_threshold / 2) .("Low variability") else
                if (x <= cv_threshold) .("Moderate variability") else .("High variability")
            fill(4, list(
                value = within_cv, ci_lower = NA_real_, ci_upper = NA_real_,
                interpretation = cv_grade(within_cv)))
            fill(5, list(
                value = median_cv, ci_lower = NA_real_, ci_upper = NA_real_,
                interpretation = if (is.na(median_cv)) .("Not estimable") else .("Descriptive, robust to a few extreme cases; not graded")))

            n_floor <- sum(status %in% c("floor", "floor_identical"))
            cv_note <- .("Per-case CV = SD / mean of that case's measurements. The within-case CV is their root mean square, which unlike their plain average does not fall when a case has fewer measurements; the median is descriptive and not graded.")
            if (n_floor > 0 && private$.cv_floor < 1e-6)
                cv_note <- paste(cv_note, sprintf(
                    .("%d case(s) whose mean is 0 were left out, because their CV is undefined."), n_floor))
            else if (n_floor > 0)
                cv_note <- paste(cv_note, sprintf(
                    .("%d case(s) whose mean is below %s (2%% of the 95th percentile of all values) were left out, because the CV is unstable near zero; %d of them had identical measurements."),
                    n_floor, sprintf("%.3g", private$.cv_floor), sum(status == "floor_identical")))
            repro_table$setNote("cv", cv_note)

            # Near-zero levels (Ki67 0-6%): cases just above the floor have CVs in
            # the hundreds and dominate the root mean square, so a study agreeing as
            # well as counting allows was graded INADEQUATE (release review IH-4).
            # The estimator is unchanged; the reader is told.
            m_all <- if (has_reference) cbind(as.numeric(whole_section), X) else X
            case_mean <- abs(rowMeans(m_all, na.rm = TRUE))
            low_level <- private$.cv_floor / private$.CLINICAL_CONSTANTS$CV_FLOOR_FRACTION *
                private$.CLINICAL_CONSTANTS$LOW_LEVEL_FRACTION
            has_cv <- !is.na(cv_values)
            low <- has_cv & case_mean < low_level
            low_share <- if (any(has_cv) && sum(cv_values[has_cv]^2) > 0)
                sum(cv_values[low]^2) / sum(cv_values[has_cv]^2) else 0
            if (!private$.ordinal && any(low) && low_share > private$.CLINICAL_CONSTANTS$LOW_LEVEL_SHARE)
                private$.addNotice("WARNING", .("Near-zero levels inflate the CV"), sprintf(
                    .("%d of %d cases with a CV have a mean below %s (10%% of the 95th percentile of all values), and they contribute %s%% of the within-case CV (root mean square). A CV is unstable near zero, so the within-case CV and its grade can reflect the low level rather than disagreement; compare the median per-case CV (%s%%) and the limits of agreement in the marker's units."),
                    sum(low), sum(has_cv), sprintf("%.3g", low_level), sprintf("%.0f", 100 * low_share), sprintf("%.1f", median_cv)))

            min_j <- if (any(valid)) which(valid)[which.min(ref_corr[valid])] else NA_integer_
            list(icc_value = if (!is.null(icc$result)) icc$result$agreement$value else NA_real_,
                 icc_lower = if (!is.null(icc$result)) icc$result$agreement$lower else NA_real_,
                 icc_upper = if (!is.null(icc$result)) icc$result$agreement$upper else NA_real_,
                 icc_no_residual = !is.null(icc$result) && isTRUE(icc$result$ms$mse == 0),
                 icc_method = if (!is.null(icc$result)) "icc" else "none",
                 icc_n = icc$n,
                 icc_dropped = icc$dropped,
                 correlations = correlations,
                 ref_corr = ref_corr[valid],
                 mean_ref_corr = if (has_reference && any(valid)) mean(ref_corr[valid]) else NA_real_,
                 mean_ref_ci = mean_ref_ci,
                 min_ref_corr = if (!is.na(min_j)) ref_corr[[min_j]] else NA_real_,
                 min_ref_name = if (!is.na(min_j)) region_names[min_j] else NA_character_,
                 ref_ci = ref_ci[valid],
                 shown_below = shown_below,
                 point_below = point_below,
                 unassessed = unassessed,
                 mean_inter_biopsy = mean_inter_biopsy,
                 mean_inter_ci = mean_inter_ci,
                 pair_corr = inter_corr,
                 pair_ci = pair_ci,
                 within_cv = within_cv, median_cv = median_cv,
                 case_cv = as.numeric(cv_values))
        },

        # Threshold attainment is reported as such. The same number used to be
        # graded four ways on one screen (fixed 0.80/0.60 in the table, the
        # user threshold in Key Findings, "excellent" at the threshold in the
        # copy-ready text, fixed 0.7/0.5 in the summary).
        .corrGrade = function(r, threshold) {
            if (r >= threshold) sprintf(.("Meets your threshold (\u2265 %s)"), threshold)
            else sprintf(.("Below your threshold (< %s)"), threshold)
        },

        .analyzeSamplingBias = function(whole_section, biopsy_data) {
            bias_table <- self$results$samplingbiastable

            X <- as.matrix(biopsy_data)
            storage.mode(X) <- "double"
            region_names <- colnames(X)
            k <- ncol(X)
            min_pairs <- private$.CLINICAL_CONSTANTS$MIN_PAIRS_BIAS
            margin <- self$options$bias_margin
            has_reference <- !is.null(whole_section)
            rows <- list()
            skipped <- character(0)
            pooled_skipped <- character(0)
            add <- function(key, x, y, name, pooled, comparator, level = NULL, z = y, pair = FALSE) {
                r <- private$.biasRow(x, y, level, z, bounds = TRUE)
                r$key <- key
                r$name <- name
                r$pooled <- pooled
                r$comparator <- comparator
                # A pair of regions, not a region against the reference. A flag, not
                # the comparator's name: a region variable may be called "reference".
                r$pair <- pair
                rows[[length(rows) + 1]] <<- r
            }

            # The level each difference is regressed on for proportional bias: the
            # mean of the two measurements compared (Bland & Altman 1995), in both
            # designs. The reference value was used until 2026-10-19: its own error
            # made an unbiased region "change with the level", ever more often as n
            # grew. The mean of the OTHER regions was tried and dropped (release
            # review 2026-09-19): a site effect the regions share made unbiased
            # regions MATERIAL. Unequal errors still give a slope on the pair mean,
            # so it must agree with the slopes on each of the two measurements
            # (bounds = TRUE, in both designs), and it only stops a difference from
            # being ruled out.
            if (has_reference) {
                for (j in seq_len(k)) {
                    ok <- !is.na(whole_section) & !is.na(X[, j])
                    if (sum(ok) < min_pairs) {
                        skipped <- c(skipped, region_names[j])
                        next
                    }
                    add(j, X[ok, j], whole_section[ok], region_names[j], FALSE, "reference",
                        level = (X[ok, j] + whole_section[ok]) / 2)
                }
                # The mean of all regions matters when the protocol averages them;
                # opposite regional offsets cancel in it.
                if (k >= 2) {
                    region_mean <- rowMeans(X)
                    ok <- !is.na(whole_section) & is.finite(region_mean)
                    # The mean of several ordinal cores has many values, but its
                    # inputs are still ordinal: no slope when every input has few.
                    ordinal_inputs <- isTRUE(private$.ordinal) ||
                        (private$.fewValues(whole_section) && all(apply(X, 2, private$.fewValues)))
                    n_complete <- sum(ok)
                    bias_table$setNote("pooled_complete", sprintf(
                        .("The mean of all regions is compared with the reference only where every selected region was measured. %d case(s) lacked at least one region; %d case(s) qualify."),
                        sum(!ok), n_complete))
                    if (n_complete >= min_pairs) {
                        add(k + 1L, region_mean[ok], whole_section[ok], NA_character_, TRUE, "reference",
                            level = if (!ordinal_inputs) (region_mean[ok] + whole_section[ok]) / 2)
                    } else {
                        pooled_skipped <- .("Mean of all regions vs reference")
                        bias_table$setNote("pooled_skipped", sprintf(
                            .("Comparing the mean of all regions with the reference requires at least %d cases with all measurements."),
                            min_pairs))
                    }
                }
                n_planned <- k + (k >= 2)
            } else {
                # Without a reference EVERY PAIR of regions is compared, each
                # difference as a percentage of the mean of the two. Comparing each
                # region with the mean of the others spread one region's offset onto
                # the rest - with A and B agreeing exactly and C offset, all three were
                # called MATERIAL and A and B were to be calibrated - and its rows
                # could all lie inside the margin while two regions differed by up to
                # 2(k - 1)/k times it. With the first region's mean as the
                # denominator, swapping two regions could flip the verdict.
                skip_names <- if (any(grepl(" / ", region_names, fixed = TRUE)))
                    encodeString(region_names, quote = '"') else region_names
                key <- 0L
                for (a in seq_len(k - 1)) for (b in (a + 1):k) {
                    key <- key + 1L
                    ok <- !is.na(X[, a]) & !is.na(X[, b])
                    if (sum(ok) < min_pairs) {
                        skipped <- c(skipped, sprintf("%s / %s", skip_names[a], skip_names[b]))
                        next
                    }
                    pair_mean <- (X[ok, a] + X[ok, b]) / 2
                    add(key, X[ok, b], X[ok, a], region_names[b], FALSE, region_names[a], level = pair_mean, z = pair_mean, pair = TRUE)
                }
                n_planned <- k * (k - 1) / 2
            }

            # Three zones on the difference as a percentage of the comparison mean:
            # RULED OUT when the 90% Fieller CI lies inside the margin (two one-sided
            # tests, Schuirmann 1987; each comparison must pass, which needs no
            # multiplicity adjustment); MATERIAL when a two-sided CI adjusted for the
            # m planned comparisons (Bonferroni, 1 - 0.05/m = 95% for m = 1) lies
            # entirely beyond the margin (minimal-effect union-intersection test,
            # holding family-wise Type I error <= 5% even near margin = 0); otherwise
            # INCONCLUSIVE. m counts every planned comparison, also one too sparse to
            # make, so a missing comparison cannot loosen the adjustment.
            # A constant reference is one fixed number, not a reference.
            #
            # A difference that changes with the level (slope shown at p < 0.05 / m,
            # HC3, in the same direction on each of the two measurements and on
            # their mean) is also judged at the 5th and 95th percentiles
            # of the level (the mean of the two measurements): ruled out only if both
            # 90% CIs lie inside the margin (intersection-union). It is never made
            # MATERIAL by the slope, which with one reading per method cannot be
            # fully told from an unequal-error artefact (.levelFit).
            reference_constant <- has_reference && private$.isConstant(whole_section)
            not_judged <- reference_constant || isTRUE(private$.ordinal)
            m <- max(n_planned, 1)
            level_material <- 1 - 0.05 / m
            slope_gate <- 0.05 / m
            theta <- margin / 100
            for (i in seq_along(rows)) {
                r <- rows[[i]]
                ci90 <- private$.relCI(r, 0.90)
                ci_adj <- private$.relCI(r, level_material)
                rows[[i]]$rel_ci <- private$.relCI(r, 0.95)
                rows[[i]]$rel_ci90 <- ci90
                rows[[i]]$rel_ci_material <- ci_adj
                rows[[i]]$level_material <- level_material
                material <- !any(is.na(ci_adj)) && (min(ci_adj) > margin || max(ci_adj) < -margin)
                if (isTRUE(r$constant)) {
                    # Preserve the conservative check for identical recorded offsets.
                    # A sign test alone addresses casewise signs, not a ratio of means.
                    material <- material && r$n * log(0.5) <= log(0.025 / m) &&
                        (all(r$d - theta * abs(r$z) > 0) || all(r$d + theta * abs(r$z) < 0))
                }
                rows[[i]]$material <- !not_judged && material
                rel_eq <- !not_judged && !isTRUE(r$constant) && !any(is.na(ci90)) && all(abs(ci90) <= margin)
                rows[[i]]$rel_equivalent <- rel_eq
                rows[[i]]$equivalent <- rel_eq
                margin_abs <- margin / 100 * abs(r$ref_mean)
                rows[[i]]$margin_abs <- margin_abs
                # Error alone tilts the slope on the reference (or the second
                # region) down (-s_y^2 / var(y)) and on the region up (+s_x^2 /
                # var(x)): a difference changes with the level only when both agree
                # with the pair-mean slope shown in the table. Only a truly constant
                # measurement (1 unique value) has no slope of its own and cannot
                # contradict (a region stuck at one value against a varying reference
                # plainly changes with the level).
                same_way <- function(f, is_const) {
                    if (is.null(f)) return(is_const)
                    if (isTRUE(f$exact_linear)) return(sign(f$slope) == sign(r$prop$slope))
                    isTRUE(f$p < slope_gate) && sign(f$slope) == sign(r$prop$slope)
                }
                rows[[i]]$prop_shown <- !is.null(r$prop) && !is.na(r$rel) &&
                    (isTRUE(r$prop$exact_linear) || r$prop$p < slope_gate) &&
                    same_way(r$prop_ref, isTRUE(r$const_y)) && same_way(r$prop_reg, isTRUE(r$const_x))
                if (rows[[i]]$prop_shown) {
                    e90 <- private$.endCI(r$prop, 0.90)
                    rows[[i]]$end_ci90 <- e90
                    rows[[i]]$end_equivalent <- all(abs(e90) <= margin_abs)
                    rows[[i]]$equivalent <- rows[[i]]$equivalent && rows[[i]]$end_equivalent
                    # The 90% CI of the fitted difference lies entirely beyond the
                    # margin at the low and/or the high end (rows of e90). Not graded
                    # material (a slope alone can be exaggerated by unequal error),
                    # but agreement across the range is not supported: it used to read
                    # "neither ruled out nor shown" under "thresholds met, not
                    # confirmed" while both end CIs lay outside the margin (review
                    # 2026-12-23, IH-B).
                    end_beyond <- !not_judged & (e90[, 1] > margin_abs | e90[, 2] < -margin_abs)
                    # One or two high-level cases can carry the whole slope (skewed
                    # Ki-67, 10-20 cases: 3-5% false alarms with no level effect).
                    # An end counts as beyond only if it stays beyond, with the slope
                    # still shown, whichever single case is left out.
                    if (any(end_beyond) && !isTRUE(r$prop$exact_linear))
                        end_beyond <- end_beyond & private$.looBeyond(r$fit_d, r$fit_L, margin_abs, slope_gate)
                    rows[[i]]$end_beyond <- end_beyond
                }
            }

            # A margin finer than the steps the scores are recorded in (5% of a Ki67
            # mean of 3.4% is +/-0.17 points, against whole-percent scores): every
            # comparison stays inconclusive, and "more cases" is the only advice.
            # Said once, with the resolution, for the comparisons not ruled out.
            fine <- Filter(function(r) {
                if (isTRUE(r$equivalent) || isTRUE(r$material) || isTRUE(r$constant) ||
                    is.na(r$rel) || !is.finite(r$margin_abs)) return(FALSE)
                steps <- abs(r$d)[abs(r$d) > sqrt(.Machine$double.eps) * max(1, abs(r$ref_mean))]
                if (length(steps) == 0 || r$margin_abs >= min(steps)) return(FALSE)
                u <- sort(unique(c(0, round(steps, 8))))
                step <- min(diff(u))
                step > r$margin_abs && all(abs(steps / step - round(steps / step)) < 1e-4)
            }, rows)
            if (length(fine) > 0 && !reference_constant && !isTRUE(private$.ordinal)) {
                f <- fine[[1]]
                steps <- abs(f$d)[abs(f$d) > sqrt(.Machine$double.eps) * max(1, abs(f$ref_mean))]
                private$.addNotice("INFO", .("Margin finer than the recorded values"), sprintf(
                    .("A margin of %s%% of the comparison mean is \u00b1%s in the measurement's own units, smaller than the smallest non-zero difference recorded between paired measurements (%s). Ruling out a difference that small needs many cases and may be finer than matters clinically; check that the systematic difference margin suits this marker and its level."),
                    margin, signif(f$margin_abs, 2), signif(min(steps), 3)))
            }

            labels <- private$.biasLabels(region_names, has_reference)
            for (r in rows) {
                .fillRow(bias_table, r$key, private$.tableValues(list(
                    comparison = labels[[r$key]],
                    n = as.integer(r$n),
                    mean_diff = r$mean_diff,
                    ci_lower = r$ci[1], ci_upper = r$ci[2],
                    loa_lower = r$loa[1], loa_upper = r$loa[2],
                    loa_lower_lcl = r$loa_ci[1, 1], loa_lower_ucl = r$loa_ci[1, 2],
                    loa_upper_lcl = r$loa_ci[2, 1], loa_upper_ucl = r$loa_ci[2, 2],
                    p_value = r$p,
                    effect_size = r$g,
                    slope = if (is.null(r$prop)) NA_real_ else r$prop$slope,
                    slope_p = if (is.null(r$prop) || isTRUE(r$prop$exact_linear) || isTRUE(r$prop$exact_constant_diff)) "" else r$prop$p,
                    clinical_impact = private$.impactText(r, judged = !not_judged))))
            }
            # A planned comparison that could not be made keeps its row and says why.
            for (key in setdiff(unlist(bias_table$rowKeys), vapply(rows, `[[`, 1L, "key")))
                .blankRow(bias_table, key, list(comparison = labels[[key]]), "comparison", sprintf(
                    if (has_reference && key > k)
                        .("Comparing the mean of all regions with the reference requires at least %d cases with all measurements.")
                    else .("Not estimated: fewer than %d cases have both measurements."), min_pairs))

            # Keep missing comparisons separate from unavailable correlations.
            # The Bonferroni denominator still includes every planned comparison.
            coverage <- NULL
            n_skipped <- length(skipped) + length(pooled_skipped)
            if (n_skipped > 0L) {
                coverage <- sprintf(
                    if (has_reference)
                        .("We evaluated %d of %d planned comparisons with the reference and skipped %d because fewer than %d cases had the required measurements.")
                    else
                        .("We evaluated %d of %d planned region pairs and skipped %d because fewer than %d cases had both measurements."),
                    length(rows), n_planned, n_skipped, min_pairs)
                if (length(pooled_skipped) > 0L)
                    coverage <- paste(coverage, .("The mean of all regions could not be compared with the reference."))
            }

            if (isTRUE(private$.ordinal) && length(rows) > 0) {
                bias_table$setNote("ordinal_unjudged", .("The measurements look like an ordinal score or coarsely binned values, so the continuous percentage-margin rules (90% equivalence CI and Bonferroni materiality CI) were not applied. Assess agreement with weighted kappa or category agreement."))
            } else if (m > 1 && length(rows) > 0) {
                bias_table$setNote("multiplicity", paste(c(sprintf(
                    .("%d paired comparisons are reported; the p-values test against zero and are unadjusted. With a margin of %s%% of the comparison mean, a difference is ruled out when its 90%% CI lies within the margin (two one-sided tests) and shown to be material when its Bonferroni-adjusted %s%% CI lies entirely beyond the margin; otherwise it is inconclusive."),
                    length(rows), margin, private$.levelText(level_material)),
                    if (length(c(skipped, pooled_skipped)) > 0) .("The adjustment also counts the comparisons that could not be made.")),
                    collapse = " "))
            } else if (m == 1 && length(rows) > 0) {
                bias_table$setNote("multiplicity", sprintf(
                    .("With a margin of %s%% of the comparison mean, a difference is ruled out when its 90%% CI lies within the margin (two one-sided tests) and shown to be material when its 95%% CI lies entirely beyond the margin; otherwise it is inconclusive. The p-value tests against zero."),
                    margin))
            }
            if (length(rows) > 0) {
                bias_table$setNote("fieller", .("The CIs of the percentage difference are Fieller intervals for the ratio of means, which allow for the uncertainty in the comparison mean."))
                if (!has_reference)
                    bias_table$setNote("pairwise", if (!is.null(coverage)) coverage else .("Without a reference every pair of regions is compared, and each difference is a percentage of the mean of the two regions; the regions are judged to agree only when every pair is ruled out."))
                bias_table$setNote("loa_ci", .("Hedges' g uses paired measurements. Confidence intervals for the limits of agreement (LoA) use the approximate standard error of Bland & Altman (1999), SD x sqrt(1/n + 1.96^2 / (2(n - 1))). They are wide in small samples."))
                bias_table$setNote("loa", if (has_reference)
                    .("Mean difference = region minus reference. Limits of agreement (Bland & Altman 1986): 95% of individual differences are expected between these bounds if the differences are roughly normal.")
                  else
                    .("Mean difference = the first-named region minus the second. Limits of agreement (Bland & Altman 1986): 95% of individual differences are expected between these bounds if the differences are roughly normal."))
            } else if (!has_reference) {
                bias_table$setNote("loa", .("Too few cases have paired regional measurements to compare the regions."))
            }
            n_constant <- sum(vapply(rows, function(r) isTRUE(r$constant), logical(1)))
            if (n_constant > 0L) {
                coverage <- paste(c(coverage, sprintf(
                    .("For %d of %d comparisons with constant paired differences, the raw mean difference is descriptive. Its paired test, confidence interval and limits of agreement are unavailable."),
                    n_constant, length(rows))), collapse = " ")
                bias_table$setNote("constant", .("When the recorded difference is identical in every case, the raw difference has no p-value, effect size, confidence interval or limits of agreement. An identical difference is never ruled out. A nonzero constant offset is material only if the adjusted percentage interval exceeds the margin and the casewise offsets consistently exceed it at the adjusted sign-test level."))
            }
            if (any(vapply(rows, function(r) !isTRUE(r$constant) && !is.na(r$rel) && any(is.na(r$rel_ci90)), logical(1)))) {
                bias_table$setNote("fieller_na", .("The percentage confidence interval is unavailable when the comparison mean cannot be distinguished from zero or the paired ratio has no residual variability. Such a difference is inconclusive."))
            }
            if (length(rows) > 0) {
                bias_table$setNote("slope", paste(.("Proportional bias:"), private$.levelMethodText(has_reference)))
                if (any(vapply(rows, function(r) is.null(r$prop), logical(1))))
                    bias_table$setNote("slope_blank", .("A blank slope means that no level check was possible: fewer than 5 cases or 5 distinct levels, or both measurements with fewer than 5 distinct values (an ordinal score has no meaningful slope), or the same difference in every case."))
                if (any(vapply(rows, function(r) !is.null(r$prop) && (isTRUE(r$prop$exact_linear) || isTRUE(r$prop$exact_constant_diff)), logical(1))))
                    bias_table$setNote("slope_exact", .("A blank slope p-value with a reported slope indicates a deterministic (exact linear) relation with zero residual variance, so no standard error or p-value is computed."))
                if (any(vapply(rows, function(r) isTRUE(r$prop_shown), logical(1))))
                    bias_table$setNote("loa_level", .("Where the slope was shown, the pooled limits of agreement do not give 95% coverage at each measurement level. Level-specific agreement needs a model for the mean and spread of the differences."))
            }
            if (reference_constant) {
                bias_table$setNote("reference_constant", .("The reference has the same value in every case, so these differences compare the regions with one fixed number; none is judged material."))
            }
            if (length(skipped) > 0) {
                bias_table$setNote("skipped", private$.noteSafe(sprintf(
                    if (has_reference) .("Regions with fewer than %d paired values are not tested: %s.")
                    else .("Pairs of regions with fewer than %d paired values are not tested: %s."),
                    min_pairs, paste(skipped, collapse = ", "))))
            }

            private$.bias_stats <- list(
                rows = rows,
                skipped = c(skipped, pooled_skipped),
                coverage = coverage,
                any_material = any(vapply(rows, function(r) isTRUE(r$material), logical(1))),
                any_level_beyond = any(vapply(rows, private$.levelBeyond, logical(1))),
                all_equivalent = length(rows) > 0 && length(c(skipped, pooled_skipped)) == 0 &&
                    all(vapply(rows, function(r) isTRUE(r$equivalent), logical(1))),
                reference_constant = reference_constant)
        },

        # Clinical impact = the zone of the decision rule at bias_margin, with the
        # 90% CI the rule reads. Fixed 5% / 15% bands contradicted the verdict
        # whenever bias_margin was not 5, and a 95% CI beside the zone could cross
        # the margin of a row the 90% CI rules out. The Bonferroni CI of the
        # "material" zone contains the 90% CI, so the interval shown agrees with
        # every zone. A constant reference is not judged (the verdict is
        # "insufficient").
        .impactText = function(r, judged = TRUE) {
            if (is.na(r$rel)) return(.("Not assessable (comparison mean near zero)"))
            margin <- self$options$bias_margin
            rel <- sprintf("%+.1f", r$rel)
            zone <- if (!judged) "none" else if (isTRUE(r$material)) "material"
                    else if (isTRUE(r$equivalent)) "within" else "open"
            if (isTRUE(r$constant)) {
                return(switch(zone,
                    material = sprintf(.("%s%%, identical raw difference in every case (%s%% CI %s%% to %s%%): beyond the %s%% margin"),
                        rel, private$.levelText(r$level_material), sprintf("%.1f", r$rel_ci_material[1]),
                        sprintf("%.1f", r$rel_ci_material[2]), margin),
                    open = sprintf(.("%s%%, identical in every case: its precision cannot be estimated, so it is not ruled out at the %s%% margin"), rel, margin),
                    sprintf(.("%s%%, identical in every case"), rel)))
            }
            # A difference that changes with the level: both ends in the marker's own
            # units (points of Ki67 %, H-score units) at the level where they apply,
            # beside the margin in the same units - a percentage of the cohort mean
            # hides where on the scale it fails.
            # The slope explains why a row is not ruled out; a row material by its
            # average keeps the average-difference text.
            if (isTRUE(r$prop_shown) && zone != "material") {
                end <- private$.endValues(r)
                if (zone == "open" && private$.levelBeyond(r)) {
                    first <- if (isTRUE(r$prop$exact_linear))
                        sprintf(.("Changes linearly with the level (exact relation, no residual): %s at %s, %s at %s."),
                                end$fit[1], end$at[1], end$fit[2], end$at[2])
                    else
                        sprintf(.("Changes with the level (the mean of the two measurements): %s at %s (90%% CI %s to %s), %s at %s (90%% CI %s to %s)."),
                                end$fit[1], end$at[1], end$ci[1, 1], end$ci[1, 2],
                                end$fit[2], end$at[2], end$ci[2, 1], end$ci[2, 2])
                    return(paste(first, private$.beyondSentence(r, table = TRUE)))
                }
                if (zone == "open") {
                    if (isTRUE(r$end_equivalent)) {
                        ci <- r$rel_ci90
                        if (!is.null(ci) && !any(is.na(ci))) {
                            use_mat <- (min(ci) > margin || max(ci) < -margin) &&
                                !is.null(r$rel_ci_material) && !any(is.na(r$rel_ci_material))
                            disp_ci <- if (use_mat) r$rel_ci_material else ci
                            disp_ci_txt <- private$.fmtEdge(disp_ci, c(margin, -margin), 1L)
                            disp_lev <- if (use_mat) private$.levelText(r$level_material) else "90"
                            return(sprintf(.("Changes with the level (the mean of the two measurements): %s at %s, %s at %s (both 90%% CIs within \u00b1%s), but overall average %s%% (%s%% CI %s%% to %s%%) is inconclusive at the %s%% margin"),
                                           end$fit[1], end$at[1], end$fit[2], end$at[2], end$margin,
                                           rel, disp_lev, disp_ci_txt[1], disp_ci_txt[2], margin))
                        }
                        return(sprintf(.("Changes with the level (the mean of the two measurements): %s at %s, %s at %s (both 90%% CIs within \u00b1%s), but overall percentage CI is unavailable; inconclusive at the %s%% margin"),
                                       end$fit[1], end$at[1], end$fit[2], end$at[2], end$margin, margin))
                    }
                    if (isTRUE(r$prop$exact_linear)) {
                        return(sprintf(.("Changes linearly with the level (exact relation, no residual): %s at %s, %s at %s; inconclusive at the \u00b1%s margin"),
                                       end$fit[1], end$at[1], end$fit[2], end$at[2], end$margin))
                    }
                    return(sprintf(.("Changes with the level (the mean of the two measurements): %s at %s (90%% CI %s to %s), %s at %s (90%% CI %s to %s); inconclusive at the \u00b1%s margin"),
                                   end$fit[1], end$at[1], end$ci[1, 1], end$ci[1, 2],
                                   end$fit[2], end$at[2], end$ci[2, 1], end$ci[2, 2], end$margin))
                }
                return(switch(zone,
                    within = sprintf(.("Changes with the level (the mean of the two measurements): %s at %s, %s at %s (margin \u00b1%s); ruled out, both 90%% CIs within the margin"),
                                     end$fit[1], end$at[1], end$fit[2], end$at[2], end$margin),
                    sprintf(.("Changes with the level (the mean of the two measurements): %s at %s, %s at %s"), end$fit[1], end$at[1], end$fit[2], end$at[2])))
            }
            # A material row shows the interval the decision used (95% or Bonferroni
            # over the comparisons); an inconclusive row whose 90% CI lies completely
            # outside the margin also shows the materiality CI that straddled it so
            # the displayed interval explains why the row is inconclusive.
            ci90 <- r$rel_ci90
            show_mat_open <- zone == "open" && !is.null(ci90) && !any(is.na(ci90)) &&
                (min(ci90) > margin || max(ci90) < -margin) &&
                !is.null(r$rel_ci_material) && !any(is.na(r$rel_ci_material))
            ci <- if (zone == "material" || show_mat_open) r$rel_ci_material else ci90
            if (is.null(ci) || any(is.na(ci))) return(sprintf(.("%s%% of the comparison mean"), rel))
            lohi <- private$.fmtEdge(ci, c(margin, -margin), 1L)
            lo <- lohi[1]
            hi <- lohi[2]
            switch(zone,
                material = sprintf(.("%s%% (%s%% CI %s%% to %s%%): shown to exceed the %s%% margin"), rel, private$.levelText(r$level_material), lo, hi, margin),
                within = sprintf(.("%s%% (90%% CI %s%% to %s%%): ruled out, within the %s%% margin"), rel, lo, hi, margin),
                open = if (show_mat_open)
                    sprintf(.("%s%% (%s%% CI %s%% to %s%%): inconclusive at the %s%% margin"), rel, private$.levelText(r$level_material), lo, hi, margin)
                else
                    sprintf(.("%s%% (90%% CI %s%% to %s%%): inconclusive at the %s%% margin"), rel, lo, hi, margin),
                sprintf(.("%s%% (90%% CI %s%% to %s%%)"), rel, lo, hi))
        },

        .analyzeVarianceComponents = function(whole_section, biopsy_data) {
            # Variance components from a TWO-WAY random-effects decomposition,
            #
            #     value_ij = mu + case_i + method_j + e_ij
            #
            # on the same complete-case matrix as the ICC. Expected mean squares
            # for the balanced two-way random model give
            #     sigma^2_case   = (MS_case   - MS_error) / k
            #     sigma^2_method = (MS_method - MS_error) / n
            #     sigma^2_error  =  MS_error
            # which sum to the total variance, so the percentages sum to 100.
            has_reference <- !is.null(whole_section)
            variance_table <- self$results$variancetable

            info <- private$.icc_info
            if (is.null(info)) info <- private$.calculateICC(whole_section, biopsy_data)
            Y <- info$Y
            n <- nrow(Y)
            k <- ncol(Y)

            insufficient <- function(msg) {
                variance_table$setNote("vc", msg)
                for (r in 1:4) {
                    variance_table$setRow(rowKey = r, values = private$.tableValues(list(
                        variance = NA_real_, percentage = NA_real_,
                        contribution = .("Not estimable")
                    )))
                }
            }

            # The same minimum as the ICC from the same mean squares (a full
            # decomposition used to be shown from 2-4 cases beside "ICC not
            # estimable: needs at least 5").
            min_n <- private$.CLINICAL_CONSTANTS$MIN_CASES_ANALYSIS
            # The reason that applies: with every region measured in too few cases
            # the note used to say "8 case(s) qualify" beside "need at least 5".
            if (k < 2) {
                insufficient(if (length(info$dropped) > 0)
                    private$.noteSafe(sprintf(.("Variance components need at least two measurements, each available in at least %d cases; regional measurements with fewer values were left out: %s."),
                                              min_n, paste(info$dropped, collapse = ", ")))
                  else .("Variance components need at least two measurements per case."))
                return()
            }
            if (n < min_n) {
                insufficient(sprintf(.("Variance components need at least %d cases with every measurement, measured by at least 2 methods; %d case(s) qualify."), min_n, n))
                return()
            }
            ms <- private$.meanSquares(Y)
            # Identical values everywhere: floating-point residue used to be
            # reported as "100% High sampling variability".
            if (ms$sst <= 1e-12 * max(1, sum(Y^2))) {
                insufficient(.("No variability in the data: every measurement has the same value, so there is nothing to decompose."))
                return()
            }

            var_case   <- (ms$msr - ms$mse) / k
            var_method <- (ms$msc - ms$mse) / n
            var_error  <- ms$mse

            trunc_case <- var_case < 0
            trunc_method <- var_method < 0
            var_case   <- max(var_case, 0)
            var_method <- max(var_method, 0)
            total_variance <- var_case + var_method + var_error

            notes <- sprintf(
                .("Two-way random-effects decomposition (value = case + method + error) on %d cases measured by %d methods; components sum to the total variance."),
                n, k)
            if (info$n_incomplete > 0)
                notes <- paste(notes, sprintf(
                    .("%d case(s) with an incomplete set of measurements were excluded."), info$n_incomplete))
            if (length(info$dropped) > 0)
                notes <- paste(notes, sprintf(
                    .("Regional measurements with fewer than %d values were left out: %s."),
                    min_n, paste(info$dropped, collapse = ", ")))
            if (trunc_case && trunc_method) {
                notes <- paste(notes,
                    .("The case and method variance estimates were negative and have been truncated to zero."))
            } else if (trunc_case) {
                notes <- paste(notes,
                    .("The case variance estimate was negative and has been truncated to zero."))
            } else if (trunc_method) {
                notes <- paste(notes,
                    .("The method variance estimate was negative and has been truncated to zero."))
            }
            notes <- paste(notes, .("Every share depends on how much the cases differ from one another, and the share labels are descriptive cut-offs, not clinical sizes: judge how much the measurements disagree from the within-case CV, and a systematic offset from the Sampling Bias Analysis table."))
            variance_table$setNote("vc", private$.noteSafe(notes))

            pct <- function(x) if (total_variance > 0) x / total_variance * 100 else NA_real_
            case_pct   <- pct(var_case)
            error_pct  <- pct(var_error)
            method_pct <- pct(var_method)
            private$.vc_shares <- c(case = case_pct, within = error_pct, method = method_pct)

            variance_table$setRow(rowKey = 1L, values = private$.tableValues(list(
                component = .("Between-Case Variance"),
                variance = var_case,
                percentage = case_pct / 100,  # proportions: the column is `format: pc`
                contribution = ifelse(!is.na(case_pct) && case_pct >= 60, .("Major contributor"),
                                     ifelse(!is.na(case_pct) && case_pct >= 30, .("Moderate contributor"), .("Minor contributor")))
            )))
            variance_table$setRow(rowKey = 2L, values = private$.tableValues(list(
                component = .("Within-Case Variance (Sampling)"),
                variance = var_error,
                percentage = error_pct / 100,
                # A share, like the method row: it depends on the spread of the cohort
                # ("Low sampling variability" sat beside a High within-case CV).
                contribution = ifelse(!is.na(error_pct) && error_pct >= 30, .("Large share of total variance"),
                                     ifelse(!is.na(error_pct) && error_pct >= 15, .("Moderate share of total variance"), .("Small share of total variance")))
            )))
            variance_table$setRow(rowKey = 3L, values = private$.tableValues(list(
                component = if (has_reference) .("Method Variance") else .("Regional Method Variance"),
                variance = var_method,
                percentage = method_pct / 100,
                # A share of the total variance, not a clinical size: with widely
                # spread cases a 15% offset is a small share ("Negligible method
                # differences" sat beside a NOT ADEQUATE verdict).
                contribution = ifelse(!is.na(method_pct) && method_pct >= 20, .("Large share of total variance"),
                                     ifelse(!is.na(method_pct) && method_pct >= 10, .("Moderate share of total variance"), .("Small share of total variance")))
            )))
            variance_table$setRow(rowKey = 4L, values = private$.tableValues(list(
                component = .("Total Variance"),
                variance = total_variance,
                percentage = 1,
                contribution = .("Sum of all variance components")
            )))
        },

        # Under the balanced normal consistency model, MS_case / MS_error is
        # theta * F(n - 1, (n - 1)(k - 1)). Average the width of the same exact
        # F interval used by .iccFromMatrix over that sampling distribution.
        # Bonett's large-sample width can be too small at high ICC with k = 2.
        .iccExpectedWidth = function(n, k, rho) {
            if (n < 2 || k < 2) return(NA_real_)
            df1 <- n - 1
            df2 <- df1 * (k - 1)
            q_upper <- stats::qf(0.975, df1, df2)
            q_reverse <- stats::qf(0.975, df2, df1)
            theta <- (1 + (k - 1) * rho) / (1 - rho)
            stats::integrate(function(p) {
                f <- theta * stats::qf(p, df1, df2)
                lower_f <- f / q_upper
                upper_f <- f * q_reverse
                # Equivalent to upper ICC - lower ICC, without subtracting
                # two numbers very close to 1 when the planning ICC is high.
                k * (1 / (lower_f + k - 1) - 1 / (upper_f + k - 1))
            }, 0, 1, rel.tol = 1e-7, subdivisions = 200L)$value
        },

        .iccPrecisionN = function(k, rho, width) {
            lower <- private$.CLINICAL_CONSTANTS$MIN_CASES_ANALYSIS
            if (private$.iccExpectedWidth(lower, k, rho) <= width)
                return(as.integer(lower))
            # Bonett (2002) supplies a starting bracket, not the final answer.
            q <- 8 * stats::qnorm(0.975)^2 * (1 - rho)^2 *
                (1 + (k - 1) * rho)^2 / (k * (k - 1))
            upper <- max(lower + 1, ceiling(q / width^2 + 1))
            while (private$.iccExpectedWidth(upper, k, rho) > width)
                upper <- 2 * upper
            while (upper - lower > 1) {
                middle <- floor((upper + lower) / 2)
                if (private$.iccExpectedWidth(middle, k, rho) <= width)
                    upper <- middle
                else lower <- middle
            }
            as.integer(upper)
        },

        .performSampleSizePlanning = function() {
            table <- self$results$samplesizetable
            labels <- private$.sampleSizeLabels()
            private$.ss_done <- TRUE
            info <- private$.icc_info
            k <- if (is.null(info)) 0 else info$k
            n <- if (is.null(info)) 0 else info$n
            if (k < 2) {
                reason <- if (!is.null(info) && length(info$dropped) > 0)
                    private$.noteSafe(sprintf(.("Sample-size planning needs at least two measurements, each available in at least %d cases; regional measurements with fewer values were left out: %s."),
                                              private$.CLINICAL_CONSTANTS$MIN_CASES_ANALYSIS, paste(info$dropped, collapse = ", ")))
                  else .("Sample-size planning needs at least two measurements per case.")
                table$setNote("bonett", reason)
                for (i in unlist(table$rowKeys))
                    .blankRow(table, i, list(scenario = labels[i]), "scenario", reason)
                return()
            }
            # This model plans consistency precision, so the observed planning
            # value is ICC(3,1), not the absolute-agreement ICC(2,1).
            observed <- if (!is.null(info$result)) info$result$consistency$value else NA_real_
            for (i in seq_along(labels)) {
                rho <- c(0.75, 0.90, observed)[i]
                if (!is.finite(rho) || rho <= 0 || rho >= 1) {
                    .blankRow(table, i, list(scenario = labels[i]), "scenario",
                        .("Not estimated: the observed ICC(3,1) is not available or does not lie between 0 and 1."))
                    next
                }
                .fillRow(table, i, private$.tableValues(list(
                    scenario = labels[i],
                    planning_icc = rho,
                    width_current = private$.iccExpectedWidth(n, k, rho),
                    n_w20 = private$.iccPrecisionN(k, rho, 0.20),
                    n_w10 = private$.iccPrecisionN(k, rho, 0.10))))
            }
            note <- sprintf(
                .("Planning for the consistency ICC, ICC(3,1), with k = %d measurements per case and a 95%% confidence interval; this analysis has %d complete cases. Bonett (2002) provides the starting approximation, refined here by numerical integration of the exact F-interval width under a balanced normal ANOVA model. The required size is the smallest number of cases, at least 5, whose expected interval width meets the target. Some studies will obtain wider intervals: this is expected-width planning, not an assurance calculation or a hypothesis test. Systematic offsets affect the absolute-agreement ICC(2,1), whose precision needs separate planning."),
                k, n)
            if (n < 2)
                note <- paste(note, .("The expected width at the current size is blank because fewer than 2 cases have every measurement."))
            a <- if (!is.null(info$result)) info$result$agreement else NULL
            if (!is.null(a) && !is.na(a$lower) && !is.na(a$upper))
                note <- paste(note, sprintf(.("In these data the 95%% CI of ICC(2,1) has width %s."), sprintf("%.3f", a$upper - a$lower)))
            table$setNote("bonett", note)
        },

        # Compartments of the Spatial Region ID with enough cases, and the ones
        # skipped - one rule for the spatial table, the comparison table, the
        # tests and the plot (they used to use minimums of 2, 3 and 2).
        .compartments = function(spatial_regions) {
            min_n <- private$.CLINICAL_CONSTANTS$MIN_CASES_COMPARTMENT
            sr <- as.character(spatial_regions)
            # A blank label is a missing compartment: as a list name it cannot be
            # looked up, and the comparison table aborted on it.
            sr[!is.na(sr) & !nzchar(trimws(sr))] <- NA
            # Level order, the order set in jamovi (tables and plot used to follow
            # first appearance and the alphabet); a character state saved by an
            # earlier version keeps first appearance.
            levels_seen <- if (is.factor(spatial_regions)) intersect(levels(spatial_regions), sr[!is.na(sr)])
                           else unique(sr[!is.na(sr)])
            counts <- vapply(levels_seen, function(r) sum(sr == r, na.rm = TRUE), integer(1))
            small <- counts < min_n
            list(keep = levels_seen[!small], min_n = min_n, labels = sr, n_missing = sum(is.na(sr)),
                 skipped = if (any(small))
                     paste(sprintf("%s (n = %d)", levels_seen[small], counts[small]), collapse = ", ")
                 else NULL)
        },

        # The compartments that have rows: every level, in the order set in jamovi.
        # A blank label is a missing compartment.
        .compartmentLevels = function() {
            spatial_id <- self$options$spatial_id
            if (is.null(spatial_id) || !(spatial_id %in% names(self$data))) return(character(0))
            lv <- levels(as.factor(self$data[[spatial_id]]))
            lv[!is.na(lv) & nzchar(trimws(lv))]
        },

        .compartmentMetrics = function() {
            c(list(icc = .("ICC(2,1) - absolute agreement"), cv = .("Within-case CV (%)")),
              if (!is.null(self$options$wholesection)) list(bias = .("Mean Bias (mean of regions - reference)")))
        },

        .compartmentTestLabels = function() {
            list(cv = .("Kruskal-Wallis test (per-case CV)"),
                 cv_spread = .("Brown-Forsythe test (spread of per-case CV)"),
                 level = .("Kruskal-Wallis test (per-case means)"))
        },

        # Why a compartment keeps blank cells.
        .notAnalyzedText = function(region, groups) {
            if (region %in% groups$keep)
                return(.("Not analyzed: no other compartment has enough cases to compare with."))
            .fmt(.("Not analyzed: {n} usable case(s), fewer than the minimum of {min_n}."),
                 n = sum(groups$labels == region, na.rm = TRUE), min_n = groups$min_n)
        },

        # Cases without a Spatial Region ID are left out of every compartment
        # output; the count is stated where it happens.
        .missingCompartmentNote = function(table, groups) {
            if (groups$n_missing > 0)
                table$setNote("missing_id", sprintf(
                    .("%d cases without a Spatial Region ID are left out of the compartment analysis."), groups$n_missing))
        },

        .analyzeSpatialHeterogeneity = function(whole_section, biopsy_data, spatial_regions) {
            spatial_table <- self$results$spatialanalysistable

            groups <- private$.compartments(spatial_regions)
            private$.missingCompartmentNote(spatial_table, groups)
            analyzed <- if (length(groups$keep) >= 2) groups$keep
            for (region in setdiff(private$.compartmentLevels(), analyzed))
                .blankRow(spatial_table, region,
                          list(region = private$.cellSafe(region), n_cases = sum(groups$labels == region, na.rm = TRUE)),
                          "region", private$.notAnalyzedText(region, groups))
            if (length(groups$keep) < 2) {
                spatial_table$setNote("too_few_regions", sprintf(
                    .("Spatial analysis needs at least 2 compartments with %d or more cases each; the Spatial Region ID variable supplies %d."),
                    groups$min_n, length(groups$keep)))
                return()
            }

            has_reference <- !is.null(whole_section)
            cv_thr <- self$options$cv_threshold
            for (region in groups$keep) {
                mask <- !is.na(groups$labels) & groups$labels == region
                region_ws <- if (has_reference) whole_section[mask] else NULL
                region_bd <- biopsy_data[mask, , drop = FALSE]

                # CV per case, then averaged - pooling every measurement of every
                # case would measure between-patient spread, not heterogeneity
                # within a case, and invert the ranking of compartments.
                # Case-weighted mean (matching compartmentTests per-case summaries).
                comp_mat <- if (has_reference) cbind(region_ws, as.matrix(region_bd)) else as.matrix(region_bd)
                region_mean <- mean(rowMeans(comp_mat, na.rm = TRUE), na.rm = TRUE)
                case_cvs <- private$.perCaseCV(region_ws, region_bd, has_reference, private$.cv_floor)
                region_cv <- private$.rmsCV(case_cvs)
                heterogeneity_level <- if (is.na(region_cv)) .("Not estimable") else
                    if (isTRUE(private$.ordinal)) .("Not graded: ordinal or binned values") else
                    if (region_cv <= cv_thr / 2) .("Low") else
                    if (region_cv <= cv_thr) .("Moderate") else .("High")

                spatial_table$setRow(rowKey = region, values = private$.tableValues(list(
                    region = private$.cellSafe(region),
                    n_cases = as.integer(sum(mask)),
                    n_cv = as.integer(sum(!is.na(case_cvs))),
                    mean_value = region_mean,
                    cv_percent = region_cv / 100,  # proportion: the column is `format: pc`
                    heterogeneity_level = heterogeneity_level
                )))
            }
            if (!isTRUE(private$.ordinal)) spatial_table$setNote("cv_bands", sprintf(
                .("Heterogeneity level grades the within-case CV (root mean square over the compartment's cases) against your %1$s%% threshold: Low at or below %2$s%%, Moderate up to %1$s%%, High above it."),
                private$.fmtNum(cv_thr), private$.fmtNum(cv_thr / 2)))
            spatial_table$setNote("cv_level", .("A CV depends on the level, so compartments with different mean levels can differ in CV with the same absolute scatter."))
        },

        .generateHeterogeneityPlots = function(whole_section, biopsy_data, spatial_regions = NULL, study_design = "reference_based") {
            # Plot-ready state only, each image the smallest frame it draws, so a
            # redraw from a saved .omv needs nothing from .run(): the analysed
            # values for the box plot, per-case mean and CV for the variability
            # plot, per-compartment mean and CV for the spatial plot. Hidden plots
            # get no state: it would only be saved in the .omv, and showing them
            # re-runs the analysis anyway.
            analysis_type <- self$options$analysis_type
            if (!(self$options$show_variability_plots || analysis_type %in% c("variability", "comprehensive")))
                return()
            has_reference <- !is.null(whole_section)
            self$results$biopsyplot$setState(list(
                whole_section = whole_section,
                biopsy_data = as.data.frame(biopsy_data),
                ref_label = if (has_reference) sprintf(.("%s (reference)"), self$options$wholesection) else NULL))

            m <- as.matrix(biopsy_data)
            if (has_reference) m <- cbind(whole_section, m)
            cv <- private$.perCaseCV(whole_section, biopsy_data, has_reference, private$.cv_floor)
            ok <- !is.na(cv)
            if (any(ok))
                self$results$variabilityplot$setState(list(
                    cases = data.frame(Mean = rowMeans(m, na.rm = TRUE)[ok], CV_Percent = cv[ok]),
                    n_hidden = sum(!ok & rowSums(!is.na(m)) >= 2),
                    ordinal = isTRUE(private$.ordinal)))

            if (is.null(spatial_regions)) return()
            groups <- private$.compartments(spatial_regions)
            if (length(groups$keep) < 2) return()
            spatial_df <- do.call(rbind, lapply(groups$keep, function(region) {
                mask <- !is.na(groups$labels) & groups$labels == region
                ws <- if (has_reference) whole_section[mask] else NULL
                bd <- biopsy_data[mask, , drop = FALSE]
                comp_mat <- if (has_reference) cbind(ws, as.matrix(bd)) else as.matrix(bd)
                data.frame(Region = region,
                           Mean_WS = mean(rowMeans(comp_mat, na.rm = TRUE), na.rm = TRUE),
                           CV = private$.rmsCV(private$.perCaseCV(ws, bd, has_reference, private$.cv_floor)),
                           Ordinal = isTRUE(private$.ordinal),
                           stringsAsFactors = FALSE)
            }))
            self$results$spatialplot$setState(spatial_df)
        },

        .biopsyplot = function(image, ggtheme, theme, ...) {
            if (is.null(image$state))
                return(FALSE)
            if (!requireNamespace('ggplot2', quietly = TRUE))
                return(FALSE)

            data <- image$state
            X <- as.matrix(data$biopsy_data)
            has_reference <- length(data$whole_section) > 0
            # Regions are labelled with their variable names. A state saved by an
            # earlier version has no ref_label; make.unique() keeps the factor
            # valid if a name repeats.
            ref_label <- if (is.null(data$ref_label)) .("Reference") else data$ref_label
            methods <- make.unique(c(if (has_reference) ref_label, colnames(X)))
            values <- c(if (has_reference) data$whole_section, as.vector(X))
            plot_df <- data.frame(
                Method = factor(rep(methods, each = nrow(X)), levels = methods),
                Value = values
            )
            plot_df <- plot_df[!is.na(plot_df$Value), ]

            p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = Method, y = Value, color = Method)) +
                # Outliers are among the jittered points already (drawn twice
                # before), and height = 0 keeps every point at its measured value.
                ggplot2::geom_boxplot(alpha = 0.7, outlier.shape = NA) +
                ggplot2::geom_jitter(width = 0.2, height = 0, alpha = 0.5) +
                ggplot2::labs(
                    title = if (has_reference) .("Regional vs Reference Measurements") else .("Inter-Regional Measurements"),
                    subtitle = .("Distribution of IHC biomarker values across tissue regions"),
                    x = .("Measurement Location"),
                    y = .("Biomarker Value"),
                    color = .("Method")
                ) +
                ggtheme +
                # After ggtheme: jamovi's ggtheme is a complete theme that resets an
                # earlier theme() and drops vjust from axis.text.x. The x axis
                # already names each box, so the colour legend is not needed.
                ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1),
                               legend.position = "none")
            print(p)
            TRUE
        },

        .variabilityplot = function(image, ggtheme, theme, ...) {
            if (is.null(image$state))
                return(FALSE)
            if (!requireNamespace('ggplot2', quietly = TRUE))
                return(FALSE)

            data <- image$state
            cv_thr <- self$options$cv_threshold
            # No case with a CV (or a state saved by an earlier version): nothing to plot.
            if (!is.data.frame(data$cases) || nrow(data$cases) == 0) return(FALSE)
            n_hidden <- data$n_hidden

            # CV against the case mean, not against row order: a trend line across
            # arbitrary row numbers implied a pattern with no meaning, while this
            # view shows where the CV becomes unstable (near-zero means).
            variability_df <- data$cases
            is_ord <- isTRUE(data$ordinal)
            p <- ggplot2::ggplot(variability_df, ggplot2::aes(x = Mean, y = CV_Percent)) +
                ggplot2::geom_point(color = "steelblue", alpha = 0.7)
            if (!is_ord) {
                p <- p +
                    ggplot2::geom_hline(yintercept = c(cv_thr / 2, cv_thr), linetype = "dashed", alpha = 0.7) +
                    ggplot2::annotate("text", x = Inf, y = cv_thr / 2, hjust = 1.05,
                                     label = sprintf(.("%s%% CV (threshold/2)"), private$.fmtNum(cv_thr / 2)), vjust = -0.5) +
                    ggplot2::annotate("text", x = Inf, y = cv_thr, hjust = 1.05,
                                     label = sprintf(.("%s%% CV threshold"), private$.fmtNum(cv_thr)), vjust = -0.5)
            }
            p <- p +
                ggplot2::labs(
                    title = .("Sampling Variability Analysis"),
                    subtitle = if (is_ord)
                        .("Per-case coefficient of variation (ungraded: ordinal or binned values)")
                    else
                        .("Per-case coefficient of variation against the case mean"),
                    x = .("Case mean (biomarker value)"),
                    y = .("Coefficient of Variation (%)"),
                    caption = if (n_hidden > 0) sprintf(.("%d case(s) with a mean near zero are not shown: their CV is unstable."), n_hidden) else NULL
                ) +
                ggtheme
            print(p)
            TRUE
        },

        .spatialplot = function(image, ggtheme, theme, ...) {
            # One row per compartment (Region, Mean_WS, CV), in the tables' order;
            # a state saved by an earlier version is not a data frame.
            region_stats <- image$state
            if (!is.data.frame(region_stats) || nrow(region_stats) < 2)
                return(FALSE)
            if (!requireNamespace('ggplot2', quietly = TRUE))
                return(FALSE)

            is_ord <- "Ordinal" %in% names(region_stats) && isTRUE(region_stats$Ordinal[1])
            region_stats$Label <- ifelse(is.na(region_stats$CV), .("CV not estimable"),
                                         sprintf(.("CV: %s%%"), round(region_stats$CV, 1)))
            # The order of the tables (level order), not the alphabet.
            region_stats$Region <- factor(region_stats$Region, levels = region_stats$Region)

            if (is_ord) {
                p <- ggplot2::ggplot(region_stats, ggplot2::aes(x = Region, y = Mean_WS)) +
                    ggplot2::geom_col(fill = "steelblue", alpha = 0.85) +
                    ggplot2::geom_text(ggplot2::aes(label = Label), vjust = -0.5, size = 3) +
                    ggplot2::labs(
                        title = .("Spatial Heterogeneity Analysis"),
                        subtitle = .("Mean biomarker values by spatial region (CV not graded: ordinal or binned values)"),
                        x = .("Spatial Region"),
                        y = .("Mean Biomarker Value")
                    ) +
                    ggtheme +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1))
                print(p)
                return(TRUE)
            }

            # CV bands follow the user's cv_threshold (thr/2, thr), the same
            # grading as the spatial table beside this plot.
            cv_thr <- self$options$cv_threshold
            lvl_labels <- c(sprintf(.("Low (\u2264%s%%)"), private$.fmtNum(cv_thr / 2)),
                            sprintf(.("Moderate (%s-%s%%)"), private$.fmtNum(cv_thr / 2), private$.fmtNum(cv_thr)),
                            sprintf(.("High (>%s%%)"), private$.fmtNum(cv_thr)))
            region_stats$CV_Level <- cut(region_stats$CV,
                                       breaks = c(-Inf, cv_thr / 2, cv_thr, Inf),
                                       labels = lvl_labels)

            # Sequential ColorBrewer YlOrRd: ordered, and distinguishable with
            # colour-vision deficiency (green/yellow/red is not).
            p <- ggplot2::ggplot(region_stats, ggplot2::aes(x = Region, y = Mean_WS)) +
                # show.legend = TRUE: with drop = FALSE, ggplot2 >= 3.5 draws an
                # empty key for a band no compartment reaches unless asked to.
                ggplot2::geom_col(ggplot2::aes(fill = CV_Level), alpha = 0.85, show.legend = TRUE) +
                ggplot2::geom_text(ggplot2::aes(label = Label), vjust = -0.5, size = 3) +
                ggplot2::labs(
                    title = .("Spatial Heterogeneity Analysis"),
                    subtitle = .("Mean biomarker values and variability by spatial region"),
                    x = .("Spatial Region"),
                    y = .("Mean Biomarker Value")
                ) +
                ggtheme +
                # After ggtheme: its palette scale replaced this fill scale (jamovi
                # colours, legend titled "CV_Level", unused band dropped) and its
                # complete theme reset the label rotation.
                ggplot2::scale_fill_manual(values = stats::setNames(c("#ffeda0", "#feb24c", "#f03b20"), lvl_labels),
                                         name = .("Variability Level"), drop = FALSE) +
                ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1))
            print(p)
            TRUE
        },

        .calculateInterpretationMetrics = function(whole_section, biopsy_data, repro_stats = NULL, study_design = "reference_based") {
            has_reference <- !is.null(whole_section) && study_design == "reference_based"
            rs <- repro_stats
            bias <- private$.bias_stats
            all_measures <- if (has_reference) cbind(whole_section, as.matrix(biopsy_data)) else as.matrix(biopsy_data)
            shown_below <- if (is.null(rs$shown_below)) character(0) else rs$shown_below
            # Preserve the grading rule. A perfect reversal has no Fisher interval.
            intervals <- if (has_reference) rs$ref_ci else rs$pair_ci
            has_interval <- function(ci) length(ci) == 2L && all(is.finite(ci))
            bounded <- shown_below[vapply(intervals[shown_below], has_interval, logical(1))]
            inverse <- setdiff(shown_below, bounded)
            list(
                n_cases = nrow(biopsy_data),
                n_biopsies = ncol(biopsy_data),
                n_complete = sum(stats::complete.cases(all_measures)),
                overall_corr = if (has_reference) rs$mean_ref_corr else rs$mean_inter_biopsy,
                overall_ci = if (has_reference) rs$mean_ref_ci else rs$mean_inter_ci,
                # The correlation the verdict grades: the mean, unless a region (or,
                # without a reference, a pair of regions) is SHOWN to fall below the
                # threshold - then the lowest such one.
                verdict_corr = if (length(shown_below) > 0) min((if (has_reference) rs$ref_corr else rs$pair_corr)[shown_below])
                               else if (has_reference) rs$mean_ref_corr else rs$mean_inter_biopsy,
                ref_corr = rs$ref_corr,
                ref_ci = rs$ref_ci,
                pair_corr = rs$pair_corr,
                pair_ci = rs$pair_ci,
                shown_below = shown_below,
                bounded_below = bounded,
                has_spearman_ci = any(vapply(intervals, has_interval, logical(1))),
                inverse_text = if (length(inverse)) sprintf(
                    .("An inverse rank correlation at or near -1 was observed for %s. The Fisher interval is undefined at this boundary."),
                    paste(sprintf("'%s'", inverse), collapse = ", ")),
                point_below = if (is.null(rs$point_below)) character(0) else setdiff(rs$point_below, shown_below),
                min_ref_name = rs$min_ref_name,
                unassessed = unique(c(rs$unassessed, if (is.null(bias)) character(0) else bias$skipped)),
                within_cv = rs$within_cv,
                median_cv = rs$median_cv,
                case_cv = rs$case_cv,
                single_cv = private$.singleMeasurementCV(whole_section, biopsy_data, has_reference),
                icc = rs$icc_value,
                icc_lower = rs$icc_lower,
                icc_upper = rs$icc_upper,
                icc_no_residual = isTRUE(rs$icc_no_residual),
                icc_method = rs$icc_method,
                icc_n = rs$icc_n,
                icc_dropped = rs$icc_dropped,
                correlations = rs$correlations,
                mean_inter_biopsy = rs$mean_inter_biopsy,
                has_reference = has_reference,
                reference_name = self$options$wholesection,
                bias_rows = if (is.null(bias)) list() else bias$rows,
                bias_coverage = bias$coverage,
                bias_material = isTRUE(bias$any_material),
                level_beyond = isTRUE(bias$any_level_beyond),
                bias_equivalent = isTRUE(bias$all_equivalent),
                reference_constant = isTRUE(bias$reference_constant),
                ordinal = isTRUE(private$.ordinal)
            )
        },

        # ONE verdict for every panel (the bias veto used to reach only the
        # Clinical Assessment box). "met" needs the correlation and CV thresholds,
        # every region's (or pair's) correlation at or above the threshold as a
        # point estimate, every systematic difference ruled out within the margin
        # and every selected region assessed; with the thresholds met but agreement
        # not confirmed the verdict is "met_uncertain". A constant reference cannot
        # be judged at all, and an ordinal score is not graded (its CV and
        # percentage differences assume a continuous scale).
        .verdict = function(metrics, cv_threshold, correlation_threshold) {
            if (isTRUE(metrics$reference_constant)) return("insufficient")
            if (isTRUE(metrics$ordinal)) return("ordinal")
            if (isTRUE(metrics$bias_material)) return("bias")
            corr <- if (!is.null(metrics$verdict_corr)) metrics$verdict_corr else metrics$overall_corr
            cv <- metrics$within_cv
            if (is.null(corr) || is.null(cv) || is.na(corr) || is.na(cv)) return("insufficient")
            if (corr >= correlation_threshold && cv <= cv_threshold) {
                # A difference that changes with the level and lies beyond the margin
                # at an end of the observed range: not material (a slope alone is never
                # graded so), but not "met" either (IH-B). It never softens a moderate
                # or inadequate grade; there the notice reports it.
                if (isTRUE(metrics$level_beyond)) return("level")
                confirmed <- isTRUE(metrics$bias_equivalent) && length(metrics$unassessed) == 0 &&
                    length(metrics$point_below) == 0
                return(if (confirmed) "met" else "met_uncertain")
            }
            if (corr >= correlation_threshold - 0.2 && cv <= cv_threshold * 1.5) return("moderate")
            "inadequate"
        },

        # One sentence per MATERIAL bias row, each a whole translatable template:
        # only numbers and the variable name are inserted. It quotes the interval
        # the decision used, as a percentage like the margin; it used to print the
        # 95% CI of the raw difference, which could reach inside the margin beside
        # "shown to exceed".
        .biasSentence = function(r) {
            margin <- self$options$bias_margin
            md <- sprintf("%.2f", r$mean_diff)
            rel <- sprintf("%.1f", r$rel)
            ci <- r$rel_ci_material
            lev <- private$.levelText(r$level_material)
            lohi <- private$.fmtEdge(ci, c(margin, -margin), 1L)
            lo <- lohi[1]
            hi <- lohi[2]
            if (r$pooled)
                sprintf(.("The mean of all regions differs from the reference by %s on average (%s%% of the reference mean, %s%% CI %s%% to %s%%); the difference is shown to exceed the %s%% margin."), md, rel, lev, lo, hi, margin)
            else if (!isTRUE(r$pair))
                sprintf(.("Region '%s' differs from the reference by %s on average (%s%% of the reference mean, %s%% CI %s%% to %s%%); the difference is shown to exceed the %s%% margin."), r$name, md, rel, lev, lo, hi, margin)
            else
                sprintf(.("Region '%s' differs from region '%s' by %s on average (%s%% of their mean, %s%% CI %s%% to %s%%); the difference is shown to exceed the %s%% margin."), r$name, r$comparator, md, rel, lev, lo, hi, margin)
        },

        # Largest point estimate and widest CI bound, relative to the reference
        # mean, over the bias rows (NA when none is assessable). A difference that
        # changes with the level counts with its two ends.
        .biasReach = function(rows) {
            ends <- function(r, x) if (isTRUE(r$prop_shown)) x / abs(r$ref_mean) * 100
            top <- function(x) if (all(is.na(x))) NA_real_ else max(abs(x), na.rm = TRUE)
            rel <- vapply(rows, function(r) top(c(r$rel, ends(r, r$prop$fit))), numeric(1))
            reach <- vapply(rows, function(r) top(c(r$rel, r$rel_ci, ends(r, r$end_ci90))), numeric(1))
            list(rel = if (any(is.finite(rel))) max(rel[is.finite(rel)]) else NA_real_,
                 reach = if (any(is.finite(reach))) max(reach[is.finite(reach)]) else NA_real_)
        },

        # Sentence for bias rows none of which is material: equivalence shown, exact
        # agreement, or a difference that cannot be excluded.
        .noMaterialBiasSentence = function(rows) {
            margin <- self$options$bias_margin
            rr <- private$.biasReach(rows)
            if (is.na(rr$rel))
                return(.("Systematic differences could not be expressed relative to the comparison because its mean is near zero; see the Sampling Bias Analysis table."))
            if (length(private$.bias_stats$skipped) == 0 && length(rows) > 0 &&
                all(vapply(rows, function(r) length(r$d) > 0 && all(r$d == 0), logical(1))))
                return(.("Every regional measurement equalled its comparison in every case."))
            if (all(vapply(rows, function(r) isTRUE(r$equivalent), logical(1))))
                return(paste(c(sprintf(.("No material systematic difference: every 90%% CI lies within the %s%% margin (largest estimated difference %s%%)."),
                                       margin, sprintf("%.1f", rr$rel)),
                               private$.levelCheckSentence(rows)), collapse = " "))
            private$.inconclusiveSentence(rows)
        },

        # The non-equivalent row with the largest estimated difference, with its
        # estimate and 90% CI (a 10.8% point estimate used to disappear behind
        # "No material systematic difference was shown").
        .inconclusiveSentence = function(rows) {
            margin <- self$options$bias_margin
            # Every formed comparison ruled out: what is missing is a comparison that
            # could not be made, which the unassessed list names (this used to blame
            # a comparison mean near zero).
            if (!any(vapply(rows, function(r) !isTRUE(r$equivalent), logical(1)))) return(NULL)
            open_rows <- Filter(function(r) !isTRUE(r$equivalent) && !is.na(r$rel), rows)
            if (length(open_rows) == 0)
                return(.("Systematic differences could not be expressed relative to the comparison because its mean is near zero; see the Sampling Bias Analysis table."))
            reach <- function(x) max(abs(c(x$rel, if (isTRUE(x$prop_shown)) x$prop$fit / abs(x$ref_mean) * 100)))
            # A difference beyond the margin at an end of the level is named first.
            beyond <- Filter(private$.levelBeyond, open_rows)
            pool <- if (length(beyond) > 0) beyond else open_rows
            r <- pool[[which.max(vapply(pool, reach, numeric(1)))]]
            main <- private$.openRowSentence(r, rows)
            all_zero <- all(vapply(rows, function(x) isTRUE(x$constant) && !is.na(x$rel) && x$rel == 0, logical(1)))
            # Every other comparison not ruled out is named too: only the largest
            # used to be, so the others read as ruled out (review 2026-12-23, IH-E).
            others <- Filter(function(x) !isTRUE(x$equivalent) && !identical(x, r), rows)
            if (all_zero || length(others) == 0) return(main)
            # A second comparison beyond the margin is described in full; "was not
            # ruled out either" undersold it next to its table row.
            also_beyond <- Filter(function(x) !is.na(x$rel) && private$.levelBeyond(x), others)
            others <- Filter(function(x) !any(vapply(also_beyond, identical, logical(1), x)), others)
            paste(c(main, vapply(also_beyond, private$.openRowSentence, "", rows = rows),
                    if (length(others)) private$.alsoOpenText(others)), collapse = " ")
        },

        # Names the comparisons (other than the one described) that were not ruled
        # out, one whole sentence per kind of comparison.
        .alsoOpenText = function(others) {
            pooled <- Filter(function(x) isTRUE(x$pooled), others)
            pairs <- Filter(function(x) isTRUE(x$pair), others)
            regions <- Filter(function(x) !isTRUE(x$pooled) && !isTRUE(x$pair), others)
            q <- function(v) paste(sprintf("'%s'", v), collapse = ", ")
            c(
                if (length(regions) == 1)
                    sprintf(.("The difference of region %s from the reference was not ruled out either."), q(regions[[1]]$name))
                else if (length(regions) > 1)
                    sprintf(.("The differences of regions %s from the reference were not ruled out either."), q(vapply(regions, function(x) x$name, ""))),
                if (length(pairs) == 1)
                    sprintf(.("The difference within the region pair %s was not ruled out either."),
                            sprintf("'%s' vs '%s'", pairs[[1]]$name, pairs[[1]]$comparator))
                else if (length(pairs) > 1)
                    sprintf(.("The differences within the region pairs %s were not ruled out either."),
                            paste(vapply(pairs, function(x) sprintf("'%s' vs '%s'", x$name, x$comparator), ""), collapse = ", ")),
                if (length(pooled) > 0)
                    .("The difference between the mean of all regions and the reference was not ruled out either."))
        },

        # The sentence for one comparison that was not ruled out.
        .openRowSentence = function(r, rows) {
            margin <- self$options$bias_margin
            if (isTRUE(r$constant)) {
                rel <- sprintf("%.1f", r$rel)
                if (r$rel == 0) {
                    all_zero <- all(vapply(rows, function(x) isTRUE(x$constant) && !is.na(x$rel) && x$rel == 0, logical(1)))
                    if (all_zero)
                        return(.("Every regional measurement equalled its comparison in every case; with no variation between cases the precision of that agreement cannot be estimated, so agreement within the margin was not demonstrated."))
                    if (isTRUE(r$pair))
                        return(sprintf(.("Regions '%s' and '%s' equalled each other in every case; with no variation between cases the precision of that agreement cannot be estimated, so agreement within the %s%% margin was not demonstrated."), r$name, r$comparator, margin))
                    if (r$pooled)
                        return(sprintf(.("The mean of all regions equalled the reference in every case; with no variation between cases the precision of that agreement cannot be estimated, so agreement within the %s%% margin was not demonstrated."), margin))
                    return(sprintf(.("Region '%s' equalled its comparison in every case; with no variation between cases the precision of that agreement cannot be estimated, so agreement within the %s%% margin was not demonstrated."), r$name, margin))
                }
                if (isTRUE(r$pair))
                    return(sprintf(.("Regions '%s' and '%s' differ by exactly the same amount in every case (%s%% of their mean); with no variation between cases its precision cannot be estimated, so agreement within the %s%% margin was not demonstrated."), r$name, r$comparator, rel, margin))
                return(if (r$pooled)
                    sprintf(.("The mean of all regions differs from the reference by exactly the same amount in every case (%s%% of the reference mean); with no variation between cases its precision cannot be estimated, so agreement within the %s%% margin was not demonstrated."), rel, margin)
                else
                    sprintf(.("Region '%s' differs from its comparison by exactly the same amount in every case (%s%% of the comparison mean); with no variation between cases its precision cannot be estimated, so agreement within the %s%% margin was not demonstrated."), r$name, rel, margin))
            }
            if (isTRUE(r$prop_shown)) {
                end <- private$.endValues(r)
                ci <- end$ci
                if (private$.levelBeyond(r)) {
                    exact <- isTRUE(r$prop$exact_linear)
                    first <- if (r$pooled) {
                        if (exact) sprintf(.("The difference between the mean of all regions and the reference follows an exact linear relation with the level: %s where the mean of the two measurements is %s and %s at %s (no residual variance)."),
                                           end$fit[1], end$at[1], end$fit[2], end$at[2])
                        else sprintf(.("The difference between the mean of all regions and the reference changes with the level: an estimated %s where the mean of the two measurements is %s (90%% CI %s to %s) and %s at %s (90%% CI %s to %s)."),
                                     end$fit[1], end$at[1], ci[1, 1], ci[1, 2], end$fit[2], end$at[2], ci[2, 1], ci[2, 2])
                    } else if (isTRUE(r$pair)) {
                        if (exact) sprintf(.("The difference between regions '%s' and '%s' follows an exact linear relation with the level: %s where the mean of the two measurements is %s and %s at %s (no residual variance)."),
                                           r$name, r$comparator, end$fit[1], end$at[1], end$fit[2], end$at[2])
                        else sprintf(.("The difference between regions '%s' and '%s' changes with the level: an estimated %s where the mean of the two measurements is %s (90%% CI %s to %s) and %s at %s (90%% CI %s to %s)."),
                                     r$name, r$comparator, end$fit[1], end$at[1], ci[1, 1], ci[1, 2], end$fit[2], end$at[2], ci[2, 1], ci[2, 2])
                    } else {
                        if (exact) sprintf(.("The difference between region '%s' and the reference follows an exact linear relation with the level: %s where the mean of the two measurements is %s and %s at %s (no residual variance)."),
                                           r$name, end$fit[1], end$at[1], end$fit[2], end$at[2])
                        else sprintf(.("The difference between region '%s' and the reference changes with the level: an estimated %s where the mean of the two measurements is %s (90%% CI %s to %s) and %s at %s (90%% CI %s to %s)."),
                                     r$name, end$fit[1], end$at[1], ci[1, 1], ci[1, 2], end$fit[2], end$at[2], ci[2, 1], ci[2, 2])
                    }
                    return(paste(first, private$.beyondSentence(r)))
                }
                if (isTRUE(r$end_equivalent)) {
                    rci <- r$rel_ci90
                    rel_str <- sprintf("%.1f", r$rel)
                    if (!is.null(rci) && !any(is.na(rci))) {
                        use_mat <- (min(rci) > margin || max(rci) < -margin) &&
                            !is.null(r$rel_ci_material) && !any(is.na(r$rel_ci_material))
                        dci <- if (use_mat) r$rel_ci_material else rci
                        dci_txt <- private$.fmtEdge(dci, c(margin, -margin), 1L)
                        dlev <- if (use_mat) private$.levelText(r$level_material) else "90"
                        if (r$pooled)
                            return(sprintf(.("A systematic difference was neither ruled out nor shown: although the fitted difference between the mean of all regions and the reference stays within \u00b1%s at both ends (%s at %s and %s at %s), the overall percentage difference is %s%% (%s%% CI %s%% to %s%%), which is inconclusive at the %s%% margin."),
                                           end$margin, end$fit[1], end$at[1], end$fit[2], end$at[2], rel_str, dlev, dci_txt[1], dci_txt[2], margin))
                        if (isTRUE(r$pair))
                            return(sprintf(.("A systematic difference was neither ruled out nor shown: although the fitted difference between regions '%s' and '%s' stays within \u00b1%s at both ends (%s at %s and %s at %s), the overall percentage difference is %s%% (%s%% CI %s%% to %s%%), which is inconclusive at the %s%% margin."),
                                           r$name, r$comparator, end$margin, end$fit[1], end$at[1], end$fit[2], end$at[2], rel_str, dlev, dci_txt[1], dci_txt[2], margin))
                        return(sprintf(.("A systematic difference was neither ruled out nor shown: although the fitted difference between region '%s' and the reference stays within \u00b1%s at both ends (%s at %s and %s at %s), the overall percentage difference is %s%% (%s%% CI %s%% to %s%%), which is inconclusive at the %s%% margin."),
                                       r$name, end$margin, end$fit[1], end$at[1], end$fit[2], end$at[2], rel_str, dlev, dci_txt[1], dci_txt[2], margin))
                    }
                    return(sprintf(.("A systematic difference was neither ruled out nor shown: although the fitted difference stays within \u00b1%s at both ends, the overall percentage CI could not be estimated."), end$margin))
                }
                if (isTRUE(r$prop$exact_linear)) {
                    if (r$pooled)
                        return(sprintf(.("A systematic difference was neither ruled out nor shown: the difference between the mean of all regions and the reference follows an exact linear relation with the level (%s at %s and %s at %s, no residual variance; margin \u00b1%s)."),
                                       end$fit[1], end$at[1], end$fit[2], end$at[2], end$margin))
                    if (isTRUE(r$pair))
                        return(sprintf(.("A systematic difference was neither ruled out nor shown: the difference between regions '%s' and '%s' follows an exact linear relation with the level (%s at %s and %s at %s, no residual variance; margin \u00b1%s)."),
                                       r$name, r$comparator, end$fit[1], end$at[1], end$fit[2], end$at[2], end$margin))
                    return(sprintf(.("A systematic difference was neither ruled out nor shown: the difference between region '%s' and the reference follows an exact linear relation with the level (%s at %s and %s at %s, no residual variance; margin \u00b1%s)."),
                                   r$name, end$fit[1], end$at[1], end$fit[2], end$at[2], end$margin))
                }
                if (r$pooled)
                    return(sprintf(.("A systematic difference was neither ruled out nor shown: the difference between the mean of all regions and the reference changes with the level, an estimated %s where the mean of the two measurements is %s (90%% CI %s to %s) and %s at %s (90%% CI %s to %s); agreement within the \u00b1%s margin needs both CIs inside it."),
                                   end$fit[1], end$at[1], ci[1, 1], ci[1, 2], end$fit[2], end$at[2], ci[2, 1], ci[2, 2], end$margin))
                if (isTRUE(r$pair))
                    return(sprintf(.("A systematic difference was neither ruled out nor shown: the difference between regions '%s' and '%s' changes with the level, an estimated %s where the mean of the two measurements is %s (90%% CI %s to %s) and %s at %s (90%% CI %s to %s); agreement within the \u00b1%s margin needs both CIs inside it."),
                                   r$name, r$comparator, end$fit[1], end$at[1], ci[1, 1], ci[1, 2], end$fit[2], end$at[2], ci[2, 1], ci[2, 2], end$margin))
                return(sprintf(.("A systematic difference was neither ruled out nor shown: the difference between region '%s' and the reference changes with the level, an estimated %s where the mean of the two measurements is %s (90%% CI %s to %s) and %s at %s (90%% CI %s to %s); agreement within the \u00b1%s margin needs both CIs inside it."),
                               r$name, end$fit[1], end$at[1], ci[1, 1], ci[1, 2], end$fit[2], end$at[2], ci[2, 1], ci[2, 2], end$margin))
            }
            ci <- if (is.null(r$rel_ci90)) c(NA_real_, NA_real_) else r$rel_ci90
            rel <- sprintf("%.1f", r$rel)
            if (any(is.na(ci))) {
                if (identical(attr(ci, "reason"), "exact_proportional")) {
                    return(sprintf(.("A systematic difference was neither ruled out nor shown: the difference is an exact constant proportion of the comparison value across cases (estimate %s%%), so the Fieller percentage CI is degenerate."), rel))
                }
                return(sprintf(.("A systematic difference was neither ruled out nor shown: its percentage CI cannot be computed because the comparison mean cannot be distinguished from zero (estimate %s%%)."), rel))
            }
            use_mat <- (min(ci) > margin || max(ci) < -margin) &&
                !is.null(r$rel_ci_material) && !any(is.na(r$rel_ci_material))
            disp_ci <- if (use_mat) r$rel_ci_material else ci
            disp_lev <- if (use_mat) private$.levelText(r$level_material) else "90"
            lohi <- private$.fmtEdge(disp_ci, c(margin, -margin), 1L)
            lo <- lohi[1]
            hi <- lohi[2]
            if (use_mat) {
                if (r$pooled)
                    return(sprintf(.("A systematic difference was neither ruled out nor shown: the mean of all regions differs by an estimated %s%% of the reference mean (%s%% CI %s%% to %s%%), which straddles the %s%% margin after multiplicity adjustment."), rel, disp_lev, lo, hi, margin))
                if (isTRUE(r$pair))
                    return(sprintf(.("A systematic difference was neither ruled out nor shown: regions '%s' and '%s' differ by an estimated %s%% of their mean (%s%% CI %s%% to %s%%), which straddles the %s%% margin after multiplicity adjustment."), r$name, r$comparator, rel, disp_lev, lo, hi, margin))
                return(sprintf(.("A systematic difference was neither ruled out nor shown: region '%s' differs by an estimated %s%% of the comparison mean (%s%% CI %s%% to %s%%), which straddles the %s%% margin after multiplicity adjustment."), r$name, rel, disp_lev, lo, hi, margin))
            }
            if (r$pooled)
                sprintf(.("A systematic difference was neither ruled out nor shown: the mean of all regions differs by an estimated %s%% of the reference mean (90%% CI %s%% to %s%%); agreement within the %s%% margin needs the whole 90%% CI inside it."), rel, lo, hi, margin)
            else if (isTRUE(r$pair))
                sprintf(.("A systematic difference was neither ruled out nor shown: regions '%s' and '%s' differ by an estimated %s%% of their mean (90%% CI %s%% to %s%%); agreement within the %s%% margin needs the whole 90%% CI inside it."), r$name, r$comparator, rel, lo, hi, margin)
            else
                sprintf(.("A systematic difference was neither ruled out nor shown: region '%s' differs by an estimated %s%% of the comparison mean (90%% CI %s%% to %s%%); agreement within the %s%% margin needs the whole 90%% CI inside it."), r$name, rel, lo, hi, margin)
        },

        .formatClinicalAssessment = function(metrics, cv_threshold, correlation_threshold) {
            verdict <- private$.verdict(metrics, cv_threshold, correlation_threshold)
            margin <- self$options$bias_margin
            rows <- if (is.null(metrics$bias_rows)) list() else metrics$bias_rows
            info <- private$.materialInfo(rows)
            f3 <- function(x) private$.fmtEdge(x, correlation_threshold, 3L)
            li <- function(label, text) paste0("<li><strong>", label, "</strong> ", text, "</li>")
            ref_corr <- if (is.null(metrics$ref_corr)) numeric(0) else metrics$ref_corr
            unassessed_text <- private$.unassessedText(metrics)

            correlation_item <- if (is.na(metrics$overall_corr)) {
                li(.("Representativeness:"), .("Correlation could not be estimated with the available data."))
            } else if (metrics$has_reference && length(ref_corr) > 1) {
                below <- ref_corr[ref_corr < correlation_threshold]
                with_ci <- function(nm) {
                    ci <- metrics$ref_ci[[nm]]
                    if (is.null(ci) || any(is.na(ci)))
                        sprintf(.("'%s' (r = %s)"), nm, f3(ref_corr[[nm]]))
                    else
                        sprintf(.("'%s' (r = %s, 95%% CI %s to %s)"), nm, f3(ref_corr[[nm]]), f3(ci[1]), f3(ci[2]))
                }
                shown <- metrics$bounded_below
                point_only <- setdiff(names(below), metrics$shown_below)
                li(.("Representativeness:"), htmltools::htmlEscape(paste(c(
                    sprintf(if (metrics$overall_corr >= correlation_threshold)
                                .("Mean Spearman correlation with the reference = %s across %d regions, which meets your %s threshold.")
                            else
                                .("Mean Spearman correlation with the reference = %s across %d regions, which is below your %s threshold."),
                            f3(metrics$overall_corr), length(ref_corr), correlation_threshold),
                    private$.ciBelowText(metrics, correlation_threshold),
                    metrics$inverse_text,
                    if (length(shown) > 0)
                        sprintf(.("Shown to be below the threshold on their own (upper 95%% limit below it): %s."),
                                paste(vapply(shown, with_ci, ""), collapse = ", ")),
                    if (length(point_only) > 0)
                        sprintf(.("Below the threshold as a point estimate only: %s."),
                                paste(vapply(point_only, with_ci, ""), collapse = ", ")),
                    unassessed_text), collapse = " ")))
            } else {
                meets <- metrics$overall_corr >= correlation_threshold
                # Without a reference the value is the mean over pairs of regions.
                text <- sprintf(if (metrics$has_reference) {
                                    if (meets) .("Spearman correlation = %s, which meets your %s threshold.")
                                    else .("Spearman correlation = %s, which is below your %s threshold.")
                                } else {
                                    if (meets) .("Mean Spearman correlation between regions = %s, which meets your %s threshold.")
                                    else .("Mean Spearman correlation between regions = %s, which is below your %s threshold.")
                                },
                                f3(metrics$overall_corr), correlation_threshold)
                ci <- metrics$overall_ci
                if (meets && length(ci) == 2 && !is.na(ci[1]) && ci[1] < correlation_threshold)
                    text <- paste(text, sprintf(.("Its 95%% CI extends down to %s, below the threshold."), f3(ci[1])))
                if (length(metrics$inverse_text))
                    text <- paste(text, htmltools::htmlEscape(metrics$inverse_text))
                if (!metrics$has_reference && length(metrics$bounded_below) > 0)
                    text <- paste(text, htmltools::htmlEscape(sprintf(.("Pairs of regions shown to be below the threshold on their own (upper 95%% limit below it): %s."),
                        paste(vapply(metrics$bounded_below, function(nm) {
                            ci <- metrics$pair_ci[[nm]]
                            if (is.null(ci) || any(is.na(ci)))
                                sprintf(.("'%s' (r = %s)"), nm, f3(metrics$pair_corr[[nm]]))
                            else
                                sprintf(.("'%s' (r = %s, 95%% CI %s to %s)"), nm, f3(metrics$pair_corr[[nm]]), f3(ci[1]), f3(ci[2]))
                        }, ""), collapse = ", "))))
                if (!metrics$has_reference && length(metrics$pair_corr) > 1) {
                    below_pairs <- names(metrics$pair_corr)[metrics$pair_corr < correlation_threshold]
                    point_only_pairs <- setdiff(below_pairs, metrics$shown_below)
                    if (length(point_only_pairs) > 0)
                        text <- paste(text, htmltools::htmlEscape(sprintf(.("Below the threshold as a point estimate only: %s."),
                            paste(vapply(point_only_pairs, function(nm) {
                                ci <- metrics$pair_ci[[nm]]
                                if (is.null(ci) || any(is.na(ci)))
                                    sprintf(.("'%s' (r = %s)"), nm, f3(metrics$pair_corr[[nm]]))
                                else
                                    sprintf(.("'%s' (r = %s, 95%% CI %s to %s)"), nm, f3(metrics$pair_corr[[nm]]), f3(ci[1]), f3(ci[2]))
                            }, ""), collapse = ", "))))
                }
                if (!metrics$has_reference && length(metrics$pair_corr) > 1) {
                    ci_below <- private$.ciBelowText(metrics, correlation_threshold)
                    if (!is.null(ci_below)) text <- paste(text, htmltools::htmlEscape(ci_below))
                }
                if (!is.null(unassessed_text)) text <- paste(text, htmltools::htmlEscape(unassessed_text))
                li(.("Representativeness:"), text)
            }

            variability_item <- if (!is.na(metrics$within_cv) && isTRUE(metrics$ordinal)) {
                li(.("Sampling Variability:"), sprintf(.("Within-case CV = %s%% (not graded: ordinal or binned values)"), private$.fmtCV(metrics$within_cv, cv_threshold)))
            } else if (!is.na(metrics$within_cv)) {
                # Same (thr/2, thr) bands as the reproducibility table.
                # No "the median is within your threshold" rider: the median per-case
                # CV sits below the root mean square by construction (about 0.67x
                # with 2 values per case), so it fired on homogeneous data.
                text <- sprintf(
                    if (metrics$within_cv <= cv_threshold / 2) .("Within-case CV = %s%% (Low variability)") else
                    if (metrics$within_cv <= cv_threshold) .("Within-case CV = %s%% (Moderate variability)") else
                    .("Within-case CV = %s%% (High variability)"),
                    private$.fmtCV(metrics$within_cv, cv_threshold))
                li(.("Sampling Variability:"), text)
            } else {
                li(.("Sampling Variability:"), .("Not available."))
            }

            bias_label <- if (metrics$has_reference) .("Sampling Bias:") else .("Differences Between Regions:")
            bias_item <- if (isTRUE(metrics$reference_constant)) {
                li(bias_label, .("Not assessable: the reference has the same value in every case."))
            } else if (isTRUE(metrics$ordinal)) {
                li(bias_label, .("Not graded: continuous percentage-margin bias testing was not applied because the measurements are ordinal or coarsely binned. Use weighted kappa or category agreement instead."))
            } else if (length(rows) == 0) {
                li(bias_label, .("Not enough paired observations to test for systematic differences."))
            } else if (info$any) {
                li(bias_label, htmltools::htmlEscape(paste(vapply(info$rows, private$.biasSentence, ""), collapse = " ")))
            } else {
                li(bias_label, htmltools::htmlEscape(private$.noMaterialBiasSentence(rows)))
            }
            loa_sentence <- if (!isTRUE(metrics$reference_constant)) private$.loaSentence(rows) else NULL
            loa_item <- if (is.null(loa_sentence)) "" else li(.("Individual Agreement:"), htmltools::htmlEscape(loa_sentence))

            thresholds_met <- !is.null(metrics$verdict_corr) && !is.na(metrics$verdict_corr) && !is.na(metrics$within_cv) &&
                metrics$verdict_corr >= correlation_threshold && metrics$within_cv <= cv_threshold
            caveat <- .("These are summary statistics from this dataset alone; they are not an external validation and they do not describe agreement at the score thresholds used to classify cases.")
            not_confirmed <- c(
                private$.pointBelowText(metrics, correlation_threshold),
                if (!isTRUE(metrics$bias_equivalent)) {
                    if (length(rows) == 0) .("Systematic differences could not be assessed.")
                    else private$.inconclusiveSentence(rows)
                },
                unassessed_text)
            rr <- private$.biasReach(rows)
            status_text <- switch(verdict,
                bias = paste0(
                    "<p><strong>", .("Not adequate for substitution:"), "</strong> ",
                    if (!metrics$has_reference)
                        .("A clinically material systematic difference between regions is present.")
                    else if (thresholds_met)
                        sprintf(.("The agreement thresholds (correlation \u2265 %s, CV \u2264 %s%%) are met, but a clinically material systematic difference from the reference is present."),
                                correlation_threshold, cv_threshold)
                    else
                        .("A clinically material systematic difference from the reference measurement is present."),
                    " ", htmltools::htmlEscape(private$.materialWhereSentence(info)),
                    if (thresholds_met) paste0(" ", .("Correlation is blind to a constant offset, and the CV mixes an offset with random variation, so neither shows that the measurements are interchangeable.")) else "",
                    " ", if (!metrics$has_reference) .("Without a reference the data cannot show which region reads correctly, so the regions cannot be used interchangeably until the difference is resolved against a common standard.")
                         else if (info$opposite) .("The regions are offset in opposite directions, so each needs its own calibration.")
                         else .("Calibrate the affected measurement against the reference before using it in its place."),
                    "</p>"),
                level = paste0(
                    "<p><strong>", .("Agreement not confirmed, the difference changes with the level:"), "</strong> ",
                    if (metrics$has_reference && thresholds_met)
                        sprintf(.("The correlation and CV thresholds (correlation \u2265 %s, CV \u2264 %s%%) are met, but a difference from the reference changes with the level and lies beyond the %s%% margin at one or both ends of the observed range, so agreement across the range is not supported."),
                                correlation_threshold, cv_threshold, margin)
                    else if (metrics$has_reference)
                        sprintf(.("A difference from the reference changes with the level and lies beyond the %s%% margin at one or both ends of the observed range, so agreement across the range is not supported."), margin)
                    else if (thresholds_met)
                        sprintf(.("The correlation and CV thresholds (correlation \u2265 %s, CV \u2264 %s%%) are met, but a difference between regions changes with the level and lies beyond the %s%% margin at one or both ends of the observed range, so agreement across the range is not supported."),
                                correlation_threshold, cv_threshold, margin)
                    else
                        sprintf(.("A difference between regions changes with the level and lies beyond the %s%% margin at one or both ends of the observed range, so agreement across the range is not supported."), margin),
                    " ", .("It is not graded as a material systematic difference, because unequal measurement error can exaggerate a slope, and no single correction removes it."),
                    " ", if (metrics$has_reference)
                        .("Calibrate the affected measurement across the range of the marker before using it in place of the reference; see the Sampling Bias Analysis table.")
                    else
                        .("Resolve the difference across the range of the marker before using the regions interchangeably; see the Sampling Bias Analysis table."),
                    " ", caveat, "</p>"),
                ordinal = paste0(
                    "<p><strong>", .("Not graded:"), "</strong> ",
                    .("The measurements look like an ordinal score or coarsely binned values (only a few whole-number values), so no sampling verdict is given: the CV and the percentage-difference margin assume a finely measured continuous scale. Assess agreement of an ordinal score with weighted kappa or the proportion of cases in the same category."),
                    "</p>"),
                insufficient = paste0(
                    "<p><strong>", .("Insufficient data:"), "</strong> ",
                    if (isTRUE(metrics$reference_constant))
                        htmltools::htmlEscape(sprintf(.("The reference variable '%s' has the same value in every case, so agreement with it cannot be judged. Check the data."),
                                                      metrics$reference_name))
                    else
                        .("Unable to evaluate sampling quality because the correlation or the variability could not be estimated; the notes under the Reproducibility Assessment table give the reason."),
                    "</p>"),
                met = paste0(
                    "<p><strong>", .("Agreement thresholds met:"), "</strong> ",
                    if (!metrics$has_reference)
                        sprintf(.("Regional measurements agree with one another in this dataset (correlation \u2265 %s, CV \u2264 %s%%), and the average difference of every comparison between regions was shown to lie within the %s%% margin (90%% CI)."), correlation_threshold, cv_threshold, margin)
                    else
                        sprintf(.("Regional measurements agree with the reference measurement in this dataset (correlation \u2265 %s, CV \u2264 %s%%), and the average difference of every comparison with the reference was shown to lie within the %s%% margin (90%% CI)."), correlation_threshold, cv_threshold, margin),
                    " ", htmltools::htmlEscape(paste(c(private$.levelCheckSentence(rows),
                        .("This concerns average agreement: an individual case can still differ by as much as the limits of agreement."),
                        caveat), collapse = " ")), "</p>"),
                met_uncertain = paste0(
                    "<p><strong>", .("Agreement thresholds met, not confirmed:"), "</strong> ",
                    sprintf(.("Regional measurements meet the correlation and CV thresholds on average (mean correlation \u2265 %s, CV \u2264 %s%%), but agreement is not confirmed."), correlation_threshold, cv_threshold),
                    " ", htmltools::htmlEscape(paste(not_confirmed, collapse = " ")),
                    # Only where a non-degenerate Fieller interval exists to narrow.
                    if (!isTRUE(metrics$bias_equivalent) && !is.na(rr$rel) && rr$rel <= margin &&
                        any(vapply(rows, function(r) !isTRUE(r$equivalent) && !isTRUE(r$constant) &&
                            !(is.null(r$rel_ci90) || any(is.na(r$rel_ci90))), logical(1))))
                        paste0(" ", .("More cases would narrow the interval.")) else "",
                    " ", caveat, "</p>"),
                moderate = paste0(
                    "<p><strong>", .("Moderate sampling:"), "</strong> ",
                    sprintf(.("The thresholds are met only after relaxing them to correlation \u2265 %s and CV \u2264 %s%%."),
                            signif(correlation_threshold - 0.2, 6), signif(cv_threshold * 1.5, 6)),
                    " ", .("This relaxed band (correlation threshold minus 0.2, CV threshold times 1.5) is a heuristic of this analysis, not a published criterion."),
                    " ", .("Consider averaging more than one region per case or revising the sampling protocol."),
                    "</p>"),
                inadequate = paste0(
                    "<p><strong>", .("Inadequate sampling:"), "</strong> ",
                    sprintf(.("Sampling does not meet quality thresholds (correlation \u2265 %s, CV \u2264 %s%%)."), correlation_threshold, cv_threshold),
                    " ", .("Review the sampling strategy; averaging several regions per case may be needed."),
                    "</p>")
            )

            # Severity is carried by the box border; the text inherits the theme
            # colour (orange text was 2.0:1 on the light theme, and the scope
            # caveat used to be coloured green like reassurance).
            border <- switch(verdict, bias = "#dc2626", inadequate = "#dc2626", level = "#d97706",
                             moderate = "#d97706", met_uncertain = "#d97706", met = "#16a34a", "#6b7280")
            paste0(
                "<h4>", .("Key Findings:"), "</h4>",
                "<ul>", correlation_item, bias_item, loa_item, variability_item, "</ul>",
                "<h4>", .("Clinical Assessment:"), "</h4>",
                "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 10px; border-left: 4px solid ",
                border, "; color: inherit;'>",
                status_text,
                "</div>"
            )
        },

        .generateRecommendations = function(metrics, cv_threshold) {
            verdict <- private$.verdict(metrics, self$options$cv_threshold, self$options$correlation_threshold)
            info <- private$.materialInfo(metrics$bias_rows)
            single <- metrics$single_cv
            f1 <- function(x) sprintf("%.1f", x)

            # The advice uses the error of ONE regional measurement. Averaging k
            # regions lowers it to about 1/sqrt(k); the old fixed "consider 2-3
            # additional samples" was not computed from anything, and the per-case
            # CV it quoted (reference and all regions together) understated a
            # single region's error.
            # Descriptive only: this single-region error is on a different scale from
            # the per-case CV the verdict grades (graded against the same threshold,
            # it told a study that met the CV threshold to take more regions).
            sampling_item <- if (verdict == "ordinal") {
                .("No regions-per-case advice is given for an ordinal score or binned values, because it rests on the CV.")
            } else if (verdict %in% c("bias", "level")) {
                .("A systematic difference is present, and averaging more regions removes neither an offset nor a difference that changes with the level. Address the systematic difference first.")
            } else if (verdict == "insufficient" || is.null(single) || is.na(single)) {
                .("Insufficient data for a sampling recommendation.")
            } else {
                paste(c(
                    if (metrics$has_reference)
                        sprintf(.("A single region differs from the reference by about %s%% (root-mean-square relative difference, which includes any systematic offset). Averaging equally precise regions can reduce independent random regional errors. Shared errors, errors in the reference and systematic offsets can persist."), f1(single))
                    else
                        sprintf(.("Single regions of a case differ by about %s%% (root-mean-square within-case CV). Averaging equally precise regions can reduce independent random regional errors. Shared errors and systematic offsets can persist."), f1(single)),
                    if (!is.na(metrics$within_cv) && metrics$within_cv > cv_threshold)
                        .("The within-case CV exceeds your threshold, so averaging more than one region per case is worth considering.")),
                    collapse = " ")
            }

            case_cv <- metrics$case_cv
            n_cv <- sum(!is.na(case_cv))
            n_high <- sum(case_cv > cv_threshold, na.rm = TRUE)

            paste0(
                "<h4>", .("Recommendations:"), "</h4>",
                "<ul>",
                "<li><strong>", .("Regions per case:"), "</strong> ", sampling_item, "</li>",
                # The same materiality rule as the verdict - it used to fire on
                # p < 0.05 alone, contradicting the verdict for a trivial but
                # significant offset in a large cohort.
                if (verdict == "bias") paste0(
                    "<li><strong>", .("Bias Correction:"), "</strong> ",
                    htmltools::htmlEscape(if (!metrics$has_reference && !is.null(info$culprit))
                        sprintf(.("Region '%s' disagrees with every other region: check how it was sampled or scored, or calibrate it against a common standard, before using the regions interchangeably."), info$culprit)
                    else if (!metrics$has_reference)
                        sprintf(.("Investigate the differences between %s and resolve them against a common standard, such as a reference measurement, before using the regions interchangeably."), info$pairs)
                    else if (nzchar(info$regions))
                        sprintf(.("Calibrate region(s) %s against the reference before substituting them."), info$regions)
                    else
                        .("Calibrate the mean of all regions against the reference before using it in its place.")),
                    if (metrics$has_reference && info$opposite) paste0(" ", .("The regions are offset in opposite directions, so each needs its own calibration.")) else "",
                    "</li>") else "",
                if (n_cv > 0 && verdict != "ordinal") paste0(
                    "<li><strong>", .("Quality Control:"), "</strong> ",
                    if (n_high > 0)
                        sprintf(.("Review the %d of %d cases whose CV exceeds your %s%% threshold."), n_high, n_cv, cv_threshold)
                    else
                        sprintf(.("No case has a CV above your %s%% threshold."), cv_threshold),
                    "</li>") else "",
                "<li><strong>", .("Validation:"), "</strong> ", .("Confirm findings in independent dataset"), "</li>",
                "</ul>",
                # This run's shares (four fixed bullets used to be printed whatever
                # the data, also when every variance row was "Not estimable").
                if (!is.null(private$.vc_shares) && !anyNA(private$.vc_shares)) paste0(
                    "<h4>", .("Statistical Interpretation:"), "</h4>",
                    "<ul><li>",
                    sprintf(.("Of the total variance, %1$s%% lies between cases, %2$s%% within cases (sampling and scoring error) and %3$s%% between measurement methods (see the Variance Component Analysis table)."),
                            sprintf("%.0f", private$.vc_shares[["case"]]), sprintf("%.0f", private$.vc_shares[["within"]]),
                            sprintf("%.0f", private$.vc_shares[["method"]])),
                    "</li></ul>") else ""
            )
        },

        # The report and assumptions must describe the same subset as the table.
        .incompleteBiasMethods = function(metrics) {
            rows <- metrics$bias_rows
            if (!length(rows) || isTRUE(metrics$reference_constant)) return(metrics$bias_coverage)
            if (all(vapply(rows, function(r) isTRUE(r$constant), logical(1)))) {
                if (isTRUE(metrics$ordinal)) return(metrics$bias_coverage)
                return(paste(metrics$bias_coverage,
                    .("Any reported percentage intervals use the Fieller method and account for uncertainty in the comparison mean.")))
            }
            if (isTRUE(metrics$ordinal)) return(paste(metrics$bias_coverage,
                .("When paired differences varied, we reported 95% confidence intervals for their means and Bland-Altman 95% limits of agreement. Because the measurements appeared ordinal or coarsely binned, the percentage-margin rules were not applied.")))
            paste(metrics$bias_coverage,
                .("When paired differences varied across cases, we used paired t-tests, 95% confidence intervals for mean differences and Bland-Altman 95% limits of agreement."),
                if (metrics$has_reference)
                    .("We expressed each difference as a percentage of the reference mean.")
                else
                    .("We expressed each difference as a percentage of the mean of the two regions."),
                sprintf(.("We used Fieller intervals for percentage differences. A 90%% interval entirely within the %s%% margin supported equivalence. An interval entirely beyond the margin supported a material difference after Bonferroni adjustment for all planned comparisons, including those skipped."),
                    self$options$bias_margin))
        },

        .generateReportSentences = function(metrics, cv_threshold, correlation_threshold) {
            # Copy-ready sentences. Every sentence is one whole translatable
            # template; only numbers and variable names are inserted, never a
            # translated fragment. Works from a partial metrics list too.
            verdict <- private$.verdict(metrics, cv_threshold, correlation_threshold)
            margin <- self$options$bias_margin
            has_reference <- isTRUE(metrics$has_reference)
            rows <- if (is.null(metrics$bias_rows)) list() else metrics$bias_rows
            info <- private$.materialInfo(rows)
            is_icc <- identical(metrics$icc_method, "icc") && !is.null(metrics$icc) && !is.na(metrics$icc)
            ref_corr <- if (is.null(metrics$ref_corr)) numeric(0) else metrics$ref_corr
            f3 <- function(x) sprintf("%.3f", x)
            # A correlation or CI limit beside the threshold prints on its true side.
            fr <- function(x) private$.fmtEdge(x, correlation_threshold, 3L)
            n <- as.integer(metrics$n_cases)
            k <- as.integer(metrics$n_biopsies)

            design_sentence <- if (has_reference && k == 1) {
                sprintf(.("IHC heterogeneity analysis was performed on %d cases, each with a reference and a regional measurement."), n)
            } else if (has_reference) {
                sprintf(.("IHC heterogeneity analysis was performed on %d cases, each with a reference measurement and at least one of %d regional measurements."), n, k)
            } else if (k == 2) {
                sprintf(.("IHC heterogeneity analysis was performed on %d cases, each with both regional measurements."), n)
            } else {
                sprintf(.("IHC heterogeneity analysis was performed on %d cases, each with at least two of %d regional measurements."), n, k)
            }
            methods <- c(
                design_sentence,
                if (is_icc)
                    .("Agreement was assessed with the intraclass correlation coefficient (ICC(2,1), absolute agreement, two-way random effects) and Spearman rank correlation.")
                else
                    .("Agreement was assessed using Spearman rank correlation; an intraclass correlation coefficient could not be estimated from these data."),
                # Only for tests that ran: not for a constant reference, not when no
                # pair could be formed, and the reference version only with one.
                # One comparison has no mean of all regions and no adjustment (both
                # used to be described whatever ran).
                if (!is.null(metrics$bias_coverage)) private$.incompleteBiasMethods(metrics)
                else if (isTRUE(metrics$reference_constant) || length(rows) == 0) NULL
                # Ordinal or binned values: the margin rules were not applied, so the
                # Methods must not describe them (review 2026-12-23, IH-C).
                else if (isTRUE(metrics$ordinal))
                    .("When paired differences varied, we reported 95% confidence intervals for their means and Bland-Altman 95% limits of agreement. Because the measurements appeared ordinal or coarsely binned, the percentage-margin rules were not applied.")
                else if (has_reference && k == 1)
                    sprintf(.("Systematic differences from the reference measurement were assessed with a paired t-test (mean difference with 95%% CI) and Bland-Altman 95%% limits of agreement. With a margin of %s%% of the reference mean, a difference was ruled out when its 90%% CI lay within the margin (two one-sided tests) and considered material when its 95%% CI lay entirely beyond it; the CIs of the percentage difference are Fieller intervals, which allow for the uncertainty in the reference mean."), margin)
                else if (has_reference)
                    sprintf(.("Available comparisons with the reference used paired t-tests (mean difference with 95%% CI) and Bland-Altman 95%% limits of agreement. The comparison with the mean of all regions used cases with every selected region. With a margin of %s%% of the reference mean, a difference was ruled out when its 90%% CI lay within the margin (two one-sided tests) and considered material when a CI adjusted for the number of comparisons (Bonferroni) lay entirely beyond it; the CIs of the percentage difference are Fieller intervals, which allow for the uncertainty in the reference mean."), margin)
                else if (k == 2)
                    sprintf(.("Systematic differences between the two regions were assessed with a paired t-test (mean difference with 95%% CI) and Bland-Altman 95%% limits of agreement, the difference expressed as a percentage of the mean of the two regions. With a margin of %s%%, a difference was ruled out when its 90%% CI lay within the margin (two one-sided tests) and considered material when its 95%% CI lay entirely beyond it; the CIs of the percentage difference are Fieller intervals."), margin)
                else
                    sprintf(.("Systematic differences between regions were assessed for every pair of regions with paired t-tests (mean difference with 95%% CI) and Bland-Altman 95%% limits of agreement, each difference expressed as a percentage of the mean of the two regions. With a margin of %s%%, the regions were judged to agree when the 90%% CI of every pair lay within the margin (two one-sided tests), and a pair was considered material when a CI adjusted for the number of pairs (Bonferroni) lay entirely beyond it; the CIs of the percentage difference are Fieller intervals."), margin),
                if (isTRUE(metrics$reference_constant) || !any(vapply(rows, function(r) !is.null(r$prop), logical(1)))) NULL
                else if (has_reference)
                    .("Whether a difference changed with the level (proportional bias) was assessed by regressing it on the reference value, on the region value and on the mean of the two, with heteroscedasticity-robust standard errors (Bland & Altman 1995, 1999); because measurement error alone tilts the first slope downwards and the second upwards, a difference was considered to change with the level only when all three slopes differed from zero in the same direction (p below 0.05 divided by the number of comparisons) (Krouwer 2008). Such a difference was judged at the 5th and 95th percentiles of the mean of the two measurements and was considered ruled out only if it lay within the margin at both.")
                else
                    .("Whether a difference changed with the level (proportional bias) was assessed by regressing it on each of the two regions compared and on their mean, with heteroscedasticity-robust standard errors (Bland & Altman 1999); because measurement error alone tilts the slope on one region downwards and on the other upwards, a difference was considered to change with the level only when all three slopes differed from zero in the same direction (p below 0.05 divided by the number of comparisons) (Krouwer 2008). Such a difference was judged at the 5th and 95th percentiles of the mean of the two regions and was considered ruled out only if it lay within the margin at both."),
                if (isTRUE(metrics$has_spearman_ci))
                    .("Confidence intervals for Spearman correlations used the Fisher z transformation with the variance of Bonett and Wright (2000)."),
                .("Sampling variability was quantified as the within-case coefficient of variation (CV), the root mean square of the per-case CVs; cases whose mean was near zero were left out."),
                sprintf(.("Quality thresholds were set at correlation \u2265%s and CV \u2264%s%%."), correlation_threshold, cv_threshold)
            )

            correlation_sentence <- if (is.null(metrics$overall_corr) || is.na(metrics$overall_corr)) {
                .("Correlation metrics were not estimable with the available data.")
            } else if (has_reference && length(ref_corr) > 1) {
                shown <- metrics$bounded_below
                paste(c(
                    sprintf(if (metrics$overall_corr >= correlation_threshold)
                                .("The mean Spearman correlation between regional and reference measurements was %s (range %s to %s across regions), which meets the %s threshold set for this analysis.")
                            else
                                .("The mean Spearman correlation between regional and reference measurements was %s (range %s to %s across regions), below the %s threshold set for this analysis."),
                            fr(metrics$overall_corr), fr(min(ref_corr)), fr(max(ref_corr)), correlation_threshold),
                    private$.ciBelowText(metrics, correlation_threshold),
                    if (length(shown) > 0)
                        sprintf(.("The correlation of region(s) %s was shown to be below the threshold (upper 95%% confidence limit below it)."),
                                paste(sprintf("'%s'", shown), collapse = ", "))),
                    collapse = " ")
            } else if (has_reference) {
                r <- metrics$overall_corr
                meets <- r >= correlation_threshold
                ci <- metrics$overall_ci
                if (length(ci) == 2 && !any(is.na(ci))) {
                    if (meets && ci[1] < correlation_threshold)
                        sprintf(.("The Spearman correlation between the regional and reference measurements was %s (95%% CI %s to %s); the point estimate meets the %s threshold set for this analysis, but the lower confidence limit does not."),
                                fr(r), fr(ci[1]), fr(ci[2]), correlation_threshold)
                    else
                        sprintf(if (meets) .("The Spearman correlation between the regional and reference measurements was %s (95%% CI %s to %s), which meets the %s threshold set for this analysis.")
                                else .("The Spearman correlation between the regional and reference measurements was %s (95%% CI %s to %s), below the %s threshold set for this analysis."),
                                fr(r), fr(ci[1]), fr(ci[2]), correlation_threshold)
                } else {
                    sprintf(if (meets) .("The Spearman correlation between the regional and reference measurements was %s, which meets the %s threshold set for this analysis.")
                            else .("The Spearman correlation between the regional and reference measurements was %s, below the %s threshold set for this analysis."),
                            fr(r), correlation_threshold)
                }
            } else {
                shown <- metrics$bounded_below
                pair_corr <- if (is.null(metrics$pair_corr)) numeric(0) else metrics$pair_corr
                ci <- metrics$overall_ci
                if (length(pair_corr) == 1 && length(ci) == 2 && !any(is.na(ci))) {
                    meets <- metrics$overall_corr >= correlation_threshold
                    paste(c(
                        if (meets && ci[1] < correlation_threshold)
                            sprintf(.("The Spearman correlation between the two regional measurements was %s (95%% CI %s to %s); the point estimate meets the %s threshold set for this analysis, but the lower confidence limit does not."),
                                    fr(metrics$overall_corr), fr(ci[1]), fr(ci[2]), correlation_threshold)
                        else
                            sprintf(if (meets)
                                        .("The Spearman correlation between the two regional measurements was %s (95%% CI %s to %s), which meets the %s threshold set for this analysis.")
                                    else
                                        .("The Spearman correlation between the two regional measurements was %s (95%% CI %s to %s), below the %s threshold set for this analysis."),
                                    fr(metrics$overall_corr), fr(ci[1]), fr(ci[2]), correlation_threshold),
                        if (length(shown) > 0)
                            sprintf(.("The correlation of the region pair(s) %s was shown to be below the threshold (upper 95%% confidence limit below it)."),
                                    paste(sprintf("'%s'", shown), collapse = ", "))),
                        collapse = " ")
                } else {
                    meets <- metrics$overall_corr >= correlation_threshold
                    paste(c(
                        if (length(pair_corr) > 1) {
                            sprintf(if (meets)
                                        .("The mean Spearman correlation between regional measurements was %s (range %s to %s across pairs), which meets the %s threshold set for this analysis.")
                                    else
                                        .("The mean Spearman correlation between regional measurements was %s (range %s to %s across pairs), below the %s threshold set for this analysis."),
                                    fr(metrics$overall_corr), fr(min(pair_corr)), fr(max(pair_corr)), correlation_threshold)
                        } else {
                            sprintf(if (meets)
                                        .("The mean Spearman correlation between regional measurements was %s, which meets the %s threshold set for this analysis.")
                                    else
                                        .("The mean Spearman correlation between regional measurements was %s, below the %s threshold set for this analysis."),
                                    fr(metrics$overall_corr), correlation_threshold)
                        },
                        if (length(pair_corr) > 1) private$.ciBelowText(metrics, correlation_threshold),
                        if (length(shown) > 0)
                            sprintf(.("The correlation of the region pair(s) %s was shown to be below the threshold (upper 95%% confidence limit below it)."),
                                    paste(sprintf("'%s'", shown), collapse = ", "))),
                        collapse = " ")
                }
            }

            dropped <- if (is.null(metrics$icc_dropped)) character(0) else metrics$icc_dropped
            has_ci <- is_icc && !is.null(metrics$icc_lower) && !is.na(metrics$icc_lower) && !is.na(metrics$icc_upper)
            icc_sentence <- if (!is_icc) NULL else if (length(dropped) > 0 && has_ci) {
                sprintf(.("The ICC(2,1), computed without the regions measured in too few cases (%s), was %s (95%% CI %s to %s)."),
                        paste(dropped, collapse = ", "), f3(metrics$icc), f3(metrics$icc_lower), f3(metrics$icc_upper))
            } else if (length(dropped) > 0) {
                sprintf(.("The ICC(2,1), computed without the regions measured in too few cases (%s), was %s."),
                        paste(dropped, collapse = ", "), f3(metrics$icc))
            } else if (has_ci) {
                sprintf(.("The ICC(2,1) was %s (95%% CI %s to %s)."), f3(metrics$icc), f3(metrics$icc_lower), f3(metrics$icc_upper))
            } else {
                sprintf(.("The ICC(2,1) was %s."), f3(metrics$icc))
            }

            if (is_icc && !is.null(metrics$icc_n) && metrics$icc_n < n)
                icc_sentence <- paste(icc_sentence, sprintf(
                    .("The ICC was computed on the %d cases with every measurement."), as.integer(metrics$icc_n)))

            variability_sentence <- if (!is.null(metrics$within_cv) && !is.na(metrics$within_cv) && isTRUE(metrics$ordinal)) {
                sprintf(.("The within-case CV was %s%%; it was not graded, because the measurements looked like an ordinal score or coarsely binned values."), private$.fmtCV(metrics$within_cv, cv_threshold))
            } else if (!is.null(metrics$within_cv) && !is.na(metrics$within_cv)) {
                sprintf(
                    if (metrics$within_cv <= cv_threshold / 2)
                        .("Sampling variability was low (within-case CV = %s%%).")
                    else if (metrics$within_cv <= cv_threshold)
                        .("Sampling variability was moderate (within-case CV = %s%%).")
                    else
                        .("Sampling variability was high (within-case CV = %s%%)."),
                    private$.fmtCV(metrics$within_cv, cv_threshold))
            } else {
                .("Sampling variability could not be estimated.")
            }

            bias_sentence <- if (isTRUE(metrics$reference_constant)) {
                .("Systematic differences were not assessed because the reference had the same value in every case.")
            } else if (isTRUE(metrics$ordinal)) {
                .("Continuous percentage-margin bias testing was not applied because the measurements are ordinal or coarsely binned.")
            } else if (length(rows) == 0) {
                .("Bias testing could not be performed because too few cases had paired measurements.")
            } else if (info$any) {
                paste(vapply(info$rows, private$.biasSentence, ""), collapse = " ")
            } else {
                private$.noMaterialBiasSentence(rows)
            }
            loa_sentence <- if (length(rows) > 0 && !isTRUE(metrics$reference_constant)) private$.loaSentence(rows) else NULL

            quality_sentence <- switch(verdict,
                bias = if (has_reference)
                        .("A material systematic difference from the reference measurement was present, so the affected regional measurement should not substitute for the reference without calibration, whatever the correlation and CV.")
                      else
                        .("A material systematic difference between regions was present, so the regions should not be used interchangeably until it is resolved, whatever the correlation and CV."),
                met = if (has_reference)
                        sprintf(.("The sampling approach met the predefined correlation and CV criteria, and the average difference of every comparison with the reference was shown to lie within the %s%% margin."), margin)
                      else
                        sprintf(.("The sampling approach met the predefined correlation and CV criteria, and the average difference of every comparison between regions was shown to lie within the %s%% margin."), margin),
                met_uncertain = .("The sampling approach met the predefined correlation and CV criteria on average, but agreement was not confirmed: a systematic difference was not ruled out, a region could not be assessed, or a correlation was below the threshold as a point estimate."),
                moderate = sprintf(.("The sampling approach met the correlation and CV criteria only after relaxing them to correlation \u2265 %s and CV \u2264 %s%%."),
                                   signif(correlation_threshold - 0.2, 6), signif(cv_threshold * 1.5, 6)),
                inadequate = .("The sampling approach did not meet the predefined quality criteria."),
                ordinal = .("No sampling verdict was given, because the measurements looked like an ordinal score or coarsely binned values and the CV and percentage-difference criteria assume a finely measured continuous scale."),
                level = if (has_reference)
                        .("A difference from the reference changed with the level and lay beyond the margin at one or both ends of the observed range, so agreement across the range was not supported although the correlation and CV thresholds were met; a slope alone was not graded as material.")
                      else
                        .("A difference between regions changed with the level and lay beyond the margin at one or both ends of the observed range, so agreement across the range was not supported although the correlation and CV thresholds were met; a slope alone was not graded as material."),
                .("Data were insufficient to evaluate overall sampling quality against predefined criteria."))

            clinical_sentence <- if (verdict == "bias" && !has_reference) {
                if (!is.null(info$culprit))
                    sprintf(.("In this dataset region '%s' differs systematically from the other regions, which agree with one another, so the regions should not be used interchangeably until the difference is resolved."), info$culprit)
                else
                    sprintf(.("In this dataset regions differ systematically (%s), so the regions should not be used interchangeably until the differences are resolved."), info$pairs)
            } else if (verdict == "bias") {
                paste(c(
                    if (nzchar(info$regions))
                        sprintf(.("In this dataset region(s) %s are systematically offset from the reference, so they should be calibrated before being used in its place."), info$regions)
                    else
                        .("In this dataset the mean of all regions is systematically offset from the reference, although no single region is materially offset on its own."),
                    if (info$opposite) .("The regions are offset in opposite directions, so each needs its own calibration.")),
                    collapse = " ")
            } else if (verdict == "level" && has_reference) {
                .("In this dataset a regional measurement differs from the reference by an amount that changes with the level, so it should be calibrated across the range of the marker before being used in its place.")
            } else if (verdict == "level") {
                .("In this dataset the regions differ by an amount that changes with the level, so they should not be used interchangeably until the difference is resolved across the range of the marker.")
            } else if (verdict == "ordinal") {
                .("In this dataset the measurements looked like an ordinal score or coarsely binned values, so their agreement should be judged with weighted kappa or category agreement rather than with the CV.")
            } else if (verdict == "met_uncertain") {
                .("In this dataset the regional measurements met the correlation and variability thresholds on average, but agreement was not confirmed.")
            } else if (verdict == "inadequate") {
                .("In this dataset the regional measurements did not meet the predefined correlation and variability thresholds, so single-region sampling may not adequately represent the case.")
            } else if (verdict == "moderate") {
                .("In this dataset the regional measurements met the quality criteria only under relaxed correlation and variability thresholds, so sampling broader tissue or multiple regions should be considered.")
            } else if (verdict == "insufficient") {
                .("In this dataset, the available data were insufficient to evaluate agreement against the predefined thresholds.")
            } else if (!is.null(metrics$within_cv) && !is.na(metrics$within_cv)) {
                if (metrics$within_cv <= cv_threshold / 2) {
                    .("In this dataset, measurement variability was well within the CV threshold set for this analysis.")
                } else if (metrics$within_cv <= cv_threshold) {
                    .("In this dataset, measurement variability was within, but close to, the CV threshold set for this analysis.")
                } else {
                    .("In this dataset, measurement variability exceeded the CV threshold set for this analysis.")
                }
            } else {
                .("In this dataset, the available data were insufficient to quantify measurement variability.")
            }

            paste0(
                "<h3>", .("Copy-Ready Report Sentences"), "</h3>",
                "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border: 1px solid #dee2e6; border-radius: 5px; color: inherit;'>",
                "<h4>", .("Methods Section:"), "</h4>",
                "<p style='font-family: monospace; background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-left: 4px solid #007bff;'>",
                htmltools::htmlEscape(paste(methods, collapse = " ")),
                "</p>",
                "<h4>", .("Results Section:"), "</h4>",
                "<p style='font-family: monospace; background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-left: 4px solid #28a745;'>",
                htmltools::htmlEscape(paste(c(correlation_sentence, metrics$inverse_text, icc_sentence, variability_sentence, bias_sentence, loa_sentence, quality_sentence), collapse = " ")),
                "</p>",
                "<h4>", .("Clinical Interpretation:"), "</h4>",
                "<p style='font-family: monospace; background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-left: 4px solid rgba(138, 155, 172, 0.85);'>",
                htmltools::htmlEscape(clinical_sentence),
                "</p>",
                "</div>",
                "<p><strong>", .("Usage:"), "</strong> ", .("Click and drag to select text, then copy (Ctrl+C/Cmd+C) for use in reports."), "</p>"
            )
        },

        .generateHeterogeneityInterpretation = function(whole_section, biopsy_data, study_design = "reference_based") {
            cv_threshold <- self$options$cv_threshold
            correlation_threshold <- self$options$correlation_threshold
            metrics <- private$.calculateInterpretationMetrics(whole_section, biopsy_data, private$.repro_stats, study_design)

            assessment <- private$.formatClinicalAssessment(metrics, cv_threshold, correlation_threshold)
            # The substitution verdict is the analysis's main clinical finding; readers
            # who look only at the notices must see it too.
            if (identical(private$.verdict(metrics, cv_threshold, correlation_threshold), "bias")) {
                info <- private$.materialInfo(metrics$bias_rows)
                margin <- self$options$bias_margin
                private$.addNotice("STRONG_WARNING", .("Material systematic difference"), paste(
                    if (!metrics$has_reference && !is.null(info$culprit))
                        sprintf(.("Region '%s' differs systematically from every other region by more than the %s%% margin, while the other regions agree; the regions cannot be used interchangeably."), info$culprit, margin)
                    else if (!metrics$has_reference)
                        sprintf(.("Regions differ systematically by more than the %s%% margin (%s), so the regions cannot be used interchangeably."), margin, info$pairs)
                    else if (nzchar(info$regions))
                        sprintf(.("Region(s) %s are offset from the reference by more than the %s%% margin and should not replace it without calibration."), info$regions, margin)
                    else
                        sprintf(.("The mean of all regions is offset from the reference by more than the %s%% margin, although no single region is materially offset on its own."), margin),
                    private$.assessmentPointer()))
            }
            if (isTRUE(metrics$level_beyond) &&
                !(private$.verdict(metrics, cv_threshold, correlation_threshold) %in% c("bias", "ordinal", "insufficient")))
                private$.addNotice("WARNING", .("Difference changes with the level"), paste(
                    sprintf(.("A difference between measurements changes with the level and lies beyond the %s%% margin at one or both ends of the observed range, so agreement across the range is not supported. It is not graded as material, because unequal measurement error can exaggerate a slope."),
                            self$options$bias_margin),
                    private$.assessmentPointer()))
            if (isTRUE(self$options$generate_recommendations) && !isTRUE(self$options$showInterpretation))
                private$.addNotice("INFO", .("Recommendations not shown"),
                    .("Clinical recommendations are shown inside the clinical interpretation; tick Clinical interpretation under Output Options to see them."))
            recommendations <- if (self$options$generate_recommendations) {
                private$.generateRecommendations(metrics, cv_threshold)
            } else ""
            report_sentences <- if (isTRUE(self$options$showReportSentences)) {
                private$.generateReportSentences(metrics, cv_threshold, correlation_threshold)
            } else ""

            # The Study Design line counts the cases actually analysed (it used to
            # count rows, and claimed k measurements for every case).
            design <- if (metrics$has_reference && metrics$n_biopsies == 1) {
                sprintf(.("%d cases with a reference measurement and one regional measurement."), as.integer(metrics$n_cases))
            } else if (metrics$has_reference) {
                sprintf(.("%d cases with a reference measurement and at least one of %d regional measurements."),
                        as.integer(metrics$n_cases), as.integer(metrics$n_biopsies))
            } else if (metrics$n_biopsies == 2) {
                sprintf(.("%d cases with both regional measurements."), as.integer(metrics$n_cases))
            } else {
                sprintf(.("%d cases with at least two of %d regional measurements."),
                        as.integer(metrics$n_cases), as.integer(metrics$n_biopsies))
            }
            if (metrics$n_complete < metrics$n_cases)
                design <- paste(design, sprintf(.("%d of these cases have every measurement."), as.integer(metrics$n_complete)))

            interpretation <- paste0(
                "<h3>", .("IHC Heterogeneity Analysis Report"), "</h3>",
                "<p><strong>", .("Study Design:"), "</strong> ", design, "</p>",
                assessment,
                recommendations
            )

            self$results$interpretation$setContent(
                if (isTRUE(self$options$showInterpretation)) interpretation else "")
            self$results$report_sentences$setContent(report_sentences)
            self$results$assumptions$setContent(
                if (isTRUE(self$options$showAssumptions)) private$.generateAssumptionsContent(metrics) else "")
            private$.generatePlainLanguageSummary(metrics)
        },

        # Methodology panel: what THIS run did, as whole translatable sentences.
        # It used to call every analysis a "computational simulation" following
        # Zilenaite-Petrulaitiene et al. (2025) - a method (Haralick entropy from
        # hexagonal subsampling of DIA output) that is not implemented here - and
        # to call the reference a "gold standard" even when none was supplied.
        # The reference list of the Methodology & Assumptions panel, for the methods this run used.
        .assumptionsReferences = function(metrics) {
            # i18n-exempt: bibliographic citations (authors, journal, year, pages) are not translated
            c(
                "<li>Koo TK, Li MY. J Chiropr Med 2016;15(2):155-163.</li>",
                "<li>McGraw KO, Wong SP. Psychol Methods 1996;1(1):30-46.</li>",
                "<li>Bland JM, Altman DG. Lancet 1986;1(8476):307-310.</li>",
                "<li>Bland JM, Altman DG. Lancet 1995;346(8982):1085-1087.</li>",
                "<li>Bland JM, Altman DG. Stat Methods Med Res 1999;8(2):135-160.</li>",
                if (metrics$has_reference || length(metrics$pair_corr) > 0) "<li>Bonett DG, Wright TA. Psychometrika 2000;65(1):23-28.</li>",
                "<li>Schuirmann DJ. J Pharmacokinet Biopharm 1987;15(6):657-680.</li>",
                if (any(vapply(metrics$bias_rows, function(r) !is.null(r$prop), logical(1))))
                    "<li>MacKinnon JG, White H. J Econometrics 1985;29(3):305-325.</li>",
                if (any(vapply(metrics$bias_rows, function(r) !is.null(r$prop), logical(1))))
                    "<li>Krouwer JS. Stat Med 2008;27(5):778-780.</li>",
                if (isTRUE(private$.ss_done)) "<li>Bonett DG. Stat Med 2002;21(9):1331-1335.</li>"
            )
        },

        .generateAssumptionsContent = function(metrics) {
            li <- function(label, text) paste0("<li><strong>", label, "</strong> ", text, "</li>")
            section <- function(title, tint, items) paste0(
                "<div style='margin: 15px 0;'><h4>", title, "</h4>",
                "<div style='background-color: ", tint, "; padding: 12px; border-radius: 5px; color: inherit;'><ul>",
                paste(items, collapse = ""), "</ul></div></div>")
            is_icc <- identical(metrics$icc_method, "icc")

            methods <- c(
                li(.("Correlation:"), if (metrics$has_reference)
                    .("Spearman rank correlation between each region and the reference; each region is graded on its own and the mean is reported. CIs use the Fisher z transformation with the variance of Bonett & Wright (2000).")
                  else .("Spearman rank correlation between each pair of regions, averaged over pairs.")),
                li(.("Reliability:"), if (is_icc)
                    .("Intraclass correlation ICC(2,1), absolute agreement, two-way random effects, with the F-based 95% CI of McGraw & Wong (1996); the consistency form ICC(3,1) is shown beside it.")
                  else .("An intraclass correlation could not be estimated from these data.")),
                li(.("Variability:"), .("Coefficient of variation per case (SD / mean of the case's measurements), combined over cases as a root mean square (the within-case CV); cases whose mean is near zero are left out.")),
                li(.("Systematic difference:"), if (!is.null(metrics$bias_coverage))
                    private$.incompleteBiasMethods(metrics)
                  else if (isTRUE(metrics$ordinal))
                    .("Paired mean differences with their 95% CIs and Bland-Altman 95% limits of agreement. The percentage-margin rules (ruled out, material) were not applied, because the measurements look like an ordinal score or coarsely binned values.")
                  else sprintf(
                    if (metrics$has_reference && metrics$n_biopsies == 1)
                        .("Paired t-test of region minus reference, with the 95%% CI of the mean difference and Bland-Altman 95%% limits of agreement. With a margin of %s%% of the reference mean, a difference is ruled out when its 90%% CI lies within the margin (two one-sided tests) and material when its 95%% CI lies entirely beyond it; otherwise it is inconclusive. The CI of the percentage difference is a Fieller interval.")
                    else if (metrics$has_reference)
                        .("Per-region paired t-test of region minus reference (and of the mean of all regions), with the 95%% CI of the mean difference and Bland-Altman 95%% limits of agreement. With a margin of %s%% of the reference mean, a difference is ruled out when its 90%% CI lies within the margin (two one-sided tests) and material when a Bonferroni-adjusted CI lies entirely beyond it; otherwise it is inconclusive. The CIs of the percentage difference are Fieller intervals.")
                    else if (metrics$n_biopsies == 2)
                        .("Paired t-test of the two regions, with the 95%% CI of the mean difference and Bland-Altman 95%% limits of agreement, the difference expressed as a percentage of the mean of the two. With a margin of %s%%, a difference is ruled out when its 90%% CI lies within the margin (two one-sided tests) and material when its 95%% CI lies entirely beyond it; otherwise it is inconclusive. The CI of the percentage difference is a Fieller interval.")
                    else
                        .("Paired t-test of every pair of regions, with the 95%% CI of the mean difference and Bland-Altman 95%% limits of agreement, each difference expressed as a percentage of the mean of the two regions. With a margin of %s%%, a pair is ruled out when its 90%% CI lies within the margin (two one-sided tests) and material when a Bonferroni-adjusted CI lies entirely beyond it; the regions agree only when every pair is ruled out. The CIs of the percentage difference are Fieller intervals."),
                    self$options$bias_margin)),
                if (!isTRUE(metrics$reference_constant) &&
                    any(vapply(metrics$bias_rows, function(r) !is.null(r$prop), logical(1))))
                    li(.("Proportional bias:"), private$.levelMethodText(metrics$has_reference)),
                if (metrics$has_reference)
                    li(.("Reference measurement:"), .("The reference (whole section, hotspot or overall score) is treated as the comparison standard; its own measurement error is not modeled.")),
                if (isTRUE(private$.vc_done))
                    li(.("Variance components:"), .("Two-way random-effects decomposition into case, method and residual variance on cases with every measurement."))
            )
            requirements <- c(
                li(.("Sample size:"), sprintf(.("At least 5 cases are required; this run analyzed %d cases."), as.integer(metrics$n_cases))),
                li(.("Measurement scale:"), .("Continuous biomarker values (percentages, scores or quantitative units).")),
                li(.("Independence:"), .("Regional measurements of a case are treated as exchangeable, independently sampled measurements of that case.")),
                li(.("Normality:"), .("The t-test CIs and the limits of agreement assume roughly normal differences.")),
                li(.("Monotonicity:"), .("Spearman correlation measures monotonic association and is blind to systematic offsets."))
            )
            limitations <- c(
                li(.("Biomarker specificity:"), .("Findings may not generalise to other biomarkers or tissue types.")),
                li(.("Pre-analytical factors:"), .("Fixation, processing and staining variation are not separated from sampling variation.")),
                li(.("Observers:"), .("Inter- and intra-observer variation is not separated from regional variation.")),
                li(.("Scope:"), sprintf(.("The quality thresholds (correlation %s, CV %s%%) are set in the analysis options; results describe the cases analyzed and are not an external validation."),
                                        self$options$correlation_threshold, self$options$cv_threshold))
            )
            references <- private$.assumptionsReferences(metrics)
            paste0(
                "<h3>", .("Methodology & Assumptions"), "</h3>",
                section(.("Methods used in this run"), "rgba(33, 152, 239, 0.13)", methods),
                section(.("Data requirements and assumptions"), "rgba(255, 169, 33, 0.14)", requirements),
                section(.("Limitations"), "rgba(255, 33, 67, 0.09)", limitations),
                section(.("References"), "rgba(33, 159, 33, 0.1)", references)
            )
        },

        .populateGlossary = function() {
            entry <- function(term, text) paste0("<li><strong>", term, "</strong> ", text, "</li>")
            block <- function(title, border, items) paste0(
                "<div style='margin: 15px 0; padding: 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid ",
                border, "; border-radius: 4px; color: inherit;'>",
                "<h4 style='color: inherit; margin-top: 0;'>", title, "</h4>",
                "<ul style='margin: 10px 0; padding-left: 20px;'>", paste(items, collapse = ""), "</ul></div>")
            glossary_content <- paste0(
                "<div style='max-width: 800px; margin: 0 auto; font-family: Arial, sans-serif;'>",
                "<h3 style='color: inherit; border-bottom: 2px solid #4a90e2; padding-bottom: 8px;'>", .("Statistical Terms Glossary"), "</h3>",
                block(.("Correlation"), "#4a90e2", c(
                    entry(.("Spearman correlation:"), .("Rank-order agreement between two sets of measurements, from -1 to +1. It is not affected by outliers or skewed distributions, and it cannot see a constant offset. This analysis compares it with the correlation threshold you set.")))),
                block(.("Reliability"), "#ff8c42", c(
                    entry(.("ICC(2,1), absolute agreement:"), .("The share of the total variation in scores that comes from genuine differences between cases; a systematic offset between measurements counts against it. Bands (Koo & Li 2016): above 0.90 excellent, 0.75 to 0.90 good, 0.50 to 0.75 moderate, below 0.50 poor.")),
                    entry(.("ICC(3,1), consistency:"), .("The same ratio with systematic offsets removed; it is shown beside the absolute-agreement form so an offset can be seen.")))),
                block(.("Variability"), "#48bb78", c(
                    entry(.("CV (coefficient of variation):"), .("SD divided by the mean, times 100, for one case's measurements. This analysis grades it against the CV threshold you set: low at or below half the threshold, moderate within it, high above it. The within-case CV combines the cases as a root mean square. It is unstable when the mean is near zero, so such cases are left out.")),
                    entry(.("Proportional bias:"), .("A difference between two measurements that changes with the level of the marker - for example a biopsy that reads higher than the whole section in low cases and lower in high cases. A measurement's own error tilts a slope fitted against it, so this analysis requires the slopes against each of the two measurements compared (a region and the reference, or two regions) and against their mean to agree in direction, and shows the slope against the mean. An average difference can hide it, and a fixed correction cannot remove it.")),
                    entry(.("Limits of agreement:"), .("Mean difference plus or minus 1.96 SD of the differences: the range expected to hold 95% of individual differences between the two measurements compared (a region and the reference, or two regions).")),
                    entry(.("Variance components:"), .("The total variance split into between-case, between-method and residual (within-case) parts.")))),
                block(.("Verdicts"), "#6b7280", c(
                    entry(.("Agreement thresholds met:"), .("The correlation and CV thresholds you set are met, every region's correlation reaches the correlation threshold as a point estimate, and the average difference of every comparison was shown to lie within your margin (90% CI inside it); a difference that changes with the level must also lie within it at both ends of the range. If the thresholds are met on average but a region falls short or a difference was not ruled out, the verdict is 'met, not confirmed'. Either way this is average agreement: individual cases can differ by as much as the limits of agreement.")),
                    entry(.("Moderate sampling:"), .("The thresholds are met only after relaxing them to the correlation threshold minus 0.2 and 1.5 times the CV threshold. This band is a heuristic of this analysis, not a published criterion.")),
                    entry(.("Agreement not confirmed, the difference changes with the level:"), .("A difference that changes with the level (the slopes against both measurements and against their mean agree in direction) lies beyond your margin at one or both ends of the observed range. It is not graded as material, because unequal measurement error can exaggerate a slope, but agreement across the range is not supported, so the thresholds cannot be reported as met.")),
                    entry(.("Not adequate for substitution:"), .("A systematic difference was shown to exceed your margin (Bonferroni-adjusted CI entirely beyond it); correlation and CV cannot rescue it.")))),
                block(.("IHC terms"), "#805ad5", c(
                    entry(.("Spatial heterogeneity:"), .("Variation in biomarker expression across regions of the same tumor.")),
                    entry(.("H-score:"), .("(1 \u00d7 % weak) + (2 \u00d7 % moderate) + (3 \u00d7 % strong) staining; range 0 to 300.")),
                    entry(.("Proliferation index:"), .("Percentage of tumor cells staining positive (for example Ki67); range 0 to 100."))))
            , "</div>")
            self$results$glossary$setContent(glossary_content)
        },

        .generatePlainLanguageSummary = function(metrics) {
            if (!self$options$showSummary) return()

            cv_thr <- self$options$cv_threshold
            cor_thr <- self$options$correlation_threshold
            ft <- function(x) private$.fmtEdge(x, cor_thr, 3L)
            verdict <- private$.verdict(metrics, cv_thr, cor_thr)
            info <- private$.materialInfo(metrics$bias_rows)
            icc_value <- metrics$icc
            is_icc <- identical(metrics$icc_method, "icc") && !is.na(icc_value)
            within_cv <- metrics$within_cv

            # The summary opens with the SAME verdict as the Clinical Assessment. It
            # used to grade only the ICC, so "regional measurements agree closely"
            # and "the measurements gave similar values" sat under MODERATE,
            # INADEQUATE and even INSUFFICIENT DATA verdicts.
            headline <- switch(verdict,
                met = .("Overall: the regional measurements met your agreement thresholds in this dataset."),
                met_uncertain = paste(.("Overall: the regional measurements met your correlation and variability thresholds on average, but agreement was not confirmed."), private$.assessmentPointer()),
                moderate = .("Overall: the regional measurements met your thresholds only after relaxing them, so a single region may not represent the case well."),
                inadequate = .("Overall: the regional measurements did not meet your agreement thresholds."),
                level = paste(.("Overall: agreement was not confirmed, because a difference between measurements changes with the level and lies beyond your margin at one or both ends of the observed range."), private$.assessmentPointer()),
                ordinal = .("Overall: no verdict, because the measurements look like an ordinal score or coarsely binned values and the thresholds of this analysis assume a finely measured continuous scale."),
                bias = if (!metrics$has_reference && !is.null(info$culprit))
                        sprintf(.("Overall: region '%s' differs systematically from the other regions, so the regions cannot be used interchangeably."), info$culprit)
                    else if (!metrics$has_reference)
                        sprintf(.("Overall: regions differ systematically (%s), so the regions cannot be used interchangeably."), info$pairs)
                    else if (nzchar(info$regions))
                        sprintf(.("Overall: region(s) %s differ systematically from the reference and cannot replace it without calibration."), info$regions)
                    else
                        .("Overall: the mean of all regions is systematically offset from the reference, so the regions cannot replace it without calibration."),
                .("Overall: the data were not sufficient to judge agreement."))

            # One whole sentence per band (no translated label spliced in), and
            # wording about where the variation comes from rather than a verdict.
            agreement_sentence <- if (is_icc && !(verdict %in% c("met", "met_uncertain"))) {
                # No claim about where the variation comes from beside a failing
                # verdict ("almost all ... not from which measurement was used" sat
                # under a bias headline).
                template <- switch(private$.iccBand(icc_value),
                    excellent = .("Excellent reliability band (ICC = %s)."),
                    good = .("Good reliability band (ICC = %s)."),
                    moderate = .("Moderate reliability band (ICC = %s)."),
                    poor = .("Poor reliability band (ICC = %s)."))
                paste0("<li><strong>", .("Agreement Level:"), "</strong> ", sprintf(template, private$.fmtEdge(icc_value, c(0.50, 0.75, 0.90), 3L)), "</li>")
            } else if (is_icc) {
                template <- switch(private$.iccBand(icc_value),
                    excellent = .("Excellent (ICC = %s): almost all of the variation in scores comes from differences between cases, not from which measurement was used."),
                    good = .("Good (ICC = %s): most of the variation in scores comes from differences between cases rather than from which measurement was used."),
                    moderate = .("Moderate (ICC = %s): a substantial part of the variation in scores comes from which measurement was used."),
                    poor = .("Poor (ICC = %s): much of the variation in scores comes from which measurement was used rather than from differences between cases."))
                paste0("<li><strong>", .("Agreement Level:"), "</strong> ", sprintf(template, private$.fmtEdge(icc_value, c(0.50, 0.75, 0.90), 3L)), "</li>")
            } else {
                paste0("<li><strong>", .("Agreement Level:"), "</strong> ",
                       .("Not available - an ICC could not be estimated with the provided data."), "</li>")
            }

            variability_sentence <- if (!is.na(within_cv) && isTRUE(metrics$ordinal)) {
                paste0("<li><strong>", .("Variability:"), "</strong> ",
                       sprintf(.("CV = %s%%, not graded because the measurements look like an ordinal score or coarsely binned values."), private$.fmtCV(within_cv, cv_thr)), "</li>")
            } else if (!is.na(within_cv)) {
                template <- if (within_cv <= cv_thr / 2) {
                    .("Low (CV = %s%%, graded against your %s%% threshold) - measurements of the same case were consistent.")
                } else if (within_cv <= cv_thr) {
                    .("Moderate (CV = %s%%, graded against your %s%% threshold) - measurements of the same case varied moderately.")
                } else {
                    .("High (CV = %s%%, graded against your %s%% threshold) - measurements of the same case varied substantially.")
                }
                paste0("<li><strong>", .("Variability:"), "</strong> ", sprintf(template, private$.fmtCV(within_cv, cv_thr), private$.fmtNum(cv_thr)), "</li>")
            } else {
                paste0("<li><strong>", .("Variability:"), "</strong> ",
                       .("Not available - insufficient data to estimate variability."), "</li>")
            }

            shown <- if (is.null(metrics$shown_below)) character(0) else metrics$shown_below
            correlation_sentence <- if (length(shown) > 0 && !isTRUE(metrics$has_reference)) {
                weakest <- shown[which.min(metrics$pair_corr[shown])]
                paste0("<li><strong>", .("Correlation:"), "</strong> ", htmltools::htmlEscape(sprintf(
                    .("The weakest pair of regions, '%s', correlated %s, shown to be below your %s threshold; the average was %s."),
                    weakest, ft(metrics$pair_corr[[weakest]]), cor_thr, ft(metrics$overall_corr))), "</li>")
            } else if (length(shown) > 0) {
                # The statistic the verdict grades, not only the mean.
                weakest <- shown[which.min(metrics$ref_corr[shown])]
                paste0("<li><strong>", .("Correlation:"), "</strong> ", htmltools::htmlEscape(sprintf(
                    .("The weakest region, '%s', correlated %s with the reference, shown to be below your %s threshold; the average was %s."),
                    weakest, ft(metrics$ref_corr[[weakest]]), cor_thr, ft(metrics$overall_corr))), "</li>")
            } else if (!is.na(metrics$overall_corr)) {
                paste0("<li><strong>", .("Correlation:"), "</strong> ", sprintf(
                    if (metrics$overall_corr >= cor_thr) .("Average correlation of %s, which meets your %s threshold.")
                    else .("Average correlation of %s, below your %s threshold."),
                    ft(metrics$overall_corr), cor_thr), "</li>")
            } else {
                paste0("<li><strong>", .("Correlation:"), "</strong> ",
                       .("Not available - correlation metrics were not estimable."), "</li>")
            }

            icc_n <- if (!is.null(metrics$icc_n)) metrics$icc_n else metrics$n_cases
            interpretation <- if (is_icc) {
                if (is.na(metrics$icc_lower) && isTRUE(metrics$icc_no_residual))
                    .("The ICC reported here is the absolute-agreement form: it is the share of the total variation in scores that comes from genuine differences between cases rather than from which region was measured, and a consistent offset between regions counts against it. It is not the proportion of cases whose scores matched, and it depends on how spread out your cohort is - the same measurement error yields a lower ICC when the cases have a narrow range of values. Its confidence interval cannot be estimated here, because the measurements of every case differ by exactly the same amounts.")
                else if (is.na(metrics$icc_lower))
                    .("The ICC reported here is the absolute-agreement form: it is the share of the total variation in scores that comes from genuine differences between cases rather than from which region was measured, and a consistent offset between regions counts against it. It is not the proportion of cases whose scores matched, and it depends on how spread out your cohort is - the same measurement error yields a lower ICC when the cases have a narrow range of values. The Satterthwaite confidence interval could not be stably estimated for these data.")
                else
                sprintf(.("The ICC reported here is the absolute-agreement form: it is the share of the total variation in scores that comes from genuine differences between cases rather than from which region was measured, and a consistent offset between regions counts against it. It is not the proportion of cases whose scores matched, and it depends on how spread out your cohort is - the same measurement error yields a lower ICC when the cases have a narrow range of values. The 95%% CI columns of the Reproducibility Assessment table show how precisely these %d cases pin the figure down."),
                        as.integer(icc_n))
            } else if (!is.na(within_cv) && isTRUE(metrics$ordinal)) {
                .("The measurements look like an ordinal score or coarsely binned values, so the within-case CV is not graded; assess agreement with weighted kappa or category agreement.")
            } else if (!is.na(within_cv)) {
                if (within_cv <= cv_thr / 2) {
                    sprintf(.("Variability between measurements was low in this dataset (within-case CV at or below %s%%, half your configured threshold)."), private$.fmtNum(cv_thr / 2))
                } else if (within_cv <= cv_thr) {
                    sprintf(.("Variability between measurements was moderate in this dataset (within-case CV within your configured %s%% threshold)."), private$.fmtNum(cv_thr))
                } else {
                    sprintf(.("Variability between measurements was high in this dataset (within-case CV above your configured %s%% threshold)."), private$.fmtNum(cv_thr))
                }
            } else {
                .("Data were insufficient to characterize sampling reliability.")
            }

            opening <- if (metrics$n_biopsies == 1) {
                sprintf(.("We analyzed %d cases, each measured in one region and by a reference measurement, to see how well the regional measurement represents the biomarker expression of a case."),
                        as.integer(metrics$n_cases))
            } else {
                sprintf(.("We analyzed %d cases, each measured in up to %d regions, to see how well regional measurements represent the biomarker expression of a case."),
                        as.integer(metrics$n_cases), as.integer(metrics$n_biopsies))
            }

            summary_content <- paste0(
                "<div style='max-width: 700px; margin: 0 auto; padding: 20px; background-color: rgba(138, 155, 172, 0.06); border-radius: 8px; font-family: Arial, sans-serif; color: inherit;'>",
                "<h3 style='color: inherit; margin-bottom: 15px; text-align: center;'> ", .("Analysis Summary in Plain Language"), "</h3>",
                "<div style='background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 15px; border-radius: 6px; margin: 15px 0; border-left: 4px solid #007bff;'>",
                "<p style='margin: 0; font-size: 16px; line-height: 1.6;'>", htmltools::htmlEscape(opening), "</p>",
                "<p style='margin: 8px 0 0 0; font-size: 16px; line-height: 1.6;'><strong>", htmltools::htmlEscape(headline), "</strong></p>",
                "</div>",
                "<div style='background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 15px; border-radius: 6px; margin: 15px 0; border-left: 4px solid #28a745;'>",
                "<h4 style='color: inherit; margin-top: 0;'> ", .("Key Findings:"), "</h4>",
                "<ul style='margin: 5px 0; padding-left: 20px; line-height: 1.6;'>",
                agreement_sentence, variability_sentence, correlation_sentence,
                "</ul></div>",
                "<div style='background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 15px; border-radius: 6px; margin: 15px 0; border-left: 4px solid rgba(138, 155, 172, 0.85);'>",
                "<h4 style='color: inherit; margin-top: 0;'> ", .("Interpretation:"), "</h4>",
                "<p style='margin: 0; line-height: 1.6;'>", interpretation, "</p></div>",
                "<div style='text-align: center; margin-top: 15px; font-size: 14px; color: inherit;'>",
                "<p style='margin: 0;'>", .("This summary provides a simplified interpretation of the statistical results for clinical understanding."), "</p>",
                "</div></div>"
            )
            self$results$summary$setContent(summary_content)
        },

        .detectMisuse = function(whole_section, biopsy_data) {
            warnings <- character(0)
            has_reference <- !is.null(whole_section)

            # n = the cases actually analysed (usable cases, not rows)
            n_cases <- nrow(biopsy_data)
            if (n_cases < 10) {
                # Once, as a notice (it was repeated in the Data Quality box).
                private$.addNotice("STRONG_WARNING", .("Small sample"), sprintf(
                    .("Only %d cases are available. Reliability and variance estimates from fewer than 10 cases are imprecise; treat every coefficient below as provisional."), n_cases))
            }

            # No outlier check on the pooled values: their spread is the spread of
            # the patients, so a bimodal marker (20% ER-negative cases) was reported
            # as 20% outliers in valid data. Disagreement within a case is the CV
            # check below.
            cv_values <- private$.perCaseCV(whole_section, biopsy_data, has_reference, private$.cv_floor)
            if (any(!is.na(cv_values)) && !private$.ordinal) {
                high_cv_cases <- sum(cv_values > 50, na.rm = TRUE)
                if (high_cv_cases > sum(!is.na(cv_values)) * 0.2) {
                    warnings <- c(warnings, sprintf(.("Very high variability (CV > 50%%) detected in %d cases. This may indicate measurement inconsistencies or high biological heterogeneity."), as.integer(high_cv_cases)))
                }
            }

            # Constant values: the reference is checked too - a constant reference
            # used to leave "INSUFFICIENT DATA" with no actionable reason.
            is_constant <- private$.isConstant
            if (has_reference && is_constant(whole_section)) {
                private$.addNotice("WARNING", .("Constant reference measurement"), sprintf(
                    .("The reference variable '%s' is constant (the same value in every analyzed case), so no correlation with it can be estimated. Check the data."),
                    self$options$wholesection))
            }
            constant_regions <- names(biopsy_data)[vapply(biopsy_data, is_constant, logical(1))]
            if (length(constant_regions) > 0) {
                warnings <- c(warnings, sprintf(.("Regional measurements with the same value in every case: %s. Check for data entry errors."),
                                                paste(constant_regions, collapse = ", ")))
            }

            missing_percent <- sum(is.na(biopsy_data)) / (nrow(biopsy_data) * ncol(biopsy_data)) * 100
            if (missing_percent > 20) {
                warnings <- c(warnings, sprintf(.("High percentage of missing regional measurements (%s%%). This may affect reliability of heterogeneity assessment."), round(missing_percent, 1)))
            }

            if (any(c(whole_section, as.matrix(biopsy_data)) < 0, na.rm = TRUE)) {
                warnings <- c(warnings, .("Negative values detected. Most IHC biomarkers should have non-negative values (e.g., Ki67 %, H-scores). Verify data coding."))
            }

            max_value <- max(c(whole_section, as.matrix(biopsy_data)), na.rm = TRUE)
            if (is.finite(max_value) && max_value > 300) {
                warnings <- c(warnings, sprintf(.("Very high biomarker values detected (max: %s). Verify if these are appropriate for your biomarker scale (e.g., percentages should be \u2264100%%, H-scores \u2264300)."), round(max_value, 1)))
            }

            warnings
        },

        .compareCompartments = function(whole_section, biopsy_data, spatial_regions) {
            comp_table <- self$results$compartmentComparison

            groups <- private$.compartments(spatial_regions)
            private$.missingCompartmentNote(comp_table, groups)
            metrics <- private$.compartmentMetrics()
            blank_metric <- function(metric, region, note)
                .blankRow(comp_table, paste(metric, region, sep = "|"),
                          list(metric = metrics[[metric]], compartment = private$.cellSafe(region)), "compartment", note)
            analyzed <- if (length(groups$keep) >= 2) groups$keep
            for (region in setdiff(private$.compartmentLevels(), analyzed))
                for (metric in names(metrics))
                    blank_metric(metric, region, private$.notAnalyzedText(region, groups))
            if (length(groups$keep) < 2) {
                comp_table$setNote("too_few", sprintf(
                    .("A comparison needs at least 2 compartments with %d or more cases each."), groups$min_n))
                return()
            }

            has_reference <- !is.null(whole_section)
            if (!has_reference) {
                comp_table$setNote("no_reference", .("No reference measurement was supplied: the ICC is the agreement between regions, and the bias rows are not shown."))
            }
            cv_thr <- self$options$cv_threshold
            min_pairs <- private$.CLINICAL_CONSTANTS$MIN_PAIRS_BIAS

            stats_by <- list()
            for (region in groups$keep) {
                mask <- !is.na(groups$labels) & groups$labels == region
                ws <- if (has_reference) whole_section[mask] else NULL
                bd <- biopsy_data[mask, , drop = FALSE]
                icc <- private$.calculateICC(ws, bd, min_n = groups$min_n)
                cvs <- private$.perCaseCV(ws, bd, has_reference, private$.cv_floor)
                bias <- NULL
                if (has_reference) {
                    region_mean <- rowMeans(as.matrix(bd))
                    ok <- !is.na(ws) & is.finite(region_mean)
                    if (sum(ok) >= min_pairs) bias <- private$.biasRow(region_mean[ok], ws[ok])
                }
                stats_by[[region]] <- list(
                    icc = if (is.null(icc$result)) NULL else icc$result$agreement,
                    icc_reason = icc$reason,
                    icc_dropped = icc$dropped,
                    cv = private$.rmsCV(cvs),
                    n_cv = sum(!is.na(cvs)),
                    n_total = sum(mask),
                    bias = bias)
            }
            reduced <- Filter(function(st) st$n_cv < st$n_total, stats_by)
            if (length(reduced)) {
                counts <- vapply(names(reduced), function(g)
                    sprintf("%s (%d/%d)", g, reduced[[g]]$n_cv, reduced[[g]]$n_total), "")
                comp_table$setNote("cv_counts", private$.noteSafe(sprintf(
                    .("Cases with a defined CV out of all cases in each affected compartment: %s. Interpret bands based on few cases cautiously."),
                    paste(counts, collapse = ", "))))
            }
            # A compartment without an ICC, or whose ICC leaves out a region
            # measured in too few of its cases, is named (the main table does the
            # same); the row used to vanish, or be ranked against ICCs of more
            # measurements.
            no_icc <- Filter(function(g) is.null(stats_by[[g]]$icc), names(stats_by))
            if (length(no_icc) > 0)
                comp_table$setNote("icc_missing", private$.noteSafe(paste(vapply(no_icc, function(g)
                    paste(sprintf(.("No ICC for compartment '%s'."), g), stats_by[[g]]$icc_reason), ""), collapse = " ")))
            partial <- Filter(function(g) !is.null(stats_by[[g]]$icc) && length(stats_by[[g]]$icc_dropped) > 0, names(stats_by))
            if (length(partial) > 0)
                comp_table$setNote("icc_dropped", private$.noteSafe(sprintf(
                    .("Regions with fewer than %d values in a compartment are left out of that compartment's ICC, which then rests on fewer measurements than the others: %s."),
                    groups$min_n, paste(vapply(partial, function(g)
                        sprintf("%s: %s", g, paste(stats_by[[g]]$icc_dropped, collapse = ", ")), ""), collapse = "; "))))

            band <- function(x) if (x <= cv_thr / 2) 1L else if (x <= cv_thr) 2L else 3L
            for (region in names(stats_by)) {
                st <- stats_by[[region]]
                others <- stats_by[names(stats_by) != region]

                # ICC: "higher/lower" only when the 95% CIs do not overlap - the
                # point estimates of 7-8 cases per compartment used to be ranked.
                if (!is.null(st$icc)) {
                    a <- st$icc
                    comparison <- if (is.na(a$lower) || is.na(a$upper)) {
                        .("No CI available for comparison")
                    } else {
                        higher <- character(0)
                        lower <- character(0)
                        compared <- 0
                        for (o in names(others)) {
                            oi <- others[[o]]$icc
                            if (is.null(oi) || is.na(oi$lower) || is.na(oi$upper)) next
                            compared <- compared + 1
                            if (a$lower > oi$upper) higher <- c(higher, o)
                            if (a$upper < oi$lower) lower <- c(lower, o)
                        }
                        if (compared == 0) {
                            .("No CI available for comparison")
                        } else if (length(higher) + length(lower) == 0) {
                            .("95% CI overlaps all other available intervals")
                        } else {
                            paste(c(
                                if (length(higher)) sprintf(.("Higher than %s (95%% CIs do not overlap)"), paste(higher, collapse = ", ")),
                                if (length(lower)) sprintf(.("Lower than %s (95%% CIs do not overlap)"), paste(lower, collapse = ", "))),
                                collapse = "; ")
                        }
                    }
                    comp_table$setRow(rowKey = paste("icc", region, sep = "|"), values = private$.tableValues(list(
                        metric = metrics$icc, compartment = private$.cellSafe(region),
                        value = a$value, ci_lower = a$lower, ci_upper = a$upper,
                        comparison = private$.cellSafe(comparison))))
                } else {
                    comp_table$setRow(rowKey = paste("icc", region, sep = "|"), values = private$.tableValues(list(
                        metric = metrics$icc, compartment = private$.cellSafe(region),
                        value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_,
                        comparison = .("Not estimable - see note"))))
                }

                # CV: compared by the user's CV bands with EACH other compartment,
                # not a fixed 5-point window (which called 7.7% vs 12.5% "Similar
                # variability") and not their pooled mean (which called two equally
                # homogeneous compartments each "lower" than the rest).
                if (!is.na(st$cv)) {
                    higher <- character(0)
                    lower <- character(0)
                    compared <- 0
                    for (o in names(others)) {
                        oc <- others[[o]]$cv
                        if (is.na(oc)) next
                        compared <- compared + 1
                        if (band(st$cv) > band(oc)) higher <- c(higher, o)
                        if (band(st$cv) < band(oc)) lower <- c(lower, o)
                    }
                    comparison <- if (isTRUE(private$.ordinal)) {
                        .("Not graded: ordinal or binned values")
                    } else if (compared == 0) {
                        .("No comparison available")
                    } else if (length(higher) + length(lower) == 0) {
                        .("Same CV band as all other compartments with a computable CV")
                    } else {
                        paste(c(
                            if (length(higher)) sprintf(.("Higher CV band than %s"), paste(higher, collapse = ", ")),
                            if (length(lower)) sprintf(.("Lower CV band than %s"), paste(lower, collapse = ", "))),
                            collapse = "; ")
                    }
                    comp_table$setRow(rowKey = paste("cv", region, sep = "|"), values = private$.tableValues(list(
                        metric = metrics$cv, compartment = private$.cellSafe(region),
                        value = st$cv, ci_lower = NA_real_, ci_upper = NA_real_,
                        comparison = private$.cellSafe(comparison))))
                } else {
                    blank_metric("cv", region, .("No case in this compartment has a computable coefficient of variation."))
                }

                # Bias: sign and size relative to the reference mean. The label
                # used to come from the sign of (this bias - mean of the others)
                # with a 0.05 raw-unit window, so a smaller under-read was called
                # "Higher positive bias", and on an H-score scale every difference
                # was labelled.
                if (!is.null(st$bias)) {
                    b <- st$bias
                    other_rel <- unlist(lapply(others, function(x) if (is.null(x$bias)) NA_real_ else x$bias$rel))
                    other_rel <- other_rel[!is.na(other_rel)]
                    comparison <- if (is.na(b$rel)) {
                        .("Not assessable (reference mean near zero)")
                    } else if (length(other_rel) == 0) {
                        sprintf(.("%+.1f%% of the reference mean"), b$rel)
                    } else {
                        sprintf(.("%+.1f%% of the reference mean (other compartments: %+.1f%%)"), b$rel, mean(other_rel))
                    }
                    comp_table$setRow(rowKey = paste("bias", region, sep = "|"), values = private$.tableValues(list(
                        metric = metrics$bias, compartment = private$.cellSafe(region),
                        value = b$mean_diff, ci_lower = b$ci[1], ci_upper = b$ci[2],
                        comparison = comparison)))
                } else if (has_reference) {
                    comp_table$setRow(rowKey = paste("bias", region, sep = "|"), values = private$.tableValues(list(
                        metric = metrics$bias, compartment = private$.cellSafe(region),
                        value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_,
                        comparison = .("Too few cases with every selected region"))))
                }
            }
            if (has_reference)
                comp_table$setNote("bias_complete", sprintf(
                    .("Mean bias uses only cases with a reference and every selected region, with at least %d such cases required per compartment."),
                    min_pairs))
            if (any(vapply(stats_by, function(x) !is.null(x$bias) && isTRUE(x$bias$constant), logical(1))))
                comp_table$setNote("bias_constant", .("A compartment whose cases all differ from the reference by exactly the same amount has no CI for its mean bias: the precision of that difference cannot be estimated."))
            if (!isTRUE(private$.ordinal)) comp_table$setNote("cv_bands", .("CV bands follow your CV threshold (low up to half of it, moderate up to it, high above it). For a test of whether heterogeneity differs between compartments, use the Kruskal-Wallis test on per-case CV (Compartment comparison tests)."))
            comp_table$setNote("cv_level", .("A CV depends on the level, so compartments with different mean levels can differ in CV with the same absolute scatter."))
        },

        .performCompartmentTests = function(whole_section, biopsy_data, spatial_regions) {
            test_table <- self$results$compartmentTests
            labels <- private$.compartmentTestLabels()
            blank_tests <- function(keys, note) for (key in keys)
                .blankRow(test_table, key, list(test_type = labels[[key]]), "test_type", note)

            groups <- private$.compartments(spatial_regions)
            private$.missingCompartmentNote(test_table, groups)
            if (!is.null(groups$skipped)) {
                test_table$setNote("skipped", private$.noteSafe(sprintf(
                    .("Compartments with fewer than %d cases are not tested: %s."), groups$min_n, groups$skipped)))
            }
            if (length(groups$keep) < 2) {
                blank_tests(names(labels), sprintf(
                    .("Tests need at least 2 compartments with %d or more cases each."), groups$min_n))
                return()
            }

            # Neither per-case means nor CVs have a defensible scale for ordinal codes.
            if (isTRUE(private$.ordinal)) {
                blank_tests(names(labels), .("Compartment tests were omitted because the measurements appear ordinal or coarsely binned. Compare category distributions or agreement instead."))
                return()
            }

            has_reference <- !is.null(whole_section)
            cv_values <- numeric(0)
            cv_groups <- character(0)
            mean_values <- numeric(0)
            mean_groups <- character(0)
            n_no_cv <- 0
            n_incomplete_cv <- 0
            # The CV tests use the measurement set of the ICC: a region measured in
            # fewer than MIN_CASES_ANALYSIS cases would otherwise leave almost no case
            # complete. It is left out of the CV tests only, and named.
            n_values <- colSums(!is.na(as.matrix(biopsy_data)))
            cv_sparse <- n_values < private$.CLINICAL_CONSTANTS$MIN_CASES_ANALYSIS
            cv_regions <- biopsy_data[, !cv_sparse, drop = FALSE]
            cv_small <- character(0)
            for (region in groups$keep) {
                mask <- !is.na(groups$labels) & groups$labels == region
                ws <- if (has_reference) whole_section[mask] else NULL
                bd <- biopsy_data[mask, , drop = FALSE]
                m <- if (has_reference) cbind(ws, as.matrix(bd)) else as.matrix(bd)
                # The CV tests use cases with every measurement only. A CV from fewer
                # values is smaller on average, so a compartment with lost cores read
                # as less heterogeneous: 39% (Kruskal-Wallis) and 61% (Brown-Forsythe)
                # false positives at 2 vs 5 values per case, against a nominal 5%.
                cm <- if (has_reference) cbind(ws, as.matrix(cv_regions[mask, , drop = FALSE])) else as.matrix(cv_regions[mask, , drop = FALSE])
                if (ncol(cm) >= 2) {
                    complete_case <- rowSums(!is.na(cm)) == ncol(cm)
                    n_incomplete_cv <- n_incomplete_cv + sum(!complete_case)
                    cvs <- private$.perCaseCV(if (has_reference) ws[complete_case] else NULL,
                                              cv_regions[mask, , drop = FALSE][complete_case, , drop = FALSE], has_reference, private$.cv_floor)
                    n_no_cv <- n_no_cv + sum(is.na(cvs))
                } else {
                    cvs <- numeric(0)
                }
                # The compartment minimum applies to the cases the tests use.
                if (sum(!is.na(cvs)) < groups$min_n) {
                    cv_small <- c(cv_small, sprintf("%s (n = %d)", region, sum(!is.na(cvs))))
                } else {
                    cv_values <- c(cv_values, cvs[!is.na(cvs)])
                    cv_groups <- c(cv_groups, rep(region, sum(!is.na(cvs))))
                }
                # ONE summary value per case for the level test.
                case_means <- rowMeans(m, na.rm = TRUE)
                case_means <- case_means[is.finite(case_means)]
                mean_values <- c(mean_values, case_means)
                mean_groups <- c(mean_groups, rep(region, length(case_means)))
            }

            add_failed <- function(key, e) {
                test_table$setRow(rowKey = key, values = private$.tableValues(list(
                    test_type = labels[[key]], statistic = NA_real_, df1 = NA_integer_, df2 = NA_integer_, p_value = NA_real_,
                    interpretation = sprintf(.("Could not compute: %s"), conditionMessage(e)))))
            }
            add_tied <- function(key, text) {
                test_table$setRow(rowKey = key, values = private$.tableValues(list(
                    test_type = labels[[key]], statistic = NA_real_, df1 = NA_integer_, df2 = NA_integer_, p_value = NA_real_,
                    interpretation = text)))
            }

            # The level test first: a CV depends on the level, so a CV difference
            # between compartments whose levels differ is not read as heterogeneity.
            # Two compartments with the same absolute scatter at Ki67 10 vs 40 were
            # called "more heterogeneous" in 20 of 20 studies (release review IH-5).
            means_res <- if (length(unique(mean_groups)) >= 2)
                tryCatch(stats::kruskal.test(mean_values, factor(mean_groups)), error = function(e) e)
            levels_differ <- !is.null(means_res) && !inherits(means_res, "error") &&
                is.finite(means_res$p.value) && means_res$p.value < 0.05

            # 1. Is one compartment more heterogeneous than another? Kruskal-Wallis
            #    on per-case CV - the primary heterogeneity test. The two tests
            #    shown before compared the SPREAD of CVs and the mean LEVEL of the
            #    biomarker, neither of which answers that question.
            if (length(unique(cv_groups)) >= 2) {
                key <- "cv"
                res <- tryCatch(stats::kruskal.test(cv_values, factor(cv_groups)), error = function(e) e)
                # All values tied (every case agrees exactly, or an all-zero marker):
                # kruskal.test returns NaN without an error, and the NaN used to
                # reach if() below and abort the whole analysis.
                if (inherits(res, "error")) add_failed(key, res) else if (!is.finite(res$p.value))
                    add_tied(key, .("All per-case CVs are identical, so no test is possible.")) else
                    test_table$setRow(rowKey = key, values = private$.tableValues(list(
                        test_type = labels[[key]], statistic = unname(res$statistic),
                        df1 = as.integer(res$parameter), df2 = NA_integer_, p_value = res$p.value,
                        interpretation = if (res$p.value < 0.05 && levels_differ)
                            .("Per-case CV differs between compartments, but so does the mean level (per-case means test); a CV depends on the level, so this can reflect the level difference rather than a difference in heterogeneity")
                        else if (res$p.value < 0.05)
                            .("Per-case CV differs between compartments: at least one compartment is more heterogeneous than another")
                        else
                            .("No difference in per-case CV between compartments was detected; this does not establish that they are equally heterogeneous"))))
            }

            # 2. Brown-Forsythe (median-centred Levene) on per-case CV: whether
            #    the SPREAD of the CVs differs. aov(), not oneway.test(): once
            #    formula.tools is loaded (via logistf) its as.character.formula
            #    method makes oneway.test reject every formula for the session.
            if (length(unique(cv_groups)) >= 2 && length(cv_values) > length(unique(cv_groups))) {
                key <- "cv_spread"
                res <- tryCatch({
                    med <- tapply(cv_values, cv_groups, stats::median)
                    abs_dev <- abs(cv_values - med[cv_groups])
                    # rounding residue (8e-15) is no spread
                    abs_dev[abs_dev <= 1e-8 * max(1, abs(cv_values))] <- 0
                    if (all(abs_dev == 0)) list(kind = "equal_spread") else {
                        frame <- data.frame(abs_dev = abs_dev, grp = factor(cv_groups))
                        tbl <- summary(stats::aov(abs_dev ~ grp, data = frame))[[1]]
                        total_ss <- sum((abs_dev - mean(abs_dev))^2)
                        resid_ss <- tbl[["Sum Sq"]][2]
                        if (!is.finite(resid_ss) || resid_ss <= 1e-12 * max(total_ss, 1e-12)) {
                            list(kind = "zero_within_var")
                        } else {
                            list(kind = "ok", tbl = tbl)
                        }
                    }
                }, error = function(e) e)
                if (inherits(res, "error")) {
                    add_failed(key, res)
                } else if (identical(res$kind, "equal_spread")) {
                    add_tied(key, .("All per-case CVs are equally spread within compartments, so no test is possible."))
                } else if (identical(res$kind, "zero_within_var")) {
                    add_tied(key, .("Within-compartment spread of absolute deviations is zero (distinct constant spreads across compartments), so the F-test is undefined."))
                } else {
                    tbl <- res$tbl
                    p <- tbl[["Pr(>F)"]][1]
                    test_table$setRow(rowKey = key, values = private$.tableValues(list(
                        test_type = labels[[key]], statistic = tbl[["F value"]][1],
                        df1 = as.integer(tbl[["Df"]][1]), df2 = as.integer(tbl[["Df"]][2]), p_value = p,
                        interpretation = if (is.finite(p) && p < 0.05)
                            .("The spread of per-case CVs differs between compartments (unequal variance of heterogeneity); this does not by itself mean one compartment is more heterogeneous on average")
                        else
                            .("No difference in the spread of per-case CVs between compartments was detected; this does not establish that they are the same"))))
                }
            }

            # 3. Biomarker LEVEL by compartment: Kruskal-Wallis on per-case means.
            if (length(unique(mean_groups)) >= 2) {
                key <- "level"
                res <- means_res
                if (inherits(res, "error")) add_failed(key, res) else if (!is.finite(res$p.value))
                    add_tied(key, .("All per-case means are identical, so no test is possible.")) else
                    test_table$setRow(rowKey = key, values = private$.tableValues(list(
                        test_type = labels[[key]], statistic = unname(res$statistic),
                        df1 = as.integer(res$parameter), df2 = NA_integer_, p_value = res$p.value,
                        interpretation = if (res$p.value < 0.05)
                            .("Significant difference in per-case mean biomarker levels across compartments")
                        else
                            .("No significant difference in per-case mean biomarker levels detected across compartments; this does not establish that the distributions are the same"))))
            }

            # Independence is an assumption the data layout cannot show: centre and
            # invasive front of one tumour entered as two rows are two compartments
            # of the same patient.
            test_table$setNote("kw_unit", if (has_reference)
                .("Each row contributes one value per test - its CV, or the mean of its reference and regional measurements. The tests assume that every row is a different patient; compartments measured in the same patients need a paired test, which this analysis does not offer.")
              else
                .("Each row contributes one value per test - its CV, or the mean of its regional measurements. The tests assume that every row is a different patient; compartments measured in the same patients need a paired test, which this analysis does not offer."))
            test_table$setNote("multiplicity", .("These tests are not adjusted for multiplicity and are exploratory."))
            if (n_incomplete_cv > 0)
                test_table$setNote("cv_complete", sprintf(
                    .("The CV tests use only the cases with every measurement, because a CV from fewer values is smaller on average; %d case(s) with an incomplete set were left out of them."),
                    as.integer(n_incomplete_cv)))
            if (any(cv_sparse))
                test_table$setNote("cv_sparse", private$.noteSafe(sprintf(
                    .("Regional measurements with fewer than %d values are left out of the CV tests: %s."),
                    private$.CLINICAL_CONSTANTS$MIN_CASES_ANALYSIS,
                    paste(sprintf("%s (n = %d)", names(n_values)[cv_sparse], n_values[cv_sparse]), collapse = ", "))))
            if (length(cv_small) > 0)
                test_table$setNote("cv_small", private$.noteSafe(sprintf(
                    .("Compartments with fewer than %d cases that have every measurement are not in the CV tests: %s."),
                    groups$min_n, paste(cv_small, collapse = ", "))))
            if (length(unique(cv_groups)) < 2)
                blank_tests(c("cv", "cv_spread"), .("No CV test: fewer than 2 compartments have cases with every measurement and a computable CV."))
            if (n_no_cv > 0) {
                test_table$setNote("no_cv", sprintf(
                    .("%d case(s) with a mean near zero have no CV and are not in the CV tests."), n_no_cv))
            }
        }

    ),
    public = list(
        #' @description Initialize the welcome view when no variables are selected.
        #' @param noThrow Whether to record initialization errors in the results.
        init = function(noThrow = FALSE) {
            # jmvcore selects a zero-row frame and assigns the supplied row names
            # when there are no variables. Leave desktop dataset reads untouched.
            if (is.data.frame(private$.data) && length(self$options$varsRequired) == 0L)
                private$.data <- data.frame()
            super$init(noThrow = noThrow)
        },

        # Syntax mode. jmvcore writes a Variable option as a bare name, so a column
        # called 'Whole section' or 'Core 1 (%)' gave R code that does not parse.
        # Variable options are deparse()d instead, as in waterfall; the others keep
        # jmvcore's own formatting.
        asSource = function() {
            if (!private$.hasRegionalMeasurement()) return("")
            args <- character(0)
            for (option in private$.options$options) {
                if (option$name == "data") next
                if (inherits(option, "OptionVariable") || inherits(option, "OptionVariables")) {
                    val <- option$value
                    if (!is.null(val) && length(val) > 0)
                        args <- c(args, paste0(option$name, " = ", paste0(deparse(val), collapse = "")))
                } else {
                    as <- private$.sourcifyOption(option)
                    if (!identical(as, "")) args <- c(args, as)
                }
            }
            pkg_name <- utils::packageName()
            if (is.null(pkg_name)) pkg_name <- "ClinicoPath"
            paste0(pkg_name, "::ihcheterogeneity(\n    data = data,\n    ", paste(args, collapse = ",\n    "), ")")
        }
    )
)
