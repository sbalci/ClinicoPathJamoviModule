#' @title Benford's Law Analysis
#' @description This function performs a Benford's Law analysis on a numeric variable to detect unusual digit patterns that may indicate data quality issues.
#' It returns the Benford's Law distribution and observations in the two most-deviating digit bins.
#' @details The Benford's Law analysis is a statistical test to determine if the distribution of the first digits of a numeric variable follows Benford's Law.
#' This is used in clinical research as a screen for systematic recording patterns such as rounding, preferred values, or truncation.
#' The analysis returns structured results with clinical interpretation and actionable guidance.
#' @importFrom benford.analysis benford
#' @importFrom glue glue
#' @importFrom jmvcore toNumeric
#' @importFrom graphics par
#' @importFrom stats dbinom pchisq
#' @importFrom utils head
#'
#'
#' @returns A comprehensive Benford's Law analysis with clinical interpretation.
#' @keywords internal
#'

# NOTE on the graphics/stats/utils tags above - keep them INSIDE the roxygen
# block. Bare calls (e.g. head) and namespaced pkg:: calls contribute
# nothing to NAMESPACE, and each submodule's DESCRIPTION Imports are synced FROM
# its own NAMESPACE (ClinicoPathDescriptives / JamoviTest).

benfordClass <- if (requireNamespace("jmvcore")) R6::R6Class(
    "benfordClass",
    inherit = benfordBase,
    public = list(
        #' @description
        #' Create a new \code{benfordClass} analysis instance.
        #' @param options A \code{benfordOptions} object specifying analysis options.
        #' @param data Optional data frame containing the variable to analyze.
        #' @param ... Additional arguments passed to \code{super$initialize()}.
        initialize = function(options, data = NULL, ...) {
            # When var is NULL with any non-empty R data.frame (e.g.,
            # ClinicoPath::benford(data = df)), jmvcore::select(data, character(0))
            # throws "invalid 'row.names' length" before .run() can show the
            # welcome panel. Pass a 0x0 data.frame so init() reaches .run()'s
            # welcome branch cleanly. Also give an explicit error when a named
            # variable is absent from data instead of failing inside select().
            if (!is.null(data) && is.data.frame(data)) {
                if ((nrow(data) > 0L || ncol(data) > 0L) && length(options$var) == 0L) {
                    data <- data.frame()
                } else if (length(options$var) == 1L && is.character(options$var) &&
                           nzchar(options$var) && ncol(data) > 0L &&
                           !(options$var %in% names(data))) {
                    # .() uses self$options. Initialize without selecting the missing column.
                    super$initialize(options = options, data = NULL, ...)
                    jmvcore::reject(.("Variable '{}' not found in data."), code = NULL, options$var)
                }
            }
            super$initialize(options = options, data = data, ...)
        }
    ),
    private = list(

        # Saved options can carry unexpected types or undeclared names. Keep
        # regenerated R syntax literal even before option validation has run.
        .sourcifyOption = function(option) {
            if (!option$name %in% names(formals(benford)))
                return("")
            if (identical(option$name, "data"))
                return(super$.sourcifyOption(option))
            value <- option$value
            if (is.list(value) || !is.atomic(value) || length(value) != 1L || is.na(value))
                return("")
            if (is.character(value)) {
                if (identical(value, option$default))
                    return("")
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            super$.sourcifyOption(option)
        },

        # Publish native notices as they are collected, including early exits.
        .noticeList = list(),
        .checking = FALSE,   # TRUE while .run() validates and computes: a refused run must not show its warnings

        .addNotice = function(type, title, content) {
            duplicate <- vapply(private$.noticeList, function(notice) {
                identical(notice$type, type) &&
                    identical(notice$title, title) &&
                    identical(notice$content, content)
            }, logical(1))
            if (any(duplicate))
                return()

            private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                type = type, title = title, content = content)
            if (!private$.checking) private$.renderNotices()
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        # No p-value is exactly zero, so never print one. "%.4f" renders any p
        # below 5e-5 as the literal "0.0000", which is a misstatement of the
        # result. .fmtPEq() and .fmtPEqHtml() include the comparison operator
        # ("< 0.0001" vs "= 0.1234") so templates never produce "= < 0.0001".
        .fmtPEq = function(p) {
            if (length(p) != 1L || !is.finite(p)) return("= NA")
            if (p < 0.0001) return("< 0.0001")
            sprintf("= %.4f", p)
        },

        .fmtPEqHtml = function(p) {
            if (length(p) != 1L || !is.finite(p)) return("= NA")
            if (p < 0.0001) return("&lt; 0.0001")
            sprintf("= %.4f", p)
        },

        # Compare the endpoints directly at the 100-fold boundary. Subtracting
        # logarithms can turn 6..600 into 1.9999999999999998 decades. Keep the
        # displayed span and both gates on the same side of the threshold, even
        # when a narrower range rounds up to 2 or the endpoint ratio overflows.
        .decades = function(x) {
            ends <- range(x)
            span <- diff(log10(ends))
            # Allow only roundoff from the two recorded endpoints and division.
            # For example, 100 * 0.07 rounds above 7. An infinite ratio is
            # safely above the threshold, while the log span remains finite.
            if (ends[2] / ends[1] >= 100 * (1 - 2 * .Machine$double.eps)) max(2, span)
            else min(2 - .Machine$double.eps, span)
        },

        # Span of the data in orders of magnitude, for the two-decade precondition.
        # The raw range let one stray value open the gate: 399 platelet-like values
        # plus a single 2 read "Departure detected" in 60 of 60 simulated samples.
        # The span is taken over the values within 3 interquartile ranges of the
        # quartiles on the log10 scale. On data with no isolated values that IS the
        # raw range (measured at n = 400: lognormal and log-uniform samples give the
        # same span to two decimals), so the calibration quoted in .validate() holds.
        # When more than 5% of the values fall outside the fences they are a second
        # population, not strays (heaping at one value collapses the quartiles), and
        # the raw range stands. Nothing is set aside either when the raw range is
        # already below two decades: the verdict is the same and the text then
        # reports the range as it is, without calling an ordinary tail value isolated.
        .bulkSpan = function(x) {
            x <- x[!is.na(x) & is.finite(x) & x > 0]
            if (length(x) == 0L)
                return(list(span = NA_real_, min = NA_real_, max = NA_real_, strays = numeric(0)))
            lg <- log10(x)
            q <- stats::quantile(lg, c(0.25, 0.75), names = FALSE)
            reach <- 3 * (q[2] - q[1])
            keep <- lg >= q[1] - reach & lg <= q[2] + reach
            if (private$.decades(x) < 2 || mean(!keep) > 0.05) keep <- rep(TRUE, length(lg))
            list(span = private$.decades(x[keep]), min = min(x[keep]), max = max(x[keep]),
                 strays = sort(x[!keep]))
        },

        # One sentence naming the values .bulkSpan() set aside; "" when there are none.
        .straySentence = function(strays) {
            if (length(strays) == 0L) return("")
            shown <- paste(vapply(utils::head(strays, 5), private$.fmtVal, character(1)), collapse = ", ")
            if (length(strays) > 5L) shown <- paste0(shown, ", ...")
            if (length(strays) == 1L) {
                .fmt(.("1 isolated value ({values}) lies far outside the rest and is set aside when the range is measured."),
                     values = shown)
            } else {
                .fmt(.("{k} isolated values ({values}) lie far outside the rest and are set aside when the range is measured."),
                     k = length(strays), values = shown)
            }
        },

        # A span below two decades never prints as "2.00" (1 to 99 is 1.9956).
        .fmtDecades = function(x) sprintf("%.2f", if (is.finite(x) && x < 2) min(x, 1.99) else x),

        # Format positive range endpoints without rounding concentrations below
        # 0.005 down to "0" (which previously printed "Values run from 0 to 0").
        .fmtVal = function(x) {
            if (length(x) != 1L || !is.finite(x)) return("NA")
            if (abs(x) >= 1) {
                base::format(round(x, 2), trim = TRUE)
            } else if (abs(x) >= 1e-4) {
                base::format(signif(x, 4), scientific = FALSE, trim = TRUE)
            } else {
                base::format(signif(x, 4), trim = TRUE)
            }
        },

        # A recorded value in full, with a mark between groups of three digits.
        .fmtRecorded = function(x) {
            base::format(x, big.mark = if (identical(getOption("OutDec"), ",")) " " else ",",
                         scientific = FALSE, trim = TRUE)
        },

        # Largest value divided by the smallest; as a power of ten when the division overflows.
        .fmtRatio = function(min, max) {
            if (is.finite(max / min)) private$.fmtRecorded(round(max / min, 2))
            else sprintf("10^%.1f", log10(max) - log10(min))
        },

        .fmtArc = function(x) base::format(signif(unname(x), 4), scientific = FALSE, trim = TRUE),

        # Extract the exact first `digits` base-10 significant digits of finite
        # positive numbers via 15-significant-digit scientific formatting.
        # Avoids IEEE 754 binary-float scaling truncation in
        # benford.analysis:::extract.digits(), which misclassifies ordinary
        # decimals (0.29 -> 28, 0.57 -> 56, 4.1 -> 409) and emits out-of-bin
        # digits (0, 9, 99) on powers of 10 (1e-11, 1e11) and back-transformed
        # values such as exp(log(1000)), triggering silent vector recycling.
        .extractLeadingDigits = function(x, digits) {
            s <- sprintf("%.14e", x)
            if (digits == 1L) {
                as.integer(substr(s, 1L, 1L))
            } else {
                as.integer(paste0(substr(s, 1L, 1L), substr(s, 3L, digits + 1L)))
            }
        },

        # Values recorded with fewer significant digits than the analysis reads.
        # .extractLeadingDigits() fills the digits a value does not have with
        # zeros (5 -> "50", 0.3 -> "30"), so data recorded to a fixed precision
        # pile up in the bins ending in zero and depart from Benford's Law for
        # that reason alone (PSA recorded to one decimal, n = 799: 2-digit
        # chi-square 346.9 on 89 df against 62.7 for the unrounded values).
        # A short value always shows a zero in the last requested position, so
        # under Benford's Law the share of short values cannot exceed the share
        # of zeros in that position (0.1197 at 2 digits, 0.1018 at 3). The gate
        # trips when the count exceeds the 99.9th percentile of that binomial
        # bound. Unrounded measurements have no short values and never trip it.
        .shortPrecision = function(x, digits) {
            x <- x[!is.na(x) & is.finite(x) & x > 0]
            n <- length(x)
            if (digits < 2L || n == 0L)
                return(list(n_short = 0L, share = 0, allowed = NA_real_, trips = FALSE))
            later <- substr(sprintf("%.14e", x), digits + 1L, 16L)
            n_short <- sum(!grepl("[1-9]", later))
            prefixes <- seq.int(10^(digits - 2L), 10^(digits - 1L) - 1L)
            allowed <- sum(log10(1 + 1 / (10 * prefixes)))
            list(n_short = n_short, share = n_short / n, allowed = allowed,
                 trips = n_short > stats::qbinom(0.999, n, allowed))
        },

        # Nigrini (2012), Table 7.1, p. 160: closed upper bounds on the three
        # lower bands and strict > on the nonconformity cut-off.
        .classifyMadConformity = function(mad, digits) {
            if (length(mad) != 1L || !is.finite(mad)) return(NA_character_)
            cuts <- switch(as.character(digits),
                "1" = c(0.006, 0.012, 0.015),
                "2" = c(0.0012, 0.0018, 0.0022),
                "3" = c(0.00036, 0.00044, 0.00050),
                NULL)
            if (is.null(cuts)) return(NA_character_)
            if (mad <= cuts[1]) "Close conformity"
            else if (mad <= cuts[2]) "Acceptable conformity"
            else if (mad <= cuts[3]) "Marginally acceptable conformity"
            else "Nonconformity"
        },

        # Internal classification keys remain stable across interface languages.
        .madLabel = function(key) {
            if (is.na(key)) return(NA_character_)
            switch(key,
                "Close conformity" = .("Close conformity"),
                "Acceptable conformity" = .("Acceptable conformity"),
                "Marginally acceptable conformity" = .("Marginally acceptable conformity"),
                "Nonconformity" = .("Nonconformity"),
                key)
        },

        # Exact Benford calculation returning a trimmed "Benford" S3 object
        # compatible with benford.analysis:::plot.Benford plus exact top-2 bin
        # membership rows. Never stores per-observation tables in plot state.
        .computeBenford = function(var, digits, var_name) {
            digits <- as.integer(digits)
            lines_used <- which(!is.na(var) & is.finite(var) & var > 0)
            pos <- var[lines_used]
            n <- length(pos)

            lo <- as.integer(10^(digits - 1L))
            hi <- as.integer(10^digits - 1L)
            benford_digits <- seq.int(lo, hi)
            K <- length(benford_digits)
            benford_dist <- log10(1 + 1 / benford_digits)

            data_digits <- private$.extractLeadingDigits(pos, digits)
            obs_freq <- as.numeric(tabulate(data_digits - lo + 1L, nbins = K))
            obs_dist <- obs_freq / n
            exp_freq <- benford_dist * n

            difference <- obs_freq - exp_freq
            squared_diff <- (difference^2) / exp_freq
            absolute_diff <- abs(difference)

            chisq_stat <- sum(squared_diff)
            names(chisq_stat) <- "X-squared"
            chisq_df <- K - 1L
            names(chisq_df) <- "df"
            chisq_p <- stats::pchisq(chisq_stat, df = chisq_df, lower.tail = FALSE)
            chisq_htest <- structure(
                list(statistic = chisq_stat,
                     parameter = chisq_df,
                     p.value = chisq_p,
                     method = "Pearson's Chi-squared test",
                     data.name = var_name),
                class = "htest"
            )

            mad_val <- mean(abs(obs_dist - benford_dist))
            mad_conf <- private$.classifyMadConformity(mad_val, digits)

            # Exact mantissa in [0, 1) and Mantissa Arc Test (Alexander 2009)
            lg <- log10(pos)
            mantissa <- lg - floor(lg)
            L2 <- mean(cos(2 * pi * mantissa))^2 + mean(sin(2 * pi * mantissa))^2
            names(L2) <- "L2"
            mat_df <- 2
            names(mat_df) <- "df"
            mat_p <- exp(-n * L2)
            mat_htest <- structure(
                list(statistic = L2,
                     parameter = mat_df,
                     p.value = mat_p,
                     method = "Mantissa Arc Test",
                     data.name = var_name),
                class = "htest"
            )

            # Summation by leading-digit bin (for plot.Benford panels)
            summation <- as.numeric(tapply(
                pos, factor(data_digits, levels = benford_digits), sum))
            summation[is.na(summation)] <- 0
            abs_excess_summation <- abs(summation - mean(summation))

            # Scale-invariant second-order differences so small-scale continuous
            # measurements (e.g. 1e-12..1e-8) do not collapse to zero as
            # benford.analysis's fixed-decimal rounding does.
            sorted_pos <- sort(pos)
            so_diffs <- if (n >= 2L) diff(sorted_pos) else numeric(0)
            if (length(so_diffs) > 0L) {
                so_diffs <- so_diffs[so_diffs > sorted_pos[-length(sorted_pos)] * 1e-12]
                so_diffs <- signif(so_diffs, 10)
                so_diffs <- so_diffs[is.finite(so_diffs) & so_diffs > 0]
            }
            n_so <- length(so_diffs)
            if (n_so > 0L) {
                so_digits <- private$.extractLeadingDigits(so_diffs, digits)
                so_freq <- as.numeric(tabulate(so_digits - lo + 1L, nbins = K))
                so_dist <- so_freq / n_so
            } else {
                so_freq <- rep(0, K)
                so_dist <- rep(NA_real_, K)
            }

            bfd_table <- data.frame(
                digits = benford_digits,
                data.dist = obs_dist,
                data.second.order.dist = so_dist,
                benford.dist = benford_dist,
                data.second.order.dist.freq = so_freq,
                data.dist.freq = obs_freq,
                benford.dist.freq = exp_freq,
                benford.so.dist.freq = benford_dist * n_so,
                data.summation = summation,
                abs.excess.summation = abs_excess_summation,
                difference = difference,
                squared.diff = squared_diff,
                absolute.diff = absolute_diff,
                stringsAsFactors = FALSE
            )

            bfd_obj <- structure(
                list(
                    info = list(
                        data.name = var_name,
                        n = n,
                        n.second.order = n_so,
                        number.of.digits = digits
                    ),
                    data = NULL,
                    s.o.data = NULL,
                    bfd = bfd_table,
                    MAD = mad_val,
                    MAD.conformity = mad_conf,
                    stats = list(
                        chisq = chisq_htest,
                        mantissa.arc.test = mat_htest
                    )
                ),
                class = "Benford"
            )

            # Top-2 most-deviating bins by |O_i - E_i| (exact row positions)
            top2_idx <- utils::head(order(absolute_diff, decreasing = TRUE), 2L)
            top2_digits <- benford_digits[top2_idx]
            suspect_mask <- data_digits %in% top2_digits

            list(
                bfd = bfd_obj,
                suspect_rows = as.integer(lines_used[suspect_mask]),
                suspect_vals = as.numeric(pos[suspect_mask])
            )
        },

        .validate = function() {
            if (nrow(self$data) == 0) {
                private$.rejectAnalysis(.("Analysis stopped: no rows to analyze"),
                    .("The dataset passed to this analysis contains zero rows, so no leading digits could be extracted and nothing below was computed. Check whether a row filter is excluding every case."))
            }

            # Enhanced validation with clinical guidance
            var_data <- jmvcore::toNumeric(self$data[[self$options$var]])

            # Non-finite values (Inf, -Inf, NaN) must be removed BEFORE any of
            # the screens below. Inf passes `any(non_na_data <= 0)`, and it makes
            # log10(max/min) infinite so the order-of-magnitude gate passes too.
            # It then reached benford.analysis::benford() (no longer called), which gave it its own
            # digit bin: the distribution vector becomes length 91 instead of 90
            # and every observed-minus-expected difference is silently recycled,
            # corrupting the MAD, the chi-square statistic and the whole digit
            # distribution (verified: one Inf among 200 values -> nrow(bfd) = 91,
            # five recycling warnings). R warnings never reach the jamovi results
            # pane, so nothing would tell the user.
            # is.na(NaN) is TRUE, so `!is.na & !is.finite` counted only +/-Inf
            # and the notice under-reported by every NaN it names.
            n_nonfinite <- sum(is.nan(var_data) | is.infinite(var_data))
            var_data[!is.finite(var_data)] <- NA
            if (n_nonfinite > 0)
                private$.addNotice("WARNING", .("Non-finite values excluded"),
                    .fmt(if (n_nonfinite == 1L) .("{n} value in the selected variable is infinite or not a number (Inf, -Inf or NaN). A leading digit is undefined for it, so it was excluded from the analysis and from every count reported below. A value like this arises routinely from computed variables, for example a ratio with a zero denominator; check how the variable was derived.") else .("{n} values in the selected variable are infinite or not a number (Inf, -Inf or NaN). A leading digit is undefined for these, so they were excluded from the analysis and from every count reported below. Values like these arise routinely from computed variables, for example a ratio with a zero denominator; check how the variable was derived."),
                            n = n_nonfinite))

            non_na_data <- var_data[!is.na(var_data)]
            valid_count <- length(non_na_data)

            # Check minimum sample size
            if (valid_count < 30) {
                pos_count <- sum(non_na_data > 0)
                nonpos_count <- valid_count - pos_count
                nonpos_notice <- if (nonpos_count > 0) {
                    paste0(" ", .fmt(
                        .("{nonpos} of these are zero or negative (only {pos} are strictly positive)."),
                        nonpos = nonpos_count, pos = pos_count))
                } else {
                    ""
                }
                private$.rejectAnalysis(.("Analysis stopped: too few valid observations"),
                    paste0(.fmt(.("Only {n} valid observations are available; a leading-digit distribution needs at least 30 (and 100 or more before the tests carry useful power), so nothing below was computed. Select a variable with more recorded values, or pool comparable measurements before running this analysis."),
                                n = valid_count), nonpos_notice))
            }

            # Check for positive values only (Benford's Law requirement)
            if (any(non_na_data <= 0)) {
                zero_count <- sum(non_na_data == 0)
                negative_count <- sum(non_na_data < 0)

                private$.rejectAnalysis(.("Analysis stopped: non-positive values present"),
                    .fmt(.("The selected variable contains {zeros} zero and {negatives} negative values. A leading digit is undefined for these, so nothing below was computed. Filter them out, analyze increases and decreases separately if the variable is a change score, or choose a naturally positive measurement."),
                            zeros = zero_count, negatives = negative_count))
            }

            # Check for multiple orders of magnitude (Benford's Law requirement)
            #
            # The gate used to be `< 1`, which tests the wrong boundary. Data
            # drawn as 10^U over an INTEGER number of decades is exactly Benford
            # by construction; the regime that manufactures false alarms is a
            # NON-INTEGER span between 1 and 2 decades, which the old gate let
            # through in silence. Measured on exactly-Benford 10^U data, n = 250,
            # 2 digits, 250 reps, chi-square rejection rate at a nominal 0.05:
            # span 0.8 -> 0.87, 1.0 -> 0.05, 1.3 -> 0.38, 1.5 -> 0.17, 1.7 ->
            # 0.08, 2.0 -> 0.06, 2.5 -> 0.05, 3.5 -> 0.02. The inflation is
            # confined to spans below about 2 decades, so that is the threshold.
            # Nigrini (2012) and Durtschi et al. (2004) likewise require several
            # orders of magnitude.
            bulk <- private$.bulkSpan(non_na_data)
            magnitude_range <- bulk$span

            if (magnitude_range < 2) {
                private$.addNotice("WARNING", .("Data span less than two orders of magnitude"),
                    trimws(paste(private$.straySentence(bulk$strays),
                    .fmt(.("Values run from {min} to {max}, a range of {decades} orders of magnitude. Benford's Law describes data spanning several orders of magnitude; between one and two decades the leading-digit frequencies are dominated by where the range starts and stops rather than by Benford's Law, so the tests below are not calibrated and can report a large departure for data that were recorded perfectly (on simulated conforming data spanning 1.3 decades the chi-square test rejected in 38 percent of runs at a nominal 5 percent). The statistics are shown for completeness, but the leading-digit finding is reported as {finding} for this variable rather than being interpreted."),
                            min = private$.fmtVal(bulk$min),
                            max = private$.fmtVal(bulk$max),
                            decades = private$.fmtDecades(magnitude_range),
                            # Curly quotes are non-ASCII, and a non-ASCII
                            # character inside a .() literal lands in the
                            # catalog as the literal "\u{201C}" escape, so the
                            # msgid never matches at run time. They wrap the
                            # (already translated) Assessment label here instead.
                            finding = paste0("\u{201C}", .("Not assessable"), "\u{201D}")))))
                # Continue with analysis but user is warned
            }

            TRUE
        },

        # Exact expected MAD when the data ARE Benford, i.e. the deviation
        # produced by sampling noise alone. Each digit bin count is
        # Binomial(n, p_i), with exact De Moivre mean absolute deviation
        # E|X/n - p| = (2/n) * nu * (1 - p) * P(X = nu), where
        # nu = floor(n * p) + 1 (Johnson, Kemp & Kotz 2005). Exact at all n,
        # avoiding the +34% to +118% small-n overestimate of the normal
        # approximation at 3 digits (n = 30..100).
        .expectedMadUnderNull = function(n, digits) {
            if (!is.finite(n) || n <= 0) return(NA_real_)
            n_int <- as.integer(round(n))
            lo <- 10^(digits - 1)
            hi <- 10^digits - 1
            p <- log10(1 + 1 / (lo:hi))
            nu <- floor(n_int * p) + 1
            mean((2 / n_int) * nu * (1 - p) * stats::dbinom(nu, size = n_int, prob = p))
        },

        # Nigrini's (2012, Table 7.1) nonconformity MAD cut-offs.
        .madNonconformityCutoff = function(digits) {
            switch(as.character(digits), "1" = 0.015, "2" = 0.0022, "3" = 0.0005,
                   NA_real_)
        },

        # A MAD printed beside cut-offs must resolve them. "%.4f" printed the
        # 3-digit MADs 0.00046 (marginal) and 0.00051 (nonconformity) both as
        # 0.0005; one more decimal per digit keeps two significant figures at
        # every cut-off (0.006, 0.0012, 0.00036).
        .fmtMad = function(x, digits) {
            sprintf("%.*f", as.integer(digits) + 3L, x)
        },

        # Smallest integer n at which the nonconformity cut-off clears twice the
        # exact De Moivre binomial noise floor (981, 5204, 10203). Starts from
        # the asymptotic 1/sqrt(n) closed form and steps up to exact crossing.
        .minNForMadLabel = function(digits) {
            cutoff <- private$.madNonconformityCutoff(digits)
            if (is.na(cutoff)) return(NA_real_)
            lo <- 10^(digits - 1)
            hi <- 10^digits - 1
            p <- log10(1 + 1 / (lo:hi))
            k <- mean(sqrt(2 * p * (1 - p) / pi))
            n_try <- max(1L, as.integer(floor((2 * k / cutoff)^2)) - 2L)
            while (cutoff <= 2 * private$.expectedMadUnderNull(n_try, digits)) {
                n_try <- n_try + 1L
            }
            as.numeric(n_try)
        },

        # Is the MAD conformity LABEL meaningful at this sample size?
        #
        # Nigrini's cut-offs were derived for large accounting populations, and MAD
        # is strongly biased upward at small n: across 90 first-two-digit bins the
        # noise floor alone is 0.0079 at n = 100 and 0.0025 at n = 1000, against a
        # "Nonconformity" cut-off of 0.0022. So with the default 2-digit setting,
        # data that is EXACTLY Benford is labelled "Nonconformity" in 20/20
        # simulated runs at n = 100, 300 and 1000 - and the analysis then told the
        # user their data showed "potential manipulation" and required "IMMEDIATE
        # REVIEW". The label only becomes informative once the cut-off clears the
        # noise floor, and it has to clear it with room to spare: the comparison
        # below is against the MEAN noise MAD, but MAD has spread around that
        # mean, and three lower cut-offs (Close / Acceptable / Marginally
        # acceptable) feed the verdict as well as the top one. A bare
        # `cutoff > floor` let the whole ladder fire on noise just under the
        # boundary. Measured on exactly-Benford 10^U data, share of runs given a
        # verdict above "Low", 200 reps: 1 digit n = 300 -> 64% (30% of them the
        # full "High" / "does NOT conform ... or manipulation" text), n = 500 ->
        # 25%; 2 digits n = 2000 -> 40%. Requiring the cut-off to clear twice the
        # noise floor - the same "twice the noise floor" criterion this file
        # already applies to mad_ratio - puts every one of those cells back on the
        # 2-5% baseline the chi-square branch produces. Exact De Moivre
        # thresholds are n >= 981 (1 digit), n >= 5204 (2 digits), n >= 10203 (3 digits).
        #
        # The chi-square test does not have this problem: it is not compared
        # against fixed cut-offs, so below the MAD threshold the verdict is based
        # on it instead of on the MAD label. It is NOT, however, exact at every n.
        # It relies on a large-sample approximation that needs adequate expected
        # cell counts, and with 90 or 900 digit bins those counts are small.
        # Measured on exactly-Benford 10^U data, rejection rate at a nominal 5%:
        # 2 digits n = 150 -> 7.7%, n = 300 -> 5.5%, n = 1000 -> 4.3%;
        # 3 digits n = 150 -> 13.9%, n = 300 -> 8.4%, n = 1200 -> 6.5%,
        # n = 5000 -> 4.1%. .interpretResults() discloses this whenever the
        # smallest expected cell count falls below 1.
        .madLabelIsReliable = function(n, digits) {
            cutoff <- private$.madNonconformityCutoff(digits)
            floor_mad <- private$.expectedMadUnderNull(n, digits)
            if (is.na(cutoff) || is.na(floor_mad)) return(FALSE)
            cutoff > 2 * floor_mad
        },

        # Everything the assessment rests on, then the assessment itself.
        .interpretResults = function(benford_obj, suspects_obj, var_data) {
            # Count only finite, positive observations so that N matches the analyzed set.
            n_total <- sum(!is.na(var_data) & is.finite(var_data) & var_data > 0)
            n_suspects <- NROW(suspects_obj)
            n_digits <- benford_obj$info$number.of.digits
            n_used <- benford_obj$info$n
            bfd <- benford_obj$bfd
            top <- utils::head(order(bfd$absolute.diff, decreasing = TRUE), 2L)
            chisq <- benford_obj$stats$chisq
            arc <- benford_obj$stats$mantissa.arc.test
            mad_key <- as.character(benford_obj$MAD.conformity)

            # Range is a PRECONDITION of the method, not a caveat on a result.
            # Over less than two decades the leading-digit frequencies are set by
            # where the range starts and stops, so a departure from Benford's Law
            # is expected arithmetically and says nothing about how the values
            # were recorded. Measured on ordinary, correctly-recorded clinical
            # variables at N=400: platelet counts (1.14 decades) and serum
            # creatinine (1.61) both produced the largest departure this analysis
            # can report. .validate() warns as well.
            bulk <- private$.bulkSpan(var_data)
            # Recording precision is a precondition too: see .shortPrecision().
            precision <- private$.shortPrecision(var_data, n_digits)
            # Retain the Pearson statistic, but withhold a verdict when even one
            # expected frequency is below one. The asymptotic tail can be too small.
            expected_counts <- as.numeric(n_used * bfd$benford.dist)
            min_expected <- if (length(expected_counts) > 0) min(expected_counts) else NA_real_

            positive <- var_data[!is.na(var_data) & is.finite(var_data) & var_data > 0]
            ev <- list(
                total_observations = n_total, n_digits = n_digits, n_used = n_used,
                value_min = min(positive), value_max = max(positive),
                n_suspects = n_suspects,
                suspicion_rate = round((n_suspects / n_total) * 100, 1),
                top_bins = paste(bfd$digits[top], collapse = ", "),
                top_expected = 100 * sum(bfd$benford.dist[top]),
                mad_value = benford_obj$MAD, mad_key = mad_key,
                mad_conformity = private$.madLabel(mad_key),
                mad_floor = private$.expectedMadUnderNull(n_total, n_digits),
                mad_label_reliable = private$.madLabelIsReliable(n_total, n_digits),
                chisq_statistic = chisq$statistic, chisq_df = chisq$parameter, chisq_pvalue = chisq$p.value,
                mat_statistic = arc$statistic, mat_df = arc$parameter, mat_pvalue = arc$p.value,
                bulk = bulk, magnitude_range = bulk$span,
                range_ok = is.finite(bulk$span) && bulk$span >= 2,
                precision = precision, precision_ok = !isTRUE(precision$trips),
                two_digits_ok = !isTRUE(private$.shortPrecision(var_data, 2L)$trips),
                expected_counts = expected_counts, min_expected = min_expected,
                sparse = is.finite(min_expected) && min_expected < 1)
            c(ev, private$.assess(ev))
        },

        # The finding, its explanation and what to consider next. A precondition that is not met comes before any
        # test result.
        .assess = function(ev) {
            if (ev$range_ok && ev$sparse)
                private$.addNotice("WARNING", .("Chi-square p-value is approximate at this sample size"),
                    .fmt(.("The {digits}-digit analysis spreads {n} observations over {bins} bins. The smallest expected count is {minexp} and {sparse} percent of bins have expected counts below 5. The chi-square approximation can overstate evidence of a departure. No verdict is given. Use fewer digits or collect more observations."),
                            digits = ev$n_digits, n = ev$n_used,
                            bins = length(ev$expected_counts),
                            minexp = sprintf("%.2f", floor(ev$min_expected * 100) / 100),
                            sparse = sprintf("%.0f", 100 * mean(ev$expected_counts < 5))))
            if (!ev$range_ok) return(private$.assessShortRange(ev))
            if (!ev$precision_ok) return(private$.assessLowPrecision(ev))
            if (ev$total_observations < 100) return(private$.assessSmallSample(ev))
            if (ev$sparse) return(private$.assessSparse(ev))
            if (!is.na(ev$mad_conformity) && !ev$mad_label_reliable) return(private$.assessByChisq(ev))
            private$.assessByMad(ev)
        },

        .assessShortRange = function(ev) {
            finding <- .("Not assessable")
            clinical_interpretation <- .fmt(
                .("The values span {decades} orders of magnitude. Benford's Law describes data spanning several orders of magnitude, so below two decades the leading-digit frequencies are determined by where the range starts and stops rather than by how the values were recorded. The measured MAD of {mad} and chi-square p {p} are reported above, but for this variable they carry no information about recording quality and are not interpreted here."),
                decades = private$.fmtDecades(ev$magnitude_range),
                mad = private$.fmtMad(ev$mad_value, ev$n_digits), p = private$.fmtPEq(ev$chisq_pvalue))
            clinical_interpretation <- trimws(paste(private$.straySentence(ev$bulk$strays), clinical_interpretation))
            considerations <- .("Leading-digit analysis is not informative for a variable with this range. Range, duplicate, precision and missingness checks address recording quality directly and do not depend on the data spanning multiple orders of magnitude.")
            list(finding = finding, clinical_interpretation = clinical_interpretation, considerations = considerations)
        },

        .assessLowPrecision = function(ev) {
            short_pct <- sprintf("%.1f", 100 * ev$precision$share)
            # Advise the largest digit count whose own precision gate passes:
            # values with two significant digits are fine at 2 digits.
            fewer <- if (ev$n_digits == 3L && ev$two_digits_ok) 2L else 1L
            private$.addNotice("STRONG_WARNING", .("Recorded precision too low for this digit count"),
                .fmt(.("{k} of {n} values ({share} percent) are recorded with fewer than {digits} significant digits. Benford's Law allows at most about {allowed} percent of values to show a zero in that position. The {digits}-digit analysis reads each missing digit as a zero, so these values pile up in the digit bins that end in zero and the departure it measures reflects recording precision. No verdict is given at this digit count. Use {fewer}-digit analysis for this variable."),
                     k = ev$precision$n_short, n = ev$total_observations, share = short_pct,
                     digits = ev$n_digits, fewer = fewer,
                     allowed = sprintf("%.1f", 100 * ev$precision$allowed)))
            finding <- .("Not assessable at this digit count")
            clinical_interpretation <- .fmt(
                .("{k} of {n} values ({share} percent) are recorded with fewer than {digits} significant digits, and the analysis reads each missing digit as a zero. The measured MAD of {mad} and chi-square p {p} are reported above, but at this digit count they reflect recording precision and are not interpreted here."),
                k = ev$precision$n_short, n = ev$total_observations, share = short_pct,
                digits = ev$n_digits,
                mad = private$.fmtMad(ev$mad_value, ev$n_digits), p = private$.fmtPEq(ev$chisq_pvalue))
            considerations <- .fmt(.("Use {fewer}-digit analysis for this variable. The tables and the plot are correct for the zero-filled digits and show which bins ending in zero are inflated."),
                                   fewer = fewer)
            list(finding = finding, clinical_interpretation = clinical_interpretation, considerations = considerations)
        },

        .assessSmallSample = function(ev) {
            private$.addNotice("WARNING", .("Sample small: only a very large departure would be detected"),
                .fmt(.("Only {n} observations were analyzed. The digit-frequency tests below are computed, but at this size they resolve only very large departures, and the MAD conformity label is biased upward by sampling noise. Neither a departure nor its absence is established at this sample size."),
                        n = ev$total_observations))
            clinical_interpretation <- .fmt(
                .("Only {n} observations were analyzed. At this size the digit-frequency tests detect only very large departures, so neither a departure nor its absence is established here. The statistics above are reported for completeness."),
                n = ev$total_observations)
            considerations <- .("A larger sample, typically several hundred observations or more, is needed before a leading-digit result carries much weight either way.")
            finding <- .("Limited evidence")
            list(finding = finding, clinical_interpretation = clinical_interpretation, considerations = considerations)
        },

        .assessSparse = function(ev) {
            finding <- .("Limited evidence")
            clinical_interpretation <- .fmt(
                .("The smallest expected count is {minimum} across {bins} digit bins. With expected counts below one, the chi-square approximation is too uncertain to establish a departure or its absence."),
                minimum = sprintf("%.2f", floor(ev$min_expected * 100) / 100), bins = length(ev$expected_counts))
            considerations <- .("Use fewer leading digits or collect more observations before interpreting the test.")
            list(finding = finding, clinical_interpretation = clinical_interpretation, considerations = considerations)
        },

        # The MAD label says nothing at this sample size, so the chi-square test decides.
        .assessByChisq = function(ev) {
            private$.addNotice("INFO", .("MAD conformity label not usable at this sample size"),
                .fmt(.("Nigrini's MAD cut-off for {digits}-digit analysis is {cutoff}, but sampling noise alone produces a MAD of about {floor} at N={n}, so the label '{label}' cannot separate a real departure from noise. It needs at least N = {needed}. The assessment below is taken instead from the chi-square goodness-of-fit test, together with the size of the MAD relative to that noise level."),
                        digits = ev$n_digits,
                        cutoff = base::format(private$.madNonconformityCutoff(ev$n_digits), scientific = FALSE),
                        floor = base::format(signif(ev$mad_floor, 3), scientific = FALSE),
                        n = ev$total_observations, label = ev$mad_conformity,
                        needed = ceiling(private$.minNForMadLabel(ev$n_digits))))
            # The sample clears the range, size and expected-count checks.
            if (!is.na(ev$chisq_pvalue) && ev$chisq_pvalue < 0.05) {
                mad_ratio <- ev$mad_value / ev$mad_floor
                clinical_interpretation <- .fmt(
                    .("Chi-square goodness-of-fit test indicates a departure from Benford's Law (p {p}). MAD = {mad}, which is {ratio} times the deviation expected from sampling noise alone at N={n} with {digits}-digit analysis ({floor}). The '{label}' label is not informative at this sample size, so this conclusion rests on the chi-square test and the size of the deviation relative to that noise level."),
                    p = private$.fmtPEq(ev$chisq_pvalue),
                    mad = private$.fmtMad(ev$mad_value, ev$n_digits),
                    ratio = sprintf("%.1f", mad_ratio),
                    n = ev$total_observations, digits = ev$n_digits,
                    floor = private$.fmtMad(ev$mad_floor, ev$n_digits), label = ev$mad_conformity
                )
                finding <- .("Departure detected")
                if (mad_ratio >= 2) {
                    considerations <- .("The deviation is larger than sampling noise accounts for. Leading-digit departures arise from systematic rounding, preferred or repeated values, a subset of records entered differently, and other recording patterns; this test does not distinguish among them. The digit tables show which digit combinations carry the deviation.")
                } else {
                    considerations <- .fmt(
                        .("The deviation is detectable but modest relative to sampling noise. The digit tables show which digit combinations carry it. Collecting at least {needed} observations would additionally make the MAD conformity classification usable."),
                        needed = ceiling(private$.minNForMadLabel(ev$n_digits)))
                }
            } else {
                mad_ratio <- ev$mad_value / ev$mad_floor
                clinical_interpretation <- if (is.finite(mad_ratio) && mad_ratio <= 1.25) {
                    .fmt(
                        .("No evidence of departure from Benford's Law (chi-square p {p}). MAD = {mad}, which is near the expected mean from sampling noise at N={n} with {digits}-digit analysis (about {floor}), so the '{label}' label is not informative at this sample size."),
                        p = private$.fmtPEq(ev$chisq_pvalue),
                        mad = private$.fmtMad(ev$mad_value, ev$n_digits), n = ev$total_observations,
                        digits = ev$n_digits, floor = private$.fmtMad(ev$mad_floor, ev$n_digits),
                        label = ev$mad_conformity
                    )
                } else {
                    .fmt(
                        .("No evidence of departure from Benford's Law on the chi-square test (p {p}). MAD = {mad} ({ratio} times the expected mean from sampling noise of {floor} at N={n} with {digits}-digit analysis); the '{label}' label is not usable below N = {needed}."),
                        p = private$.fmtPEq(ev$chisq_pvalue),
                        mad = private$.fmtMad(ev$mad_value, ev$n_digits),
                        ratio = sprintf("%.1f", mad_ratio),
                        floor = private$.fmtMad(ev$mad_floor, ev$n_digits),
                        n = ev$total_observations, digits = ev$n_digits,
                        label = ev$mad_conformity,
                        needed = ceiling(private$.minNForMadLabel(ev$n_digits))
                    )
                }
                considerations <- if (ev$n_digits > 1L) {
                    .fmt(
                        .("No departure was detected. That is not evidence the data are free of errors: this test examines only leading-digit frequencies. To additionally use the MAD conformity classification, {needed} observations are needed for {digits}-digit analysis, or switch to 1-digit analysis, which needs far fewer."),
                        needed = ceiling(private$.minNForMadLabel(ev$n_digits)),
                        digits = ev$n_digits)
                } else {
                    .fmt(
                        .("No departure was detected. That is not evidence the data are free of errors: this test examines only leading-digit frequencies. To additionally use the MAD conformity classification, {needed} observations are needed for {digits}-digit analysis."),
                        needed = ceiling(private$.minNForMadLabel(ev$n_digits)),
                        digits = ev$n_digits)
                }
                finding <- .("No departure detected")
            }
            list(finding = finding, clinical_interpretation = clinical_interpretation, considerations = considerations)
        },

        .assessByMad = function(ev) {
            # Nigrini (2012), Table 7.1, p. 160 (closed upper bounds on lower
            # bands, strict > on the nonconformity cut-off).
            if (ev$mad_key == "Close conformity" || ev$mad_key == "Acceptable conformity") {
                if (!is.na(ev$chisq_pvalue) && ev$chisq_pvalue < 0.05) {
                    mad_ratio <- ev$mad_value / ev$mad_floor
                    clinical_interpretation <- .fmt(
                        .("MAD = {mad} falls in the '{label}' band, but the chi-square goodness-of-fit test detects a departure from Benford's Law (p {p}). The MAD is {ratio} times the deviation expected from sampling noise alone at N={n} with {digits}-digit analysis ({floor}), so the departure is statistically detectable but small in magnitude. The two measures disagree because the MAD cut-offs are fixed while the chi-square test gains power as N grows."),
                        mad = private$.fmtMad(ev$mad_value, ev$n_digits), label = ev$mad_conformity,
                        p = private$.fmtPEq(ev$chisq_pvalue),
                        ratio = sprintf("%.1f", mad_ratio), n = ev$total_observations,
                        digits = ev$n_digits, floor = private$.fmtMad(ev$mad_floor, ev$n_digits)
                    )
                    # Reached only at large n (981+ at 1 digit, 5204+ at 2), where the
                    # chi-square test rejects small diffuse deviations too, so no
                    # single cause is implied.
                    considerations <- .("The departure is small relative to the MAD cut-offs. At this sample size the chi-square test also detects small, diffuse deviations, such as those of a variable that only approximately follows Benford's Law. Systematic rounding, preferred values or a subset of records entered differently can produce it as well; this test does not distinguish among them. The digit tables show which digit combinations carry it.")
                    finding <- .("Departure detected")
                } else {
                    clinical_interpretation <- .fmt(
                        .("Leading-digit distribution is consistent with Benford's Law (MAD={mad}, {label}; chi-square p {p}). Neither measure detected a departure. Absence of a detected departure is not evidence that the data contain no errors - this analysis examines only leading-digit frequencies."),
                        mad = private$.fmtMad(ev$mad_value, ev$n_digits), label = ev$mad_conformity,
                        p = private$.fmtPEq(ev$chisq_pvalue)
                    )
                    considerations <- .("Neither measure detected a departure. This test does not assess accuracy, completeness, units, or transcription of individual values, so it does not substitute for the usual range, duplicate, and missingness checks.")
                    finding <- .("No departure detected")
                }

            } else if (ev$mad_key == "Marginally acceptable conformity") {
                # One rule, stated: a MAD in the marginal band is reported as a
                # departure. The sentence used to read "marginally acceptable
                # conformity" beside an Assessment of "Departure detected".
                clinical_interpretation <- if (!is.na(ev$chisq_pvalue) && ev$chisq_pvalue < 0.05) {
                    .fmt(
                        .("MAD = {mad} lies in the '{label}' band, the last band before nonconformity, and the chi-square goodness-of-fit test also detects a departure from Benford's Law (p {p})."),
                        mad = private$.fmtMad(ev$mad_value, ev$n_digits), label = ev$mad_conformity,
                        p = private$.fmtPEq(ev$chisq_pvalue))
                } else {
                    .fmt(
                        .("MAD = {mad} lies in the '{label}' band, the last band before nonconformity, which this analysis reports as a departure from Benford's Law. The chi-square goodness-of-fit test does not detect one (p {p}), so the evidence for this departure is weak."),
                        mad = private$.fmtMad(ev$mad_value, ev$n_digits), label = ev$mad_conformity,
                        p = private$.fmtPEq(ev$chisq_pvalue))
                }
                considerations <- .("The deviation sits in Nigrini's marginal band. Leading-digit departures of this size are produced by systematic rounding and by preferred values, among other recording patterns; this test does not distinguish among them.")
                finding <- .("Departure detected")

            } else {  # "Nonconformity"
                clinical_interpretation <- .fmt(
                    .("The leading-digit distribution departs from Benford's Law (MAD={mad}, {label}; chi-square p {p}). The deviation exceeds Nigrini's nonconformity cut-off for this digit setting. Benford's Law describes how leading digits are distributed in data spanning several orders of magnitude; a departure indicates the values do not follow that pattern and does not by itself identify a cause."),
                    mad = private$.fmtMad(ev$mad_value, ev$n_digits), label = ev$mad_conformity,
                    p = private$.fmtPEq(ev$chisq_pvalue)
                )
                considerations <- .("Recording patterns that produce leading-digit departures include systematic rounding, preferred or repeated values, truncation at a detection limit, and a subset of records entered differently. This test does not distinguish among them, and a departure can also arise where the variable simply does not follow Benford's Law. The digit tables show which digit combinations carry the deviation.")
                finding <- .("Departure detected")
            }
            list(finding = finding, clinical_interpretation = clinical_interpretation, considerations = considerations)
        },

        .generateClinicalExplanation = function() {
            explanation <- glue::glue("
            <div style='padding: 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #007bff; margin-bottom: 20px; color: inherit;'>
                <h4 style='color: #007bff; margin-top: 0;'>{title}</h4>
                <p><strong>{what_title}</strong> {what_text}</p>
                <p><strong>{when_title}</strong> {when_text}</p>
                <p><strong>{tests_title}</strong> {tests_text}</p>
                <p><strong>{interpret_title}</strong> {interpret_text}</p>
                <p><strong>{action_title}</strong> {action_text} {precision_text}</p>
            </div>
            ",
            title = .("Understanding Benford's Law Analysis"),
            what_title = .("What it does:"),
            what_text = .("Compares the distribution of leading digits in your data against Benford's Law, which describes how leading digits are distributed in data spanning several orders of magnitude. A departure indicates the values do not follow that pattern; it does not identify why."),
            when_title = .("When to use:"),
            when_text = .("Use with naturally occurring numerical data (lab values, measurements, counts) that span multiple orders of magnitude. Requires at least 100 independent observations and an expected count of at least one per digit bin (deduplicate or aggregate repeated measurements per patient). Not suitable for artificial ranges, assigned IDs, or categorical data."),
            tests_title = .("Statistical tests performed:"),
            tests_text = .("(1) MAD (Mean Absolute Deviation): classified with the Nigrini (2012) Table 7.1 thresholds, with closed upper bounds on lower bands; the classification enters the Assessment only at the sample sizes given below. (2) Chi-square goodness-of-fit test: Tests overall distribution fit (a sparsity warning fires whenever the smallest expected bin count falls below 1). (3) Mantissa Arc Test (Alexander, 2009): Tests for circular uniformity of log10 mantissas. All tests are from published Benford's Law literature (Nigrini, 2012)."),
            interpret_title = .("How to interpret:"),
            interpret_text = .("An assessment requires at least 100 observations, a span of at least two orders of magnitude and at least one expected observation per digit bin. Otherwise the test statistics are descriptive only. When these conditions hold, the chi-square test assesses departure. The MAD classification also contributes once the cutoffs exceed twice the expected sampling noise (981 observations for one digit, 5204 for two and 10203 for three). A marginal or nonconforming MAD then flags a departure. Counts in the two most-deviating bins describe membership only."),
            action_title = .("Reading the finding:"),
            # The four Assessment labels are passed in as placeholders: they are
            # translated once (the same .() strings .interpretResults() writes
            # into the table), and the curly quotes stay out of the msgid, where
            # they would otherwise be stored as the literal "\u{201C}" escape.
            action_text = .fmt(
                .("The Assessment row reports what the tests found, not how concerned to be - that judgement depends on how the variable was collected and belongs to you. {nodeparture} means the leading-digit frequencies are consistent with Benford's Law; it does not establish that the data are free of errors, because this test looks only at leading digits. {departure} means the frequencies differ from Benford's Law by more than sampling noise explains; systematic rounding, preferred or repeated values, truncation at a detection limit, and a subset of records entered differently all produce this, as does a variable that simply does not follow Benford's Law, and the test does not distinguish among them. {notassessable} means the data span less than two orders of magnitude, where the method does not apply. {limited} means that the sample is below 100 or at least one digit bin has an expected count below one."),
                nodeparture   = paste0("\u{201C}", .("No departure detected"), "\u{201D}"),
                departure     = paste0("\u{201C}", .("Departure detected"), "\u{201D}"),
                notassessable = paste0("\u{201C}", .("Not assessable"), "\u{201D}"),
                limited       = paste0("\u{201C}", .("Limited evidence"), "\u{201D}")),
            precision_text = .fmt(
                .("{precision} means too many values are recorded with fewer significant digits than the analysis reads, so the missing digits would be counted as zeros; 1-digit analysis is not affected."),
                precision = paste0("\u{201C}", .("Not assessable at this digit count"), "\u{201D}"))
            )
            explanation
        },

        .generateReportSentence = function(interpretation_results, digits) {
            # Match .interpretResults() precedence: range_ok FIRST, then n < 100,
            # then assessed runs with qualified MAD conformity label whenever
            # !mad_label_reliable. Always escape "<" via .fmtPEqHtml().
            if (!isTRUE(interpretation_results$range_ok)) {
                summary_text <- .fmt(
                    .("Benford's Law analysis of {n} observations spanning {decades} orders of magnitude (fewer than the two orders of magnitude required for Benford's Law). Finding: {level}."),
                    n = interpretation_results$total_observations,
                    decades = private$.fmtDecades(interpretation_results$magnitude_range),
                    level = interpretation_results$finding
                )
                summary_text <- trimws(paste(summary_text, private$.straySentence(interpretation_results$bulk$strays)))
            } else if (!isTRUE(interpretation_results$precision_ok)) {
                summary_text <- .fmt(
                    .("Benford's Law analysis of {n} observations using {d}-digit analysis: {k} values ({share} percent) are recorded with fewer than {d} significant digits, so the digit frequencies reflect recording precision and are not interpreted. Finding: {level}."),
                    n = interpretation_results$total_observations, d = digits,
                    k = interpretation_results$precision$n_short,
                    share = sprintf("%.1f", 100 * interpretation_results$precision$share),
                    level = interpretation_results$finding)
            } else if (interpretation_results$total_observations < 100) {
                summary_text <- .fmt(
                    .("Benford's Law analysis of {n} observations, fewer than the 100 this analysis treats as a working minimum. At this size the digit-frequency tests detect only very large departures, so this run does not establish either a departure or its absence. Finding: {level}."),
                    n = interpretation_results$total_observations,
                    level = interpretation_results$finding
                )
            } else if (isTRUE(interpretation_results$sparse)) {
                summary_text <- .fmt(
                    .("Benford's Law analysis of {n} observations using {d} leading digits yielded MAD = {mad} and approximate chi-square p {pval}. At least one expected count was below one, so the p-value is descriptive only. Finding: {level}."),
                    n = interpretation_results$total_observations, d = digits,
                    mad = private$.fmtMad(interpretation_results$mad_value, digits),
                    pval = private$.fmtPEqHtml(interpretation_results$chisq_pvalue),
                    level = interpretation_results$finding)
            } else {
                conformity_text <- if (isTRUE(interpretation_results$mad_label_reliable)) {
                    interpretation_results$mad_conformity
                } else {
                    .("MAD conformity label not reliable at this sample size")
                }
                summary_text <- .fmt(
                    .("Benford's Law analysis of {n} observations using {d}-digit analysis: MAD = {mad} ({conformity}), chi-square p {pval}. Finding: {level}."),
                    n = interpretation_results$total_observations,
                    d = digits,
                    mad = private$.fmtMad(interpretation_results$mad_value, digits),
                    conformity = conformity_text,
                    pval = private$.fmtPEqHtml(interpretation_results$chisq_pvalue),
                    level = interpretation_results$finding
                )
            }

            report <- glue::glue("
            <div style='padding: 15px; background-color: rgba(138, 155, 172, 0.06); border: 1px solid rgba(138, 155, 172, 0.25); border-radius: 5px; color: inherit;'>
                <h4 style='margin-top: 0;'>{title}</h4>
                <p style='font-size: 16px; margin-bottom: 10px;'>
                    <strong>{summary}</strong>
                </p>
                <p style='margin-bottom: 0;'>
                    <em>{recommendation}</em>
                </p>
            </div>
            ",
            title = .("Statistical Summary"),
            summary = summary_text,
            recommendation = interpretation_results$considerations
            )
            report
        },

        .init = function() {
            # The summary table always carries the same six statistics, so its
            # row structure is built here rather than in .run(): otherwise the
            # table appears empty and then visibly restructures on every run.
            # .run() fills only the computed cells (setRow).
            statistics <- c(
                .("Sample Size"),
                .("MAD (Mean Absolute Deviation)"),
                .("Chi-square Test"),
                .("Mantissa Arc Test"),
                .("Observations in Most-Deviating Bins"),
                .("Assessment"))

            for (i in seq_along(statistics))
                self$results$summary$addRow(rowKey = i, values = list(
                    statistic = statistics[i]))
            private$.layoutDigits()
        },

        # The nine first digits, or the ten places of the ranking by difference.
        .layoutDigits = function() {
            keys <- if (is.null(self$options$var)) integer() else if (self$options$digits == 1L) 1:9 else 1:10
            .deleteTableRows(self$results$digitDistribution)
            .layoutRows(self$results$digitDistribution, keys,
                        lapply(keys, function(i) if (length(keys) == 9L) list(leadingDigits = i) else list()))
        },

        # Blank the computed cells of every summary row, leaving the labels that
        # .init() wrote. Driven off the table's OWN rowKeys rather than a
        # hardcoded 1:6, which was repeated at two call sites (the pre-validation
        # reset and the error handler) and would silently have skipped a seventh
        # row added to .init(). Reusing the keys also sidesteps the rowKey
        # type-strictness that makes setRow(1) miss a row added as 1L.
        .blankSummaryRows = function() {
            for (key in self$results$summary$rowKeys)
                self$results$summary$setRow(rowKey = key, values = list(
                    value = "", interpretation = ""))
        },

        # Clear all prior data once a run is accepted, and when the variable was removed.
        .clearComputed = function() {
            private$.layoutDigits()
            for (tab in list(self$results$summary, self$results$digitDistribution, self$results$binMembership))
                for (key in names(tab$notes)) tab$setNote(key, NULL, init = FALSE)
            .deleteTableRows(self$results$binMembership)
            self$results$text$setContent("")
            self$results$text2$setContent("")
            self$results$reportSentence$setContent("<div></div>")
            self$results$plot$setState(NULL)
            private$.blankSummaryRows()
        },

        .rejectAnalysis = function(title, content) {
            jmvcore::reject(.noticeText(paste(title, content)))
        },

        .showWelcome = function() {
            private$.checking <- FALSE
            private$.renderNotices()
            private$.clearComputed()
            self$results$welcome$setContent(private$.generateWelcomeHtml())
            private$.fillGuidance()
        },

        .generateWelcomeHtml = function() {
            glue::glue("
            <div style='padding: 20px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #007bff; margin: 20px 0; color: inherit;'>
                <h3 style='color: #007bff; margin-top: 0;'>{heading}</h3>
                <p><strong>{getting_started}</strong></p>
                <ol style='margin: 10px 0;'>
                    <li>{step1}</li>
                    <li>{step2}</li>
                    <li>{step3}</li>
                </ol>
                <p><strong>{best_suited}</strong></p>
                <ul style='margin: 10px 0;'>
                    <li>{use1}</li>
                    <li>{use2}</li>
                    <li>{use3}</li>
                </ul>
                <p style='margin-top: 15px;'><strong>{note_title}</strong> {note_text}</p>
            </div>
            ",
            heading = .("Benford's Law Analysis"),
            getting_started = .("Getting Started:"),
            step1 = .("Select a numeric variable containing naturally occurring numbers"),
            step2 = .("Choose number of digits to analyze (1-3, default: 2)"),
            step3 = .("Review the MAD and chi-square results in the Analysis Summary"),
            best_suited = .("Best suited for:"),
            use1 = .("Laboratory values and counts (tumor markers, viral loads, cell counts)"),
            use2 = .("Scientific measurements spanning orders of magnitude"),
            use3 = .("Screening for systematic recording patterns such as rounding or preferred values"),
            note_title = .("Note:"),
            note_text = .("An assessment requires at least 100 observations, a span of two or more orders of magnitude and an expected count of at least one per digit bin.")
            )
        },

        .generateGuidelinesHtml = function() {
            # Leading-digit statistics are computed directly from base-10
            # decimal representation following Nigrini (2012) and Alexander
            # (2009); benford.analysis is used only to render the multi-panel
            # diagnostic plot.
            doclink <- paste0("<a href='https://doi.org/10.1002/9781119203094' target='_blank'>",
                              .("Nigrini (2012)"), "</a>")
            glue::glue("
                <div style='padding: 10px; background-color: rgba(138, 155, 172, 0.06); border: 1px solid rgba(138, 155, 172, 0.25); border-radius: 3px; color: inherit;'>
                    <p><strong>{guidelines_title}</strong></p>
                    <ul style='margin-bottom: 10px;'>
                        <li>{guideline1}</li>
                        <li>{guideline2}</li>
                        <li>{guideline3}</li>
                    </ul>
                    <p style='margin-bottom: 0; font-size: 14px;'>
                        {more_info}
                    </p>
                </div>
                ",
                guidelines_title = .("Analysis Guidelines"),
                guideline1 = .("Ensure data represents independent, naturally occurring numbers (deduplicate repeated measurements per patient; avoid bounded or artificial ranges)"),
                guideline2 = .("Use at least 100 observations and check the expected counts for your chosen number of digits"),
                guideline3 = .("1-digit analysis has only 9 bins, so its MAD conformity label becomes usable at about 1000 observations against about 5200 for 2 digits; 2-digit analysis is more sensitive but needs the larger sample"),
                more_info = .fmt(.("Leading-digit statistics are computed directly from base-10 decimal digits (diagnostic plots use benford.analysis). For technical details, see {link}."), link = doclink)
            )
        },

        .populateSummaryTable = function(interpretation) {
            # Row 1: Sample size
            size_note <- .fmt(
                .("Number of observations analyzed. The values run from {min} to {max}, a range ratio of {ratio}."),
                min = private$.fmtRecorded(interpretation$value_min),
                max = private$.fmtRecorded(interpretation$value_max),
                ratio = private$.fmtRatio(interpretation$value_min, interpretation$value_max))
            self$results$summary$setRow(rowKey = 1L, values = list(
                value = as.character(interpretation$total_observations),
                interpretation = size_note
            ))

            # Row 2: MAD (Mean Absolute Deviation)
            mad_note <- if (!isTRUE(interpretation$range_ok)) {
                .fmt(.("Conformity: {label} - not applicable because the variable spans less than two orders of magnitude"),
                     label = interpretation$mad_conformity)
            } else if (!isTRUE(interpretation$precision_ok)) {
                .fmt(.("Conformity: {label} - not applicable at this digit count because too many values are recorded with fewer digits"),
                     label = interpretation$mad_conformity)
            } else if (isTRUE(interpretation$mad_label_reliable) ||
                       is.na(interpretation$mad_conformity)) {
                .fmt(.("Conformity: {label}"),
                     label = interpretation$mad_conformity)
            } else {
                .fmt(
                    .("Conformity: {label} - not reliable at N={n} for {digits}-digit analysis (sampling noise alone gives MAD ~ {floor}; needs N >= {needed})"),
                    label = interpretation$mad_conformity,
                    n = interpretation$total_observations,
                    digits = interpretation$n_digits,
                    floor = private$.fmtMad(interpretation$mad_floor, interpretation$n_digits),
                    needed = ceiling(private$.minNForMadLabel(interpretation$n_digits)))
            }
            self$results$summary$setRow(rowKey = 2L, values = list(
                # text column (the rows mix counts and statistics); same decimals as .fmtMad()
                value = sprintf("%.*f", interpretation$n_digits + 3L, interpretation$mad_value),
                interpretation = mad_note
            ))

            # Row 3: Chi-square goodness-of-fit test with regime-accurate attribution
            chisq_p_eq <- private$.fmtPEq(interpretation$chisq_pvalue)
            chisq_interp <- if (!isTRUE(interpretation$range_ok)) {
                .fmt(.("p-value {p}. Not used for Assessment because the variable spans less than two orders of magnitude."),
                     p = chisq_p_eq)
            } else if (!isTRUE(interpretation$precision_ok)) {
                .fmt(.("p-value {p}. Not used for Assessment because too many values are recorded with fewer digits than this analysis reads."),
                     p = chisq_p_eq)
            } else if (isTRUE(interpretation$sparse)) {
                .fmt(.("Approximate p-value {p}. At least one expected count is below one, so this p-value is descriptive only."),
                     p = chisq_p_eq)
            } else if (interpretation$total_observations < 100) {
                .fmt(.("p-value {p}. Reported for completeness; sample size is below 100."),
                     p = chisq_p_eq)
            } else if (!isTRUE(interpretation$mad_label_reliable) ||
                       is.na(interpretation$mad_conformity)) {
                .fmt(.("p-value {p}. This is the test the Assessment row is based on."),
                     p = chisq_p_eq)
            } else {
                .fmt(.("p-value {p}. Used together with the MAD conformity classification for the Assessment row."),
                     p = chisq_p_eq)
            }
            self$results$summary$setRow(rowKey = 3L, values = list(
                value = .fmt(.("{chi} = {stat}, df = {df}"),
                             chi = "X\u{00B2}",
                             stat = sprintf("%.2f", interpretation$chisq_statistic),
                             df = interpretation$chisq_df),
                interpretation = chisq_interp
            ))

            # Row 4: Mantissa Arc Test on the chi-square(2) scale (2nL^2)
            self$results$summary$setRow(rowKey = 4L, values = list(
                value = .fmt(.("{l2} = {length}, {stat2nl} = {stat}, df = {df}"),
                             l2 = "L\u{00B2}",
                             length = private$.fmtArc(interpretation$mat_statistic),
                             stat2nl = "2nL\u{00B2}",
                             stat = sprintf("%.2f", 2 * interpretation$n_used * interpretation$mat_statistic),
                             df = interpretation$mat_df),
                interpretation = .fmt(.("p-value {p}. Supplementary test, excluded from the assessment."),
                                      p = private$.fmtPEq(interpretation$mat_pvalue))
            ))
            self$results$summary$setNote("mantissa",
                .("The Mantissa Arc Test examines the mantissa distribution. Under Benford's Law, its p-value can fall below 0.05 about once in twenty runs. Its result can differ from the leading-digit chi-square test."),
                init = FALSE)

            # Row 5: Flagged observations (top-2 deviating bins; descriptive only)
            self$results$summary$setRow(rowKey = 5L, values = list(
                value = sprintf("%d (%.1f%%)", interpretation$n_suspects, interpretation$suspicion_rate),
                interpretation = .fmt(
                    .("Digits {bins} have the largest deviations. Expected share {pct}. Counts include all values in these bins."),
                    bins = interpretation$top_bins, pct = sprintf("%.1f%%", interpretation$top_expected))
            ))

            # Row 6: Evidence-based clinical assessment
            self$results$summary$setRow(rowKey = 6L, values = list(
                value = interpretation$finding,
                interpretation = .("See the assessment note for how the data limit interpretation of MAD and the chi-square test.")
            ))
            self$results$summary$setNote("assessment",
                .fmt(.("Assessment. {detail}"), detail = interpretation$clinical_interpretation),
                init = FALSE)
        },

        .run = function() {
            # Notices are collected in a private field that survives across runs.
            private$.noticeList <- list()
            if (is.null(self$options$var)) {
                private$.showWelcome()
                return()
            }

            # Every refusal, an error in the computation included, comes before the first write.
            private$.checking <- TRUE
            private$.validate()
            digits <- private$.checkDigits()
            values <- jmvcore::toNumeric(self$data[[self$options$var]])
            values[!is.finite(values)] <- NA
            private$.checkpoint()
            found <- tryCatch(private$.analyze(values, digits), error = function(e) private$.handleRunError(e))

            private$.checking <- FALSE
            private$.renderNotices()
            private$.clearComputed()
            private$.populateSummaryTable(found$interpretation)
            # What the assessment does and does not mean, for readers who show no panel.
            self$results$summary$setNote("reading", found$interpretation$considerations, init = FALSE)
            private$.fillDigits(found$benford, digits, found$interpretation$precision_ok)
            private$.fillMembership(found$suspects, found$interpretation)
            # Already trimmed: no per-observation tables in the state.
            self$results$plot$setState(found$benford)
            private$.fillPanels(found, values[!is.na(values) & values > 0], digits)
        },

        .checkDigits = function() {
            digits <- self$options$digits %||% 2
            if (!is.numeric(digits) || length(digits) != 1L || !is.finite(digits) ||
                digits != floor(digits) || digits < 1 || digits > 3) {
                private$.rejectAnalysis(.("Analysis stopped: invalid number of digits"),
                    .("Number of digits must be a whole number between 1 and 3."))
            }
            as.integer(digits)
        },

        .analyze = function(values, digits) {
            computed <- private$.computeBenford(var = values, digits = digits, var_name = self$options$var)
            # Row positions and the selected variable only, never another column of the data.
            suspects <- if (length(computed$suspect_rows) > 0L)
                stats::setNames(data.frame(computed$suspect_rows, computed$suspect_vals),
                                c(.("Row"), self$options$var))
            list(benford = computed$bfd, suspects = suspects,
                 interpretation = private$.interpretResults(computed$bfd, suspects, values))
        },

        # The optional panels. They explain or repeat the tables.
        .fillPanels = function(found, values, digits) {
            private$.fillGuidance()
            interpretation <- found$interpretation
            if (isTRUE(self$options$showReport))
                self$results$reportSentence$setContent(private$.generateReportSentence(interpretation, digits))
            if (!isTRUE(self$options$showDetails)) return()
            self$results$text$setContent(private$.generateEnhancedTextOutput(
                found$benford, values, digits,
                mad_label_reliable = interpretation$mad_label_reliable,
                range_ok = interpretation$range_ok, sparse = interpretation$sparse,
                precision_ok = interpretation$precision_ok))
            self$results$text2$setContent(if (is.null(found$suspects))
                paste(.fmt(.("No observations fell in the two most-deviating leading-digit bins ({bins}; expected share under Benford's Law: {pct})."),
                           bins = interpretation$top_bins, pct = sprintf("%.1f%%", interpretation$top_expected)),
                      .("This does not by itself establish conformity to Benford's Law; see the MAD and chi-square results in the summary table."))
            else
                private$.generateEnhancedSuspectsOutput(found$suspects, length(values), found$benford))
        },

        .fillGuidance = function() {
            if (isTRUE(self$options$showAbout))
                self$results$explanation$setContent(private$.generateClinicalExplanation())
            if (isTRUE(self$options$showGuidelines))
                self$results$todo$setContent(private$.generateGuidelinesHtml())
        },

        # .validate() has already removed missing, non-numeric and non-positive
        # values, so an error here is unexpected: report R's message as it is
        # rather than guess a cause from English words in it.
        .handleRunError = function(e) {
            private$.rejectAnalysis(.("Benford analysis could not be completed"),
                .fmt(.("No results below were produced for this variable. The error reported was: {msg}"),
                     msg = conditionMessage(e)))
        },

        .digitTableText = function(digits, bins) {
            if (digits == 1L)
                .("The table shows all nine first digits. Difference is the observed share minus the expected share.")
            else
                .fmt(.("Of {bins} digit combinations, the table shows the ten largest absolute differences between observed and expected shares. Difference is the observed share minus the expected share."),
                     bins = bins)
        },

        .fillDigits = function(benford_obj, digits, precision_ok) {
            tab <- self$results$digitDistribution
            bfd <- benford_obj$bfd
            rows <- if (digits == 1L) seq_len(nrow(bfd)) else
                utils::head(order(bfd$absolute.diff, decreasing = TRUE), 10L)
            for (place in seq_along(rows)) {
                i <- rows[place]
                tab$setRow(rowKey = place, values = list(
                    leadingDigits = as.integer(bfd$digits[i]),
                    expected = bfd$benford.dist[i],
                    observed = bfd$data.dist[i],
                    deviation = bfd$data.dist[i] - bfd$benford.dist[i]))
            }
            tab$setNote("content", private$.digitTableText(digits, nrow(bfd)), init = FALSE)
            tab$setNote("precision",
                if (isTRUE(precision_ok)) NULL else
                    .("Digits that a value was not recorded with are counted here as zeros, which inflates the bins ending in zero."),
                init = FALSE)
        },

        # The observations in the two most deviating bins, at most 100 of them.
        .fillMembership = function(suspects, interpretation) {
            tab <- self$results$binMembership
            if (is.null(suspects)) {
                tab$setNote("empty", .fmt(
                    .("No observations fell in the two most-deviating leading-digit bins ({bins}; expected share under Benford's Law: {pct})."),
                    bins = interpretation$top_bins, pct = sprintf("%.1f%%", interpretation$top_expected)), init = FALSE)
                return()
            }
            listing <- utils::head(suspects, 100L)
            digits <- private$.extractLeadingDigits(listing[[2]], interpretation$n_digits)
            # rows-in-run: binMembership which observations fall in the two most deviating bins comes from the data.
            for (i in seq_len(nrow(listing)))
                tab$addRow(rowKey = i, values = list(
                    row = listing[[1]][i], value = listing[[2]][i], leadingDigits = digits[i]))
            if (nrow(suspects) > nrow(listing))
                tab$setNote("shown", .fmt(.("The first {shown} of {total} observations are listed."),
                                          shown = nrow(listing), total = nrow(suspects)), init = FALSE)
            tab$setNote("meaning",
                .("An observation is listed because of its leading digits, not because it is individually unusual. Row numbers refer to the rows included in this analysis. If a row filter is active they will not match the spreadsheet row numbers."),
                init = FALSE)
        },

        .generateEnhancedTextOutput = function(benford_obj, cleaned_data, digits,
                                               mad_label_reliable = TRUE,
                                               range_ok = TRUE, sparse = FALSE,
                                               precision_ok = TRUE) {
            dist_table <- private$.digitTableText(digits, nrow(benford_obj$bfd))

            min_c <- min(cleaned_data)
            max_c <- max(cleaned_data)

            mad_display <- private$.madLabel(benford_obj$MAD.conformity)
            mad_label_txt <- if (!isTRUE(range_ok)) {
                .fmt(.("{label}; not applicable because range spans less than two orders of magnitude"),
                     label = mad_display)
            } else if (!isTRUE(precision_ok)) {
                .fmt(.("{label}; not applicable at this digit count because of recording precision"),
                     label = mad_display)
            } else if (isTRUE(mad_label_reliable) || is.na(benford_obj$MAD.conformity)) {
                mad_display
            } else {
                .fmt(.("{label}; not reliable at N={n}"),
                     label = mad_display,
                     n = length(cleaned_data))
            }

            # Add key statistics (consistent 4-decimal p formatting, no "= <").
            # Every number is formatted here: a bare double handed to .fmt() prints
            # as R deparses it ("L\u00b2 = 3e-04", "MAD: 3e-04" at three digits).
            enhanced_text <- paste0(
                "\n", .("Data summary:"), "\n",
                "  ", .fmt(.("Total observations: {n}"),
                              n = private$.fmtRecorded(length(cleaned_data))), "\n",
                "  ", .fmt(.("Data range: {min} to {max}"),
                              min = private$.fmtRecorded(min_c),
                              max = private$.fmtRecorded(max_c)), "\n",
                "  ", .fmt(.("Range ratio: {ratio}"),
                              ratio = private$.fmtRatio(min_c, max_c)), "\n",
                "\n", dist_table, "\n",
                .("Statistical tests:"), "\n",
                "  ", .fmt(.("Chi-square: {stat} (p {p})"),
                              stat = sprintf("%.4f", benford_obj$stats$chisq$statistic),
                              p = private$.fmtPEq(benford_obj$stats$chisq$p.value)), "\n",
                if (sparse) paste0("  ", .("The approximate chi-square p-value is descriptive only because an expected count is below one."), "\n"),
                "  ", .fmt(.("MAD: {mad} ({label})"),
                              mad = sprintf("%.6f", benford_obj$MAD),
                              label = mad_label_txt), "\n",
                "  ", .fmt(.("Mantissa Arc Test: {l2} = {stat} (p {p})"),
                              l2 = "L\u{00B2}",
                              stat = private$.fmtArc(benford_obj$stats$mantissa.arc.test$statistic),
                              p = private$.fmtPEq(benford_obj$stats$mantissa.arc.test$p.value)), "\n"
            )

            enhanced_text
        },

        # What this panel is NOT: a list of outliers.
        #
        # .computeBenford() takes the 2 digit bins whose observed frequency deviates
        # most from Benford's Law and returns EVERY observation whose leading
        # digits fall in them. The count is therefore bin membership, and it
        # tracks how much of the data those bins hold - roughly 2/9 of anything
        # at 1 digit - not how far the data depart from Benford's Law.
        #
        # This panel used to convert that count into a HIGH / MEDIUM / LOW RISK
        # ladder at 10 / 5 / 2 percent, printed under "SUSPICIOUS DATA POINTS
        # IDENTIFIED" and "FRAUD DETECTION INDICATORS". On data drawn to be
        # exactly Benford, 1-digit analysis gives suspect rates of 14 to 44
        # percent, so the ladder read "HIGH RISK" every time while chi-square
        # p was 0.19 to 0.83. Printing the share those same bins would hold
        # under Benford's Law next to the observed share is what makes the
        # number readable: on conforming data the two agree (verified n=1000,
        # 1 digit: 38.5 percent observed against 39.8 percent expected).
        .generateEnhancedSuspectsOutput = function(suspects_safe, total_count, benford_obj) {

            n_suspects <- nrow(suspects_safe)
            # one decimal, as in the summary row ("64 (13.9%)")
            suspect_rate <- sprintf("%.1f", round((n_suspects / total_count) * 100, 1))

            # Expected share of the data in the same 2 bins under Benford's Law:
            # the two bins .computeBenford() selected by absolute.diff.
            bfd_df <- as.data.frame(benford_obj$bfd)
            top <- utils::head(order(bfd_df$absolute.diff, decreasing = TRUE), 2)
            bins_text <- paste(bfd_df$digits[top], collapse = ", ")
            expected_text <- sprintf("%.1f%%", 100 * sum(bfd_df$benford.dist[top]))

            # Only the selected variable and row position are published. The cap
            # limits workbook size and does not alter any membership counts.
            listing <- utils::head(suspects_safe, 100L)
            listing_text <- if (n_suspects > nrow(listing)) {
                .fmt(.("Showing the first {shown} of {total} observations for {variable}. The remaining {more} are omitted."),
                     shown = nrow(listing), total = n_suspects, variable = names(listing)[2],
                     more = n_suspects - nrow(listing))
            } else {
                .fmt(.("The table lists observations for {variable}."), variable = names(listing)[2])
            }

            # One .() per sentence, wrapped by .wrapText(), so that a translator gets whole sentences.
            suspects_text <- paste0(
                .("Leading-digit bin membership"), "\n",
                paste(rep("=", 50), collapse = ""), "\n\n",
                .("What this list is:"), "\n",
                private$.wrapText(.("The 2 leading-digit bins whose observed frequency deviates most from Benford's Law were selected. An observation appears here because of its leading digits, not because it is individually unusual.")), "\n\n",
                if (nzchar(bins_text)) paste0("  ",
                    .fmt(.("Bins selected: {bins}"), bins = bins_text), "\n") else "",
                "  ", .fmt(.("Observations in those bins: {n} / {total} ({pct}%)"),
                                      n = n_suspects, total = total_count,
                                      pct = suspect_rate), "\n",
                "  ", .fmt(.("Share expected in those same bins under Benford's Law: {pct}"),
                                      pct = expected_text), "\n\n",
                private$.wrapText(.("These counts describe the two selected bins. See the Assessment row for the strength of the evidence.")), "\n\n",
                listing_text, "\n\n",
                # The Row column holds positions in the ANALYSIS dataset, i.e.
                # the rows left after any jamovi row filter, not spreadsheet row
                # numbers. The panel invites the reader to go and look these
                # observations up, so it has to say which numbering it is using.
                # Wording matches the note checkdata.b.R sets on its outlier
                # table for the same reason.
                private$.wrapText(.("Row numbers refer to the rows included in this analysis. If a row filter is active they will not match the spreadsheet row numbers.")), "\n\n",
                .("(Only the selected variable is shown; other columns are never listed.)"), "\n"
            )

            suspects_text
        },

        # Wrap one complete sentence for the Preformatted panels. Keeping the
        # sentence whole in the source is what makes it translatable; the line
        # breaks are cosmetic and belong here rather than in the .() literal.
        .wrapText = function(text, indent = "  ", width = 74) {
            paste(paste0(indent, strwrap(text, width = width)), collapse = "\n")
        },

        .plot = function(image, ggtheme, theme, ...) {

            # Get plot data from state. State is only set when the analysis in
            # .run() succeeded, and clearWith invalidates it when var/digits
            # change, so a non-NULL state is a sufficient guard. We intentionally
            # do NOT re-run .validate() here: it re-reads self$data and raises
            # notices as a side effect, which a render function should not do.
            plotData <- image$state

            # renderFun must return a logical: TRUE if something was drawn.
            if (is.null(plotData))
                return(FALSE)

            tryCatch({
                # benford.analysis:::plot.Benford is BASE graphics, not ggplot2,
                # so the supplied ggtheme cannot be applied and the default black
                # axes, labels and titles are unreadable on jamovi's dark
                # background. Take the foreground colour from the theme jamovi
                # passed in and set the base-graphics equivalents. plot.Benford
                # saves par(no.readonly) on entry and restores it on exit, so it
                # will preserve these while it draws its panels; on.exit puts the
                # session's own settings back afterwards.
                # `graphics` carries an @importFrom tag on this file even though every
                # call here is namespaced. A bare pkg:: call contributes nothing to
                # NAMESPACE, and each submodule's DESCRIPTION Imports are synced FROM
                # its own NAMESPACE. Without the tag, `graphics` reached the umbrella
                # NAMESPACE only via files that do not ship in ClinicoPathDescriptives,
                # so the generated submodule called graphics::par() with no Imports
                # entry -- which jamovi cannot resolve on a user's machine.
                fg <- tryCatch(theme$color[[1]], error = function(e) NULL)
                if (is.null(fg) || is.na(fg) || !nzchar(fg))
                    fg <- graphics::par("fg")
                op <- graphics::par(no.readonly = TRUE)
                on.exit(graphics::par(op), add = TRUE)
                graphics::par(fg = fg, col = fg, col.axis = fg,
                              col.lab = fg, col.main = fg, col.sub = fg)

                # plot.Benford draws as a side effect and returns the saved par
                # list invisibly, so the old `plot <- plot(x); print(plot)` drew
                # the figure once and then printed a par list to stdout.
                # `except` names the two panels NOT drawn. Pinned rather than
                # left to plot.Benford's own default (the same pair today, so this
                # is byte-identical to plot(plotData)) because the excluded
                # mantissa panel is the sole reader of the per-observation $data
                # table that .run() drops from the state. Stating it here keeps the
                # trim and the panel list from drifting apart.
                except_panels <- c("mantissa", "abs diff")
                if (isTRUE(plotData$info$n.second.order == 0L))
                    except_panels <- c(except_panels, "second order")
                if (!all(is.finite(plotData$bfd$data.summation)) ||
                    !all(is.finite(plotData$bfd$abs.excess.summation)))
                    except_panels <- c(except_panels, "summation", "ex summation")
                # The panel grid is laid out here, not by plot.Benford (multiple =
                # FALSE), so that the text size can be set. par(mfrow) with three
                # columns shrinks all text to 0.66 of its size: 7.9 px on a
                # standard-resolution display, where jamovi draws at 72 ppi, and
                # jamovi's image device on macOS does not draw plain text below
                # 8 px at all. Tick labels, axis titles, the legend entries and the
                # "x" marks of two panels were then missing, leaving empty boxes.
                # The grid is the one plot.Benford would choose for itself.
                n_panels <- 8L - length(except_panels)
                graphics::par(mfrow = if (n_panels < 4L) c(1L, n_panels) else c(2L, 3L))
                graphics::par(cex = 0.75)
                # Dispatches to benford.analysis's plot.Benford method, registered
                # when that namespace loads; the header's @importFrom loads it, so
                # keep that tag although the module's own benford() shadows it.
                plot(plotData, except = except_panels, multiple = FALSE)
                TRUE
            }, error = function(e) {
                # A failed optional plot should explain itself on the image device.
                graphics::par(mfrow = c(1L, 1L), mar = rep(1, 4))
                graphics::plot.new()
                msg <- .fmt(.("The digit distribution plot could not be drawn. Reason: {reason}"),
                            reason = conditionMessage(e))
                graphics::text(0.5, 0.5, paste(strwrap(msg, 65L), collapse = "\n"))
                TRUE
            })
        }
    )
)
