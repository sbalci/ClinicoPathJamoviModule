
#' @title Categorize Continuous Variables
#' @return Categorized variable with frequency tables and distribution plots
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom stats quantile sd median
#'
#' @description
#' This tool converts continuous numeric variables into categorical variables
#' using various binning methods. Similar to questionr::icut but with multiple
#' automated binning options suitable for clinical research workflows.
#'
#' Features:
#' - Multiple binning methods (quantile, equal, manual, mean+/-SD, median split, Jenks)
#' - Customizable labels and category names
#' - Distribution visualization with break points
#' - R code generation for reproducibility
#'

categorizeClass <- if (requireNamespace("jmvcore")) R6::R6Class(
    "categorizeClass",
    inherit = categorizeBase,
    public = list(
        #' @description
        #' Create a new \code{categorizeClass} analysis instance.
        #' @param options A \code{categorizeOptions} object specifying analysis options.
        #' @param data Optional data frame containing the variable to categorize.
        #' @param ... Additional arguments passed to \code{super$initialize()}.
        initialize = function(options, data = NULL, ...) {
            data <- .descriptivesInput(data, options)
            super$initialize(options = options, data = data, ...)
        }
    ),
    private = list(

        # Escape all character options and drop undeclared option names / list
        # payloads when building the jamovi syntax-pane snippet, preventing
        # copy-paste argument injection from crafted strings, column names, or
        # .omv files.
        .sourcifyOption = function(option) {
            if (!option$name %in% names(formals(categorize))) return("")
            if (option$name == "data") return("data = data")
            value <- option$value
            if (is.list(value)) return("")
            if (is.character(value)) {
                if (length(value) != 1L || is.na(value) || identical(value, option$default)) {
                    return("")
                }
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            if (!is.null(value) && length(value) != 1L) return("")
            super$.sourcifyOption(option)
        },

        # Above this n, classInt computes Fisher-Jenks breaks on the full data
        # in well under a second; above it the exact algorithm becomes too slow
        # for an interactive pane and a pinned-seed subsample is used instead.
        .jenksExactMaxN = 20000L,

        # Which mean+/-SD band, if any, collapsed against the data range
        # on the last .calculateBreaks() call. Set there, read in .run().
        .meansdDropped = character(),

        # Actual Jenks subsampling and unique-value fallback state from the
        # last .calculateBreaks() call. Set there, read in .run().
        .jenksSubsampled = FALSE,
        .jenksSubsampleN = 0L,
        .jenksUniqueFallback = FALSE,

        # Overflow-safe midpoint between paired doubles (handles e.g. 1e308 and 1.5e308).
        .safeMidpoint = function(a, b) {
            s <- a + b
            ifelse(is.finite(s), s / 2, a / 2 + b / 2)
        },

        # Overflow/underflow-safe arithmetic mean. Plain mean() in R runs a
        # two-pass correction sum(x - m)/n that overflows to +Inf (even with
        # wrong sign) on vectors spanning > DBL_MAX/2.
        .safeMean = function(x) {
            x <- x[is.finite(x)]
            if (length(x) == 0L) return(NA_real_)
            s0 <- max(abs(x))
            if (!is.finite(s0) || s0 == 0) return(0)
            if (s0 > 1e150 || s0 < 1e-150) {
                return(s0 * mean(x / s0))
            }
            m <- mean(x)
            if (!is.finite(m)) s0 * mean(x / s0) else m
        },

        # Overflow/underflow-safe sample standard deviation (n - 1).
        # Plain stats::sd() underflows to 0 at 1e-200 and overflows to Inf at
        # 1e200 when squaring centered deviations.
        .safeSD = function(x) {
            x <- x[is.finite(x)]
            if (length(x) < 2L) return(NA_real_)
            m <- private$.safeMean(x)
            if (!is.finite(m)) {
                s0 <- max(abs(x))
                if (!is.finite(s0) || s0 == 0) return(0)
                return(s0 * stats::sd(x / s0))
            }
            d <- x - m
            s0 <- max(abs(d))
            if (!is.finite(s0)) {
                s1 <- max(abs(x))
                if (!is.finite(s1) || s1 == 0) return(0)
                return(s1 * stats::sd(x / s1))
            }
            if (s0 == 0) return(0)
            s0 * sqrt(sum((d / s0)^2) / (length(x) - 1L))
        },

        # Format Variable Summary values with enough significant digits that
        # distinct min(x) and max(x) on high-offset narrow ranges never collapse
        # to identical strings (e.g. 1000001:1000005 printing "1e+06 - 1e+06").
        .fmtSummaryVal = function(val, x_min, x_max) {
            if (!is.finite(val)) return(as.character(val))
            # Allow two additional significant digits beyond the first
            # differing endpoint digit for the mean and the median. Pass
            # digits to format itself to avoid the default second rounding.
            sig <- 4L
            if (is.finite(x_min) && is.finite(x_max) && x_max > x_min) {
                while (sig < 17L && signif(x_min, sig - 2L) == signif(x_max, sig - 2L))
                    sig <- sig + 1L
            }
            base::format(val, digits = sig, trim = TRUE)
        },

        # Split comma-separated input while preserving a trailing empty token
        # (R's strsplit("a, b,", ",") silently drops trailing empty fields).
        .splitCSV = function(s) {
            if (!is.character(s) || length(s) != 1L || is.na(s)) {
                return(character(0))
            }
            parts <- trimws(strsplit(s, ",", fixed = TRUE)[[1]])
            if (grepl(",[[:space:]]*$", s)) {
                parts <- c(parts, "")
            }
            parts
        },

        # Break "<tag" openings in table cells (jamovi parses table cell text as
        # HTML, while htmlEscape() displays literal entities; mirrors R/utils.R).
        .safeTableCell = function(txt) {
            gsub("<([A-Za-z/!?])", "< \\1", as.character(txt))
        },

        # Display title of a binning method, shared by the welcome text, the
        # completion note, the plot subtitle and the output-column description,
        # so the user never sees the internal option key ("meansd").
        .methodTitle = function(method) {
            switch(method,
                equal    = .("Equal intervals"),
                quantile = .("Quantiles"),
                manual   = .("Manual break points"),
                meansd   = .("Mean +/- SD"),
                median   = .("Median split"),
                jenks    = .("Natural breaks (Jenks)"),
                method)
        },

        # Decimal places needed for every break point to print distinctly.
        #
        # A hard-coded single decimal silently produced DUPLICATE interval
        # labels on sub-unit scales (proportions, Ki-67 fractions, indices,
        # ratios). cut() does not error on duplicate labels - factor() merges
        # them - so two categories became one, the frequency table lost a row,
        # and the Range column then described a different interval from the one
        # the row counted. Every place that prints a break point uses this.
        # Check whether displayed (rounded) break points contradict exact
        # interior classification on any finite observation in x.
        .breaksHaveDisplayContradiction = function(breaks, disp_vals, x, rightclosed = TRUE) {
            if (is.null(x) || length(x) == 0L || length(breaks) < 3L) return(FALSE)
            if (anyNA(disp_vals) || length(disp_vals) != length(breaks)) return(TRUE)
            inner <- seq.int(2L, length(breaks) - 1L)
            for (idx in inner) {
                b_true <- breaks[idx]
                b_disp <- disp_vals[idx]
                if (!is.finite(b_disp)) return(TRUE)
                if (b_true == b_disp) next
                if (isTRUE(rightclosed)) {
                    if (any((x <= b_true) != (x <= b_disp))) return(TRUE)
                } else {
                    if (any((x < b_true) != (x < b_disp))) return(TRUE)
                }
            }
            FALSE
        },

        .autoDigits = function(breaks, x = NULL, rightclosed = TRUE) {
            s0 <- max(abs(breaks[is.finite(breaks)]), 0)
            d <- if (s0 > 1e150) {
                s0 * suppressWarnings(min(diff(breaks / s0)))
            } else {
                suppressWarnings(min(diff(breaks)))
            }
            digits <- if (!is.finite(d) || d <= 0)
                1L
            else
                max(1L, as.integer(ceiling(-log10(d))) + 1L)
            # Preserve exact short-to-medium decimal cut-offs (up to 11 dp, e.g.
            # manual 1.25 or 0.123456789) without tolerating
            # half-unit rounding errors at large offsets.
            # The search stops at 10 significant digits in total. Past that the
            # k-decimal grid is as fine as the spacing of doubles, so every
            # computed break "is" a short decimal: mean +/- SD on platelet counts
            # printed (202735.1760483888, 259225.0000000000].
            exact_dp <- 0L
            for (b in breaks) {
                if (!is.finite(b) || b == 0) next
                ulp_tol <- 1e-14 * max(1, abs(b))
                k_max <- min(11L, 10L - max(0L, as.integer(floor(log10(abs(b)))) + 1L))
                if (k_max < 0L) next
                for (k in 0L:k_max) {
                    tol_b <- min(ulp_tol, 0.05 * 10^(-k))
                    if (abs(b - round(b, k)) <= tol_b) {
                        if (k > exact_dp) exact_dp <- k
                        break
                    }
                }
            }
            digits <- min(max(digits, exact_dp), 12L)
            while (digits < 12L) {
                cand <- sprintf(paste0("%.", digits, "f"), breaks)
                if (anyDuplicated(cand) > 0L) {
                    digits <- digits + 1L
                    next
                }
                if (!is.null(x) &&
                    private$.breaksHaveDisplayContradiction(
                        breaks, suppressWarnings(as.numeric(cand)), x, rightclosed)) {
                    digits <- digits + 1L
                    next
                }
                break
            }
            min(digits, 12L)
        },

        # Keep familiar fixed decimals unless they collapse distinct endpoints,
        # round nonzero small breaks to exact zero, contradict observation
        # membership, or exceed reasonable fixed-point width (>= 1e12).
        .formatBreaks = function(breaks, x = NULL, rightclosed = TRUE) {
            fin <- breaks[is.finite(breaks)]
            max_abs <- if (length(fin) > 0L) max(abs(fin)) else 0
            use_sci <- max_abs >= 1e12
            if (!use_sci) {
                digits <- private$.autoDigits(breaks, x = x, rightclosed = rightclosed)
                labels <- sprintf(paste0("%.", digits, "f"), breaks)
                parsed <- suppressWarnings(as.numeric(labels))
                zero_collapse <- any(is.finite(breaks) & breaks != 0 & !is.na(parsed) & parsed == 0)
                if (anyDuplicated(labels) > 0L || zero_collapse ||
                    private$.breaksHaveDisplayContradiction(breaks, parsed, x, rightclosed)) {
                    use_sci <- TRUE
                }
            }
            if (use_sci) {
                for (sig in c(4L:12L, 15L:17L)) {
                    labels <- trimws(formatC(breaks, format = "g", digits = sig))
                    parsed <- suppressWarnings(as.numeric(labels))
                    zero_collapse <- any(is.finite(breaks) & breaks != 0 & !is.na(parsed) & parsed == 0)
                    if (!anyDuplicated(labels) && !zero_collapse &&
                        !private$.breaksHaveDisplayContradiction(breaks, parsed, x, rightclosed)) {
                        break
                    }
                }
            }
            labels
        },

        # Validate breaks for strict monotonicity and uniqueness
        # Single reading of the manual break-point string, shared by the
        # analysis and the generated R snippet.
        .parseManualBreaks = function(manual_breaks, as_tokens = FALSE) {
            if (!is.character(manual_breaks) || length(manual_breaks) != 1L ||
                is.na(manual_breaks) || !nzchar(trimws(manual_breaks)))
                return(NULL)
            tokens <- private$.splitCSV(trimws(manual_breaks))
            if (length(tokens) == 0L || any(!nzchar(tokens)))
                return(NULL)
            vals <- suppressWarnings(as.numeric(tokens))
            if (anyNA(vals)) return(NULL)
            if (as_tokens) tokens else vals
        },

        .validateBreaks = function(breaks) {
            if (is.null(breaks) || length(breaks) < 2) {
                return(list(valid = FALSE, message = .("Insufficient break points generated.")))
            }

            # Check for NaN or Inf
            if (any(is.na(breaks)) || any(is.infinite(breaks))) {
                return(list(valid = FALSE, message = .("Break points contain invalid values (NA or Inf).")))
            }

            # Normalize by max(|breaks|) before differencing so extreme ranges
            # (e.g. -1.4e308 to 1.4e308) cannot overflow diff()/range() to Inf.
            s0 <- max(abs(breaks))
            b_scaled <- if (is.finite(s0) && s0 > 0) breaks / s0 else breaks

            # Check for strict monotonicity (no duplicates, strictly increasing)
            diffs <- diff(b_scaled)
            if (any(!is.finite(diffs)) || any(diffs <= 0)) {
                return(list(valid = FALSE,
                    message = .("Break points are not strictly increasing. This can occur with tied or constant values in quantile methods, duplicate manual breaks, or zero variance in the mean +/- SD and median methods. Please check your data or adjust the binning method.")))
            }

            # Check minimum separation (relative to range)
            breaks_range <- max(b_scaled) - min(b_scaled)
            min_diff <- min(diffs)
            if (is.finite(breaks_range) && breaks_range > 0 &&
                is.finite(min_diff) && (min_diff / breaks_range < 1e-10)) {
                return(list(valid = FALSE,
                    message = .("Break points are too close together (possible numerical precision issue).")))
            }

            return(list(valid = TRUE, message = NULL))
        },

        # Calculate break points based on method
        .calculateBreaks = function(x, method, nbins, manual_breaks, sdmult,
                                    extend_to_data = TRUE) {
            x <- x[!is.na(x)]
            private$.meansdDropped <- character()
            private$.jenksSubsampled <- FALSE
            private$.jenksSubsampleN <- 0L
            private$.jenksUniqueFallback <- FALSE

            if (length(x) == 0) {
                return(NULL)
            }

            breaks <- switch(method,
                "equal" = {
                    lo <- min(x)
                    hi <- max(x)
                    if (is.finite(hi - lo)) {
                        seq(lo, hi, length.out = nbins + 1)
                    } else {
                        s0 <- max(abs(c(lo, hi)))
                        s0 * seq(lo / s0, hi / s0, length.out = nbins + 1)
                    }
                },
                "quantile" = {
                    probs <- seq(0, 1, length.out = nbins + 1)
                    q <- quantile(x, probs = probs, na.rm = TRUE)
                    if (any(!is.finite(q))) {
                        s0 <- max(abs(x))
                        q <- s0 * quantile(x / s0, probs = probs, na.rm = TRUE)
                    }
                    unique(q)
                },
                "manual" = {
                    vals <- private$.parseManualBreaks(manual_breaks)
                    if (is.null(vals)) {
                        return(NULL)
                    }
                    sort(vals)
                },
                "meansd" = {
                    m <- private$.safeMean(x)
                    s <- private$.safeSD(x)
                    # Guard against zero variance
                    if (s == 0 || is.na(s) || !is.finite(s) || !is.finite(m)) {
                        return(NULL)  # Will trigger validation error
                    }
                    # On skewed or bounded distributions, m - k*s can fall at or
                    # below min(x), and m + k*s at or above max(x). Folding that
                    # boundary against min/max used to leave a degenerate sliver
                    # bin. Drop the unusable boundary instead and report it via
                    # private$.meansdDropped so the user is told which band fell
                    # outside the data.
                    lo <- m - sdmult * s
                    hi <- m + sdmult * s
                    dropped <- character()
                    if (!is.finite(lo) || lo <= min(x)) dropped <- c(dropped, "lower")
                    if (!is.finite(hi) || hi >= max(x)) dropped <- c(dropped, "upper")
                    private$.meansdDropped <- dropped
                    breaks_raw <- c(min(x), m, max(x))
                    if (!("lower" %in% dropped)) breaks_raw <- c(breaks_raw, lo)
                    if (!("upper" %in% dropped)) breaks_raw <- c(breaks_raw, hi)
                    # Remove duplicates and ensure strictly increasing
                    unique(sort(breaks_raw))
                },
                "median" = {
                    med <- median(x, na.rm = TRUE)
                    if (!is.finite(med)) {
                        s0 <- max(abs(x))
                        med <- s0 * median(x / s0, na.rm = TRUE)
                    }
                    # Guard against median equals min or max (constant data)
                    if (!is.finite(med) || med == min(x) || med == max(x)) {
                        return(NULL)  # Will trigger validation error
                    }
                    c(min(x), med, max(x))
                },
                "jenks" = {
                    if (requireNamespace("classInt", quietly = TRUE)) {
                        # style = "jenks" draws a RANDOM 10% subsample once n
                        # exceeds classInt's largeN (3000) and sets no seed, so
                        # the same registry gave different cut-points on every
                        # run. "fisher" is the exact Fisher-Jenks optimum.
                        # Three classInt internals matter for correctness:
                        # (1) When nbins >= length(unique(x)), classInt silently
                        # switches to style = "unique" and pads outer breaks
                        # outside [min(x), max(x)] (e.g. -0.5..4.5 on ECOG 0..4).
                        # Build overflow-safe midpoint breaks anchored at
                        # [min(x), max(x)] directly and flag .jenksUniqueFallback.
                        # (2) classInt decides subsampling using
                        # nobs = length(unique(x)) > largeN (3000L) and draws
                        # min(ceiling(0.1 * nobs), 3000L) values - NOT based on
                        # total length(x). Record the exact condition and count.
                        # (3) classInt:::fish() computes uncentered
                        # sum(x^2) - (sum(x))^2 / w in Fortran double precision,
                        # causing silent catastrophic cancellation at high
                        # offset/spread (>= ~8e6) and overflow/underflow at
                        # |x| > 1e154 or < 1e-154. Since Fisher's SSE objective
                        # is strictly affine-invariant, normalize x to [-1, 1]
                        # before calling classInt and back-transform the breaks.
                        n_x <- length(x)
                        sVar <- sort(unique(x))
                        n_unique <- length(sVar)
                        if (nbins >= n_unique) {
                            private$.jenksUniqueFallback <- TRUE
                            mids <- private$.safeMidpoint(sVar[-n_unique], sVar[-1L])
                            c(sVar[1L], mids, sVar[n_unique])
                        } else {
                            did_subsample <- (n_x > private$.jenksExactMaxN) && (n_unique > 3000L)
                            private$.jenksSubsampled <- did_subsample
                            private$.jenksSubsampleN <- if (did_subsample) {
                                min(as.integer(ceiling(0.1 * n_unique)), 3000L)
                            } else {
                                0L
                            }
                            old_seed <- if (exists(".Random.seed", envir = globalenv()))
                                get(".Random.seed", envir = globalenv()) else NULL
                            on.exit({
                                if (is.null(old_seed))
                                    suppressWarnings(rm(".Random.seed", envir = globalenv()))
                                else
                                    assign(".Random.seed", old_seed, envir = globalenv())
                            }, add = TRUE)
                            set.seed(as.integer(self$options$seed))
                            x_min <- sVar[1L]
                            x_max <- sVar[n_unique]
                            mid <- private$.safeMidpoint(x_min, x_max)
                            span <- x_max - x_min
                            if (is.finite(span) && span > 0) {
                                half_span <- span / 2
                                z <- (x - mid) / half_span
                                ci <- suppressWarnings(classInt::classIntervals(
                                    z,
                                    n = nbins,
                                    style = "fisher",
                                    largeN = if (did_subsample) 3000L else Inf))
                                brks <- mid + half_span * ci$brks
                            } else {
                                half_span <- x_max / 2 - x_min / 2
                                z <- (x / 2 - mid / 2) / (half_span / 2)
                                ci <- suppressWarnings(classInt::classIntervals(
                                    z,
                                    n = nbins,
                                    style = "fisher",
                                    largeN = if (did_subsample) 3000L else Inf))
                                brks <- mid + half_span * ci$brks
                            }
                            brks[1L] <- x_min
                            brks[length(brks)] <- x_max
                            brks
                        }
                    } else {
                        # Fallback to quantiles if classInt not available
                        probs <- seq(0, 1, length.out = nbins + 1)
                        unique(quantile(x, probs = probs, na.rm = TRUE))
                    }
                },
                # Default fallback
                {
                    probs <- seq(0, 1, length.out = nbins + 1)
                    unique(quantile(x, probs = probs, na.rm = TRUE))
                }
            )

            # Ensure breaks span the data range by EXTENDING it, not by moving the
            # outermost cut-points.
            #
            # This used to assign breaks[1] <- min(x) and breaks[length] <- max(x),
            # which overwrote the user's own outer thresholds. For every computed
            # method the endpoints already are min(x)/max(x), so it was a no-op
            # there - it only ever affected MANUAL breaks, and it deleted them.
            #
            # Measured: eGFR data spanning 12.3-109.2 with the standard CKD
            # cut-points "30,60,90" produced breaks 12.26, 60, 109.21. The 30 and
            # 90 thresholds were gone, four CKD stages collapsed into two bins, and
            # the 30 patients below 30 (stage 4/5) were merged with stage 3 -
            # silently. Prepending and appending keeps every threshold the user
            # asked for while still covering the data.
            # extend_to_data = FALSE keeps manual break points exactly as entered,
            # so values outside them fall outside every bin and are excluded. The
            # count is reported to the user in .run(); silently losing cases would
            # be the same class of defect as silently moving the break points.
            # A single manual cut-off (the usual clinical case: one threshold)
            # is a length-1 vector; the old `length(breaks) > 1` guard skipped
            # the extension for it, so validation then failed with
            # "Insufficient break points" while the generated R code, which
            # extends unconditionally, produced two categories.
            if (!is.null(breaks) && length(breaks) >= 1 && isTRUE(extend_to_data)) {
                if (min(breaks) > min(x, na.rm = TRUE))
                    breaks <- c(min(x, na.rm = TRUE), breaks)
                if (max(breaks) < max(x, na.rm = TRUE))
                    breaks <- c(breaks, max(x, na.rm = TRUE))
                breaks <- unique(sort(breaks))
            }

            return(breaks)
        },

        # Generate labels based on method and number of bins
        .generateLabels = function(breaks, label_type, custom_labels, include_lowest,
                                   right_closed, x = NULL) {
            n_categories <- length(breaks) - 1

            if (n_categories <= 0) {
                return(NULL)
            }

            category_tpl <- .("Category {i}")
            generic_labels <- function()
                vapply(seq_len(n_categories), function(i) .fmt(category_tpl, i = i), character(1))

            labels <- switch(label_type,
                "auto" = {
                    # Generate range labels with correct bracket notation
                    # right=TRUE (right_closed=TRUE): (a, b] except first is [a, b] when include_lowest=TRUE
                    # right=FALSE (right_closed=FALSE): [a, b) except last is [a, b] when include_lowest=TRUE
                    # Precision comes from break spacing and observation membership -
                    # see private$.autoDigits() / private$.formatBreaks().
                    break_labels <- private$.formatBreaks(breaks, x = x, rightclosed = right_closed)
                    sapply(1:n_categories, function(i) {
                        if (right_closed) {
                            left_bracket <- "("
                            right_bracket <- "]"
                            if (i == 1 && include_lowest) left_bracket <- "["
                        } else {
                            left_bracket <- "["
                            right_bracket <- ")"
                            if (i == n_categories && include_lowest) right_bracket <- "]"
                        }
                        paste0(left_bracket, break_labels[i], ", ",
                               break_labels[i + 1], right_bracket)
                    })
                },
                "semantic" = {
                    # Translated: the option offers these words in the user's
                    # language, so the table and the saved column use them too.
                    vl <- .("Very Low"); lo <- .("Low"); ml <- .("Medium-Low")
                    md <- .("Medium"); mh <- .("Medium-High"); hi <- .("High")
                    vh <- .("Very High")
                    if (n_categories == 1) {
                        .("All")
                    } else if (n_categories == 2) {
                        c(lo, hi)
                    } else if (n_categories == 3) {
                        c(lo, md, hi)
                    } else if (n_categories == 4) {
                        c(lo, ml, mh, hi)
                    } else if (n_categories == 5) {
                        c(vl, lo, md, hi, vh)
                    } else if (n_categories == 6) {
                        c(vl, lo, ml, mh, hi, vh)
                    } else if (n_categories == 7) {
                        c(vl, lo, ml, md, mh, hi, vh)
                    } else {
                        level_tpl <- .("Level {i}")
                        vapply(seq_len(n_categories), function(i) .fmt(level_tpl, i = i), character(1))
                    }
                },
                "numbered" = {
                    as.character(1:n_categories)
                },
                "lettered" = {
                    # LETTERS runs out at 26; manual break points can ask for
                    # more, and LETTERS[27] is NA, which cut() turns into an
                    # unlabelled (dropped) category.
                    if (n_categories > length(LETTERS))
                        generic_labels()
                    else
                        LETTERS[1:n_categories]
                },
                "custom" = {
                    if (!is.character(custom_labels) || length(custom_labels) != 1L ||
                        is.na(custom_labels) || !nzchar(trimws(custom_labels))) {
                        generic_labels()
                    } else {
                        custom <- private$.splitCSV(custom_labels)
                        if (length(custom) != n_categories ||
                            any(!nzchar(custom)) ||
                            anyDuplicated(custom) > 0) {
                            # Fall back to generic Category 1..k when the count
                            # does not match, an entry is empty, or labels are
                            # not unique (duplicate/blank labels corrupt cut()).
                            generic_labels()
                        } else {
                            custom
                        }
                    }
                },
                # Default
                generic_labels()
            )

            # Backstop: cut() accepts duplicate, blank or NA labels without
            # complaint and factor()/Table then merges or blanks categories.
            # Never let a non-unique or empty label set reach cut().
            if (is.null(labels) || anyNA(labels) ||
                any(!nzchar(labels)) || anyDuplicated(labels) > 0)
                labels <- generic_labels()

            return(labels)
        },

        # Generate R code for reproducibility.
        #
        # The snippet re-derives the break points with the SAME calls the
        # backend makes, rather than printing them as decimal literals. Two
        # reasons. (1) The old snippet used a different derivation: for manual
        # breaks the backend prepends min(x) and appends max(x) unless
        # out-of-range exclusion is on, and the snippet did not, so "30, 60, 90"
        # on eGFR spanning 12.3-109.2 gave 4 categories on screen and 2
        # categories (35% of cases silently dropped to NA) in the copied code;
        # the mean+/-SD and median snippets could also fail outright. (2)
        # Printing the computed break points instead does not fix it: R's
        # sprintf("%.17g") and dput() are not round-trip exact for every double
        # on every platform (measured 1-ULP and 16-ULP errors here), and a
        # break point shifted by one ULP moves any observation lying exactly on
        # it into the neighbouring category - which is common for quantile
        # breaks, since those land on observed values.
        #
        # Variable names are backtick-quoted via jmvcore::composeTerm() and the
        # label and break literals are serialized with dput(), so names or
        # labels containing spaces, quotes or backslashes stay valid R.
        .generateRCode = function(varname, method, nbins, manual_breaks, sdmult,
                                  label_style, labels_used, newvarname,
                                  includelowest, rightclosed, ordered,
                                  exclude_oor, n_obs,
                                  jenks_subsampled = FALSE,
                                  jenks_unique = FALSE) {
            # i18n-exempt: generates reproducible R code and R comments, not UI prose

            if (newvarname == "") {
                newvarname <- paste0(varname, "_cat")
            }

            varname <- jmvcore::composeTerm(varname)
            newvarname <- jmvcore::composeTerm(newvarname)

            lit <- function(v) paste(utils::capture.output(dput(v)), collapse = "\n")

            code <- paste0(
                "# Categorize continuous variable\n",
                "x <- data$", varname, "\n",
                "# Use the recorded numeric values of jamovi-coded factors\n",
                "x <- jmvcore::toNumeric(x)\n",
                "# Match the analysis: infinite observations are treated as missing\n",
                "x[is.infinite(x)] <- NA\n\n")

            has_classInt <- requireNamespace("classInt", quietly = TRUE)

            derivation <- switch(method,
                "equal" = paste0(
                    "# Equal-width intervals over the observed range\n",
                    "breaks <- seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = ",
                    nbins + 1, ")\n"),
                "quantile" = paste0(
                    "# Sample quantiles at ", nbins, " equal probability steps\n",
                    "breaks <- unique(quantile(x, probs = seq(0, 1, length.out = ",
                    nbins + 1, "), na.rm = TRUE))\n"),
                "manual" = paste0(
                    "# Break points entered by hand\n",
                    # Reparse the validated text so a tie cannot move across a rounded cut.
                    "breaks <- sort(as.numeric(",
                    lit(private$.parseManualBreaks(manual_breaks, as_tokens = TRUE)), "))\n",
                    if (exclude_oor)
                        "# Kept exactly as entered: values outside them are not categorized\n"
                    else ""),
                "meansd" = paste0(
                    "# Mean and mean +/- ", sdmult, " SD, bounded by the data range.\n",
                    "# Scaled mean/SD prevent overflow/underflow at extreme scales.\n",
                    "# A boundary falling outside the observed range is dropped rather\n",
                    "# than folded against min/max, which would leave a sliver bin.\n",
                    "xf <- x[!is.na(x)]\n",
                    "s0 <- max(abs(xf))\n",
                    "m <- if (s0 > 1e150 || s0 < 1e-150) s0 * mean(xf / s0) else mean(xf)\n",
                    "if (!is.finite(m)) m <- s0 * mean(xf / s0)\n",
                    "d <- xf - m\n",
                    "sd_scale <- max(abs(d))\n",
                    "s <- if (!is.finite(sd_scale)) s0 * sd(xf / s0) else if (sd_scale == 0) 0 else sd_scale * sqrt(sum((d / sd_scale)^2) / (length(xf) - 1))\n",
                    "lo <- m - ", sdmult, " * s\n",
                    "hi <- m + ", sdmult, " * s\n",
                    "breaks <- c(min(xf), m, max(xf))\n",
                    "if (is.finite(lo) && lo > min(xf)) breaks <- c(breaks, lo)\n",
                    "if (is.finite(hi) && hi < max(xf)) breaks <- c(breaks, hi)\n"),
                "median" = paste0(
                    "# Median split, bounded by the data range\n",
                    "breaks <- c(min(x, na.rm = TRUE), median(x, na.rm = TRUE), max(x, na.rm = TRUE))\n"),
                "jenks" = if (has_classInt) {
                    if (isTRUE(jenks_unique)) {
                        paste0(
                            "# Fewer or equal distinct values than requested bins:\n",
                            "# place each distinct value in its own interval using overflow-safe\n",
                            "# midpoints anchored at the observed minimum and maximum.\n",
                            "s_vals <- sort(unique(x[!is.na(x)]))\n",
                            "n_u <- length(s_vals)\n",
                            "m_sum <- s_vals[-n_u] + s_vals[-1L]\n",
                            "mids <- ifelse(is.finite(m_sum), m_sum / 2, s_vals[-n_u] / 2 + s_vals[-1L] / 2)\n",
                            "breaks <- c(s_vals[1L], mids, s_vals[n_u])\n")
                    } else {
                        paste0(
                            "# Fisher-Jenks natural breaks (affine-normalized to [-1, 1] before\n",
                            "# classInt:::fish() to avoid cancellation at high offsets or extreme\n",
                            "# scales; Fisher's SSE objective is strictly affine-invariant).\n",
                            "# Requires: install.packages('classInt')\n",
                            "xf <- x[!is.na(x)]\n",
                            "x_min <- min(xf); x_max <- max(xf)\n",
                            "mid <- if (is.finite(x_min + x_max)) (x_min + x_max) / 2 else x_min / 2 + x_max / 2\n",
                            "span <- x_max - x_min\n",
                            "half_span <- if (is.finite(span) && span > 0) span / 2 else x_max / 2 - x_min / 2\n",
                            "z <- if (is.finite(span) && span > 0) (xf - mid) / half_span else (xf / 2 - mid / 2) / (half_span / 2)\n",
                            if (isTRUE(jenks_subsampled)) {
                                paste0(
                                    "set.seed(", as.integer(self$options$seed), ")  # ", n_obs,
                                    " observations (>3000 distinct values): classInt subsamples, so pin the seed\n",
                                    "ci <- classInt::classIntervals(z, n = ", nbins,
                                    ", style = 'fisher', largeN = 3000L)\n")
                            } else {
                                paste0(
                                    "ci <- classInt::classIntervals(z, n = ", nbins,
                                    ", style = 'fisher', largeN = Inf)\n")
                            },
                            "breaks <- mid + half_span * ci$brks\n",
                            "breaks[1L] <- x_min; breaks[length(breaks)] <- x_max\n")
                    }
                } else {
                    paste0(
                        "# The 'classInt' package was not available, so the analysis fell\n",
                        "# back to quantile binning. install.packages('classInt') for\n",
                        "# true Fisher-Jenks natural breaks.\n",
                        "breaks <- unique(quantile(x, probs = seq(0, 1, length.out = ",
                        nbins + 1, "), na.rm = TRUE))\n")
                },
                paste0("breaks <- unique(quantile(x, probs = seq(0, 1, length.out = ",
                       nbins + 1, "), na.rm = TRUE))\n"))

            # The backend extends the break points to the data range for every
            # method unless out-of-range exclusion is on. It is a no-op wherever
            # the derivation already starts at min(x) and ends at max(x), but
            # emitting it unconditionally keeps the snippet identical to the
            # analysis instead of relying on that being true.
            extension <- if (exclude_oor) "" else paste0(
                "# Extend to cover the data, so no observation falls outside every bin\n",
                "if (min(breaks) > min(x, na.rm = TRUE)) breaks <- c(min(x, na.rm = TRUE), breaks)\n",
                "if (max(breaks) < max(x, na.rm = TRUE)) breaks <- c(breaks, max(x, na.rm = TRUE))\n")

            code <- paste0(code, derivation, extension, "breaks <- sort(unique(breaks))\n")

            labels_literal <- if (is.null(labels_used)) "NULL" else lit(as.character(labels_used))
            code <- paste0(
                code,
                "\n# Category labels (style: ", label_style, ")\n",
                "labels <- ", labels_literal, "\n")

            # Add cut command
            code <- paste0(code, "\ndata$", newvarname, " <- cut(\n",
                          "  x,\n",
                          "  breaks = breaks,\n",
                          "  labels = labels,\n",
                          "  include.lowest = ", ifelse(includelowest, "TRUE", "FALSE"), ",\n",
                          "  right = ", ifelse(rightclosed, "TRUE", "FALSE"), ",\n",
                          "  ordered_result = ", ifelse(ordered, "TRUE", "FALSE"), "\n",
                          ")\n")

            return(code)
        },

        .init = function() {
            if (length(self$options$var) > 0) private$.layoutBins()
        },

        # The method and its options give the number of categories. Manual break points may gain an
        # outer category at each end of the data, and those rows are added when the values are read.
        .layoutBins = function() {
            method <- self$options$method
            manual <- length(private$.parseManualBreaks(self$options$breaks))
            n_breaks <- switch(method, manual = manual, median = 3L, meansd = 5L, self$options$nbins + 1L)
            if (!isTRUE(n_breaks >= 1 && n_breaks <= 200)) return(invisible(NULL))
            index <- seq_len(n_breaks)
            .layoutRows(self$results$breakpointsTable, index, lapply(index, function(i) list(index = i)))
            labels <- if (!identical(self$options$labels, "auto") &&
                          (method != "manual" || isTRUE(self$options$excludeoutofrange)))
                private$.generateLabels(index, self$options$labels, self$options$customlabels, TRUE, TRUE)
            .layoutRows(self$results$freqTable, index[-1L] - 1L, lapply(index[-1L] - 1L, function(i)
                list(category = if (is.null(labels)) "" else private$.safeTableCell(labels[i]))))
        },

        .fewerBinsNote = function()
            .("Tied values, or a boundary outside the data, left fewer categories than expected."),

        # Reset all result containers, so stale notices, tables or plots never
        # persist into a run that is accepted or ends early.
        .resetResults = function() {
            .renderNativeNotices(self, list())
            .deleteTableRows(self$results$freqTable)
            self$results$freqTable$setNote("denom", NULL)
            .deleteTableRows(self$results$breakpointsTable)
            self$results$breakpointsTable$setNote("seed", NULL)
            self$results$breakpointsTable$setNote("method", NULL)
            self$results$summaryText$setContent("<div></div>")
            self$results$reportSentence$setContent("<div></div>")
            self$results$rcode$setContent("<div></div>")
            self$results$plot$setState(NULL)
        },

        .showWelcome = function() {
            private$.resetResults()
            self$results$todo$setContent(private$.buildWelcomeHtml())
        },

        # Replace the previous results with the variable summary, once a run is accepted.
        .startResults = function(varname, x_clean, n_total, n_valid, n_missing) {
            private$.resetResults()
            private$.layoutBins()
            self$results$todo$setContent("<div></div>")
            self$results$summaryText$setContent(
                private$.buildSummaryHtml(varname, x_clean, n_total, n_valid, n_missing))
        },

        # The added data column is not greyed by jamovi, so it is reset even when a run is refused.
        .resetOutput = function() {
            if (self$results$addtodata$isFilled()) {
                # Same name rule as .run(): a run that stops early must not
                # retitle the user's named column back to <var>_cat.
                raw_new <- self$options$newvarname
                reset_name <- if (is.character(raw_new) && length(raw_new) == 1L &&
                                  !is.na(raw_new) && nzchar(trimws(raw_new))) trimws(raw_new)
                    else if (!is.null(self$options$var) && length(self$options$var) > 0)
                        paste0(self$options$var, "_cat") else "var_cat"
                try(self$results$addtodata$set(
                        keys = 1L,
                        titles = reset_name,
                        descriptions = "",
                        measureTypes = if (isTRUE(self$options$ordered)) "ordinal" else "nominal"),
                    silent = TRUE)
            }
        },

        .buildWelcomeHtml = function() {
            paste0(
                "<div style='font-family: Arial, sans-serif; color: inherit;'>",
                "<h2>", .("Categorize Continuous Variables"), "</h2>",
                "<p>", .("This tool converts continuous numeric variables into categorical variables."), "</p>",
                "<hr>",
                "<h3>", .("Instructions"), "</h3>",
                "<ol>",
                "<li><strong>", .("Select a variable"), "</strong>: ", .("Choose a continuous numeric variable"), "</li>",
                "<li><strong>", .("Choose a binning method"), "</strong>:",
                "<ul>",
                "<li><em>", private$.methodTitle("equal"), "</em>: ", .("Divide range into equal-width bins"), "</li>",
                "<li><em>", private$.methodTitle("quantile"), "</em>: ", .("Create bins with equal number of observations"), "</li>",
                "<li><em>", private$.methodTitle("manual"), "</em>: ", .("Specify your own cut points"), "</li>",
                "<li><em>", private$.methodTitle("meansd"), "</em>: ", .("Use mean and standard deviation"), "</li>",
                "<li><em>", private$.methodTitle("median"), "</em>: ", .("Simple dichotomization at median"), "</li>",
                "<li><em>", private$.methodTitle("jenks"), "</em>: ", .("Minimize within-class variance"), "</li>",
                "</ul>",
                "</li>",
                "<li><strong>", .("Set the number of categories"), "</strong>: ", .("Choose how many categories to create and how to label them"), "</li>",
                "<li><strong>", .("Review the results"), "</strong>: ", .("Check the frequency table and the distribution plot"), "</li>",
                "<li><strong>", .("Add to data"), "</strong>: ", .("Enable the 'Categorized variable' output (below the binning options) to add it directly to your dataset"), "</li>",
                "</ol>",
                "<hr>",
                "<p><strong>", .("Tip"), ":</strong> ", .("The new categorized variable will appear in your data view and can be used in other analyses such as Alluvial Diagrams and Cross Tables. Break points and frequencies treat each row as one observation; aggregate to patient level first when multiple specimens per patient are present."), "</p>",
                "</div>")
        },

        .buildSummaryHtml = function(varname, x_clean, n_total, n_valid, n_missing) {
            x_min_s <- min(x_clean)
            x_max_s <- max(x_clean)
            x_mean_s <- private$.safeMean(x_clean)
            x_med_s <- median(x_clean)
            if (!is.finite(x_med_s)) {
                s0_m <- max(abs(x_clean))
                x_med_s <- s0_m * median(x_clean / s0_m)
            }
            paste0(
                "<div style='padding: 10px;'>",
                "<strong>", .("Variable:"), "</strong> ", htmltools::htmlEscape(varname), "<br>",
                "<strong>", .("N (total):"), "</strong> ", n_total, "<br>",
                "<strong>", .("N (valid):"), "</strong> ", n_valid, "<br>",
                "<strong>", .("N (missing):"), "</strong> ", n_missing, "<br>",
                # Spread-aware precision keeps sub-unit variables readable while
                # preventing high-offset narrow ranges (e.g. 1000001:1000005)
                # from collapsing to "1e+06 - 1e+06".
                "<strong>", .("Range:"), "</strong> ", private$.fmtSummaryVal(x_min_s, x_min_s, x_max_s), " - ",
                private$.fmtSummaryVal(x_max_s, x_min_s, x_max_s), "<br>",
                "<strong>", .("Mean:"), "</strong> ", private$.fmtSummaryVal(x_mean_s, x_min_s, x_max_s), "<br>",
                "<strong>", .("Median:"), "</strong> ", private$.fmtSummaryVal(x_med_s, x_min_s, x_max_s), "<br>",
                "<strong>", .("SD:"), "</strong> ", signif(private$.safeSD(x_clean), 4),
                "</div>"
            )
        },

        .populateBreakpointsTable = function(breaks, method) {
            breakTable <- self$results$breakpointsTable
            # Note the random seed only when classInt actually subsampled, and
            # disclose Hyndman-Fan type 7 explicitly for sample quantiles.
            breakTable$setNote("seed", if (method == "jenks" && isTRUE(private$.jenksSubsampled))
                .fmt(.("Random seed: {seed}"), seed = as.integer(self$options$seed)), init = FALSE)
            breakTable$setNote("method", if (method == "quantile")
                .("Sample quantiles computed using R's default Hyndman-Fan type 7 definition."), init = FALSE)
            for (i in seq_along(breaks)) {
                # rows-in-run: breakpointsTable the outer break points added to manual ones come from the data range
                .fillRow(breakTable, i, list(
                    index = i,
                    # No round() here: rounding to 4 DECIMAL places printed every
                    # break point of a sub-unit variable as 0. The column is
                    # type number, so jamovi formats it to significant digits.
                    value = breaks[i]
                ))
            }
            for (i in seq_len(breakTable$rowCount)[-seq_along(breaks)])
                .blankRow(breakTable, i, list(index = i), "value", private$.fewerBinsNote())
        },

        .populateFreqTable = function(x, x_clean, x_cat, breaks, n_categories) {
            freqTable <- self$results$freqTable

            # Calculate frequencies. Break points come from the non-missing
            # values, but x_cat carries NA wherever x was NA (and wherever a
            # value fell outside the breaks), so those are counted separately.
            freq <- table(x_cat, useNA = "ifany")

            # Separate valid, genuinely missing, and out-of-range counts.
            # sum(is.na(x_cat)) alone cannot tell a true NA in the source
            # variable from a value dropped for falling outside the break
            # points, so excluded cases used to be reported under a row
            # labelled "Missing" while the Variable Summary said N (missing) = 0.
            n_total_obs <- length(x_cat)
            n_valid_obs <- sum(!is.na(x_cat))
            n_missing_obs <- sum(is.na(x))
            n_oor_obs <- sum(!is.na(x) & is.na(x_cat))

            # `excl` (Missing-value exclusion, default TRUE) chooses the
            # denominator: percentages over the categorised cases only, or over
            # every row so that the missing and out-of-range rows carry their
            # own share and the column no longer sums to 100% on its own.
            pct_denom <- if (isTRUE(self$options$excl)) n_valid_obs else n_total_obs

            # Calculate cumulative frequencies (only for valid categories)
            valid_indices <- which(!is.na(names(freq)))
            cumsum_freq <- cumsum(as.numeric(freq[valid_indices]))

            # Same precision as the auto category labels - a fixed 2 decimals
            # contradicted them on both sub-unit and large-magnitude scales.
            # Computed once before the row loop.
            break_labels <- private$.formatBreaks(
                breaks, x = x_clean, rightclosed = isTRUE(self$options$rightclosed))

            # Add valid categories
            row_idx <- 1L
            for (i in valid_indices) {
                cat_name <- names(freq)[i]

                # Get range for this category with correct bracket notation.
                # table() returns levels in break order, so the interval index
                # is the loop's ordinal position (row_idx). Parsing the label
                # (as.integer(cat_name)) only works for the "numbered" label
                # style and returns NA (with a coercion warning) for
                # semantic/lettered/custom/auto labels.
                cat_idx <- row_idx
                if (!is.na(cat_idx) && cat_idx <= n_categories) {
                    if (self$options$rightclosed) {
                        left_bracket <- "("
                        right_bracket <- "]"
                        if (cat_idx == 1 && self$options$includelowest) {
                            left_bracket <- "["
                        }
                    } else {
                        left_bracket <- "["
                        right_bracket <- ")"
                        if (cat_idx == n_categories && self$options$includelowest) {
                            right_bracket <- "]"
                        }
                    }
                    range_str <- paste0(left_bracket, break_labels[cat_idx], ", ",
                                        break_labels[cat_idx + 1], right_bracket)
                } else {
                    range_str <- as.character(cat_name)
                }

                # Pass "" (not NA_real_) for blank numeric cells: jmvcore's
                # Cell$asProtoBuf checks inherits(v, "numeric") before is.na(v),
                # so NA_real_ serializes as double NaN ("NaN" on screen), while
                # "" renders blank and reads back as NA in $asDF (R/utils.R).
                if (pct_denom > 0) {
                    pct_val <- freq[i] / pct_denom
                    cum_pct_val <- cumsum_freq[row_idx] / pct_denom
                } else {
                    pct_val <- ""
                    cum_pct_val <- ""
                }

                .fillRow(freqTable, row_idx, list(
                    category = private$.safeTableCell(cat_name),
                    range = range_str,
                    n = as.integer(freq[i]),
                    percent = pct_val,
                    cumPercent = cum_pct_val
                ))
                row_idx <- row_idx + 1L
            }
            while (row_idx <= freqTable$rowCount) {
                .blankRow(freqTable, row_idx, list(), "category", private$.fewerBinsNote())
                row_idx <- row_idx + 1L
            }

            # rows-in-run: freqTable missing and out-of-range values, and outer categories of manual breaks, are found in the data
            if (n_missing_obs > 0) {
                freqTable$addRow(rowKey = row_idx, values = list(
                    category = .("Missing"),
                    range = "",
                    n = as.integer(n_missing_obs),
                    percent = if (isTRUE(self$options$excl) || pct_denom <= 0)
                        "" else n_missing_obs / pct_denom,
                    cumPercent = ""
                ))
                row_idx <- row_idx + 1L
            }

            if (n_oor_obs > 0) {
                n_boundary_obs <- sum(!is.na(x) & is.na(x_cat) &
                                      x >= min(breaks) & x <= max(breaks))
                if (n_boundary_obs == 0) {
                    oor_category <- .("Out of range")
                    oor_range <- .("outside the break points")
                } else if (n_boundary_obs == n_oor_obs) {
                    oor_category <- .("Not categorized")
                    oor_range <- .("on the open outer break point")
                } else {
                    oor_category <- .("Not categorized")
                    oor_range <- .("outside or on the open outer break point")
                }
                freqTable$addRow(rowKey = row_idx, values = list(
                    category = oor_category,
                    range = oor_range,
                    n = as.integer(n_oor_obs),
                    percent = if (isTRUE(self$options$excl) || pct_denom <= 0)
                        "" else n_oor_obs / pct_denom,
                    cumPercent = ""
                ))
            }

            # Disclose the percentage denominator whenever missing or
            # non-categorized rows are present so the table is self-contained.
            freqTable$setNote("denom", if (n_missing_obs > 0 || n_oor_obs > 0) {
                if (isTRUE(self$options$excl))
                    .("Percentages are based on valid categorized observations.")
                else
                    .("Percentages are based on all rows (including missing and non-categorized observations).")
            }, init = FALSE)

            list(
                freq          = freq,
                valid_indices = valid_indices,
                n_total_obs   = n_total_obs,
                n_valid_obs   = n_valid_obs,
                n_missing_obs = n_missing_obs,
                n_oor_obs     = n_oor_obs,
                pct_denom     = pct_denom,
                break_labels  = break_labels
            )
        },

        .buildReportSentenceHtml = function(varname, method, x_clean, freq_info, n_categories) {
            x_min_s <- min(x_clean)
            x_max_s <- max(x_clean)
            x_med_s <- median(x_clean)
            if (!is.finite(x_med_s)) {
                s0_m <- max(abs(x_clean))
                x_med_s <- s0_m * median(x_clean / s0_m)
            }
            lo_str <- private$.fmtSummaryVal(x_min_s, x_min_s, x_max_s)
            hi_str <- private$.fmtSummaryVal(x_max_s, x_min_s, x_max_s)
            med_str <- private$.fmtSummaryVal(x_med_s, x_min_s, x_max_s)
            # The sentence lists the break points at the precision of the category
            # labels, so the median and the range are printed at that precision too
            # ("range 25 to 73 ... break points: 25.0, 38.0" named one value twice).
            # Scientific labels, and a precision that would print a non-zero value as
            # zero or merge the two ends of the range, keep the summary format above.
            lab <- freq_info$break_labels
            vals <- c(x_min_s, x_max_s, x_med_s)
            if (length(lab) > 0L && all(grepl("^-?[0-9]+\\.[0-9]+$", lab)) && all(is.finite(vals))) {
                fixed <- sprintf(paste0("%.", nchar(sub("^[^.]*\\.", "", lab[1])), "f"), vals)
                if (!any(vals != 0 & as.numeric(fixed) == 0) && fixed[1] != fixed[2]) {
                    lo_str <- fixed[1]
                    hi_str <- fixed[2]
                    med_str <- fixed[3]
                }
            }
            var_esc <- htmltools::htmlEscape(varname)
            method_lbl <- private$.methodTitle(method)

            if (freq_info$n_valid_obs == 0L) {
                body <- .fmt(
                    .("{var} (n = {n} non-missing; median {med}, range {lo} to {hi}) yielded no categorized observations under the {method} method with the current break-point or boundary settings."),
                    var = var_esc, n = length(x_clean), med = med_str,
                    lo = lo_str, hi = hi_str, method = method_lbl)
            } else {
                # Counts as "label: value" pairs, so the sentence needs no
                # singular/plural noun phrase spliced into it.
                has_denom_gap <- !isTRUE(self$options$excl) &&
                    freq_info$pct_denom > freq_info$n_valid_obs
                main_sent <- if (has_denom_gap) {
                    .fmt(
                        .("{var} (median {med}, range {lo} to {hi}) was categorized using the {method} method (groups: {ncat}; observations categorized: {nobs} of {ntotal} total rows; break points: {breaks})."),
                        var = var_esc, med = med_str, lo = lo_str, hi = hi_str,
                        ncat = n_categories, method = method_lbl, nobs = freq_info$n_valid_obs,
                        ntotal = freq_info$pct_denom,
                        breaks = paste(freq_info$break_labels, collapse = ", "))
                } else {
                    .fmt(
                        .("{var} (median {med}, range {lo} to {hi}) was categorized using the {method} method (groups: {ncat}; observations categorized: {nobs}; break points: {breaks})."),
                        var = var_esc, med = med_str, lo = lo_str, hi = hi_str,
                        ncat = n_categories, method = method_lbl, nobs = freq_info$n_valid_obs,
                        breaks = paste(freq_info$break_labels, collapse = ", "))
                }

                cnt_parts <- vapply(freq_info$valid_indices, function(idx) {
                    nm <- htmltools::htmlEscape(names(freq_info$freq)[idx])
                    nv <- as.integer(freq_info$freq[idx])
                    pct_txt <- if (freq_info$pct_denom > 0) {
                        sprintf("%.1f%%", 100 * nv / freq_info$pct_denom)
                    } else {
                        "NA"
                    }
                    .fmt(.("{cat} (n = {n}, {pct})"), cat = nm, n = nv, pct = pct_txt)
                }, character(1))
                dist_sent <- if (has_denom_gap) {
                    .fmt(.("Category frequencies (percentages of all {ntotal} rows) were {counts}."),
                         ntotal = freq_info$pct_denom,
                         counts = paste(cnt_parts, collapse = "; "))
                } else {
                    .fmt(.("Category frequencies were {counts}."),
                         counts = paste(cnt_parts, collapse = "; "))
                }

                sentences <- c(main_sent, dist_sent)
                if (freq_info$n_missing_obs > 0L && freq_info$n_oor_obs > 0L) {
                    sentences <- c(sentences, .fmt(
                        .("Excluded from categorization: {nmiss} missing and {noor} non-categorized observations."),
                        nmiss = freq_info$n_missing_obs, noor = freq_info$n_oor_obs))
                } else if (freq_info$n_missing_obs > 0L) {
                    sentences <- c(sentences, .fmt(
                        if (freq_info$n_missing_obs == 1L) .("Missing values excluded from categorization: {nmiss} observation.") else .("Missing values excluded from categorization: {nmiss} observations."),
                        nmiss = freq_info$n_missing_obs))
                } else if (freq_info$n_oor_obs > 0L) {
                    sentences <- c(sentences, .fmt(
                        if (freq_info$n_oor_obs == 1L) .("Non-categorized observations outside or on open outer break points: {noor} observation.") else .("Non-categorized observations outside or on open outer break points: {noor} observations."),
                        noor = freq_info$n_oor_obs))
                }
                body <- paste(sentences, collapse = " ")
            }

            paste0(
                "<div style='padding: 12px 15px; background-color: rgba(138, 155, 172, 0.06); ",
                "border-left: 4px solid #6c757d; color: inherit; border-radius: 4px; line-height: 1.5;'>",
                body,
                "</div>")
        },

        .writeOutputColumn = function(varname, new_name, method, x_cat) {
            if (!(self$options$addtodata && self$results$addtodata$isNotFilled())) {
                return(NULL)
            }
            # Hand jamovi the FACTOR itself so levels(x_cat) keep cut() interval
            # order instead of alphabetical re-sorting in Output$asProtoBuf.
            # Apply the requested name and ordinal/nominal measure type via set().
            set_ok <- try(self$results$addtodata$set(
                    keys = 1L,
                    titles = new_name,
                    descriptions = .fmt(.("Categorized version of {var} using the {method} method"),
                                        var = varname, method = private$.methodTitle(method)),
                    measureTypes = if (isTRUE(self$options$ordered)) "ordinal" else "nominal"),
                silent = TRUE)

            # Row numbers must be strictly positive unique 1-based dataset rows.
            rn <- suppressWarnings(as.integer(rownames(self$data)))
            if (length(rn) != nrow(self$data) || anyNA(rn) ||
                any(rn < 1L) || anyDuplicated(rn) > 0L) {
                rn <- seq_len(nrow(self$data))
            }
            self$results$addtodata$setRowNums(rn)
            self$results$addtodata$setValues(x_cat)

            if (inherits(set_ok, "try-error")) {
                return(.fmt(
                    .("The categorized variable was added under the default name '{name}' as a nominal variable, because the requested name and measure type could not be applied ({reason})."),
                    name = htmltools::htmlEscape(paste0(varname, "_cat")),
                    reason = htmltools::htmlEscape(trimws(conditionMessage(attr(set_ok, "condition"))))))
            }
            NULL
        },

        .renderNotices = function(notice_entries) {
            # Render notices by severity: STRONG_WARNING -> WARNING -> INFO.
            # 'outOfRange' leads the warnings: it is the only feedback the
            # exclusion feature has, and it was once dropped from this list.
            priority_order <- c(
                "boundaryDropped", "nameClash", "smallBins", "binImbalance", "meansdCollapse",
                "outOfRange", "nonFinite", "missingness", "outputSetFailed", "jenksUnique",
                "jenksSubsample", "jenksFallback", "labelMismatch", "binCollapse",
                "manualNearBoundary", "outlierSensitivity", "customEmpty",
                "semanticFallback", "letteredFallback", "manualParsed", "manualBoundary",
                "dataDrivenLeakage", "analysisComplete")
            ordered <- list()
            for (name in c(priority_order, setdiff(names(notice_entries), priority_order))) {
                if (!is.null(notice_entries[[name]])) {
                    ordered[[length(ordered) + 1L]] <- notice_entries[[name]]
                }
            }
            .renderNativeNotices(self, ordered)
        },

        # The checks below return a named list of these; .renderNotices() puts them in order.
        .noticeBox = function(level, msg) {
            list(type = level, content = msg)
        },

        .readColumn = function(varname) {
            if (!(varname %in% names(self$data))) {
                jmvcore::reject(.fmt(
                    .("Variable '{var}' not found in dataset. Please select a valid variable from the data."),
                    var = varname))
            }

            # A whole-number column jamovi typed Nominal/Ordinal arrives as a
            # factor with a `values` attribute; toNumeric() returns its recorded
            # values (never level codes). Plain factors and text stay refused.
            x <- jmvcore::toNumeric(self$data[[varname]])

            # Check if numeric
            if (!is.numeric(x)) {
                jmvcore::reject(.fmt(
                    .("Variable '{var}' is not numeric. Categorization requires a continuous numeric variable."),
                    var = varname))
            }
            x
        },

        .checkValues = function(x_clean, varname) {
            # Basic sanity checks: enough observations, then variability
            if (length(x_clean) < 2) {
                jmvcore::reject(.fmt(
                    if (length(x_clean) == 1L) .("Variable '{var}' has {n} non-missing observation. At least two are needed to form categories.") else .("Variable '{var}' has {n} non-missing observations. At least two are needed to form categories."),
                    var = varname, n = length(x_clean)))
            }
            if (min(x_clean) == max(x_clean)) {
                jmvcore::reject(.fmt(
                    .("Variable '{var}' has zero variability (constant value). Cannot create categories from a constant variable."),
                    var = varname))
            }
        },

        .checkMethodOptions = function(method, nbins, sdmult) {
            # Defense-in-depth option backstops (e.g. direct R callers using
            # init(noThrow = TRUE); run(noThrow = TRUE) after bypassing schema checks).
            valid_methods <- c("equal", "quantile", "manual", "meansd", "median", "jenks")
            if (!is.character(method) || length(method) != 1L || is.na(method) ||
                !(method %in% valid_methods)) {
                jmvcore::reject(.("Invalid binning method selected."))
            }
            if (method %in% c("equal", "quantile", "jenks")) {
                if (!is.numeric(nbins) || length(nbins) != 1L || !is.finite(nbins) ||
                    nbins < 2 || nbins > 20 || nbins != floor(nbins)) {
                    jmvcore::reject(
                        .("Number of categories must be an integer between 2 and 20."))
                }
            }
            if (method == "meansd") {
                if (!is.numeric(sdmult) || length(sdmult) != 1L || !is.finite(sdmult) ||
                    sdmult < 0.5 || sdmult > 3) {
                    jmvcore::reject(
                        .("SD multiplier must be a finite number between 0.5 and 3."))
                }
            }
            if (method == "jenks") {
                seed_val <- self$options$seed
                if (!is.numeric(seed_val) || length(seed_val) != 1L || !is.finite(seed_val) ||
                    seed_val != floor(seed_val)) {
                    jmvcore::reject(.("Random seed must be a finite integer."))
                }
                if (abs(seed_val) > .Machine$integer.max)
                    jmvcore::reject(.("Choose a random seed between -2147483647 and 2147483647."))
            }
            valid_labels <- c("auto", "semantic", "numbered", "lettered", "custom")
            label_opt <- self$options$labels
            if (!is.character(label_opt) || length(label_opt) != 1L || is.na(label_opt) ||
                !(label_opt %in% valid_labels)) {
                jmvcore::reject(.("Invalid category label style selected."))
            }
        },

        .checkManualBreaks = function(manual_breaks, exclude_oor) {
            manual_vals <- private$.parseManualBreaks(manual_breaks)
            if (is.null(manual_vals)) {
                jmvcore::reject(
                    .("Invalid manual break points. Please enter comma-separated numeric values (e.g., 0, 25, 50, 75, 100) and use a period as the decimal separator (2.5, not 2,5)."))
            }
            # One break point defines no interval once the data range is
            # no longer added around it.
            if (exclude_oor && length(unique(manual_vals)) < 2) {
                jmvcore::reject(
                    .("Out-of-range value exclusion needs at least two distinct break points, because a single break point defines no interval. Enter two or more, or turn the exclusion off so the data minimum and maximum supply the outer bounds."))
            }
            manual_vals
        },

        .checkMedianSplit = function(x_clean) {
            # A median equal to the minimum or maximum (zero-inflated counts:
            # positive nodes, mitoses per 10 HPF) makes .calculateBreaks()
            # return NULL, which .validateBreaks() could only report as
            # "Insufficient break points". Name the cause instead.
            med <- median(x_clean)
            if (med == min(x_clean) || med == max(x_clean)) {
                tpl <- if (med == min(x_clean))
                    .("Median split is not possible: the median ({median}) equals the minimum of the data because {pct}% of the observations are tied at that value, so no observations lie strictly below the median and two break points coincide. Use manual break points with a clinically defined cut-off, or equal intervals or natural breaks, which can place a boundary above the tied value.")
                else
                    .("Median split is not possible: the median ({median}) equals the maximum of the data because {pct}% of the observations are tied at that value, so no observations lie strictly above the median and two break points coincide. Use manual break points with a clinically defined cut-off, or equal intervals or natural breaks, which can place a boundary below the tied value.")
                jmvcore::reject(.fmt(tpl,
                    median = base::format(med),
                    pct = round(100 * mean(x_clean == med), 1)))
            }
        },

        .validBreaks = function(x_clean, method, nbins, manual_breaks, sdmult, exclude_oor) {
            breaks <- private$.calculateBreaks(
                x_clean,
                method,
                nbins,
                manual_breaks,
                sdmult,
                extend_to_data = !exclude_oor
            )

            # Enforce sorted unique breaks to avoid cut() failures
            if (!is.null(breaks)) {
                breaks <- sort(unique(breaks))
            }

            # Validate breaks with detailed error messages
            validation <- private$.validateBreaks(breaks)
            if (!validation$valid) {
                jmvcore::reject(.fmt(
                    .("Break point validation failed: {reason}"),
                    reason = validation$message))
            }
            breaks
        },

        .inputNotices = function(n_nonfinite, n_missing, n_total) {
            notices <- list()
            # WARNING: Inf/-Inf were set to missing above
            if (n_nonfinite > 0) {
                notices$nonFinite <- private$.noticeBox("WARNING", .fmt(
                    if (n_nonfinite == 1L) .("Infinite values: {n} observation is Inf or -Inf and was treated as missing; it is included in the missing count.") else .("Infinite values: {n} observations are Inf or -Inf and were treated as missing; they are included in the missing count."),
                    n = n_nonfinite))
            }

            # WARNING: more than a fifth of the rows take no part in the result (heuristic)
            if (n_missing / n_total > 0.20) {
                notices$missingness <- private$.noticeBox("WARNING", .fmt(
                    .("Missing values: {nmissing} of {ntotal} observations ({pct}%) are missing (exceeding the >20% heuristic threshold) and take no part in the break points or the categories. Check whether they are missing at random before using the categories in a model."),
                    nmissing = n_missing, ntotal = n_total, pct = round(100 * n_missing / n_total, 1)))
            }
            notices
        },

        .methodNotices = function(method, x_clean, nbins, n_categories, manual_breaks, manual_vals) {
            notices <- list()
            # INFO: a space-delimited group containing a single unspaced comma
            # between plain digits ("2,5" or "2,5, 7.5") looks like a European
            # decimal-comma entry, whereas multi-break lists ("30,60,90") and
            # scientific notation ("1e-5,2e-5") do not.
            if (method == "manual") {
                raw_groups <- strsplit(trimws(manual_breaks), ",[[:space:]]+")[[1]]
                if (any(grepl("^[+-]?[0-9]+,[0-9]+$", raw_groups))) {
                    notices$manualParsed <- private$.noticeBox("INFO", .fmt(
                        .("Manual break points were read as {breaks}. If one of them was meant as a decimal number, use a period as the decimal separator (for example 2.5, not 2,5)."),
                        breaks = paste(sort(unique(manual_vals)), collapse = ", ")))
                }
            }

            # WARNING: Jenks falls back to quantile
            if (method == "jenks" && !requireNamespace("classInt", quietly = TRUE)) {
                notices$jenksFallback <- private$.noticeBox("WARNING",
                    .("Natural Breaks (Jenks) requires the 'classInt' package. Using quantile-based binning instead. Install classInt with install.packages('classInt') to enable true Jenks optimization."))
            }

            # WARNING: Jenks could not cluster because nbins >= distinct values
            if (method == "jenks" && isTRUE(private$.jenksUniqueFallback)) {
                n_uniq <- length(unique(x_clean))
                ju_tpl <- if (n_uniq <= 2L) {
                    .("Natural breaks (Jenks) did not cluster the data: the variable has only {nuniq} distinct values for {nbins} requested categories, so each distinct value was placed in its own interval using midpoints between adjacent values anchored at the observed range. A variable with only 2 distinct values cannot be clustered into fewer categories; use manual break points or treat the variable as binary.")
                } else {
                    .("Natural breaks (Jenks) did not cluster the data: the variable has only {nuniq} distinct values for {nbins} requested categories, so each distinct value was placed in its own interval using midpoints between adjacent values anchored at the observed range. Reduce the number of categories below {nuniq} to cluster values.")
                }
                notices$jenksUnique <- private$.noticeBox("WARNING", .fmt(
                    ju_tpl, nuniq = n_uniq, nbins = nbins))
            }

            # WARNING: Jenks breaks computed on a subsample (only when classInt
            # actually subsampled: length(x_clean) > 20000 and unique > 3000)
            if (method == "jenks" && isTRUE(private$.jenksSubsampled)) {
                notices$jenksSubsample <- private$.noticeBox("WARNING", .fmt(
                    .("Natural-breaks approximation: with {n} observations ({nuniq} distinct values) the break points were computed on a random subsample of {nsub} values (plus the minimum and maximum) rather than the full data, because the exact algorithm is too slow at this size. The subsample is drawn with a fixed seed, so repeated runs give the same break points, but they are an approximation to the optimum. Quantile binning uses every observation if exact boundaries matter."),
                    n = length(x_clean), nuniq = length(unique(x_clean)), nsub = private$.jenksSubsampleN))
            }
            # WARNING: Bin collapse
            if (method %in% c("equal", "quantile", "jenks") && n_categories != nbins) {
                bc_tpl <- if (method == "quantile") {
                    .("Bin collapse: requested {nbins} categories but only {ncat} distinct bins could be created due to tied values or limited range. Interpretations based on '{nbins}-tiles' (e.g., quartiles, tertiles) may be misleading; verify bin boundaries before use.")
                } else if (method == "jenks" && isTRUE(private$.jenksSubsampled)) {
                    .("Bin collapse: requested {nbins} categories but only {ncat} distinct bins could be created due to tied values, limited range, or sparse non-tied support in the random subsample. Verify bin boundaries before use.")
                } else {
                    .("Bin collapse: requested {nbins} categories but only {ncat} distinct bins could be created due to tied values or limited range. Verify bin boundaries before use.")
                }
                notices$binCollapse <- private$.noticeBox("WARNING", .fmt(
                    bc_tpl, nbins = nbins, ncat = n_categories))
            }
            notices
        },

        .labelNotices = function(n_categories) {
            notices <- list()
            # Custom labels: empty box (INFO), wrong count, blank entry or duplicates (WARNING)
            if (self$options$labels == "custom") {
                raw_custom <- self$options$customlabels
                if (!is.character(raw_custom) || length(raw_custom) != 1L ||
                    is.na(raw_custom) || !nzchar(trimws(raw_custom))) {
                    notices$customEmpty <- private$.noticeBox("INFO",
                        .("Custom labels were selected but none were entered, so generic 'Category 1, 2, ...' labels are used. Enter comma-separated labels, one per category."))
                } else {
                    custom_labels <- private$.splitCSV(raw_custom)
                    if (length(custom_labels) != n_categories) {
                        notices$labelMismatch <- private$.noticeBox("WARNING", .fmt(
                            .("Custom labels mismatch: provided {nlabels} labels but have {ncat} categories. Using generic 'Category 1, 2, ...' labels instead."),
                            nlabels = length(custom_labels), ncat = n_categories))
                    } else if (any(!nzchar(custom_labels))) {
                        notices$labelMismatch <- private$.noticeBox("WARNING",
                            .("Custom labels contain one or more empty entries. Every category label must be non-empty; using generic 'Category 1, 2, ...' labels instead."))
                    } else if (anyDuplicated(custom_labels) > 0) {
                        notices$labelMismatch <- private$.noticeBox("WARNING",
                            .("Custom labels contain duplicate values. Category labels must be unique; using generic 'Category 1, 2, ...' labels instead."))
                    }
                }
            }

            # INFO: Disclose fallback when semantic (>7) or lettered (>26) runs out of names
            if (self$options$labels == "semantic" && n_categories > 7L) {
                notices$semanticFallback <- private$.noticeBox("INFO", .fmt(
                    .("Semantic labels ('Very Low' to 'Very High') are defined for up to 7 categories; using generic 'Level 1, 2, ...' labels for {ncat} categories."),
                    ncat = n_categories))
            }
            if (self$options$labels == "lettered" && n_categories > length(LETTERS)) {
                notices$letteredFallback <- private$.noticeBox("INFO", .fmt(
                    .("Lettered labels ('A' to 'Z') support up to 26 categories; using generic 'Category 1, 2, ...' labels for {ncat} categories."),
                    ncat = n_categories))
            }
            notices
        },

        .storePlotState = function(x_clean, breaks, method, varname, exclude_oor) {
            # Cache the computed breaks in plot state so the render callback
            # (.plot) draws them instead of recomputing from self$data /
            # self$options. Set only after the last validation exit above:
            # a state left behind by a rejected run would draw the very
            # boundaries the notice says are not used. Only simple,
            # serializable values are stored.
            has_oor_tails <- isTRUE(exclude_oor) &&
                (min(x_clean) < min(breaks) || max(x_clean) > max(breaks))
            self$results$plot$setState(list(
                breaks        = breaks,
                method        = method,
                varname       = varname,
                exclude_oor   = exclude_oor,
                has_oor_tails = has_oor_tails,
                rightclosed   = isTRUE(self$options$rightclosed)
            ))
        },

        .droppedNotices = function(x, x_cat, breaks) {
            notices <- list()
            # Report every non-missing case that did NOT land in a category.
            # There are exactly two causes, and only the first used to be
            # reported:
            #  (1) "Out-of-range value exclusion" with manual breaks keeps the
            #      break points as entered, so values beyond them are dropped;
            #  (2) with 'Extreme boundary inclusion' OFF, cut() leaves one outer
            #      break open - the lowest when intervals are right-closed, the
            #      highest when they are left-closed - so every observation
            #      exactly equal to that break is dropped. This happens for
            #      EVERY method, because the computed methods put breaks[1] at
            #      min(x) and breaks[length] at max(x), and it was silent.
            # Cause (2) is a boundary case, not an out-of-range case, so the
            # two are counted and worded separately.
            n_dropped <- sum(!is.na(x) & is.na(x_cat))
            if (n_dropped > 0) {
                # A value inside [min(breaks), max(breaks)] can only be dropped
                # by the open outer break; interior breaks always belong to one
                # side or the other.
                n_boundary <- sum(!is.na(x) & is.na(x_cat) &
                                  x >= min(breaks) & x <= max(breaks))
                n_outside <- n_dropped - n_boundary

                if (n_outside > 0) {
                    # Strict inequalities partition the strictly-outside cases
                    # exactly, so below + above == n_outside by construction.
                    below <- sum(!is.na(x) & is.na(x_cat) & x < min(breaks))
                    above <- n_outside - below
                    notices$outOfRange <- private$.noticeBox("WARNING", .fmt(
                        if (n_outside == 1L) .("Excluded {n} observation ({pct}% of non-missing) that falls outside the break points ({lo} to {hi}): {below} below and {above} above. It is not counted in any category. Turn off 'Out-of-range value exclusion' to extend the outer breaks and keep every case.") else .("Excluded {n} observations ({pct}% of non-missing) that fall outside the break points ({lo} to {hi}): {below} below and {above} above. These are not counted in any category. Turn off 'Out-of-range value exclusion' to extend the outer breaks and keep every case."),
                        n = n_outside,
                        pct = round(100 * n_outside / sum(!is.na(x)), 1),
                        lo = base::format(min(breaks)), hi = base::format(max(breaks)),
                        below = below, above = above))
                }

                if (n_boundary > 0) {
                    if (isTRUE(self$options$rightclosed)) {
                        open_end <- base::format(min(breaks))
                        bd_tpl <- if (n_boundary == 1L) .("Boundary values not categorized: {n} observation ({pct}% of non-missing) is exactly equal to the lowest break point, {value}, and falls outside every interval, because 'Extreme boundary inclusion' is switched off. It is not counted in any category. Switch that option on to keep it.") else .("Boundary values not categorized: {n} observations ({pct}% of non-missing) are exactly equal to the lowest break point, {value}, and fall outside every interval, because 'Extreme boundary inclusion' is switched off. They are not counted in any category. Switch that option on to keep them.")
                    } else {
                        open_end <- base::format(max(breaks))
                        bd_tpl <- if (n_boundary == 1L) .("Boundary values not categorized: {n} observation ({pct}% of non-missing) is exactly equal to the highest break point, {value}, and falls outside every interval, because 'Extreme boundary inclusion' is switched off. It is not counted in any category. Switch that option on to keep it.") else .("Boundary values not categorized: {n} observations ({pct}% of non-missing) are exactly equal to the highest break point, {value}, and fall outside every interval, because 'Extreme boundary inclusion' is switched off. They are not counted in any category. Switch that option on to keep them.")
                    }
                    notices$boundaryDropped <- private$.noticeBox("STRONG_WARNING", .fmt(
                        bd_tpl,
                        n = n_boundary,
                        pct = round(100 * n_boundary / sum(!is.na(x)), 1),
                        value = open_end))
                }
            }
            notices
        },

        .manualBoundaryNotices = function(x_clean, breaks) {
            notices <- list()
            # INFO: Remind clinicians when observations sit exactly on an
            # interior manual break point, since default right-closed intervals
            # assign boundary ties to the lower category (<= cut-off) rather
            # than the upper category (>= cut-off). Also warn when derived
            # floating-point values lie within numerical rounding precision of
            # an interior manual break without exact equality (e.g. 0.1+0.2 vs 0.3).
            if (length(breaks) > 2L) {
                interior_breaks <- breaks[-c(1L, length(breaks))]
                n_on_interior <- sum(x_clean %in% interior_breaks)
                if (n_on_interior > 0L) {
                    if (isTRUE(self$options$rightclosed)) {
                        notices$manualBoundary <- private$.noticeBox("INFO", .fmt(
                            if (n_on_interior == 1L) .("Boundary ties: {n} observation equals an interior manual break point and was placed in the lower interval (right-closed, <= cut-off). Uncheck 'Right-closed intervals' under Options if values equal to a threshold should enter the upper category (>= cut-off).") else .("Boundary ties: {n} observations equal an interior manual break point and were placed in the lower interval (right-closed, <= cut-off). Uncheck 'Right-closed intervals' under Options if values equal to a threshold should enter the upper category (>= cut-off)."),
                            n = n_on_interior))
                    } else {
                        notices$manualBoundary <- private$.noticeBox("INFO", .fmt(
                            if (n_on_interior == 1L) .("Boundary ties: {n} observation equals an interior manual break point and was placed in the upper interval (left-closed, >= cut-off).") else .("Boundary ties: {n} observations equal an interior manual break point and were placed in the upper interval (left-closed, >= cut-off)."),
                            n = n_on_interior))
                    }
                }
                near_mask <- rep(FALSE, length(x_clean))
                for (ib in interior_breaks) {
                    tol_near <- 64 * .Machine$double.eps * pmax(abs(ib), abs(x_clean))
                    near_mask <- near_mask | (x_clean != ib & abs(x_clean - ib) <= tol_near)
                }
                n_near_interior <- sum(near_mask)
                if (n_near_interior > 0L) {
                    notices$manualNearBoundary <- private$.noticeBox("WARNING", .fmt(
                        if (n_near_interior == 1L) .("Floating-point near-boundary values: {n} observation lies within numerical rounding precision of an interior manual break point (for example from derived arithmetic such as 0.1 + 0.2 vs 0.3). Exact double-precision comparisons determine its category; round derived values before categorizing if exact decimal thresholds are intended.") else .("Floating-point near-boundary values: {n} observations lie within numerical rounding precision of an interior manual break point (for example from derived arithmetic such as 0.1 + 0.2 vs 0.3). Exact double-precision comparisons determine their category; round derived values before categorizing if exact decimal thresholds are intended."),
                        n = n_near_interior))
                }
            }
            notices
        },

        .binNotices = function(x, x_cat, method) {
            notices <- list()
            # Clinical suitability checks ----
            # Check bin balance and minimum counts
            bin_counts <- table(x_cat, useNA = "no")
            n_valid_for_check <- sum(bin_counts)

            if (length(bin_counts) > 0 && n_valid_for_check > 0) {
                # STRONG_WARNING: Very small bins - heuristic (< 5 cases or
                # strictly < 2% of the sample, tested with exact integer
                # scaling bin_counts * 50 < n_valid_for_check).
                small_bins <- sum(bin_counts < 5L | (bin_counts * 50 < n_valid_for_check))
                if (small_bins > 0) {
                    # Quantile and median bins are already as even as the data
                    # allow, so do not recommend them back to the user.
                    small_advice <- if (method == "median") {
                        .("A median split already gives the most even two groups that these values allow.")
                    } else if (method == "quantile") {
                        .("Consider reducing the number of categories.")
                    } else {
                        .("Consider reducing the number of categories or using quantile binning for more even group sizes.")
                    }
                    notices$smallBins <- private$.noticeBox("STRONG_WARNING", paste(.fmt(
                        if (small_bins == 1L) .("Small bins detected: {nsmall} bin out of {nbins} falls below the heuristic minimum of 5 observations or 2% of the sample (smallest bin n = {nmin}). Estimates within such a group are very imprecise and tests involving it have little power.") else .("Small bins detected: {nsmall} bins out of {nbins} fall below the heuristic minimum of 5 observations or 2% of the sample (smallest bin n = {nmin}). Estimates within such groups are very imprecise and tests involving them have little power."),
                        nsmall = small_bins, nbins = length(bin_counts), nmin = min(bin_counts)),
                        small_advice))
                }

                # STRONG_WARNING: Severe imbalance (heuristic: one bin > 70%)
                max_prop <- max(bin_counts) / n_valid_for_check
                # A single interval the user defined (two manual break points with
                # out-of-range exclusion) holds every categorized value by design.
                if (max_prop > 0.70 && !(method == "manual" && length(bin_counts) == 1L)) {
                    # Quantile bins can only be unbalanced when categorized
                    # values are tied; tabulate x[!is.na(x_cat)] so dropped
                    # boundary ties are not falsely blamed.
                    advice <- if (method %in% c("quantile", "median")) {
                        x_cat_vals <- x[!is.na(x_cat)]
                        tab <- table(x_cat_vals)
                        tie_pct <- round(100 * max(tab) / length(x_cat_vals), 1)
                        tie_value <- names(tab)[which.max(tab)]
                        if (method == "median")
                            .fmt(.("A median split cannot separate tied values: {pct}% of the observations equal {value}. Use a clinically defined cut-off."),
                                 pct = tie_pct, value = tie_value)
                        else
                            .fmt(.("Quantile binning cannot split tied values: {pct}% of the observations equal {value}. Use fewer categories or a clinically defined cut-off."),
                                 pct = tie_pct, value = tie_value)
                    } else {
                        .("Consider quantile-based binning for balanced groups.")
                    }
                    notices$binImbalance <- private$.noticeBox("STRONG_WARNING", paste(.fmt(
                        .("Severe bin imbalance: one bin contains {pct}% of observations (exceeding the >70% heuristic threshold). This may reduce statistical power and affect clinical interpretations."),
                        pct = sprintf("%.1f", max_prop * 100)), advice))
                }
            }
            notices
        },

        .meansdNotices = function(x_clean, sdmult, n_categories) {
            notices <- list()
            # STRONG_WARNING: a mean+/-SD boundary fell outside the data range
            if (length(private$.meansdDropped) > 0) {
                dropped <- private$.meansdDropped
                if (all(c("lower", "upper") %in% dropped)) {
                    notices$meansdCollapse <- private$.noticeBox("STRONG_WARNING", .fmt(
                        .("Mean +/- SD boundary outside the data: both the lower and the upper boundary (mean +/- {k} SD) lie beyond the observed range, so those bands cannot be formed. Categories created: {ncat} instead of the usual 4. This happens on skewed or bounded distributions, or with a large SD multiplier. Quantile or natural-breaks binning gives bands that always fall inside the data."),
                        k = sdmult, ncat = n_categories))
                } else if ("lower" %in% dropped) {
                    notices$meansdCollapse <- private$.noticeBox("STRONG_WARNING", .fmt(
                        .("Mean +/- SD boundary outside the data: the lower boundary (mean - {k} SD) lies beyond the observed range, so that band cannot be formed. Categories created: {ncat} instead of the usual 4. This happens on skewed or bounded distributions, or with a large SD multiplier. Quantile or natural-breaks binning gives bands that always fall inside the data."),
                        k = sdmult, ncat = n_categories))
                } else {
                    notices$meansdCollapse <- private$.noticeBox("STRONG_WARNING", .fmt(
                        .("Mean +/- SD boundary outside the data: the upper boundary (mean + {k} SD) lies beyond the observed range, so that band cannot be formed. Categories created: {ncat} instead of the usual 4. This happens on skewed or bounded distributions, or with a large SD multiplier. Quantile or natural-breaks binning gives bands that always fall inside the data."),
                        k = sdmult, ncat = n_categories))
                }
            }

            # WARNING: Outlier sensitivity for mean +/- SD method (Tukey 1977 outer fence)
            q1 <- quantile(x_clean, 0.25)
            q3 <- quantile(x_clean, 0.75)
            iqr <- q3 - q1
            outliers <- if (is.finite(iqr) && iqr > 0) {
                sum(x_clean < (q1 - 3 * iqr) | x_clean > (q3 + 3 * iqr))
            } else {
                0L
            }

            if (outliers > 0) {
                notices$outlierSensitivity <- private$.noticeBox("WARNING", .fmt(
                    if (outliers == 1L) .("Outlier sensitivity: detected {n} extreme outlier beyond Tukey's outer fence (3 x IQR outside Q1/Q3). Mean +/- SD binning is sensitive to outliers, which can create poorly distributed categories. Consider using quantile or natural breaks methods.") else .("Outlier sensitivity: detected {n} extreme outliers beyond Tukey's outer fence (3 x IQR outside Q1/Q3). Mean +/- SD binning is sensitive to outliers, which can create poorly distributed categories. Consider using quantile or natural breaks methods."),
                    n = outliers))
            }
            notices
        },

        .newName = function(varname) {
            # Name for the categorised variable, shared by the dataset column
            # and the generated R snippet so the two cannot disagree.
            raw_new <- self$options$newvarname
            new_name <- if (is.character(raw_new) && length(raw_new) == 1L && !is.na(raw_new)) {
                trimws(raw_new)
            } else {
                ""
            }
            if (nzchar(new_name)) new_name else paste0(varname, "_cat")
        },

        .showCode = function(varname, new_name, method, nbins, manual_breaks, sdmult, labels_result, exclude_oor, n_values) {
            code <- private$.generateRCode(
                varname, method, nbins, manual_breaks, sdmult,
                self$options$labels, labels_result, new_name,
                self$options$includelowest, self$options$rightclosed,
                self$options$ordered, exclude_oor, n_values,
                jenks_subsampled = isTRUE(private$.jenksSubsampled),
                jenks_unique = isTRUE(private$.jenksUniqueFallback)
            )

            code_html <- paste0(
                "<div style='background-color: rgba(138, 155, 172, 0.06); color: inherit; padding: 15px; ",
                "border-radius: 4px; font-family: monospace; white-space: pre-wrap;'>",
                htmltools::htmlEscape(code),
                "</div>"
            )
            self$results$rcode$setContent(code_html)
        },

        .completionNotice = function(n_valid_obs, n_categories, method) {
            notices <- list()
            # INFO: Analysis complete with methodological note
            if (n_valid_obs == 0L) {
                notices$analysisComplete <- private$.noticeBox("INFO", .fmt(
                    .("No observations were placed into any category using the {method} method because all non-missing values were excluded by the current break-point or boundary settings."),
                    method = private$.methodTitle(method)))
            } else {
                notices$analysisComplete <- private$.noticeBox("INFO", .fmt(
                    .("Categorization completed using the {method} method (observations categorized: {nobs}; groups: {ncat}). Note: Categorization reduces statistical power and may obscure dose-response relationships (Altman & Royston, BMJ 2006;332:1080). Continuous analyses are generally preferred unless there is strong clinical justification."),
                    nobs = n_valid_obs, ncat = n_categories, method = private$.methodTitle(method)))
            }
            notices
        },

        # .run() reads as the list of its phases; each phase is a helper of its own.
        .run = function() {

            private$.resetOutput()

            # Input Validation ----
            if (is.null(self$options$var) || length(self$options$var) == 0) {
                private$.showWelcome()
                return()
            }

            # Every reject() comes before the first write, so a refused run leaves the previous results for
            # jamovi to grey.

            # Get data ----
            varname <- self$options$var

            x <- private$.readColumn(varname)

            # Inf/-Inf cannot lie in any interval, and they made sd() return
            # NaN, which crashed the variability check below with a raw
            # "missing value where TRUE/FALSE needed". Treat them as missing
            # and report the count further down.
            n_nonfinite <- sum(is.infinite(x))
            if (n_nonfinite > 0) x[is.infinite(x)] <- NA

            # Break points are always computed on the non-missing values -
            # .calculateBreaks() drops NA as its first statement either way.
            # The `excl` option controls the DENOMINATOR of the frequency table
            # instead (see below), which is the only place it can be observed.
            x_clean <- x[!is.na(x)]
            private$.checkValues(x_clean, varname)

            n_total <- length(x)
            n_valid <- sum(!is.na(x))
            n_missing <- sum(is.na(x))

            # Calculate breaks ----
            method <- self$options$method
            nbins <- self$options$nbins
            manual_breaks <- self$options$breaks
            sdmult <- self$options$sdmult
            private$.checkMethodOptions(method, nbins, sdmult)
            if (method %in% c("equal", "quantile", "jenks")) nbins <- as.integer(nbins)

            # Only the manual method can have break points that do not span the
            # data; the computed methods build theirs from min(x)/max(x), so the
            # switch is deliberately ignored for them.
            exclude_oor <- isTRUE(self$options$excludeoutofrange) &&
                identical(method, "manual")

            manual_vals <- NULL
            # Checked before anything is computed: with an unparsable entry
            # .calculateBreaks() returns NULL and .validateBreaks() would
            # report the generic "Insufficient break points" instead.
            if (method == "manual") {
                if (is.null(manual_breaks) || (is.character(manual_breaks) &&
                    length(manual_breaks) == 1L && !is.na(manual_breaks) &&
                    !nzchar(trimws(manual_breaks)))) {
                    private$.startResults(varname, x_clean, n_total, n_valid, n_missing)
                    .renderNativeNotices(self, list(list(type = "INFO",
                        content = .("Enter comma-separated numeric break points, for example 10, 20, 30."))))
                    return()
                }
                manual_vals <- private$.checkManualBreaks(manual_breaks, exclude_oor)
            }
            if (method == "median") private$.checkMedianSplit(x_clean)

            private$.checkpoint()
            breaks <- private$.validBreaks(x_clean, method, nbins, manual_breaks, sdmult, exclude_oor)
            n_categories <- length(breaks) - 1

            # Collect structured notices for prioritized native rendering.
            notices <- c(
                private$.inputNotices(n_nonfinite, n_missing, n_total),
                private$.methodNotices(method, x_clean, nbins, n_categories, manual_breaks, manual_vals),
                private$.labelNotices(n_categories))

            # Generate labels ----
            labels_result <- private$.generateLabels(
                breaks,
                self$options$labels,
                self$options$customlabels,
                self$options$includelowest,
                self$options$rightclosed,
                x = x_clean
            )

            # Create categorized variable ----
            private$.checkpoint()
            x_cat <- cut(
                x,
                breaks = breaks,
                labels = labels_result,
                include.lowest = self$options$includelowest,
                right = self$options$rightclosed,
                ordered_result = self$options$ordered
            )

            # Invariant: one factor level per interval. cut() silently merges
            # categories whose labels collide, and the Range column below is
            # rebuilt from breaks[i]/breaks[i+1] on the assumption that level i
            # IS interval i - so a merge would print a range that does not match
            # the count beside it. .generateLabels() now guarantees unique
            # labels; this catches anything it cannot.
            if (nlevels(x_cat) != n_categories) {
                jmvcore::reject(.fmt(
                    .("Category labels collided: {nbreaks} break points define {nint} intervals but only {ncat} distinct categories were produced, so two or more intervals would be merged into one row. The frequency table and the added variable would not match the break points, so no results are shown. Choose a different label style (Numbered or Lettered), or reduce the number of categories so the boundaries are further apart."),
                    nbreaks = length(breaks), nint = n_categories, ncat = nlevels(x_cat)))
            }

            private$.startResults(varname, x_clean, n_total, n_valid, n_missing)
            if (self$options$showplot)
                private$.storePlotState(x_clean, breaks, method, varname, exclude_oor)

            notices <- c(
                notices,
                private$.droppedNotices(x, x_cat, breaks),
                if (method == "manual") private$.manualBoundaryNotices(x_clean, breaks),
                private$.binNotices(x, x_cat, method),
                if (method == "meansd") private$.meansdNotices(x_clean, sdmult, n_categories))

            # Populate break points and frequency tables ----
            private$.populateBreakpointsTable(breaks, method)
            freq_info <- private$.populateFreqTable(x, x_clean, x_cat, breaks, n_categories)

            # Optional copy-ready report summary (hidden by default) ----
            if (isTRUE(self$options$showsummary)) {
                self$results$reportSentence$setContent(
                    private$.buildReportSentenceHtml(varname, method, x_clean, freq_info, n_categories))
            }

            new_name <- private$.newName(varname)
            if (identical(new_name, varname)) {
                notices$nameClash <- private$.noticeBox("STRONG_WARNING", .fmt(
                    .("The new variable name is the same as the source variable '{var}'. The generated R code would overwrite the source values with their categories. Choose a different name."),
                    var = htmltools::htmlEscape(new_name)))
            }

            # Add categorized variable to data ----
            out_err <- private$.writeOutputColumn(varname, new_name, method, x_cat)
            if (!is.null(out_err)) {
                notices$outputSetFailed <- private$.noticeBox("WARNING", out_err)
            }

            # INFO: Disclose sample-dependent cutpoint leakage risk when saving
            # data-driven categories back to the dataset (including equal-width
            # intervals, whose endpoints come from sample min/max).
            if (isTRUE(self$options$addtodata) &&
                method %in% c("equal", "quantile", "meansd", "median", "jenks")) {
                notices$dataDrivenLeakage <- private$.noticeBox("INFO",
                    .("Sample-dependent cut points saved to dataset: break points were derived from the full active dataset. If this variable is used in predictive modeling or cross-validation, refit cut points inside each training fold to avoid data leakage."))
            }

            if (self$options$showcode)
                private$.showCode(varname, new_name, method, nbins, manual_breaks, sdmult,
                                  labels_result, exclude_oor, length(x_clean))

            private$.renderNotices(c(
                notices, private$.completionNotice(freq_info$n_valid_obs, n_categories, method)))
        },

        .plot = function(image, ggtheme, theme, ...) {
            # render-route: data - state holds only computed break points and plot metadata (no rows)
            if (is.null(self$options$var) || !self$options$showplot)
                return(FALSE)

            # The break points come from the state .run() stores once every
            # check has passed. A NULL state means .run() rejected the input
            # (or has not run yet); recomputing from self$data/self$options
            # here used to draw the very boundaries the analysis refused.
            state <- image$state
            if (is.null(state) || is.null(state$breaks))
                return(FALSE)
            breaks <- sort(unique(state$breaks))
            if (length(breaks) < 2)
                return(FALSE)

            varname <- state$varname
            if (!(varname %in% names(self$data)))
                return(FALSE)
            x <- jmvcore::toNumeric(self$data[[varname]])
            if (!is.numeric(x))
                return(FALSE)
            # Inf/-Inf are treated as missing in .run(); keep the histogram
            # on the same observations.
            x <- x[is.finite(x)]
            if (length(x) == 0)
                return(FALSE)

            plot_data <- data.frame(x = x)
            x_span <- max(x) - min(x)
            has_oor_tails <- isTRUE(state$exclude_oor) &&
                (min(x) < min(breaks) || max(x) > max(breaks))

            plot_subtitle <- if (has_oor_tails) {
                .fmt(.("Red dashed lines show category boundaries ({method} method; shaded tails outside breaks excluded)"),
                     method = private$.methodTitle(state$method))
            } else {
                .fmt(.("Red dashed lines show category boundaries ({method} method)"),
                     method = private$.methodTitle(state$method))
            }

            # Subnormal ranges (< 1e-300) cause density = count / (n * binwidth)
            # to overflow to Inf and stats::density() / approx() to fail. Fall
            # back cleanly to count histogram without KDE on subnormal scales.
            use_density <- is.finite(x_span) && x_span > 1e-300
            kde_ok <- if (use_density) {
                tryCatch({
                    dd <- stats::density(x)
                    all(is.finite(dd$y)) && max(dd$y) > 0
                }, error = function(e) FALSE)
            } else {
                FALSE
            }

            # Create histogram with break lines
            if (use_density) {
                plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = x)) +
                    ggplot2::geom_histogram(
                        ggplot2::aes(y = ggplot2::after_stat(density)),
                        bins = 30,
                        fill = "#6c757d",
                        color = "white",
                        alpha = 0.7
                    )
                if (kde_ok) {
                    plot <- plot + ggplot2::geom_density(
                        color = "#007bff",
                        linewidth = 1
                    )
                }
                y_lab <- .("Density")
            } else {
                plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = x)) +
                    ggplot2::geom_histogram(
                        bins = 30,
                        fill = "#6c757d",
                        color = "white",
                        alpha = 0.7
                    )
                y_lab <- .("Count")
            }

            # Visually distinguish excluded out-of-range tails when manual
            # exclusion actually excludes observations.
            if (has_oor_tails) {
                if (min(x) < min(breaks)) {
                    plot <- plot + ggplot2::annotate(
                        "rect", xmin = -Inf, xmax = min(breaks),
                        ymin = -Inf, ymax = Inf,
                        fill = "#dc3545", alpha = 0.08
                    )
                }
                if (max(x) > max(breaks)) {
                    plot <- plot + ggplot2::annotate(
                        "rect", xmin = max(breaks), xmax = Inf,
                        ymin = -Inf, ymax = Inf,
                        fill = "#dc3545", alpha = 0.08
                    )
                }
            }

            # Preserve literal braces in variable names (e.g. "Score {0-10}")
            # while keeping a complete translatable sentence with no .() padding.
            plot_title <- sub("{var}", varname, .("Distribution of {var}"), fixed = TRUE)

            plot <- plot +
                ggplot2::geom_vline(
                    xintercept = breaks,
                    color = "#dc3545",
                    linetype = "dashed",
                    linewidth = 0.8
                ) +
                ggplot2::labs(
                    title = plot_title,
                    subtitle = plot_subtitle,
                    x = varname,
                    y = y_lab
                ) +
                ggplot2::scale_y_continuous(
                    expand = ggplot2::expansion(mult = c(0.02, 0.22))
                ) +
                # ggtheme is jamovi's theme-aware ggplot theme; theme_minimal()
                # drew black titles and grey axis text onto the transparent png,
                # which is unreadable on the dark theme.
                ggtheme +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
                    plot.subtitle = ggplot2::element_text(hjust = 0.5)
                )

            # Place break labels above histogram bars (and KDE curve if drawn)
            gb <- ggplot2::ggplot_build(plot)
            y_candidates <- c(0)
            if (use_density) {
                h_vals <- gb$data[[1]]$density
                y_candidates <- c(y_candidates, h_vals[is.finite(h_vals)])
                if (kde_ok && length(gb$data) >= 2L) {
                    k_vals <- gb$data[[2]]$density
                    y_candidates <- c(y_candidates, k_vals[is.finite(k_vals)])
                }
            } else {
                h_vals <- gb$data[[1]]$count
                y_candidates <- c(y_candidates, h_vals[is.finite(h_vals)])
            }
            y_top <- max(y_candidates, na.rm = TRUE) * 1.05
            if (is.finite(y_top) && y_top > 0) {
                break_labels <- data.frame(
                    x = breaks,
                    y = y_top,
                    label = private$.formatBreaks(
                        breaks, x = x, rightclosed = isTRUE(state$rightclosed))
                )

                plot <- plot +
                    ggplot2::geom_text(
                        data = break_labels,
                        ggplot2::aes(x = x, y = y, label = label),
                        color = "#dc3545",
                        size = 3,
                        angle = 45,
                        hjust = 0
                    )
            }

            print(plot)
            TRUE
        }
    )
)
