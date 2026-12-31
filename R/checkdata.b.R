# Enhanced data quality assessment for clinical research
# Provides comprehensive evaluation of data completeness, accuracy, and patterns

checkdataClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "checkdataClass",
    inherit = checkdataBase,
    public = list(
        initialize = function(options, data = NULL, ...) {
            data <- .descriptivesInput(data, options)
            super$initialize(options = options, data = data, ...)
        }
    ),
    private = list(

        # Saved options or non-syntactic column names can reach syntax export
        # unescaped. Keep regenerated R syntax literal and restricted to
        # declared checkdata() arguments.
        .sourcifyOption = function(option) {
            if (!option$name %in% names(formals(checkdata)))
                return("")
            if (identical(option$name, "data"))
                return(if (inherits(option, "Option")) "" else super$.sourcifyOption(option))
            value <- option$value
            if (is.list(value) || !is.atomic(value) || length(value) != 1L || is.na(value))
                return("")
            if (is.character(value)) {
                if (identical(value, option$default))
                    return("")
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            if (identical(option$name, "var"))
                return("")
            if (is.logical(value) || (is.numeric(value) && is.finite(value)))
                return(super$.sourcifyOption(option))
            ""
        },

        # Defense-in-depth option backstop in case an R caller enters .run()
        # after a failed option check (e.g., via run(noThrow = TRUE)).
        .validateOptions = function() {
            v <- self$options$var
            if (!is.null(v) && (!is.character(v) || length(v) != 1L || is.na(v)))
                jmvcore::reject(.("Argument 'var' must be a single variable name"), code = NULL)
            bool_opts <- c(
                "showOutliers", "showDistribution", "showDuplicates",
                "showPatterns", "clinicalValidation", "mcarTest",
                "showSummary", "showAbout", "showCaveats"
            )
            for (nm in bool_opts) {
                val <- self$options[[nm]]
                if (!is.logical(val) || length(val) != 1L || is.na(val))
                    jmvcore::reject(
                        .fmt(.("Argument '{name}' must be either TRUE or FALSE"), name = nm),
                        code = NULL)
            }
            tr <- self$options$outlierTransform
            if (!is.character(tr) || length(tr) != 1L || is.na(tr) ||
                !tr %in% c("none", "log", "sqrt"))
                jmvcore::reject(
                    .("Argument 'outlierTransform' must be one of 'none', 'log', 'sqrt'"),
                    code = NULL)
            rct <- self$options$rareCategoryThreshold
            if (!is.numeric(rct) || length(rct) != 1L || !is.finite(rct) ||
                rct < 0.1 || rct > 20)
                jmvcore::reject(
                    .("Argument 'rareCategoryThreshold' must be a finite number between 0.1 and 20"),
                    code = NULL)
            cvm <- self$options$cvMinMean
            if (!is.numeric(cvm) || length(cvm) != 1L || !is.finite(cvm) ||
                cvm < 0 || cvm > 10)
                jmvcore::reject(
                    .("Argument 'cvMinMean' must be a finite number between 0 and 10"),
                    code = NULL)
        },

        # Track the outlier-detection transform applied in the most recent
        # .populateOutlierAnalysis call, so .run's limitations text can annotate
        # the scale (the helper-local `outlier_analysis` is not visible in .run).
        .outlier_transform = "none",
        .outlier_transform_skipped = NULL,

        # TRUE once outlier detection has actually been computed in the current
        # run. Distinguishes "no value was flagged" from "outlier screening was
        # never run" (option unticked, non-numeric variable, or n < 4). The
        # quality summary and the scoring breakdown must not conflate the two:
        # .populateOutlierAnalysis returns 0 for both.
        .outliers_assessed = FALSE,

        # Set alongside .outliers_assessed by .populateOutlierAnalysis.
        #
        # .outliers_informative_only is TRUE for 4 <= n_complete < 10 (or when
        # fewer than 2 capable methods remain), where
        # .advancedOutlierDetection relaxes consensus to a SINGLE method and
        # labels the result "not statistically robust". Those flags must not feed
        # the quality grade or the outlier-rate warnings: at n = 9 one IQR flag is
        # an 11.1% outlier rate, which cost 20 points on top of the 30-point
        # small-sample penalty and produced a warning telling the user to review
        # each outlier - all from a flag the analysis had itself declared
        # non-robust.
        #
        # .outlier_n_methods is 2 whenever the MAD method is unavailable
        # (n_complete <= 3, or MAD == 0 because half the values are identical),
        # so no message may hard-code "of the 3 methods".
        .outliers_informative_only = FALSE,
        # TRUE when detection ran but no rule could flag anything (n <= 10 with
        # an unusable IQR rule); reported as "not assessed", with its own reason.
        .outliers_no_rule = FALSE,
        # TRUE when the IQR rule was degenerate, so a single capable method is the Z-score.
        .outlier_iqr_degenerate = FALSE,
        .outlier_n_methods = 3,
        .outlier_capable_methods = 3L,

        # Track whether clinical plausibility validation actually matched a rule
        # so Component 4 distinguishes "not assessed" (option off, non-numeric,
        # all-missing, or unrecognized column name) from "checked and 0 failed".
        .clinical_assessed = FALSE,
        .clinical_rule = NULL,
        .clinical_skip_reason = "",

        # Numeric value safe for a jamovi Table cell: finite numbers pass
        # through; NA/NaN/Inf become "" (blank cell; $asDF still reads NA)
        # because jmvcore serializes a double NA as ProtoBuf `d: nan`, which
        # jamovi renders literally as "NaN".
        .cellNum = function(val) {
            if (length(val) != 1L || !is.finite(val)) "" else val
        },

        # Scale-preserving display rounding: keeps fixed decimal places on normal
        # magnitudes while preserving significant digits on sub-1e-3 scales
        # (e.g., ultra-sensitive troponin, allele frequencies, 1e-12 assays).
        .roundDisplay = function(val, digits = 4L) {
            if (length(val) != 1L || !is.finite(val) || val == 0)
                return(val)
            if (abs(val) < 10^(-(digits - 1L))) signif(val, digits) else round(val, digits)
        },

        .fmtNum = function(val, dp = 3L) {
            if (length(val) != 1L || !is.finite(val))
                return("NA")
            if (val != 0 && (abs(val) < 10^(-dp) || abs(val) >= 1e12))
                return(sprintf("%.4g", val))
            sprintf(paste0("%.", dp, "f"), val)
        },

        # Generate interpretation for missing data using UNROUNDED missing_pct
        # and consistent <= boundaries aligned with Component 1 penalties and notices.
        .interpretMissing = function(missing_pct, n_missing = NULL) {
            if ((!is.null(n_missing) && n_missing == 0) ||
                (is.null(n_missing) && missing_pct == 0)) {
                return(.("Excellent - Complete data"))
            } else if (missing_pct <= 5) {
                return(.("Good - Minimal missing data"))
            } else if (missing_pct <= 15) {
                return(.("Acceptable - Some missing data"))
            } else if (missing_pct <= 30) {
                return(.("Concerning - Substantial missing data"))
            } else if (missing_pct <= 50) {
                return(.("Poor - Extensive missing data"))
            } else {
                return(.("Poor - Severe missing data"))
            }
        },

        # Patterns-table label of a categorical or clinical finding key. Each
        # label is one whole translatable string (a translated word inside a
        # translated template would nest two translations).
        .patternLabel = function(key) {
            switch(key,
                imbalance = .("Categorical: Imbalance"),
                moderate_imbalance = .("Categorical: Moderate Imbalance"),
                balanced = .("Categorical: Balanced"),
                rare_categories = .("Categorical: Rare Categories"),
                high_cardinality = .("Categorical: High Cardinality"),
                moderate_cardinality = .("Categorical: Moderate Cardinality"),
                case_inconsistency = .("Categorical: Case Inconsistency"),
                whitespace_issues = .("Categorical: Whitespace Issues"),
                quality_issues = .("Categorical: Quality Issues"),
                negative_age = .("Clinical Validation: Negative Age"),
                extreme_age = .("Clinical Validation: Extreme Age"),
                fractional_age = .("Clinical Validation: Fractional Age"),
                low_weight = .("Clinical Validation: Low Weight"),
                high_weight = .("Clinical Validation: High Weight"),
                implausible_height = .("Clinical Validation: Implausible Height"),
                hemoglobin_range = .("Clinical Validation: Hemoglobin Range"),
                creatinine_range = .("Clinical Validation: Creatinine Range"),
                stringr::str_to_title(gsub("_", " ", key)))
        },

        # Assess skewness interpretation (guards non-finite / constant values)
        .interpretSkewness = function(skewness) {
            if (length(skewness) != 1L || !is.finite(skewness)) {
                return(.("Not defined (constant value)"))
            }
            abs_skew <- abs(skewness)
            if (abs_skew < 0.5) {
                return(.("Approximately symmetric"))
            } else if (abs_skew < 1) {
                return(.("Moderately skewed"))
            } else {
                return(.("Highly skewed"))
            }
        },

        # Moment coefficient of skewness (g1) using consistent population
        # moments. Standardizes deviations by scale before cubing so large finite
        # magnitudes (>= 1e103) cannot overflow double precision, and returns
        # NA_real_ when variance is zero (constant data: 0/0 is undefined).
        .computeSkewness = function(x) {
            n <- length(x)
            if (n < 2L) return(NA_real_)
            max_abs <- max(abs(x))
            if (!is.finite(max_abs) || max_abs == 0) return(NA_real_)
            xs <- if (max_abs > 1e100 || max_abs < 1e-100) x / max_abs else x
            mu <- mean(xs)
            if (!is.finite(mu)) return(NA_real_)
            d <- xs - mu
            scale_d <- max(abs(d))
            if (!is.finite(scale_d) || scale_d == 0) return(NA_real_)
            if (n < 3L) return(0)
            u <- d / scale_d
            m2 <- mean(u^2)
            m3 <- mean(u^3)
            if (!is.finite(m2) || m2 <= 0 || !is.finite(m3)) return(NA_real_)
            m3 / m2^1.5
        },

        # Scale-safe sample SD (n - 1 denominator): rescales centered deviations
        # before squaring so finite values at >= 1e154 do not overflow to Inf and
        # values at <= 1e-160 do not underflow to 0.
        .computeSD = function(x) {
            n <- length(x)
            if (n < 2L) return(NA_real_)
            max_abs <- max(abs(x))
            if (!is.finite(max_abs)) return(NA_real_)
            if (max_abs == 0) return(0)
            xs <- if (max_abs > 1e100 || max_abs < 1e-100) x / max_abs else x
            scale_mult <- if (max_abs > 1e100 || max_abs < 1e-100) max_abs else 1
            mu <- mean(xs)
            if (!is.finite(mu)) return(NA_real_)
            d <- xs - mu
            scale_d <- max(abs(d))
            if (!is.finite(scale_d)) return(NA_real_)
            if (scale_d == 0) return(0)
            u <- d / scale_d
            sd_val <- scale_mult * scale_d * sqrt(sum(u^2) / (n - 1))
            if (is.finite(sd_val)) sd_val else Inf
        },

        # Scale-safe Z-scores: identical to scale(x)[, 1] on normal scales while
        # remaining invariant at extreme finite magnitudes (1e-200 .. 1e200).
        .computeZScores = function(x) {
            n <- length(x)
            if (n < 2L) return(rep(NA_real_, n))
            max_abs <- max(abs(x))
            if (!is.finite(max_abs) || max_abs == 0) return(rep(NA_real_, n))
            xs <- if (max_abs > 1e100 || max_abs < 1e-100) x / max_abs else x
            mu <- mean(xs)
            if (!is.finite(mu)) return(rep(NA_real_, n))
            d <- xs - mu
            scale_d <- max(abs(d))
            if (!is.finite(scale_d) || scale_d == 0) return(rep(NA_real_, n))
            u <- d / scale_d
            su <- sqrt(sum(u^2) / (n - 1))
            if (!is.finite(su) || su <= 0) return(rep(NA_real_, n))
            u / su
        },
        
        # Magnitude label for a point that has ALREADY been flagged as an
        # outlier. The argument is a robust deviation in approximate SD units:
        # the MAD-based modified Z-score where it is available, otherwise the
        # ordinary Z-score.
        #
        # The bin below |score| = 2 must NOT be a magnitude class. An earlier
        # version returned "Not an outlier" there, which was wrong for a row that
        # had reached the outliers table; the fix collapsed the floor into "Mild",
        # which is wrong in the other direction. Below n = 10 consensus is relaxed
        # to a single method, so x = c(1,1,1,1,1,1,2,10) reaches this table twice:
        # MAD is 0 (no modified Z), the IQR fence alone flags the value 2, and its
        # ordinary Z is -0.079. Labelling a point 0.08 SD from the centre "Mild"
        # asserts a magnitude the statistic does not show. The floor now names
        # what was actually measured, and the caller states which statistic was
        # ranked and how many methods fired.
        .outlierSeverity = function(score) {
            abs_s <- abs(score)
            if (!is.finite(abs_s)) {
                return(.("Undetermined"))
            } else if (abs_s > 4) {
                return(.("Extreme"))
            } else if (abs_s > 3.5) {
                return(.("Very High"))
            } else if (abs_s > 3) {
                return(.("High"))
            } else if (abs_s > 2.5) {
                return(.("Moderate"))
            } else if (abs_s > 2) {
                return(.("Mild"))
            } else {
                return(.("Below magnitude thresholds"))
            }
        },

        # Split a column name into lower-case word tokens, honouring separators
        # (space, underscore, dot, dash, digits) AND camelCase boundaries, so
        # "AgeAtDiagnosis", "age_years" and "Age (years)" all yield the token
        # "age" while "TStage" and "Percentage" do not.
        .nameTokens = function(var_name) {
            if (length(var_name) != 1 || is.na(var_name))
                return(character(0))
            # Normalize Unicode micro sign (U+00B5) and Greek small mu (U+03BC)
            # to ASCII 'u' before splitting so SI unit headers such as
            # "Creatinine (<U+00B5>mol/L)" and "WBC (<U+00B5>L)" yield "umol" and "ul".
            s <- gsub("[\u00b5\u03bc]", "u", var_name)
            # Split compound numerator+volume unit abbreviations (e.g. gdL, mgdL, gL,
            # umolL) and preserve metric litre abbreviations (dL, mL, uL, fL, pL) as
            # single tokens before camelCase splitting so "Hemoglobin_gdL" yields "dl",
            # not "gd","l".
            s <- gsub("(?<![A-Za-z])(m?g|u?mol|mmol|mEq|IU|U)([dmufpn]?)L(?![A-Za-z])", "\\1 \\2l", s, perl = TRUE)
            s <- gsub("(?<![A-Za-z])([dmufpn])L(?![A-Za-z])", "\\1l", s, perl = TRUE)
            s <- gsub("([a-z0-9])([A-Z])", "\\1 \\2", s)
            s <- gsub("([A-Z]+)([A-Z][a-z])", "\\1 \\2", s)
            tokens <- strsplit(tolower(s), "[^a-z0-9]+")[[1]]
            tokens[nzchar(tokens)]
        },

        # TRUE when any whole word of the column name is one of `words`.
        #
        # The two name-matching policies in this file were wrong in opposite
        # directions. The clinical checks matched unanchored substrings:
        # grepl("creatinine|cr", name) fires on Necrosis, NecrosisPercent,
        # Cribriform, Crush, Screening and Description, so a NecrosisPercent
        # column holding 0-100 was reported as "Creatinine outside 30-1000
        # umol/L" - a false flag that also cost up to 20 points of the headline
        # quality grade. grepl("age", name) fires on TStage and Percentage, and
        # grepl("hemoglobin|hgb|hb", name) on HBsAg and HBV. .validateData used
        # the opposite extreme, an exact all-lowercase match that never fired on
        # a real column name ("Age"). Whole-word, case-insensitive matching is
        # now the single policy both paths share, so they cannot drift again.
        .nameMatches = function(var_name, words, disqualifiers = NULL) {
            if (length(var_name) != 1 || is.na(var_name))
                return(FALSE)
            # Whole-name form with separators removed, so a name that
            # camelCase-splits into fragments ("SCr" -> "s", "cr") still matches
            # its own compact form ("scr"). This is still a whole-NAME match and
            # never a substring match, so "NecrosisPercent" cannot reach
            # "creatinine" and "TStage" cannot reach "age".
            compact <- tolower(gsub("[^A-Za-z0-9]", "", var_name))
            tokens <- private$.nameTokens(var_name)
            disq <- if (is.null(disqualifiers)) private$.commonDisqualifiers else disqualifiers
            if (any(tokens %in% disq) || compact %in% disq)
                return(FALSE)
            if (any(tokens %in% words))
                return(TRUE)
            isTRUE(compact %in% words)
        },

        # Disqualifiers shared across all name-matched rules: derived / relative
        # quantities never carry the raw measurement's units or bounds.
        .commonDisqualifiers = c(
            "ratio", "percent", "pct", "index", "score", "change", "delta",
            "diff", "difference", "loss", "lost", "gain", "gained", "zscore",
            "sd", "se", "log", "ln", "sqrt"
        ),

        # Rule-specific disqualifiers so unit tokens valid for one analyte
        # ("g" in "Hemoglobin (g/dL)", "mg" in "Creatinine (mg/dL)", "biopsy" in
        # "Age_at_biopsy") do not silently disable other rules.
        .ruleDisqualifiers = list(
            age = c(
                "gestational", "block", "slide", "archive",
                "storage", "passage", "specimen", "organ"
            ),
            weight = c(
                "birth", "fetal", "foetal", "placenta", "prostate", "tumor",
                "tumour", "specimen", "organ", "spleen", "liver", "kidney",
                "heart", "brain", "thyroid", "uterus", "ovary", "lung", "lymph",
                "biopsy", "pancreas", "adrenal", "testis", "breast", "colon",
                "stomach", "parathyroid", "thymus", "fetus", "mass", "resection",
                "node", "tissue", "sample", "survey", "case", "ipw", "freq",
                "frequency", "inverse"
            ),
            height = c(
                "birth", "fetal", "foetal", "specimen", "tumor", "tumour",
                "biopsy"
            ),
            hemoglobin = c(
                "a1c", "hba1c", "f", "s", "a2", "c", "d", "e", "hbf", "hbs",
                "hba2", "hbc", "hbd", "hbe", "fetal", "foetal", "variant",
                "electrophoresis"
            ),
            creatinine = c(
                "clearance", "egfr", "gfr", "urine", "urinary", "ucr", "spot",
                "24h"
            )
        ),
        
        # Enhanced data validation with comprehensive error checking
        .validateData = function(variable, var_name) {
            validation_results <- list(
                is_valid = TRUE,
                error_messages = character(),
                warnings = character(),
                recommendations = character()
            )
            
            # Check for completely empty variable. This also covers an empty
            # dataset and a row filter that excludes every case: self$data[[var]]
            # then has length 0. It is the single error exit of the analysis -
            # .run() no longer carries its own nrow(self$data) == 0 test, whose
            # earlier return used to make this branch unreachable.
            if (length(variable) == 0) {
                validation_results$is_valid <- FALSE
                validation_results$error_messages <- c(validation_results$error_messages,
                    .fmt(.("Variable '{var}' contains no observations, so no quality assessment can be computed. This happens when the dataset has no rows, or when a row filter excludes every case. Load data or relax the filter, then re-run."),
                         var = var_name))
                return(validation_results)
            }

            # Infinite values are counted and replaced with NA BEFORE all-missing,
            # single-value, and small-sample checks so validation warnings agree
            # with downstream summaries.
            check_var <- variable
            if (is.numeric(check_var)) {
                n_infinite <- sum(is.infinite(check_var))
                if (n_infinite > 0) {
                    validation_results$warnings <- c(validation_results$warnings,
                        .fmt(.("{n} infinite values (Inf or -Inf) detected in numeric data; they are treated as missing in every summary"),
                             n = n_infinite))
                    validation_results$recommendations <- c(validation_results$recommendations,
                        .("Review data processing procedures for infinite value generation"))
                    check_var[is.infinite(check_var)] <- NA
                }
            }
            
            # Check for all missing data
            if (all(is.na(check_var))) {
                validation_results$warnings <- c(validation_results$warnings,
                    .fmt(.("Variable {var} contains only missing values"), var = var_name))
                validation_results$recommendations <- c(validation_results$recommendations,
                    .("Consider investigating data collection procedures"))
            }
            
            # Check for single value (no variability)
            if (length(unique(stats::na.omit(check_var))) == 1) {
                validation_results$warnings <- c(validation_results$warnings,
                    .fmt(.("Variable {var} contains only one unique value"), var = var_name))
                validation_results$recommendations <- c(validation_results$recommendations,
                    .("Verify if constant value reflects true data structure"))
            }
            
            # Check for very small sample size
            complete_n <- sum(!is.na(check_var))
            if (complete_n < 10) {
                validation_results$warnings <- c(validation_results$warnings,
                    .fmt(.("Small sample size (n = {n}) may limit reliability"), n = complete_n))
                validation_results$recommendations <- c(validation_results$recommendations,
                    .("Consider collecting additional data or interpreting results cautiously"))
            }
            
            # These general warnings already have scored components and notices.
            covered <- length(validation_results$warnings)

            # Numeric-specific validations
            if (is.numeric(check_var)) {
                clean_var <- check_var[!is.na(check_var)]
                
                # Check for extreme range (possible data entry errors) using
                # scale-safe IQR ratio so zero-centered variables (change scores,
                # Z-scores, logFC) do not false-alarm and +-1e308 cannot error.
                if (length(clean_var) > 1) {
                    data_range <- max(clean_var) - min(clean_var)
                    iqr_val <- stats::IQR(clean_var)
                    mean_val <- mean(clean_var)
                    is_extreme_range <- if (is.finite(iqr_val) && iqr_val > 0) {
                        is.finite(data_range) && data_range > 100 * iqr_val
                    } else {
                        is.finite(data_range) && is.finite(mean_val) &&
                            abs(mean_val) >= 1e-6 && data_range > 1000 * abs(mean_val)
                    }
                    if (is_extreme_range) {
                        validation_results$warnings <- c(validation_results$warnings,
                            .("Extremely wide data range detected - possible data entry errors"))
                        validation_results$recommendations <- c(validation_results$recommendations,
                            .("Verify extreme values for data entry accuracy"))
                    }
                }
                
                # Check for negative values in contexts where they shouldn't exist
                if (any(clean_var < 0) &&
                    private$.nameMatches(var_name, c("age", "weight", "height", "time", "duration", "count"))) {
                    validation_results$warnings <- c(validation_results$warnings,
                        .fmt(.("Negative values detected in {var} which should typically be positive"), var = var_name))
                    validation_results$recommendations <- c(validation_results$recommendations,
                        .("Review negative values for biological/clinical plausibility"))
                }
            }
            
            # Categorical-specific validations
            if (is.factor(check_var) || is.character(check_var)) {
                clean_var <- check_var[!is.na(check_var)]
                
                # Check for high cardinality (may indicate ID variables)
                unique_count <- length(unique(clean_var))
                if (length(clean_var) > 0 && unique_count > 0.8 * length(clean_var)) {
                    validation_results$warnings <- c(validation_results$warnings,
                        .("Very high cardinality - variable may be identifier rather than categorical"))
                    validation_results$recommendations <- c(validation_results$recommendations,
                        .("Verify if variable should be treated as categorical for analysis"))
                }
                
                # Check for inconsistent category encoding on BOTH factors
                # (jamovi's nominal/ordinal delivery class) and character vectors.
                if (length(clean_var) > 0) {
                    unique_vals <- unique(as.character(clean_var))
                    if (any(grepl("^(male|female)$", unique_vals, ignore.case = TRUE)) &&
                        any(grepl("^(m|f)$", unique_vals, ignore.case = TRUE))) {
                        validation_results$warnings <- c(validation_results$warnings,
                            .("Inconsistent category encoding detected (e.g., 'Male' vs 'M')"))
                        validation_results$recommendations <- c(validation_results$recommendations,
                            .("Standardize category labels before analysis"))
                    }
                }
            }
            
            validation_results$additional <- utils::tail(
                validation_results$warnings, length(validation_results$warnings) - covered)
            return(validation_results)
        },
        
        # Advanced outlier detection with multiple methods
        # IMPROVED: Now supports transformation and shows per-method flags
        .advancedOutlierDetection = function(variable) {
            clean_var <- variable[!is.na(variable)]
            original_var <- clean_var  # Keep original for reporting

            # Small sample handling: at n <= 3 all three methods have zero
            # mathematical power (Shiffler max|z| = 1.155 < 3, Type 7 IQR
            # fences always enclose [x_(1), x_(3)], MAD requires n > 3).
            is_small_sample <- length(clean_var) < 10
            if (length(clean_var) < 4) {
                return(list(
                    outlier_indices = integer(),
                    methods_used = character(),
                    warning = .("Insufficient data (n < 4) for any outlier detection"),
                    all_methods = list(),
                    is_small_sample = TRUE,
                    is_informative_only = FALSE
                ))
            }

            # Apply transformation if requested (for right-skewed distributions).
            #
            # A requested transform that cannot be applied MUST leave
            # transform_applied as the literal "none". Three downstream consumers
            # test `transform_applied != "none"`, so the previous sentence-valued
            # "none (negative values present)" sent all three down the
            # transform-was-applied path and produced text such as
            # "High (2/3 methods on none (negative values present) scale)" and a
            # Method Summary row whose Threshold cell held that sentence. The
            # reason now travels separately and is shown once, as a table note.
            # The log guard is `> 0`, so a zero blocks it too - the old wording
            # claimed negative values in percentages and counts that had none.
            transform_type <- self$options$outlierTransform
            transform_applied <- "none"
            transform_skipped <- NULL
            if (transform_type == "log") {
                if (all(clean_var > 0)) {
                    clean_var <- log(clean_var)
                    transform_applied <- "log"
                } else {
                    # The square root is only an alternative when the log was
                    # blocked by zeros ALONE: the sqrt branch below requires
                    # all(clean_var >= 0), so with a negative value present it is
                    # skipped for exactly the same data and following the advice
                    # would earn a second "not applied" note.
                    log_alternative <- if (any(clean_var < 0)) {
                        .("Negative values are present, so the square-root transform is unavailable for this variable as well; add a constant offset before the analysis if a transform is needed.")
                    } else {
                        .("Add a constant offset before the analysis, or choose the square-root transform, if a transform is needed.")
                    }
                    transform_skipped <- paste(
                        .fmt(.("Log transform requested but not applied: {nbad} of {ntotal} complete values are zero or negative, where the logarithm is undefined. Outlier detection ran on the raw values instead."),
                             nbad = sum(clean_var <= 0), ntotal = length(clean_var)),
                        log_alternative)
                }
            } else if (transform_type == "sqrt") {
                if (all(clean_var >= 0)) {
                    clean_var <- sqrt(clean_var)
                    transform_applied <- "sqrt"
                } else {
                    transform_skipped <- .fmt(
                        .("Square root transform requested but not applied: {nbad} of {ntotal} complete values are negative, where the square root is undefined. Outlier detection ran on the raw values instead."),
                        nbad = sum(clean_var < 0), ntotal = length(clean_var))
                }
            }

            outlier_results <- list()

            # Method 1: Z-score (standard approach, sensitive to outliers themselves).
            # By Shiffler's theorem (1988), max |z| <= (n-1)/sqrt(n) <= 2.846 < 3
            # for all n <= 10, so |z| > 3 is mathematically unreachable below n = 11.
            zscore_reachable <- length(clean_var) >= 11L
            z_scores <- private$.computeZScores(clean_var)
            z_outliers <- which(is.finite(z_scores) & abs(z_scores) > 3)
            outlier_results$zscore <- list(
                indices = z_outliers,
                values = original_var[z_outliers],
                scores = z_scores[z_outliers],
                transformed_scores = z_scores[z_outliers],  # Same as scores for reporting
                reachable = zscore_reachable,
                method_note = if (zscore_reachable) {
                    .("Assumes normal distribution; inflated by outliers themselves")
                } else {
                    .("Unreachable at n<=10: Shiffler bound max |z| = (n-1)/sqrt(n) <= 2.846 < 3")
                }
            )

            # Method 2: IQR method (robust to skewness and outliers)
            Q1 <- stats::quantile(clean_var, 0.25)
            Q3 <- stats::quantile(clean_var, 0.75)
            IQR_val <- Q3 - Q1
            iqr_outliers <- which(.outsideIqrFences(clean_var, 1.5, c(Q1, Q3)))
            tied_share <- max(tabulate(match(clean_var, unique(clean_var)))) / length(clean_var)
            outlier_results$iqr <- list(
                indices = iqr_outliers,
                values = original_var[iqr_outliers],
                bounds = c(Q1 - 1.5 * IQR_val, Q3 + 1.5 * IQR_val),
                # Q1 = Q3 on a non-constant variable: both fences equal that
                # quartile and every differing value lies outside them, so the
                # IQR count is only the number of non-modal values. It is not
                # reported, and a value that only this rule flags is never
                # listed. MAD is then 0 as well: at n >= 11 the consensus needs
                # Z-score and IQR to agree and so reduces to the Z-score rule;
                # at n <= 10 no rule has a usable scale and nothing is flagged.
                # The same holds when more than two thirds of the values are
                # tied with IQR > 0: the fences lie close to the tied value and
                # flag a large share of the rest (the rule outlierdetection uses).
                degenerate = (unname(IQR_val == 0) || tied_share > 2 / 3) && length(unique(clean_var)) > 1,
                zero_iqr = unname(IQR_val == 0),
                method_note = "Robust to non-normality"
            )

            # Method 3: Modified Z-score (MAD-based, most robust)
            modified_z_all <- NULL
            if (length(clean_var) > 3) {
                # Iglewicz & Hoaglin (1993) modified Z-score, as in the NIST
                # e-Handbook 1.3.5.17:  M_i = 0.6745 (x_i - median) / MAD_raw,
                # where MAD_raw = median(|x_i - median|).
                #
                # The scale correction must be applied ONCE. R's mad() already
                # multiplies by constant = 1.4826 to make MAD a consistent
                # estimator of sigma, and 0.6745 = 1/1.4826, so the previous
                # `0.6745 * (x - median) / mad(x, constant = 1.4826)` divided by
                # the factor twice. Every modified Z came out 1.4826x too small,
                # which turned the >3.5 cut-off into an effective >5.19 and made
                # the method labelled "most robust" the least sensitive of the
                # three. Measured on 100 lab values plus 3 contaminants sitting
                # 3.5 SD out, over 300 replicates: the correct formula flags
                # 325/900 contaminants, the old one flagged 0/900, and 88 were
                # lost from the consensus outlier table entirely.
                mad_val <- stats::mad(clean_var, constant = 1.4826)  # consistent estimate of sigma
                if (is.finite(mad_val) && mad_val > 0) {
                    modified_z <- (clean_var - stats::median(clean_var)) / mad_val
                    modified_z_all <- modified_z  # full vector, for severity ranking
                    mad_outliers <- which(abs(modified_z) > 3.5)
                    outlier_results$mad <- list(
                        indices = mad_outliers,
                        values = original_var[mad_outliers],
                        scores = modified_z[mad_outliers],
                        transformed_scores = modified_z[mad_outliers],  # Same for reporting
                        method_note = .("Most robust to outliers and skewness")
                    )
                } else {
                    outlier_results$mad <- NULL
                }
            }

            # Create detection matrix for each data point
            n_methods <- if (is.null(outlier_results$mad)) 2 else 3
            # A degenerate IQR rule (Q1 = Q3, or more than two thirds tied) flags
            # every non-modal value, so it is not a capable method and its flags
            # never enter a count: otherwise a 0/1 indicator with few events is
            # "flagged by 2 of 2 methods" (Z-score plus a rule that flags every 1).
            iqr_capable <- !outlier_results$iqr$degenerate
            capable_methods <- (if (zscore_reachable) 1L else 0L) +
                (if (iqr_capable) 1L else 0L) +
                (if (is.null(outlier_results$mad)) 0L else 1L)
            detection_matrix <- matrix(FALSE, nrow = length(clean_var), ncol = 3,
                                      dimnames = list(NULL, c("zscore", "iqr", "mad")))
            detection_matrix[outlier_results$zscore$indices, "zscore"] <- TRUE
            if (iqr_capable)
                detection_matrix[outlier_results$iqr$indices, "iqr"] <- TRUE
            if (!is.null(outlier_results$mad)) {
                detection_matrix[outlier_results$mad$indices, "mad"] <- TRUE
            }

            # Count detections per point
            detection_count <- rowSums(detection_matrix)
            # Single-method (informative-only) flags never rest on a degenerate IQR rule.
            single_count <- if (outlier_results$iqr$degenerate) detection_count - detection_matrix[, "iqr"] else detection_count

            # For small samples (4-9), or at n = 10 with MAD = 0 where Z-score is
            # mathematically unreachable (leaving only 1 capable method), relax to
            # informative-only single-method flags rather than silently failing
            # consensus.
            if (is_small_sample) {
                consensus_outliers <- which(single_count >= 1)
                is_informative_only <- TRUE
                consensus_note <- .("Informative only (n<10): Single-method flags shown, not statistically robust")
            } else if (capable_methods < 2L) {
                consensus_outliers <- which(single_count >= 1)
                is_informative_only <- TRUE
                consensus_note <- if (iqr_capable) {
                    .("Informative only (<2 capable methods: Z-score unreachable at n<=10 and MAD is zero)")
                } else {
                    .("Informative only (<2 capable methods: the IQR rule is not usable here and MAD is zero)")
                }
            } else {
                # Standard consensus: require >=2 methods
                consensus_outliers <- which(detection_count >= 2)
                is_informative_only <- FALSE
                consensus_note <- .("Consensus outliers (>=2 methods)")
            }

            # Store transformed z-scores for severity assessment
            transformed_z_scores <- z_scores  # On transformed scale

            return(list(
                outlier_indices = consensus_outliers,
                detection_count = detection_count[consensus_outliers],
                detection_matrix = detection_matrix[consensus_outliers, , drop = FALSE],
                all_methods = outlier_results,
                methods_used = c("Z-score", "IQR", if(!is.null(outlier_results$mad)) "Modified Z-score (MAD)"),
                transform_applied = transform_applied,
                transform_skipped = transform_skipped,
                modified_z_scores = modified_z_all,  # NULL when MAD unavailable
                original_n = length(original_var),
                n_methods = n_methods,
                capable_methods = capable_methods,
                transformed_z_scores = transformed_z_scores,  # For severity on correct scale
                original_values = original_var,  # For display
                is_small_sample = is_small_sample,
                is_informative_only = is_informative_only,
                consensus_note = consensus_note
            ))
        },
        
        # Exact discrete two-sided Wald-Wolfowitz runs p-value (Swed & Eisenhart 1943)
        .runsExactPvalue = function(n1, n2, n_runs) {
            r_min <- 2L
            r_max <- min(2L * min(n1, n2) + 1L, n1 + n2)
            r_vals <- r_min:r_max
            l_denom <- lchoose(n1 + n2, n1)
            probs <- vapply(r_vals, function(r) {
                if (r %% 2L == 0L) {
                    k <- r / 2L
                    exp(log(2) + lchoose(n1 - 1L, k - 1L) + lchoose(n2 - 1L, k - 1L) - l_denom)
                } else {
                    k <- (r - 1L) / 2L
                    p1 <- if (k <= n1 - 1L && k - 1L <= n2 - 1L)
                        exp(lchoose(n1 - 1L, k) + lchoose(n2 - 1L, k - 1L) - l_denom) else 0
                    p2 <- if (k - 1L <= n1 - 1L && k <= n2 - 1L)
                        exp(lchoose(n1 - 1L, k - 1L) + lchoose(n2 - 1L, k) - l_denom) else 0
                    p1 + p2
                }
            }, numeric(1))
            expected_runs <- 2 * n1 * n2 / (n1 + n2) + 1
            obs_dist <- abs(n_runs - expected_runs)
            min(1, sum(probs[abs(r_vals - expected_runs) >= obs_dist - 1e-12]))
        },

        .mcarExplanation = function() {
            .("MCAR: Little's MCAR test is multivariate and cannot be computed from a single variable. Runs and dropout checks describe the position of missing values in row order. To request the test, open Multi-Variable Visual Quality, select at least two varying numeric variables and enable Missing value analysis. The report explains when the test cannot be run.")
        },

        # Enhanced missing data pattern analysis
        # IMPROVED: Uses exact discrete runs p-value at small n, p<0.001 formatting,
        # and exact hypergeometric dropout testing alongside the Wilson 95% CI.
        .analyzeMissingPatterns = function(variable, data_context = NULL) {
            missing_indices <- which(is.na(variable))
            complete_indices <- which(!is.na(variable))
            n_total <- length(variable)
            n_missing <- length(missing_indices)
            n_complete <- length(complete_indices)
            missing_pct <- 100 * n_missing / n_total

            patterns <- list()

            if (isTRUE(self$options$mcarTest)) {
                patterns$mcar_not_applicable <- private$.mcarExplanation()
            }

            # Pattern 1: HEURISTIC runs test for row-order randomness
            if (n_missing > 0 && n_complete > 0) {
                if (n_missing >= 5 && n_complete >= 5) {
                    missing_binary <- is.na(variable)
                    runs <- rle(missing_binary)
                    n_runs <- length(runs$lengths)

                    # Expected runs under randomness
                    expected_runs <- 2 * n_missing * n_complete / n_total + 1

                    # Exact Swed & Eisenhart (1943) discrete p-value at small n
                    # (avoids Type I error inflation to 7.9% at n_miss=5, n_comp=5);
                    # Wald-Wolfowitz asymptotic normal approximation for larger counts.
                    use_exact_runs <- min(n_missing, n_complete) <= 20L
                    if (use_exact_runs) {
                        p_runs <- private$.runsExactPvalue(n_missing, n_complete, n_runs)
                    } else {
                        runs_var <- (2 * n_missing * n_complete * (2 * n_missing * n_complete - n_total)) /
                                     (n_total^2 * (n_total - 1))
                        runs_se <- sqrt(max(runs_var, 0))
                        z_runs <- if (runs_se > 0) (n_runs - expected_runs) / runs_se else 0
                        p_runs <- 2 * stats::pnorm(-abs(z_runs))
                    }
                    p_runs_txt <- if (p_runs < 0.001) "<0.001" else sprintf("=%.3f", p_runs)

                    if (p_runs < 0.05) {
                        if (n_runs < expected_runs) {
                            patterns$clustering <- if (use_exact_runs) {
                                .fmt(
                                    .("Heuristic: Missing data appears clustered (exact runs test p{p}, {runs} vs {expected} expected; assumes chronological row order) - possible systematic cause"),
                                    p = p_runs_txt, runs = n_runs, expected = sprintf("%.1f", expected_runs))
                            } else {
                                .fmt(
                                    .("Heuristic: Missing data appears clustered (runs test p{p}, {runs} vs {expected} expected; assumes chronological row order) - possible systematic cause"),
                                    p = p_runs_txt, runs = n_runs, expected = sprintf("%.1f", expected_runs))
                            }
                        } else {
                            patterns$alternating <- if (use_exact_runs) {
                                .fmt(
                                    .("Heuristic: Missing data alternates (exact runs test p{p}, {runs} vs {expected} expected; assumes chronological row order) - check data collection pattern"),
                                    p = p_runs_txt, runs = n_runs, expected = sprintf("%.1f", expected_runs))
                            } else {
                                .fmt(
                                    .("Heuristic: Missing data alternates (runs test p{p}, {runs} vs {expected} expected; assumes chronological row order) - check data collection pattern"),
                                    p = p_runs_txt, runs = n_runs, expected = sprintf("%.1f", expected_runs))
                            }
                        }
                    } else {
                        patterns$random <- if (use_exact_runs) {
                            .fmt(
                                .("Heuristic: Missing pattern consistent with randomness (exact runs test p{p}; assumes chronological row order)"),
                                p = p_runs_txt)
                        } else {
                            .fmt(
                                .("Heuristic: Missing pattern consistent with randomness (runs test p{p}; assumes chronological row order)"),
                                p = p_runs_txt)
                        }
                    }
                } else {
                    patterns$insufficient <- .fmt(
                        .("Heuristic: Insufficient data (n_miss={nmiss}, n_complete={ncomp}) for runs test (need >=5 each)"),
                        nmiss = n_missing, ncomp = n_complete)
                }
            }

            # Pattern 2: HEURISTIC monotone missing (dropout pattern)
            # Require at least 3 missing values and > 10% overall missingness so
            # single missing cells in tiny datasets do not spuriously trigger
            # dropout flags. Decision rests strictly on the exact one-sided
            # hypergeometric test (sampling without replacement from N rows);
            # the 95% Wilson CI is reported for the last-quarter missingness
            # rate (k / q, always valid on [0, 1] without finite-population
            # ceiling violations) alongside the earlier-rows missingness rate.
            if (n_missing >= 3L && n_missing > n_total * 0.1) {
                last_quarter_start <- round(n_total * 0.75)
                q_rows <- n_total - last_quarter_start
                early_rows <- last_quarter_start
                missing_in_last_quarter <- sum(missing_indices > last_quarter_start)
                missing_in_early <- n_missing - missing_in_last_quarter
                dropout_prop <- missing_in_last_quarter / n_missing
                null_prop <- q_rows / n_total

                if (q_rows > 0L && early_rows > 0L && null_prop > 0 && null_prop < 1) {
                    lq_rate <- missing_in_last_quarter / q_rows
                    early_rate <- missing_in_early / early_rows
                    z <- stats::qnorm(0.975)
                    denom <- 1 + z^2 / q_rows
                    center <- (lq_rate + z^2 / (2 * q_rows)) / denom
                    margin <- z * sqrt(lq_rate * (1 - lq_rate) / q_rows + z^2 / (4 * q_rows^2)) / denom
                    ci_low <- max(0, center - margin)
                    ci_high <- min(1, center + margin)
                    p_hyper <- stats::phyper(missing_in_last_quarter - 1L, q_rows, early_rows,
                                             n_missing, lower.tail = FALSE)
                    p_hyper_txt <- if (p_hyper < 0.001) "<0.001" else sprintf("=%.3f", p_hyper)

                    if (dropout_prop > null_prop && p_hyper < 0.05) {
                        patterns$dropout <- .fmt(
                            .("Heuristic: Likely dropout pattern ({pct}% of missing values fall in the last quarter of rows; last-quarter missing rate {lq}%, 95% CI: {lo}%-{hi}%, vs {early}% in earlier rows; {expected}% share expected if unrelated to row position; one-sided exact hypergeometric p{ph}; assumes chronological row order)"),
                            pct = sprintf("%.1f", dropout_prop * 100),
                            lq = sprintf("%.1f", lq_rate * 100),
                            lo = sprintf("%.1f", ci_low * 100),
                            hi = sprintf("%.1f", ci_high * 100),
                            early = sprintf("%.1f", early_rate * 100),
                            expected = sprintf("%.1f", null_prop * 100),
                            ph = p_hyper_txt)
                    } else if (dropout_prop > 1.5 * null_prop) {
                        patterns$possible_dropout <- .fmt(
                            .("Heuristic: Possible dropout pattern ({pct}% of missing values fall in the last quarter of rows; last-quarter missing rate {lq}%, 95% CI: {lo}%-{hi}%, vs {early}% in earlier rows; {expected}% share expected if unrelated to row position; one-sided exact hypergeometric p{ph}, not statistically significant at alpha = 0.05; assumes chronological row order)"),
                            pct = sprintf("%.1f", dropout_prop * 100),
                            lq = sprintf("%.1f", lq_rate * 100),
                            lo = sprintf("%.1f", ci_low * 100),
                            hi = sprintf("%.1f", ci_high * 100),
                            early = sprintf("%.1f", early_rate * 100),
                            expected = sprintf("%.1f", null_prop * 100),
                            ph = p_hyper_txt)
                    }
                }
            }

            # Pattern 3: Missing data percentage thresholds aligned with
            # missingVals, notices, and Component 1 penalties (>15%, >30%, >50%).
            if (missing_pct > 50) {
                patterns$severe <- .fmt(
                    .("Severe missing data ({pct}%) - major quality concern; analysis may be biased"),
                    pct = .descriptivesPct(missing_pct, trim = FALSE))
            } else if (missing_pct > 30) {
                patterns$extensive <- .fmt(
                    .("Extensive missing data ({pct}%) - investigate missing data mechanisms (MCAR/MAR/MNAR) and plan imputation"),
                    pct = .descriptivesPct(missing_pct, trim = FALSE))
            } else if (missing_pct > 15) {
                patterns$substantial <- .fmt(
                    .("Substantial missing data ({pct}%) - investigate MCAR/MAR/MNAR mechanisms"),
                    pct = .descriptivesPct(missing_pct, trim = FALSE))
            }

            return(patterns)
        },
        
        # Enhanced categorical data analysis
        .analyzeCategoricalQuality = function(variable) {
            if (!is.factor(variable) && !is.character(variable)) {
                return(NULL)
            }
            
            clean_var <- variable[!is.na(variable)]
            if (length(clean_var) == 0) {
                return(list(quality_issues = .("All values missing")))
            }
            
            category_analysis <- list()
            
            # Category frequency analysis. Drop zero-count entries so unused
            # factor levels do not force a false "severe imbalance" (min_freq=0)
            # or get listed as rare categories.
            freq_table <- table(clean_var)
            freq_table <- freq_table[freq_table > 0]
            n_categories <- length(freq_table)
            n_total <- length(clean_var)
            
            # Category balance assessment
            if (n_categories > 1) {
                # Same statistic and bands as the Distribution table's Category
                # Balance Index (normalized Shannon entropy), so the two outputs
                # cannot give opposite verdicts for one variable. A single small
                # category is the rare-category rule's job, not this one's.
                props <- as.numeric(freq_table) / n_total
                balance_index <- -sum(props * log(props, base = 2)) / log(n_categories, base = 2)

                if (balance_index <= 0.6) {
                    category_analysis$imbalance <- .("Severe category imbalance detected")
                } else if (balance_index <= 0.8) {
                    category_analysis$moderate_imbalance <- .("Moderate category imbalance")
                } else {
                    category_analysis$balanced <- .("Categories reasonably balanced")
                }
                
                # Rare category detection, on the same exact percentage rule the
                # Distribution table uses (integer-scaled with 1e-9 guard so
                # IEEE 754 binary64 products like (7/100)*100 > 7 do not false-flag).
                rare_threshold_pct <- self$options$rareCategoryThreshold
                rare_categories <- names(freq_table)[100 * as.numeric(freq_table) < rare_threshold_pct * n_total - 1e-9]
                if (length(rare_categories) > 5L) {
                    # An identifier column makes every level "rare"; name five.
                    category_analysis$rare_categories <- .fmt(
                        .("Rare categories below {pct}% of complete cases ({n} categories; first 5 shown): {cats}"),
                        pct = sprintf("%.1f", rare_threshold_pct), n = length(rare_categories),
                        cats = paste(rare_categories[1:5], collapse = ", "))
                } else if (length(rare_categories) > 0) {
                    category_analysis$rare_categories <- .fmt(
                        .("Rare categories below {pct}% of complete cases: {cats}"),
                        pct = sprintf("%.1f", rare_threshold_pct), cats = paste(rare_categories, collapse = ", "))
                }
            }
            
            # High cardinality check
            cardinality_ratio <- n_categories / n_total
            if (cardinality_ratio > 0.8) {
                category_analysis$high_cardinality <- .("Very high cardinality - may be identifier variable")
            } else if (cardinality_ratio > 0.5) {
                category_analysis$moderate_cardinality <- .("High cardinality - verify categorical nature")
            }
            
            # Category naming consistency (for both factor and character variables;
            # jamovi delivers nominal and ordinal text columns as factors).
            if (is.factor(variable) || is.character(variable)) {
                unique_vals <- unique(as.character(clean_var))
                
                # Check for case inconsistencies
                lower_vals <- tolower(unique_vals)
                if (length(unique(lower_vals)) < length(unique_vals)) {
                    category_analysis$case_inconsistency <- .("Case inconsistencies detected in categories")
                }
                
                # Check for leading/trailing spaces
                trimmed_vals <- trimws(unique_vals)
                if (any(trimmed_vals != unique_vals)) {
                    category_analysis$whitespace_issues <- .("Leading/trailing spaces detected in categories")
                }
            }
            
            return(category_analysis)
        },
        
        # Clinical context validation
        # Units are inferred from explicit unit tokens when present or from the
        # sample median: kg, cm or m, SI or conventional lab units.
        .clinicalContextValidation = function(variable, var_name) {
            private$.clinical_assessed <- FALSE
            private$.clinical_rule <- NULL
            private$.clinical_skip_reason <- ""

            if (!is.numeric(variable)) {
                private$.clinical_skip_reason <- "not_numeric"
                return(NULL)
            }

            # Check if clinical validation is enabled
            if (!self$options$clinicalValidation) {
                private$.clinical_skip_reason <- "option_off"
                return(NULL)
            }

            clean_var <- variable[!is.na(variable)]
            if (length(clean_var) == 0) {
                private$.clinical_skip_reason <- "no_complete"
                return(NULL)
            }

            clinical_issues <- list()
            matched_rules <- character()
            tokens <- private$.nameTokens(var_name)
            # Normalize common long forms and compact lab labels before deciding
            # whether the median may be used. The measurements stay unchanged.
            tokens <- sub("^met(er|re)s?$", "m", tokens)
            tokens <- sub("^centimet(er|re)s?$", "cm", tokens)
            tokens <- sub("^millimet(er|re)s?$", "mm", tokens)
            tokens <- sub("^lit(er|re)s?$", "l", tokens)
            tokens <- sub("^decilit(er|re)s?$", "dl", tokens)
            tokens <- sub("^millilit(er|re)s?$", "ml", tokens)
            tokens <- sub("^milligrams?$", "mg", tokens)
            tokens <- sub("^grams?$", "g", tokens)
            tokens <- sub("^micromoles?$", "umol", tokens)
            tokens <- sub("^millimoles?$", "mmol", tokens)
            tokens <- unlist(strsplit(sub("^(mg|g|umol|mmol)(d?l|ml)$", "\\1 \\2", tokens), " "))
            lab_mass <- intersect(tokens, c("g", "mg", "umol", "mmol", "mol", "nmol", "ng", "ug"))
            lab_volume <- intersect(tokens, c("l", "dl", "ml", "ul"))
            lab_unit <- if (length(lab_mass) == 1L && length(lab_volume) == 1L)
                paste0(lab_mass, "/", lab_volume) else ""
            lab_label <- length(lab_mass) + length(lab_volume) > 0L

            # Helper combining common + rule-specific disqualifiers
            match_rule <- function(rule_key, words) {
                disq <- c(private$.commonDisqualifiers, private$.ruleDisqualifiers[[rule_key]])
                if (!private$.nameMatches(var_name, words, disqualifiers = disq))
                    return(FALSE)
                # A recognized but unsupported or conflicting unit must never
                # silently fall back to an assumption based on the sample.
                unsupported <- grepl("%", var_name, fixed = TRUE) || switch(rule_key,
                    age = any(tokens %in% c(
                        "months", "month", "mo", "mos", "m", "days", "day", "d",
                        "weeks", "week", "wk", "wks", "hours", "hour", "h", "hr", "hrs",
                        "minutes", "minute", "min", "mins", "seconds", "second", "sec", "s")),
                    weight = any(tokens %in% c("g", "mg", "lbs", "lb", "oz", "ounce",
                                               "ounces", "pound", "pounds", "stone", "st")),
                    height = any(tokens %in% c("mm", "inch", "inches", "ft", "feet", "foot")) ||
                        ("in" %in% tokens && !any(tokens %in% c("cm", "m"))) ||
                        all(c("cm", "m") %in% tokens),
                    hemoglobin = lab_label && !lab_unit %in% c("g/l", "g/dl"),
                    creatinine = lab_label && !lab_unit %in% c("mg/l", "mg/dl", "umol/l", "mmol/l"))
                if (unsupported)
                    private$.clinical_skip_reason <- "unit"
                !unsupported
            }

            # Age-specific validations in years.
            if (match_rule("age", c("age"))) {
                matched_rules <- c(matched_rules, "age")
                if (any(clean_var < 0)) {
                    clinical_issues$negative_age <- .("Plausibility check: Negative age values detected (biologically impossible)")
                }
                if (any(clean_var > 120)) {
                    clinical_issues$extreme_age <- .("Plausibility check: Age >120 years detected (threshold: 120) - verify data accuracy")
                }
                # A column recorded in decimal years (non-integer ages of 1 or
                # more) holds infants legitimately. The years-against-months
                # question only arises when the other ages are whole numbers.
                ages_ge1 <- clean_var[clean_var >= 1]
                if (any(clean_var < 1 & clean_var > 0) && !any(ages_ge1 != round(ages_ge1))) {
                    clinical_issues$fractional_age <- .("Plausibility check: Fractional age <1 detected - verify units (years vs months)")
                }
            }

            # Weight is checked in kilograms.
            if (match_rule("weight", c("weight", "bodyweight"))) {
                matched_rules <- c(matched_rules, "weight")
                if (any(clean_var < 2)) {
                    clinical_issues$low_weight <- .("Plausibility check: Weight <2 kg detected (assumed kg) - verify units or data entry")
                }
                if (any(clean_var > 200)) {
                    clinical_issues$high_weight <- .("Plausibility check: Weight >200 kg detected (assumed kg, threshold: 200) - verify accuracy")
                }
            }

            # Height is centimetres or metres; explicit unit token or median decides.
            if (match_rule("height", c("height", "bodyheight"))) {
                matched_rules <- c(matched_rules, "height")
                is_cm <- ("cm" %in% tokens) || (!("m" %in% tokens) && stats::median(clean_var, na.rm = TRUE) > 10)
                if (is_cm) {
                    if (any(clean_var < 50) || any(clean_var > 250)) {
                        clinical_issues$implausible_height <- .("Plausibility check: Height outside 50-250 cm range (assumed cm) - verify units")
                    }
                } else if (any(clean_var < 0.5) || any(clean_var > 2.5)) {
                    clinical_issues$implausible_height <- .("Plausibility check: Height outside 0.5-2.5 m range (assumed m) - verify units")
                }
            }

            # Laboratory value ranges (SI or conventional units, inferred from
            # explicit unit token when present or the sample median).
            if (match_rule("hemoglobin", c("hemoglobin", "haemoglobin", "hgb", "hb"))) {
                matched_rules <- c(matched_rules, "hemoglobin")
                # g/dL is common in US, g/L in SI (multiply by 10)
                is_g_l <- lab_unit == "g/l" ||
                    (!lab_label && stats::median(clean_var, na.rm = TRUE) > 25)
                if (is_g_l) {
                    # Likely g/L
                    if (any(clean_var < 30) || any(clean_var > 200)) {
                        clinical_issues$hemoglobin_range <- .("Plausibility check: Hemoglobin outside 30-200 g/L range (assumed SI units, threshold: 30-200) - verify units")
                    }
                } else {
                    # Likely g/dL
                    if (any(clean_var < 3) || any(clean_var > 20)) {
                        clinical_issues$hemoglobin_range <- .("Plausibility check: Hemoglobin outside 3-20 g/dL range (assumed traditional units, threshold: 3-20) - verify accuracy")
                    }
                }
            }

            # "cr" alone is excluded: in oncology and pathology datasets CR
            # commonly means complete response, not creatinine.
            if (match_rule("creatinine", c("creatinine", "creat", "scr"))) {
                matched_rules <- c(matched_rules, "creatinine")
                # The existing 0.3-10 mg/dL heuristic is the reference for all
                # units. National Kidney Foundation conversion for creatinine:
                # 1 mg/dL = 88.4 micromol/L. Normalize this check only.
                if (!lab_label && stats::median(clean_var, na.rm = TRUE) > 20)
                    lab_unit <- "umol/l"
                scale <- switch(lab_unit, "mg/l" = 10, "umol/l" = 88.4,
                                "mmol/l" = 88.4 / 1000, 1)
                mg_dl <- clean_var / scale
                # A rounded SI conversion can move an exact endpoint by one ulp.
                tol <- 2 * .Machine$double.eps
                if (any(mg_dl < 0.3 * (1 - tol) | mg_dl > 10 * (1 + tol))) {
                    clinical_issues$creatinine_range <- switch(lab_unit,
                        "mmol/l" = .("Creatinine falls outside the 0.02652-0.884 mmol/L plausibility range. Verify the measurement units."),
                        "umol/l" = .fmt(.("Creatinine falls outside the 26.52-884 {mu}mol/L plausibility range. Verify the measurement units."), mu = "\u{B5}"),
                        "mg/l" = .("Plausibility check: Creatinine outside 3-100 mg/L range. Verify the measurement units."),
                        .("Plausibility check: Creatinine outside 0.3-10 mg/dL range (assumed traditional units, threshold: 0.3-10) - verify accuracy"))
                }
            }

            if (length(matched_rules) > 0L) {
                private$.clinical_assessed <- TRUE
                private$.clinical_rule <- paste(matched_rules, collapse = ", ")
            } else if (!nzchar(private$.clinical_skip_reason)) {
                private$.clinical_skip_reason <- "no_rule"
            }

            return(clinical_issues)
        },

        # Initialize function for setup tasks
        .init = function() {
            # Rebuild fixed scaffolds for the current selection on every init.
            for (name in c("missingVals", "outlierMethodSummary", "distribution")) {
                table <- self$results[[name]]
                .deleteTableRows(table)
                for (key in names(table$notes)) table$setNote(key, NULL)
            }
            self$results$outliers$setTitle(.("Outlier Detection (Consensus: >=2 methods)"))
            self$results$noOutliers$setTitle(.("Outlier Detection (Consensus: >=2 methods)"))
            self$results$outlierMethodSummary$setTitle(.("Outlier Detection Method Summary (Heuristic)"))

            # Fixed row structure is built here rather than in .run() so the
            # tables do not appear empty and then visibly restructure on every
            # run cycle. .run() only fills the computed cells (setRow).
            if (is.null(self$options$var) || is.null(self$data))
                return()

            self$results$missingVals$addRow(rowKey="total_obs", values=list(
                metric=.("Total Observations")))
            self$results$missingVals$addRow(rowKey="missing_vals", values=list(
                metric=.("Missing Values")))
            self$results$missingVals$addRow(rowKey="complete_cases", values=list(
                metric=.("Complete Cases")))
            self$results$missingVals$addRow(rowKey="unique_vals", values=list(
                metric=.("Unique Values")))

            variable <- self$data[[self$options$var]]

            # The outlier method-summary table carries a fixed row set - one row
            # per detection method - so it is built here too. Built with addRow()
            # in .run() against a `rows: 0` declaration it had no row names at
            # Table$fromProtoBuf time, so it could never inherit the previous
            # run's cells: it collapsed to empty and re-expanded on every run
            # cycle. .run() now only sets the computed counts.
            if (isTRUE(self$options$showOutliers) && is.numeric(variable)) {
                self$results$outlierMethodSummary$addRow(rowKey="zscore", values=list(
                    method=.("Z-score"),
                    threshold="|z| > 3",
                    note=.("Assumes normal distribution; inflated by outliers themselves")))
                self$results$outlierMethodSummary$addRow(rowKey="iqr", values=list(
                    method=.fmt(.("IQR (1.5{times}IQR)"), times = "\u{D7}"),
                    threshold=.fmt(.("< Q1-1.5{times}IQR or > Q3+1.5{times}IQR"), times = "\u{D7}"),
                    note=.("Robust to non-normality")))
                self$results$outlierMethodSummary$addRow(rowKey="mad", values=list(
                    method=.("Modified Z-score (MAD)"),
                    threshold=.("|modified-z| > 3.5"),
                    note=.("Most robust to outliers and skewness")))
            }

            if (!isTRUE(self$options$showDistribution))
                return()

            # The distribution table carries one of two fixed row sets, chosen by
            # the variable's type. The type is already known at init time (the
            # header-only dataset carries column classes), so the choice is made
            # here with exactly the predicates .populateDistributionAnalysis uses.
            if (is.numeric(variable)) {
                metrics <- c(
                    mean=.("Mean"),
                    median=.("Median"),
                    std_dev=.("Standard Deviation"),
                    mad=.("MAD (Median Abs. Deviation)"),
                    coeff_var=.("Coefficient of Variation (%)"),
                    skewness=.("Skewness"),
                    range=.("Range"),
                    iqr=.("Interquartile Range (IQR)"))
            } else if (is.factor(variable) || is.character(variable)) {
                metrics <- c(
                    num_categories=.("Number of Categories"),
                    modal_category=.("Modal Category (frequency)"),
                    balance_index=.("Category Balance Index (Entropy)"))
            } else {
                metrics <- character(0)
            }

            for (key in names(metrics))
                self$results$distribution$addRow(rowKey=key, values=list(
                    metric=metrics[[key]]))
        },

        # At most 10 distinct values, each repeated on average at least twice:
        # the shape of a coded or graded variable. Shared by the "Distinct
        # Values" pattern row and the CV interpretation so they cannot disagree.
        .fewDistinct = function(n_unique, n_complete) {
            n_unique <= 10 && n_unique <= n_complete / 2
        },

        # Populate distribution analysis table
        .populateDistributionAnalysis = function(variable, is_numeric, is_categorical, n_complete) {
            if (!self$options$showDistribution) {
                return()
            }

            if (is_numeric && n_complete >= 2) {
                clean_var <- variable[!is.na(variable)]

                mean_val <- mean(clean_var)
                median_val <- stats::median(clean_var)
                sd_val <- private$.computeSD(clean_var)
                mad_val <- stats::mad(clean_var, constant = 1.4826)  # Robust spread

                # Skewness via scale-safe population moments (g1); NA for constant
                skewness <- private$.computeSkewness(clean_var)

                # FIXED: CV calculation with stability check and negative-value ratio-scale check
                cv_min_mean <- self$options$cvMinMean
                cv_valid <- abs(mean_val) >= cv_min_mean
                cv <- ifelse(cv_valid && mean_val != 0, abs(sd_val / mean_val) * 100, NA)
                has_neg <- any(clean_var < 0)

                self$results$distribution$setRow(rowKey="mean", values=list(
                    value=private$.cellNum(private$.roundDisplay(mean_val, 4L)),
                    interpretation=ifelse(!is.na(cv) && !has_neg && cv < 10, .("Low spread relative to the mean (CV below 10%)"),
                                        ifelse(!is.na(cv) && !has_neg, .("Variable central tendency"), .("Central tendency")))
                ))

                self$results$distribution$setRow(rowKey="median", values=list(
                    value=private$.cellNum(private$.roundDisplay(median_val, 4L)),
                    # sd_val is 0 for a constant variable; guard non-finite SD too.
                    interpretation=if (!is.finite(sd_val)) .("Central tendency (SD non-finite)")
                                   else if (sd_val == 0) .("Equal to mean (constant value)")
                                   else if (abs(mean_val - median_val) / sd_val < 0.2) .("Close to mean")
                                   else .("Differs from the mean by 0.2 SD or more")
                ))

                self$results$distribution$setRow(rowKey="std_dev", values=list(
                    value=private$.cellNum(private$.roundDisplay(sd_val, 4L)),
                    interpretation=.fmt(.("Absolute variability (see also MAD: {mad})"), mad = private$.fmtNum(mad_val, 3L))
                ))

                # Add MAD as a robust alternative to SD
                self$results$distribution$setRow(rowKey="mad", values=list(
                    value=private$.cellNum(private$.roundDisplay(mad_val, 4L)),
                    # stats::mad() multiplies the median absolute deviation by
                    # 1.4826; say so, since other software reports the raw value.
                    interpretation=.("Median absolute deviation scaled by 1.4826 (comparable to the SD for normal data); resistant to outliers")
                ))

                # CV with improved context (ratio-scale caution on negative values;
                # zero-mean branch avoids printing impossible "|mean| < 0.000")
                # The CV divides by the mean, so it is meaningful only on a ratio
                # scale with a true zero. With negative values it is not reported
                # at all: a level such as "very high relative variability" would
                # be a conclusion drawn from a number that means nothing here.
                if (has_neg) {
                    self$results$distribution$setRow(rowKey="coeff_var", values=list(
                        value="",
                        interpretation=.("Not reported: the variable has negative values, and the CV is meaningful only on a ratio scale with a true zero; use SD, MAD or IQR for spread")
                    ))
                } else if (!is.na(cv)) {
                    cv_note <- if (sd_val != 0 && private$.fewDistinct(length(unique(clean_var)), n_complete)) {
                        # Same trigger as the "Distinct Values" pattern row, which
                        # advises an ordinal or nominal analysis for such a variable.
                        .("Meaningful only for a measurement on a ratio scale; this variable has few distinct values and may be a code or a grade")
                    } else {
                        cv_interpretation <- ifelse(sd_val == 0, .("No variability (constant value)"),
                                            ifelse(cv < 10, .("Low relative variability"),
                                            ifelse(cv < 20, .("Moderate relative variability"),
                                                  ifelse(cv < 50, .("High relative variability"),
                                                        .("Very high relative variability")))))
                        .fmt(.("{level} - appropriate for ratio scale data"), level = cv_interpretation)
                    }
                    self$results$distribution$setRow(rowKey="coeff_var", values=list(
                        value=private$.cellNum(round(cv, 2)),
                        interpretation=cv_note
                    ))
                } else {
                    cv_sup_msg <- if (mean_val == 0) {
                        .("Suppressed (mean is zero); use MAD or IQR for spread")
                    } else {
                        .fmt(.("Suppressed (|mean| < {min}); use MAD or IQR for spread"), min = sprintf("%.3f", cv_min_mean))
                    }
                    self$results$distribution$setRow(rowKey="coeff_var", values=list(
                        value="",
                        interpretation=cv_sup_msg
                    ))
                }

                skew_cell <- if (is.finite(skewness)) round(skewness, 3) else ""
                self$results$distribution$setRow(rowKey="skewness", values=list(
                    value=skew_cell,
                    interpretation=private$.interpretSkewness(skewness)
                ))

                # Enhanced range analysis with outlier context
                min_val <- min(clean_var)
                max_val <- max(clean_var)
                range_val <- max_val - min_val

                range_interp <- .fmt(.("From {min} to {max}"),
                                     min = private$.fmtNum(min_val, 3L),
                                     max = private$.fmtNum(max_val, 3L))
                self$results$distribution$setRow(rowKey="range", values=list(
                    value=private$.cellNum(private$.roundDisplay(range_val, 4L)),
                    interpretation=range_interp
                ))

                # Add quartile information (robust percentiles)
                q1 <- stats::quantile(clean_var, 0.25)
                q3 <- stats::quantile(clean_var, 0.75)
                iqr <- q3 - q1

                self$results$distribution$setRow(rowKey="iqr", values=list(
                    value=private$.cellNum(private$.roundDisplay(iqr, 4L)),
                    interpretation=.fmt(.("Q1: {q1}, Q3: {q3} - robust spread metric"), q1 = private$.fmtNum(q1, 3L), q3 = private$.fmtNum(q3, 3L))
                ))

                self$results$distribution$setNote(
                    "methodsNote",
                    .("Skewness is the unadjusted population moment coefficient g1 (differs from jamovi Descriptives bias-adjusted G1 by sqrt(n*(n-1))/(n-2)); quartiles/IQR use R Type 7 linear interpolation; CV and skewness interpretation labels are descriptive rules of thumb (skewness bands per Bulmer, 1979)."), init = FALSE)

            } else if (is_categorical && n_complete >= 1) {
                # Distribution analysis for categorical variables. Drop zero-count
                # entries so unused factor levels do not inflate the category
                # count or produce NaN entropy (0 * log2(0)).
                clean_var <- variable[!is.na(variable)]
                freq_table <- table(clean_var)
                freq_table <- freq_table[freq_table > 0]
                n_categories <- length(freq_table)

                # Modal category and frequency (report ties explicitly so level order
                # never silently flips which category is declared modal)
                modal_freq <- max(freq_table)
                modal_cats <- names(freq_table)[freq_table == modal_freq]
                modal_category <- .descriptivesCellText(paste(modal_cats, collapse = ", "))
                modal_pct_raw <- 100 * modal_freq / n_complete
                modal_pct <- round(modal_pct_raw, 1)

                # Category balance (normalized Shannon entropy). For K = 1
                # category, max_entropy = log2(1) = 0 and 0/0 is undefined, NOT
                # 1.000 ("well balanced").
                props <- as.numeric(freq_table) / n_complete
                entropy <- -sum(props * log(props, base = 2))
                max_entropy <- log(n_categories, base = 2)
                balance_index <- if (max_entropy > 0) entropy / max_entropy else NA_real_

                # IMPROVED: Rare categories using configurable threshold
                # Integer-scaled with 1e-9 guard so IEEE 754 binary64 products
                # (e.g., (7/100)*100 = 7.0000000000000009) never false-flag exact ties.
                rare_threshold_pct <- self$options$rareCategoryThreshold
                is_rare <- 100 * as.numeric(freq_table) < rare_threshold_pct * n_complete - 1e-9
                rare_categories <- sum(is_rare)

                self$results$distribution$setRow(rowKey="num_categories", values=list(
                    value=n_categories,
                    interpretation=ifelse(n_categories <= 5, .("Manageable number of categories"),
                                        ifelse(n_categories <= 10, .("Moderate number of categories"),
                                              .("Many categories - consider grouping")))
                ))

                modal_interp <- if (length(modal_cats) > 5L) {
                    .fmt(.("{n} categories tie as most frequent ({freq} of {total}, {pct}% each); first 5: {cat}"),
                         n = length(modal_cats),
                         cat = .descriptivesCellText(paste(modal_cats[1:5], collapse = ", ")),
                         freq = modal_freq, total = n_complete, pct = sprintf("%.1f", modal_pct))
                } else if (length(modal_cats) > 1L) {
                    .fmt(.("Tied most frequent categories: {cat} ({freq} of {total}, {pct}% each)"),
                         cat = modal_category, freq = modal_freq, total = n_complete,
                         pct = sprintf("%.1f", modal_pct))
                } else {
                    .fmt(.("Most frequent category: {cat} ({freq} of {total}, {pct}%)"),
                         cat = modal_category, freq = modal_freq, total = n_complete,
                         pct = sprintf("%.1f", modal_pct))
                }
                self$results$distribution$setRow(rowKey="modal_category", values=list(
                    value=as.integer(modal_freq),
                    interpretation=modal_interp
                ))

                bal_interp <- if (is.na(balance_index)) {
                    .("Not defined (single category - no variability)")
                } else if (balance_index > 0.8) {
                    .fmt(.("{entropy} of {max} max entropy; well balanced"),
                         entropy = sprintf("%.2f", entropy), max = sprintf("%.2f", max_entropy))
                } else if (balance_index > 0.6) {
                    .fmt(.("{entropy} of {max} max entropy; moderately balanced"),
                         entropy = sprintf("%.2f", entropy), max = sprintf("%.2f", max_entropy))
                } else {
                    .fmt(.("{entropy} of {max} max entropy; imbalanced"),
                         entropy = sprintf("%.2f", entropy), max = sprintf("%.2f", max_entropy))
                }
                bal_cell <- if (is.finite(balance_index)) round(balance_index, 3) else ""
                self$results$distribution$setRow(rowKey="balance_index", values=list(
                    value=bal_cell,
                    interpretation=bal_interp
                ))

                if (rare_categories > 0) {
                    self$results$distribution$addRow(rowKey="rare_categories", values=list(
                        metric=.("Rare Categories"),
                        value=rare_categories,
                        # A share below the threshold says nothing about expected
                        # cell counts on its own (4% of n = 10000 is 400), so the
                        # count is reported and the check is left to the user.
                        interpretation=if (rare_categories == 1L) {
                            .fmt(.("1 category is below {pct}% of complete cases (count {nmin}). Check expected cell counts before a chi-squared test."),
                                 pct = sprintf("%.1f", rare_threshold_pct), nmin = min(freq_table[is_rare]))
                        } else {
                            .fmt(.("{n} categories are below {pct}% of complete cases (smallest count {nmin}). Check expected cell counts before a chi-squared test."),
                                 n = rare_categories, pct = sprintf("%.1f", rare_threshold_pct), nmin = min(freq_table[is_rare]))
                        }
                    ))
                }

                # Dominant category concern (evaluated on unrounded percentage)
                if (modal_pct_raw > 80) {
                    self$results$distribution$addRow(rowKey="dominance_warning", values=list(
                        metric=.("Dominance Warning (% in modal category)"),
                        value=as.numeric(modal_pct),
                        interpretation=.fmt(.("One category ('{cat}') holds {pct}% of complete cases; check whether that reflects the population or a data-entry default"),
                                            cat = modal_category, pct = sprintf("%.1f", modal_pct))
                    ))
                }

                self$results$distribution$setNote(
                    "methodsNote",
                    .("Category balance is normalized Shannon entropy H / log2(K) over non-empty categories; balance and category-count labels are descriptive rules of thumb."), init = FALSE)

            } else {
                # .init() creates the row set from the variable's TYPE alone, but
                # the fill conditions above are narrower. Without this branch a
                # numeric variable with a single complete case - or a date,
                # date-time or logical column, which is neither numeric nor
                # factor/character - rendered a visible table whose Value and
                # Interpretation cells were all blank, with nothing to say why.
                reason <- if (is_numeric) {
                    .fmt(.("Distribution statistics need at least 2 complete numeric observations; this variable has {n}."),
                         n = n_complete)
                } else if (is_categorical) {
                    .("Distribution statistics need at least 1 complete observation; every value of this variable is missing.")
                } else {
                    paste(.("Distribution statistics are computed for numeric and for factor/character variables only."),
                          .("This variable is neither (for example a date, date-time or logical column); convert it to a numeric or a nominal variable to describe it here."))
                }
                self$results$distribution$setNote("notComputable", reason, init = FALSE)
                for (key in self$results$distribution$rowKeys)
                    self$results$distribution$setRow(rowKey=key, values=list(
                        value="", interpretation=.("Not computable")))
            }
        },

        # Populate outlier analysis
        # IMPROVED: Now shows per-method flags and method summary
        .populateOutlierAnalysis = function(variable, is_numeric, n_complete) {
            if (!self$options$showOutliers) {
                return(0)
            }

            outliers_found <- 0

            if (is_numeric && n_complete >= 4) {
                outlier_analysis <- private$.advancedOutlierDetection(variable)
                outliers_found <- length(outlier_analysis$outlier_indices)
                private$.outlier_transform <- outlier_analysis$transform_applied
                private$.outlier_transform_skipped <- outlier_analysis$transform_skipped
                # Detection actually ran; only now may a count of 0 be reported
                # as "nothing was flagged" rather than "nothing was looked at".
                private$.outliers_assessed <- TRUE
                private$.outliers_informative_only <- isTRUE(outlier_analysis$is_informative_only)
                private$.outlier_n_methods <- outlier_analysis$n_methods
                private$.outlier_capable_methods <- outlier_analysis$capable_methods

                # The IQR rule is not usable when Q1 = Q3 or when more than two
                # thirds of the values are tied. At n <= 10 that leaves no rule
                # able to flag anything (|z| > 3 is unreachable and the MAD is
                # zero), so the variable is reported as not assessed.
                iqr_degenerate <- isTRUE(outlier_analysis$all_methods$iqr$degenerate)
                iqr_zero <- isTRUE(outlier_analysis$all_methods$iqr$zero_iqr)
                no_rule <- iqr_degenerate && outlier_analysis$capable_methods == 0L
                private$.outlier_iqr_degenerate <- iqr_degenerate
                if (no_rule) {
                    private$.outliers_assessed <- FALSE
                    private$.outliers_informative_only <- FALSE
                    private$.outliers_no_rule <- TRUE
                    self$results$outliers$setTitle(.("Outlier Detection"))
                    self$results$noOutliers$setTitle(.("Outlier Detection"))
                }

                # Show informative-only warning if small sample or <2 capable methods
                if (!no_rule && !is.null(outlier_analysis$is_informative_only) && outlier_analysis$is_informative_only) {
                    # Update ALL outlier item titles (including noOutliers)
                    info_title <- paste0(.("Outlier Detection"), " - ", outlier_analysis$consensus_note)
                    self$results$outliers$setTitle(info_title)
                    self$results$noOutliers$setTitle(info_title)
                    self$results$outlierMethodSummary$setTitle(.("Method Summary (informative only)"))
                }

                # Populate method summary table (always shown when outlier
                # analysis runs). The rows were created in .init(); only the
                # computed counts and dynamic notes are set here.
                self$results$outlierMethodSummary$setRow(rowKey="zscore", values=list(
                    outliers_detected=length(outlier_analysis$all_methods$zscore$indices),
                    note=outlier_analysis$all_methods$zscore$method_note))

                self$results$outlierMethodSummary$setRow(rowKey="iqr", values=if (iqr_degenerate) list(
                    outliers_detected="",
                    note=if (iqr_zero) {
                        .("Count not reported: Q1 = Q3 (IQR = 0), so both fences equal that quartile and every differing value lies outside them; a value that only this rule flags is not listed as an outlier")
                    } else {
                        .("Count not reported: more than two thirds of the values are tied, so the fences lie close to the tied value and flag a large share of the other values; a value that only this rule flags is not listed as an outlier")
                    }
                ) else list(
                    outliers_detected=length(outlier_analysis$all_methods$iqr$indices)))

                if (!is.null(outlier_analysis$all_methods$mad)) {
                    self$results$outlierMethodSummary$setRow(rowKey="mad", values=list(
                        outliers_detected=length(outlier_analysis$all_methods$mad$indices)))
                } else {
                    self$results$outlierMethodSummary$setRow(rowKey="mad", values=list(
                        outliers_detected="",
                        note=.("Not computed: needs more than 3 complete values and a non-zero MAD; detection here rests on the other methods")))
                }

                # Transformation status is a table note rather than a fourth row,
                # so the row set stays fixed. A note is always written (never
                # left over from a previous run's option setting).
                transform_status <- if (!is.null(outlier_analysis$transform_skipped)) {
                    outlier_analysis$transform_skipped
                } else if (outlier_analysis$transform_applied != "none") {
                    .fmt(.("Counts were computed after a {trans} transformation. Flagged values are reported on the original scale, while the thresholds and the Z-scores apply on the {trans} scale."),
                         trans = outlier_analysis$transform_applied)
                } else {
                    .("Counts were computed on the raw (untransformed) values.")
                }
                self$results$outlierMethodSummary$setNote("transform", transform_status, init = FALSE)

                if (outliers_found > 0) {
                    # Get original row numbers. These index the analysis
                    # dataset, i.e. the rows AFTER any jamovi row filter, so say
                    # so - the surrounding text asks the user to go and check
                    # each flagged row in the spreadsheet.
                    complete_indices <- which(!is.na(variable))
                    self$results$outliers$setNote("rowRef", .("Row numbers refer to the rows included in this analysis. If a row filter is active they will not match the spreadsheet row numbers."), init = FALSE)

                    max_display_outliers <- 200L
                    n_display <- min(outliers_found, max_display_outliers)
                    if (outliers_found > max_display_outliers) {
                        self$results$outliers$setNote("truncated", .fmt(
                            .("Showing the first {shown} of {total} flagged outliers."),
                            shown = max_display_outliers, total = outliers_found), init = FALSE)
                    }

                    for (i in seq_len(n_display)) {
                        outlier_idx <- outlier_analysis$outlier_indices[i]
                        original_row <- complete_indices[outlier_idx]

                        z_score_transformed <- outlier_analysis$transformed_z_scores[outlier_idx]
                        confidence_level <- outlier_analysis$detection_count[i]

                        # Rank magnitude on the most robust statistic actually
                        # available for this point. The ordinary Z-score is
                        # bounded above by (n-1)/sqrt(n) - only 1.79 at n = 5 -
                        # and is itself inflated by the outlier it is measuring,
                        # so ranking on it understated (and at small n outright
                        # contradicted) every point flagged by the other two
                        # methods. The MAD-based modified Z-score is not bounded
                        # that way and is on the same nominal sigma scale.
                        use_modified_z <- !is.null(outlier_analysis$modified_z_scores)
                        if (use_modified_z) {
                            severity_score <- outlier_analysis$modified_z_scores[outlier_idx]
                        } else {
                            severity_score <- z_score_transformed
                        }

                        # Severity text, naming capable methods when Z-score is
                        # unreachable (n <= 10) and naming the scale when transformed.
                        m_denom <- outlier_analysis$capable_methods
                        use_capable_label <- m_denom < outlier_analysis$n_methods
                        severity_label <- private$.outlierSeverity(severity_score)
                        severity_detail <- if (outlier_analysis$transform_applied != "none") {
                            if (use_capable_label && m_denom == 1L) {
                                if (use_modified_z) {
                                    .fmt(.("flagged by {k} of 1 capable method; magnitude by modified Z on the {trans} scale"),
                                         k = confidence_level, trans = outlier_analysis$transform_applied)
                                } else {
                                    .fmt(.("flagged by {k} of 1 capable method; magnitude by Z on the {trans} scale"),
                                         k = confidence_level, trans = outlier_analysis$transform_applied)
                                }
                            } else if (use_capable_label) {
                                if (use_modified_z) {
                                    .fmt(.("flagged by {k} of {m} capable methods; magnitude by modified Z on the {trans} scale"),
                                         k = confidence_level, m = m_denom, trans = outlier_analysis$transform_applied)
                                } else {
                                    .fmt(.("flagged by {k} of {m} capable methods; magnitude by Z on the {trans} scale"),
                                         k = confidence_level, m = m_denom, trans = outlier_analysis$transform_applied)
                                }
                            } else {
                                if (use_modified_z) {
                                    .fmt(.("flagged by {k} of {m} methods; magnitude by modified Z on the {trans} scale"),
                                         k = confidence_level, m = outlier_analysis$n_methods, trans = outlier_analysis$transform_applied)
                                } else {
                                    .fmt(.("flagged by {k} of {m} methods; magnitude by Z on the {trans} scale"),
                                         k = confidence_level, m = outlier_analysis$n_methods, trans = outlier_analysis$transform_applied)
                                }
                            }
                        } else {
                            if (use_capable_label && m_denom == 1L) {
                                if (use_modified_z) {
                                    .fmt(.("flagged by {k} of 1 capable method; magnitude by modified Z"),
                                         k = confidence_level)
                                } else {
                                    .fmt(.("flagged by {k} of 1 capable method; magnitude by Z"),
                                         k = confidence_level)
                                }
                            } else if (use_capable_label) {
                                if (use_modified_z) {
                                    .fmt(.("flagged by {k} of {m} capable methods; magnitude by modified Z"),
                                         k = confidence_level, m = m_denom)
                                } else {
                                    .fmt(.("flagged by {k} of {m} capable methods; magnitude by Z"),
                                         k = confidence_level, m = m_denom)
                                }
                            } else {
                                if (use_modified_z) {
                                    .fmt(.("flagged by {k} of {m} methods; magnitude by modified Z"),
                                         k = confidence_level, m = outlier_analysis$n_methods)
                                } else {
                                    .fmt(.("flagged by {k} of {m} methods; magnitude by Z"),
                                         k = confidence_level, m = outlier_analysis$n_methods)
                                }
                            }
                        }
                        severity_text <- paste0(severity_label, " (", severity_detail, ")")

                        # Per-method flags.
                        #
                        # These were inverted: ifelse(flagged, "", " - ") printed an
                        # EMPTY cell for a method that DID detect the point and a
                        # dash for one that did not, so a row whose severity read
                        # "3/3 methods" showed three blank method columns. (The
                        # empty string looks like a tick character that was lost in
                        # a non-ASCII sweep.) Use plain words - unambiguous, and no
                        # encoding to lose.
                        method_flags <- outlier_analysis$detection_matrix[i, ]
                        flag_text <- function(detected) if (isTRUE(unname(detected))) .("Yes") else "-"
                        zscore_flag <- flag_text(method_flags["zscore"])
                        iqr_flag <- if (iqr_degenerate) .("N/A") else flag_text(method_flags["iqr"])
                        mad_flag <- if (is.null(outlier_analysis$all_methods$mad)) {
                            .("N/A")
                        } else {
                            flag_text(method_flags["mad"])
                        }

                        self$results$outliers$addRow(rowKey=i, values=list(
                            rowNumber=original_row,
                            value=private$.cellNum(outlier_analysis$original_values[outlier_idx]),
                            zscore=private$.cellNum(round(z_score_transformed, 3)),
                            zscoreFlag=zscore_flag,
                            iqrFlag=iqr_flag,
                            madFlag=mad_flag,
                            severity=severity_text
                        ))
                    }
                } else {
                    # No outliers detected - show confirmation message; the empty table says why
                    self$results$noOutliers$setVisible(TRUE)
                    # Neither the threshold nor the method count may be
                    # hard-coded: the threshold is 1 below n = 10, and only 2
                    # methods run whenever the MAD is unavailable. The old text
                    # read ">=2 of the 3 methods" directly above a Method Summary
                    # whose MAD row said "Not computed".
                    min_methods <- if (isTRUE(outlier_analysis$is_informative_only)) 1L else 2L
                    m_denom <- outlier_analysis$capable_methods
                    use_capable_label <- m_denom < outlier_analysis$n_methods
                    flagged_sentence <- if (outlier_analysis$transform_applied != "none") {
                        if (use_capable_label && m_denom == 1L && iqr_degenerate) {
                            .fmt(.("No value was flagged by the 1 capable method, the Z-score (after {trans} transformation; the IQR rule is not usable here and MAD is zero)."),
                                 trans = outlier_analysis$transform_applied)
                        } else if (use_capable_label && m_denom == 1L) {
                            .fmt(.("No value was flagged by the 1 capable method (after {trans} transformation; Z-score |z|>3 is unreachable at n<=10 and MAD is zero)."),
                                 trans = outlier_analysis$transform_applied)
                        } else if (use_capable_label) {
                            .fmt(.("No value was flagged by {k} or more of the {m} capable methods (after {trans} transformation; Z-score |z|>3 is unreachable at n<=10)."),
                                 k = min_methods, m = m_denom, trans = outlier_analysis$transform_applied)
                        } else {
                            .fmt(.("No value was flagged by {k} or more of the {m} methods that ran (after {trans} transformation)."),
                                 k = min_methods, m = outlier_analysis$n_methods, trans = outlier_analysis$transform_applied)
                        }
                    } else {
                        if (use_capable_label && m_denom == 1L && iqr_degenerate) {
                            .("No value was flagged by the 1 capable method, the Z-score (the IQR rule is not usable here and MAD is zero).")
                        } else if (use_capable_label && m_denom == 1L) {
                            .("No value was flagged by the 1 capable method (Z-score |z|>3 is unreachable at n<=10 and MAD is zero).")
                        } else if (use_capable_label) {
                            .fmt(.("No value was flagged by {k} or more of the {m} capable methods (Z-score |z|>3 is unreachable at n<=10)."),
                                 k = min_methods, m = m_denom)
                        } else {
                            .fmt(.("No value was flagged by {k} or more of the {m} methods that ran."),
                                 k = min_methods, m = outlier_analysis$n_methods)
                        }
                    }
                    # When MAD == 0 (e.g., zero-inflated counts) at n >= 11, consensus
                    # requires unanimous Z-score + IQR agreement; if IQR flagged points
                    # that Z-score missed, disclose the masking risk explicitly.
                    n_iqr_only <- length(outlier_analysis$all_methods$iqr$indices)
                    masking_sentence <- if (is.null(outlier_analysis$all_methods$mad) &&
                                            !isTRUE(outlier_analysis$is_informative_only) &&
                                            !iqr_degenerate &&
                                            n_iqr_only > 0L) {
                        paste0(" ", .fmt(
                            .("Caution (masking risk): MAD is zero for this variable, so the robust MAD method could not run and consensus required unanimous Z-score and IQR agreement. Observations flagged by the IQR rule: {n}. Multiple extreme values can mask one another under classical Z-scores, so inspect the IQR-flagged values manually."),
                            n = n_iqr_only))
                    } else {
                        ""
                    }
                    no_outliers_message <- paste0(
                        "<div style='padding: 12px 15px; background-color: rgba(40, 167, 69, 0.14); border-left: 4px solid #28a745; color: inherit; border-radius: 4px;'>",
                        "<p style='font-weight: bold; margin-top: 0;'>", .("No outliers detected"), "</p>",
                        "<p style='margin-bottom: 0;'>", flagged_sentence, " ",
                        .("See the Method Summary table for what each method flagged on its own."), " ",
                        .("This does not establish that the variable is free of erroneous values: these methods detect isolated extreme values, not miscoded values that fall inside the observed range."),
                        masking_sentence,
                        "</p></div>"
                    )
                    empty_reason <- flagged_sentence
                    if (no_rule) {
                        empty_reason <- if (iqr_zero) {
                            .("Z-score |z|>3 is unreachable with 10 or fewer values, and Q1 = Q3 (IQR = 0) leaves the IQR and MAD rules without a usable scale.")
                        } else {
                            .("Z-score |z|>3 is unreachable with 10 or fewer values, and more than two thirds of the values are tied, so the MAD is zero and the IQR fences are not usable.")
                        }
                        # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): not a warning, so no amber;
                        #   the closing notice says that outlier screening did not run.
                        no_outliers_message <- paste0(
                            "<div style='padding: 12px 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid rgba(138, 155, 172, 0.85); color: inherit; border-radius: 4px;'>",
                            "<p style='font-weight: bold; margin-top: 0;'>", .("No outlier rule could be applied"), "</p>",
                            "<p style='margin-bottom: 0;'>", empty_reason, " ",
                            .("No outlier screening was performed, so the Outliers component of the quality grade carries no penalty and the grade says nothing about extreme values here."),
                            "</p></div>")
                    }
                    self$results$noOutliers$setContent(no_outliers_message)
                    self$results$outliers$setNote("empty", empty_reason, init = FALSE)
                }
            } else if (is_numeric && n_complete < 4) {
                # Insufficient data for outlier detection (at n <= 3 all three
                # methods have mathematically zero detection power)
                too_few <- .fmt(.("At least 4 complete observations are required; this variable has n={n}."), n = n_complete)
                for (key in c("zscore", "iqr", "mad"))
                    self$results$outlierMethodSummary$setRow(rowKey=key, values=list(outliers_detected=""))
                self$results$outlierMethodSummary$setNote("empty", too_few, init = FALSE)
                self$results$outliers$setNote("empty", too_few, init = FALSE)
                self$results$outliers$setTitle(.("Outlier Detection"))
                self$results$noOutliers$setTitle(.("Outlier Detection"))
                self$results$noOutliers$setVisible(TRUE)
                no_outliers_message <- paste0(
                    "<div style='padding: 12px 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid rgba(138, 155, 172, 0.85); color: inherit; border-radius: 4px;'>",
                    "<p style='font-weight: bold; margin-top: 0;'>", .("Insufficient data for outlier detection"), "</p>",
                    "<p style='margin-bottom: 0;'>",
                    too_few, " ",
                    .("No outlier screening was performed, so the Outliers component of the quality grade carries no penalty and the grade says nothing about extreme values here."),
                    "</p></div>")
                self$results$noOutliers$setContent(no_outliers_message)
            } else if (!is_numeric) {
                # Non-numeric variables - explain why outlier detection isn't applicable
                self$results$noOutliers$setTitle(.("Outlier Detection"))
                self$results$noOutliers$setVisible(TRUE)
                no_outliers_message <- paste0(
                    "<div style='padding: 12px 15px; background-color: rgba(23, 162, 184, 0.14); border-left: 4px solid #17a2b8; color: inherit; border-radius: 4px;'>",
                    "<p style='font-weight: bold; margin-top: 0;'>", .("Outlier detection not applicable"), "</p>",
                    "<p style='margin-bottom: 0;'>",
                    .("Outlier analysis is defined for numeric variables only; this variable is not numeric."), " ",
                    .("The Outliers component of the quality grade carries no penalty as a result."),
                    "</p></div>")
                self$results$noOutliers$setContent(no_outliers_message)
            }

            return(outliers_found)
        },

        # Clear the previous results, once a run is accepted or when no variable is chosen.
        .startRun = function(is_numeric = FALSE) {
            # Dynamic rows and rendered content can survive option restoration.
            for (name in c("outliers", "duplicates", "patterns")) {
                table <- self$results[[name]]
                .deleteTableRows(table)
            }
            # A reused analysis can run again without rebuilding fixed rows in
            # .init(). Clear their data-dependent notes as well as dynamic ones.
            for (name in c("outliers", "duplicates", "patterns", "missingVals",
                           "outlierMethodSummary", "distribution")) {
                table <- self$results[[name]]
                for (key in names(table$notes)) table$setNote(key, NULL)
            }
            for (name in c("todo", "noOutliers", "naturalSummary",
                           "aboutAnalysis", "caveatsAssumptions"))
                self$results[[name]]$setContent("<div></div>")
            .renderNativeNotices(self, list())
            self$results$qualityText$setContent("")
            # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): an outlier table that has nothing
            #   to list stays, with a note that says why; only the type of the variable can hide it.
            # hidden-result: outliers no outlier method applies to a variable that is not numeric
            # hidden-result: outlierMethodSummary no outlier method applies to a variable that is not numeric
            applies <- isTRUE(self$options$showOutliers) && is_numeric
            self$results$outliers$setVisible(applies)
            self$results$outlierMethodSummary$setVisible(applies)
            self$results$noOutliers$setVisible(FALSE)  # shown when there is no outlier to list
        },

        # Instructions, while no variable is chosen.
        .showWelcome = function() {
            private$.startRun()
            for (name in c("missingVals", "outlierMethodSummary", "distribution")) {
                table <- self$results[[name]]
                .deleteTableRows(table)
                for (key in names(table$notes)) table$setNote(key, NULL)
            }
            todo_content <- paste0(
                "<h3>", .("ClinicoPath Data Quality Assessment"), "</h3>",
                "<p>", .("<strong>Purpose:</strong> Comprehensive evaluation of data completeness, accuracy, and patterns for clinical research."), "</p>",
                "<p>", .fmt(.("<strong>Important:</strong> Outlier detection uses a <strong>consensus approach</strong> - points are only flagged if detected by {ge}2 of 3 methods (Z-score, IQR, Modified Z-score). Points flagged by only 1 method are <strong>not shown</strong>, even if they exceed |z|>3."), ge = "\u{2265}"), " ",
                .("Two exceptions: outlier detection requires at least 4 complete values, and below n = 10 (or when fewer than 2 capable methods remain because Z-score |z|>3 is unreachable below n = 11 and MAD is zero) single-method flags are shown, labeled informative-only and excluded from the quality grade; the Modified Z-score is unavailable when MAD is zero."), "</p>",
                "<h4>", .("Required Input:"), "</h4>",
                "<ul><li>", .("<strong>Variable to Check:</strong> Select any variable for quality assessment"), "</li></ul>",
                "<h4>", .("Analysis Options:"), "</h4>",
                "<ul>",
                "<li>", .fmt(.("<strong>Outlier Analysis:</strong> Consensus-based detection ({ge}2 of 3 methods: Z-score |z|>3, IQR 1.5{times}rule, Modified Z-score |M|>3.5)"), ge = "\u{2265}", times = "\u{D7}"), "</li>",
                "<li>", .("<strong>Distribution Analysis:</strong> Descriptive statistics, robust spread (MAD, IQR), coefficient of variation and skewness"), "</li>",
                "<li>", .("<strong>Duplicate Analysis:</strong> Identify repeated values and patterns"), "</li>",
                "<li>", .("<strong>Pattern Analysis:</strong> Where the missing values sit in row order, and systematic issues"), "</li>",
                "</ul>",
                "<h4>", .("Assessment Dimensions:"), "</h4>",
                "<ul>",
                "<li>", .("<strong>Completeness:</strong> Missing data evaluation and impact assessment"), "</li>",
                "<li>", .("<strong>Accuracy:</strong> Outlier detection and range validation"), "</li>",
                "<li>", .("<strong>Consistency:</strong> Pattern recognition and systematic issues"), "</li>",
                "<li>", .("<strong>Clinical Validity:</strong> Context-specific validation (age, lab values, etc.)"), "</li>",
                "</ul>",
                "<h4>", .("Quality Grading:"), "</h4>",
                "<ul>",
                "<li>", .("<strong>Grade A:</strong> Excellent quality - ready for analysis"), "</li>",
                "<li>", .("<strong>Grade B:</strong> Good quality - minor issues documented"), "</li>",
                "<li>", .("<strong>Grade C:</strong> Concerning quality - cleaning recommended"), "</li>",
                "<li>", .("<strong>Grade D:</strong> Poor quality - major intervention required"), "</li>",
                "</ul>",
                "<h4>", .("Clinical Applications:"), "</h4>",
                "<ul>",
                "<li>", .("<strong>Clinical Trials:</strong> Preliminary internal QC screening (not for regulatory submissions)"), "</li>",
                "<li>", .("<strong>Observational Studies:</strong> Data integrity assessment"), "</li>",
                "<li>", .("<strong>Quality Improvement:</strong> Systematic quality monitoring"), "</li>",
                "<li>", .("<strong>Publication Preparation:</strong> Data quality documentation"), "</li>",
                "</ul>"
            )
            self$results$todo$setContent(todo_content)
        },

        .readVariable = function() {
            # The chosen column, with unlabelled and blank levels as missing values
            variable <- self$data[[self$options$var]]
            # An actual NA factor level is missing even though is.na() on its
            # integer code is FALSE. Replacement preserves order and attributes;
            # a literal "NA" label remains an ordinary observed category.
            if (is.factor(variable) && anyNA(levels(variable)))
                levels(variable) <- levels(variable)

            # A blank label (empty or whitespace-only text) is a missing value,
            # as in reportcat. Counted as a category it understated the missing
            # rate and appeared as an unnamed level in the category lists.
            n_blank <- 0L
            if (is.factor(variable)) {
                lv <- levels(variable)
                is_blank_level <- !is.na(lv) & !nzchar(trimws(lv))
                n_blank <- sum(variable %in% lv[is_blank_level])
                lv[is_blank_level] <- NA
                levels(variable) <- lv
            } else if (is.character(variable)) {
                is_blank <- !is.na(variable) & !nzchar(trimws(variable))
                n_blank <- sum(is_blank)
                variable[is_blank] <- NA
            }
            list(variable = variable, n_blank = n_blank)
        },

        # Counts, rates and type of the variable: the facts every later step reads (`info`).
        .describeVariable = function(variable, var_name) {
            # Basic data characteristics with enhanced calculations. Keep
            # missing_pct_raw unrounded for every threshold comparison so
            # display rounding never flips a severity band or penalty.
            n_total <- length(variable)
            n_missing <- sum(is.na(variable))
            n_complete <- n_total - n_missing
            n_unique <- length(unique(stats::na.omit(variable)))
            missing_pct_raw <- 100 * n_missing / n_total
            missing_text <- .descriptivesPct(missing_pct_raw, trim = FALSE)
            complete_text <- .descriptivesPct(100 * n_complete / n_total, trim = FALSE)
            unique_pct_raw <- if (n_complete > 0) 100 * n_unique / n_complete else 0
            unique_pct <- round(unique_pct_raw, 1)

            # Variable type detection with enhanced logic
            is_numeric <- is.numeric(variable)
            is_categorical <- is.factor(variable) || is.character(variable)

            # NULL when there is no distribution to describe; a constant variable has NA.
            skewness <- if (is_numeric && n_complete >= 2) private$.computeSkewness(variable[!is.na(variable)])

            list(variable = variable, var_name = var_name,
                 n_total = n_total, n_missing = n_missing, n_complete = n_complete, n_unique = n_unique,
                 missing_pct_raw = missing_pct_raw, missing_text = missing_text, complete_text = complete_text,
                 unique_pct_raw = unique_pct_raw, unique_pct = unique_pct,
                 is_numeric = is_numeric, is_categorical = is_categorical, skewness = skewness)
        },

        .populateMissingVals = function(info, n_infinite, n_blank) {
            # Enhanced missing value analysis with clinical interpretation
            # Sample-size adequacy reflects effective complete cases (info$n_complete).
            sample_size_interp <- if (info$n_complete == 0) {
                .("No complete observations")
            } else if (info$n_complete >= 100) {
                .("Adequate sample size")
            } else if (info$n_complete >= 30) {
                .("Moderate sample size")
            } else {
                .("Small sample size")
            }
            self$results$missingVals$setRow(rowKey="total_obs", values=list(
                value=as.character(info$n_total),
                interpretation=sample_size_interp
            ))

            self$results$missingVals$setRow(rowKey="missing_vals", values=list(
                value=sprintf("%d (%s%%)", info$n_missing, info$missing_text),
                interpretation=private$.interpretMissing(info$missing_pct_raw, info$n_missing)
            ))

            comp_interp <- if (info$n_missing == 0) {
                .("Excellent completeness")
            } else if (info$missing_pct_raw <= 5) {
                .("Good completeness")
            } else if (info$missing_pct_raw <= 15) {
                .("Acceptable completeness")
            } else if (info$missing_pct_raw <= 30) {
                .("Concerning completeness")
            } else {
                .("Poor completeness")
            }
            self$results$missingVals$setRow(rowKey="complete_cases", values=list(
                value=sprintf("%d (%s%%)", info$n_complete, info$complete_text),
                interpretation=comp_interp
            ))

            unique_interp <- if (info$n_complete == 0) {
                .("No complete observations")
            } else if (info$n_unique == 1) {
                .("No variability (single unique value)")
            } else if (info$is_categorical) {
                .("Repeated category labels are expected. Review their frequencies and balance.")
            } else if (info$unique_pct_raw > 95) {
                # The share of distinct values falls as n grows for any rounded
                # measurement, so it is described as such and never as "variability".
                .("Almost every value is distinct")
            } else if (info$unique_pct_raw > 50) {
                .("Most values are distinct")
            } else {
                .("Values repeat often, as expected for rounded, integer or coded measurements")
            }
            self$results$missingVals$setRow(rowKey="unique_vals", values=list(
                value=sprintf("%d (%.1f%%)", info$n_unique, info$unique_pct),
                interpretation=unique_interp
            ))

            if (n_infinite > 0)
                self$results$missingVals$setNote("infinite", .fmt(
                    .("{n} infinite values (Inf or -Inf) are counted as missing."), n = n_infinite), init = FALSE)
            if (n_blank == 1L) {
                self$results$missingVals$setNote("blank",
                    .("1 blank value (empty or whitespace-only text) is counted as missing."), init = FALSE)
            } else if (n_blank > 1L) {
                self$results$missingVals$setNote("blank", .fmt(
                    .("{n} blank values (empty or whitespace-only text) are counted as missing."), n = n_blank), init = FALSE)
            }
        },

        # Fills the outlier tables and returns what the grade, the notices and the text need to know (`screen`).
        .screenOutliers = function(info) {
            # Advanced outlier detection for numeric variables
            # Use the refactored .populateOutlierAnalysis method
            private$.checkpoint()
            outliers_found <- private$.populateOutlierAnalysis(info$variable, info$is_numeric, info$n_complete)

            # Two different questions, kept apart deliberately:
            #   outliers_assessed  - did detection run at all? (0 flags means
            #                        "nothing flagged" only when it did)
            #   outliers_scored    - is the result robust enough to move the
            #                        grade? Below n = 10 detection falls back to
            #                        single-method flags that the detector itself
            #                        labels "not statistically robust", so those
            #                        flags are reported but not scored and do not
            #                        raise outlier-rate warnings.
            outliers_assessed <- isTRUE(private$.outliers_assessed)
            outliers_informative_only <- isTRUE(private$.outliers_informative_only)
            outliers_scored <- outliers_assessed && !outliers_informative_only

            # Detect skewness-confounded raw outlier rates on strictly positive
            # right-skewed distributions (e.g., PSA, CRP, Lognormal biomarkers)
            # BEFORE populating patterns, notices, qualityText, and naturalSummary
            # so every output agrees on whether raw-scale flags are skew-confounded.
            outlier_rate <- ifelse(outliers_assessed && info$n_complete > 0, outliers_found / info$n_complete, 0)
            outliers_skew_confounded <- FALSE
            log_check_rate <- NA_real_
            raw_skew_check <- NA_real_
            # The log needs strictly positive values. Percentages and counts
            # with zeros (Ki-67, mitoses, positive nodes) are checked on the
            # square-root scale instead, which is defined at zero and is also
            # the transform option that works for such data.
            skew_check_sqrt <- FALSE
            if (outliers_scored && outlier_rate > 0.05 && private$.outlier_transform == "none" && info$is_numeric) {
                clean_num <- info$variable[!is.na(info$variable)]
                raw_skew_check <- private$.computeSkewness(clean_num)
                if (length(clean_num) >= 10 && all(clean_num >= 0) &&
                    is.finite(raw_skew_check) && raw_skew_check > 1) {
                    skew_check_sqrt <- any(clean_num == 0)
                    log_x <- if (skew_check_sqrt) sqrt(clean_num) else log(clean_num)
                    z_log_vals <- private$.computeZScores(log_x)
                    z_log <- is.finite(z_log_vals) & abs(z_log_vals) > 3
                    q_log <- stats::quantile(log_x, c(0.25, 0.75))
                    iqr_log <- q_log[2] - q_log[1]
                    i_log <- .outsideIqrFences(log_x, 1.5, q_log)
                    mad_log <- stats::mad(log_x, constant = 1.4826)
                    m_log <- if (is.finite(mad_log) && mad_log > 0) abs((log_x - stats::median(log_x)) / mad_log) > 3.5 else rep(FALSE, length(log_x))
                    log_cons <- sum((as.integer(z_log) + as.integer(i_log) + as.integer(m_log)) >= 2L)
                    log_check_rate <- log_cons / length(log_x)
                    if (log_check_rate <= 0.02 || (log_check_rate <= 0.05 && log_check_rate <= 0.5 * outlier_rate)) {
                        outliers_skew_confounded <- TRUE
                    }
                }
            }

            outlier_skip_key <- if (!isTRUE(self$options$showOutliers)) {
                "option_off"
            } else if (!info$is_numeric) {
                "not_numeric"
            } else if (isTRUE(private$.outliers_no_rule)) {
                "no_rule"
            } else if (!outliers_assessed) {
                "too_few"
            } else if (outliers_informative_only) {
                "informative_only"
            } else {
                ""
            }
            outlier_not_assessed_desc <- switch(outlier_skip_key,
                option_off = .("Not assessed - the Outlier analysis option is switched off"),
                not_numeric = .("Not assessed - this is not a numeric variable"),
                too_few = .fmt(.("Not assessed - outlier detection needs at least 4 complete values and this variable has {n}"), n = info$n_complete),
                informative_only = .fmt(.("Not assessed - only single-method informative flags are available (n={n} or <2 capable methods), so they are reported but not scored"), n = info$n_complete),
                no_rule = .("Not assessed - with 10 or fewer values and heavy ties no outlier rule can be applied (Z-score unreachable, MAD zero, IQR fences not usable)"),
                "")

            list(found = outliers_found, assessed = outliers_assessed, informative_only = outliers_informative_only,
                 scored = outliers_scored, rate = outlier_rate, skew_confounded = outliers_skew_confounded,
                 log_rate = log_check_rate, raw_skewness = raw_skew_check, sqrt_scale = skew_check_sqrt,
                 skip_key = outlier_skip_key, skip_reason = outlier_not_assessed_desc)
        },

        .populateDuplicates = function(info) {
            # Enhanced duplicate analysis with categorical support
            if (info$n_complete > 0) {
                clean_var <- info$variable[!is.na(info$variable)]

                # Enhanced duplicate detection
                if (info$is_categorical) {
                    freq_table <- table(clean_var)
                    # Drop zero-count unused factor levels so duplicates agrees with
                    # distribution's Number of Categories and does not inflate caps.
                    freq_table <- freq_table[freq_table > 0]
                    freq_table_sorted <- sort(freq_table, decreasing = TRUE)
                    max_display <- min(20, length(freq_table_sorted))  # Limit display
                    self$results$duplicates$setTitle(if (length(freq_table_sorted) > max_display) {
                        .fmt(.("Value Frequencies ({n} most frequent categories)"), n = max_display)
                    } else {
                        .("Value Frequencies (all categories)")
                    })

                    for (i in seq_len(max_display)) {
                        dup_pct <- as.numeric(freq_table_sorted[i]) / info$n_complete
                        self$results$duplicates$addRow(rowKey=i, values=list(
                            value=.descriptivesCellText(names(freq_table_sorted)[i]),
                            count=as.integer(freq_table_sorted[i]),
                            percentage=dup_pct
                        ))
                    }
                    if (length(freq_table_sorted) > max_display)
                        self$results$duplicates$setNote("truncated", .fmt(
                            .("Showing the {max} most frequent of {total} categories."),
                            max = max_display, total = length(freq_table_sorted)), init = FALSE)
                } else {
                    # For numeric/other data, count duplicates using exact unique()
                    # matching rather than table() character coercion so duplicates
                    # agrees with missingVals's Unique Values on IEEE 754 doubles
                    # (e.g., 0.1 + 0.2 vs 0.3).
                    self$results$duplicates$setTitle(.("Duplicate Values"))
                    u_vals <- unique(clean_var)
                    u_counts <- tabulate(match(clean_var, u_vals))
                    dup_idx <- which(u_counts > 1L)

                    if (length(dup_idx) > 0L) {
                        ord <- order(u_counts[dup_idx], decreasing = TRUE)
                        dup_vals <- u_vals[dup_idx[ord]]
                        dup_counts <- u_counts[dup_idx[ord]]
                        max_display <- min(15L, length(dup_counts))  # Limit display

                        for (i in seq_len(max_display)) {
                            dup_pct <- dup_counts[i] / info$n_complete
                            val_label <- if (is.numeric(dup_vals)) base::format(dup_vals[i], digits = 12, trim = TRUE, scientific = FALSE) else as.character(dup_vals[i])
                            self$results$duplicates$addRow(rowKey=i, values=list(
                                value=.descriptivesCellText(val_label),
                                count=as.integer(dup_counts[i]),
                                percentage=dup_pct
                            ))
                        }
                        if (length(dup_counts) > max_display)
                            self$results$duplicates$setNote("truncated", .fmt(
                                .("Showing the {max} most frequent of {total} duplicated values."),
                                max = max_display, total = length(dup_counts)), init = FALSE)
                    } else {
                        self$results$duplicates$setNote("noDuplicates",
                            .("No duplicate values found among complete observations."), init = FALSE)
                    }
                }
            } else {
                self$results$duplicates$setNote("noDuplicates",
                    .("No complete observations available for duplicate analysis."), init = FALSE)
            }
        },

        .reviewMessage = function(additional, categorical_issues) {
            # The five score components and thresholds are unchanged. Separately
            # disclose coding and distribution findings, even with Patterns off.
            review_keys <- c("case_inconsistency", "whitespace_issues", "imbalance",
                             "moderate_cardinality", "rare_categories")
            review_findings <- unique(c(additional,
                unlist(categorical_issues[review_keys], use.names = FALSE)))
            if (length(review_findings)) {
                paste(.("The heuristic grade excludes these checks. Review before analysis."),
                      paste(review_findings, collapse = ". "))
            } else NULL
        },

        # Data Patterns table: one row per finding.
        .populatePatterns = function(info, screen, validation_results, missing_patterns, categorical_issues, clinical_issues) {
            private$.addMissingPatterns(info, missing_patterns)
            private$.addFindingPatterns(categorical_issues, clinical_issues, validation_results$warnings)

            # Few distinct values. The trigger is the COUNT of distinct values
            # (at most 10, each repeated on average at least twice), not their
            # share of n: an age in whole years has about 70 distinct values
            # at any sample size, so its share drops below any cut-off once n
            # is large although its spread is unchanged.
            if (info$is_numeric && info$n_complete > 0 && private$.fewDistinct(info$n_unique, info$n_complete)) {
                self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=if (info$n_unique == 1) list(
                    pattern=.("Data Variability"),
                    description=.fmt(.("Constant value detected: {pct}% unique values ({nuniq}/{ncomp})"),
                         pct = sprintf("%.1f", info$unique_pct), nuniq = info$n_unique, ncomp = info$n_complete),
                    recommendation=.("Investigate constant value cause")
                ) else list(
                    pattern=.("Distinct Values"),
                    description=.fmt(.("Few distinct values: {nuniq} distinct values among {ncomp} complete observations"),
                         nuniq = info$n_unique, ncomp = info$n_complete),
                    recommendation=.("If this is a coded or graded variable (for example a grade, a stage or a score), analyze it as an ordinal or nominal variable rather than as a continuous measurement")
                ))
            }

            private$.addOutlierPattern(info, screen)
            private$.addNumericPatterns(info)

            # If no patterns were found, add a general assessment
            if (self$results$patterns$rowCount == 0) {
                self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                    pattern=.("Overall Assessment"),
                    description=.("No significant data quality issues detected"),
                    recommendation=.("No action raised by these pattern checks")
                ))
            }
        },

        .addMissingPatterns = function(info, missing_patterns) {
            for (pattern_name in names(missing_patterns)) {
                pattern_label <- switch(pattern_name,
                    mcar_not_applicable = .("Missing Data: MCAR Not Applicable"),
                    clustering = .("Missing Data: Clustering"),
                    alternating = .("Missing Data: Alternating"),
                    random = .("Missing Data: No Row-Order Pattern"),
                    insufficient = .("Missing Data: Insufficient"),
                    dropout = .("Missing Data: Dropout"),
                    possible_dropout = .("Missing Data: Possible Dropout"),
                    severe = .("Missing Data: Severe"),
                    extensive = .("Missing Data: Extensive"),
                    substantial = .("Missing Data: Substantial"),
                    .fmt(.("Missing Data: {kind}"), kind = stringr::str_to_title(gsub("_", " ", pattern_name))))
                miss_rec <- if (pattern_name == "mcar_not_applicable" && info$n_missing == 0) {
                    .("No missing values present in this variable")
                } else if (info$missing_pct_raw > 15) {
                    .("Investigate missing data mechanisms")
                } else {
                    .("Document missing data pattern")
                }
                self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                    pattern=pattern_label,
                    description=missing_patterns[[pattern_name]],
                    recommendation=miss_rec
                ))
            }
            if (any(names(missing_patterns) %in% c("clustering", "alternating", "random"))) {
                self$results$patterns$setNote(
                    "runsMethodNote",
                    .("Runs test uses the exact discrete Swed-Eisenhart two-sided distance-from-mean p-value when min(n_missing, n_complete) <= 20, and the uncorrected asymptotic Wald-Wolfowitz normal approximation above 20."), init = FALSE)
            }
        },

        # Coding, clinical plausibility and validation findings.
        .addFindingPatterns = function(categorical_issues, clinical_issues, warnings) {
            # Categorical data quality patterns
            if (!is.null(categorical_issues)) {
                for (issue_name in names(categorical_issues)) {
                    self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                        pattern=private$.patternLabel(issue_name),
                        description=.descriptivesCellText(categorical_issues[[issue_name]]),
                        recommendation=if (issue_name == "balanced") "" else
                            ifelse(grepl("imbalance", issue_name),
                                            .("Consider sampling strategy or analysis method"),
                                            .("Review category definitions and data entry"))
                    ))
                }
            }

            # Clinical context validation patterns
            if (!is.null(clinical_issues) && length(clinical_issues) > 0) {
                for (issue_name in names(clinical_issues)) {
                    self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                        pattern=private$.patternLabel(issue_name),
                        description=clinical_issues[[issue_name]],
                        recommendation=.("Verify clinical plausibility and measurement units")
                    ))
                }
                # Attach the caveat to the findings themselves: a row reading
                # "Clinical Validation: Implausible Age" is a heuristic verdict,
                # and the panel that explains that is off by default.
                self$results$patterns$setNote(
                    "clinicalHeuristic",
                    paste(
                        .("<b>Clinical Validation rows are heuristic screening flags, not clinical judgements.</b>"),
                        .("Plausibility bounds come from general-population rules of thumb rather than validated reference ranges, and may not suit paediatric, ICU, oncology or athlete populations, or differing measurement methods and demographics."),
                        .("Which checks run is decided by whole-word pattern-matching the variable name for five implemented rules ('age', 'weight', 'height', 'hemoglobin', 'creatinine'), so non-standard naming can silently skip a check or apply the wrong one."),
                        .fmt(.("Units are taken from explicit unit labels in the variable name when present, or otherwise inferred from the data median (centimetres against metres, g/dL against g/L, mg/dL against {mu}mol/L); a misread unit will flag correct values as implausible."), mu = "\u{B5}"),
                        .("Confirm every flag against your own study protocol before excluding or correcting a value."),
                        sep = " "), init = FALSE)
            }

            # Data validation warnings integration
            if (length(warnings) > 0) {
                for (warning_msg in warnings) {
                    self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                        pattern=.("Data Validation Warning"),
                        description=.descriptivesCellText(warning_msg),
                        recommendation=.("Review data collection procedures")
                    ))
                }
            }
        },

        .addOutlierPattern = function(info, screen) {
            # High outlier rate pattern (aligned with Component 2 penalties,
            # notices, and skewness-confounding diagnostics)
            if (screen$scored && screen$found > 0.05 * info$n_complete) {
                outlier_rate_raw <- screen$found / info$n_complete
                outlier_rate_pct <- round(100 * outlier_rate_raw, 1)
                if (screen$skew_confounded) {
                    self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                        pattern=.("Outlier Pattern (Skewness-Confounded)"),
                        description=if (screen$sqrt_scale) {
                            .fmt(.("Raw outlier rate {raw}% ({n} values) is confounded by right skewness (drops to {log}% after square-root transform); raw-scale penalty suppressed"),
                                 raw = sprintf("%.1f", outlier_rate_pct), n = screen$found,
                                 log = sprintf("%.1f", screen$log_rate * 100))
                        } else {
                            .fmt(.("Raw outlier rate {raw}% ({n} values) is confounded by right skewness (drops to {log}% after log transform); raw-scale penalty suppressed"),
                                 raw = sprintf("%.1f", outlier_rate_pct), n = screen$found,
                                 log = sprintf("%.1f", screen$log_rate * 100))
                        },
                        recommendation=if (screen$sqrt_scale) {
                            .("Enable Square root transform under Outlier-detection transformation to screen this right-skewed variable properly (the Log transform cannot be applied because the variable contains zeros)")
                        } else {
                            .("Enable Log transform under Outlier-detection transformation to screen this right-skewed variable properly")
                        }
                    ))
                } else {
                    outlier_pattern_desc <- if (outlier_rate_raw > 0.15) {
                        .fmt(.("Very high outlier rate: {n} outliers ({pct}% of complete cases)"),
                             n = screen$found, pct = sprintf("%.1f", outlier_rate_pct))
                    } else if (outlier_rate_raw > 0.10) {
                        .fmt(.("High outlier rate: {n} outliers ({pct}% of complete cases)"),
                             n = screen$found, pct = sprintf("%.1f", outlier_rate_pct))
                    } else {
                        .fmt(.("Elevated outlier rate: {n} outliers ({pct}% of complete cases)"),
                             n = screen$found, pct = sprintf("%.1f", outlier_rate_pct))
                    }

                    self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                        pattern=.("Outlier Pattern"),
                        description=outlier_pattern_desc,
                        recommendation=.("Investigate measurement procedures and consider robust analysis methods")
                    ))
                }
            }
        },

        .addNumericPatterns = function(info) {
            # Additional patterns for numeric variables
            if (info$is_numeric && info$n_complete >= 2) {
                clean_var <- info$variable[!is.na(info$variable)]

                # Distribution shape pattern
                if (length(clean_var) > 3) {
                    info$skewness <- private$.computeSkewness(clean_var)

                    if (is.finite(info$skewness) && abs(info$skewness) >= 1) {
                        skew_desc <- if (info$skewness > 0) {
                            .fmt(.("Highly right-skewed distribution (skewness: {skew})"), skew = sprintf("%.2f", info$skewness))
                        } else {
                            .fmt(.("Highly left-skewed distribution (skewness: {skew})"), skew = sprintf("%.2f", info$skewness))
                        }
                        self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                            pattern=.("Distribution Shape"),
                            description=skew_desc,
                            recommendation=.("Consider data transformation or non-parametric methods")
                        ))
                    }
                }

                # Precision patterns
                if (all(clean_var == round(clean_var))) {
                    self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                        pattern=.("Data Precision"),
                        description=.("All values are integers (whole numbers)"),
                        recommendation=.("Verify if decimal precision is needed for analysis")
                    ))
                }

                # Concentration patterns (clustering)
                # Whole numbers (ages, counts, codes) repeat by construction;
                # only repeated decimal values hint at rounding or grouping.
                if (length(unique(clean_var)) < info$n_complete * 0.5 && length(unique(clean_var)) > 2 &&
                    !all(clean_var == round(clean_var))) {
                    concentration_pct <- round(100 * length(unique(clean_var)) / info$n_complete, 1)
                    self$results$patterns$addRow(rowKey=self$results$patterns$rowCount + 1, values=list(
                        pattern=.("Value Concentration"),
                        description=.fmt(.("Moderate value clustering: {pct}% unique values"), pct = sprintf("%.1f", concentration_pct)),
                        recommendation=.("Check for rounding, grouping, or measurement intervals")
                    ))
                }
            }
        },

        .scoreMissing = function(info) {
            issue <- NULL
            # Component 1: Missing data assessment (max penalty: 40 points)
            # Evaluated on unrounded missing_pct_raw.
            missing_penalty <- 0
            if (info$missing_pct_raw > 50) {
                missing_penalty <- 40
                issue <- .("severe missing data (>50%)")
            } else if (info$missing_pct_raw > 30) {
                missing_penalty <- 25
                issue <- .("extensive missing data (30-50%)")
            } else if (info$missing_pct_raw > 15) {
                missing_penalty <- 15
                issue <- .("substantial missing data (15-30%)")
            } else if (info$missing_pct_raw > 5) {
                missing_penalty <- 5
            }
            list(issue = issue, penalty = missing_penalty, max_penalty = 40,
                 description = .fmt(.("Missing {pct}%"), pct = info$missing_text))
        },

        .scoreOutliers = function(screen) {
            issue <- NULL
            # Component 2: Outlier assessment (max penalty: 30 points)
            # screen$rate and screen$skew_confounded were computed above right
            # after .populateOutlierAnalysis() so patterns, notices, qualityText,
            # and naturalSummary stay mutually consistent.
            outlier_penalty <- 0
            if (screen$scored && !screen$skew_confounded) {
                if (screen$rate > 0.15) {
                    outlier_penalty <- 30
                    issue <- .("very high outlier rate (>15%)")
                } else if (screen$rate > 0.10) {
                    outlier_penalty <- 20
                    issue <- .("high outlier rate (10-15%)")
                } else if (screen$rate > 0.05) {
                    outlier_penalty <- 10
                    issue <- .("elevated outlier rate (5-10%)")
                }
            }
            list(
                issue = issue, penalty = outlier_penalty, max_penalty = 30,
                description = if (screen$skew_confounded && screen$sqrt_scale) {
                    .fmt(.("Raw rate {raw}% confounded by right skew ({log}% after square-root transform; penalty suppressed - use Square root transform)"),
                         raw = sprintf("%.1f", screen$rate * 100), log = sprintf("%.1f", screen$log_rate * 100))
                } else if (screen$skew_confounded) {
                    .fmt(.("Raw rate {raw}% confounded by right skew ({log}% after log transform; penalty suppressed - use Log transform)"),
                         raw = sprintf("%.1f", screen$rate * 100), log = sprintf("%.1f", screen$log_rate * 100))
                } else if (screen$scored) {
                    .fmt(.("Outlier rate {pct}%"), pct = sprintf("%.1f", screen$rate * 100))
                } else {
                    screen$skip_reason
                })
        },

        .scoreVariability = function(info) {
            issue <- NULL
            # Component 3: Variability assessment (max penalty: 25 points)
            # Penalizes any constant variable (info$n_unique == 1), including constant
            # categorical columns which carry zero information; multi-level
            # categorical variables (info$n_unique >= 2) are not penalized.
            variability_penalty <- 0
            if (info$n_complete > 0 && info$n_unique == 1) {
                variability_penalty <- 25
                issue <- .("no variability (a single distinct value)")
            }
            list(
                issue = issue, penalty = variability_penalty, max_penalty = 25,
                description = if (info$n_complete == 0) {
                    .("Not assessed - no complete observations")
                } else if (info$n_unique == 1 && info$n_complete == 1) {
                    .("Constant: 1 distinct value across 1 complete observation")
                } else if (info$n_unique == 1) {
                    .fmt(.("Constant: 1 distinct value across {n} complete observations"), n = info$n_complete)
                } else if (info$is_categorical) {
                    .("Not assessed - categorical variable")
                } else {
                    .fmt(.("{nuniq} distinct values across {n} complete observations"), nuniq = info$n_unique, n = info$n_complete)
                })
        },

        .scoreClinical = function(clinical_issues) {
            issue <- NULL
            # Component 4: Clinical validity assessment (max penalty: 20 points, if enabled)
            clinical_penalty <- 0
            if (length(clinical_issues) > 0) {
                clinical_penalty <- min(20, length(clinical_issues) * 5)
                if (length(clinical_issues) == 1L) {
                    issue <- .("clinical plausibility issue (1 check failed)")
                } else {
                    issue <- .fmt(.("clinical plausibility issues ({n} checks failed)"), n = length(clinical_issues))
                }
            }
            clinical_desc <- if (!isTRUE(private$.clinical_assessed)) {
                switch(private$.clinical_skip_reason,
                    not_numeric = .("Not assessed - this is not a numeric variable"),
                    option_off  = .("Not assessed - the Clinical plausibility checks option is switched off"),
                    no_complete = .("Not assessed - no complete observations"),
                    unit        = .("Not assessed - the unit label is unsupported or ambiguous. Verify the recorded units before applying a plausibility rule."),
                    no_rule     = .("Not assessed - no plausibility rule matches this variable name (implemented rules: age, weight, height, hemoglobin, creatinine)"),
                    .("Not assessed"))
            } else if (length(clinical_issues) == 1L) {
                # One whole sentence per rule, so the rule name is translated.
                switch(private$.clinical_rule,
                    age = .("1 plausibility check failed: age rule"),
                    weight = .("1 plausibility check failed: weight rule"),
                    height = .("1 plausibility check failed: height rule"),
                    hemoglobin = .("1 plausibility check failed: hemoglobin rule"),
                    creatinine = .("1 plausibility check failed: creatinine rule"),
                    .fmt(.("1 plausibility check failed: {rule} rule"),
                         rule = private$.clinical_rule))
            } else {
                n_failed <- length(clinical_issues)
                switch(private$.clinical_rule,
                    age = .fmt(.("{n} plausibility checks failed: age rule"), n = n_failed),
                    weight = .fmt(.("{n} plausibility checks failed: weight rule"), n = n_failed),
                    height = .fmt(.("{n} plausibility checks failed: height rule"), n = n_failed),
                    hemoglobin = .fmt(.("{n} plausibility checks failed: hemoglobin rule"), n = n_failed),
                    creatinine = .fmt(.("{n} plausibility checks failed: creatinine rule"), n = n_failed),
                    .fmt(.("{n} plausibility checks failed: {rule} rule"),
                         n = n_failed, rule = private$.clinical_rule))
            }
            list(issue = issue, penalty = clinical_penalty, max_penalty = 20,
                 description = clinical_desc)
        },

        .scoreSampleSize = function(info) {
            issue <- NULL
            # Component 5: Sample size assessment (max penalty: 30 points)
            # Evaluated on effective complete observations (info$n_complete).
            sample_penalty <- 0
            if (info$n_complete < 10) {
                sample_penalty <- 30
                issue <- .("very small complete sample size (n<10)")
            } else if (info$n_complete < 30) {
                sample_penalty <- 15
                issue <- .("small complete sample size (n<30)")
            } else if (info$n_complete < 50) {
                sample_penalty <- 5
            }
            sample_desc <- if (info$n_missing > 0) {
                .fmt(.("n={ncomp} complete of {ntot}"), ncomp = info$n_complete, ntot = info$n_total)
            } else {
                .fmt(.("n={n}"), n = info$n_complete)
            }
            list(issue = issue, penalty = sample_penalty, max_penalty = 30,
                 description = sample_desc)
        },

        # IMPROVED: Transparent heuristic quality scoring. Starts at 100; each component deducts its penalty (`score`).
        .scoreQuality = function(info, screen, clinical_issues) {
            components <- list(
                missing = private$.scoreMissing(info),
                outliers = private$.scoreOutliers(screen),
                variability = private$.scoreVariability(info),
                clinical = private$.scoreClinical(clinical_issues),
                sample_size = private$.scoreSampleSize(info))
            quality_score <- 100 - sum(vapply(components, `[[`, numeric(1), "penalty"))

            # Convert score to letter grade
            if (quality_score >= 90) {
                quality_grade <- "A"
            } else if (quality_score >= 80) {
                quality_grade <- "B"
            } else if (quality_score >= 70) {
                quality_grade <- "C"
            } else {
                quality_grade <- "D"
            }

            # The grade fell because few values are complete, not because of the
            # recorded values: the sample-size deduction is the only one apart
            # from at most the 5-point missing-data step.
            size_driven <- components$sample_size$penalty > 0 && components$clinical$penalty == 0 && screen$found == 0 &&
                (100 - quality_score - components$sample_size$penalty) <= 5

            # Soften presentation: show band instead of precise /100 score
            score_band <- if (quality_score >= 90) {
                .("Excellent (90-100)")
            } else if (quality_score >= 80) {
                .("Good (80-89)")
            } else if (quality_score >= 70) {
                .("Fair (70-79)")
            } else {
                .("Poor (<70)")
            }

            list(grade = quality_grade, points = quality_score, band = score_band, size_driven = size_driven,
                 issues = unlist(lapply(components, `[[`, "issue"), use.names = FALSE), components = components)
        },

        .qualityNotices = function(info, screen, score, clinical_issues, review_msg) {
            # Collect structured quality threshold notices for native rendering
            # in priority order (STRONG_WARNING -> WARNING -> INFO).
            quality_notices_html <- list()
            .noticeBox <- function(level, msg) {
                list(type = level, content = msg)
            }

            # STRONG_WARNING / WARNING: missing data thresholds aligned with
            # missingVals, patterns, and Component 1 (>50% Severe, >30% Extensive, >15% Substantial)
            if (info$missing_pct_raw > 50) {
                quality_notices_html$severeMissing <- .noticeBox("STRONG_WARNING", sprintf(
                    .("Severe missing data: %s%% missing values. Results may be unreliable; investigate missing data mechanisms (MCAR/MAR/MNAR) before analysis."),
                    info$missing_text))
            } else if (info$missing_pct_raw > 30) {
                quality_notices_html$severeMissing <- .noticeBox("STRONG_WARNING", sprintf(
                    .("Extensive missing data: %s%% missing values. Results may be unreliable; investigate missing data mechanisms (MCAR/MAR/MNAR) and plan imputation before analysis."),
                    info$missing_text))
            } else if (info$missing_pct_raw > 15) {
                quality_notices_html$substantialMissing <- .noticeBox("WARNING", sprintf(
                    .("Substantial missing data: %s%% missing values. Consider sensitivity analysis with multiple imputation methods."),
                    info$missing_text))
            }

            # Outlier rate notices (gated on screen$scored; skewness-confounded
            # right-skewed biomarkers get a targeted transform recommendation).
            if (!screen$scored) {
                # no outlier-rate alert
            } else if (screen$skew_confounded) {
                quality_notices_html$skewConfoundedOutliers <- .noticeBox("WARNING", sprintf(
                    if (screen$sqrt_scale) {
                        .("Skewness-confounded outlier rate: %.1f%% raw vs %.1f%% after square-root transform (skewness = %.2f). Raw-scale outlier penalty suppressed; enable Square root transform under Outlier-detection transformation to screen this right-skewed variable properly (the Log transform cannot be applied because the variable contains zeros).")
                    } else {
                        .("Skewness-confounded outlier rate: %.1f%% raw vs %.1f%% after log transform (skewness = %.2f). Raw-scale outlier penalty suppressed; enable Log transform under Outlier-detection transformation to screen this right-skewed variable properly.")
                    },
                    screen$rate * 100, screen$log_rate * 100, screen$raw_skewness))
            } else if (screen$rate > 0.15) {
                quality_notices_html$veryHighOutliers <- .noticeBox("STRONG_WARNING", sprintf(
                    .("Very high outlier rate: %.1f%% of complete cases flagged as outliers. Verify measurement procedures and consider robust analysis methods."),
                    screen$rate * 100))
            } else if (screen$rate > 0.10) {
                quality_notices_html$highOutliers <- .noticeBox("WARNING", sprintf(
                    .("High outlier rate: %.1f%% of complete cases flagged as outliers. Review each outlier for data entry errors and clinical plausibility."),
                    screen$rate * 100))
            }

            # STRONG_WARNING: Very small complete sample (info$n_complete < 10)
            if (info$n_complete < 10 && info$n_total == 1) {
                quality_notices_html$verySmallSample <- .noticeBox("STRONG_WARNING", sprintf(
                    .("Very small sample size (n=%d complete of 1 row). Statistical analyses unreliable; outlier detection is informative-only or unavailable. Consider collecting additional data."),
                    info$n_complete))
            } else if (info$n_complete < 10) {
                quality_notices_html$verySmallSample <- .noticeBox("STRONG_WARNING", sprintf(
                    .("Very small sample size (n=%d complete of %d rows). Statistical analyses unreliable; outlier detection is informative-only or unavailable. Consider collecting additional data."),
                    info$n_complete, info$n_total))
            } else if (info$n_complete < 30) {
                quality_notices_html$smallSample <- .noticeBox("WARNING", sprintf(
                    .("Small sample size (n=%d complete of %d rows). Use appropriate methods for small samples and consider collecting additional data for robust analysis."),
                    info$n_complete, info$n_total))
            }

            # STRONG_WARNING: constant variable (numeric or categorical).
            if (score$components$variability$penalty == 25 && info$n_complete == 1) {
                quality_notices_html$extremeLowVar <- .noticeBox("STRONG_WARNING",
                    .("No variability can be assessed: the variable has 1 complete observation. Collect more data or review the data collection procedure."))
            } else if (score$components$variability$penalty == 25) {
                quality_notices_html$extremeLowVar <- .noticeBox("STRONG_WARNING", sprintf(
                    .("No variability: all %d complete observations hold the same value. Investigate the constant value or the data collection procedure."),
                    info$n_complete))
            }

            # WARNING: Clinical plausibility issues (if enabled and issues found)
            if (self$options$clinicalValidation && length(clinical_issues) > 0) {
                clin_notice_msg <- if (length(clinical_issues) == 1L) {
                    .("Clinical plausibility issue: 1 validation check failed. Verify measurement units and clinical plausibility before analysis.")
                } else {
                    .fmt(.("Clinical plausibility issues: {n} validation checks failed. Verify measurement units and clinical plausibility before analysis."),
                         n = length(clinical_issues))
                }
                quality_notices_html$clinicalIssues <- .noticeBox("WARNING", clin_notice_msg)
            }

            # INFO: Analysis complete with quality summary (complete translatable
            # sentences, avoiding fragment splices for non-English word order).
            if (!is.null(review_msg))
                quality_notices_html$review <- .noticeBox("WARNING", review_msg)
            quality_notices_html$analysisComplete <- .noticeBox("INFO", private$.completionMessage(info, screen, score, review_msg))

            # Render notices in strict priority order: STRONG_WARNING -> WARNING -> INFO
            priority_order <- c(
                'severeMissing', 'veryHighOutliers', 'verySmallSample', 'extremeLowVar',
                'substantialMissing', 'highOutliers', 'skewConfoundedOutliers',
                'smallSample', 'clinicalIssues', 'review', 'analysisComplete'
            )
            rendered <- list()
            for (name in priority_order) {
                if (!is.null(quality_notices_html[[name]])) {
                    rendered[[length(rendered) + 1L]] <- quality_notices_html[[name]]
                }
            }
            rendered
        },

        .completionMessage = function(info, screen, score, review_msg) {
            complete_base <- if (!is.null(review_msg) && info$n_complete == 1) {
                .fmt(.("Quality assessment completed for 1 complete observation out of {ntot}. Grade {grade} covers only the scored components."),
                     ntot = info$n_total, grade = score$grade)
            } else if (!is.null(review_msg)) {
                .fmt(.("Quality assessment completed for {ncomp} complete observations out of {ntot}. Grade {grade} covers only the scored components."),
                     ntot = info$n_total, ncomp = info$n_complete, grade = score$grade)
            } else if (score$points >= 90) {
                .fmt(.("Quality assessment completed: {ntot} observations ({ncomp} complete). Overall quality: Excellent (Grade A). Note: Scoring is heuristic-based; review component breakdown for details."),
                     ntot = info$n_total, ncomp = info$n_complete)
            } else if (score$points >= 80) {
                .fmt(.("Quality assessment completed: {ntot} observations ({ncomp} complete). Overall quality: Good (Grade B). Note: Scoring is heuristic-based; review component breakdown for details."),
                     ntot = info$n_total, ncomp = info$n_complete)
            } else if (score$points >= 70) {
                .fmt(.("Quality assessment completed: {ntot} observations ({ncomp} complete). Overall quality: Fair (Grade C). Note: Scoring is heuristic-based; review component breakdown for details."),
                     ntot = info$n_total, ncomp = info$n_complete)
            } else if (info$n_total == 1) {
                # A single row always scores below 70, so only this grade needs the singular.
                .fmt(.("Quality assessment completed: 1 observation ({ncomp} complete). Overall quality: Poor (Grade D). Note: Scoring is heuristic-based; review component breakdown for details."),
                     ncomp = info$n_complete)
            } else {
                .fmt(.("Quality assessment completed: {ntot} observations ({ncomp} complete). Overall quality: Poor (Grade D). Note: Scoring is heuristic-based; review component breakdown for details."),
                     ntot = info$n_total, ncomp = info$n_complete)
            }
            if (screen$scored) {
                complete_base
            } else if (!screen$assessed) {
                paste(complete_base,
                      .("Outlier screening did not run for this variable, so the grade excludes it and says nothing about extreme values."))
            } else {
                paste(complete_base,
                      .("Outlier flags here are informative-only, so the grade excludes them."))
            }
        },

        .buildQualityText = function(info, screen, score, validation_results, categorical_issues, missing_patterns, clinical_issues, review_msg) {
            # IMPROVED: Transparent heuristic quality summary with softened presentation
            banner_rule <- "\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}\u{2550}"
            header <- paste0(
                banner_rule, "\n",
                "   ", .fmt(.("Data quality assessment for '{var}'"), var = info$var_name), "\n",
                banner_rule, "\n\n")
            footer <- paste0(
                "\n",
                banner_rule, "\n",
                .("Generated by ClinicoPath Data Quality Assessment Module"), "\n",
                .fmt(.("Assessment Date: {date}"), date = as.character(Sys.Date())), "\n",
                banner_rule)
            paste0(
                header,
                private$.scoreText(score),
                private$.characteristicsText(info, missing_patterns),
                if (info$is_numeric && info$n_complete >= 2) private$.distributionText(info, screen),
                private$.categoryText(info, categorical_issues),
                private$.recommendationText(info, screen, score, review_msg),
                private$.actionText(info, screen, score, clinical_issues),
                private$.validationText(validation_results),
                private$.limitationText(info, screen, clinical_issues),
                footer)
        },

        .scoreText = function(score) {
            quality_text <- ""
            quality_text <- paste0(
                quality_text,
                .("Heuristic quality"), ": ",
                .fmt(.("Grade {grade}"), grade = score$grade), " - ", score$band, "\n\n",
                .("Important: This is a heuristic (rule-of-thumb) assessment, not a validated metric."), "\n",
                .("The score uses arbitrary thresholds. Apply clinical judgment, not automated rules."), "\n\n")

            # Show scoring breakdown for transparency
            pts_lbl <- .("pts")
            quality_text <- paste0(
                quality_text,
                .("Scoring breakdown"), " (", .("shows penalty applied / maximum penalty"), "):\n",
                sprintf("\u{2022} %-18s -%2d / %2d %s  (%s)\n",
                        paste0(.("Missing Data"), ":"),
                        score$components$missing$penalty,
                        score$components$missing$max_penalty,
                        pts_lbl,
                        score$components$missing$description),
                sprintf("\u{2022} %-18s -%2d / %2d %s  (%s)\n",
                        paste0(.("Outliers"), ":"),
                        score$components$outliers$penalty,
                        score$components$outliers$max_penalty,
                        pts_lbl,
                        score$components$outliers$description),
                sprintf("\u{2022} %-18s -%2d / %2d %s  (%s)\n",
                        paste0(.("Variability"), ":"),
                        score$components$variability$penalty,
                        score$components$variability$max_penalty,
                        pts_lbl,
                        score$components$variability$description),
                sprintf("\u{2022} %-18s -%2d / %2d %s  (%s)\n",
                        paste0(.("Clinical Checks"), ":"),
                        score$components$clinical$penalty,
                        score$components$clinical$max_penalty,
                        pts_lbl,
                        score$components$clinical$description),
                sprintf("\u{2022} %-18s -%2d / %2d %s  (%s)\n",
                        paste0(.("Sample Size"), ":"),
                        score$components$sample_size$penalty,
                        score$components$sample_size$max_penalty,
                        pts_lbl,
                        score$components$sample_size$description),
                "                     \u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\u{2500}\n",
                sprintf("%-20s %s - %s\n\n",
                        paste0(.("Heuristic grade"), ":"),
                        score$grade, score$band))

            # The clinical component can remove up to 20 points from the headline
            # grade on the strength of hard-coded reference ranges, a unit system
            # that may have been guessed, and pattern-matching on the variable NAME.
            # "Caveats & assumptions" spells this out but is off by default, while
            # clinical checks are on by default - so a user can be handed a lowered
            # grade with nothing to tell them what produced it. Placed after the
            # grade so it does not break up the component breakdown above.
            if (isTRUE(self$options$clinicalValidation) &&
                score$components$clinical$penalty > 0) {
                clinical_note <- .fmt(
                    .("This component cost {points} points. Plausibility bounds are general-population rules of thumb, not validated reference ranges, so they may not suit paediatric, ICU, oncology or athlete populations. Which checks run is decided by matching the variable name, so non-standard naming can skip a check or apply the wrong one, and units were taken from explicit unit labels in the variable name when present, or otherwise inferred from the data median. Confirm each flag against your study protocol before acting on it."),
                    points = score$components$clinical$penalty)
                # Wrapping and indentation are applied here, never inside .()
                quality_text <- paste0(quality_text,
                    "  ", .("Note on the clinical penalty"), "\n",
                    paste(strwrap(clinical_note, width = 78, prefix = "  "),
                          collapse = "\n"),
                    "\n\n")
            }
            quality_text
        },

        .characteristicsText = function(info, missing_patterns) {
            quality_text <- ""
            # Variable type and basic characteristics
            var_type_desc <- if (info$is_numeric) {
                .("Numeric/Continuous")
            } else if (info$is_categorical) {
                .("Categorical/Factor")
            } else {
                .("Other")
            }
            quality_text <- paste0(
                quality_text,
                .("Variable characteristics"), ":\n",
                "\u{2022} ", .("Variable Type:"), " ", var_type_desc, "\n",
                "\u{2022} ", .fmt(.("Total Observations: {n}"), n = info$n_total), "\n",
                "\u{2022} ", .fmt(.("Complete Cases: {n} ({pct}%)"), n = info$n_complete, pct = info$complete_text), "\n",
                "\u{2022} ", .fmt(.("Unique Values: {n} ({pct}% of complete cases)"), n = info$n_unique, pct = sprintf("%.1f", info$unique_pct)), "\n\n")

            # Completeness assessment
            quality_text <- paste0(
                quality_text,
                .("Completeness assessment"), ":\n",
                "\u{2022} ", .fmt(.("Missing Data Rate: {pct}% ({nmiss}/{ntot} observations)"),
                                  pct = info$missing_text, nmiss = info$n_missing, ntot = info$n_total), "\n",
                "\u{2022} ", .("Completeness Grade:"), " ", private$.interpretMissing(info$missing_pct_raw, info$n_missing), "\n")

            # Add missing pattern information if available
            # Print each detected pattern's DESCRIPTION. This used to print
            # names(missing_patterns)[1], the internal list key, so the reader saw
            # "Missing Pattern: mcar_not_applicable" or "clustering" - and every
            # pattern after the first was silently dropped, which with the MCAR
            # explanation switched on hid the runs-test result entirely.
            if (info$n_missing > 0 && self$options$showPatterns) {
                miss_pat_lbl <- .("Missing Pattern:")
                for (pattern_text in missing_patterns) {
                    quality_text <- paste0(quality_text,
                        paste(strwrap(paste0("\u{2022} ", miss_pat_lbl, " ", pattern_text),
                                      width = 78, exdent = 2),
                              collapse = "\n"),
                        "\n")
                }
            }
            quality_text <- paste0(quality_text, "\n")
            quality_text
        },

        # Distribution and accuracy assessment of a numeric variable.
        .distributionText = function(info, screen) {
            quality_text <- ""
            clean_var <- info$variable[!is.na(info$variable)]
            mean_val <- mean(clean_var)
            sd_val <- private$.computeSD(clean_var)
            mad_val <- stats::mad(clean_var, constant = 1.4826)

            # FIXED: Apply cvMinMean guard consistently
            cv_min_mean <- self$options$cvMinMean
            cv_valid <- abs(mean_val) >= cv_min_mean
            cv <- if (cv_valid && mean_val != 0) {
                abs(sd_val / mean_val) * 100
            } else {
                NA
            }
            skewness <- info$skewness
            has_neg_qt <- any(clean_var < 0)

            quality_text <- paste0(
                quality_text,
                .("Distribution assessment"), ":\n",
                "\u{2022} ", .fmt(.("Central Tendency: Mean = {mean}, Median = {median}"),
                                  mean = private$.fmtNum(mean_val, 3L),
                                  median = private$.fmtNum(stats::median(clean_var), 3L)), "\n")

            # Show CV or explain suppression
            if (has_neg_qt) {
                quality_text <- paste0(quality_text, "\u{2022} ",
                    .fmt(.("Variability: SD = {sd}, MAD = {mad} (CV not reported: negative values, so not a ratio scale)"),
                         sd = private$.fmtNum(sd_val, 3L), mad = private$.fmtNum(mad_val, 3L)), "\n")
            } else if (!is.na(cv)) {
                var_line <- .fmt(.("Variability: SD = {sd}, MAD = {mad}, CV = {cv}%"),
                         sd = private$.fmtNum(sd_val, 3L), mad = private$.fmtNum(mad_val, 3L),
                         cv = sprintf("%.1f", cv))
                quality_text <- paste0(quality_text, "\u{2022} ", var_line, "\n")
            } else {
                var_line <- if (mean_val == 0) {
                    .fmt(.("Variability: SD = {sd}, MAD = {mad} (CV suppressed: mean is zero)"),
                         sd = private$.fmtNum(sd_val, 3L), mad = private$.fmtNum(mad_val, 3L))
                } else {
                    .fmt(.("Variability: SD = {sd}, MAD = {mad} (CV suppressed: |mean| < {min_mean})"),
                         sd = private$.fmtNum(sd_val, 3L), mad = private$.fmtNum(mad_val, 3L),
                         min_mean = sprintf("%.3f", cv_min_mean))
                }
                quality_text <- paste0(quality_text, "\u{2022} ", var_line, "\n")
            }

            if (is.finite(skewness)) {
                quality_text <- paste0(
                    quality_text,
                    "\u{2022} ", .("Distribution Shape:"), " ", private$.interpretSkewness(skewness),
                    " (", .fmt(.("skewness = {skew}"), skew = sprintf("%.2f", skewness)), ")\n")
            } else {
                quality_text <- paste0(
                    quality_text,
                    "\u{2022} ", .("Distribution Shape:"), " ", private$.interpretSkewness(skewness), "\n")
            }

            paste0(quality_text, private$.outlierText(info, screen), "\n")
        },

        .outlierText = function(info, screen) {
            quality_text <- ""
            if (!screen$assessed) {
                quality_text <- paste0(quality_text, "\u{2022} ", .("Outliers:"), " ", screen$skip_reason, "\n")
            } else if (screen$found > 0) {
                if (screen$informative_only) {
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .fmt(.("Outliers Detected: {n} ({pct}% of complete cases; informative-only, not scored)"),
                                          n = screen$found, pct = sprintf("%.1f", 100 * screen$rate)), "\n")
                } else if (screen$skew_confounded && screen$sqrt_scale) {
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .fmt(.("Outliers Detected (raw scale): {n} ({raw}% raw vs {log}% after square-root transform; skewness-confounded, penalty suppressed - switch to Square root transform)"),
                                          n = screen$found, raw = sprintf("%.1f", 100 * screen$rate),
                                          log = sprintf("%.1f", 100 * screen$log_rate)), "\n")
                } else if (screen$skew_confounded) {
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .fmt(.("Outliers Detected (raw scale): {n} ({raw}% raw vs {log}% after log transform; skewness-confounded, penalty suppressed - switch to Log transform)"),
                                          n = screen$found, raw = sprintf("%.1f", 100 * screen$rate),
                                          log = sprintf("%.1f", 100 * screen$log_rate)), "\n")
                } else {
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .fmt(.("Outliers Detected: {n} ({pct}% of complete cases)"),
                                          n = screen$found, pct = sprintf("%.1f", 100 * screen$rate)), "\n")
                }
            } else {
                m_qt <- private$.outlier_capable_methods
                if (m_qt < private$.outlier_n_methods && m_qt == 1L && private$.outlier_iqr_degenerate) {
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .("Outliers: no value flagged by the 1 capable method, the Z-score (the IQR rule is not usable here and MAD is zero)"), "\n")
                } else if (m_qt < private$.outlier_n_methods && m_qt == 1L) {
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .("Outliers: no value flagged by the 1 capable method (Z-score unreachable at n<=10 and MAD is zero)"), "\n")
                } else if (m_qt < private$.outlier_n_methods) {
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .fmt(.("Outliers: no value flagged by {k} or more of the {m} capable methods (Z-score unreachable at n<=10)"),
                                          k = if (screen$informative_only) 1L else 2L, m = m_qt), "\n")
                } else {
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .fmt(.("Outliers: no value flagged by {k} or more of the {m} methods that ran"),
                                          k = if (screen$informative_only) 1L else 2L, m = private$.outlier_n_methods), "\n")
                }
                quality_text <- paste0(
                    quality_text,
                    paste(strwrap(
                        .("This does not establish that the variable is free of erroneous values; these methods find isolated extreme values, not miscoded values inside the observed range."),
                        width = 78, prefix = "  "), collapse = "\n"), "\n")
            }
            quality_text
        },

        .categoryText = function(info, categorical_assessment) {
            if (!info$is_categorical || info$n_complete == 0) return("")
            quality_text <- ""
            quality_text <- paste0(
                quality_text,
                .("Categorical data assessment"), ":\n",
                "\u{2022} ", .fmt(.("Number of Categories: {n}"), n = info$n_unique), "\n")

            if (!is.null(categorical_assessment)) {
                if (!is.null(categorical_assessment$balanced)) {
                    quality_text <- paste0(quality_text, "\u{2022} ", .("Category Balance: Good"), "\n")
                } else if (!is.null(categorical_assessment$moderate_imbalance)) {
                    quality_text <- paste0(quality_text, "\u{2022} ", .("Category Balance: Moderate imbalance detected"), "\n")
                } else if (!is.null(categorical_assessment$imbalance)) {
                    quality_text <- paste0(quality_text, "\u{2022} ", .("Category Balance: Severe imbalance detected"), "\n")
                }
            }
            quality_text <- paste0(quality_text, "\n")
            quality_text
        },

        .recommendationText = function(info, screen, score, review_msg) {
            quality_text <- ""
            # Quality issues summary
            if (length(score$issues) > 0) {
                quality_text <- paste0(quality_text, .("Quality concerns identified"), ":\n")
                for (issue in score$issues) {
                    quality_text <- paste0(quality_text, sprintf("\u{2022} %s\n", stringr::str_to_sentence(issue)))
                }
                quality_text <- paste0(quality_text, "\n")
            }

            # Enhanced recommendations based on grade and context
            quality_text <- paste0(quality_text, .("Recommendations"), ":\n")

            if (!is.null(review_msg)) {
                quality_text <- paste0(quality_text, review_msg, "\n")
            } else if (score$grade == "A") {
                quality_text <- paste0(
                    quality_text,
                    .("Interpretation: High-Quality Data (by heuristic rules)"), "\n",
                    # A grade A can still carry listed concerns (an outlier rate of
                    # 5-10% costs 10 points and leaves the score at 90).
                    if (length(score$issues) > 0) {
                        paste0("\u{2022} ", .("The concerns listed above cost too few points to lower the grade; review them before analysis"), "\n")
                    } else if (screen$found > 0) {
                        paste0("\u{2022} ", .("The grade does not rule out problems in the flagged observations."), "\n")
                    } else {
                        paste0("\u{2022} ", .("No issue was found by the checks that ran; the grade does not assess distribution shape"), "\n",
                               "\u{2022} ", .("Few quality concerns based on automated checks"), "\n")
                    },
                    "\u{2022} ", .("Document this quality assessment in study methods"), "\n",
                    "\u{2022} ", .("Consider as baseline for quality monitoring"), "\n")
                if (screen$scored && screen$found > 0 && score$components$outliers$penalty == 0)
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .("The outlier screen flagged values that the grade does not penalize at this rate; verify them before analysis"), "\n")

            } else if (score$grade == "B") {
                quality_text <- paste0(
                    quality_text,
                    .("Interpretation: Good Quality with Minor Issues (by heuristic rules)"), "\n",
                    "\u{2022} ", .("Data likely suitable for analysis with documented limitations"), "\n",
                    "\u{2022} ", .("Note identified issues in study methods section"), "\n",
                    "\u{2022} ", .("Consider sensitivity analyses for robust conclusions"), "\n",
                    "\u{2022} ", .("Monitor quality trends in ongoing data collection"), "\n")

            } else if (score$size_driven) {
                quality_text <- paste0(
                    quality_text,
                    .("Interpretation: Grade Lowered by Sample Size (by heuristic rules)"), "\n",
                    "\u{2022} ", if (info$n_complete == 1L) .("Only 1 complete value is available, so estimates are imprecise")
                                 else .fmt(.("Only {n} complete values are available, so estimates are imprecise"), n = info$n_complete), "\n",
                    "\u{2022} ", .("The sample-size deduction does not point to errors in the recorded values"), "\n",
                    "\u{2022} ", .("Report confidence intervals and treat the results as exploratory"), "\n",
                    "\u{2022} ", .("Document this quality assessment in study methods"), "\n")

            } else if (score$grade == "C") {
                quality_text <- paste0(
                    quality_text,
                    .("Interpretation: Quality Concerns Detected (by heuristic rules)"), "\n",
                    "\u{2022} ", .("Data quality issues may affect analysis validity"), "\n",
                    "\u{2022} ", .("Review specific issues below and consider cleaning"), "\n",
                    "\u{2022} ", .("Perform sensitivity analyses to assess impact"), "\n",
                    "\u{2022} ", .("Consult with data management or statistician"), "\n",
                    "\u{2022} ", .("Document all cleaning decisions and rationale"), "\n")

            } else {
                quality_text <- paste0(
                    quality_text,
                    .("Interpretation: Significant Quality Issues (by heuristic rules)"), "\n",
                    "\u{2022} ", .("Major data quality concerns may threaten validity"), "\n",
                    "\u{2022} ", .("Caution: Analysis may produce unreliable results"), "\n",
                    "\u{2022} ", .("Investigate root causes of quality problems"), "\n",
                    "\u{2022} ", .("Consider whether data can be salvaged or need re-collection"), "\n",
                    "\u{2022} ", .("Consult with senior investigator before proceeding"), "\n")
            }
            quality_text
        },

        .actionText = function(info, screen, score, clinical_issues) {
            # Specific actionable recommendations (header printed only when non-empty)
            specific_actions <- character()

            if (info$n_complete == 0L) {
                specific_actions <- c(specific_actions,
                    paste0("\u{2022} ", .("No observed values are available. Check the source records, import settings and data collection procedures before using this variable.")))
            } else if (info$missing_pct_raw > 15) {
                specific_actions <- c(specific_actions,
                    paste0("\u{2022} ", .("Missing data: Investigate missing data mechanisms (MCAR/MAR/MNAR)")),
                    paste0("\u{2022} ", .("Missing data: Consider multiple imputation methods for sensitivity analysis")))
            }

            if (screen$found > 0) {
                if (screen$skew_confounded && screen$sqrt_scale) {
                    specific_actions <- c(specific_actions,
                        paste0("\u{2022} ", .("Outliers: Enable Square root transform under Outlier-detection transformation to separate true outliers from right skewness")))
                } else if (screen$skew_confounded) {
                    specific_actions <- c(specific_actions,
                        paste0("\u{2022} ", .("Outliers: Enable Log transform under Outlier-detection transformation to separate true outliers from right skewness")))
                } else {
                    specific_actions <- c(specific_actions,
                        paste0("\u{2022} ", .("Outliers: Review each outlier for data entry errors and clinical plausibility")),
                        paste0("\u{2022} ", .("Outliers: Consider robust analysis methods (e.g., rank-based tests)")))
                }
            }

            if (score$components$variability$penalty == 25) {
                specific_actions <- c(specific_actions,
                    paste0("\u{2022} ", .("Variability: Investigate why all complete observations share a single constant value; constant predictors cannot be used in regression or correlation models")))
            }

            if (!is.null(clinical_issues) && length(clinical_issues) > 0) {
                specific_actions <- c(specific_actions,
                    paste0("\u{2022} ", .("Clinical validation: Verify measurement units and clinical plausibility")),
                    paste0("\u{2022} ", .("Clinical validation: Review data collection procedures")))
            }

            if (info$n_complete < 30) {
                specific_actions <- c(specific_actions,
                    paste0("\u{2022} ", .("Sample size: Consider collecting additional data for robust analysis")),
                    paste0("\u{2022} ", .("Sample size: Use appropriate methods for small sample sizes")))
            }

            if (length(specific_actions) == 0L) return("")
            paste0("\n", .("Specific actions"), ":\n",
                   paste(specific_actions, collapse = "\n"), "\n")
        },

        .validationText = function(validation_results) {
            quality_text <- ""
            # Add validation warnings if present
            if (length(validation_results$warnings) > 0) {
                quality_text <- paste0(quality_text, "\n", .("Validation warnings"), ":\n")
                for (warning in validation_results$warnings) {
                    quality_text <- paste0(quality_text, sprintf("\u{2022} %s\n", warning))
                }
            }

            # Add recommendations if present
            if (length(validation_results$recommendations) > 0) {
                quality_text <- paste0(quality_text, "\n", .("Additional recommendations"), ":\n")
                for (rec in validation_results$recommendations) {
                    quality_text <- paste0(quality_text, sprintf("\u{2022} %s\n", rec))
                }
            }
            quality_text
        },

        .limitationText = function(info, screen, clinical_issues) {
            # Add context-specific limitations section
            quality_text <- paste0("\n", .("Limitations of this assessment"), ":\n\n",
                                   private$.outlierLimitationText(info, screen))

            # Missingness limitations
            if (info$n_missing > 0) {
                miss_lim <- if (info$n_missing < 5 || info$n_complete < 5) {
                    .fmt(.("Missingness: Pattern tests are heuristic (assume chronological row order); insufficient data (n_miss={nmiss}, n_complete={ncomp}) for runs test."),
                         nmiss = info$n_missing, ncomp = info$n_complete)
                } else {
                    .("Missingness: Pattern tests are heuristic (assume chronological row order); cannot definitively prove MCAR vs MAR vs MNAR mechanisms.")
                }
                quality_text <- paste0(quality_text, "\u{2022} ", miss_lim, "\n")
                if (info$n_complete > 0L && info$missing_pct_raw > 15) {
                    quality_text <- paste0(
                        quality_text,
                        "  ", .fmt(.("Warning: High missingness ({pct}%) may bias complete-case analysis; consider imputation."),
                                   pct = info$missing_text), "\n")
                }
            }

            # Clinical checks limitations
            if (self$options$clinicalValidation &&
                !is.null(clinical_issues) && length(clinical_issues) > 0) {
                quality_text <- paste0(
                    quality_text,
                    "\u{2022} ", .("Clinical checks: Hard-coded plausibility ranges may not suit all populations."), "\n",
                    "  ", .("May over-flag: pediatric, ICU, elite athletes, or diverse ethnic populations."), "\n",
                    "  ", .("Units use explicit column-name unit tags when present, otherwise inferred from the data median; manually verify flagged values."), "\n")
            }

            # Quality score limitations (always shown)
            quality_text <- paste0(
                quality_text,
                "\u{2022} ", .("Quality score: Based on arbitrary thresholds and penalties, not externally validated."), "\n",
                "  ", .("Not suitable for regulatory submissions or as standalone quality metric."), "\n",
                "  ", .("Use as initial screening tool only; review component breakdown for specific issues."), "\n")

            # CV limitations
            if (info$is_numeric && self$options$showDistribution) {
                cv_min_mean <- self$options$cvMinMean
                quality_text <- paste0(
                    quality_text,
                    "\u{2022} ", .fmt(.("CV calculation: Suppressed when |mean| < {min_mean} to avoid instability."),
                                      min_mean = sprintf("%.3f", cv_min_mean)), "\n",
                    "  ", .("Use MAD or IQR for spread when CV not reported. CV only appropriate for ratio-scale data."), "\n")
            }

            # Missingness-mechanism limitation.
            if (isTRUE(self$options$mcarTest)) {
                mcar_lim <- private$.mcarExplanation()
                quality_text <- paste0(
                    quality_text,
                    paste(strwrap(paste0("\u{2022} ", mcar_lim), width = 78, exdent = 2), collapse = "\n"), "\n")
            }

            # General limitation footer
            quality_text <- paste0(
                quality_text,
                "\n", .("Critical reminder: This is an automated screening tool to identify potential issues."), "\n",
                "   ", .("Final data quality decisions must incorporate:"), "\n",
                "   - ", .("Clinical/domain expertise for context"), "\n",
                "   - ", .("Manual verification of flagged values"), "\n",
                "   - ", .("Statistical judgment for analysis planning"), "\n",
                "   - ", .("Study-specific quality requirements"), "\n")
            quality_text
        },

        .outlierLimitationText = function(info, screen) {
            quality_text <- ""
            # Outlier detection limitations
            if (!screen$assessed) {
                quality_text <- paste0(
                    quality_text,
                    "\u{2022} ", .("Outliers"), ": ", screen$skip_reason, ".\n",
                    paste(strwrap(
                        .("The Outliers component of the grade above therefore carries no penalty, and the grade says nothing about extreme values in this variable."),
                        width = 78, prefix = "  "), collapse = "\n"), "\n")
            } else if (info$is_numeric && self$options$showOutliers) {
                if (screen$informative_only) {
                    lim_head <- if (info$n_complete < 10) {
                        .fmt(.("Outliers (n={n}): Informative only, not statistically robust."), n = info$n_complete)
                    } else {
                        .fmt(.("Outliers (n={n}, <2 capable methods): Informative only, not statistically robust."), n = info$n_complete)
                    }
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", lim_head, "\n",
                        "  ", .("Single-method flags shown for early QC; manually verify before taking action."), "\n",
                        "  ", .("These flags do not contribute to the Outliers component of the grade above."), "\n")
                } else if (screen$found > 0) {
                    transform_applied <- private$.outlier_transform %in% c("log", "sqrt")
                    lim_out <- if (transform_applied) {
                        .fmt(.("Outliers: Consensus detection on {trans}-transformed scale; assumes approximate normality."),
                             trans = private$.outlier_transform)
                    } else {
                        .("Outliers: Consensus detection; assumes approximate normality.")
                    }
                    quality_text <- paste0(quality_text, "\u{2022} ", lim_out, "\n")

                    if (!is.null(info$skewness) && is.finite(info$skewness) && abs(info$skewness) >= 1 && !transform_applied) {
                        quality_text <- paste0(
                            quality_text,
                            "  ", .fmt(.("Warning: Severe skewness ({skew}) without transform may cause Z-score false positives."),
                                       skew = round(info$skewness, 2)), "\n")
                    }
                }
                if (!is.null(private$.outlier_transform_skipped)) {
                    quality_text <- paste0(
                        quality_text,
                        "\u{2022} ", .("Outlier transform"), ": ", private$.outlier_transform_skipped, "\n")
                }
            }
            quality_text
        },

        # Natural-Language Summary (for copying to reports)
        .buildSummaryHtml = function(info, screen, score, clinical_issues, review_msg) {
            summary_html <- paste0(
                "<div style='font-family: Georgia, serif; line-height: 1.8; padding: 15px; background-color: rgba(155, 155, 155, 0.06); border-left: 4px solid #2c5aa0; color: inherit;'>",
                "<h3 style='margin-top: 0;'>", htmltools::htmlEscape(.("Data Quality Summary")), "</h3>",
                "<p><strong>", htmltools::htmlEscape(.("Variable:")), "</strong> ", htmltools::htmlEscape(info$var_name), "</p>",
                "<p><strong>", htmltools::htmlEscape(.("Overall Quality Grade:")), "</strong> ",
                htmltools::htmlEscape(score$grade), " - ", htmltools::htmlEscape(score$band),
                " (", htmltools::htmlEscape(.("heuristic scoring")), ")</p>")
            char_sentence <- private$.sampleSentence(info)
            summary_html <- paste0(summary_html, "<p>", htmltools::htmlEscape(char_sentence), " ")
            summary_html <- paste0(summary_html, private$.outlierFindingHtml(info, screen))

            if (length(clinical_issues) > 0) {
                summary_html <- paste0(
                    summary_html,
                    htmltools::htmlEscape(.fmt(
                        .("Clinical plausibility checks that failed: {n} (counted per check, not per value)."),
                        n = length(clinical_issues))), " ")
            }

            summary_html <- paste0(summary_html, "</p>")
            interp_sentence <- private$.interpretationSentence(info, screen, score, review_msg)
            summary_html <- paste0(
                summary_html,
                "<p><strong>", htmltools::htmlEscape(.("Interpretation:")), "</strong> ",
                htmltools::htmlEscape(interp_sentence), "</p>")
            recommendations <- private$.summaryRecommendations(info, screen, score, clinical_issues, review_msg)
            rec_body <- if (length(recommendations) > 0) {
                paste0(htmltools::htmlEscape(paste(recommendations, collapse = ", ")), ".")
            } else {
                htmltools::htmlEscape(.("No action was raised by the checks that ran."))
            }
            paste0(
                summary_html,
                "<p><strong>", htmltools::htmlEscape(.("Recommendations:")), "</strong> ", rec_body, "</p>",
                "<p style='font-size: 0.9em; opacity: 0.75; margin-top: 15px;'><em>",
                htmltools::htmlEscape(.("Note: This assessment uses heuristic quality rules and should be combined with clinical/domain expertise for final data quality decisions.")),
                "</em></p></div>")
        },

        .sampleSentence = function(info) {
            # Sample characteristics (3-way branch: numeric, categorical, other/date/logical)
            if (info$is_numeric && info$n_total == 1) {
                .fmt(.("This numeric variable contains 1 observation with {pct}% missing data ({nmiss}/{ntot} cases)."),
                     pct = info$missing_text, nmiss = info$n_missing, ntot = info$n_total)
            } else if (info$is_numeric) {
                .fmt(.("This numeric variable contains {n} observations with {pct}% missing data ({nmiss}/{ntot} cases)."),
                     n = info$n_total, pct = info$missing_text, nmiss = info$n_missing, ntot = info$n_total)
            } else if (info$is_categorical && info$n_unique == 1 && info$n_total == 1) {
                .fmt(.("This categorical variable contains 1 observation in 1 category with {pct}% missing data ({nmiss}/{ntot} cases)."),
                     pct = info$missing_text, nmiss = info$n_missing, ntot = info$n_total)
            } else if (info$is_categorical && info$n_unique == 1) {
                .fmt(.("This categorical variable contains {n} observations in 1 category with {pct}% missing data ({nmiss}/{ntot} cases)."),
                     n = info$n_total, pct = info$missing_text, nmiss = info$n_missing, ntot = info$n_total)
            } else if (info$is_categorical) {
                .fmt(.("This categorical variable contains {n} observations across {nuniq} unique categories with {pct}% missing data ({nmiss}/{ntot} cases)."),
                     n = info$n_total, nuniq = info$n_unique, pct = info$missing_text, nmiss = info$n_missing, ntot = info$n_total)
            } else if (info$n_unique == 1 && info$n_total == 1) {
                .fmt(.("This non-numeric variable (date, date-time, or logical) contains 1 observation (1 distinct value) with {pct}% missing data ({nmiss}/{ntot} cases)."),
                     pct = info$missing_text, nmiss = info$n_missing, ntot = info$n_total)
            } else if (info$n_unique == 1) {
                .fmt(.("This non-numeric variable (date, date-time, or logical) contains {n} observations (1 distinct value) with {pct}% missing data ({nmiss}/{ntot} cases)."),
                     n = info$n_total, pct = info$missing_text, nmiss = info$n_missing, ntot = info$n_total)
            } else {
                .fmt(.("This non-numeric variable (date, date-time, or logical) contains {n} observations ({nuniq} distinct values) with {pct}% missing data ({nmiss}/{ntot} cases)."),
                     n = info$n_total, nuniq = info$n_unique, pct = info$missing_text, nmiss = info$n_missing, ntot = info$n_total)
            }
        },

        .outlierFindingHtml = function(info, screen) {
            summary_html <- ""
            # Key findings (disclose explicitly when outlier screening did not run
            # or when raw-scale outlier counts were confounded by right skewness)
            if (!screen$assessed) {
                outlier_unassessed_sentence <- switch(screen$skip_key,
                    option_off = .("Outlier screening did not run (the Outlier analysis option is switched off), so the quality grade excludes outliers and says nothing about extreme values."),
                    not_numeric = .("Outlier screening did not run (this is not a numeric variable), so the quality grade excludes outliers and says nothing about extreme values."),
                    too_few = .fmt(.("Outlier screening did not run (outlier detection needs at least 4 complete values and this variable has {n}), so the quality grade excludes outliers and says nothing about extreme values."), n = info$n_complete),
                    .("Outlier screening did not run, so the quality grade excludes outliers and says nothing about extreme values."))
                summary_html <- paste0(summary_html, htmltools::htmlEscape(outlier_unassessed_sentence), " ")
            } else if (screen$found > 0 && screen$skew_confounded && screen$sqrt_scale) {
                summary_html <- paste0(
                    summary_html,
                    htmltools::htmlEscape(.fmt(
                        .("Raw-scale outlier detection flagged {n} values ({pct}% of non-missing cases), but this rate appears confounded by right skewness (dropping to {log}% after square-root transformation); the raw-scale outlier penalty was suppressed - switch to Square root transform to screen this variable properly."),
                        n = screen$found, pct = sprintf("%.1f", (screen$found / info$n_complete) * 100),
                        log = sprintf("%.1f", screen$log_rate * 100))), " ")
            } else if (screen$found > 0 && screen$skew_confounded) {
                summary_html <- paste0(
                    summary_html,
                    htmltools::htmlEscape(.fmt(
                        .("Raw-scale outlier detection flagged {n} values ({pct}% of non-missing cases), but this rate appears confounded by right skewness (dropping to {log}% after log transformation); the raw-scale outlier penalty was suppressed - switch to Log transform to screen this variable properly."),
                        n = screen$found, pct = sprintf("%.1f", (screen$found / info$n_complete) * 100),
                        log = sprintf("%.1f", screen$log_rate * 100))), " ")
            } else if (screen$found > 0) {
                out_sentence <- if (screen$informative_only) {
                    .fmt(.("Informative-only outlier screening (single-method flags, not scored in the grade) identified {n} potential outliers ({pct}% of non-missing cases)."),
                         n = screen$found, pct = sprintf("%.1f", (screen$found / info$n_complete) * 100))
                } else {
                    .fmt(.("Consensus outlier detection identified {n} potential outliers ({pct}% of non-missing cases)."),
                         n = screen$found, pct = sprintf("%.1f", (screen$found / info$n_complete) * 100))
                }
                summary_html <- paste0(summary_html, htmltools::htmlEscape(out_sentence), " ")
            }
            summary_html
        },

        .interpretationSentence = function(info, screen, score, review_msg) {
            if (!is.null(review_msg)) {
                review_msg
            } else if (score$grade == "A" && score$components$clinical$penalty > 0) {
                .("The heuristic grade remains A despite a failed clinical plausibility check. Verify the flagged values and units before analysis.")
            } else if (score$grade == "A" && screen$scored && screen$found > 0 && score$components$outliers$penalty > 0) {
                .fmt(.("The scored components earned the top grade, although the outlier screen flagged values and deducted {pts} points. Verify the flagged values before analysis."),
                     pts = score$components$outliers$penalty)
            } else if (score$grade == "A" && screen$scored && screen$found > 0) {
                .("The scored components earned the top grade, but the outlier screen flagged values that the grade does not penalize at this rate. Verify the flagged values before analysis.")
            } else if (score$grade == "A") {
                .("No issue was found by the checks that ran. The grade covers missing values, sample size, variability, outliers (when screened) and clinical plausibility (when a rule applied); it does not assess the shape of the distribution.")
            } else if (score$grade == "B") {
                .("The data show good quality with minor issues that should be documented but do not prevent analysis. Review specific flagged observations and note any limitations in study methods.")
            } else if (score$size_driven) {
                if (info$n_complete == 1L) {
                    .("The grade is lowered by the small number of complete values (1), not by problems found in the recorded values. Estimates from so few values are imprecise.")
                } else {
                    .fmt(.("The grade is lowered by the small number of complete values ({n}), not by problems found in the recorded values. Estimates from so few values are imprecise."),
                         n = info$n_complete)
                }
            } else if (score$grade == "C") {
                .("The data show quality concerns that may affect analysis validity. Careful review of specific issues is recommended, and sensitivity analyses should be performed to assess impact on study conclusions.")
            } else {
                .fmt(.("The grade reflects these findings: {findings}. Review their impact on the intended analysis."),
                     findings = paste(score$issues, collapse = ", "))
            }
        },

        .summaryRecommendations = function(info, screen, score, clinical_issues, review_msg) {
            recommendations <- if (!is.null(review_msg)) {
                .("review the coding and distribution findings listed above against source records")
            } else character()
            # Skewness is not part of the grade, so a grade A must not hide it.
            if (info$is_numeric && !is.null(info$skewness) && is.finite(info$skewness) && abs(info$skewness) >= 1)
                recommendations <- c(recommendations, .("check that the highly skewed distribution suits the intended analysis"))
            if (info$n_complete == 0L)
                recommendations <- c(recommendations, .("check source records and import settings to establish why every value is missing"))
            else if (info$missing_pct_raw > 15)
                recommendations <- c(recommendations, .("investigate missing data mechanisms"))
            if (screen$found > 0) {
                if (screen$skew_confounded && screen$sqrt_scale) {
                    recommendations <- c(recommendations, .("re-run outlier screening with Square root transform for this right-skewed variable"))
                } else if (screen$skew_confounded) {
                    recommendations <- c(recommendations, .("re-run outlier screening with Log transform for this right-skewed variable"))
                } else {
                    recommendations <- c(recommendations, .("manually verify flagged outliers"))
                }
            }
            if (score$components$variability$penalty == 25) recommendations <- c(recommendations, .("investigate why all complete observations hold a single constant value"))
            if (!is.null(clinical_issues) && length(clinical_issues) > 0) recommendations <- c(recommendations, .("verify clinical plausibility of flagged values"))
            if (info$n_complete < 30) recommendations <- c(recommendations, .("consider collecting additional data"))
            recommendations
        },

        # About This Analysis panel
        .buildAboutHtml = function() {
            li_item <- function(head_txt, body_txt) {
                paste0("<li><strong>", htmltools::htmlEscape(head_txt), "</strong> ",
                       htmltools::htmlEscape(body_txt), "</li>")
            }
            paste0(
                "<div style='font-family: Arial, sans-serif; line-height: 1.6; padding: 15px; background-color: rgba(33, 152, 255, 0.07); border-left: 4px solid #4682b4; color: inherit;'>",
                "<h3 style='color: #4682b4; margin-top: 0;'>", htmltools::htmlEscape(.("About Data Quality Assessment")), "</h3>",
                "<h4>", htmltools::htmlEscape(.("Purpose")), "</h4>",
                "<p>", htmltools::htmlEscape(.("This analysis performs comprehensive quality assessment for single variables to identify potential data issues before statistical analysis. It helps researchers detect missing data patterns, outliers, clinical implausibility, and other quality concerns that may affect study validity.")), "</p>",
                "<h4>", htmltools::htmlEscape(.("Assessment Components")), "</h4><ul>",
                li_item(.("Missing Data Analysis:"), .("Examines completeness and, with a runs test when sample size permits, where the missing values sit in row order; this is a heuristic, not a test of the missingness mechanism (MCAR/MAR/MNAR)")),
                li_item(.("Outlier Detection:"), .("Uses consensus approach requiring agreement from \u22652 capable methods (Z-score |z|>3 reachable at n\u226511, IQR 1.5\u00d7rule, Modified Z-score MAD-based |M|>3.5 when MAD>0) to minimize false positives")),
                li_item(.("Distribution Analysis:"), .("Provides descriptive statistics, robust spread (MAD, IQR), coefficient of variation and the moment coefficient of skewness for numeric variables. No normality test is computed")),
                li_item(.("Clinical Validation:"), .("Applies hard-coded plausibility ranges for five implemented clinical measurements (age, weight, height, hemoglobin, creatinine); units use explicit unit labels in the variable name when present or are otherwise inferred from the data median")),
                li_item(.("Quality Scoring:"), .("Generates heuristic composite score (0-100) based on completeness, outlier prevalence, variability, clinical plausibility checks, and complete sample size")),
                "</ul>",
                "<h4>", htmltools::htmlEscape(.("Quality Grade Interpretation")), "</h4><ul>",
                li_item(.("Grade A (90-100):"), .("Excellent quality - minimal issues, suitable for standard analysis")),
                li_item(.("Grade B (80-89):"), .("Good quality - minor issues requiring documentation but analysis can proceed")),
                li_item(.("Grade C (70-79):"), .("Quality concerns - significant issues requiring review and sensitivity analyses")),
                li_item(.("Grade D (<70):"), .("Poor quality - major validity threats, consider data cleaning or re-collection")),
                "</ul>",
                "<h4>", htmltools::htmlEscape(.("Advanced Options")), "</h4><ul>",
                li_item(.("Outlier Transformation:"), .("Apply log or square root transformations before outlier detection for right-skewed distributions (common in lab values)")),
                li_item(.("MCAR testability explanation:"), .("States why the missingness mechanism cannot be tested formally from a single variable. Little's MCAR test is multivariate, and the runs and dropout results reported here are heuristics about where the missing values sit, not a test of the mechanism. No formal MCAR test is performed by this analysis")),
                li_item(.("Rare Category Threshold:"), .("Flag categories occurring in <X% of observations (important for chi-squared test assumptions and modeling stability)")),
                "</ul>",
                "<p style='font-size: 0.9em; opacity: 0.75; margin-top: 15px;'><em>",
                .fmt(htmltools::htmlEscape(.("For detailed methodology and usage guides, see ClinicoPath module documentation at {url}")),
                     url = "<a href='https://www.serdarbalci.com/ClinicoPathDescriptives/' target='_blank'>https://www.serdarbalci.com/ClinicoPathDescriptives/</a>"),
                "</em></p></div>")
        },

        # Caveats & Assumptions panel: teaching text, so it carries no warning colours
        .buildCaveatsHtml = function() {
            li_cav <- function(head_txt, body_txt) {
                paste0("<li><strong>", htmltools::htmlEscape(head_txt), "</strong> ",
                       htmltools::htmlEscape(body_txt), "</li>")
            }
            step_line <- function(step_lbl, body_txt, br = TRUE) {
                paste0("<strong>", htmltools::htmlEscape(step_lbl), "</strong> ",
                       htmltools::htmlEscape(body_txt), if (br) "<br>" else "")
            }
            paste0(
                "<div style='font-family: Arial, sans-serif; line-height: 1.6; padding: 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid rgba(138, 155, 172, 0.85); color: inherit;'>",
                "<h3 style='color: inherit; margin-top: 0;'>", htmltools::htmlEscape(.("Important Caveats & Assumptions")), "</h3>",
                "<h4>", htmltools::htmlEscape(.("Heuristic-Based Assessment")), "</h4><ul>",
                li_cav(.("Quality scores and grades are not externally validated:"), .("Thresholds and penalty weights are based on statistical rules of thumb, not empirical validation studies")),
                li_cav(.("Not suitable for regulatory submissions:"), .("This is a screening tool for research workflows, not a validated quality metric for FDA/EMA submissions")),
                li_cav(.("Context matters:"), .("Quality thresholds appropriate for clinical trials may differ from observational studies, pilot studies, or exploratory analyses")),
                "</ul>",
                "<h4>", htmltools::htmlEscape(.("Outlier Detection Limitations")), "</h4><ul>",
                li_cav(.("Assumes approximate normality:"), .("Z-score and MAD methods work best for symmetric distributions; severely skewed data may produce false positives")),
                li_cav(.("Transformation trade-offs:"), .("Log/sqrt transforms reduce false positives in skewed data but complicate interpretation of flagged values on original scale")),
                li_cav(.("Mixed scales when a transform is applied:"), .("With a log or square-root transform, flagged values are shown on the original scale while the z-scores in the table and the IQR fences are computed on the transformed scale; the severity label states which scale it used")),
                li_cav(.("Small sample sensitivity:"), .("Outlier screening requires at least n=4 complete values. Below n=10 (or when fewer than 2 capable methods remain because Z-score |z|>3 is unreachable below n=11 by Shiffler's bound and MAD is zero), single-method flags are shown as informative-only and excluded from the grade. For 10 \u2264 n < 30, consensus flags are scored in the grade but sample estimates remain noisy")),
                li_cav(.("True outliers vs errors:"), .("Statistical outliers may represent valid extreme values (e.g., elite athletes, rare diseases); clinical judgment required")),
                "</ul>",
                "<h4>", htmltools::htmlEscape(.("Missing Data Assessment Limitations")), "</h4><ul>",
                li_cav(.("Cannot definitively prove MCAR/MAR/MNAR:"), .("Runs test (exact discrete Swed-Eisenhart at small n) and last-quarter dropout test (last-quarter missing rate Wilson 95% CI + one-sided exact hypergeometric test) provide heuristic pattern assessments that assume chronological/entry row order; sorting by ID or outcome can create artificial patterns, and formal distinction of MCAR/MAR/MNAR requires specialized methods")),
                li_cav(.("Single-variable limitation:"), .("Missing data mechanisms often involve relationships between variables; multivariate approaches (Little's MCAR test with multiple variables) provide stronger evidence")),
                li_cav(.("Informative missingness:"), .("Even low missing percentages can bias results if missingness is related to outcome (MNAR)")),
                "</ul>",
                "<h4>", htmltools::htmlEscape(.("Clinical Validation Limitations")), "</h4><ul>",
                li_cav(.("Hard-coded reference ranges:"), .("Plausibility bounds are based on general population norms and may not suit all contexts (pediatric, ICU, elite athletes, diverse ethnic populations)")),
                li_cav(.("Unit inference is heuristic:"), .("When no explicit unit label appears in the variable name, units are inferred from the data median and may be misclassified in edge cases (e.g., height in meters vs cm, hemoglobin in g/dL vs g/L, creatinine in mg/dL vs \u00b5mol/L); verify the units of flagged values")),
                li_cav(.("Variable name matching:"), .("Clinical checks use whole-word matching on variable names for five implemented rules ('age', 'weight', 'height', 'hemoglobin', 'creatinine'); non-standard naming may skip a check")),
                li_cav(.("Context-specific ranges:"), .("Normal ranges vary by measurement method, population demographics, and clinical context; verify against study-specific protocols")),
                "</ul>",
                "<h4>", htmltools::htmlEscape(.("Statistical Assumptions")), "</h4><ul>",
                li_cav(.("Independence assumption:"), .("Outlier detection assumes independent observations; this may be violated in clustered or longitudinal data")),
                li_cav(.("CV calculation:"), .("Coefficient of variation only appropriate for ratio-scale data with meaningful zero; suppressed when |mean| < threshold to avoid instability")),
                li_cav(.("No normality test is performed:"), .("Distribution shape is summarized by the moment coefficient of skewness with rule-of-thumb bands (|skew| < 0.5 approximately symmetric, < 1 moderately skewed, otherwise highly skewed). These bands are descriptive, not a test, and a value inside a band is not evidence that the distribution is normal. Use Q-Q plots, a formal test elsewhere in jamovi, and domain knowledge when normality actually matters")),
                "</ul>",
                "<h4>", htmltools::htmlEscape(.("Recommended Workflow")), "</h4>",
                "<p style='background-color: rgba(255, 255, 255, 0.06); padding: 10px; border-left: 3px solid rgba(138, 155, 172, 0.85); color: inherit;'>",
                step_line(.("Step 1:"), .("Use this tool for initial automated screening")),
                step_line(.("Step 2:"), .("Manually verify all flagged observations with clinical/domain expertise")),
                step_line(.("Step 3:"), .("Investigate root causes (data entry errors, measurement issues, true biological variation)")),
                step_line(.("Step 4:"), .("Document all quality decisions and cleaning actions with justification")),
                step_line(.("Step 5:"), .("Perform sensitivity analyses comparing results with/without flagged observations")),
                step_line(.("Step 6:"), .("Report quality assessment and handling in study methods section"), br = FALSE),
                "</p>",
                "<p style='font-size: 0.9em; color: inherit; margin-top: 15px; font-weight: bold;'>",
                htmltools::htmlEscape(.("Critical: Automated quality assessment is a starting point, not a substitute for statistical and clinical judgment. Always combine algorithmic screening with expert review before making data cleaning decisions.")),
                "</p></div>")
        },

        # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): .run() reads as the list of its phases;
        #   each phase is a helper of its own.
        .run = function() {
            private$.outlier_transform <- "none"
            private$.outlier_transform_skipped <- NULL
            private$.outliers_assessed <- FALSE
            private$.outliers_informative_only <- FALSE
            private$.outliers_no_rule <- FALSE
            private$.outlier_iqr_degenerate <- FALSE
            private$.outlier_n_methods <- 3
            private$.outlier_capable_methods <- 3L
            private$.clinical_assessed <- FALSE
            private$.clinical_rule <- NULL
            private$.clinical_skip_reason <- ""

            # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
            #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
            private$.validateOptions()

            # Every other item declares its visibility in the .r.yaml; "no variable" cannot be written there.
            self$results$todo$setVisible(is.null(self$options$var))

            if (is.null(self$options$var)) {
                private$.showWelcome()
                return()
            }

            var_name <- self$options$var
            column <- private$.readVariable()
            variable <- column$variable

            # Comprehensive data validation. An empty dataset - no rows, or a row
            # filter that excludes every case - arrives here as a zero-length
            # variable and is reported by .validateData, so this is the SINGLE
            # error exit. .run() used to carry its own nrow(self$data) == 0 test
            # a few lines above, whose early return made this branch unreachable.
            validation_results <- private$.validateData(variable, var_name)

            # Fatal validation failure (the variable has no observations). Raised
            # as an analysis-level error so jamovi greys the results in place with
            # its own error presentation, instead of hiding eight elements and
            # painting a red box into the welcome panel.
            if (!validation_results$is_valid)
                jmvcore::reject(paste(validation_results$error_messages, collapse = " "), code = NULL)

            private$.startRun(is.numeric(variable))

            # Infinite values are treated as missing from here on. .validateData
            # has already counted them; left in place they turn mean(), sd() and
            # the skewness moments into NaN, and `if (NaN <= 0)` aborted the run
            # with a raw R error after the warning had been raised.
            n_infinite <- if (is.numeric(variable)) sum(is.infinite(variable)) else 0L
            if (n_infinite > 0)
                variable[is.infinite(variable)] <- NA

            info <- private$.describeVariable(variable, var_name)
            private$.populateMissingVals(info, n_infinite, column$n_blank)
            screen <- private$.screenOutliers(info)

            # Enhanced distribution analysis for numeric and categorical variables
            # Use the refactored .populateDistributionAnalysis method
            if (self$options$showDistribution) {
                private$.checkpoint()
                private$.populateDistributionAnalysis(info$variable, info$is_numeric, info$is_categorical, info$n_complete)
            }

            if (self$options$showDuplicates)
                private$.populateDuplicates(info)

            # Coding, plausibility and missing-value findings: computed once, then reported in the
            # patterns table, the grade, the notices and the text.
            categorical_issues <- if (info$is_categorical) private$.analyzeCategoricalQuality(variable)
            clinical_issues <- private$.clinicalContextValidation(variable, var_name)
            missing_patterns <- NULL
            review_msg <- private$.reviewMessage(validation_results$additional, categorical_issues)

            if (self$options$showPatterns) {
                private$.checkpoint()
                missing_patterns <- private$.analyzeMissingPatterns(variable)
                private$.populatePatterns(info, screen, validation_results,
                                          missing_patterns, categorical_issues, clinical_issues)
            }

            score <- private$.scoreQuality(info, screen, clinical_issues)
            .renderNativeNotices(self, private$.qualityNotices(info, screen, score, clinical_issues, review_msg))
            self$results$qualityText$setContent(private$.buildQualityText(
                info, screen, score, validation_results, categorical_issues,
                missing_patterns, clinical_issues, review_msg))

            if (self$options$showSummary)
                self$results$naturalSummary$setContent(
                    private$.buildSummaryHtml(info, screen, score, clinical_issues, review_msg))
            if (self$options$showAbout)
                self$results$aboutAnalysis$setContent(private$.buildAboutHtml())
            if (self$options$showCaveats)
                self$results$caveatsAssumptions$setContent(private$.buildCaveatsHtml())
        }
    )
)
