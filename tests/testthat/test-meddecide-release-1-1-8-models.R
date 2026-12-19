# Pre-release 1.1.8 regression tests for the model analyses decisioncurve, lassologistic and
# nogoldstandard (independent re-review 2026-11-30, findings E-1 to E-5).
# Portable between ClinicoPath and meddecide.

.r118models_pkg <- function() {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package))) {
        stop("Cannot determine package under test", call. = FALSE)
    }
    package
}

.r118models_ns <- function() {
    asNamespace(.r118models_pkg())
}

.r118models_get <- function(name) {
    get(name, envir = .r118models_ns(), inherits = FALSE)
}

.r118models_call <- function(fun, args) {
    suppressWarnings(do.call(.r118models_get(fun), args))
}

# Visible number cells holding a DOUBLE NA: jamovi sends those as a double and prints "NaN".
# A blank cell is "" (or a logical NA).
.r118models_nan_cells <- function(results) {
    hits <- character(0)
    walk <- function(item) {
        if (inherits(item, "Table")) {
            if (!isTRUE(item$visible)) return(invisible(NULL))
            for (col in item$columns) {
                if (!isTRUE(col$visible)) next
                for (i in seq_len(item$rowCount)) {
                    v <- item$getCell(rowNo = i, col$name)$value
                    if (is.double(v) && length(v) == 1L && is.na(v))
                        hits <<- c(hits, sprintf("%s[%d,%s]", item$name, i, col$name))
                }
            }
        } else if (inherits(item, "Group") || inherits(item, "Array")) {
            for (child in item$items) walk(child)
        }
        invisible(NULL)
    }
    walk(results)
    hits
}

.r118models_notes <- function(table) {
    paste(vapply(table$notes, function(n) n$note, character(1)), collapse = " ")
}

.r118models_ngs_data <- function() {
    set.seed(42)
    n <- 300
    dz <- rbinom(n, 1, 0.3)
    se <- c(0.90, 0.80, 0.70, 0.85)
    sp <- c(0.95, 0.85, 0.75, 0.90)
    fac <- function(v) factor(v, levels = 0:1, labels = c("neg", "pos"))
    d <- as.data.frame(lapply(seq_len(4), function(j)
        fac(ifelse(dz == 1, rbinom(n, 1, se[j]), rbinom(n, 1, 1 - sp[j])))))
    names(d) <- paste0("t", 1:4)
    d
}

.r118models_ngs <- function(d, method) {
    args <- list(data = d, method = method)
    for (j in 1:5) {
        args[paste0("test", j)] <- list(if (j <= ncol(d)) names(d)[j] else NULL)
        args[paste0("test", j, "Positive")] <- list(if (j <= ncol(d)) "pos" else NULL)
    }
    .r118models_call("nogoldstandard", args)
}

.r118models_dc_data <- function() {
    set.seed(11)
    n <- 300
    x <- rnorm(n)
    yb <- rbinom(n, 1, plogis(-1 + 1.2 * x))
    data.frame(
        y = factor(ifelse(yb == 1, "Yes", "No"), levels = c("No", "Yes")),
        p1 = round(plogis(-1 + 1.2 * x + rnorm(n, 0, 0.3)), 2),
        p2 = round(runif(n), 2),
        rule = factor(ifelse(x > 0.5, "R+", "R-"), levels = c("R-", "R+"))
    )
}

test_that("E-1 nogoldstandard writes no NaN cells; unreported values are blank", {
    skip_if_not_installed("poLCA")
    skip_if_not_installed("irr")
    d <- .r118models_ngs_data()
    for (m in c("latent_class", "bayesian", "composite", "all_positive", "any_positive")) {
        res <- .r118models_ngs(d, m)
        expect_identical(.r118models_nan_cells(res), character(0), info = m)
    }

    # The blank cells still read back as missing, and the notes say they are blank.
    res <- .r118models_ngs(d, "all_positive")
    tm <- res$test_metrics$asDF
    expect_true(all(is.na(tm$sensitivity)))
    expect_true(all(is.na(tm$npv)))
    # Oracle: specificity = P(test- | not all tests positive), computed by hand.
    bin <- sapply(d, function(x) x == "pos")
    ref <- rowSums(bin) == ncol(bin)
    expect_equal(unname(tm$specificity), unname(colMeans(!bin[!ref, ])), tolerance = 1e-12)

    res <- .r118models_ngs(d, "latent_class")
    expect_true(all(is.na(res$prevalence$asDF$ci_lower)))
    expect_match(.r118models_notes(res$test_metrics), "left blank", fixed = TRUE)
    expect_match(.r118models_notes(res$prevalence), "left blank", fixed = TRUE)

    # Constant test: kappa p-value is undefined and blank, not NaN.
    d2 <- d[, 1:3]
    d2$t3 <- factor(rep("neg", nrow(d2)), levels = c("neg", "pos"))
    res <- .r118models_ngs(d2, "composite")
    expect_identical(.r118models_nan_cells(res), character(0))
})

test_that("E-2 lassologistic leaves a non-estimable calibration slope blank, not NaN", {
    skip_if_not_installed("glmnet")
    skip_if_not_installed("pROC")
    set.seed(2)
    d <- as.data.frame(matrix(rnorm(500), 100))
    d$y <- rbinom(100, 1, 0.4)
    res <- .r118models_call("lassologistic", list(
        data = d, outcome = "y", outcomeLevel = NULL, explanatory = paste0("V", 1:5),
        bootstrapValidation = TRUE, bootstrapN = 50))
    vt <- res$validationTable$asDF
    slope <- vt[gsub('^"|"$', "", rownames(vt)) == "slope", ]
    # Precondition: nothing is selected, so the slope is not estimable.
    expect_true(is.na(slope$apparent))
    expect_identical(.r118models_nan_cells(res), character(0))
    expect_match(.r118models_notes(res$validationTable), "left blank", fixed = TRUE)
})

test_that("E-3 decisioncurve gives each strategy the same colour in all four curve plots", {
    skip_if_not_installed("ggplot2")
    ns <- .r118models_ns()
    d <- .r118models_dc_data()
    opts <- ns$decisioncurveOptions$new(
        outcome = "y", outcomePositive = "Yes", models = c("p1", "p2"),
        clinicalDecisionRule = TRUE, decisionRuleVar = "rule", decisionRulePositive = "R+",
        decisionRuleLabel = "Clinical Rule",
        showInterventionAvoided = TRUE, showRelativeUtility = TRUE,
        showStandardizedNetBenefit = TRUE)
    a <- ns$decisioncurveClass$new(options = opts, data = d)
    a$init()
    suppressWarnings(a$run())
    priv <- a$.__enclos_env__$private

    # A jamovi-like ggtheme: a complete theme plus its own (alphabetical) discrete scales.
    ggtheme <- list(ggplot2::theme_classic(), ggplot2::scale_colour_hue(),
                    ggplot2::scale_fill_hue())
    theme <- list(palette = "jmv")
    strategies <- c("p1", "p2", "Clinical Rule")
    colour_of <- function(render, image) {
        grDevices::pdf(NULL)
        on.exit(grDevices::dev.off())
        suppressWarnings(priv[[render]](a$results[[image]], ggtheme, theme))
        built <- ggplot2::ggplot_build(ggplot2::last_plot())
        unname(built$plot$scales$get_scales("colour")$map(strategies))
    }
    ref <- colour_of(".plotDCA", "dcaPlot")
    expect_equal(length(unique(ref)), 3L)
    expect_identical(colour_of(".plotInterventionsAvoided", "interventionsAvoidedPlot"), ref)
    expect_identical(colour_of(".plotRelativeUtility", "relativeUtilityPlot"), ref)
    expect_identical(colour_of(".plotStandardizedNetBenefit", "standardizedNetBenefitPlot"), ref)
})

test_that("E-4 decisioncurve points to the range of benefit only when it is shown", {
    d <- .r118models_dc_data()
    base <- list(data = d, outcome = "y", outcomePositive = "Yes", models = "p1",
                 decisionRuleVar = NULL, decisionRulePositive = NULL)
    res <- .r118models_call("decisioncurve", base)
    expect_match(.native_notice_text(res), "Review the decision curves below.", fixed = TRUE)
    expect_false(grepl("range of benefit below", .native_notice_text(res), fixed = TRUE))
    res <- .r118models_call("decisioncurve", c(base, list(showBenefitRange = TRUE)))
    expect_match(.native_notice_text(res), "Review the decision curves and the range of benefit below.",
                 fixed = TRUE)
})

test_that("E-5 decisioncurve documents the outcome as a factor with a chosen event level", {
    yaml_path <- testthat::test_path("..", "..", "jamovi", "decisioncurve.a.yaml")
    skip_if_not(file.exists(yaml_path), "source tree not available")
    txt <- paste(readLines(yaml_path, warn = FALSE), collapse = "\n")
    expect_false(grepl("0/1 or FALSE/TRUE", txt, fixed = TRUE))
    expect_match(txt, "Binary factor outcome", fixed = TRUE)
})
