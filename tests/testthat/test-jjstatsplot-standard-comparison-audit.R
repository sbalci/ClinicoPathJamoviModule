comparison_audit_namespace <- local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
        read.dcf(description, fields = "Package")[1L, 1L]
    } else {
        testthat::testing_package()
    }
    if (length(package) != 1L || is.na(package) || !nzchar(package))
        stop("Cannot identify the package under test.")
    asNamespace(package)
})

comparison_audit_run <- function(name, data, ...) {
    lookup <- function(suffix)
        get(paste0(name, suffix), envir = comparison_audit_namespace, inherits = FALSE)
    analysis <- lookup("Class")$new(options = lookup("Options")$new(...), data = data)
    suppressMessages({
        analysis$init()
        analysis$run()
    })
    analysis
}

comparison_audit_notices <- function(analysis) {
    items <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible),
                    analysis$results$items)
    paste(vapply(items, function(item) item$content, character(1)), collapse = "\n")
}

test_that("scatter completion requires a usable correlation and active statistical output", {
    values <- data.frame(x = 1:12, y = 2 * (1:12))
    declined <- comparison_audit_run("jjscatterstats", values, dep = "x", group = "y",
                                     typestatistics = "bayes", showSummary = TRUE)
    expect_match(comparison_audit_notices(declined), "Bayesian correlation not computed", fixed = TRUE)
    expect_false(grepl("Completed Bayesian", comparison_audit_notices(declined), fixed = TRUE))
    expect_match(declined$results$summary$content, "No correlation summary", fixed = TRUE)

    values$y <- values$y + sin(values$x)
    computed <- comparison_audit_run("jjscatterstats", values, dep = "x", group = "y")
    expect_match(comparison_audit_notices(computed),
                 "Completed Pearson correlation on 12 complete pairs", fixed = TRUE)
    descriptive <- comparison_audit_run("jjscatterstats", values, dep = "x", group = "y",
                                        resultssubtitle = FALSE, showSummary = FALSE)
    expect_false(grepl("Completed Pearson correlation", comparison_audit_notices(descriptive), fixed = TRUE))
})

test_that("scatter split multiplicity notices describe tests with reported p-values", {
    x <- rep(seq_len(20), 2)
    data <- data.frame(x = x, y = sin(x) + x / 10,
                       split = factor(rep(c("East", "West"), each = 20)))
    main_notices <- function(type, publication = FALSE, fixture = data) {
        comparison_audit_notices(comparison_audit_run(
            "jjscatterstats", fixture, dep = "x", group = "y", grvar = "split",
            typestatistics = type, resultssubtitle = TRUE,
            addGGPubrPlot = publication, ggpubrAddCorr = publication))
    }
    expect_false(grepl("One test per group", main_notices("bayes"), fixed = TRUE))
    expect_match(main_notices("bayes", publication = TRUE), "split publication-ready plot",
                 fixed = TRUE)
    expect_match(main_notices("parametric"), "One test per group", fixed = TRUE)

    data$y[data$split == "West"] <- 5
    expect_false(grepl("One test per group", main_notices("parametric", fixture = data),
                       fixed = TRUE))
})

test_that("dotplotstats renders the selected palette on points and violins in both plot paths", {
    data <- expand.grid(index = seq_len(12), arm = c("A", "B", "C"),
                        stratum = c("East", "West"))
    data <- subset(data, !(stratum == "East" & arm == "C") &
                         !(stratum == "West" & arm == "A"))
    data$score <- sin(data$index) + as.integer(data$arm)
    names(data)[names(data) == "arm"] <- "Study arm"

    render_plots <- function(analysis, image, renderer) {
        plots <- list()
        capture <- function(plot) {
            if (any(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomViolin"),
                           logical(1))))
                plots[[length(plots) + 1L]] <<- plot
        }
        suppressMessages(trace(
            "ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
            tracer = bquote(.(capture)(plot))))
        on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
        grDevices::pdf(NULL)
        on.exit(grDevices::dev.off(), add = TRUE)
        warnings <- character()
        rendered <- withCallingHandlers(suppressMessages(
            analysis$.__enclos_env__$private[[renderer]](
                analysis$results[[image]], ggplot2::theme_grey(), list(palette = "jmv"))),
            warning = function(warning) {
                warnings <<- c(warnings, conditionMessage(warning))
                invokeRestart("muffleWarning")
            })
        expect_true(rendered)
        expect_false(any(grepl("No shared levels found", warnings, fixed = TRUE)))
        plots
    }

    palettes <- list(jamovi = jmvcore::colorPalette(3, "jmv"),
                     okabeito = c("#E69F00", "#56B4E9", "#009E73"))
    for (palette in names(palettes)) {
        colors <- setNames(palettes[[palette]], c("A", "B", "C"))
        analysis <- comparison_audit_run(
            "jjdotplotstats", data, dep = "score", group = "Study arm", grvar = "stratum",
            colorpalette = palette, resultssubtitle = FALSE, bfmessage = FALSE)
        main <- render_plots(analysis, "plot", ".plot")
        split <- render_plots(analysis, "plot2", ".plot2")
        expect_length(main, 1L)
        expect_length(split, 2L)
        for (plot in c(main, split)) {
            built <- suppressWarnings(ggplot2::ggplot_build(plot))
            plotted_groups <- rlang::eval_tidy(plot$mapping$x, data = plot$data)
            expected <- unname(colors[unique(as.character(plotted_groups))])
            point <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"),
                                  logical(1)))[1L]
            violin <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomViolin"),
                                   logical(1)))
            expect_setequal(unique(built$data[[point]]$colour), expected)
            expect_setequal(unique(built$data[[violin]]$fill), expected)
        }
    }
})
