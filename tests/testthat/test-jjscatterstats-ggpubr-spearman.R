test_that("ggpubr Spearman annotations use exact tied-rank inference", {
    d1 <- data.frame(x = rep(0:1, c(9, 1)), y = rep(c(0, 2), c(9, 1)))
    d2 <- data.frame(x = rep(0:1, c(8, 2)), y = rep(c(0, 4), c(8, 2)))
    d <- rbind(d1, d2, data.frame(x = 1:10, y = 0))
    d$.cor_label <- factor(rep(c("one", "two", "unavailable"), each = 10))
    ns <- environment(jjscatterstats)
    render <- function(data, split = NULL, method = "spearman") {
        opts <- get("jjscatterstatsOptions", envir = ns)$new(
            dep = "x", group = "y", grvar = split, typestatistics = "nonparametric",
            addGGPubrPlot = TRUE, ggpubrAddCorr = TRUE, ggpubrCorrMethod = method
        )
        analysis <- get("jjscatterstatsClass", envir = ns)$new(data = data, options = opts)
        analysis$run()
        private <- analysis$.__enclos_env__$private
        grDevices::pdf(NULL)
        on.exit(grDevices::dev.off())
        if (is.null(split)) {
            private$.plotGGPubr(analysis$results$ggpubrPlot)
        } else {
            private$.plotGGPubr2(analysis$results$ggpubrPlot2)
        }
        layers <- ggplot2::ggplot_build(ggplot2::last_plot())$data
        unlist(lapply(layers, function(layer) layer$label), use.names = FALSE)
    }

    # One per distinct placement of the minority category is perfectly aligned.
    single <- render(d1)
    expect_length(single, 1L)
    expect_match(single, "0.100", fixed = TRUE)

    grouped <- render(d, split = ".cor_label")
    expect_length(grouped, 2L)
    expect_true(any(grepl("0.100", grouped, fixed = TRUE)))
    expect_true(any(grepl("0.022", grouped, fixed = TRUE)))

    pearson_override <- render(d1, method = "pearson")
    expect_length(pearson_override, 1L)
    expect_match(pearson_override, "italic(R)", fixed = TRUE)
    expect_match(pearson_override, "0.001", fixed = TRUE)
    expect_false(grepl("0.100", pearson_override, fixed = TRUE))
})
