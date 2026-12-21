#' @title Venn Diagram
#' @description Generates Venn diagrams (via ggvenn or ggVennDiagram) and UpSet plots
#' (via UpSetR or ComplexUpset) from 2 to 7 selected categorical variables.
#' This function converts specified variables to logical values based on a chosen "true" level
#' and provides a summary table of "true" counts, optional set calculations, case-level
#' membership tables/columns, and descriptive clinical summaries.
#'
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom ComplexUpset intersection_size get_size_mode
#' @importFrom ggvenn ggvenn
#' @importFrom ggVennDiagram ggVennDiagram get_shapes
#' @importFrom grid grid.text upViewport
#' @importFrom ggplot2 ggtitle theme element_text
#' @importFrom utils combn
#' @importFrom UpSetR upset
#'
#' @return The function produces Venn diagrams, UpSet plots, summary counts, and optional set membership outputs.
#'
#' @examples
#' \dontrun{
#' # The bundled `histopathology` dataset ships with this package.
#' data(histopathology)
#'
#' # NOTE on var1true..var7true: these are jamovi `Level` options. The compiler
#' # forbids a `default:` on a Level, so the generated wrapper declares every
#' # one of them WITHOUT a default and they are all required arguments. Pass
#' # NULL for the levels whose variable is not in play.
#'
#' # Example 1: two markers, classic ggvenn diagram
#' venn(data = histopathology,
#'      var1 = "LVI", var1true = "Present",
#'      var2 = "PNI", var2true = "Present",
#'      var3 = NULL, var3true = NULL, var4 = NULL, var4true = NULL,
#'      var5 = NULL, var5true = NULL, var6 = NULL, var6true = NULL,
#'      var7 = NULL, var7true = NULL)
#'
#' # Example 2: three markers with the advanced ggVennDiagram engine
#' venn(data = histopathology,
#'      var1 = "LVI", var1true = "Present",
#'      var2 = "PNI", var2true = "Present",
#'      var3 = "LymphNodeMetastasis", var3true = "Present",
#'      var4 = NULL, var4true = NULL, var5 = NULL, var5true = NULL,
#'      var6 = NULL, var6true = NULL, var7 = NULL, var7true = NULL,
#'      show_ggVennDiagram = TRUE,
#'      regionLabels = "both",
#'      clinicalSummary = TRUE)
#'
#' # Example 3: UpSet-style intersection plot with percentage labels
#' venn(data = histopathology,
#'      var1 = "LVI", var1true = "Present",
#'      var2 = "PNI", var2true = "Present",
#'      var3 = "PreinvasiveComponent", var3true = "Present",
#'      var4 = NULL, var4true = NULL, var5 = NULL, var5true = NULL,
#'      var6 = NULL, var6true = NULL, var7 = NULL, var7true = NULL,
#'      show_complexUpset = TRUE,
#'      sortBy = "freq",
#'      minSize = 5,
#'      showAnnotations = TRUE)
#'
#' # Example 4: five sets - ggVennDiagram handles 5+ sets, ggvenn does not
#' venn(data = histopathology,
#'      var1 = "LVI", var1true = "Present",
#'      var2 = "PNI", var2true = "Present",
#'      var3 = "PreinvasiveComponent", var3true = "Present",
#'      var4 = "LymphNodeMetastasis", var4true = "Present",
#'      var5 = "Mortality5yr", var5true = "Dead",
#'      var6 = NULL, var6true = NULL, var7 = NULL, var7true = NULL,
#'      show_ggvenn = FALSE,
#'      show_ggVennDiagram = TRUE,
#'      regionLabels = "percent",
#'      colorPalette = "viridis")
#' }
#' @name vennClass
#' @keywords internal
NULL

#' @noRd
NULL

#' Venn Diagram Class
#' @name vennClass
#' @importFrom R6 R6Class
vennClass <- if (requireNamespace('jmvcore'))
    R6::R6Class(
        "vennClass",
        inherit = vennBase,
        private = list(
            .name_mapping = list(),
            .safe_lookup = character(0),

            # Notice collection helpers. A single Preformatted (plain-text) output item
            # renders notices literally with no HTML markup or injection surface. ====
            .noticeList = list(),

            # Quote/backtick non-syntactic variable names and safely escape all
            # exported option values in R syntax so asSource() produces valid,
            # injection-free R code even for free-text options (edgeColor,
            # setLabelColor), crafted .omv option values/lists, or undeclared
            # option names (VAL-venn-05, IND-venn-05, G1).
            .sourcifyOption = function(option) {
                allowed_opts <- setdiff(names(formals(venn)), "data")
                if (is.null(option$name) || length(option$name) != 1L ||
                    !is.character(option$name) || !option$name %in% allowed_opts)
                    return("")
                val <- option$value
                if (is.list(val) || length(val) > 1L)
                    return("")
                if (option$name %in% paste0("var", 1:7)) {
                    if (is.null(val) || !is.character(val) || length(val) != 1L || is.na(val) || !nzchar(val))
                        return("")
                    return(paste0(option$name, " = ", jmvcore::composeTerm(val)))
                }
                if (option$name %in% paste0("var", 1:7, "true")) {
                    if (is.null(val))
                        return(paste0(option$name, " = NULL"))
                    val_chr <- as.character(val)
                    if (length(val_chr) != 1L || is.na(val_chr))
                        return(paste0(option$name, " = NULL"))
                    return(paste0(option$name, " = ", encodeString(val_chr, quote = '"')))
                }
                if (is.character(val) && length(val) == 1L && !is.na(val) && !identical(val, option$default))
                    return(paste0(option$name, " = ", encodeString(val, quote = '"')))
                super$.sourcifyOption(option)
            },

            # Normalize factor columns whose missing values were encoded as explicit
            # NA levels (addNA() / factor(exclude = NULL)) or literal "NaN" levels
            # produced when the generated R wrapper calls as.factor() on numeric
            # columns containing NaN (VAL-venn-08, IND-venn-01).
            .normalizeMissingFactorLevels = function(col, true_level = NULL) {
                if (!is.factor(col))
                    return(col)
                lvls <- levels(col)
                drop_mask <- is.na(lvls)
                if ("NaN" %in% lvls &&
                    (is.null(true_level) || !identical(as.character(true_level), "NaN"))) {
                    drop_mask <- drop_mask | (lvls == "NaN")
                }
                if (any(drop_mask)) {
                    col <- factor(col, levels = lvls[!drop_mask])
                }
                col
            },

            # Restore original user variable names from image$state$labels onto a
            # membership data frame so ggvenn, UpSetR and ComplexUpset never display
            # make.names()-sanitised identifiers like CD4./CD4..1 or Marker.A (VAL-venn-01).
            .restoreDisplayNames = function(df, labels = NULL) {
                if (is.null(df) || ncol(df) == 0L || is.null(labels) || length(labels) == 0L)
                    return(df)
                orig <- vapply(names(df), function(nm) {
                    if (nm %in% names(labels)) as.character(labels[[nm]]) else nm
                }, character(1), USE.NAMES = FALSE)
                names(df) <- orig
                df
            },

            # TRUE when `x` is something grDevices can turn into a colour (a name from
            # colours(), "#RRGGBB", or "#RRGGBBAA"). Used to keep a typed colour option
            # from killing the whole ggplot at grob-conversion time.
            .isColour = function(x) {
                if (is.null(x) || length(x) != 1 || is.na(x) || !nzchar(x))
                    return(FALSE)
                !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error")
            },

            .addNotice = function(type, title, content) {
                duplicate <- vapply(private$.noticeList, function(notice) {
                    identical(notice$type, type) &&
                        identical(notice$title, title) &&
                        identical(notice$content, content)
                }, logical(1))
                if (any(duplicate))
                    return()

                private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                    type = type,
                    title = title,
                    content = content
                )
                # Render immediately so early-return validation aborts still display the notice
                private$.renderNotices()
            },

            .renderNotices = function() {
                .renderNativeNotices(self, private$.noticeList)
            },

            # library-audit 2026-09-16 ClinicoPathDescriptives [MEDIUM] DONE: summary has a fixed row set,
            #   so .init() scaffolds the rows, .run() fills them with setRow() (no deleteRows()), and
            #   blanked cells write "" rather than NA_real_ so jamovi renders blanks instead of NaN.
            # library-audit 2026-09-16 meddecide [LOW] DONE (same class): summary has a fixed row set, so .init()
            # scaffolds the rows and .run() fills them with setRow()
            # One summary row per selected variable slot, named by the SLOT ("var1" ..
            # "var7") and valued by the variable name. The slot is the rowKey: the same
            # variable picked twice would give two identical name keys (.run() rejects
            # that, but only after .init() has laid the rows), and a row number would
            # relabel rows when a slot is skipped. Empty until var1 and var2 are both
            # chosen - the same gate .run() applies before it counts anything.
            .summaryRowVars = function() {
                if (is.null(self$options$var1) || is.null(self$options$var2))
                    return(character(0))
                vars <- character(0)
                for (slot in paste0("var", 1:7)) {
                    v <- self$options[[slot]]
                    if (!is.null(v)) vars[[slot]] <- as.character(v)
                }
                vars
            },

            # A true level is unset unless it is one non-empty string: jamovi sends NULL
            # for None (allowNone), and an R caller may pass NULL, NA or "".
            .levelUnset = function(x) {
                length(x) != 1L || is.na(x) || !nzchar(as.character(x))
            },

            # var1true..var7true carry allowNone because jamovi otherwise pre-fills the
            # FIRST level, which for a marker coded Absent/Present silently made "Absent"
            # the set. Until every selected variable has its true level nothing is counted
            # or drawn: one INFO notice per waiting variable lists its observed levels.
            # Returns TRUE when the run must stop here.
            .waitForTrueLevels = function() {
                waiting <- Filter(function(slot)
                    !is.null(self$options[[slot]]) &&
                        private$.levelUnset(self$options[[paste0(slot, "true")]]),
                    paste0("var", 1:7))
                if (length(waiting) == 0L)
                    return(FALSE)

                for (slot in waiting) {
                    var <- self$options[[slot]]
                    col_clean <- private$.normalizeMissingFactorLevels(self$data[[var]])
                    counts <- table(col_clean)
                    counts <- counts[!is.na(names(counts)) & nzchar(names(counts)) & counts > 0]
                    private$.addNotice(
                        "INFO",
                        .("Waiting for a True Level"),
                        .fmt(.("Choose the true level for '{var}'; it is never taken from the order of the levels. Observed levels: {levels}. Nothing is drawn or counted until the level is chosen."),
                             var = var,
                             levels = paste(sprintf("%s (n = %d)", names(counts), as.integer(counts)),
                                            collapse = ", ")))
                }

                # The summary counts are already blanked at the top of .run(). jamovi's
                # top-level clearWith empties everything else when a true level changes;
                # this covers a re-run of the same analysis object. Html gets non-empty
                # blank markup: the jamovi client skips an update whose content is "".
                for (img in c("plotGgvenn", "plotGgVennDiagram", "plotUpsetR", "plotComplexUpset"))
                    self$results[[img]]$setState(NULL)
                for (nm in c("clinicalSummary", "reportSentences", "setCalculations"))
                    self$results[[nm]]$setContent("<div></div>")
                self$results$summary$setNote("levels", NULL)
                .deleteTableRows(self$results$membershipTable)
                self$results$membershipTable$setNote("truncated", NULL)
                TRUE
            },

            .init = function() {
                # Count number of selected variables for dynamic sizing
                num_vars <- 0
                if (!is.null(self$options$var1)) num_vars <- num_vars + 1
                if (!is.null(self$options$var2)) num_vars <- num_vars + 1
                if (!is.null(self$options$var3)) num_vars <- num_vars + 1
                if (!is.null(self$options$var4)) num_vars <- num_vars + 1
                if (!is.null(self$options$var5)) num_vars <- num_vars + 1
                if (!is.null(self$options$var6)) num_vars <- num_vars + 1
                if (!is.null(self$options$var7)) num_vars <- num_vars + 1

                # Calculate dynamic dimensions based on number of variables
                # Base dimensions
                base_width <- 700
                base_height <- 450

                # Adjust dimensions based on number of variables
                if (num_vars <= 2) {
                    # 2 variables: compact size
                    plot_width <- base_width
                    plot_height <- base_height
                } else if (num_vars <= 4) {
                    # 3-4 variables: moderate increase
                    plot_width <- base_width + 100
                    plot_height <- base_height + 100
                } else {
                    # 5+ variables: larger size for UpSet plots
                    plot_width <- base_width + 200
                    plot_height <- base_height + 200
                }

                # Set dynamic sizes for all plot types
                self$results$plotGgvenn$setSize(plot_width, plot_height)
                self$results$plotGgVennDiagram$setSize(plot_width, plot_height)

                # UpSet plots need extra width for more variables
                upset_width <- plot_width + (num_vars * 50)  # Add 50px per variable
                upset_height <- plot_height + 50  # Extra height for intersections

                self$results$plotUpsetR$setSize(upset_width, upset_height)
                self$results$plotComplexUpset$setSize(upset_width, upset_height)


                selected_vars <- Filter(Negate(is.null), list(
                    self$options$var1, self$options$var2, self$options$var3,
                    self$options$var4, self$options$var5, self$options$var6,
                    self$options$var7))

                # membershipTable's COLUMN set is equally option-determined - Row, Group,
                # and one column per selected variable - so it is laid out here instead of
                # being assembled with addColumn() inside .run(), which made the table
                # visibly restructure on every run. .run() still adds anything missing, so
                # the two cannot get out of step.
                if (length(selected_vars) >= 2) {
                    # Column NAMES stay the English "Row"/"Group" (.run() derives the same
                    # names); only the titles are translated. A variable name is shown as
                    # typed, its "<" broken so the client does not read it as a tag.
                    var_titles <- vapply(selected_vars, as.character, character(1))
                    membership_names <- make.names(c("Row", "Group", var_titles), unique = TRUE)
                    membership_titles <- c(.("Row"), .("Group"), .descriptivesCellText(var_titles))
                    for (i in seq_along(membership_names))
                        self$results$membershipTable$addColumn(
                            name = membership_names[i],
                            title = membership_titles[i],
                            type = if (i == 1L) "integer" else "text")
                }

                summary_vars <- private$.summaryRowVars()
                for (slot in names(summary_vars))
                    self$results$summary$addRow(rowKey = slot,
                        values = list(variable = .descriptivesCellText(summary_vars[[slot]])))
            },

            .run = function() {
                private$.checkpoint()

                # Reset notices at the start of each run
                private$.noticeList <- list()
                private$.renderNotices()

                # summary's rows are laid by .init() and only filled here with setRow(),
                # so re-entering .run() (a panel toggle such as showGlossary is not in the
                # top-level clearWith) can no longer append a second copy of every row -
                # the old addRow() fill gave 9 rows for 3 variables after three runs. The
                # counts are blanked here rather than next to the fill loop so the early
                # returns below cannot leave the previous run's counts on screen
                # underneath the error panel. Do not deleteRows(): that removes the
                # .init() scaffold and setRow() then fails with "rowKey not found".
                for (slot in names(private$.summaryRowVars()))
                    self$results$summary$setRow(rowKey = slot, values = list(
                        trueCount = "", falseCount = "",
                        totalCount = "", truePercentage = ""))

                # Invalidate computed output before any validation return, including
                # reused-object runs where the client has not applied clearWith.
                for (img in c("plotGgvenn", "plotGgVennDiagram", "plotUpsetR", "plotComplexUpset"))
                    self$results[[img]]$setState(NULL)
                for (nm in c("clinicalSummary", "reportSentences", "setCalculations"))
                    self$results[[nm]]$setContent("<div></div>")
                self$results$summary$setNote("levels", NULL)
                .deleteTableRows(self$results$membershipTable)
                self$results$membershipTable$setNote("truncated", NULL)
                # Clear every existing scaffold row even when a required slot is unset.
                for (i in seq_len(self$results$summary$rowCount))
                    self$results$summary$setRow(rowNo = i, values = list(
                        trueCount = "", falseCount = "",
                        totalCount = "", truePercentage = ""))

                # These panels depend only on the help options. Populate them even
                # on a fresh run while the user is choosing variables and levels.
                if (self$options$explanatory || self$options$aboutAnalysis)
                    private$.generateAboutAnalysis()
                if (self$options$explanatory || self$options$assumptions)
                    private$.generateAssumptions()
                if (self$options$showGlossary)
                    private$.generateGlossary()

                # Hide welcome panel before validation early-returns whenever both
                # required variables are selected (VAL-venn-09).
                if (!is.null(self$options$var1) && !is.null(self$options$var2)) {
                    self$results$welcome$setVisible(FALSE)
                }

                # Validate required variables and their true levels
                private$.validateVariables()

                # If no plot type selected, default to ggvenn for 2-4 sets or
                # ggVennDiagram for 5-7 sets (since ggvenn supports at most 4 sets,
                # IND-venn-07c). NOTE: self$options is read-only at runtime, so we
                # track the fallback locally and set visibility on both branches below.
                no_plot_selected <- (!self$options$show_ggvenn && !self$options$show_ggVennDiagram &&
                    !self$options$show_upsetR && !self$options$show_complexUpset)
                n_vars_chosen <- sum(!vapply(list(
                    self$options$var1, self$options$var2, self$options$var3,
                    self$options$var4, self$options$var5, self$options$var6,
                    self$options$var7), is.null, logical(1)))
                default_to_ggvenn <- no_plot_selected && n_vars_chosen <= 4L
                default_to_ggvd   <- no_plot_selected && n_vars_chosen > 4L
                
                # Control welcome panel visibility based on variable selection
                if (is.null(self$options$var1) || is.null(self$options$var2)) {
                    # Show welcome message when no variables are selected
                    self$results$welcome$setVisible(TRUE)

                    # Extract progress info
                    has_var1 <- !is.null(self$options$var1) && length(self$options$var1) > 0
                    has_var2 <- !is.null(self$options$var2) && length(self$options$var2) > 0
                    has_var1_level <- !is.null(self$options$var1true) && length(self$options$var1true) > 0
                    has_var2_level <- !is.null(self$options$var2true) && length(self$options$var2true) > 0

                    # Count optional variables
                    optional_vars <- sum(!sapply(list(self$options$var3, self$options$var4,
                                                    self$options$var5, self$options$var6,
                                                    self$options$var7), is.null))

                    # Create professional welcome message following decisionpanel style
                    welcome_content <- paste0(
                        "<div style='font-family: Arial, sans-serif; max-width: 800px; line-height: 1.4;'>",
                        "<div style='background-color: rgba(88, 88, 88, 0.06); border: 2px solid #333; padding: 20px; margin-bottom: 20px; color: inherit;'>",
                        "<h2 style='margin: 0 0 10px 0; font-size: 20px; color: inherit;'>", .("Venn Diagram Analysis"), "</h2>",
                        "<p style='margin: 0; font-size: 14px; color: inherit;'>", .("Visualize overlaps and intersections between categorical variables"), "</p>",
                        "</div>",

                        "<div style='background-color: rgba(155, 155, 155, 0.06); border-left: 4px solid #333; padding: 15px; margin-bottom: 20px; color: inherit;'>",
                        "<h3 style='margin: 0 0 10px 0; color: inherit; font-size: 16px;'>", .("Setup Progress"), "</h3>"
                    )

                    # Progress indicators - simple and accessible
                    if (has_var1 && has_var2 && has_var1_level && has_var2_level) {
                        welcome_content <- paste0(welcome_content,
                            "<div style='font-weight: bold; margin-bottom: 10px;'>",
                            sprintf(.("Variables: 2 required + %d optional | Levels: Selected"), optional_vars),
                            "</div>",
                            "<p style='margin: 0;'>", .("Minimum requirements met. Analysis will begin automatically."), "</p>"
                        )
                    } else {
                        v1_status <- if (has_var1 && has_var1_level) {
                            .("Variable 1: Selected + Level")
                        } else if (has_var1) {
                            .("Variable 1: Selected")
                        } else {
                            .("Variable 1: Not selected")
                        }
                        v2_status <- if (has_var2 && has_var2_level) {
                            .("Variable 2: Selected + Level")
                        } else if (has_var2) {
                            .("Variable 2: Selected")
                        } else {
                            .("Variable 2: Not selected")
                        }
                        opt_line <- if (optional_vars > 0) {
                            paste0("<div style='margin-bottom: 10px;'>[+] ",
                                   sprintf(.("Optional Variables: %d"), optional_vars),
                                   "</div>")
                        } else {
                            ""
                        }
                        welcome_content <- paste0(welcome_content,
                            "<div style='margin-bottom: 10px;'>",
                            if (has_var1) "[x] " else "[ ] ", v1_status, "</div>",
                            "<div style='margin-bottom: 10px;'>",
                            if (has_var2) "[x] " else "[ ] ", v2_status, "</div>",
                            opt_line
                        )
                    }

                    welcome_content <- paste0(welcome_content,
                        "</div>",

                        # library-audit 2026-10-23 meddecide [HIGH] DONE (same class): flex div instead of layout <table> (guide Section 26)
                        "<div style='display: flex; flex-wrap: wrap; gap: 15px; margin-bottom: 20px;'>",
                        "<div style='flex: 1 1 260px; border: 1px solid #ccc; padding: 15px;'>",
                        "<h4 style='margin: 0 0 10px 0; font-size: 15px;'>", .("Quick Start Guide"), "</h4>",
                        "<ol style='margin: 0; padding-left: 20px; font-size: 14px;'>",
                        "<li>", .("Select your <strong>Primary Variable</strong> (Variable 1)"), "</li>",
                        "<li>", .("Choose which level represents the <strong>'true' condition</strong>"), "</li>",
                        "<li>", .("Add a <strong>Secondary Variable</strong> (Variable 2)"), "</li>",
                        "<li>", .("Select its <strong>'true' level</strong>"), "</li>",
                        "<li>", .("Optionally add Variables 3-7 for complex analysis"), "</li>",
                        "<li>", .("Configure plot options and styling"), "</li>",
                        "</ol></div>",

                        "<div style='flex: 1 1 260px; border: 1px solid #ccc; padding: 15px;'>",
                        "<h4 style='margin: 0 0 10px 0; font-size: 15px;'>", .("Visualization Options"), "</h4>",
                        "<ul style='margin: 0; padding-left: 20px; font-size: 14px;'>",
                        "<li>", .("<strong>Classic Venn diagram (ggvenn):</strong> Classic Venn diagrams for up to 4 variables"), "</li>",
                        "<li>", .("<strong>Advanced Venn diagram (ggVennDiagram):</strong> Customizable Venn plots for 2-7 variables"), "</li>",
                        "<li>", .("<strong>Classic UpSet plot (UpSetR):</strong> Matrix-style intersection plots for 4+ variables"), "</li>",
                        "<li>", .("<strong>Annotated UpSet plot (ComplexUpset):</strong> Enhanced UpSet plots with percentage labels and size filtering"), "</li>",
                        "<li>", .("<strong>Set calculations:</strong> Detailed overlap, unique-member, and union statistics"), "</li>",
                        "</ul></div></div>",

                        "<div style='background-color: rgba(155, 155, 155, 0.06); border: 1px solid #ccc; padding: 15px; color: inherit;'>",
                        "<h4 style='margin: 0 0 10px 0; font-size: 15px;'>", .("Clinical Applications"), "</h4>",
                        "<ul style='margin: 0; padding-left: 20px; font-size: 14px;'>",
                        "<li>", .("<strong>Biomarker overlap:</strong> Analyze multiple tumor markers or expression patterns"), "</li>",
                        "<li>", .("<strong>Treatment response:</strong> Compare response across different therapies"), "</li>",
                        "<li>", .("<strong>Risk factors:</strong> Examine comorbidity patterns and risk combinations"), "</li>",
                        "<li>", .("<strong>Diagnostic overlap:</strong> See how often different tests or raters are positive in the same cases (overlap is not a measure of agreement)"), "</li>",
                        "<li>", .("<strong>Variable naming:</strong> Supports names with spaces and numbers (e.g., 'Rater 3', 'Marker 2A')"), "</li>",
                        "</ul></div></div>"
                    )

                    self$results$welcome$setContent(welcome_content)
                } else {
                    # Hide welcome message when variables are selected
                    self$results$welcome$setVisible(FALSE)
                }

                # Check if required variables (var1 and var2) are provided.
                if (is.null(self$options$var1) || is.null(self$options$var2)) {
                    # Onboarding guidance is shown in the richer 'welcome' panel above.
                    return()
                } else {
                    # Before any data processing: a selected variable without its true
                    # level waits (INFO notice), it is never an error.
                    if (private$.waitForTrueLevels())
                        return()

                    # The ggvenn fallback goes through the notices channel like every
                    # other message. It used to have a results item of its own titled
                    # "To Do" - developer-speak shown to the user as a heading - which
                    # carried this one sentence and nothing else.
                    if (default_to_ggvenn) {
                        private$.addNotice(
                            "INFO",
                            .("Defaulting to the Classic Venn Diagram"),
                            .("No plot type is selected, so the classic Venn diagram below is drawn by default. Tick Advanced Venn diagram, Classic UpSet plot, or Annotated UpSet plot in Plot Selection to choose a different one."))
                    } else if (default_to_ggvd) {
                        private$.addNotice(
                            "INFO",
                            .("Defaulting to the Advanced Venn Diagram"),
                            .("No plot type is selected and more than 4 variables are chosen (exceeding the 4-set limit of the classic Venn diagram), so the advanced Venn diagram below is drawn by default. Tick Classic UpSet plot or Annotated UpSet plot in Plot Selection for matrix-style intersection plots."))
                    }

                    # CRITICAL FIX: Capture original data BEFORE any filtering
                    # This ensures we report actual missingness, not post-exclusion stats
                    private$.checkpoint()
                    original_data <- self$data
                    original_n <- nrow(original_data)

                    # Retrieve variable names and their corresponding "true" level selections.
                    var1 <- self$options$var1
                    var1true <- self$options$var1true
                    var2 <- self$options$var2
                    var2true <- self$options$var2true
                    var3 <- self$options$var3
                    var3true <- self$options$var3true
                    var4 <- self$options$var4
                    var4true <- self$options$var4true
                    var5 <- self$options$var5
                    var5true <- self$options$var5true
                    var6 <- self$options$var6
                    var6true <- self$options$var6true
                    var7 <- self$options$var7
                    var7true <- self$options$var7true

                    # Column names containing spaces, leading digits or punctuation
                    # are handled below by make.names(selected_vars, unique = TRUE),
                    # so no name-format warning is raised here.
                    all_vars <- c(var1, var2, var3, var4, var5, var6, var7)
                    selected_vars <- all_vars[!sapply(all_vars, is.null)]

                    # CRITICAL FIX: Select ONLY the variables needed for analysis
                    # This prevents dropping cases with NAs in unrelated columns
                    selected_data <- original_data[, selected_vars, drop = FALSE]

                    # Normalize explicit NA levels (addNA()) and literal "NaN" levels
                    # produced by the wrapper's as.factor() on numeric NaN columns so
                    # naOmit() excludes them and the exclusion warning discloses them
                    # like any other missing value (VAL-venn-08, IND-venn-01).
                    selected_true_map <- stats::setNames(
                        list(var1true, var2true, var3true, var4true, var5true, var6true, var7true),
                        paste0("var", 1:7)
                    )
                    selected_var_slots <- list(var1, var2, var3, var4, var5, var6, var7)
                    for (si in seq_along(selected_var_slots)) {
                        nm <- selected_var_slots[[si]]
                        if (!is.null(nm) && nm %in% names(selected_data)) {
                            selected_data[[nm]] <- private$.normalizeMissingFactorLevels(
                                selected_data[[nm]],
                                true_level = selected_true_map[[si]]
                            )
                        }
                    }

                    # Apply naOmit ONLY to selected variables, not entire dataset.
                    # Record complete-case mask BEFORE naOmit so surviving row indices
                    # are exact even when data carries non-integer rownames (e.g., patient
                    # IDs or mtcars) where as.integer(rownames(full_data)) is NA (VAL-venn-03).
                    cc_mask <- stats::complete.cases(selected_data)
                    full_data <- jmvcore::naOmit(selected_data)
                    excluded_n <- original_n - nrow(full_data)

                    # Complementary missingness (var1 present where var2 is NA and vice
                    # versa) leaves NO complete case. Everything downstream then divides
                    # by zero: the summary table shows NaN in a percent-formatted column,
                    # .powerAdvisories returns early so no caution is raised.
                    if (nrow(full_data) == 0) {
                        jmvcore::reject(sprintf(.("No case has a non-missing value for every selected variable, so there is nothing to count or draw. Original N=%d, complete cases=0. Select fewer variables, or inspect the missing-data pattern of the selected variables."),
                                    original_n))
                    }

                    # CRITICAL WARNING: Report case loss if any exclusions occurred
                    if (excluded_n > 0) {
                        excluded_pct <- round(100 * excluded_n / original_n, 1)
                        excl_msg <- if (identical(as.integer(excluded_n), 1L)) {
                            sprintf(.("Case exclusion: 1 case (%.1f%%) was dropped because at least one selected variable was missing. Original N=%d, Final N=%d. Every count and percentage below, and every region of the diagrams, describes only those %d complete cases; consider whether the excluded case differs systematically before generalizing."),
                                    excluded_pct, original_n, nrow(full_data), nrow(full_data))
                        } else {
                            sprintf(.("Case exclusion: %d cases (%.1f%%) were dropped because at least one selected variable was missing. Original N=%d, Final N=%d. Every count and percentage below, and every region of the diagrams, describes only those %d complete cases; consider whether the excluded cases differ systematically before generalizing."),
                                    excluded_n, excluded_pct, original_n, nrow(full_data), nrow(full_data))
                        }
                        private$.addNotice("WARNING", .("Case Exclusion"), excl_msg)
                    }

                    # Restore original row numbers for tracking (preserves jamovi filter
                    # rownames when integer, and uses true surviving indices when rownames
                    # are character/non-numeric so missing rows never shift patients).
                    orig_rn <- suppressWarnings(as.integer(rownames(original_data)))
                    if (length(orig_rn) == original_n && !anyNA(orig_rn) && !anyDuplicated(orig_rn)) {
                        row_numbers <- orig_rn[cc_mask]
                    } else {
                        row_numbers <- which(cc_mask)
                    }

                    # Two variables whose names sanitise to the SAME syntactic name
                    # ("Tumor Grade" and "Tumor.Grade" both become "Tumor.Grade")
                    # used to collide: each block called make.names() on its own
                    # variable, so the second set silently overwrote the first in
                    # `mydata` while the summary table still showed both original
                    # names. Two genuinely different sets - 30 positive and 5
                    # positive - were both reported as 5, and the diagram drew
                    # them identically. Build ONE lookup with unique = TRUE.
                    if (anyDuplicated(selected_vars)) {
                        dupes <- unique(selected_vars[duplicated(selected_vars)])
                        jmvcore::reject(
                            .("The same variable is selected more than once ({}). Each set in a Venn diagram must be a different variable."),
                            code = NULL, paste(dupes, collapse = ", "))
                    }
                    safe_lookup <- make.names(selected_vars, unique = TRUE)
                    names(safe_lookup) <- selected_vars
                    private$.safe_lookup <- safe_lookup

                    # Collect only selected variables and convert to logical values
                    mydata <- data.frame(row.names = seq_len(nrow(full_data)))

                    # Create mapping between original and safe names for variables with spaces/numbers
                    name_mapping <- list()

                    # Process each variable with robust error handling for problematic names
                    for (si in seq_along(selected_var_slots)) {
                        var_name <- selected_var_slots[[si]]
                        if (!is.null(var_name)) {
                            safe_name <- safe_lookup[[var_name]]
                            var_true <- selected_true_map[[si]]
                            tryCatch({
                                mydata[[safe_name]] <- ifelse(full_data[[var_name]] == var_true, TRUE, FALSE)
                                name_mapping[[safe_name]] <- var_name
                            }, error = function(e) {
                                # Route the raw column name through jamovi's escaped error channel
                                jmvcore::reject(
                                    .("Error processing variable '{}': {}. Try using backticks around the variable name: `{}`"),
                                    code = NULL, var_name, e$message, var_name)
                            })
                        }
                    }

                    # Store name mapping for use in plots and calculations
                    private$.name_mapping <- name_mapping

                    # library-audit 2026-09-16 ClinicoPathDescriptives [LOW]: the plots need set membership,
                    #   not the rows, so state holds each distinct TRUE/FALSE pattern once with its count
                    #   (at most 2^7 rows at any n; .membershipRows() expands it) and the original variable
                    #   names for the labels, because private$.name_mapping is empty on a redraw.
                    # Pass columns positionally, even if named sep, collapse or recycle0.
                    pattern_key <- do.call(paste, c(unname(lapply(mydata, as.character)), sep = "\r"))
                    unique_key <- unique(pattern_key)
                    patterns <- mydata[match(unique_key, pattern_key), , drop = FALSE]
                    rownames(patterns) <- NULL
                    plotDataVenn <- list("patterns" = patterns,
                                         "counts" = tabulate(match(pattern_key, unique_key), nbins = length(unique_key)),
                                         "names" = names(mydata),
                                         "labels" = name_mapping)

                    # Set state for each plot type
                    # Assign visibility from the option on BOTH branches. A one-way
                    # setVisible(TRUE) latched: once the fallback fired, ticking
                    # "UpSetR plot" left the ggvenn image on screen with its own
                    # checkbox cleared, until an unrelated clearWith option changed.
                    self$results$plotGgvenn$setVisible(self$options$show_ggvenn || default_to_ggvenn)
                    if (self$options$show_ggvenn || default_to_ggvenn) {
                        self$results$plotGgvenn$setState(plotDataVenn)
                    }
                    self$results$plotGgVennDiagram$setVisible(self$options$show_ggVennDiagram || default_to_ggvd)
                    if (self$options$show_ggVennDiagram || default_to_ggvd) {
                        self$results$plotGgVennDiagram$setState(plotDataVenn)
                        n_sets_selected <- length(selected_vars)
                        if (self$options$shapeType != "auto" &&
                            is.null(private$.vennShapeId(self$options$shapeType, n_sets_selected))) {
                            private$.addNotice(
                                "INFO",
                                .("Requested Venn Shape Is Not Available"),
                                .fmt(.("The chosen shape is not defined for {n} sets, so the Advanced Venn diagram below is drawn with the automatic shape instead. Available shapes are: circle for 2-3 sets, ellipse for 4 sets, polygon for 4-7 sets, and triangle for 6 sets. Change the number of variables or set the shape back to Automatic."),
                                     n = n_sets_selected))
                        }
                        # Edge color and Set label color are free-text boxes. A typo
                        # would otherwise reach ggplot2 as "Unknown colour name" and
                        # destroy the whole figure; the helper falls back to black.
                        for (nm in c("edgeColor", "setLabelColor")) {
                            if (!private$.isColour(self$options[[nm]])) {
                                private$.addNotice(
                                    "WARNING",
                                    .("Color Not Recognized"),
                                    sprintf(.("'%s' is not a color R recognizes, so the Advanced Venn diagram below is drawn with black instead. Use a color name from the standard R palette (for example red, steelblue, grey40) or a hex code such as #2C7FB8."),
                                            as.character(self$options[[nm]])))
                            }
                        }
                    }

                    # Prepare data for Upset diagrams by converting logical values to integers.
                    private$.checkpoint()
                    mydata2 <- as.data.frame(
                        lapply(mydata, as.integer),
                        check.names = FALSE,
                        stringsAsFactors = FALSE)
                    namescolumn2 <- names(mydata2)
                    # Same compact membership as plotDataVenn, coded 0/1 for UpSetR / ComplexUpset.
                    upset_patterns <- plotDataVenn$patterns
                    upset_patterns[] <- lapply(upset_patterns, as.integer)
                    plotDataUpset <- list("patterns" = upset_patterns,
                                          "counts" = plotDataVenn$counts,
                                          "names" = namescolumn2,
                                          "labels" = name_mapping)

                    min_size_val <- self$options$minSize
                    if (!is.numeric(min_size_val) || length(min_size_val) != 1L ||
                        is.na(min_size_val) || min_size_val < 0)
                        min_size_val <- 0L
                    min_size_val <- as.integer(min_size_val)

                    if (self$options$show_upsetR) {
                        self$results$plotUpsetR$setState(plotDataUpset)
                        if (nrow(mydata2) > 0 && sum(rowSums(mydata2) > 0) == 0) {
                            private$.addNotice(
                                "INFO",
                                .("No Positive Cases for the Classic UpSet Plot"),
                                .("None of the analyzed observations are positive for any selected variable. The Classic UpSet plot displays only non-empty intersections, so a message is shown instead of bars. Enable Annotated UpSet plot, Classic Venn diagram, or Advanced Venn diagram to view the all-negative cohort."))
                        } else if (nrow(mydata2) > 0) {
                            # UpSetR drops the all-negative cases that every other output counts.
                            n_all_neg <- sum(rowSums(mydata2) == 0)
                            if (n_all_neg > 0) {
                                private$.addNotice(
                                    "INFO",
                                    .("Cases Negative for Every Set Are Not Drawn"),
                                    .fmt(if (n_all_neg == 1L) {
                                        .("1 of the {n} analyzed cases is negative for every selected variable and has no bar in the Classic UpSet plot below, so its bars add up to {m} cases. The summary table, both Venn diagrams and the Annotated UpSet plot count it.")
                                    } else {
                                        .("{k} of the {n} analyzed cases are negative for every selected variable and have no bar in the Classic UpSet plot below, so its bars add up to {m} cases. The summary table, both Venn diagrams and the Annotated UpSet plot count them.")
                                    }, k = as.integer(n_all_neg), n = nrow(mydata2),
                                    m = as.integer(nrow(mydata2) - n_all_neg)))
                            }
                        }
                        if (identical(self$options$sortBy, "none")) {
                            private$.addNotice(
                                "INFO",
                                .("Unsorted Order Is Not Supported by the Classic UpSet Plot"),
                                .("Sort intersections by is set to 'None', which applies to the Annotated UpSet plot only. The Classic UpSet plot has no unsorted mode, so it is ordered by frequency instead. Switch on Annotated UpSet plot to view intersections in unsorted order."))
                        }
                        if (min_size_val > 0L) {
                            private$.addNotice(
                                "INFO",
                                .("Minimum Intersection Size Does Not Reach the Classic UpSet Plot"),
                                sprintf(.("Minimum intersection size is set to %d, but that filter is applied by the Annotated UpSet plot only. The Classic UpSet plot below still draws every intersection it finds, including ones with fewer than %d cases. Switch on Annotated UpSet plot to see the filtered version, or read the Classic UpSet bars as unfiltered."),
                                        min_size_val, min_size_val))
                        }
                    }
                    if (self$options$show_complexUpset) {
                        self$results$plotComplexUpset$setState(plotDataUpset)
                        # Minimum intersection size larger than any intersection in the
                        # data makes ComplexUpset abort. .plotComplexUpsetHelper drops
                        # the filter so a plot is still drawn; say so, or the filter
                        # looks silently applied. Also warn when minSize exceeds every
                        # positive intersection while remaining <= the all-negative bar
                        # so the user knows why only 'Outside of known sets' appears.
                        # Uses the already-compressed <=128 pattern counts in O(128).
                        max_intersection <- if (length(plotDataVenn$counts) > 0L)
                            max(plotDataVenn$counts) else 0L
                        pos_pattern_mask <- if (nrow(plotDataVenn$patterns) > 0L)
                            rowSums(plotDataVenn$patterns) > 0L else logical(0)
                        max_pos_intersection <- if (any(pos_pattern_mask))
                            max(plotDataVenn$counts[pos_pattern_mask]) else 0L
                        # Count bars after the same filter (including its fallback) as the plot.
                        effective_min <- if (min_size_val > max_intersection) 0L else min_size_val
                        n_bars <- sum(plotDataVenn$counts >= effective_min)
                        if (isTRUE(self$options$showAnnotations) && n_bars > 64L) {
                            private$.addNotice(
                                "INFO",
                                .("Percentage Labels May Overlap"),
                                sprintf(.("The annotated UpSet plot shows %d bars. If the percentage labels overlap, widen the plot, turn off 'Intersection labels' or use 'Minimum intersection size' to hide smaller intersections."),
                                        n_bars))
                        }
                        if (min_size_val > max_intersection) {
                            private$.addNotice(
                                "INFO",
                                .("Minimum Intersection Size Is Larger Than Any Intersection"),
                                sprintf(.("Minimum intersection size is set to %d, but the largest group of cases sharing one membership pattern contains %d cases. Filtering at %d would leave nothing to draw, so the filter has been switched off and the Annotated UpSet plot below shows every intersection, unfiltered. Set the minimum intersection size to %d or less for it to take effect."),
                                        min_size_val, max_intersection,
                                        min_size_val, max_intersection))
                        } else if (min_size_val > 0L &&
                                   max_pos_intersection > 0L &&
                                   min_size_val > max_pos_intersection) {
                            private$.addNotice(
                                "INFO",
                                .("Minimum Intersection Size Hides All Positive Intersections"),
                                sprintf(.("Minimum intersection size is set to %d, which exceeds the largest positive intersection (%d cases) while remaining at or below the all-negative cohort (%d cases). The Annotated UpSet plot below therefore displays only the 'Outside of known sets' bar. Set minimum intersection size to %d or less to show positive intersections."),
                                        min_size_val, max_pos_intersection,
                                        max_intersection, max_pos_intersection))
                        }
                        # An applied filter hides bars without saying how many; the bars
                        # that remain keep percentages of all analyzed cases.
                        hidden_mask <- plotDataVenn$counts < effective_min
                        if (effective_min > 0L && any(hidden_mask)) {
                            # The bars carry percentages only with 'Intersection labels' on.
                            hidden_tpl <- if (!isTRUE(self$options$showAnnotations)) {
                                if (sum(hidden_mask) == 1L)
                                    .("Minimum intersection size is set to {min}, so 1 intersection holding {m} of the {n} analyzed cases is not drawn in the annotated UpSet plot below. Every selected variable keeps its row in the plot.")
                                else
                                    .("Minimum intersection size is set to {min}, so {k} intersections holding {m} of the {n} analyzed cases are not drawn in the annotated UpSet plot below. Every selected variable keeps its row in the plot.")
                            } else if (sum(hidden_mask) == 1L) {
                                .("Minimum intersection size is set to {min}, so 1 intersection holding {m} of the {n} analyzed cases is not drawn in the annotated UpSet plot below. Every selected variable keeps its row in the plot, and the percentages on the remaining bars still use all {n} cases, so those bars do not add up to 100%.")
                            } else {
                                .("Minimum intersection size is set to {min}, so {k} intersections holding {m} of the {n} analyzed cases are not drawn in the annotated UpSet plot below. Every selected variable keeps its row in the plot, and the percentages on the remaining bars still use all {n} cases, so those bars do not add up to 100%.")
                            }
                            private$.addNotice(
                                "INFO",
                                .("Intersections Hidden by the Minimum Size"),
                                .fmt(hidden_tpl, min = effective_min, k = sum(hidden_mask),
                                     m = sum(plotDataVenn$counts[hidden_mask]),
                                     n = sum(plotDataVenn$counts)))
                        }
                    }

                    # Create summary statistics for each variable using helper function
                    summaryData <- data.frame(
                        Variable = character(),
                        Level = character(),
                        TrueCount = integer(),
                        FalseCount = integer(),
                        TotalCount = integer(),
                        TruePercentage = numeric(),
                        stringsAsFactors = FALSE
                    )

                    # Process each variable that was selected using helper function.
                    # Each slot fills its own .init() row (rowKey "var1".."var7"). A slot
                    # whose stats come back NULL keeps the blanked counts set at the top
                    # of .run(), so summaryData and the table rows are not assumed 1:1.
                    variables <- list(var1, var2, var3, var4, var5, var6, var7)
                    true_levels <- list(var1true, var2true, var3true, var4true,
                                        var5true, var6true, var7true)
                    for (vi in seq_along(variables)) {
                        var <- variables[[vi]]
                        if (!is.null(var)) {
                            # Find the safe column name that corresponds to this variable
                            safe_name <- safe_lookup[[var]]
                            if (safe_name %in% names(mydata)) {
                                varStats <- private$.calculateSummaryStats(
                                    mydata, safe_name, var, true_levels[[vi]])
                                if (!is.null(varStats)) {
                                    summaryData <- rbind(summaryData, varStats)
                                    self$results$summary$setRow(
                                        rowKey = paste0("var", vi), values = list(
                                            variable = .descriptivesCellText(varStats$Variable[1]),
                                            trueCount = varStats$TrueCount[1],
                                            falseCount = varStats$FalseCount[1],
                                            totalCount = varStats$TotalCount[1],
                                            truePercentage = varStats$TruePercentage[1]
                                        ))
                                }
                            }
                        }
                    }

                    # Set the summary results
                    if (!is.null(self$results$summary)) {
                        # "True" is whatever level the user nominated per variable, and
                        # nothing else in the output records which level that was. The
                        # word "positive" appears throughout the prose panels, so the
                        # mapping has to be visible somewhere.
                        if (nrow(summaryData) > 0 && !all(is.na(summaryData$Level)))
                            self$results$summary$setNote("levels", .fmt(
                                .("\"True\" means the variable equals the level selected for it: {levels}. Every count, percentage and sentence below calls that level positive."),
                                levels = paste(sprintf("%s = %s",
                                              .rocLabel(summaryData$Variable),
                                              ifelse(is.na(summaryData$Level), .("(not set)"),
                                                     .rocLabel(summaryData$Level))),
                                      collapse = "; ")), init = FALSE)
                    }

                    # Small-sample / low-prevalence advisories go to the always-visible
                    # notices panel, independently of the optional Clinical Summary.
                    for (adv in private$.powerAdvisories(summaryData, nrow(mydata)))
                        private$.addNotice("STRONG_WARNING", adv$title, adv$content)

                    # Generate clinical interpretations if requested
                    if (self$options$explanatory || self$options$clinicalSummary) {
                        private$.generateClinicalSummary(mydata, list(var1, var2, var3, var4, var5, var6, var7), summaryData)
                    }
                    if (self$options$explanatory || self$options$reportSentences) {
                        private$.generateReportSentences(summaryData, mydata)
                    }

                    # Generate set calculations if requested
                    if (self$options$showSetCalculations) {
                        private$.generateSetCalculations(mydata2, namescolumn2, summaryData)
                    }

                    # Generate membership table if requested.
                    # Decoupled from showSetCalculations so the membership table / data output
                    # can be produced independently (previously silently no-oped without it).
                    if (self$options$showMembershipTable || self$options$membershipGroups) {
                        private$.generateMembershipTable(mydata, names(mydata), private$.name_mapping, row_numbers)
                    }
                }
            },

            # The membership rows the plot packages take, rebuilt from the patterns and counts in state.
            .membershipRows = function(results) {
                rows <- results$patterns[rep.int(seq_len(nrow(results$patterns)), results$counts), , drop = FALSE]
                rownames(rows) <- NULL
                rows
            },

            .plotGgvenn = function(image, ggtheme, theme, ...) {
                private$.checkpoint()

                # Validate that the required inputs are available.
                if (is.null(self$options$var1) || is.null(self$options$var2))
                    return()

                # Count the number of variables selected
                num_vars <- sum(!sapply(list(self$options$var1, self$options$var2, self$options$var3,
                                           self$options$var4, self$options$var5, self$options$var6,
                                           self$options$var7), is.null))

                # Check if more than 4 variables are selected
                if (num_vars > 4) {
                    # Create an informative message similar to waterfall spider plot
                    text_warning <- paste0(
                        .("Classic Venn Diagram: Too Many Variables"),
                        "\n\n",
                        .("The Classic Venn diagram can only display up to 4 variables effectively."),
                        "\n",
                        sprintf(.("You have selected %d variables."), num_vars),
                        "\n\n",
                        .("Recommended Solution:"),
                        "\n",
                        .("\u2022 Enable 'Advanced Venn diagram' instead"),
                        "\n",
                        "\u2022 ", .("The Advanced Venn diagram supports 5 or more variables with better visualization"),
                        "\n\n",
                        .("Alternative Options:"),
                        "\n",
                        "\u2022 ", .("Use the Classic or Annotated UpSet plot for complex intersections"),
                        "\n",
                        "\u2022 ", .("Reduce to 4 or fewer variables for the Classic Venn diagram")
                    )

                    # Create a text plot with the warning message
                    p <- ggplot2::ggplot() +
                        ggplot2::annotate("text", x = 0.5, y = 0.5,
                                        label = text_warning,
                                        hjust = 0.5, vjust = 0.5,
                                        size = 4, color = "#2c3e50",
                                        lineheight = 1.2) +
                        ggplot2::theme_void() +
                        ggplot2::theme(
                            plot.background = ggplot2::element_rect(fill = "#f8f9fa", color = "#dee2e6"),
                            plot.margin = ggplot2::margin(20, 20, 20, 20)
                        ) +
                        ggplot2::xlim(0, 1) +
                        ggplot2::ylim(0, 1)

                    print(p)
                    return(TRUE)
                }

                # Retrieve the prepared data.
                results <- image$state

                if (is.null(results))
                    return(FALSE)
                mydata2 <- private$.membershipRows(results)
                namescolumn2 <- results$names

                # Use ggvenn (classic) with original user display names restored
                plot <- private$.plotGgVenn(mydata2, namescolumn2, ggtheme, labels = results$labels)

                # Print the Venn Diagram.
                print(plot)
                TRUE
            },

            .plotGgVennDiagram = function(image, ggtheme, theme, ...) {
                private$.checkpoint()

                # Validate that the required inputs are available.
                if (is.null(self$options$var1) || is.null(self$options$var2))
                    return()

                # Retrieve the prepared data.
                results <- image$state

                if (is.null(results))
                    return(FALSE)
                mydata2 <- private$.membershipRows(results)
                namescolumn2 <- results$names

                # Use ggVennDiagram (advanced features)
                plot <- private$.plotGgVennDiagramHelper(mydata2, namescolumn2, ggtheme, theme, results$labels)

                # Print the Venn Diagram.
                print(plot)
                TRUE
            },

            .plotUpsetR = function(image, ggtheme, theme, ...) {
                private$.checkpoint()

                # Validate that the required inputs are available.
                if (is.null(self$options$var1) || is.null(self$options$var2))
                    return()

                # Retrieve the prepared data.
                results <- image$state

                if (is.null(results))
                    return(FALSE)
                mydata2 <- private$.membershipRows(results)

                # Generate the UpSetR plot with original user display names restored
                plot <- private$.plotUpsetRHelper(mydata2, labels = results$labels)

                # All-negative data returns an informative ggplot message rather than an
                # upset object; print it directly without overlaying the UpSetR title.
                if (inherits(plot, "ggplot")) {
                    print(plot)
                    return(TRUE)
                }

                # Print the UpSetR plot
                print(plot)

                # The title has to be drawn AFTER print(). UpSetR::upset() does not
                # draw - it returns an object - and print.upset() reaches
                # Make_base_plot(newpage = TRUE) -> grid.newpage(), which wiped any
                # title drawn beforehand. Return to the root viewport first so the
                # coordinates are page-relative and not relative to UpSetR's last
                # pushed viewport.
                grid::upViewport(0)
                grid::grid.text(.("Classic UpSet Plot of Selected Variables"), x = 0.5, y = 0.97,
                                gp = grid::gpar(fontsize = 14, fontface = "bold"))
                TRUE
            },

            .plotComplexUpset = function(image, ggtheme, theme, ...) {
                private$.checkpoint()

                # Validate that the required inputs are available.
                if (is.null(self$options$var1) || is.null(self$options$var2))
                    return()

                # Retrieve the prepared data.
                results <- image$state

                if (is.null(results))
                    return(FALSE)
                mydata2 <- private$.membershipRows(results)

                # Generate the ComplexUpset plot with original user display names restored
                plot <- private$.plotComplexUpsetHelper(
                    mydata2,
                    labels = results$labels,
                    pattern_counts = results$counts)

                # Print the ComplexUpset plot
                print(plot)
                TRUE
            },

            
            # Validation helper method
            .validateVariables = function() {
                # Returns TRUE if validation passes, FALSE if errors found (errors posted to notices)

                # An empty selection should reach the welcome panel.
                if (!length(self$options$varsRequired))
                    return(TRUE)
                if (nrow(self$data) == 0) {
                    jmvcore::reject(.("Dataset is empty. Please provide data with observations."))
                }

                # Validate every selected variable (var1, var2 required; var3-7 optional).
                # An UNSET true level is not an error: .run() waits for it with an INFO
                # notice (.waitForTrueLevels) once var1 and var2 are both selected.
                for (i in 1:7) {
                    var_name <- paste0("var", i)
                    var_true_name <- paste0("var", i, "true")
                    var_value <- self$options[[var_name]]
                    var_true_value <- self$options[[var_true_name]]

                    if (!is.null(var_value)) {
                        var_data <- self$data[[var_value]]
                        if (is.null(var_data)) {
                            jmvcore::reject(sprintf(.("Variable '%s' was not found in the dataset."), var_value))
                        }
                        # Strip explicit NA factor levels (addNA()) and literal "NaN"
                        # levels produced by wrapper as.factor(NaN) BEFORE checking
                        # all(is.na()) (VAL-venn-08, IND-venn-01).
                        var_data <- private$.normalizeMissingFactorLevels(var_data, true_level = var_true_value)
                        # Checked before the level, or an all-missing variable would
                        # report "Available levels: " with an empty list, which names
                        # the symptom rather than the problem.
                        if (all(is.na(var_data))) {
                            jmvcore::reject(sprintf(.("Variable '%s' contains only missing values. Please select a different variable with valid data."), var_value))
                        }
                        if (!private$.levelUnset(var_true_value) &&
                            !var_true_value %in% levels(as.factor(var_data))) {
                            available_levels <- paste(levels(as.factor(var_data)), collapse = ", ")
                            jmvcore::reject(sprintf(.("Selected 'true' level '%s' not found in Variable '%s'. Available levels: %s"),
                                        var_true_value, var_value, available_levels))
                        }
                    }
                }

                return(TRUE)  # Validation passed
            },
            
            # Helper function for calculating summary statistics
            .calculateSummaryStats = function(data, safe_varname, original_varname = NULL,
                                              true_level = NULL) {
                if (is.null(safe_varname)) return(NULL)

                # Use original name for display, safe name for data access
                display_name <- if (!is.null(original_varname)) original_varname else safe_varname

                # Ensure the column exists and contains logical data
                if (!safe_varname %in% names(data)) return(NULL)

                column_data <- data[[safe_varname]]

                # Ensure data is logical, convert if necessary
                if (!is.logical(column_data)) {
                    if (is.numeric(column_data)) {
                        column_data <- as.logical(column_data)
                    } else {
                        private$.addNotice(
                            "WARNING",
                            sprintf(.("Variable '%s' Was Left Out"), display_name),
                            sprintf(.("Variable '%s' holds %s values, which cannot be turned into the yes/no set membership this analysis needs, so its row in the summary table is left blank and it contributes no set to the diagrams. Pick a nominal or ordinal variable (or a 0/1 numeric one) and set its 'true' level in the options, or recode '%s' into two categories first, then run the analysis again."),
                                    display_name, class(column_data)[1], display_name)
                        )
                        return(NULL)
                    }
                }

                true_count <- sum(column_data, na.rm = TRUE)
                false_count <- sum(!column_data, na.rm = TRUE)
                total_count <- true_count + false_count

                data.frame(
                    Variable = display_name,
                    # The level the user nominated as "true" for this variable. Every
                    # sentence and label in the output calls that level "positive", so
                    # the level itself has to travel with the counts - it may be
                    # "Dead", "Absent" or "Grade 1" just as easily as "Positive".
                    Level = if (is.null(true_level)) NA_character_ else as.character(true_level),
                    TrueCount = true_count,
                    FalseCount = false_count,
                    TotalCount = total_count,
                    # total_count is 0 only if the column is entirely NA; 0/0 would put
                    # a NaN into a percent-formatted table column. Keep full double
                    # precision (jamovi's format: pc handles display rounding) so prose
                    # panels never suffer double-rounding contradictions (VAL-venn-04).
                    TruePercentage = if (total_count > 0) true_count / total_count else NA_real_,
                    stringsAsFactors = FALSE
                )
            },
            
            # Generate About This Analysis content
            .generateAboutAnalysis = function() {
                about_content <- paste0(
                    "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border-radius: 5px; margin-bottom: 15px; color: inherit;'>",
                    "<h4 style='color: inherit; margin-top: 0;'>", .("About Venn Diagrams"), "</h4>",
                    "<p><strong>", .("Purpose:"), "</strong> ", .("Venn diagrams visualize overlaps and intersections between categorical variables, commonly used in clinical research to analyze:"), "</p>",
                    "<ul style='margin-left: 20px;'>",
                    "<li>", .("Biomarker co-expression patterns"), "</li>",
                    "<li>", .("Treatment response combinations"), "</li>",
                    "<li>", .("Diagnostic criteria overlap"), "</li>",
                    "<li>", .("Comorbidity relationships"), "</li>",
                    "<li>", .("Risk factor associations"), "</li>",
                    "</ul>",
                    "<p><strong>", .("How to Use:"), "</strong></p>",
                    "<ol style='margin-left: 20px;'>",
                    "<li>", .("Select 2-7 categorical variables"), "</li>",
                    "<li>", .("Choose the 'true' level for each variable (e.g., 'Positive', 'Present', 'Yes')"), "</li>",
                    "<li>", .("Select one or more plot engines in the Plot Selection panel"), "</li>",
                    "<li>", .("Adjust visualization options as needed"), "</li>",
                    "<li>", .("Interpret intersections by reading the number printed in each region - the Venn shapes are fixed geometry, so the drawn area of a region does not encode how many cases it holds"), "</li>",
                    "</ol>",
                    "<p><strong>", .("Choosing a Plot Engine:"), "</strong></p>",
                    "<ul style='margin-left: 20px;'>",
                    "<li><strong>ggvenn:</strong> ", .("Classic Venn diagram for up to 4 variables"), "</li>",
                    "<li><strong>ggVennDiagram:</strong> ", .("Advanced Venn with extensive customization; recommended for 5 or more variables"), "</li>",
                    "<li><strong>UpSetR / ComplexUpset:</strong> ", .("Matrix-style intersection plots for many variables"), "</li>",
                    "</ul>",
                    "</div>"
                )
                self$results$aboutAnalysis$setContent(about_content)
            },
            
            # Generate clinical summary of overlap patterns
            .generateClinicalSummary = function(data, variables, summaryData) {
                if (is.null(data) || nrow(summaryData) < 2) return()
                
                # Calculate key intersections
                var_names <- summaryData$Variable
                total_n <- nrow(data)
                
                # Most prevalent set. which.max() returns only the FIRST maximum, so
                # a genuine tie was reported as if one variable were the winner and
                # the equally-common ones went unmentioned. Name all of them.
                largest_count <- max(summaryData$TrueCount, na.rm = TRUE)
                largest_vars <- summaryData$Variable[!is.na(summaryData$TrueCount) &
                                                     summaryData$TrueCount == largest_count]
                largest_var <- paste(largest_vars, collapse = ", ")
                largest_pct <- round((largest_count / total_n) * 100, 1)
                
                # Calculate 2-way intersection if we have 2+ variables
                intersection_analysis <- ""
                if (length(var_names) >= 2) {
                    # Resolve through the same unique lookup the columns were built
                    # with; make.names() here would reintroduce the collision.
                    lk <- private$.safe_lookup
                    col1 <- if (var_names[1] %in% names(lk)) lk[[var_names[1]]] else make.names(var_names[1])
                    col2 <- if (var_names[2] %in% names(lk)) lk[[var_names[2]]] else make.names(var_names[2])
                    var1_data <- as.logical(data[[col1]])
                    var2_data <- as.logical(data[[col2]])
                    both_true <- sum(var1_data & var2_data, na.rm = TRUE)
                    both_pct <- round((both_true / total_n) * 100, 1)
                    
                    has_level <- "Level" %in% names(summaryData)
                    lvl1 <- if (has_level) summaryData$Level[1] else NA_character_
                    lvl2 <- if (has_level) summaryData$Level[2] else NA_character_
                    lbl1 <- if (!is.na(lvl1))
                        sprintf("%s (%s)", htmltools::htmlEscape(var_names[1]), htmltools::htmlEscape(lvl1))
                    else
                        htmltools::htmlEscape(var_names[1])
                    lbl2 <- if (!is.na(lvl2))
                        sprintf("%s (%s)", htmltools::htmlEscape(var_names[2]), htmltools::htmlEscape(lvl2))
                    else
                        htmltools::htmlEscape(var_names[2])

                    key_inter_sentence <- if (identical(as.integer(both_true), 1L)) {
                        sprintf(.("1 case (%s%%) met both %s and %s."), both_pct, lbl1, lbl2)
                    } else {
                        sprintf(.("%s cases (%s%%) met both %s and %s."), both_true, both_pct, lbl1, lbl2)
                    }

                    intersection_analysis <- paste0(
                        "<p><strong>", .("Key Intersection:"), "</strong> ",
                        key_inter_sentence,
                        # Only the first two selected variables enter this sentence.
                        if (length(var_names) > 2)
                            paste0(" ", if (length(var_names) == 3L) {
                                sprintf(.("This figure covers those two sets only; the other selected variable (%s) does not enter it - read the diagram for higher-order intersections."),
                                        htmltools::htmlEscape(var_names[3]))
                            } else {
                                sprintf(.("This figure covers those two sets only; the other %d selected variables (%s) do not enter it - read the diagram for higher-order intersections."),
                                        length(var_names) - 2,
                                        htmltools::htmlEscape(paste(var_names[-(1:2)], collapse = ", ")))
                            })
                        else "",
                        "</p>"
                    )
                }
                
                # Generate clinical interpretation and statistical warnings
                clinical_interpretation <- private$.generateClinicalInterpretation(summaryData, var_names, total_n)
                statistical_warnings <- private$.validateStatisticalPower(summaryData, total_n)

                clinical_summary <- paste0(
                    "<div style='background-color: rgba(33, 149, 236, 0.1); padding: 15px; border-radius: 5px; border-left: 4px solid #3498db; color: inherit;'>",
                    "<h4 style='color: inherit; margin-top: 0;'>", .("Clinical Summary"), "</h4>",
                    "<p><strong>", .("Dataset:"), "</strong> ", if (total_n == 1L) .("1 case analyzed") else .fmt(.("{n} cases analyzed"), n = total_n), "</p>",
                    "<p><strong>", .("Most Prevalent:"), "</strong> ",
                    if (largest_count == 0L)
                        .("None of the selected variables had any positive cases (0 cases, 0%).")
                    else if (length(largest_vars) > 1 && largest_count == 1L)
                        sprintf(.("%s were equally the most common (1 case each, %s%%)."),
                                htmltools::htmlEscape(largest_var), largest_pct)
                    else if (length(largest_vars) > 1)
                        sprintf(.("%s were equally the most common (%s cases each, %s%%)."),
                                htmltools::htmlEscape(largest_var), largest_count, largest_pct)
                    else if (largest_count == 1L)
                        sprintf(.("%s was most common (1 case, %s%%)."),
                                htmltools::htmlEscape(largest_var), largest_pct)
                    else
                        sprintf(.("%s was most common (%s cases, %s%%)."),
                                htmltools::htmlEscape(largest_var), largest_count, largest_pct), "</p>",
                    intersection_analysis,
                    "<p><em>", .("Tip: Use the Venn diagram to visualize overlap patterns and the UpSet plot for detailed intersection analysis."), "</em></p>",
                    "</div>",
                    clinical_interpretation,
                    statistical_warnings
                )

                self$results$clinicalSummary$setContent(clinical_summary)
            },
            
            # Generate copy-ready report sentences
            .generateReportSentences = function(summaryData, data) {
                if (is.null(summaryData) || nrow(summaryData) == 0) return()

                var_names <- summaryData$Variable
                total_n <- nrow(data)

                # Create individual variable sentences. The level the user nominated as
                # "true" is named explicitly: it can be "Dead", "Absent" or "Grade 1"
                # just as easily as "Positive", and this prose is offered for pasting
                # into a manuscript.
                has_level <- "Level" %in% names(summaryData)
                individual_sentences <- sapply(seq_len(nrow(summaryData)), function(i) {
                    lvl <- if (has_level) summaryData$Level[i] else NA_character_
                    if (!is.na(lvl))
                        sprintf(if (total_n == 1L)
                                    .("%s was %s in %s of %s case (%s%%).")
                                else
                                    .("%s was %s in %s of %s cases (%s%%)."),
                                htmltools::htmlEscape(summaryData$Variable[i]),
                                htmltools::htmlEscape(lvl),
                                summaryData$TrueCount[i],
                                total_n,
                                round((summaryData$TrueCount[i] / total_n) * 100, 1))
                    else
                        sprintf(.("%s was positive in %s of %s cases (%s%%)."),
                                htmltools::htmlEscape(summaryData$Variable[i]),
                                summaryData$TrueCount[i],
                                total_n,
                                round((summaryData$TrueCount[i] / total_n) * 100, 1))
                })

                # Generate intersection analysis for clinical reporting
                intersection_sentences <- ""
                if (length(var_names) >= 2) {
                    # Calculate 2-way intersection
                    # Resolve through the same unique lookup the columns were built
                    # with; make.names() here would reintroduce the collision.
                    lk <- private$.safe_lookup
                    resolve <- function(nm) if (nm %in% names(lk)) lk[[nm]] else make.names(nm)
                    col1 <- resolve(var_names[1])
                    col2 <- resolve(var_names[2])
                    var1_data <- as.logical(data[[col1]])
                    var2_data <- as.logical(data[[col2]])
                    both_positive <- sum(var1_data & var2_data, na.rm = TRUE)
                    both_pct <- round((both_positive / total_n) * 100, 1)

                    # "Only" has to mean positive for THIS set and no other selected set.
                    # var1_data & !var2_data ignores sets 3..7, so with three or more
                    # variables it over-counted and contradicted the "Unique Members per
                    # Set" figures in the Set Calculations panel, which are computed the
                    # way this now is (degree == 1 over the full membership matrix).
                    all_cols <- vapply(var_names, resolve, character(1), USE.NAMES = FALSE)
                    all_cols <- all_cols[all_cols %in% names(data)]
                    member_mat <- as.matrix(data[, all_cols, drop = FALSE]) == TRUE
                    degree <- rowSums(member_mat, na.rm = TRUE)
                    var1_only <- sum(degree == 1 & var1_data, na.rm = TRUE)
                    var2_only <- sum(degree == 1 & var2_data, na.rm = TRUE)

                    lvl1 <- if (has_level) summaryData$Level[1] else NA_character_
                    lvl2 <- if (has_level) summaryData$Level[2] else NA_character_
                    lbl1 <- if (!is.na(lvl1))
                        sprintf("%s (%s)", htmltools::htmlEscape(var_names[1]), htmltools::htmlEscape(lvl1))
                    else
                        htmltools::htmlEscape(var_names[1])
                    lbl2 <- if (!is.na(lvl2))
                        sprintf("%s (%s)", htmltools::htmlEscape(var_names[2]), htmltools::htmlEscape(lvl2))
                    else
                        htmltools::htmlEscape(var_names[2])

                    cooc_sentence <- if (identical(as.integer(both_positive), 1L)) {
                        sprintf(.("Co-occurrence of %s and %s was observed in 1 case (%s%%)."),
                                lbl1, lbl2, both_pct)
                    } else {
                        sprintf(.("Co-occurrence of %s and %s was observed in %s cases (%s%%)."),
                                lbl1, lbl2, both_positive, both_pct)
                    }
                    excl1_pct <- round((var1_only / total_n) * 100, 1)
                    excl2_pct <- round((var2_only / total_n) * 100, 1)
                    excl1_sentence <- if (identical(as.integer(var1_only), 1L)) {
                        sprintf(.("1 case (%s%%) met only %s."), excl1_pct, lbl1)
                    } else {
                        sprintf(.("%s cases (%s%%) met only %s."), var1_only, excl1_pct, lbl1)
                    }
                    excl2_sentence <- if (identical(as.integer(var2_only), 1L)) {
                        sprintf(.("1 case (%s%%) met only %s."), excl2_pct, lbl2)
                    } else {
                        sprintf(.("%s cases (%s%%) met only %s."), var2_only, excl2_pct, lbl2)
                    }
                    intersection_sentences <- paste(cooc_sentence, excl1_sentence, excl2_sentence)

                    # The co-occurrence figure is pairwise; the "only" figures above are
                    # exclusive across every selected set. Say so, because with three or
                    # more sets the two clauses answer different questions.
                    if (length(var_names) > 2) {
                        caveat_sentence <- sprintf(
                            if (length(var_names) == 3L) {
                                .("The co-occurrence figure covers %s and %s alone, whereas \"only\" means meeting that condition and not the other %d selected variables; the remaining variable (%s) and the higher-order intersections are shown in the diagram and, if enabled, in the Set Calculations panel.")
                            } else {
                                .("The co-occurrence figure covers %s and %s alone, whereas \"only\" means meeting that condition and not the other %d selected variables; the remaining variables (%s) and the higher-order intersections are shown in the diagram and, if enabled, in the Set Calculations panel.")
                            },
                            lbl1, lbl2,
                            length(var_names) - 1,
                            htmltools::htmlEscape(paste(var_names[-(1:2)], collapse = ", ")))
                        intersection_sentences <- paste(intersection_sentences, caveat_sentence)
                    }
                }

                # Generate comprehensive clinical paragraph
                # Purely descriptive opener without unsourced qualitative bands (IND-venn-06a).
                positivity_clause <- ""
                if (length(var_names) >= 2) {
                    per_var_pct <- (summaryData$TrueCount / total_n) * 100
                    positivity_clause <- paste0(
                        " ",
                        sprintf(.("Across the selected variables, the average share of positive cases was %s%% (range across variables: %s%% to %s%%); overlap between variables is shown in the diagram and depends on how common each variable is."),
                                round(mean(per_var_pct), 1),
                                round(min(per_var_pct), 1),
                                round(max(per_var_pct), 1)))
                }
                opener_sentence <- if (identical(as.integer(total_n), 1L)) {
                    .("Analysis of 1 case produced the following set membership counts.")
                } else {
                    sprintf(.("Analysis of %s cases produced the following set membership counts."), total_n)
                }
                clinical_paragraph <- paste0(
                    opener_sentence, " ",
                    paste(individual_sentences, collapse = " "),
                    positivity_clause
                )

                report_content <- paste0(
                    "<div style='background-color: rgba(33, 152, 33, 0.07); padding: 15px; border-radius: 5px; border-left: 4px solid #27ae60; color: inherit;'>",
                    "<h4 style='color: inherit; margin-top: 0;'>", .("Copy-Ready Report Sentences"), "</h4>",
                    "<div style='background-color: rgba(255, 255, 255, 0.06); padding: 12px; border-radius: 3px; font-family: Georgia, serif; line-height: 1.6; border: 1px solid #e9ecef; color: inherit;'>",
                    "<h6 style='margin: 0 0 8px 0; color: inherit;'>", .("Clinical Report Template"), "</h6>",
                    "<p style='margin: 0 0 10px 0;'>", clinical_paragraph, "</p>",
                    if (intersection_sentences != "") paste0("<p style='margin: 0;'>", intersection_sentences, "</p>") else "",
                    "</div>",
                    "<div style='background-color: rgba(255, 255, 255, 0.06); padding: 10px; border-radius: 3px; margin-top: 8px; border: 1px solid #e9ecef; color: inherit;'>",
                    "<h6 style='margin: 0 0 6px 0; color: inherit;'>", .("Individual Variable Summary"), "</h6>",
                    "<ul style='margin: 0; padding-left: 20px;'>",
                    paste0("<li>", individual_sentences, "</li>", collapse = ""),
                    "</ul>",
                    "</div>",
                    "<div style='margin-top: 10px; padding: 8px; background-color: rgba(33, 144, 255, 0.11); border-radius: 3px; color: inherit;'>",
                    "<small><strong>", .("Usage:"), "</strong> ",
                    .("Select and copy text from either template above. The clinical report template provides publication-ready prose, while the summary offers bullet-point details."),
                    "</small>",
                    "</div>",
                    "</div>"
                )
                
                self$results$reportSentences$setContent(report_content)
            },
            
            # Generate assumptions and interpretation guide
            .generateAssumptions = function() {
                assumptions_content <- paste0(
                    "<div style='background-color: rgba(255, 211, 33, 0.16); padding: 15px; border-radius: 5px; border-left: 4px solid #f39c12; color: inherit;'>",
                    "<h4 style='color: inherit; margin-top: 0;'>", .("Interpretation Guide & Assumptions"), "</h4>",
                    
                    "<h5>", .("How to Interpret:"), "</h5>",
                    "<ul style='margin-left: 20px;'>",
                    "<li><strong>", .("Venn Diagram:"), "</strong> ", .("Circle overlaps show which sets a group of cases belongs to; the count printed in a region, not its drawn area, is the number of cases. How many cases fall in an intersection depends on how common each variable is and does not by itself measure association."), "</li>",
                    "<li><strong>", .("UpSet Plot:"), "</strong> ", .("Bar heights show intersection sizes. Dots below indicate which variables are included."), "</li>",
                    "<li><strong>", .("Summary Table:"), "</strong> ", .("Shows counts and percentages for each variable individually."), "</li>",
                    "</ul>",
                    
                    "<h5>", .("Important Assumptions:"), "</h5>",
                    "<ul style='margin-left: 20px;'>",
                    "<li>", .("Variables are categorical with clearly defined 'true' levels"), "</li>",
                    "<li>", .("Cases are independent observations"), "</li>",
                    "<li>", .("Missing data is handled by exclusion"), "</li>",
                    "<li>", .("Visualization shows patterns, not statistical significance"), "</li>",
                    "</ul>",
                    
                    "<h5>", .("Clinical Considerations:"), "</h5>",
                    "<ul style='margin-left: 20px;'>",
                    "<li>", .("Consider sample size when interpreting small intersections"), "</li>",
                    "<li>", .("Large overlaps may reflect high positivity rates rather than a shared mechanism; test association formally before interpreting them"), "</li>",
                    "<li>", .("Use statistical tests for formal association analysis"), "</li>",
                    "<li>", .("Consider clinical context when interpreting patterns"), "</li>",
                    "</ul>",
                    "</div>"
                )
                
                self$results$assumptions$setContent(assumptions_content)
            },

            # Helper function for ggvenn plotting (classic)
            .plotGgVenn = function(mydata2, namescolumn2, ggtheme, labels = NULL) {
                # Restore original variable names before passing to ggvenn (which quotes
                # column names via rlang::sym()), avoiding make.names() labels like CD4..1
                # or Marker.A on the figure (VAL-venn-01).
                mydata2 <- private$.restoreDisplayNames(mydata2, labels)
                plot_cols <- names(mydata2)

                # Generate the Venn Diagram using ggvenn with an Okabe-Ito
                # colorblind-safe default palette (up to 4 sets).
                plot <- ggvenn::ggvenn(
                    data = mydata2,
                    columns = plot_cols,
                    fill_color = c("#0072B2", "#E69F00", "#009E73", "#CC79A7")
                )

                # Strip discrete scales from jamovi's ggtheme list so ggvenn keeps
                # its own fill_color palette without a scale-replacement message.
                theme_only <- if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
                    Filter(function(el) inherits(el, "theme"), ggtheme)
                } else {
                    ggtheme
                }

                # Enhance the plot with a title and a refined theme for improved presentation.
                if (length(theme_only) > 0L) {
                    plot <- plot + theme_only
                }
                plot <- plot +
                    ggplot2::ggtitle(.("Venn Diagram of Selected Variables")) +
                    ggplot2::theme(
                        plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
                        axis.line.x = ggplot2::element_blank(),
                        axis.text.x = ggplot2::element_blank(),
                        axis.ticks.x = ggplot2::element_blank(),
                        axis.title.x = ggplot2::element_blank(),
                        axis.line.y = ggplot2::element_blank(),
                        axis.text.y = ggplot2::element_blank(),
                        axis.ticks.y = ggplot2::element_blank(),
                        axis.title.y = ggplot2::element_blank()
                    )

                return(plot)
            },

            # Alias user column names that collide with internal columns created by
            # UpSetR or ComplexUpset (e.g. x, color, intersection, group, name).
            .aliasUpsetColumns = function(df, reserved) {
                orig_names <- names(df)
                safe_names <- orig_names
                needs_alias <- orig_names %in% reserved
                if (any(needs_alias)) {
                    candidates <- make.unique(
                        c(orig_names, paste0(".__upset_var_", seq_len(sum(needs_alias)), "__")),
                        sep = "_"
                    )
                    safe_names[needs_alias] <- utils::tail(candidates, sum(needs_alias))
                    names(df) <- safe_names
                }
                list(
                    data = df,
                    safe_names = safe_names,
                    label_map = stats::setNames(orig_names, safe_names),
                    aliased = any(needs_alias)
                )
            },

            # Recursively restore aliased set names inside UpSetR grob text labels.
            .relabelUpsetGrob = function(grob, label_map) {
                if (!is.list(grob)) return(grob)
                if (!is.null(grob$label) && is.character(grob$label)) {
                    grob$label <- vapply(grob$label, function(lbl) {
                        lead <- if (startsWith(lbl, " ")) " " else ""
                        core <- if (nzchar(lead)) substring(lbl, 2L) else lbl
                        if (core %in% names(label_map)) {
                            paste0(lead, unname(label_map[[core]]))
                        } else {
                            lbl
                        }
                    }, character(1), USE.NAMES = FALSE)
                }
                if (!is.null(grob$children)) {
                    for (nm in names(grob$children)) {
                        grob$children[[nm]] <- private$.relabelUpsetGrob(grob$children[[nm]], label_map)
                    }
                }
                if (!is.null(grob$grobs)) {
                    for (i in seq_along(grob$grobs)) {
                        grob$grobs[[i]] <- private$.relabelUpsetGrob(grob$grobs[[i]], label_map)
                    }
                }
                grob
            },

            # Helper function for UpSetR plotting
            .plotUpsetRHelper = function(mydata2, labels = NULL) {
                # Restore original variable names so UpSetR displays the user's real set
                # names instead of make.names() identifiers (VAL-venn-01).
                mydata2 <- private$.restoreDisplayNames(mydata2, labels)
                alias_info <- private$.aliasUpsetColumns(
                    mydata2,
                    c("x", "y", "color", "freq", "group", "name", "intersection", "set", "value")
                )
                mydata2 <- alias_info$data

                # UpSetR:::Counter() drops all-zero rows, so a dataset with zero positive
                # cases in every variable leaves 0 rows and crashes UpSetR with
                # "argument of length 0" (VAL-venn-02). Show a clear message plot instead.
                if (nrow(mydata2) == 0L || sum(rowSums(mydata2) > 0) == 0L) {
                    msg <- paste0(
                        .("Classic UpSet Plot: No Positive Cases"),
                        "\n\n",
                        .("None of the analyzed observations are positive for any selected variable."),
                        "\n",
                        .("The Classic UpSet plot displays only non-empty intersections."),
                        "\n\n",
                        .("Enable Annotated UpSet plot, Classic Venn diagram, or Advanced Venn diagram to view the all-negative cohort.")
                    )
                    return(
                        ggplot2::ggplot() +
                            ggplot2::annotate("text", x = 0.5, y = 0.5, label = msg,
                                              hjust = 0.5, vjust = 0.5, size = 4,
                                              color = "#2c3e50", lineheight = 1.2) +
                            ggplot2::theme_void() +
                            ggplot2::theme(
                                plot.background = ggplot2::element_rect(fill = "#f8f9fa", color = "#dee2e6"),
                                plot.margin = ggplot2::margin(20, 20, 20, 20)
                            ) +
                            ggplot2::xlim(0, 1) +
                            ggplot2::ylim(0, 1)
                    )
                }

                # Get user options.
                # minSize is deliberately NOT read here: UpSetR's `cutoff` only takes
                # effect in its group.by = "sets" branch, which this code never selects,
                # so passing it did nothing (verified: cutoff = 0 and cutoff = 50 give
                # byte-identical Main_bar data). The ComplexUpset engine applies the
                # filter; .run() posts a notice when the two disagree.
                sortBy <- self$options$sortBy
                showAnnotations <- isTRUE(self$options$showAnnotations)
                if (!is.character(sortBy) || length(sortBy) != 1L || !sortBy %in% c("freq", "degree", "none"))
                    sortBy <- "freq"

                # Determine order.by parameter
                orderBy <- switch(sortBy,
                    "freq" = "freq",
                    "degree" = "degree",
                    "none" = "freq",  # Default to "freq" instead of NULL to avoid xtfrm error
                    "freq"  # default
                )

                # UpSetR::upset() has two traps:
                # 1. It defaults to nsets = 5 and silently drops the smallest sets beyond 5.
                # 2. UpSetR:::FindStartEnd() scans inward for columns with levels ("0","1")
                #    or ("1") and SILENTLY SKIPS leading or trailing all-zero columns (or
                #    crashes on 2-set one-empty-set / n = 1 data) (VAL-venn-02).
                # Bookending `mydata2` with two unique all-1L sentinel columns outside
                # `sets = actual_sets` forces FindStartEnd() to span every user column
                # while Remove()/Wanted() immediately strips both sentinels before counting.
                actual_sets <- names(mydata2)
                nsets <- length(actual_sets)
                pad_names <- utils::tail(
                    make.unique(c(actual_sets, ".__upset_pad_l__", ".__upset_pad_r__")), 2L)
                pad_vec <- rep(1L, nrow(mydata2))
                upset_input <- cbind(
                    stats::setNames(data.frame(pad_vec, check.names = FALSE), pad_names[1]),
                    mydata2,
                    stats::setNames(data.frame(pad_vec, check.names = FALSE), pad_names[2])
                )

                # Create UpSetR plot
                # Note: For UpSetR, showAnnotations controls text visibility and scaling.
                # text.scale multiplies UpSetR's base sizes: 8.3 pt axis titles, 7 pt tick
                # labels and set names, 2.2 mm (6.3 pt) bar counts. jamovi draws at 72 ppi
                # on a standard-resolution display, where its image device draws no plain
                # text under 8 px, so every product below stays at 8 pt or more: the old
                # scales lost the set-size tick labels and the bar counts with annotations
                # on, and every label including the set names with annotations off.
                if (showAnnotations) {
                    # Enhanced visibility: larger text and show intersection sizes
                    plot <- UpSetR::upset(
                        upset_input,
                        sets = actual_sets,
                        nsets = nsets,
                        nintersects = NA,
                        order.by = orderBy,
                        text.scale = c(1.5, 1.3, 1.2, 1.2, 2, 1.5),
                        show.numbers = "yes"
                    )
                } else {
                    # Minimal text: the smallest readable scaling, and no bar counts
                    plot <- UpSetR::upset(
                        upset_input,
                        sets = actual_sets,
                        nsets = nsets,
                        nintersects = NA,
                        order.by = orderBy,
                        text.scale = c(1.1, 1.2, 1.1, 1.2, 1.3, 1.3),
                        show.numbers = "no"
                    )
                }

                if (isTRUE(alias_info$aliased)) {
                    plot$Matrix <- private$.relabelUpsetGrob(plot$Matrix, alias_info$label_map)
                    if (!is.null(plot$Set_names)) {
                        hit <- plot$Set_names %in% names(alias_info$label_map)
                        plot$Set_names[hit] <- unname(alias_info$label_map[plot$Set_names[hit]])
                    }
                    if (!is.null(plot$labels)) {
                        plot$labels <- vapply(plot$labels, function(lbl) {
                            lead <- if (startsWith(lbl, " ")) " " else ""
                            core <- if (nzchar(lead)) substring(lbl, 2L) else lbl
                            if (core %in% names(alias_info$label_map)) {
                                paste0(lead, unname(alias_info$label_map[[core]]))
                            } else {
                                lbl
                            }
                        }, character(1), USE.NAMES = FALSE)
                    }
                }

                # The title is drawn by .plotUpsetR AFTER print(); see the comment there.
                return(plot)
            },

            # Helper function for ComplexUpset plotting
            .plotComplexUpsetHelper = function(mydata2, labels = NULL, pattern_counts = NULL) {
                private$.checkpoint()
                # Restore original variable names so ComplexUpset displays the user's real
                # set names instead of make.names() identifiers (VAL-venn-01).
                mydata2 <- private$.restoreDisplayNames(mydata2, labels)
                # Get user options
                sortBy <- self$options$sortBy
                minSize <- self$options$minSize
                showAnnotations <- isTRUE(self$options$showAnnotations)
                if (!is.character(sortBy) || length(sortBy) != 1L || !sortBy %in% c("freq", "degree", "none"))
                    sortBy <- "freq"
                if (!is.numeric(minSize) || length(minSize) != 1L || is.na(minSize) || minSize < 0)
                    minSize <- 0L
                minSize <- as.integer(minSize)

                # Prepare data for ComplexUpset (convert back to logical from integer)
                alias_info <- private$.aliasUpsetColumns(
                    mydata2,
                    c("intersection", "exclusive_intersection", "inclusive_intersection",
                      "exclusive_union", "inclusive_union", "group", "value", "x", "y", "color", "name")
                )
                upset_data <- alias_info$data
                for (col in names(upset_data)) {
                    upset_data[[col]] <- as.logical(upset_data[[col]])
                }

                # ComplexUpset keeps the sort KEY and the sort DIRECTION in two
                # separate arguments. sort_intersections alone only ever orders by
                # cardinality, so "Sort intersections by: Degree" used to hand back a
                # size-ordered plot with no indication that the option was ignored.
                sort_mode <- switch(sortBy,
                    "freq" = "descending",
                    "degree" = "descending",
                    "none" = FALSE,
                    "descending"  # default
                )
                # Verified against ComplexUpset 1.3.3 and UpSetR 1.4.1 on 3 sets:
                # sort_intersections_by = "degree" with "descending" lists the
                # HIGHEST-degree intersections FIRST (x order: 1-2-3, 2-3, 1-3, 1-2,
                # 3, 2, 1, Outside). UpSetR agrees, because .plotUpsetRHelper passes a
                # length-1 order.by = "degree", so Counter() uses decreasing[1] = TRUE
                # (its default `decreasing = c(T, F)`); the triple intersection comes
                # out at x = 1. Do NOT flip either engine without re-checking the other:
                # order.by = c("freq", "degree") would take decreasing[2] = FALSE and
                # reverse UpSetR only.
                sort_key <- if (sortBy == "degree") "degree" else "cardinality"

                # ComplexUpset::upset() ABORTS - "No intersections left after filtering:
                # the maximal size for `min_size` for this dataset is N" - as soon as
                # min_size exceeds the largest exclusive intersection, and minSize is a
                # free TextBox with no upper bound. Verified against ComplexUpset 1.3.3
                # that the maximum it compares against INCLUDES the all-negative
                # ("Outside of known sets") region, so the guard is taken over every
                # membership pattern. .run() posts a notice when the guard bites.
                # Clamping to max_intersection is NOT safe: ComplexUpset keeps
                # intersections with size >= min_size, so min_size = max keeps ONLY the
                # single largest pattern and silently drops every other bar (verified
                # with ComplexUpset::upset_data() on histopathology LVI/PNI/
                # PreinvasiveComponent: min_size = 77 leaves "Outside of known sets"
                # alone, 1 of 8 patterns). An unsatisfiable filter is therefore dropped
                # altogether, which is what the notice in .run() tells the user.
                if (is.null(pattern_counts) && nrow(upset_data) > 0L) {
                    pattern_counts <- table(apply(upset_data, 1, paste, collapse = "|"))
                }
                max_intersection <- if (length(pattern_counts)) max(pattern_counts) else 0L
                effective_min_size <- if (minSize > max_intersection) 0 else minSize
                n_bars <- sum(pattern_counts >= effective_min_size)

                # Percentage labels ride on the intersection-size bars that are already
                # drawn, instead of stacking a second, redundant panel on top of them.
                # The label expression MUST use ComplexUpset's own size-mode helper:
                # rlang::sym('intersection_size') resolves to a non-numeric column when
                # the aesthetics are computed, and the whole plot died with
                # "non-numeric argument to binary operator" as soon as the user ticked
                # "Intersection labels". The denominator is the full analysed cohort, not
                # sum() over the DISPLAYED intersections, so the percentages keep
                # meaning "share of all cases" even when minSize hides small bars.
                # text_mapping REPLACES the default count label rather than adding to
                # it, so the count is written into the same label - the analysis tells
                # the user elsewhere to report raw counts alongside percentages.
                n_cases <- nrow(upset_data)
                # The list key is the size axis title, so it is translated.
                base_annotations_list <- stats::setNames(list(
                    if (showAnnotations && n_bars > 32L) {
                        # Keep a single vertical label per bar. Reserve space above
                        # the tallest bars so none of the labels need to be dropped.
                        ComplexUpset::intersection_size(
                            bar_number_threshold = 1,
                            # 2.9 mm is 8.3 pt, the smallest size jamovi's image
                            # device draws on a standard-resolution display. The
                            # earlier 2.8 mm and 2.2 mm labels (8.0 and 6.3 pt) were
                            # not drawn there at all; a dense plot gets the
                            # "labels may overlap" notice instead of smaller text.
                            text = list(size = 2.9,
                                        angle = 90, vjust = 0.5, hjust = -0.1),
                            text_mapping = ggplot2::aes(label = paste0(
                                !!ComplexUpset::get_size_mode('exclusive_intersection'),
                                ' (',
                                round(100 * !!ComplexUpset::get_size_mode('exclusive_intersection') / n_cases, 1),
                                '%)'))
                        ) + ggplot2::scale_y_continuous(
                            expand = ggplot2::expansion(mult = c(0, 0.3)))
                    } else if (showAnnotations) {
                        ComplexUpset::intersection_size(
                            text = list(size = 3),
                            text_mapping = ggplot2::aes(label = paste0(
                                !!ComplexUpset::get_size_mode('exclusive_intersection'),
                                '\n',
                                round(100 * !!ComplexUpset::get_size_mode('exclusive_intersection') / n_cases, 1),
                                '%'))
                        )
                    } else {
                        ComplexUpset::intersection_size(
                            text = list(size = 3)
                        )
                    }
                ), .("Intersection size"))

                plot <- ComplexUpset::upset(
                    data = upset_data,
                    intersect = names(upset_data),
                    labeller = if (isTRUE(alias_info$aliased)) {
                        function(s) ifelse(s %in% names(alias_info$label_map),
                                           unname(alias_info$label_map[s]), s)
                    } else {
                        identity
                    },
                    min_size = effective_min_size,
                    # Without this ComplexUpset removes the row of any selected set whose
                    # intersections all fall below min_size, while the remaining bars
                    # keep counts that are defined with that set.
                    keep_empty_groups = TRUE,
                    sort_intersections = sort_mode,
                    sort_intersections_by = sort_key,
                    sort_sets = sort_mode,
                    # `name` titles the x axis under the dot matrix, which lists set
                    # combinations; the bar heights are titled by the annotation above.
                    name = .("Intersection"),
                    width_ratio = 0.1,
                    height_ratio = 0.8,
                    wrap = TRUE,
                    base_annotations = base_annotations_list,
                    matrix = ComplexUpset::intersection_matrix(
                        geom = ggplot2::geom_point(size = if (n_bars > 96L) 1.6 else 3)
                    ),
                    themes = ComplexUpset::upset_modify_themes(list(
                        'intersections_matrix' = ggplot2::theme(
                            axis.text.y = ggplot2::element_text(size = 8)
                        ),
                        'overall_sizes' = ggplot2::theme(
                            axis.text.x = ggplot2::element_text(size = 8)
                        )
                    ))
                )

                # Add title
                plot <- plot +
                    ggplot2::ggtitle(.("Annotated UpSet Plot of Selected Variables")) +
                    ggplot2::theme(
                        plot.title = ggplot2::element_text(hjust = 0.5, face = "bold", size = 14)
                    )

                return(plot)
            },

            # Map the "Venn diagram shape" option onto a real ggVennDiagram shape_id.
            # The available (family, number-of-sets) combinations are read from the
            # package rather than restated here, so the mapping cannot drift out of
            # date. Returns NULL - i.e. leave the choice automatic - when the requested
            # family has no shape for this number of sets.
            .vennShapeId = function(shapeType, num_sets) {
                if (is.null(shapeType) || shapeType == "auto")
                    return(NULL)

                tryCatch({
                    shapes <- ggVennDiagram::get_shapes()
                    match_rows <- shapes[shapes$type == shapeType & shapes$nsets == num_sets, , drop = FALSE]
                    if (nrow(match_rows) == 0)
                        return(NULL)
                    as.character(match_rows$shape_id[1])
                }, error = function(e) NULL)
            },

            # Index of the layer that draws the SET NAMES in a ggVennDiagram plot.
            # It is the geom_text layer whose data names the sets; the region-label
            # layer is distinguished by carrying a "percent" column. Returns NA when
            # the layer cannot be identified (e.g. after an upstream change), and every
            # caller treats NA as "leave the plot alone".
            .setLabelLayerIndex = function(plot) {
                if (is.null(plot$layers) || length(plot$layers) == 0)
                    return(NA_integer_)
                hits <- which(vapply(plot$layers, function(ly) {
                    inherits(ly$geom, "GeomText") &&
                        is.data.frame(ly$data) &&
                        "name" %in% names(ly$data) &&
                        !("percent" %in% names(ly$data))
                }, logical(1)))
                if (length(hits) == 0) NA_integer_ else hits[1]
            },

            # Helper function for ggVennDiagram plotting (advanced)
            .plotGgVennDiagramHelper = function(mydata2, namescolumn2, ggtheme, theme, labels = NULL) {
                private$.checkpoint()
                # Number of analysed cases and all-negative complement count, captured
                # before mydata2 is replaced by the index-list form below. total_n is the
                # denominator every other output in this analysis uses for percentages.
                total_n <- nrow(mydata2)
                none_n <- if (total_n > 0L)
                    sum(rowSums(as.matrix(mydata2) != 0 & as.matrix(mydata2) != FALSE, na.rm = TRUE) == 0L)
                else 0L

                # ggVennDiagram expects a list of vectors containing row indices where each variable is TRUE
                # Convert dataframe format to list format

                # First convert to logical if needed
                if (all(sapply(mydata2, function(x) all(x %in% c(0, 1))))) {
                    mydata2 <- as.data.frame(
                        lapply(mydata2, as.logical),
                        check.names = FALSE,
                        stringsAsFactors = FALSE)
                }

                # Convert to list format required by ggVennDiagram
                venn_list <- list()
                for (col_name in namescolumn2) {
                    if (col_name %in% names(mydata2)) {
                        # Get row indices where this variable is TRUE
                        true_indices <- which(mydata2[[col_name]] == TRUE)
                        venn_list[[col_name]] <- true_indices
                    }
                }

                # Use the list format for ggVennDiagram
                mydata2 <- venn_list

                # Get user options for ggVennDiagram
                shapeType <- self$options$shapeType
                regionLabels <- self$options$regionLabels
                labelGeometry <- self$options$labelGeometry
                labelPrecisionDigits <- self$options$labelPrecisionDigits
                setNameSize <- self$options$setNameSize
                labelSize <- self$options$labelSize
                edgeSize <- self$options$edgeSize
                edgeColor <- self$options$edgeColor
                edgeLineType <- self$options$edgeLineType
                edgeAlpha <- self$options$edgeAlpha
                fillAlpha <- self$options$fillAlpha
                showSetLabels <- self$options$showSetLabels
                setLabelColor <- self$options$setLabelColor
                fillColorMapping <- self$options$fillColorMapping
                colorPalette <- self$options$colorPalette

                # Both colours are free-text options. An unknown name reaches ggplot2
                # as "Unknown colour name: reddd" during grob conversion and destroys
                # the whole figure. Fall back to black here; .run() names the rejected
                # string in a notice.
                if (!private$.isColour(edgeColor)) edgeColor <- "black"
                if (!private$.isColour(setLabelColor)) setLabelColor <- "black"

                # Defense-in-depth bounds/enum backstops for direct R callers using
                # run(noThrow = TRUE) after mutating options past .a.yaml limits.
                if (!is.character(regionLabels) || length(regionLabels) != 1L ||
                    !regionLabels %in% c("count", "percent", "both", "none"))
                    regionLabels <- "count"
                if (!is.character(labelGeometry) || length(labelGeometry) != 1L ||
                    !labelGeometry %in% c("label", "text"))
                    labelGeometry <- "label"
                if (!is.character(edgeLineType) || length(edgeLineType) != 1L ||
                    !edgeLineType %in% c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash"))
                    edgeLineType <- "solid"
                if (!is.numeric(labelPrecisionDigits) || length(labelPrecisionDigits) != 1L ||
                    is.na(labelPrecisionDigits) || labelPrecisionDigits < 0 || labelPrecisionDigits > 3)
                    labelPrecisionDigits <- 1L
                labelPrecisionDigits <- as.integer(labelPrecisionDigits)
                if (!is.numeric(setNameSize) || length(setNameSize) != 1L ||
                    is.na(setNameSize) || setNameSize < 1 || setNameSize > 20)
                    setNameSize <- 5
                if (!is.numeric(labelSize) || length(labelSize) != 1L ||
                    is.na(labelSize) || labelSize < 1 || labelSize > 20)
                    labelSize <- 4
                if (!is.numeric(edgeSize) || length(edgeSize) != 1L ||
                    is.na(edgeSize) || edgeSize < 0.1 || edgeSize > 5)
                    edgeSize <- 1
                if (!is.numeric(edgeAlpha) || length(edgeAlpha) != 1L ||
                    is.na(edgeAlpha) || edgeAlpha < 0 || edgeAlpha > 1)
                    edgeAlpha <- 1
                if (!is.numeric(fillAlpha) || length(fillAlpha) != 1L ||
                    is.na(fillAlpha) || fillAlpha < 0 || fillAlpha > 1)
                    fillAlpha <- 0.5
                showSetLabels <- isTRUE(showSetLabels)
                fillColorMapping <- isTRUE(fillColorMapping)

                # Determine the shape. ggVennDiagram selects a shape through `shape_id`,
                # which is looked up BEFORE the plot is drawn (process_data(shape_id=)).
                # The previous code built a `type` argument, which is not a formal of
                # ggVennDiagram at all: it fell into `...`, was forwarded to plot_venn(),
                # never reached shape selection, raised no error, and left the shape
                # permanently automatic. The eligibility rules it encoded were wrong too
                # (triangle exists for 6 sets, not 3), so the family/set-count table is
                # now read from the package instead of being restated here.
                num_sets <- length(mydata2)
                shape_params <- list()
                shape_id <- private$.vennShapeId(shapeType, num_sets)
                if (!is.null(shape_id))
                    shape_params$shape_id <- shape_id

                # Get original names for display using name mapping if available
                display_names <- namescolumn2
                if (length(labels) > 0) {
                    display_names <- sapply(namescolumn2, function(name) {
                        if (name %in% names(labels)) {
                            labels[[name]]
                        } else {
                            name
                        }
                    })
                }

                # Create the base ggVennDiagram plot with advanced options
                plot_args <- list(
                    x = mydata2,
                    # ALWAYS pass the real names. category.names = NULL does not hide the
                    # set labels - ggVennDiagram strips the names and then auto-generates
                    # "Set_1", "Set_2", ..., so unticking "Set names" used to produce a
                    # figure labelled Set_1/Set_2 with no recoverable mapping back to the
                    # variables. Hiding is done after the plot is built, further down.
                    category.names = display_names,
                    label = regionLabels,
                    label_geom = labelGeometry,
                    label_percent_digit = labelPrecisionDigits,
                    label_size = labelSize,
                    # `set_size`, not `set_name_size`: the latter is not a ggVennDiagram
                    # parameter, so it was swallowed by `...` and the slider did nothing.
                    set_size = setNameSize,
                    edge_size = edgeSize,
                    edge_lty = edgeLineType,
                    # edgeAlpha has no ggVennDiagram parameter at all (no `edge_alpha`
                    # anywhere in plot_venn's body); it is applied to the boundary layer
                    # after the plot is built, further down.
                    set_color = edgeColor  # boundary AND set-name colour in ggVennDiagram
                )

                # Add shape parameters if specified
                if (length(shape_params) > 0) {
                    plot_args <- c(plot_args, shape_params)
                }

                # Create the plot
                plot <- do.call(ggVennDiagram::ggVennDiagram, plot_args)

                # ggVennDiagram::plot_venn computes its region percentages as
                # count / sum(count) over the drawn regions, i.e. over the UNION of the
                # sets. Every other number in this analysis - the Summary of True Counts
                # table, the clinical and copy-ready prose, the ggvenn labels, the
                # ComplexUpset bar labels - is a share of all analysed cases. Verified
                # on n = 100 with A-only 28, B-only 22, both 16, neither 34: ggvenn
                # printed "28 (28.0%)" while ggVennDiagram printed 42% for the same
                # region (28/66). Recompute the label columns against total_n so one
                # denominator holds across the whole analysis. The aes is
                # aes(label = .data[[label]]) over "count"/"percent"/"both", so
                # rewriting the columns is enough; label = "none" leaves no such layer
                # and the loop below simply finds nothing.
                region_layer <- which(vapply(plot$layers, function(ly)
                    is.data.frame(ly$data) && all(c("count", "percent") %in% names(ly$data)),
                    logical(1)))
                if (length(region_layer) > 0 && total_n > 0) {
                    rd <- plot$layers[[region_layer[1]]]$data
                    rd$percent <- paste0(
                        formatC(rd$count * 100 / total_n, format = "f", digits = labelPrecisionDigits), "%")
                    if ("both" %in% names(rd))
                        rd$both <- paste(base::format(rd$count, big.mark = ",", big.interval = 3L, trim = TRUE),
                                         paste0("(", rd$percent, ")"), sep = "\n")
                    plot$layers[[region_layer[1]]]$data <- rd
                }

                # Determine base fill colours from the jamovi theme or use defaults
                base_fill_colors <- theme$fill
                if (is.null(base_fill_colors) || length(base_fill_colors) == 0) {
                    base_fill_colors <- c("#FFFFFF", "#79A6EA")
                } else if (length(base_fill_colors) == 1) {
                    base_fill_colors <- rep(base_fill_colors[1], 2)
                } else {
                    base_fill_colors <- base_fill_colors[1:2]
                }

                build_palette_scale <- function() {
                    if (!isTRUE(fillColorMapping) || colorPalette == "default") {
                        return(NULL)
                    }

                    tryCatch({
                        if (colorPalette %in% c("viridis", "plasma", "magma", "inferno", "cividis")) {
                            palette_fun <- switch(colorPalette,
                                "viridis" = viridis::viridis,
                                "plasma" = viridis::plasma,
                                "magma" = viridis::magma,
                                "inferno" = viridis::inferno,
                                "cividis" = viridis::cividis
                            )
                            cols <- palette_fun(6)
                            cols <- grDevices::adjustcolor(cols, alpha.f = fillAlpha)
                            return(ggplot2::scale_fill_gradientn(
                                colours = cols, name = .("Count"), guide = "colorbar"))
                        }

                        # Restrict continuous count shading to sequential RColorBrewer
                        # palettes so fill luminance tracks intersection count
                        # monotonically (Harrower & Brewer 2003, IND-venn-02).
                        if (requireNamespace("RColorBrewer", quietly = TRUE) &&
                            colorPalette %in% rownames(RColorBrewer::brewer.pal.info) &&
                            identical(as.character(RColorBrewer::brewer.pal.info[colorPalette, "category"]), "seq")) {
                            max_colors <- RColorBrewer::brewer.pal.info[colorPalette, "maxcolors"]
                            cols <- RColorBrewer::brewer.pal(n = min(9, max_colors), name = colorPalette)
                            cols <- grDevices::adjustcolor(cols, alpha.f = fillAlpha)
                            return(ggplot2::scale_fill_gradientn(
                                colours = cols, name = .("Count"), guide = "colorbar"))
                        }

                        NULL
                    }, error = function(e) NULL)
                }

                palette_scale <- build_palette_scale()
                if (is.null(palette_scale)) {
                    adjusted_colors <- grDevices::adjustcolor(base_fill_colors, alpha.f = fillAlpha)
                    # Flatten the scale when fillColorMapping is FALSE; show Count
                    # colorbar when fillColorMapping is TRUE so readers can decode shading.
                    palette_scale <- if (!isTRUE(fillColorMapping))
                        ggplot2::scale_fill_gradient(
                            low = adjusted_colors[length(adjusted_colors)],
                            high = adjusted_colors[length(adjusted_colors)],
                            guide = "none")
                    else
                        ggplot2::scale_fill_gradient(
                            low = adjusted_colors[1],
                            high = adjusted_colors[length(adjusted_colors)],
                            name = .("Count"),
                            guide = "colorbar")
                }

                theme_only <- if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
                    Filter(function(el) inherits(el, "theme"), ggtheme)
                } else {
                    ggtheme
                }
                if (length(theme_only) > 0L) {
                    plot <- plot + theme_only
                }

                if (!is.null(palette_scale)) {
                    plot <- plot + palette_scale
                }

                # Set-name labels and boundary transparency are layer properties, and a
                # ggplot2 theme cannot reach either: the set names are drawn by
                # plot_venn as a geom_text layer that carries its own colour, so
                # theme(text = element_text(color = ...)) recoloured the plot TITLE and
                # left the set names untouched. Operate on the layers instead.
                set_label_layer <- private$.setLabelLayerIndex(plot)

                if (!showSetLabels && !is.na(set_label_layer)) {
                    plot$layers[[set_label_layer]] <- NULL
                    set_label_layer <- NA_integer_
                } else if (!is.na(set_label_layer) &&
                           "color" %in% names(plot$layers[[set_label_layer]]$data)) {
                    # ggVennDiagram::plot_venn passes set_color to BOTH
                    # get_shape_setedge() and get_shape_setlabel(), so without this the
                    # set NAMES inherit the Edge color. Skipping the write when
                    # setLabelColor == "black" treated the default as "unset" and left
                    # the names red whenever Edge color was red; "black" is a choice the
                    # user can see in the box, so it is always honoured.
                    plot$layers[[set_label_layer]]$data$color <- setLabelColor
                }

                # A set name is centred on an anchor near the outline of its set, so a
                # long name beside the left or right edge ran out of the panel and was
                # cut ("PreinvasiveCom"). Widen the x axis with the longest name.
                # ponytail: name length is a heuristic; measure the label extents if a
                # name is still cut at a large set-name size.
                if (!is.na(set_label_layer)) {
                    plot <- plot + ggplot2::scale_x_continuous(
                        expand = ggplot2::expansion(
                            mult = min(0.3, 0.012 * max(nchar(display_names)))))
                }

                if (!is.null(edgeAlpha) && !is.na(edgeAlpha) && edgeAlpha < 1) {
                    edge_layer <- which(vapply(plot$layers,
                        function(ly) inherits(ly$geom, "GeomPath"), logical(1)))
                    if (length(edge_layer) > 0)
                        plot$layers[[edge_layer[1]]]$aes_params$alpha <- edgeAlpha
                }

                # Add title, denominator/outside-count disclosure caption (MC2), and remove axes
                none_pct <- if (total_n > 0L) round(100 * none_n / total_n, digits = labelPrecisionDigits) else 0
                plot <- plot +
                    ggplot2::labs(
                        title = .("Advanced Venn Diagram of Selected Variables"),
                        caption = sprintf(.("Denominator: N = %d complete cases (%d, %s%% negative for all selected sets)"),
                                          total_n, none_n, none_pct)
                    ) +
                    ggplot2::theme(
                        plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
                        plot.caption = ggplot2::element_text(hjust = 0.5, size = 9),
                        axis.line.x = ggplot2::element_blank(),
                        axis.text.x = ggplot2::element_blank(),
                        axis.ticks.x = ggplot2::element_blank(),
                        axis.title.x = ggplot2::element_blank(),
                        axis.line.y = ggplot2::element_blank(),
                        axis.text.y = ggplot2::element_blank(),
                        axis.ticks.y = ggplot2::element_blank(),
                        axis.title.y = ggplot2::element_blank()
                    )

                return(plot)
            },

            # Generate set calculations.
            # These are computed straight from the logical membership matrix rather
            # than through ggVennDiagram's set algebra. The previous version called
            # ggVennDiagram::overlap(venn, slice = "all") and
            # ggVennDiagram::discern(venn, slice = "all"): `slice` is a prefix of BOTH
            # of discern's formals (slice1, slice2), so every discern call died with
            # "argument 2 matches multiple formal arguments" inside a silent tryCatch,
            # and overlap returned an UNNAMED vector of row indices that neither
            # rendering branch below could display. Doing the counting here is a few
            # lines, is exact, and cannot break on an upstream signature change.
            .generateSetCalculations = function(mydata2, namescolumn2, summaryData) {
                tryCatch({
                    calculations <- list()
                    # Which toggles the user asked for, so the panel can tell
                    # "nothing requested" apart from "requested but empty".
                    requested <- c(
                        overlap = isTRUE(self$options$calculateOverlap),
                        discern = isTRUE(self$options$calculateDiscern),
                        unite   = isTRUE(self$options$calculateUnite))

                    present <- namescolumn2[namescolumn2 %in% names(mydata2)]
                    member_mat <- as.matrix(mydata2[, present, drop = FALSE]) == 1
                    # Show the user's own variable names, not the sanitised ones
                    display_names <- vapply(present, function(nm) {
                        if (!is.null(private$.name_mapping) && nm %in% names(private$.name_mapping))
                            as.character(private$.name_mapping[[nm]])
                        else nm
                    }, character(1), USE.NAMES = FALSE)
                    degree <- rowSums(member_mat, na.rm = TRUE)

                    # Overlaps: every pairwise intersection, plus the all-way
                    # intersection once three or more sets are selected.
                    # EVERY intersection order from 2 up to k, listed lowest order
                    # first. The previous version reported the C(k,2) pairwise
                    # intersections plus the single k-way one and said nothing about
                    # the gap: with 4 sets the four 3-way intersections were silently
                    # absent (measured on n = 200: A&B&C 21, A&B&E 24, A&C&E 27,
                    # B&C&E 21), and with 7 sets 105 of the 120 intersections were.
                    # The row count is bounded by 2^7 - 7 - 1 = 120 because the
                    # analysis accepts at most seven variables, so no cap is needed.
                    if (requested[["overlap"]] && ncol(member_mat) >= 2) {
                        k <- ncol(member_mat)
                        combos <- unlist(
                            lapply(2:k, function(m) utils::combn(k, m, simplify = FALSE)),
                            recursive = FALSE)
                        overlap_counts <- vapply(combos, function(idx)
                            sum(rowSums(member_mat[, idx, drop = FALSE], na.rm = TRUE) ==
                                    length(idx)),
                            numeric(1))
                        # Bracket-quote variable names containing " & " to match
                        # .generateMembershipTable() and prevent delimiter ambiguity.
                        overlap_tokens <- if (any(grepl(" & ", display_names, fixed = TRUE))) {
                            ifelse(grepl(" & ", display_names, fixed = TRUE),
                                   paste0("[", display_names, "]"),
                                   display_names)
                        } else {
                            display_names
                        }
                        names(overlap_counts) <- vapply(combos, function(idx)
                            paste(overlap_tokens[idx], collapse = " & "), character(1))
                        calculations$overlaps <- overlap_counts
                    }

                    # Unique members: cases positive for exactly one of the selected sets.
                    if (requested[["discern"]] && ncol(member_mat) >= 1) {
                        unique_counts <- vapply(seq_len(ncol(member_mat)), function(j)
                            sum(degree == 1 & member_mat[, j], na.rm = TRUE), numeric(1))
                        names(unique_counts) <- display_names
                        calculations$unique_members <- unique_counts
                    }

                    # Union: cases positive for at least one of the selected sets.
                    # Stored as row indices so the existing length() rendering still works.
                    if (requested[["unite"]]) {
                        calculations$union <- which(degree > 0)
                    }

                    # Format results for HTML output
                    html_content <- paste0(
                        "<div class='set-calculations'>",
                        "<h3>", .("Set Calculations"), "</h3>",
                        "<h4>", .("Set Information:"), "</h4>")
                    total_observations <- nrow(mydata2)
                    html_content <- paste0(html_content,
                        "<p><strong>", .("Total observations:"), "</strong> ", total_observations, "</p>",
                        "<p><strong>", .("Number of sets:"), "</strong> ", length(namescolumn2), "</p>")

                    if (length(calculations) > 0) {
                        # Both vectors are built above as NAMED numeric vectors keyed by
                        # the user's own variable names, so one rendering path covers them.
                        # round() drops a trailing zero, so a whole number printed as
                        # "26%" in a list whose other entries read "23.5%".
                        pct <- function(x) formatC(100 * x / total_observations,
                                                   format = "f", digits = 1)

                        renderCounts <- function(html, heading, counts, empty_msg) {
                            html <- paste0(html, "<h4>", heading, "</h4>")
                            if (is.null(counts) || length(counts) == 0)
                                return(paste0(html, "<p>", empty_msg, "</p>"))
                            labels <- names(counts)
                            for (i in seq_along(counts)) {
                                val <- counts[[i]]
                                count_text <- if (identical(as.integer(val), 1L)) {
                                    sprintf(.("1 case (%s%%)"), pct(val))
                                } else {
                                    sprintf(.("%s cases (%s%%)"), val, pct(val))
                                }
                                html <- paste0(html,
                                    "<p><strong>", htmltools::htmlEscape(labels[i]), ":</strong> ",
                                    count_text, "</p>")
                            }
                            html
                        }

                        if (!is.null(calculations$overlaps)) {
                            overlap_heading <- if (ncol(member_mat) > 2L)
                                .("Inclusive Intersection Sizes (cases positive for every set listed; may also be positive for other selected sets):")
                            else
                                .("Intersection Sizes (cases positive for every set listed):")
                            html_content <- renderCounts(
                                html_content,
                                overlap_heading,
                                calculations$overlaps,
                                .("No intersections could be formed from the selected sets."))
                        }

                        if (!is.null(calculations$unique_members)) {
                            html_content <- renderCounts(
                                html_content,
                                .("Unique Members per Set (cases positive for that set only):"),
                                calculations$unique_members,
                                .("No case is positive for exactly one of the selected sets."))
                        }

                        if (!is.null(calculations$union)) {
                            html_content <- paste0(html_content, "<h4>", .("Union of All Sets:"), "</h4>")
                            union_size <- length(calculations$union)
                            union_text <- if (identical(as.integer(union_size), 1L)) {
                                sprintf(.("1 case (%s%%)"), pct(union_size))
                            } else {
                                sprintf(.("%s cases (%s%%)"), union_size, pct(union_size))
                            }
                            html_content <- paste0(html_content,
                                "<p><strong>", .("Cases positive for at least one selected set:"), "</strong> ",
                                union_text, "</p>")
                        }
                    } else if (!any(requested)) {
                        html_content <- paste0(html_content,
                            "<div style='background-color: rgba(255, 202, 33, 0.23); padding: 10px; border: 1px solid #ffeaa7; border-radius: 4px; margin: 10px 0; color: inherit;'>",
                            "<p><strong>", .("Enable calculations:"), "</strong></p>",
                            "<p>", .("No set calculation is currently switched on. Tick one or more of:"), "</p>",
                            "<ul>",
                            "<li>", .("<strong>Overlap calculations:</strong> how many cases fall in every intersection of two or more sets"), "</li>",
                            "<li>", .("<strong>Unique member calculations:</strong> how many cases are positive for exactly one set"), "</li>",
                            "<li>", .("<strong>Union calculations:</strong> how many cases are positive for at least one set"), "</li>",
                            "</ul>",
                            "</div>")
                    } else {
                        # Something WAS requested but produced nothing. Say which, instead
                        # of telling the user to switch on the option they already used.
                        reasons <- character(0)
                        if (requested[["overlap"]] && length(namescolumn2) < 2)
                            reasons <- c(reasons, .("Overlap calculations need at least two sets."))
                        if (requested[["overlap"]] && length(namescolumn2) >= 2)
                            reasons <- c(reasons, .("Overlap calculations produced no result for these sets."))
                        if (requested[["discern"]])
                            reasons <- c(reasons, .("Unique-member calculations produced no result for these sets."))
                        if (requested[["unite"]])
                            reasons <- c(reasons, .("Union calculations produced no result for these sets."))
                        html_content <- paste0(html_content,
                            "<div style='background-color: rgba(255, 202, 33, 0.23); padding: 10px; border: 1px solid #ffeaa7; border-radius: 4px; margin: 10px 0; color: inherit;'>",
                            "<p><strong>", .("Requested calculations returned nothing:"), "</strong></p><ul>",
                            paste0("<li>", htmltools::htmlEscape(reasons), "</li>", collapse = ""),
                            "</ul></div>")
                    }

                    html_content <- paste0(html_content, "</div>")

                    # Set the content
                    self$results$setCalculations$setContent(html_content)

                }, error = function(e) {
                    # If calculations fail, show error message
                    safe_error <- htmltools::htmlEscape(conditionMessage(e))
                    error_html <- paste0(
                        "<div style='background-color: rgba(216, 33, 50, 0.18); border-left: 4px solid #dc3545; padding: 12px; border-radius: 4px; color: inherit;'>",
                        "<p><strong>", .("Set calculations could not be completed."), "</strong> ",
                        .("The Venn and UpSet diagrams and the Summary of True Counts table are computed separately and are unaffected. Switch off 'Set calculations' to hide this panel, or select fewer variables and run again."), "</p>",
                        "<p>", sprintf(.("Technical detail: %s"), safe_error), "</p>",
                        "</div>")
                    self$results$setCalculations$setContent(error_html)
                })
            },

            # Write the per-case group back into the dataset as a new column.
            # `type: Output` options are client-driven: jmvtools emits
            # OptionOutput$new("membershipGroups") with no value argument and leaves
            # the name out of the generated wrapper's formals, so this runs from
            # jamovi ONLY - no example or asSource() call can enter it. It was
            # wrapped in try(silent = TRUE), which left the single
            # unreachable-by-example path in the analysis with no safety net at all:
            # the write failed, no column appeared, and nothing said why.
            .writeMembershipGroups = function(group_labels, row_numbers) {
                if (is.null(group_labels) || !self$options$membershipGroups ||
                    !self$results$membershipGroups$isNotFilled())
                    return(invisible(NULL))

                tryCatch({
                    output_rows <- row_numbers
                    if (length(output_rows) != length(group_labels))
                        output_rows <- seq_along(group_labels)
                    self$results$membershipGroups$setRowNums(output_rows)
                    self$results$membershipGroups$setValues(group_labels)
                }, error = function(e) {
                    private$.addNotice(
                        "WARNING",
                        .("Membership Groups Column Was Not Added"),
                        sprintf(.("The membership group for each case could not be written back into the dataset, so no new column has appeared. Everything else in this analysis is computed separately and is unaffected, and the same assignment is shown in the Membership Table if you switch it on. Technical detail: %s"),
                                conditionMessage(e)))
                })
                invisible(NULL)
            },

            # Generate membership table showing which items belong to which sets
            .generateMembershipTable = function(mydata, safe_names, name_mapping, row_numbers) {
                tryCatch({
                    if (length(safe_names) < 2) {
                        return()
                    }

                    table <- self$results$membershipTable
                    if (is.null(table)) {
                        return()
                    }

                    set_columns <- safe_names[safe_names %in% names(mydata)]
                    display_names <- vapply(set_columns, function(safe_name) {
                        if (!is.null(name_mapping) && safe_name %in% names(name_mapping))
                            as.character(name_mapping[[safe_name]]) else safe_name
                    }, character(1))
                    member_mat <- as.matrix(mydata[, set_columns, drop = FALSE])
                    # Guard against silent group-label collisions when a variable is
                    # literally named "None" or contains the join delimiter " & "
                    # (IND-venn-04). Keep standard "None" / "A & B" unchanged otherwise.
                    empty_label <- if ("None" %in% display_names) {
                        utils::tail(make.unique(c(display_names, "(None of selected sets)")), 1L)
                    } else {
                        "None"
                    }
                    label_tokens <- if (any(grepl(" & ", display_names, fixed = TRUE))) {
                        ifelse(grepl(" & ", display_names, fixed = TRUE),
                               paste0("[", display_names, "]"),
                               display_names)
                    } else {
                        display_names
                    }
                    # Compute group labels once per distinct membership pattern (<= 2^7 = 128)
                    # instead of row-by-row apply() over all N rows.
                    group_labels <- if (nrow(mydata) == 0L) {
                        character()
                    } else {
                        cols <- unname(lapply(mydata[, set_columns, drop = FALSE], as.integer))
                        pat_key <- do.call(paste, c(cols, sep = "\r"))
                        uniq_key <- sort(unique(pat_key), method = "radix")
                        uniq_mat <- member_mat[match(uniq_key, pat_key), , drop = FALSE]
                        uniq_labels <- apply(uniq_mat, 1L, function(z) {
                            if (!any(z)) empty_label else paste(label_tokens[z], collapse = " & ")
                        })
                        # Brackets in names can make a single set and an
                        # intersection look identical. Give each ambiguous
                        # group its membership vector in selected-set order.
                        if (anyDuplicated(uniq_labels)) {
                            clash <- duplicated(uniq_labels) | duplicated(uniq_labels, fromLast = TRUE)
                            bits <- gsub("\r", ",", uniq_key[clash], fixed = TRUE)
                            uniq_labels[clash] <- paste0(uniq_labels[clash], " (", bits, ")")
                            # A literal column name could already contain this suffix.
                            uniq_labels <- make.unique(uniq_labels, sep = " #")
                        }
                        uniq_labels[match(pat_key, uniq_key)]
                    }
                    if (length(row_numbers) != nrow(mydata) || anyNA(row_numbers))
                        stop(.("Membership row identifiers do not match the analyzed rows."))
                    original_names <- c("Row", "Group", display_names)
                    safe_col_names <- make.names(original_names, unique = TRUE)
                    # Titles and cells are display text: translated, and "<" broken in user
                    # names. The data column (.writeMembershipGroups) keeps the "None" value.
                    col_titles <- c(.("Row"), .("Group"), .descriptivesCellText(display_names))
                    table_groups <- .descriptivesCellText(group_labels)
                    if (identical(empty_label, "None"))
                        table_groups[group_labels == "None"] <- .("None")
                    yes_no <- c(.("No"), .("Yes"))
                    columns <- c(list(row_numbers, table_groups),
                                 lapply(set_columns, function(v) yes_no[as.integer(mydata[[v]]) + 1L]))
                    names(columns) <- safe_col_names
                    membership_data <- as.data.frame(columns, check.names = FALSE,
                                                     stringsAsFactors = FALSE)

                    if (nrow(membership_data) == 0L) {
                        .deleteTableRows(table)
                        return()
                    }

                    # group_labels is all the "Membership groups" output
                    # needs. Everything below renders the TABLE, which is gated by
                    # `visible: (showMembershipTable)` - so with only the data output
                    # switched on this was up to 500 addRow() calls written into an
                    # element the user cannot see.
                    if (!self$options$showMembershipTable) {
                        private$.writeMembershipGroups(group_labels, row_numbers)
                        return()
                    }

                    # Map display names to safe column identifiers used internally by jamovi

                    # Ensure required columns exist (add only when missing to avoid duplication)
                    existing_cols <- character(0)
                    try({ existing_cols <- names(table$columns) }, silent = TRUE)

                    for (i in seq_along(original_names)) {
                        if (is.na(match(safe_col_names[i], existing_cols))) {
                            table$addColumn(
                                name = safe_col_names[i],
                                title = col_titles[i],
                                type = if (i == 1L) "integer" else "text"
                            )
                            existing_cols <- c(existing_cols, safe_col_names[i])
                        } else {
                            column <- NULL
                            try({ column <- table$getColumn(safe_col_names[i]) }, silent = TRUE)
                            if (!is.null(column)) {
                                try({ column$title <- col_titles[i] }, silent = TRUE)
                            }
                        }
                    }

                    # Align data frame column names with the safe identifiers
                    names(membership_data) <- safe_col_names

                    .deleteTableRows(table)

                    # Cap the rendered rows. jmvcore's addRow is called once per
                    # patient and the cost grows quadratically: measured 3.2s at
                    # n = 200, 8.3s at n = 400, 34.0s at n = 800, and a 20000-row
                    # dataset did not finish in ten minutes. A per-patient listing
                    # is also not what this table is for - the group counts are -
                    # and the full per-row assignment is available by enabling
                    # "Membership groups", which writes it back as a
                    # dataset column rather than rendering it.
                    # 100 rows: about 0.3 s per run against 7 s at 500 (measured 2026-12-21),
                    # paid on every option change, a glossary toggle included.
                    max_rows <- 100L
                    n_all <- nrow(membership_data)
                    if (n_all > max_rows) {
                        membership_data <- membership_data[seq_len(max_rows), , drop = FALSE]
                    }

                    column_mapping <- stats::setNames(safe_col_names, safe_col_names)
                    private$.populateTableSafely(table, membership_data, column_mapping)

                    if (n_all > max_rows) {
                        try({ table$setNote("truncated", .fmt(
                            .("Showing the first {shown} of {total} cases. Tick <b>Membership groups</b> under Set Calculations to get the group for every case as a dataset column; rendering one table row per case is slow and is capped here."),
                            shown = max_rows, total = n_all), init = FALSE) }, silent = TRUE)
                    } else {
                        try({ table$setNote("truncated", NULL) }, silent = TRUE)
                    }

                    # `type: Output` options are client-driven: jmvtools emits
                    # OptionOutput$new("membershipGroups") with no value argument and
                    # leaves the name out of the generated wrapper's formals, so this
                    # branch is reachable from jamovi ONLY - no test, example or
                    # asSource() call can enter it. try(silent = TRUE) therefore left
                    # the single unreachable-by-test path in the analysis with no
                    # safety net at all: the user ticks "Add membership groups to
                    # data", the write fails, no column appears, and nothing anywhere
                    # says why. Report the failure instead of swallowing it.
                    private$.writeMembershipGroups(group_labels, row_numbers)

                }, error = function(e) {
                    private$.addNotice(
                        "WARNING",
                        .("Membership Table Could Not Be Generated"),
                        sprintf(.("The membership table or membership groups column could not be generated. The Venn and UpSet diagrams and summary counts are computed separately and are unaffected. Technical detail: %s"),
                                conditionMessage(e))
                    )
                })
            },

            # Populate jamovi tables safely using a data frame and column mapping
            .populateTableSafely = function(table_result, data_frame, column_mapping) {
                # Declared outside tryCatch so the error handler can always report progress
                rows_added <- 0

                tryCatch({
                    if (is.null(data_frame) || nrow(data_frame) == 0) {
                        return(invisible(NULL))
                    }

                    for (i in seq_len(nrow(data_frame))) {
                        row_values <- list()

                        for (col_name in names(column_mapping)) {
                            source_col <- column_mapping[[col_name]]
                            if (source_col %in% names(data_frame)) {
                                row_values[[col_name]] <- data_frame[[source_col]][i]
                            } else {
                                row_values[[col_name]] <- NA
                            }
                        }

                        table_result$addRow(rowKey = i, values = row_values)
                        rows_added <- rows_added + 1

                        if (i %% 100 == 0) {
                            private$.checkpoint(flush = FALSE)
                        }
                    }
                }, error = function(e) {
                    # a jamovi restart is a simpleError with code "restart"; let it through
                    if (identical(e$code, "restart")) stop(e)
                    private$.addNotice(
                        "WARNING",
                        .("Membership Table Is Incomplete"),
                        sprintf(.("Only %d of %d case rows could be written into the membership table before an internal error stopped it, so the remaining cases are missing from that table. The Venn and UpSet diagrams and the summary counts are computed separately and are unaffected. You can switch off 'Membership table' to hide it, or select fewer variables and run again. Technical detail: %s"),
                                as.integer(rows_added), nrow(data_frame), conditionMessage(e))
                    )
                })
            },

            # Generate clinical interpretation of overlap patterns
            .generateClinicalInterpretation = function(intersection_data, var_names, total_n) {
                if (is.null(intersection_data) || nrow(intersection_data) < 2) return("")

                # Find largest and most meaningful overlaps
                largest_count <- max(intersection_data$TrueCount, na.rm = TRUE)
                # every variable at the maximum, not just which.max()'s first one
                largest_vars <- intersection_data$Variable[!is.na(intersection_data$TrueCount) &
                                                           intersection_data$TrueCount == largest_count]
                largest_var <- htmltools::htmlEscape(paste(largest_vars, collapse = "', '"))
                largest_pct <- round((largest_count / total_n) * 100, 1)

                # Calculate average marginal positivity and range across selected
                # variables without unsourced qualitative band labels (IND-venn-06).
                per_var_pct <- (intersection_data$TrueCount / total_n) * 100
                mean_positivity_pct <- round(mean(per_var_pct, na.rm = TRUE), 1)
                min_positivity_pct <- round(min(per_var_pct, na.rm = TRUE), 1)
                max_positivity_pct <- round(max(per_var_pct, na.rm = TRUE), 1)

                is_single_total <- identical(as.integer(total_n), 1L)
                key_finding_sentence <- if (largest_count == 0L) {
                    if (is_single_total) {
                        .("In this dataset of 1 case, none of the selected variables had any positive cases (0%).")
                    } else {
                        sprintf(.("In this dataset of %s cases, none of the selected variables had any positive cases (0%%)."),
                                total_n)
                    }
                } else if (length(largest_vars) > 1) {
                    if (is_single_total) {
                        sprintf(.("In this dataset of 1 case, '%s' are equally the most prevalent, each with %s positive case (%s%%)."),
                                largest_var, largest_count, largest_pct)
                    } else if (identical(as.integer(largest_count), 1L)) {
                        sprintf(.("In this dataset of %s cases, '%s' are equally the most prevalent, each with 1 positive case (%s%%)."),
                                total_n, largest_var, largest_pct)
                    } else {
                        sprintf(.("In this dataset of %s cases, '%s' are equally the most prevalent, each with %s positive cases (%s%%)."),
                                total_n, largest_var, largest_count, largest_pct)
                    }
                } else if (is_single_total) {
                    sprintf(.("In this dataset of 1 case, '%s' shows the highest prevalence with 1 positive case (%s%%)."),
                            largest_var, largest_pct)
                } else if (identical(as.integer(largest_count), 1L)) {
                    sprintf(.("In this dataset of %s cases, '%s' shows the highest prevalence with 1 positive case (%s%%)."),
                            total_n, largest_var, largest_pct)
                } else {
                    sprintf(.("In this dataset of %s cases, '%s' shows the highest prevalence with %s positive cases (%s%%)."),
                            total_n, largest_var, largest_count, largest_pct)
                }

                avg_pos_sentence <- sprintf(
                    .("Across the selected variables, the average share of positive cases is %s%% (range across variables: %s%% to %s%%). Single variables can differ substantially from that average, so read the True %% column of the Summary of True Counts table. Overlap size depends on how common each variable is and does not by itself measure association."),
                    mean_positivity_pct, min_positivity_pct, max_positivity_pct)

                interpretation <- paste0(
                    "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border-left: 4px solid #28a745; margin: 10px 0; border-radius: 4px; color: inherit;'>",
                    "<h5 style='margin: 0 0 10px 0; color: inherit;'>", .("Clinical Interpretation"), "</h5>",
                    "<p style='margin: 0 0 8px 0;'><strong>", .("Key Finding:"), "</strong> ", key_finding_sentence, "</p>",
                    "<p style='margin: 0 0 8px 0;'><strong>", .("Average Positivity:"), "</strong> ", avg_pos_sentence, "</p>",
                    "<p style='margin: 0; font-size: 0.9em; color: inherit;'>",
                    "<em>", .("Clinical Relevance:"), "</em> ",
                    .("Use Venn diagrams to identify patient subgroups, assess diagnostic overlap, or evaluate multi-marker patterns in pathology and oncology research."),
                    "</p>",
                    "</div>"
                )

                return(interpretation)
            },

            # Small-sample and low-prevalence advisories.
            # Returned as structured entries so the SAME wording can be pushed to the
            # always-visible notices panel from .run() AND rendered into the optional
            # Clinical Summary HTML. Previously these three checks existed only inside
            # the Clinical Summary, which is off by default - so a two-marker analysis
            # on a 15-case series showed no caution at all.
            .powerAdvisories = function(intersection_data, total_n) {
                advisories <- list()
                if (is.null(intersection_data) || nrow(intersection_data) == 0 ||
                    is.null(total_n) || is.na(total_n) || total_n == 0)
                    return(advisories)

                sparse <- !is.na(intersection_data$TrueCount) & intersection_data$TrueCount < 5
                if (any(sparse)) {
                    advisories[[length(advisories) + 1L]] <- list(
                        title = .("Very Few Positive Cases"),
                        content = if (sum(sparse) == 1L) {
                            sprintf(.("1 of %d selected variables has fewer than 5 positive cases (%s). The counts and percentages printed in the regions built from that variable rest on a handful of cases and move substantially when a single case changes. Report the raw counts next to the percentages, and consider collapsing categories or adding cases before reading anything into those regions."),
                                    nrow(intersection_data), paste(intersection_data$Variable[sparse], collapse = ", "))
                        } else {
                            sprintf(.("%d of %d selected variables have fewer than 5 positive cases (%s). The counts and percentages printed in the regions built from those variables rest on a handful of cases and move substantially when a single case changes. Report the raw counts next to the percentages, and consider collapsing categories or adding cases before reading anything into those regions."),
                                    sum(sparse), nrow(intersection_data),
                                    paste(intersection_data$Variable[sparse], collapse = ", "))
                        }
                    )
                }

                rare <- !is.na(intersection_data$TrueCount) & (intersection_data$TrueCount / total_n) < 0.05
                if (any(rare)) {
                    advisories[[length(advisories) + 1L]] <- list(
                        title = .("Low Prevalence"),
                        content = if (sum(rare) == 1L) {
                            sprintf(.("1 of %d selected variables is positive in fewer than 5%% of the %d analyzed cases (%s). The Venn shapes this analysis draws are fixed geometry: a region holding one case is drawn the same size as a region holding a hundred, so a rare set is easy to over-read. Go by the counts and percentages printed inside the regions, by the Summary of True Counts table, and by the UpSet plots if you switch them on."),
                                    nrow(intersection_data), total_n, paste(intersection_data$Variable[rare], collapse = ", "))
                        } else {
                            sprintf(.("%d of %d selected variables are positive in fewer than 5%% of the %d analyzed cases (%s). The Venn shapes this analysis draws are fixed geometry: a region holding one case is drawn the same size as a region holding a hundred, so a rare set is easy to over-read. Go by the counts and percentages printed inside the regions, by the Summary of True Counts table, and by the UpSet plots if you switch them on."),
                                    sum(rare), nrow(intersection_data), total_n,
                                    paste(intersection_data$Variable[rare], collapse = ", "))
                        }
                    )
                }

                # Mirror image of `rare`, and the playbook's <5% OR >95% rule. A set
                # holding (nearly) every case is as uninformative as one holding
                # almost none: its circle swallows the figure, the unique and
                # "outside" regions collapse to nothing, and the diagram carries
                # almost no information. Without this a variable positive in 98% -
                # or two variables positive in 100% - drew no caution at all, while
                # the 2% mirror image drew two.
                saturated <- !is.na(intersection_data$TrueCount) &
                    (intersection_data$TrueCount / total_n) > 0.95
                if (any(saturated)) {
                    advisories[[length(advisories) + 1L]] <- list(
                        title = .("Very High Prevalence"),
                        content = if (sum(saturated) == 1L) {
                            sprintf(.("1 of %d selected variables is positive in more than 95%% of the %d analyzed cases (%s). A set that contains almost every case fills the diagram, leaving the regions outside it nearly empty, so the picture separates almost nothing. Check that the level nominated as positive is the one you meant, and read the Summary of True Counts table rather than the shapes."),
                                    nrow(intersection_data), total_n, paste(intersection_data$Variable[saturated], collapse = ", "))
                        } else {
                            sprintf(.("%d of %d selected variables are positive in more than 95%% of the %d analyzed cases (%s). A set that contains almost every case fills the diagram, leaving the regions outside it nearly empty, so the picture separates almost nothing. Check that the level nominated as positive is the one you meant, and read the Summary of True Counts table rather than the shapes."),
                                    sum(saturated), nrow(intersection_data), total_n,
                                    paste(intersection_data$Variable[saturated], collapse = ", "))
                        }
                    )
                }

                if (total_n < 30) {
                    advisories[[length(advisories) + 1L]] <- list(
                        title = .("Small Sample"),
                        content = sprintf(.("Only %d complete cases are being displayed. Every intersection count and percentage below is based on that total, so single-case changes move the percentages by more than three points. Treat the pattern as exploratory and describe it with counts rather than percentages."),
                                          total_n)
                    )
                }

                advisories
            },

            # HTML rendering of the same advisories for the Clinical Summary panel
            .validateStatisticalPower = function(intersection_data, total_n) {
                advisories <- private$.powerAdvisories(intersection_data, total_n)
                if (length(advisories) == 0)
                    return("")

                items <- vapply(advisories, function(adv) paste0(
                    "<strong>", htmltools::htmlEscape(adv$title), ":</strong> ",
                    htmltools::htmlEscape(adv$content)), character(1))

                paste0(
                    "<div style='background-color: rgba(255, 202, 33, 0.23); padding: 12px; border-left: 4px solid #ffc107; margin: 10px 0; border-radius: 4px; color: inherit;'>",
                    "<h6 style='margin: 0 0 8px 0; color: inherit;'>", .("Statistical Considerations"), "</h6>",
                    paste(items, collapse = "<br><br>"),
                    "</div>")
            },

            # Generate statistical glossary
            .generateGlossary = function() {
                glossary_content <- paste0(
                    "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 20px; border-radius: 8px; border-left: 4px solid #6f42c1; color: inherit;'>",
                    "<h4 style='color: inherit; margin-top: 0;'>", .("Statistical Glossary & Clinical Guide"), "</h4>",

                    "<div style='display: grid; grid-template-columns: 1fr 1fr; gap: 15px; margin-bottom: 15px;'>",

                    # Venn Diagram Terms
                    "<div style='background: rgba(255, 255, 255, 0.06); padding: 12px; border-radius: 6px; border: 1px solid #e9ecef; color: inherit;'>",
                    "<h6 style='margin: 0 0 8px 0; color: inherit; border-bottom: 1px solid #dee2e6; padding-bottom: 4px;'>", .("Venn Diagram Terms"), "</h6>",
                    "<p style='margin: 0 0 6px 0; font-size: 0.9em;'>", .("<strong>Intersection:</strong> Cases positive for multiple variables simultaneously (overlap regions)"), "</p>",
                    "<p style='margin: 0 0 6px 0; font-size: 0.9em;'>", .("<strong>Union:</strong> Cases positive for any of the variables (total covered area)"), "</p>",
                    "<p style='margin: 0 0 6px 0; font-size: 0.9em;'>", .("<strong>Exclusive:</strong> Cases positive for only one specific variable"), "</p>",
                    "<p style='margin: 0; font-size: 0.9em;'>", .("<strong>Complement:</strong> Cases negative for all variables"), "</p>",
                    "</div>",

                    # Clinical Applications
                    "<div style='background: rgba(255, 255, 255, 0.06); padding: 12px; border-radius: 6px; border: 1px solid #e9ecef; color: inherit;'>",
                    "<h6 style='margin: 0 0 8px 0; color: inherit; border-bottom: 1px solid #dee2e6; padding-bottom: 4px;'>", .("Clinical Applications"), "</h6>",
                    "<p style='margin: 0 0 6px 0; font-size: 0.9em;'>", .("<strong>Biomarker Analysis:</strong> Assess multi-marker expression patterns in tumors"), "</p>",
                    "<p style='margin: 0 0 6px 0; font-size: 0.9em;'>", .("<strong>Diagnostic Overlap:</strong> See which cases different diagnostic methods call positive together; agreement needs a kappa or concordance analysis"), "</p>",
                    "<p style='margin: 0 0 6px 0; font-size: 0.9em;'>", .("<strong>Risk Stratification:</strong> Identify patient subgroups with multiple risk factors"), "</p>",
                    "<p style='margin: 0; font-size: 0.9em;'>", .("<strong>Treatment Response:</strong> Compare response across different outcome measures"), "</p>",
                    "</div>",

                    "</div>",

                    # Plot Types Explanation
                    "<div style='background: rgba(255, 255, 255, 0.06); padding: 12px; border-radius: 6px; border: 1px solid #e9ecef; margin-bottom: 15px; color: inherit;'>",
                    "<h6 style='margin: 0 0 8px 0; color: inherit; border-bottom: 1px solid #dee2e6; padding-bottom: 4px;'>", .("Plot Type Selection Guide"), "</h6>",
                    "<div style='display: grid; grid-template-columns: 1fr 1fr; gap: 10px;'>",
                    "<div>",
                    "<p style='margin: 0 0 4px 0; font-size: 0.9em;'>", .("<strong>Classic Venn diagram (ggvenn):</strong> Simple, classic Venn diagrams for up to 4 variables"), "</p>",
                    "<p style='margin: 0 0 4px 0; font-size: 0.9em;'>", .("<strong>Advanced Venn diagram (ggVennDiagram):</strong> Advanced Venn with customization options for 2-7 variables"), "</p>",
                    "</div>",
                    "<div>",
                    "<p style='margin: 0 0 4px 0; font-size: 0.9em;'>", .("<strong>Classic UpSet plot (UpSetR):</strong> Matrix-style plots for 4+ variables"), "</p>",
                    "<p style='margin: 0; font-size: 0.9em;'>", .("<strong>Annotated UpSet plot (ComplexUpset):</strong> Enhanced UpSet with percentage labels and minimum-size filtering"), "</p>",
                    "</div>",
                    "</div>",
                    "</div>",

                    # Statistical Considerations
                    "<div style='background-color: rgba(255, 202, 33, 0.23); padding: 12px; border-radius: 6px; border: 1px solid #ffeaa7; color: inherit;'>",
                    "<h6 style='margin: 0 0 8px 0; color: inherit;'>", .("Statistical Considerations"), "</h6>",
                    "<p style='margin: 0 0 6px 0; font-size: 0.9em;'>", .("<strong>Sample Size:</strong> Ensure adequate cases in each intersection for reliable interpretation"), "</p>",
                    "<p style='margin: 0 0 6px 0; font-size: 0.9em;'>", .("<strong>Causation:</strong> Venn diagrams show overlap but do not imply causal relationships"), "</p>",
                    "<p style='margin: 0; font-size: 0.9em;'>", .("<strong>Clinical Context:</strong> Always interpret results within appropriate clinical and biological context"), "</p>",
                    "</div>",

                    "</div>"
                )

                self$results$glossary$setContent(glossary_content)
            }
        ), # End of private list
        public = list(
            #' @description Validate the R selection before loading columns.
            #' @param noThrow Whether initialization errors are stored in the results.
            init = function(noThrow = FALSE) {
                private$.data <- .descriptivesInput(private$.data, self$options)
                super$init(noThrow = noThrow)
            },
            #' @description
            #' Generate R source code for venn diagram analysis
            #' @return Character string with R syntax for reproducible analysis
            asSource = function() {
                # Get arguments
                args <- private$.asArgs(incData = FALSE)
                # jmvcore's .asArgs() ALREADY returns a leading "\n    ", so the
                # copy-pasted ',\n    ' prefix produced a stray blank argument line
                # in the syntax pane ("data = data,", blank, "var1 = A,"). Harmless -
                # it still parses and round-trips - but it is what the user copies.
                if (args != '')
                    args <- paste0(',', if (startsWith(args, '\n')) '' else '\n    ', args)

                # Get package name dynamically
                pkg_name <- utils::packageName()
                if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

                # Build complete function call
                paste0(pkg_name, '::venn(\n    data = data', args, ')')
            }
        ) # End of public list
    )
