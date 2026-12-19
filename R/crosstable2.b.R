#' @title Cross Table for Clinicopathological Comparisons
#'
#' @description
#' This function generates cross tables comparing a dependent variable (rows)
#' with a grouping variable (columns) and automatically selects hypothesis tests
#' appropriate for clinical research. The output tables are rendered in various
#' styles (e.g., arsenal, finalfit, gtsummary, NEJM, Lancet, hmisc) and are intended
#' for pathologists and oncologists. In addition to visualizing associations,
#' this function now optionally provides an exportable CSV version of the cross table.
#'
#' @details
#' The function cleans variable names and applies original labels. It then builds
#' a formula based on the cleaned data and performs the appropriate statistical
#' test (e.g. chi-square or Fisher's exact test). Detailed user guidance is provided
#' via HTML to-do messages.
#'
#' @param data A data frame containing the study data.
#' @param vars A set of variables used as the dependent variables (rows).
#' @param group A variable (factor) used as the grouping variable (columns).
#' @param sty A string indicating the desired table style.
#'            Options include: "arsenal", "finalfit", "gtsummary", "nejm", "lancet", "hmisc".
#' @param excl Logical. If TRUE, rows with missing values will be excluded.
#' @param cont A string ("mean" or "median") to specify the central tendency metric.
#' @param pcat A string ("chisq" or "fisher") to specify the primary test.
#'
#' @return The function produces an HTML table output, and if requested, an additional
#' downloadable CSV export.
#'
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom gtsummary tbl_summary modify_header add_n add_overall bold_labels add_p add_q
#' @importFrom gtsummary bold_levels bold_p all_continuous all_categorical all_stat_cols
#' @importFrom gtsummary style_pvalue as_kable_extra
#' @importFrom gt md
#' @importFrom purrr partial
#' @importFrom magrittr %>%
#'

crosstable2Class <- if (requireNamespace('jmvcore'))
    R6::R6Class(
        "crosstable2Class",
        inherit = crosstable2Base,
        private = list(
            # .labelData ----
            # Prepare data by cleaning names and setting original labels.
            .labelData = function() {
                mydata <- self$data
                original_names <- names(mydata)
                # Save original names as labels.
                labels <- setNames(original_names, original_names)
                # Clean variable names.
                mydata <- mydata %>% janitor::clean_names()
                # Create a mapping of cleaned names to original names.
                corrected_labels <- setNames(original_names, names(mydata))
                # Apply the labels.
                mydata <- labelled::set_variable_labels(.data = mydata, .labels = corrected_labels)
                # Retrieve all labels.
                all_labels <- labelled::var_label(mydata)
                # Match the user-specified variables and grouping variable.
                myvars <- self$options$vars
                myvars <- names(all_labels)[match(myvars, all_labels)]
                mygroup <- names(all_labels)[all_labels == self$options$group]
                return(list("mydata" = mydata, "myvars" = myvars, "mygroup" = mygroup))
            },

            # .run ----
            .run = function() {
                sty <- self$options$sty
                # If required options are missing, show a welcome message with instructions.
                if (is.null(self$options$vars) || is.null(self$options$group)) {
                    todo <- glue::glue(
                        "<br><br>Welcome to ClinicoPath.<br>
                         This tool creates a Cross Table comparing your selected variables.
                         Please select the dependent variable (rows) and the grouping variable (columns).
                         The appropriate hypothesis tests are chosen automatically.
                         <br>Please ensure data distribution and test appropriateness before use.<br>
                         <hr>"
                    )
                    self$results$todo$setContent(todo)
                    return()
                } else {
                    self$results$todo$setContent("")
                }

                # Provide additional information when using 'finalfit' style.
                if (sty == "finalfit") {
                    todo2 <- glue::glue(
                        "<br>
                         <b>finalfit</b> style uses <em>aov (analysis of variance) or t.test for Welch two sample t-test</em>.
                         For continuous non-parametric tests, Kruskal Wallis is used (equivalent to Mann-Whitney U / Wilcoxon rank sum test in two-group settings).
                         See full documentation <a href='https://finalfit.org/reference/summary_factorlist.html'>here</a>.
                         "
                    )
                } else {
                    todo2 <- ""
                }
                self$results$todo2$setContent(todo2)

                # Check if data has complete rows.
                if (nrow(self$data) == 0)
                    jmvcore::reject("The dataset contains no complete rows. Please check your data.")

                # Read and label data.
                cleaneddata <- private$.labelData()
                mydata <- cleaneddata$mydata
                myvars <- cleaneddata$myvars
                mygroup <- cleaneddata$mygroup

                # Build formula using the cleaned variables.
                formula <- jmvcore::constructFormula(terms = myvars, dep = mygroup)
                formula <- jmvcore::asFormula(formula)

                # Exclude missing data if requested.
                if (self$options$excl)
                    mydata <- jmvcore::naOmit(mydata)

                # TODO (forward-looking): third-party HTML tables flow user data through external renderers
                #   - L<arsenal>:   self$results$tablestyle1$setContent(tablearsenal)
                #   - L<finalfit>:  self$results$tablestyle2$setContent(tablefinalfit) (kableExtra escape=FALSE)
                #   - L<gtsummary>: self$results$tablestyle3$setContent(tablegtsummary)
                #   - L<tangram>:   self$results$tablestyle4$setContent(tabletangram); also caption interpolates mygroup
                # Each library handles its own escaping; defense-in-depth would wrap caption text with
                # htmltools::htmlEscape(mygroup) at the tangram caption site.
                # Generate table based on selected style.
                if (sty == "arsenal") {
                    tablearsenal <- arsenal::tableby(
                        formula = formula,
                        data = mydata,
                        total = TRUE,
                        digits = 1,
                        digits.count = 1
                    )
                    tablearsenal <- summary(tablearsenal, text = 'html', pfootnote = 'html')
                    # capture.output() returns a character vector (one element per printed
                    # line); Html$setContent requires a SCALAR string. Passing the
                    # multi-element vector triggers the jamovi 2.7 serialization error
                    # "cannot set non-repeated field to vector of length > 1". Collapse first.
                    tablearsenal <- paste(capture.output(tablearsenal), collapse = "\n")
                    self$results$tablestyle1$setContent(tablearsenal)
                } else if (sty == "finalfit") {
                    myvars_term <- jmvcore::composeTerm(components = myvars)
                    myvars_term <- jmvcore::decomposeTerm(term = myvars_term)

                    private$.checkpoint()

                    tablefinalfit <- mydata %>%
                        finalfit::summary_factorlist(
                            .data = .,
                            dependent = mygroup,
                            explanatory = myvars_term,
                            total_col = TRUE,
                            p = TRUE,
                            add_dependent_label = TRUE,
                            na_include = FALSE,
                            na_to_p = FALSE,
                            cont = self$options$cont,
                            cont_nonpara = NULL,
                            # cont_cut = 5 is finalfit's default and is KEPT DELIBERATELY here.
                            # Do not "sweep" it to 0.
                            #
                            # finalfit runs, on its own copy of the data,
                            #   cont_distinct = select(explanatory) %>% summarise_if(is.numeric, n_distinct) %>% keep(~ .x < cont_cut)
                            #   .data = mutate_at(.data, cont_distinct, as.factor)
                            # so a numeric explanatory with fewer than 5 distinct values (n_distinct
                            # counts NA) is summarised as a category and its p-value comes from
                            # p_cat (chisq/fisher) instead of p_cont_para (aov). Verified against
                            # finalfit 1.1.0: explanatory_type is read AFTER that mutate, so it is
                            # what picks the test branch.
                            #
                            # In multisurvival/survivalcont/oddsratio the same rewrite is a BUG and is
                            # disabled with cont_cut = 0, because those analyses also fit the same
                            # column with coxph/glm/lrm, which do not apply the rule -- one selection,
                            # two different models. This analysis fits NO model. It is a purely
                            # descriptive Table One, so there is nothing to disagree with, and the
                            # conversion is what a clinician wants: on the bundled histopathology data
                            # the columns it touches are Grade, Anti-X/Anti-Y intensity (1/2/3) and the
                            # 0/1 markers -- categorical variables stored as numbers. At cont_cut = 5
                            # Grade prints 25 (31.2) / 27 (33.8) / 28 (35.0), chisq p = 0.529; at
                            # cont_cut = 0 it collapses to a meaningless "Mean (SD) 2.1 (0.8)", aov
                            # p = 0.409. Genuine factors and numerics with >= 5 distinct values (Age,
                            # OverallTime, TStage) are byte-identical either way.
                            cont_cut = 5,
                            cont_range = TRUE,
                            p_cont_para = "aov",
                            p_cat = self$options$pcat,
                            dependent_label_prefix = "Dependent: ",
                            dependent_label_suffix = "",
                            row_totals_colname = "Total N",
                            row_missing_colname = "Missing N",
                            column = TRUE,
                            orderbytotal = FALSE,
                            digits = c(1, 1, 3, 1, 0),
                            na_include_dependent = FALSE,
                            na_complete_cases = FALSE,
                            fit_id = FALSE,
                            na_to_prop = TRUE,
                            add_col_totals = TRUE,
                            include_col_totals_percent = TRUE,
                            col_totals_rowname = NULL,
                            col_totals_prefix = "",
                            add_row_totals = FALSE,
                            include_row_totals_percent = TRUE,
                            include_row_missing_col = TRUE,
                            catTest = NULL,
                            weights = NULL
                        )
                    tablefinalfit <- kableExtra::kable(
                        tablefinalfit,
                        format = "html",
                        digits = 1,
                        escape = FALSE
                    )
                    self$results$tablestyle2$setContent(tablefinalfit)
                } else if (sty == "gtsummary") {
                    # tablegtsummary <- gtsummary::tbl_summary(data = mydata, by = mygroup)


                    tablegtsummary <-
                    gtsummary::tbl_summary(data = mydata,
                                           by = mygroup,
                                           statistic = list(
                                               gtsummary::all_continuous() ~ "{mean} ({sd})",
                                               gtsummary::all_categorical() ~ "{n} / {N} ({p}%)"
                                           ),
                                           digits = gtsummary::all_continuous() ~ 2,
                                           missing_text = "(Missing)"
                                           ) %>%
                    gtsummary::modify_header(
                        gtsummary::all_stat_cols() ~ "**{level}** N = {n} ({style_percent(p)}%)"
                    ) %>%
                    gtsummary::add_n() %>%
                    gtsummary::add_overall() %>%
                    gtsummary::bold_labels() %>%
                    gtsummary::add_p(pvalue_fun = 
                                         purrr::partial(
                                             gtsummary::style_pvalue,
                                             digits = 2)
                                     ) %>%
                    gtsummary::add_q() %>%
                    gtsummary::bold_labels() %>%
                    gtsummary::bold_levels() %>%
                    gtsummary::bold_p()




                    tablegtsummary <- gtsummary::as_kable_extra(tablegtsummary)
                    self$results$tablestyle3$setContent(tablegtsummary)
                } else if (sty %in% c("nejm", "lancet", "hmisc")) {
                    sty_term <- jmvcore::composeTerm(components = self$options$sty)
                    tabletangram <- tangram::html5(
                        tangram::tangram(
                            # A string, as in crosstable: tangram splits a formula
                            # object with as.character(), and formula.tools (loaded
                            # by logistf) replaces that method with one that returns
                            # a single string, so tangram looked up "NA<group>".
                            paste(deparse(formula), collapse = " "),
                            mydata,
                            transform = tangram::hmisc,
                            id = "tbl3",
                            test = TRUE,
                            digits = 1,
                            include_p = TRUE
                        ),
                        fragment = TRUE,
                        style = sty_term,
                        caption = paste0("Cross Table for Dependent ", mygroup),
                        id = "tbl3"
                    )
                    self$results$tablestyle4$setContent(tabletangram)
                }

            }
        ), # End of private list
        public = list(
            #' @description
            #' Generate R source code for crosstable2 analysis
            #' @return Character string with R syntax for reproducible analysis
            asSource = function() {
                vars <- self$options$vars
                group <- self$options$group

                if (is.null(vars) || length(vars) == 0 || is.null(group))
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
                paste0(pkg_name, '::crosstable2(\n    data = data,\n    ',
                       paste(args, collapse = ',\n    '), ')')
            }
        ) # End of public list
    )
