test_that("specific agreement discloses only the pairs excluded for low coverage", {
    d <- data.frame(A = factor(rep(0:1, 30)), B = factor(rep(c(0, 1, 0, 0), 15)),
                    C = factor(rep(c(0, 1, 1, 1), 15)))
    sparse <- d
    sparse$C[10:60] <- NA
    a <- agreement_run(sparse, vars = names(d), specificAgreement = TRUE,
                       specificConfidenceIntervals = FALSE)
    tbl <- a$results$specificAgreementGroup$specificAgreementTable
    # every pair keeps its rows, but only A vs B has an estimate
    x <- tbl$asDF
    expect_equal(tbl$rowCount, 6)
    expect_equal(unique(x$rater_pair[!is.na(x$specific_agreement)]), "A vs B")
    note <- unname(agreement_notes(tbl)["omitted_pairs"])
    expect_match(note, "fewer than 10", fixed = TRUE)
    expect_match(note, "A vs C (n = 9)", fixed = TRUE)
    expect_match(note, "B vs C (n = 9)", fixed = TRUE)
    pr <- a$.__enclos_env__$private
    pr$.data <- d
    pr$.run()
    expect_equal(tbl$rowCount, 6)
    expect_false("omitted_pairs" %in% names(tbl$notes))
    pr$.data <- sparse
    pr$.run()
    expect_equal(tbl$rowCount, 6)
    expect_equal(sum(!is.na(tbl$asDF$specific_agreement)), 2)
    expect_true("omitted_pairs" %in% names(tbl$notes))
})

test_that("an unused named category has an undefined estimate and no interval", {
    neg <- factor(rep("N", 60), levels = c("N", "Y"))
    d <- data.frame(A = neg, B = neg)
    for (method in c("legacy", "bootstrap")) {
        a <- agreement_run(d, vars = names(d), specificAgreement = TRUE,
                           specificPositiveCategory = "Y", specificAllCategories = FALSE,
                           specificCIMethod = method, nBoot = 100L, seed = 32L)
        tbl <- a$results$specificAgreementGroup$specificAgreementTable
        x <- tbl$asDF
        expect_equal(x$category, c("Y (Positive)", "N (Negative)"))
        expect_equal(x$n_total_positive, c(0, 120))
        expect_equal(x$specific_agreement, c(NA_real_, 1))
        expect_true(all(is.na(x[1, c("ci_lower", "ci_upper")])))
        expect_match(x$interpretation[1], "Neither rater", fixed = TRUE)
        expect_equal(x$attempted[1], 0)
        expect_equal(x$ci_method[1], "Not estimable")
    }
})

test_that("zero observed agreement stays distinct from an unused category", {
    d <- data.frame(A = factor(rep(0:1, 30)), B = factor(rep(1:0, 30)))
    x <- agreement_run(d, vars = names(d), specificAgreement = TRUE,
                       specificPositiveCategory = "1")$results$specificAgreementGroup
    tbl <- x$specificAgreementTable$asDF
    expect_equal(tbl$specific_agreement, c(0, 0))
    expect_true(all(grepl("Poor agreement for this category", tbl$interpretation)))
})

test_that("specific agreement bands describe the sample without prescribing action", {
    d <- data.frame(A = factor(rep(0:1, 30)), B = factor(rep(c(0, 1, 1, 1), 15)))
    s <- agreement_run(d, vars = names(d), specificAgreement = TRUE,
                       specificPositiveCategory = "0",
                       showSpecificAgreementGuide = TRUE)$results$specificAgreementGroup
    x <- s$specificAgreementTable$asDF
    expect_equal(x$specific_agreement, c(2 / 3, 0.8))
    expect_equal(x$interpretation, c("Fair agreement for this category",
                                     "Good agreement for this category"))
    html <- s$specificAgreementExplanation$content
    expect_false(grepl("requires intervention|acceptable agreement|missed cancers|collapsing into", html))
    expect_match(html, "display conventions", fixed = TRUE)
    expect_match(html, "reference standard", fixed = TRUE)
    expect_match(html, "mainly reflects prevalence", fixed = TRUE)
})

test_that("fractional confidence levels appear in headings, notes and guides", {
    d <- data.frame(A = factor(rep(0:1, 30)), B = factor(rep(c(0, 1, 1, 1), 15)))
    for (method in c("wald", "fisherz")) {
        a <- agreement_run(d, vars = names(d), confLevel = 0.945,
                           kappaCIMethod = method, specificAgreement = TRUE,
                           showBootstrapCIGuide = TRUE)
        r <- a$results
        tbl <- r$specificAgreementGroup$specificAgreementTable
        expect_identical(r$irrtable$getColumn("ci_upper")$title, "94.5% CI Upper")
        expect_identical(tbl$getColumn("ci_lower")$title, "94.5% CI Lower")
        expect_match(agreement_notes(r$irrtable)["ci_method"], "94.5%", fixed = TRUE)
        expect_match(agreement_notes(tbl)["ci_approx"], "94.5%", fixed = TRUE)
        expect_match(r$advancedGroup$bootstrapCIExplanation$content, "94.5% CI", fixed = TRUE)
        level <- a$options$option("confLevel")
        level$value <- 0.95
        a$.__enclos_env__$private$.run()
        expect_identical(tbl$getColumn("ci_lower")$title, "95% CI Lower")
        expect_match(agreement_notes(tbl)["ci_approx"], "95%", fixed = TRUE)
    }
    d$C <- d$B
    res <- agreement_run(d, vars = names(d), confLevel = 0.945)$results
    expect_match(agreement_notes(res$irrtable)["ci_method"], "94.5%", fixed = TRUE)
})
