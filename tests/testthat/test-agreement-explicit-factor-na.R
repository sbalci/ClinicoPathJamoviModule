test_that("explicit missing factor levels do not become observed ratings", {
    categories <- c("Neg", "Pos", "NA")
    ratings <- data.frame(
        A = factor(c("Neg", "Neg", "Pos", "Pos", "Pos", "Neg", "NA", NA),
                   levels = categories, ordered = TRUE),
        B = factor(c("Neg", "Neg", "Pos", "Pos", "Neg", "Pos", "NA", "Neg"),
                   levels = categories, ordered = TRUE)
    )
    explicit <- ratings
    explicit$A <- addNA(explicit$A)
    attr(explicit$A, "label") <- "First rater"
    attr(explicit$A, "values") <- c(10L, 20L, 30L, NA_integer_)
    before <- explicit

    result <- agreement_run(explicit, vars = c("A", "B"), sft = TRUE)$results
    expected <- agreement_run(ratings, vars = c("A", "B"), sft = TRUE)$results
    main <- result$irrtable$asDF
    expect_equal(main$subjects, 7)
    expect_equal(main$peragree, 100 * 5 / 7)
    expect_equal(main$kappa, 8 / 15)
    expect_match(unname(agreement_notes(result$irrtable)["missing"]), "1 of 8 cases excluded", fixed = TRUE)
    expect_false("peragree_empty" %in% names(result$irrtable$notes))
    cross <- result$contingencyTableGroup$contingencyTable$asDF
    expect_equal(cross, expected$contingencyTableGroup$contingencyTable$asDF)
    expect_equal(cross$row_total[cross$rater1 == "NA"], 1)
    expect_identical(explicit, before)

    # Ordinal weights still use the declared order, including the literal "NA".
    weighted <- function(x) agreement_run(x, vars = c("A", "B"), wght = "squared")$results$irrtable
    expect_equal(weighted(explicit)$asDF, weighted(ratings)$asDF)
})

test_that("explicit missing factor levels are missing in multi-rater and paired results", {
    categories <- c("Low", "Mid", "High")
    as_rating <- function(x) factor(rep(x, 6), levels = categories, ordered = TRUE)
    ratings <- data.frame(A = as_rating(c("Low", "Mid", "High", NA)),
                          B = as_rating(c("Low", "Mid", "Mid", "High")),
                          C = as_rating(c("Low", "Low", "High", "High")),
                          D = as_rating(c("Low", NA, "High", "High")))
    explicit <- ratings
    explicit$A <- addNA(explicit$A)
    explicit$D <- addNA(explicit$D)

    panel <- function(x) agreement_run(x, vars = c("A", "B", "C"), allPairsKappa = TRUE)$results
    expect_equal(panel(explicit)$irrtable$asDF, panel(ratings)$irrtable$asDF)
    expect_equal(panel(explicit)$allPairsKappaTable$asDF, panel(ratings)$allPairsKappaTable$asDF)

    paired <- function(x) agreement_run(x, vars = c("A", "B"),
        conditionBVars = c("C", "D"), pairedAgreementTest = TRUE,
        pairedBootN = 500L, seed = 746L)$results$pairedAgreementGroup$pairedAgreementTable
    actual <- paired(explicit)
    expect_match(agreement_notes(actual)[["info"]], "N = 12 cases", fixed = TRUE)
    expect_equal(actual$asDF, paired(ratings)$asDF)
})
