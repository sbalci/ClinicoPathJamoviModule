# The engines behind crosstable read some column names as their own: arsenal::tableby() takes `terms`
# (and, by partial matching, "Terms of use") from its data, and gtsummary refuses a grouping variable
# called `variable`. The engines now get jmvcore::toB64() names, so a name must not matter.

.ctn_package <- if (file.exists(file.path("..", "..", "DESCRIPTION"))) {
  unname(read.dcf(file.path("..", "..", "DESCRIPTION"), fields = "Package")[1L, 1L])
} else testthat::testing_package()
if (!nzchar(.ctn_package)) stop("No package context for these tests")
.ctn_crosstable <- get("crosstable", envir = asNamespace(.ctn_package), inherits = FALSE)

.ctn_tables <- c(arsenal = "arsenalTable", finalfit = "finalfitTable", gtsummary = "gtsummaryTable",
                 hmisc = "tangramTable")   # nejm and lancet use the same engine and table as hmisc

# Titles and cells of the style's table when column `role` is called `name`, which is then read back as "VAR".
.ctn_cells <- function(style, role, name) {
  set.seed(1)
  d <- data.frame(Group = factor(sample(c("A", "B"), 120, TRUE)), Stage = factor(sample(c("N0", "N1", "N2"), 120, TRUE)),
                  Age = round(stats::rnorm(120, 50, 9), 1))
  names(d)[names(d) == role] <- name
  utils::capture.output(res <- suppressWarnings(suppressMessages(do.call(.ctn_crosstable, list(
    data = d, vars = names(d)[2:3], group = names(d)[1], sty = style, styledTable = TRUE)))))
  columns <- res[[.ctn_tables[[style]]]]$columns
  text <- unlist(lapply(columns, function(column)
    c(column$title, vapply(column$cells, function(cell) paste(base::format(cell$value, digits = 10), collapse = ""), ""))))
  html <- unlist(lapply(res$items, function(item) if (inherits(item, "Html") && item$visible) item$content))
  # A "<" before a letter is shown as "< ", so that jamovi prints it instead of reading a tag.
  for (shown in c(name, gsub("<(?=[A-Za-z/!?])", "< ", name, perl = TRUE))) text <- gsub(shown, "VAR", text, fixed = TRUE)
  list(cells = unname(text), html = html)
}

test_that("crosstable gives the same table whatever a variable is called", {
  for (style in names(.ctn_tables)) for (role in c("Group", "Stage", "Age")) {
    expected <- .ctn_cells(style, role, "Qqzz")$cells
    expect_gt(length(expected), 10)
    for (name in c("terms", "Terms of use", "variable")) {
      got <- tryCatch(.ctn_cells(style, role, name)$cells, error = function(e) conditionMessage(e))
      expect_identical(got, gsub(name, "VAR", expected, fixed = TRUE), info = paste(style, role, name))
    }
  }
})

test_that("crosstable treats a name that is code or markup as a name, and never shows the encoded one", {
  sentinel <- withr::local_tempfile()
  hostile <- c(sprintf("x`); file.create('%s') #", sentinel), sprintf("I(file.create('%s'))", sentinel),
               "<img src=x onerror=alert(1)>")
  for (style in names(.ctn_tables)) for (role in c("Group", "Stage")) {
    expected <- .ctn_cells(style, role, "Qqzz")$cells
    for (name in hostile) {
      got <- .ctn_cells(style, role, name)
      info <- paste(style, role, name)
      expect_identical(got$cells, expected, info = info)
      expect_false(any(grepl("<img src=x", got$html, fixed = TRUE)), info = info)
      expect_false(any(grepl(jmvcore::toB64(name), c(got$cells, got$html), fixed = TRUE)), info = info)
    }
  }
  expect_false(file.exists(sentinel))
})
