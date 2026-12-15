# Testing Checklist: Cross Tables (`crosstable`)

## 1. Test Scenarios Matrix

| Scenario ID | Test Description | Input Data Conditions | Expected Outcome |
| :--- | :--- | :--- | :--- |
| **TC-01** | Default options execution | Standard valid dataset (`histopathology`) | `gtsummary` HTML table populated; `todo` hidden; `notes` INFO below table |
| **TC-02** | Missing values handling | Dataset with NAs in `vars` and/or `group` (`excl = FALSE` vs `TRUE`) | Explicit exclusion notice, accurate `N` across all 6 styles, original variable labels preserved |
| **TC-03** | Degenerate / boundary cases | Single-level `group`, `group %in% vars`, constant or one-arm-only `vars`, unused factor levels, complete separation | Clean `ERROR`/`WARNING` refusal or graceful omission without engine crash |
| **TC-04** | Empty dataset / unset inputs | 0-row dataset or `vars`/`group` unset | Styled error banner (0 rows) or welcome card (`todo` visible, `todo2` hidden) |
| **TC-05** | Variable name safety | Spaces, punctuation, Unicode (`Größe [cm]`), HTML tags, and R reserved words (`In`, `Repeat`, `Function`) | Escaped safely, executed across all 6 styles, original labels preserved, `asSource()` replays identically |
| **TC-06** | Full option permutations | All 6 `sty`, `cont`, `pcat`, all 5 `p_adjust` modes, `showSMD`, `showSummary`, ordered & logical columns, large sparse 4×4 Fisher | Exact agreement with independent statistical oracles and accurate FWER/FDR/SMD narratives |
| **TC-07** | Weights & assumption guards | Attached `jmv-weights`, small `n`, Cochran expected < 5, skewness > 1, Behrens-Fisher unequal variances | All rows preserved unweighted with warning; targeted guards fire only on applicable styles/tests |

## 2. Automated Test Execution

Run all four dedicated `crosstable` test suites plus the rendering contract:

```r
devtools::load_all()
testthat::test_file("tests/testthat/test-crosstable.R")
testthat::test_file("tests/testthat/test-crosstable-release-review.R")
testthat::test_file("tests/testthat/test-crosstable-daily-fixes.R")
testthat::test_file("tests/testthat/test-crosstable-validation.R")
testthat::test_file("tests/testthat/test-zzz-results-rendering-contract.R")
```

## 3. QA Sign-Off Criteria

- [x] 0 Failures, 0 Warnings, 0 Skips across all four `crosstable` testthat suites and rendering contract.
- [x] `jmvtools::prepare()` and `devtools::document()` complete with 0 errors and 0 warnings.
- [x] `tools/release_gate.py` reports 0 blocking hits on `crosstable` (0 dangling refs, 0 bare `set.seed()`, 0 notice-myth comments).
- [x] Clean `Rscript --vanilla` execution verified on scratch-installed package across all 6 styles.
