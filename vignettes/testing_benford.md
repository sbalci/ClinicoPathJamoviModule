# Testing Checklist: Benford Analysis (`benford`)

## 1. Test Scenarios Matrix

| Scenario ID | Test Description | Input Data Conditions | Expected Outcome |
| :--- | :--- | :--- | :--- |
| **TC-01** | Default options execution | Standard valid multi-decade positive dataset | Clean table, report, bin listing, and plot outputs populated |
| **TC-02** | Missing and non-finite values handling | Dataset with 5-15% NAs or `Inf`/`NaN` | Clean exclusion without imputation; WARNING notice for non-finite values; exact row alignment in bin listing |
| **TC-03** | Narrow-range and non-numeric edge cases | `< 2` decade positive numeric or factor/character input | Narrow range reported as `Not assessable` with qualified MAD label; non-numeric types rejected cleanly |
| **TC-04** | Empty dataset / zero rows or non-positive values | 0 rows, `< 30` rows, zeros, or negatives | Error notice and validation card shown; computed outputs blanked and plot state cleared while keeping visible layout (Rule 5) |
| **TC-05** | Special characters in variable names | Column names with spaces, hyphens, parentheses, non-ASCII, braces | Correctly escaped in `asSource()` and safe across HTML/Preformatted panels |
| **TC-06** | Digit-depth permutations & lifecycle | `digits = 1, 2, 3`, `var = NULL`, and valid->invalid->valid transitions | Distinct `df = 8, 89, 899`; zero stale outputs after failure or recovery |

## 2. Automated Test Execution

Run the dedicated test suite for `benford`:

```r
testthat::test_file("tests/testthat/test-benford.R")
```

## 3. QA Sign-Off Criteria

- [x] 0 Failures, 0 Warnings on R CMD check / testthat.
- [x] UI labels match clinical guidance standards.
- [x] Internationalization tags and translation plans completed.

