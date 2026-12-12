# Testing Checklist: Age Pyramid (`agepyramid`)

## 1. Test Scenarios Matrix

| Scenario ID | Test Description | Input Data Conditions | Expected Outcome |
| :--- | :--- | :--- | :--- |
| **TC-01** | Default options execution | Standard valid dataset | Clean table and plot outputs populated |
| **TC-02** | Missing values handling | Dataset with 5-15% NAs | Complete-case omission with exact exclusion breakdown in Data Summary |
| **TC-03** | Single-level factor / edge case | Factor with 1 observed level | Graceful advisory notice, no fatal crash |
| **TC-04** | Empty dataset / zero rows | Dataset with 0 rows | Error notice shown, results hidden gracefully |
| **TC-05** | Special characters in variable names | Column names with spaces, hyphens, parentheses | Correctly escaped, executed without parsing errors |
| **TC-06** | Full option permutations | All non-default options enabled | All child tables and visual layers rendered accurately |

## 2. Automated Test Execution

Run the dedicated test suites for `agepyramid`:

```r
lapply(
  sort(list.files("tests/testthat", pattern = "^test-agepyramid.*\\.R$", full.names = TRUE)),
  testthat::test_file
)
```

Suites: `test-agepyramid.R`, `test-agepyramid-arguments.R`, `test-agepyramid-audit-2026-09.R`, `test-agepyramid-basic.R`, `test-agepyramid-daily-fixes.R`, `test-agepyramid-edge-cases.R`, `test-agepyramid-pending-gender-levels.R`, `test-agepyramid-release-review.R`, and `test-agepyramid-validation.R`.

## 3. QA Sign-Off Criteria

- [x] 0 Failures, 0 Warnings on R CMD check / testthat.
- [x] UI labels match clinical guidance standards.
- [x] Internationalization tags and translation plans completed.

