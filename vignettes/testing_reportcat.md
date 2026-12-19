# Testing Checklist: Summary of Categorical Variables (`reportcat`)

## 1. Test Scenarios Matrix

| Scenario ID | Test Description | Input Data Conditions | Expected Outcome |
| :--- | :--- | :--- | :--- |
| **TC-01** | Default and welcome execution | `vars = NULL` or standard nominal/ordinal dataset | Welcome `todo` + `aboutAnalysis` when `vars` is empty; all 6 summary panels populated when `vars` is supplied |
| **TC-02** | Missing values and blank strings | Dataset with `NA`, explicit `NA` factor levels, literal `"NA"`, and blank `""` cells | Explicit `NA` levels and blank `""` normalized to missing (with Data Warning for blank strings); literal `"NA"` preserved; unified 1-decimal `%` (`<0.1%`, `>99.9%`) across all panels |
| **TC-03** | Ordinal ordering and constant variable | `ordered` factor with non-monotone counts; single-level factor | Natural ordinal order preserved in both `Variable Summaries` and `Summary Table` (`<details>` + SVG bar); constant-variable advisory emitted in `assumptions` |
| **TC-04** | Fatal validation and partial exclusion | 0-row dataset; all-missing variable alone or paired with valid variable | Fatal inputs rejected via `jmvcore::reject()` (leaving previous jamovi results intact); partial all-missing variable excluded with a native warning banner and disclosed in `clinicalSummary` |
| **TC-05** | Special characters, XSS, and large counts | Spaces, UTF-8, `<img ...>`, `&`, `{n}`, and $n \ge 100{,}000$ | Single HTML escaping, valid XML SVG, plain integer count formatting (no `1e+05`), zero `.Random.seed` mutation |
| **TC-06** | Jamovi frequency and fractional weights | Integer `jmv-weights` and fractional survey/IPTW weights (including weights $< 0.5$) | Exact weighted totals and proportions via `weightsSupport: full`, never silently dropping weight $< 0.5$ observations |

## 2. Automated Test Execution

Run the full `reportcat` test suite:

```r
options(sass.cache = FALSE)
for (f in c(
  "tests/testthat/test-reportcat.R",
  "tests/testthat/test-reportcat-audit-2026-09.R",
  "tests/testthat/test-reportcat-release-review.R",
  "tests/testthat/test-reportcat-daily-fixes.R",
  "tests/testthat/test-reportcat-validation.R"
)) testthat::test_file(f)
```

And the reproducible validation and independent audit scripts:

```bash
LANG=en_US.UTF-8 Rscript development-scripts/validate_reportcat.R
LANG=en_US.UTF-8 Rscript --vanilla development-scripts/audit_reportcat.R
```

## 3. QA Sign-Off Criteria

- [x] 0 Failures, 0 Warnings across all `test-reportcat*.R` suites.
- [x] Byte-identical determinism across repeated validation and independent audit runs.
- [x] References (`ClinicoPathJamoviModule`, `gt`, `gtExtras`, `cochran1954`) resolved cleanly in `jamovi/00refs.yaml`.
