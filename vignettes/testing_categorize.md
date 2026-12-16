# Testing Checklist: Categorize Continuous Variables (`categorize`)

## 1. Test Scenarios Matrix

| Scenario ID | Test Description | Input Data Conditions | Expected Outcome |
| :--- | :--- | :--- | :--- |
| **TC-01** | Default options execution | Standard valid continuous dataset | Clean `summaryText`, `freqTable`, `breakpointsTable`, `plot`, and `rcode` populated |
| **TC-02** | Missing and non-finite values | Dataset with `NA` and `Inf`/`-Inf` values | `Inf`/`-Inf` coerced to `NA` with warning notice; `excl` switches valid-only vs all-row `%` denominator with table footnote |
| **TC-03** | Degenerate & extreme-scale inputs | Constant variable, `<2` non-missing obs, `1e308`/`1e-200`, high-offset narrow range | Clean `Error:` notice (no `setVisible(FALSE)` hiding), overflow/underflow-safe mean/SD/Jenks, contradiction-free break labels |
| **TC-04** | Manual boundaries & closure | Manual cut-offs with `excludeoutofrange`, `includelowest`, `rightclosed`, and near-boundary floats | Separate `Out of range` vs `Not categorized` rows, `Strong warning:` on dropped extreme boundaries, `Floating-point near-boundary` notice |
| **TC-05** | Special characters in variable names | Spaces, parentheses, UTF-8, quotes, backticks, backslashes, HTML tags, `{braces}` | Escaped in HTML/table cells, literal braces preserved in plot title, valid R code generated via `composeTerm()`/`dput()` |
| **TC-06** | Output column & reproducibility | `addtodata` with filtered rows, `ordered` TRUE/FALSE, `newvarname`, and large-N Jenks `seed` | Filtered `.rowNums` preserved, ordinal/nominal measure type set, level order preserved, `dataDrivenLeakage` notice shown for data-driven methods, generated R code matches backend |

## 2. Automated Test Execution

Run all dedicated `categorize` test suites:

```r
devtools::test(filter = "^categorize(-|$)")
```

## 3. QA Sign-Off Criteria

- [x] 0 Failures, 0 Warnings, 0 Skips across all 6 `test-categorize*.R` suites.
- [x] 0 FAIL / 0 WARN on `tools/release_gate.py` (simulated as shipped), `tools/check_state_guards.py`, and `tools/theme_safe_html.py`.
- [x] UI labels, notices, citations, and i18n strings verified against jamovi Library Review Gate.

