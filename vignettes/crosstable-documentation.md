# Cross Tables - Developer Documentation

## 1. Overview

- **Function**: `crosstable`
- **Title**: Cross Tables
- **Module**: `Exploration` (shipped)
- **Weights support**: `weightsSupport: none` (unweighted per-row analysis; attached `jmv-weights` trigger an explicit warning)
- **Files**:
  - `jamovi/crosstable.u.yaml` - User Interface Definition
  - `jamovi/crosstable.a.yaml` - Options & Schema Definition
  - `jamovi/crosstable.r.yaml` - Results Layout & Tables
  - `R/crosstable.b.R` - Backend Implementation
- **Summary**: Generates cross tables comparing dependent variables (rows) across a grouping variable (columns) in six publication styles (`gtsummary`, `arsenal`, `finalfit`, `NEJM`, `Lancet`, `hmisc`), with optional multiple-testing correction (`bonferroni`, `holm`, `BH`, `BY` in `gtsummary`), unweighted two-group standardized mean differences (`showSMD`), plain-language summary (`showSummary`), data-quality guards (small sample, Cochran low expected counts, skewness, Behrens-Fisher unequal variances), and variable-name safety (spaces, punctuation, Unicode, and R reserved words).

## 1a. Changelog

- **Date**: 2026-12-15
- **Summary**: Updated documentation to match active schemas (`sty` default `gtsummary`, `weightsSupport: none`, `showSummary`, `summary`, `notes`, renamed multiple-testing panels, removed legacy `analysisInfo`/`varNameWarnings`, added R reserved-word guard and expanded validation coverage).
- **Date**: 2026-08-29
- **Summary**: Initial developer documentation created against active schemas and backend implementation.

## 2. Options Reference (`.a.yaml`)

| Option | Type | Default | Description |
| :--- | :--- | :--- | :--- |
| `data` | `Data` | - | Input data frame |
| `vars` | `Variables` | `NULL` | Dependent variables (rows) |
| `group` | `Variable` | `NULL` | Grouping variable (columns; suggested ordinal/nominal, permitted factor) |
| `sty` | `List` | `gtsummary` | Table style (`arsenal`, `finalfit`, `gtsummary`, `nejm`, `lancet`, `hmisc`) |
| `excl` | `Bool` | `false` | Missing-value exclusion (listwise NA removal across selected variables) |
| `cont` | `List` | `mean` | Continuous summary (`mean` vs `median`); also selects ANOVA vs Kruskal-Wallis in `arsenal`/`finalfit` |
| `pcat` | `List` | `chisq` | Categorical test (`chisq` vs `fisher`) in `arsenal`, `finalfit`, and `gtsummary` |
| `p_adjust` | `List` | `none` | Multiple-testing correction (`none`, `bonferroni`, `holm`, `BH`, `BY`; `gtsummary` only) |
| `showSMD` | `Bool` | `false` | Unweighted standardized mean differences (balance) table for two-group cohorts |
| `showSummary` | `Bool` | `false` | Copy-ready plain-language summary paragraph below the table |
| `trendTest` | `Bool` | `false` | Cochran-Armitage test for trend of two-category variables across an Ordinal grouping variable with three or more groups |

## 3. Results Definition (`.r.yaml`)

| Output ID | Type | Title | Visibility |
| :--- | :--- | :--- | :--- |
| `notices` | `Preformatted` | `Important Information` | Dynamic (`ERROR`/`WARNING` notices) |
| (native banners) | `jmvcore::Notice` | none | Errors (engine failure, empty data) and data-quality warnings (sample size, expected counts, unequal variance, missingness); not declared in `.r.yaml` |
| `subtitle` | `Preformatted` | ``Cross Table - ${group}`` | Always visible (cleared with `vars`, `group`) |
| `todo` | `Html` | `To Do` | Welcome guidance when `vars` or `group` is unset |
| `todo2` | `Html` | `Method Note (finalfit)` | `(sty:finalfit)` when analysis runs |
| `tablestyle1` | `Html` | ``Cross Table - ${group}`` | `(sty:arsenal)` |
| `tablestyle2` | `Html` | ``Cross Table - ${group}`` | `(sty:finalfit)` |
| `tablestyle3` | `Html` | ``Cross Table - ${group}`` | `(sty:gtsummary)` |
| `tablestyle4` | `Html` | ``Cross Table - ${group}`` | `(sty:nejm || sty:lancet || sty:hmisc)` |
| `summary` | `Html` | `Summary` | `(showSummary)` |
| `qvalueExplanation` | `Html` | `Multiple Testing Adjustment Explanation` | Dynamic (`gtsummary` with `p_adjust != "none"`) |
| `testInformation` | `Html` | `Multiple Testing Adjustment Guide` | Dynamic (`gtsummary` with `p_adjust != "none"`) |
| `smdTable` | `Table` | `Standardized Mean Differences (Balance)` | `(showSMD)` |
| `trendTable` | `Table` | `Trend Across Ordered Groups (Cochran-Armitage)` | `(trendTest)` |
| `notes` | `Preformatted` | `Notes` | Dynamic (`INFO` methodology & completion notes) |

## 4. Architecture & Data Flow Diagram

```mermaid
flowchart TD
  subgraph UI["jamovi UI (.u.yaml)"]
    U1[Variables and Grouping Selection]
    U2[Options and Advanced Controls]
  end

  subgraph Opts["Options Schema (.a.yaml)"]
    O1[Option Parsing and Defaults]
    O2[weightsSupport: none]
  end

  subgraph Backend["R Backend (R/crosstable.b.R)"]
    B1[".labelData(): clean_names, reserved-word guard, labels"]
    B2[Validation Guards and Missing-Group Filtering]
    B3[Engine Dispatch: arsenal / finalfit / gtsummary / tangram]
    B4[SMD Table and Plain-Language Summary]
  end

  subgraph Res["Results Schema (.r.yaml)"]
    R1[Formatted Cross Table HTML]
    R2[SMD Balance Table and Summary]
    R3[Notices, Data Quality Warnings, and Notes]
  end

  U1 --> O1
  U2 --> O1
  O1 --> B1
  O2 --> B2
  B1 --> B2
  B2 --> B3
  B3 --> B4
  B3 --> R1
  B4 --> R2
  B2 --> R3
```

## 5. Change Impact & Safety Guidelines

- **Variable Name Safety**: `.labelData()` cleans names via `janitor::clean_names()`, renames R reserved words (`if`, `in`, `repeat`, `function`, etc.) with `_var`, and preserves exact original labels via `labelled::set_variable_labels()`. Missing-group row filtering restores `"label"` attributes explicitly after base R subsetting.
- **XSS / HTML Safety**: User-controlled labels and factor levels are escaped via `htmltools::htmlEscape()` inside `.htmlSafeTableData()` (for `arsenal`, `finalfit`, `gtsummary`; `tangram::html5()` escapes natively) and inside `.crosstableNoticeHTML()`.
- **Safe Deparsing**: `.sourcifyOption()` uses `deparse(val)` so `asSource()` generates executable R calls for columns with spaces, punctuation, or Unicode.
- **RNG Isolation**: Deterministic Monte Carlo Fisher fallbacks save and restore `.Random.seed` via `on.exit()`.
