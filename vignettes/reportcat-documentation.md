# Summary of Categorical Variables - Developer Documentation

## 1. Overview

- **Function**: `reportcat`
- **Title**: Summary of Categorical Variables
- **Module**: `ExplorationT` (JamoviTest routing; production group: `Exploration` / `ClinicoPath Descriptives`)
- **Files**:
  - `jamovi/reportcat.u.yaml` - User Interface Definition
  - `jamovi/reportcat.a.yaml` - Options & Schema Definition (`weightsSupport: full`)
  - `jamovi/reportcat.r.yaml` - Results Layout & HTML Panels
  - `R/reportcat.b.R` - Backend Implementation (`reportcatClass`)
- **Summary**: Generates univariate descriptive summaries for selected categorical (nominal and ordinal) variables: category counts, valid-case percentages, missing counts and all-row missing rates, an inline SVG `gt` summary table, clinical interpretation, data-quality guidance, and copy-ready sentences. Reports point counts and percentages without confidence intervals.

## 2. Options Reference (`.a.yaml`)

| Option | Type | Default | Permitted | Description |
| :--- | :--- | :--- | :--- | :--- |
| `data` | `Data` | — | — | Input data frame (jamovi row weights supported via `weightsSupport: full`) |
| `vars` | `Variables` | `NULL` | `factor` | Categorical variables (nominal or ordinal) to summarize |

## 3. Results Definition (`.r.yaml`)

All 8 declared result items are `Html` panels whose visibility is managed procedurally in `.b.R` (`.resetOutputs()` clears and hides panels once fatal validation passes; fatal errors use `jmvcore::reject()`). In addition, `.run()` inserts concise, single-line native `jmvcore::Notice` banners at the top of results in priority order (`STRONG_WARNING` -> `WARNING` -> `INFO`) for excluded all-missing variables (`excludedVars`), continuous decimal coercion (`continuousDecimals`), numeric-like `'Inf'` advisories (`infAdvisory`), missingness >20% (`highMissing`), sparse categories <5 cases (`sparseCategories`), summary table fallbacks (`summaryTableFallback`), active integer/fractional weights (`.weights`), and blank-to-NA normalization (`blankRecoded`):

| Output ID | Type | Title | Description |
| :--- | :--- | :--- | :--- |
| `todo` | `Html` | `To Do` | Welcome instructions when `vars` is empty |
| `dataWarnings` | `Html` | `Data Warnings` | Non-fatal advisories (excluded all-missing variables, blank strings normalized to `NA`, numeric-like `Inf` advisory), placed near the top of `.r.yaml` |
| `clinicalSummary` | `Html` | `Clinical Interpretation` | Dataset overview (disclosing integer and fractional weights), data completeness range/mean/worst variable, excluded variable disclosure, and CI caveat |
| `aboutAnalysis` | `Html` | `About This Analysis` | Static analysis scope, usage, and point-proportion disclaimer (`visible: true`) |
| `assumptions` | `Html` | `Data Quality & Assumptions` | Static requirements (row-level independence, rule-of-thumb conventions citing Cochran 1954) and dynamic Statistical Guidance warnings |
| `text` | `Html` | `Variable Summaries` | Variable-by-variable level counts, valid-case percentages, and missingness |
| `text1` | `Html` | `Summary Table` | Native `gt` table (`gtExtras::gt_theme_espn()`) with pure-R inline SVG distribution bars and 2-tier fallback cascade |
| `reportSentences` | `Html` | `Copy-Ready Clinical Summary` | Manuscript-ready mode/tied-mode/single-level and missing-data sentences |

## 4. Architecture & Data Flow Diagram

```mermaid
flowchart TD
  subgraph UI[jamovi UI / .u.yaml]
    U1["VariablesListBox (vars)"]
  end

  subgraph Opts[Options Schema / .a.yaml]
    O1["vars (Variables, permitted: factor, default: NULL)"]
    O2["weightsSupport: full"]
  end

  subgraph Backend[Backend Logic / R/reportcat.b.R]
    B1["Validation & Normalization (dedup vars, NA/blank levels, weights, non-finite check, empty_vars)"]
    B2["Weighted/Unweighted Frequencies & Unified .formatProp() / .formatCount()"]
    B3["Native gt + Pure-R SVG Table (.withPreservedSeed) & 2-Tier Fallbacks"]
    B4["Clinical Summary, Copy-Ready Sentences, and Misuse Guidance"]
  end

  subgraph Res[Results Schema / .r.yaml]
    R1["todo / aboutAnalysis / dataWarnings"]
    R2["text / text1"]
    R3["clinicalSummary / reportSentences / assumptions"]
  end

  U1 --> O1
  O1 --> B1
  O2 --> B1
  B1 --> B2
  B2 --> B3
  B2 --> B4
  B1 --> R1
  B3 --> R2
  B4 --> R3
```

## 5. Change Impact & Safety Guidelines

- **Missingness & Blank Normalization**: Explicit `NA` factor levels (`exclude = NULL`) and blank/whitespace-only strings (`""`) are normalized to `NA` on local copies without mutating caller data; literal `"NA"` text labels are preserved.
- **Ordinal Preservation**: Nominal variables sort descending by count (stable on ties); `ordered` factors preserve declared level order in both `text` and `text1` (`<details>` and SVG bar segments).
- **RNG & HTML Hygiene**: All user-supplied names and levels are escaped once via `htmltools::htmlEscape()` before HTML/SVG assembly (`gt::fmt_passthrough(..., escape = FALSE)`). `gt` rendering is wrapped in `.withPreservedSeed()` so caller `.Random.seed` is never mutated.
- **Namespace Safety**: All non-base calls in `R/reportcat.b.R` are explicitly namespace-qualified (`utils::head`, `gt::*`, `gtExtras::gt_theme_espn`, `scales::*`, `glue::*`, `htmltools::*`, `purrr::*`).
