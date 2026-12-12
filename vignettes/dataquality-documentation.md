# Multi-Variable Visual Quality - Developer Documentation

## 1. Overview

- **Function**: `dataquality`
- **Title**: Multi-Variable Visual Quality
- **Module**: `ExplorationT`
- **Files**:
  - `jamovi/dataquality.u.yaml` - User Interface Definition
  - `jamovi/dataquality.a.yaml` - Options & Schema Definition
  - `jamovi/dataquality.r.yaml` - Results Layout & Tables
  - `R/dataquality.b.R` - Backend Implementation
- **Summary**: This analysis provides multi-variable data quality assessment including missing value summaries and Little's MCAR test, row-level and value-level duplicate detection, constant-variable and outlier screening, complete-case completeness reporting, and visual data quality plots.

## 1a. Changelog

- **Date**: 2026-12-10
- **Summary**: Bumped analysis version to `1.1.7`; added `length(vars) > 0 &&` visibility guards on all optional HTML/plot outputs in `jamovi/dataquality.r.yaml`; aligned effective sample size (`eff_n`) across `notices`, `text`, `summary`, and `recommendations`; switched HTML card headings to `color: inherit` for dark-theme contrast; added `.sourcifyOption()` syntax-pane escaping and `.validatedThreshold()` backend guard in `R/dataquality.b.R`.
- **Date**: 2026-12-09
- **Summary**: Added native `qualitySummary` and `visualOverview` Table outputs to Section 3; synced with `jamovi/dataquality.r.yaml`.
- **Date**: 2026-08-29
- **Summary**: Comprehensive documentation suite created & verified against active schemas and backend implementation.

## 2. Options Reference (`.a.yaml`)

| Option | Type | Default | Description |
| :--- | :--- | :--- | :--- |
| `data` | `Data` | `NULL` |  |
| `vars` | `Variables` | `NULL` | Variables |
| `check_duplicates` | `Bool` | `FALSE` | Duplicate values |
| `check_missing` | `Bool` | `FALSE` | Missing value analysis |
| `row_level_duplicates` | `Bool` | `FALSE` | Duplicate rows |
| `plot_data_overview` | `Bool` | `FALSE` | Data overview plot |
| `plot_missing_patterns` | `Bool` | `FALSE` | Missing patterns plot |
| `plot_data_types` | `Bool` | `FALSE` | Data types plot |
| `missing_threshold_visual` | `Number` | `10` | Missing-data flag threshold (percent) |
| `showSummary` | `Bool` | `TRUE` | Plain-language summary |
| `showRecommendations` | `Bool` | `TRUE` | Action recommendations |
| `showExplanations` | `Bool` | `FALSE` | Educational explanations |

## 3. Results Definition (`.r.yaml`)

| Output ID | Type | Title | Description |
| :--- | :--- | :--- | :--- |
| `notices` | `Preformatted` | `Important Information` | Plain-text runtime warnings and notices |
| `todo` | `Html` | `` | Welcome guidance and early-return validation errors |
| `qualitySummary` | `Table` | `Variable Quality Summary` | Native per-variable summary table (type, N, missing, %missing, unique, %duplicates, constant, high cardinality, Tukey outliers, %outliers) |
| `visualOverview` | `Table` | `Visual Analysis Overview` | Native summary of variable/observation completeness when any visual plot option is enabled |
| `text` | `Html` | `Data Quality Summary` | Structured narrative output (critical warnings, missing analysis & Little's MCAR test, duplicate analysis, completeness, visual insights) |
| `summary` | `Html` | `Plain-Language Summary` | Copy-ready clinical summary and overall flag assessment |
| `recommendations` | `Html` | `Recommended Actions` | Actionable remediation guidance and disclosure of disabled checks |
| `explanations` | `Html` | `Understanding Quality Metrics` | Methodological definitions, caveats, and plot interpretation guide |
| `plotDataOverview` | `Image` | `Data Overview` | `visdat::vis_dat()` overview matrix (`requiresData: true`) |
| `plotMissingPatterns` | `Image` | `Missing Patterns` | `visdat::vis_miss()` missing-value pattern plot (`requiresData: true`) |
| `plotDataTypes` | `Image` | `Data Types` | `visdat::vis_guess()` cell-level type inference plot (`requiresData: true`, capped at 200,000 cells) |

## 4. Architecture & Data Flow Diagram

```mermaid
flowchart TD
  subgraph UI[jamovi UI / .u.yaml]
    U1[User Input & Variables]
    U2[Analysis Settings & Controls]
  end

  subgraph Opts[Options Schema / .a.yaml]
    O1[Options Parsing & Types]
    O2[Default Value Validation]
  end

  subgraph Backend[Backend Logic / R/dataquality.b.R]
    B1[Input Validation & Data Sanitization]
    B2[Statistical Computation Engine]
    B3[Result Objects Formatting]
  end

  subgraph Res[Results Schema / .r.yaml]
    R1[Summary & Statistics Tables]
    R2[Visual Plots & Graphics]
    R3[Clinical Interpretation & Notices]
  end

  U1 --> O1
  U2 --> O2
  O1 --> B1
  O2 --> B1
  B1 --> B2
  B2 --> B3
  B3 --> R1
  B3 --> R2
  B3 --> R3
```

## 5. Execution Sequence

```mermaid
sequenceDiagram
  autonumber
  actor User as Clinician / Analyst
  participant UI as jamovi Interface
  participant Backend as R Backend (dataqualityClass)
  participant Engine as Statistical Packages
  participant Results as Results View

  User->>UI: Selects variables and options
  UI->>Backend: Dispatches .run() with options payload
  Backend->>Backend: Validates observations & factor levels
  Backend->>Engine: Computes statistical models / visual layers
  Engine-->>Backend: Returns model estimates & graphics
  Backend->>Results: Populates tables, charts, and notices
  Results-->>User: Displays formatted tables & interactive plots
```

## 6. Change Impact & Safety Guidelines

- **Data Filtering**: Ensure observations with missing values are handled gracefully according to analysis options.
- **Formula Conflicts**: Use isolated environment calls or base formula methods when interacting with `ggstatsplot` or formula parsers.
- **Safe Syntax Generation**: Override `.sourcifyOption()` to reject undeclared option names and list values and escape character values (including `vars` column names) via `encodeString(..., quote = '"')` rather than `deparse()`.

