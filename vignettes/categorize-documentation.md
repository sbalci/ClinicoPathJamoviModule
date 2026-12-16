# Categorize Continuous Variables - Developer Documentation

## 1. Overview

- **Function**: `categorize`
- **Title**: Categorize Continuous Variables
- **Module**: `ExplorationT`
- **Files**:
  - `jamovi/categorize.u.yaml` - User Interface Definition
  - `jamovi/categorize.a.yaml` - Options & Schema Definition
  - `jamovi/categorize.r.yaml` - Results Layout & Tables
  - `R/categorize.b.R` - Backend Implementation
- **Summary**: Converts a continuous numeric variable into an ordered set of categories using equal-width intervals, sample quantiles, hand-entered break points, mean +/- SD bands, a median split, or Fisher-Jenks natural breaks. Reports the break points and the resulting category frequencies, draws the distribution with the boundaries marked, and can add the categorised variable straight to the dataset.

## 1a. Changelog

- **Date**: 2026-08-29
- **Summary**: Comprehensive documentation suite created & verified against active schemas and backend implementation.

## 2. Options Reference (`.a.yaml`)

| Option | Type | Default | Description |
| :--- | :--- | :--- | :--- |
| `data` | `Data` | `NULL` |  |
| `var` | `Variable` | `NULL` | Variable to categorize |
| `method` | `List` | `quantile` | Binning method |
| `nbins` | `Integer` | `4` | Number of categories |
| `breaks` | `String` | `` | Custom break points |
| `sdmult` | `Number` | `1` | SD multiplier |
| `seed` | `Integer` | `20240101` | Random seed (large-N Jenks subsample) |
| `labels` | `List` | `auto` | Category labels |
| `customlabels` | `String` | `` | Custom label names |
| `newvarname` | `String` | `` | New variable name |
| `addtodata` | `Output` | `NULL` | Categorized variable |
| `excludeoutofrange` | `Bool` | `FALSE` | Out-of-range value exclusion |
| `includelowest` | `Bool` | `TRUE` | Extreme boundary inclusion |
| `rightclosed` | `Bool` | `TRUE` | Right-closed intervals |
| `ordered` | `Bool` | `TRUE` | Ordered factor |
| `excl` | `Bool` | `TRUE` | Missing-value exclusion |
| `showcode` | `Bool` | `TRUE` | R code |
| `showplot` | `Bool` | `TRUE` | Distribution plot |
| `showsummary` | `Bool` | `FALSE` | Report summary |

## 3. Results Definition (`.r.yaml`)

| Output ID | Type | Title | Description |
| :--- | :--- | :--- | :--- |
| `todo` | `Html` | `Instructions` |  |
| `notices` | `Html` | `Notes` |  |
| `summaryText` | `Html` | `Variable Summary` |  |
| `freqTable` | `Table` | `Category Frequencies` |  |
| `breakpointsTable` | `Table` | `Break Points` |  |
| `plot` | `Image` | `Distribution Plot` |  |
| `rcode` | `Html` | `R Code` |  |
| `reportSentence` | `Html` | `Report Summary` |  |
| `addtodata` | `Output` | `Categorized Variable` |  |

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

  subgraph Backend[Backend Logic / R/categorize.b.R]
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
  participant Backend as R Backend (categorizeClass)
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

- **Missing and Non-Finite Filtering**: Infinite observations (`Inf`/`-Inf`) are coerced to `NA` and reported; break points always use finite values while `excl` controls only the percentage denominator in `freqTable`.
- **Safe Reproducible R Generation**: Use `jmvcore::composeTerm()` for variable names and `dput()` for break/label literals in `.generateRCode()`, so names with spaces, quotes, backticks, backslashes, or `{braces}` stay valid R.
- **State and Rendering Contract**: Keep `plot$state` free of raw data rows (store only scalar break points and metadata), declare `requiresData: true`, keep `clearWith` synced with every option read in `.plot()`, and route all errors/warnings/info through `self$results$notices` without calling `setVisible(FALSE)` on errors.

