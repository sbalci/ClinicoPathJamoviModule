# Variable Tree - Developer Documentation

## 1. Overview

- **Function**: `vartree`
- **Title**: Variable Tree
- **Module**: `ExplorationT`
- **Files**:
  - `jamovi/vartree.u.yaml` - User Interface Definition
  - `jamovi/vartree.a.yaml` - Options & Schema Definition
  - `jamovi/vartree.r.yaml` - Results Layout & Tables
  - `R/vartree.b.R` - Backend Implementation
- **Summary**: Enhanced function for generating comprehensive tree summaries of variables. Supports current CRAN vtree package with advanced styling, statistical summaries, and interpretation features. Consolidates functionality from legacy versions with modern vtree capabilities.

## 1a. Changelog

- **Date**: 2026-12-13 (v1.2.0)
- **Summary**: Updated schema, statistics (`summarystat`, `cdigits`, `pctdigits`), `pattern && ptable` visibility, integer bounds (`min: 2` / `min: 100`), security `.sourcifyOption()` escaping, and Turkish i18n catalogs.

## 2. Options Reference (`.a.yaml`)

| Option | Type | Default | Description |
| :--- | :--- | :--- | :--- |
| `data` | `Data` | `NULL` |  |
| `vars` | `Variables` | `NULL` | Variables |
| `percvar` | `Variable` | `NULL` | Variable for percentage |
| `percvarLevel` | `Level` | `NULL` | Level |
| `summaryvar` | `Variable` | `NULL` | Continuous variable for summaries |
| `summarystat` | `List` | `meansd` | Summary statistic (`meansd` or `medianiqr`) |
| `cdigits` | `List` | `auto` | Summary decimal places (`auto`, `0`..`4`) |
| `summarylocation` | `List` | `leafonly` | Summary location |
| `style` | `List` | `default` | Visual style |
| `palette` | `List` | `default` | Color palette (`default` or `colorblind`) |
| `prunebelow` | `Variable` | `NULL` | Prune below |
| `pruneLevel1` | `Level` | `NULL` | Level 1 |
| `pruneLevel2` | `Level` | `NULL` | Level 2 |
| `follow` | `Variable` | `NULL` | Follow below |
| `followLevel1` | `Level` | `NULL` | Level 1 |
| `followLevel2` | `Level` | `NULL` | Level 2 |
| `excl` | `Bool` | `FALSE` | Missing-value exclusion (NA) |
| `vp` | `Bool` | `TRUE` | Valid percentages |
| `horizontal` | `Bool` | `FALSE` | Horizontal layout |
| `sline` | `Bool` | `TRUE` | Same-line labels |
| `varnames` | `Bool` | `FALSE` | Variable names |
| `nodelabel` | `Bool` | `TRUE` | Node labels |
| `pct` | `Bool` | `FALSE` | Percentages |
| `pctdigits` | `Integer` | `0` | Percentage decimals (`0`..`2`) |
| `showcount` | `Bool` | `TRUE` | Counts |
| `legend` | `Bool` | `FALSE` | Legend |
| `pattern` | `Bool` | `FALSE` | Pattern tree |
| `sequence` | `Bool` | `FALSE` | Sequence tree |
| `ptable` | `Bool` | `FALSE` | Pattern table |
| `mytitle` | `String` | `` | Root title |
| `useprunesmaller` | `Bool` | `FALSE` | Small-node pruning |
| `prunesmaller` | `Integer` | `5` (`min: 2`) | Prune counts < |
| `showInterpretation` | `Bool` | `FALSE` | Interpretation |
| `maxwidth` | `Integer` | `600` (`min: 100`) | Maximum width |

## 3. Results Definition (`.r.yaml`)

| Output ID | Type | Title | Description |
| :--- | :--- | :--- | :--- |
| `notices` | `Preformatted` | `Important Information` | Priority-sorted plain-text notices (`ERROR` to `INFO`) |
| `todo` | `Html` | `To Do` | Empty-state Quick Start Guide (`clearWith: [vars]`) |
| `text1` | `Html` | `Variable Tree` | Responsive SVG variable tree |
| `text2` | `Table` | `Pattern Table` | Native jamovi Table (`visible: (pattern && ptable)`) |
| `reportSentence` | `Preformatted` | `Copy-Ready Report Sentence` | Plain-text report sentence (`visible: (showInterpretation)`) |
| `interpretation` | `Html` | `Clinical Interpretation` | Clinical summary, interpretation, and glossary (`visible: (showInterpretation)`) |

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

  subgraph Backend[Backend Logic / R/vartree.b.R]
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
  participant Backend as R Backend (vartreeClass)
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
- **Safe Deparsing**: Use `deparse(val)` in syntax generation (`asSource()`) to escape column names with spaces or special symbols.

