# Benford Analysis - Developer Documentation

## 1. Overview

- **Function**: `benford`
- **Title**: Benford Analysis
- **Module**: `ExplorationT`
- **Files**:
  - `jamovi/benford.u.yaml` - User Interface Definition
  - `jamovi/benford.a.yaml` - Options & Schema Definition
  - `jamovi/benford.r.yaml` - Results Layout & Tables
  - `R/benford.b.R` - Backend Implementation
- **Summary**: Tests whether the leading digits of a numeric variable follow Benford's Law, using the MAD conformity classification, a chi-square goodness-of-fit test and the Mantissa Arc Test. Intended as a screen for systematic recording artefacts such as rounding or preferred values.

## 1a. Changelog

- **Date**: 2026-08-29
- **Summary**: Comprehensive documentation suite created & verified against active schemas and backend implementation.

## 2. Options Reference (`.a.yaml`)

| Option | Type | Default | Description |
| :--- | :--- | :--- | :--- |
| `data` | `Data` | `NULL` |  |
| `var` | `Variable` | `NULL` | Variable |
| `digits` | `Integer` | `2` | Number of digits |

## 3. Results Definition (`.r.yaml`)

| Output ID | Type | Title | Description |
| :--- | :--- | :--- | :--- |
| `welcome` | `Html` | `Getting Started` |  |
| `notices` | `Preformatted` | `Important Information` |  |
| `explanation` | `Html` | `About Benford's Law in Clinical Data` |  |
| (native banners) | `jmvcore::Notice` | none | Stops (no rows, too few values, non-positive values) and data warnings; not declared in `.r.yaml` |
| `summary` | `Table` | `Analysis Summary` |  |
| `todo` | `Html` | `Guidelines` |  |
| `text` | `Preformatted` | `Detailed Analysis Results` |  |
| `text2` | `Preformatted` | `Leading-Digit Bin Membership` |  |
| `reportSentence` | `Html` | `Clinical Report` |  |
| `plot` | `Image` | `Digit Distribution Analysis` |  |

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

  subgraph Backend[Backend Logic / R/benford.b.R]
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
  participant Backend as R Backend (benfordClass)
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

- **Data Filtering & Non-Finite Values**: `NA`, `NaN`, `Inf`, and `-Inf` values are excluded before analysis (non-finite exclusions emit a WARNING notice); zero or negative values halt the analysis with an ERROR notice.
- **Base-10 Leading-Digit Engine**: Leading digits (`1..3`), MAD, Nigrini (2012) Table 7.1 closed upper-bound conformity, Pearson chi-square, Rayleigh Mantissa Arc Test, and scale-invariant second-order differences are computed directly in `R/benford.b.R`; `benford.analysis:::plot.Benford` is used only for rendering the diagnostic figure.
- **Safe Syntax Generation**: `.sourcifyOption()` uses `encodeString(value, quote = '"')` to escape column names containing spaces, quotes, or special symbols safely in `asSource()`.

