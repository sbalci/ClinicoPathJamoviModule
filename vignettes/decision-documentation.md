# Medical Decision - Developer Documentation

## 1. Overview

- **Function**: `decision`
- **Title**: Medical Decision
- **Module**: `meddecide`
- **Files**:
  - `jamovi/decision.u.yaml` - User Interface Definition
  - `jamovi/decision.a.yaml` - Options & Schema Definition
  - `jamovi/decision.r.yaml` - Results Layout & Tables
  - `R/decision.b.R` - Backend Implementation
- **Summary**: Function for Medical Decision Analysis. Sensitivity, Specificity, Positive Predictive Value, Negative Predictive Value.

## 1a. Changelog

- **Date**: 2026-12-30, meddecide 1.2.3
- **Summary**: `cohortRole`, `samplingDesign` and `thresholdSource` are menus (default `unspecified`). `modelVersion`, `referenceDescription` and `targetDefinition` removed. All tables have titles.

- **Date**: 2026-11-07, meddecide 1.1.3
- **Summary**: Prevented 32-bit integer overflow in the phi determinant (`as.numeric(TP) * as.numeric(TN) - as.numeric(FP) * as.numeric(FN)`). Added a `"truncated"` table note on `comparatorCases` when discordant cases exceed `maxCasesShow`. Synchronized options and results tables with `jamovi/decision.a.yaml` and `jamovi/decision.r.yaml` (`referenceType`, `referenceDescription`, `targetDefinition`, `excludeIndeterminate`, `faganPalette`, `showValidationContext`, `cohortRole`, `samplingDesign`, `thresholdSource`, `modelVersion`, `analysisUnit`, and the `levelMapping`, `referenceDefinition`, `comparator*`, and `validationContext` outputs).

- **Date**: 2026-08-29
- **Summary**: Comprehensive documentation suite created & verified against active schemas and backend implementation.
- **Date**: 2026-09-26
- **Summary**: Option and output titles re-synced with the schema after the 2026-09-25/26 review (`/check-function decision --profile release`).

## 2. Options Reference (`.a.yaml`)

| Option | Type | Default | Description |
| :--- | :--- | :--- | :--- |
| `data` | `Data` | `NULL` |  |
| `referenceType` | `List` | `legacy` | Reference interpretation (`legacy`, `disease`, `consensus`, `method`) |
| `gold` | `Variable` | `NULL` | Gold Standard (Reference) |
| `goldPositive` | `Level` | `NULL` | Disease present level |
| `newtest` | `Variable` | `NULL` | Test Under Evaluation |
| `testPositive` | `Level` | `NULL` | Test positive level |
| `goldNegative` | `Level` | `NULL` | Disease absent level |
| `testNegative` | `Level` | `NULL` | Test negative level |
| `excludeIndeterminate` | `Bool` | `FALSE` | Exclude other observed levels |
| `pp` | `Bool` | `FALSE` | Known population prevalence |
| `pprob` | `Number` | `0.3` | Disease prevalence (between 0 and 1) |
| `od` | `Bool` | `FALSE` | Raw data tables |
| `fnote` | `Bool` | `FALSE` | Explanatory footnotes |
| `ci` | `Bool` | `FALSE` | 95 percent confidence intervals |
| `fagan` | `Bool` | `FALSE` | Fagan nomogram plot |
| `faganPalette` | `List` | `default` | Fagan nomogram palette |
| `showNaturalLanguage` | `Bool` | `FALSE` | Clinical summary |
| `showClinicalInterpretation` | `Bool` | `FALSE` | Clinical interpretation guide |
| `showReportTemplate` | `Bool` | `FALSE` | Copy-ready results paragraph |
| `showAboutAnalysis` | `Bool` | `FALSE` | About this analysis |
| `showMisclassified` | `Bool` | `FALSE` | Misclassified cases analysis |
| `maxCasesShow` | `Integer` | `50` | Maximum cases to display |
| `saveClassifications` | `Output` | `NULL` | Save classifications to data |
| `showValidationContext` | `Bool` | `FALSE` | Validation context table |
| `cohortRole` | `List` | `unspecified` | Cohort role |
| `samplingDesign` | `List` | `unspecified` | Sampling design |
| `thresholdSource` | `List` | `unspecified` | Threshold source |
| `analysisUnit` | `String` | `` | Unit of observation |

## 3. Results Definition (`.r.yaml`)

| Output ID | Type | Title | Description |
| :--- | :--- | :--- | :--- |
| `welcome` | `Html` | `Getting Started` |  |
| `notices` | `Html` | `Important Information` |  |
| `rawContingency` | `Table` | `Analysed Contingency Table` |  |
| `rawCounts` | `Table` | `Analysed Combination Counts` |  |
| `cTable` | `Table` | `2x2 Table` |  |
| `nTable` | `Table` | `n` |  |
| `ratioTable` | `Table` | `` |  |
| `missingDataSummary` | `Html` | `Data Quality Summary` |  |
| `epirTable_ratio` | `Table` | `Sensitivity, Specificity and Predictive Values with 95% CI` |  |
| `epirTable_number` | `Table` | `` |  |
| `plot1` | `Image` | `Fagan nomogram` |  |
| `naturalLanguageSummary` | `Html` | `Clinical Summary` |  |
| `clinicalInterpretation` | `Html` | `Clinical Interpretation Guide` |  |
| `reportTemplate` | `Html` | `Copy-Ready Results Paragraph` |  |
| `aboutAnalysis` | `Html` | `About This Analysis` |  |
| `misclassifiedHeading` | `Html` | `Misclassified Cases Analysis` |  |
| `confusionMatrixSummary` | `Table` | `Confusion Matrix Summary` |  |
| `falsePositiveTable` | `Table` | `False Positive Cases (Test+ but Disease-)` |  |
| `falseNegativeTable` | `Table` | `False Negative Cases (Test- but Disease+)` |  |
| `misclassificationInterpretation` | `Html` | `Interpretation of Misclassified Cases` |  |
| `saveClassifications` | `Output` | `Classification Groups` |  |
| `levelMapping` | `Table` | `Selected Levels and Exclusions` |  |
| `referenceDefinition` | `Table` | `Reference and target` |  |
| `comparatorCounts` | `Table` | `Binary comparator counts` |  |
| `comparatorPopulation` | `Table` | `Comparison populations` |  |
| `comparatorMetrics` | `Table` | `Agreement with comparator` |  |
| `comparatorReport` | `Html` | `Comparator interpretation` |  |
| `comparatorCases` | `Table` | `Discordant cases` |  |
| `validationContext` | `Table` | `Validation context` |  |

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

  subgraph Backend[Backend Logic / R/decision.b.R]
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
  participant Backend as R Backend (decisionClass)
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

