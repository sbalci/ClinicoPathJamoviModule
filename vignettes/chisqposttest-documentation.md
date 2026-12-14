# Chi-Square Post-Hoc Tests - Developer Documentation

## 1. Overview

- **Function**: `chisqposttest`
- **Title**: Chi-Square Post-Hoc Tests
- **Module**: `ExplorationT`
- **Files**:
  - `jamovi/chisqposttest.u.yaml` - User Interface Definition
  - `jamovi/chisqposttest.a.yaml` - Options & Schema Definition
  - `jamovi/chisqposttest.r.yaml` - Results Layout & Tables
  - `R/chisqposttest.b.R` - Backend Implementation
- **Summary**: Performs Chi-Square test (or Fisher's exact omnibus test) and post-hoc pairwise comparisons with adjusted standardized residuals. Post-hoc pairwise comparisons are ONLY performed when the overall omnibus test is significant (p < α). This enforces proper statistical workflow and prevents data dredging. Selecting 'None' for post-hoc method DISABLES all pairwise testing. Validated against R `stats::chisq.test`, `stats::fisher.test`, `vcd::assocstats`, and Python `scipy.stats` (`tests/testthat/test-chisqposttest-validation.R`).

## 1a. Changelog

- **Date**: 2026-12-14
- **Summary**: Comprehensive documentation suite synchronized with active `.a.yaml`/`.u.yaml`/`.r.yaml` schemas (`seed`, `variable`/`df` post-hoc columns, `Cramér's V` labeling, aggregated frequency counts wording) and verified against validation, independent review, and release-profile checks.

## 2. Options Reference (`.a.yaml`)

| Option | Type | Default | Description |
| :--- | :--- | :--- | :--- |
| `data` | `Data` | `NULL` |  |
| `rows` | `Variable` | `NULL` | Rows |
| `cols` | `Variable` | `NULL` | Columns |
| `counts` | `Variable` | `NULL` | Counts (optional) |
| `posthoc` | `List` | `bonferroni` | Post-hoc method |
| `sig` | `Number` | `0.05` | Significance level |
| `excl` | `Bool` | `TRUE` | Exclude missing values (always applied) |
| `exp` | `Bool` | `FALSE` | Expected values |
| `plot` | `Bool` | `FALSE` | Residual plot |
| `showResiduals` | `Bool` | `FALSE` | Residuals analysis |
| `showEducational` | `Bool` | `FALSE` | Educational panels |
| `showDetailedTables` | `Bool` | `FALSE` | Detailed comparison tables |
| `residualsCriterion` | `List` | `bonferroni` | Residual significance criterion |
| `residualsCutoff` | `Number` | `2` | Residual significance cutoff |
| `phiCI` | `Bool` | `FALSE` | Bootstrap confidence intervals for the pairwise effect size (Phi/V) |
| `seed` | `Integer` | `42` | Random seed (bootstrap CIs and Fisher Monte Carlo fallback) |
| `testSelection` | `List` | `auto` | Statistical test selection (`auto`, `chisquare`, `fisher`) |
| `exportResults` | `Bool` | `FALSE` | Detailed results export |
| `showClinicalSummary` | `Bool` | `FALSE` | Clinical summary |
| `copyReadySentences` | `Bool` | `FALSE` | Report sentences |
| `showAssumptionsCheck` | `Bool` | `FALSE` | Assumptions check |
| `showGlossary` | `Bool` | `FALSE` | Statistical glossary |

## 3. Results Definition (`.r.yaml`)

| Output ID | Type | Title | Description |
| :--- | :--- | :--- | :--- |
| `todo` | `Html` | `To Do` |  |
| `notices` | `Preformatted` | `Important Information` |  |
| `chisqTable` | `Table` | `Chi-Square Test Results` |  |
| `assumptionsCheck` | `Html` | `Assumptions Validation` |  |
| `clinicalSummary` | `Html` | `Clinical Summary` |  |
| `educationalOverview` | `Html` | `Analysis Guide` |  |
| `weightedDataInfo` | `Html` | `Aggregated Frequency Counts Information` |  |
| `contingencyTable` | `Html` | `Contingency Table` |  |
| `residualsGuidance` | `Html` | `Residuals Interpretation Guidance` |  |
| `residualsAnalysis` | `Html` | `Adjusted Standardized Residuals` |  |
| `multipleTestingInfo` | `Html` | `Multiple Testing Information` |  |
| `posthocTable` | `Table` | `Pairwise Comparison Results` |  |
| `detailedComparisons` | `Html` | `Detailed Pairwise Comparison Tables` |  |
| `exportTable` | `Table` | `Exported Results` |  |
| `reportSentences` | `Html` | `Report-Ready Sentences` |  |
| `glossaryPanel` | `Html` | `Statistical Glossary` |  |
| `plot` | `Image` | `Adjusted Standardized Residuals` |  |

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

  subgraph Backend[Backend Logic / R/chisqposttest.b.R]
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
  participant Backend as R Backend (chisqposttestClass)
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

