# Multi-Variable Visual Quality - Feature Mapping Specification

## Feature-to-Code Mapping

- **Analysis Function**: `dataquality`
- **Module**: `ExplorationT`

| Feature / Option | UI Binding | Backend Handler | Target Result Item |
| :--- | :--- | :--- | :--- |
| `data` | Implicit dataset input | `self$data` | All outputs (`qualitySummary`, `visualOverview`, `text`, `summary`, `recommendations`, `plot*`) |
| `vars` | `VariablesListBox` (`vars`) | `self$options$vars` | `qualitySummary`, `visualOverview`, `text`, `summary`, `recommendations`, `plotDataOverview`, `plotMissingPatterns`, `plotDataTypes` |
| `check_duplicates` | `CheckBox` (`check_duplicates`) | `self$options$check_duplicates` | `text`, `summary`, `recommendations` |
| `row_level_duplicates` | `CheckBox` (`row_level_duplicates`, enabled when `check_duplicates`) | `self$options$row_level_duplicates` | `text`, `summary`, `recommendations` |
| `check_missing` | `CheckBox` (`check_missing`) | `self$options$check_missing` | `text` (per-variable missing, case-level summary, Little's MCAR), `summary`, `recommendations` |
| `missing_threshold_visual` | `TextBox` (`missing_threshold_visual`) | `self$options$missing_threshold_visual` | `text`, `summary`, `recommendations`, `plotMissingPatterns` |
| `plot_data_overview` | `CheckBox` (`plot_data_overview`) | `self$options$plot_data_overview` | `visualOverview`, `text`, `explanations`, `plotDataOverview` |
| `plot_missing_patterns` | `CheckBox` (`plot_missing_patterns`) | `self$options$plot_missing_patterns` | `visualOverview`, `text`, `explanations`, `plotMissingPatterns` |
| `plot_data_types` | `CheckBox` (`plot_data_types`) | `self$options$plot_data_types` | `visualOverview`, `text`, `explanations`, `plotDataTypes` |
| `showSummary` | `CheckBox` (`showSummary`) | `self$options$showSummary` | `summary` |
| `showRecommendations` | `CheckBox` (`showRecommendations`) | `self$options$showRecommendations` | `recommendations` |
| `showExplanations` | `CheckBox` (`showExplanations`) | `self$options$showExplanations` | `explanations` |

## Verification Checklist

- [x] All options defined in `.a.yaml` have matching UI bindings in `.u.yaml`.
- [x] Backend `R/dataquality.b.R` references all declared options safely.
- [x] Results definitions in `.r.yaml` correspond to populated output containers.

