# Summary of Categorical Variables - Feature Mapping Specification

## Feature-to-Code Mapping

- **Analysis Function**: `reportcat`
- **Module**: `ExplorationT` (production: `Exploration` / `ClinicoPath Descriptives`)

| Feature / Option | UI Binding | Backend Handler | Target Result Items |
| :--- | :--- | :--- | :--- |
| `data` | Active jamovi dataset (with optional `jmv-weights`) | `self$data`, `private$.computeWeights()` | All active panels |
| `vars` | `VariablesListBox` (`vars`) | `self$options$vars` (deduplicated) | `todo` (when empty), `text`, `text1`, `clinicalSummary`, `reportSentences`, `assumptions`, `dataWarnings` |

## Verification Checklist

- [x] `vars` in `jamovi/reportcat.a.yaml` binds to `VariablesListBox` (`vars`) in `jamovi/reportcat.u.yaml`.
- [x] Backend `R/reportcat.b.R` handles empty `vars`, fractional and integer `jmv-weights`, ordinal ordering, explicit `NA` / blank-string levels, and non-ASCII / HTML-special labels safely.
- [x] All 8 `Html` items in `jamovi/reportcat.r.yaml` are procedurally populated and visibility-managed in `R/reportcat.b.R`.
