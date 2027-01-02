# Cross Tables - Feature Mapping Specification

## Feature-to-Code Mapping

- **Analysis Function**: `crosstable`
- **Module**: `Exploration` (shipped)

| Feature / Option | UI Binding (`.u.yaml`) | Backend Handler (`R/crosstable.b.R`) | Target Result Item(s) (`.r.yaml`) |
| :--- | :--- | :--- | :--- |
| `data` | Active dataset | `self$data` via `.labelData()` | All populated items |
| `vars` | `VariablesListBox` (`vars`) | `self$options$vars` | `tablestyle1..4`, `smdTable`, `summary`, `notices`, `notes` |
| `group` | `VariablesListBox` (`group`) | `self$options$group` | `subtitle`, `tablestyle1..4`, `smdTable`, `summary`, `notices`, `notes` |
| `sty` | `ComboBox` (`sty`, default `gtsummary`) | `self$options$sty` | `tablestyle1` (`arsenal`), `tablestyle2` + `todo2` (`finalfit`), `tablestyle3` (`gtsummary`), `tablestyle4` (`nejm`/`lancet`/`hmisc`) |
| `excl` | `CheckBox` (`excl`, default `false`) | `self$options$excl` | All tables, `smdTable`, `summary`, `notices`/`notes` |
| `cont` | `ComboBox` (`cont`, default `mean`) | `self$options$cont` | `tablestyle1..3`, `summary`, native warning banners, `notes` |
| `pcat` | `ComboBox` (`pcat`, default `chisq`) | `self$options$pcat` | `tablestyle1..3`, `summary`, native warning banners, `notes` |
| `p_adjust` | `ComboBox` (`p_adjust`, default `none`) | `self$options$p_adjust` | `tablestyle3`, `qvalueExplanation`, `testInformation`, `summary`, `notes` |
| `showSMD` | `CheckBox` (`showSMD`, default `false`) | `self$options$showSMD` | `smdTable` |
| `showSummary` | `CheckBox` (`showSummary`, default `false`) | `self$options$showSummary` | `summary` |
| `trendTest` | `CheckBox` (`trendTest`, default `false`) | `self$options$trendTest` | `trendTable` |

## Verification Checklist

- [x] All 9 user options defined in `jamovi/crosstable.a.yaml` have matching UI bindings in `jamovi/crosstable.u.yaml`.
- [x] All checkbox options (`excl`, `showSMD`, `showSummary`) default to `false`.
- [x] Backend `R/crosstable.b.R` consumes every declared option and produces measurable differential output changes.
- [x] All 15 results items defined in `jamovi/crosstable.r.yaml` have active population and clearing paths.
- [x] `weightsSupport: none` declared in `jamovi/crosstable.a.yaml` with runtime warning on attached `jmv-weights`.
