# The Complete Guide to Writing `.a.yaml` Files for jamovi Development

This is the definitive, comprehensive guide to writing `.a.yaml` files for developing jamovi modules. These files are the backbone of a jamovi analysis, defining the user interface parameters, data requirements, and analysis options for your R functions.

## Table of Contents

1. [Introduction: The Role of `.a.yaml`](#1-introduction-the-role-of-ayaml)
2. [File Structure and Basic Components](#2-file-structure-and-basic-components)
3. [Essential Top-Level Properties](#3-essential-top-level-properties)
4. [The `options` Section: Complete Reference](#4-the-options-section-complete-reference)
5. [Option Types: Detailed Coverage](#5-option-types-detailed-coverage)
6. [Advanced Features and Patterns](#6-advanced-features-and-patterns)
7. [Clinical and Scientific Use Cases](#7-clinical-and-scientific-use-cases)
8. [Best Practices and Design Patterns](#8-best-practices-and-design-patterns)
9. [Debugging and Troubleshooting](#9-debugging-and-troubleshooting)
10. [Complete Examples](#10-complete-examples)

---

## 1. Introduction: The Role of `.a.yaml`

The `.a.yaml` file is a YAML configuration file that specifies the **analysis definition** for a jamovi module. It serves as the bridge between the user interface in jamovi and your R implementation, defining:

- **User Interface Elements**: All the controls, dropdowns, checkboxes, and input fields users will interact with
- **Data Requirements**: What types of variables can be selected and how they're validated
- **Parameter Specifications**: Default values, ranges, and constraints for analysis options
- **Menu Organization**: Where your analysis appears in jamovi's menu system

### The jamovi Module Architecture

Each analysis in a jamovi module consists of four coordinated files:

- **`.a.yaml`** - Analysis definition (parameters and UI elements)
- **`.r.yaml`** - Results definition (output structure)
- **`.u.yaml`** - User interface layout (visual arrangement)
- **`.b.R`** - Backend implementation (R code)

The `.a.yaml` file is compiled into a `.h.R` header file that provides the base class for your analysis.

---

## 2. File Structure and Basic Components

Every `.a.yaml` file follows a consistent structure:

```yaml
---
name: analysisname
title: Human Readable Analysis Title
menuGroup: MainMenuGroup
menuSubgroup: SubMenuGroup  
menuSubtitle: Optional Subtitle
version: '0.0.3'
jas: '1.2'

description:
    main: |
        Description for users in jamovi
    R:
        dontrun: true
        usage: |
            # R usage examples

options:
    - name: data
      type: Data
    
    - name: option1
      title: Option title
      type: OptionType
      # ... option-specific properties
    
    # ... more options
...
```

---

## 3. Essential Top-Level Properties

### Core Identification Properties

#### `name` (Required)

- **Type**: String (single word, no spaces)
- **Purpose**: Unique identifier for the analysis within the module
- **Rules**: Must match the corresponding `.r.yaml`, `.u.yaml`, and `.b.R` filenames
- **Example**: `name: advancedsurvival`

#### `title` (Required)

- **Type**: String
- **Purpose**: Human-readable title displayed in jamovi menus and results
- **Guidelines**: Should be descriptive but concise (<=50 characters)
- **Example**: `title: Advanced Survival Analysis with Cox Regression`

### Menu Organization Properties

#### `menuGroup` (Required)

- **Type**: String
- **Purpose**: Main menu category where analysis appears
- **Common Values**:
  - `SurvivalD` - Survival analysis
  - `ExplorationD` - Exploratory data analysis  
  - `RegressionD` - Regression methods
  - `DiagnosticsD` - Diagnostic tests
  - `meddecideD` - Medical decision analysis
- **Example**: `menuGroup: SurvivalD`

#### `menuSubgroup` (Optional)

- **Type**: String
- **Purpose**: Subcategory within the main menu group
- **Example**: `menuSubgroup: Advanced Methods`

#### `menuSubtitle` (Optional)

- **Type**: String
- **Purpose**: Additional descriptive text in menu
- **Example**: `menuSubtitle: Cox Regression with Extensions`

### Version and Specification Properties

#### `version` (Required)

- **Type**: String (quoted)
- **Purpose**: Analysis version for tracking changes
- **Format**: Semantic versioning (major.minor.patch)
- **Example**: `version: '0.0.3'`

#### `jas` (Required)

- **Type**: String (quoted)
- **Purpose**: jamovi Analysis Specification version
- **Current Standard**: `'1.2'`
- **Example**: `jas: '1.2'`

#### `weightsSupport` (Optional; upstream tutorial 02b)

Header key controlling how jamovi's row-weights feature reaches the analysis
(<https://dev.jamovi.org/tutorial/tuts0202b-weighted-data>). Values: `auto` (default when
omitted: rows are replicated by their integer weights before `.run()`, non-integer weights are
rounded, so `nrow(self$data)` is the sum of weights), `full` (no expansion, fractional weights
passed through), `integerOnly` (no expansion, fractional weights rounded with a warning) and
`none` (runs unweighted, the user sees a strong warning). For `full`/`integerOnly` read
`attr(self$data, 'jmv-weights')` (numeric vector or `NULL`) and
`attr(self$data, 'jmv-weights-name')`. jamovi prepends its own weights Notice; define a result
element named `.weights` to replace or suppress it. The page states no minimum jamovi version.
**No ClinicoPath analysis sets `weightsSupport` (0 of the `.a.yaml` files, 2026-10-08)**, so
every analysis gets `auto`: counts and N in our tables are weighted counts when a user weights
the dataset. Whether any analysis should opt in is a per-analysis decision, not a bulk edit.

#### Minimum jamovi version (not an `.a.yaml` key)

The minimum app version is set once per module by `minApp:` in `jamovi/0000.yaml`, not per analysis. For the [`File`](#file-jamovi-283) option and [`Text`](jamovi_r_yaml_guide.md#text-jamovi-283) results the official docs say to declare `minApp: 28.4.0` for `File` and `minApp: 28.11.0` for `Text`, and [`Color`](#color-input-type) options need 28.14.0 (docs checked 2026-12-01; `Text` was first documented as 28.3.0, then bumped upstream in commit `7145eb8`; `File` was bumped from 28.3.0 to 28.4.0 in `bde820a`) so jamovi prevents installation on older versions; the compiler does not enforce it. Raising it locks every older jamovi user out of the whole module, so it is a deliberate release decision: see [Version Gating: minApp](jamovi_module_patterns_guide.md#version-gating-minapp).

### Documentation Properties

#### `description` (Recommended)

- **Type**: Object with `main` and `R` properties
- **Purpose**: Provides detailed documentation for users and developers

```yaml
description:
    main: |
        Comprehensive description of what this analysis does,
        its intended use cases, and key features. This text
        appears in jamovi help and documentation.
    R:
        dontrun: true
        usage: |
            # Example R code showing how to use this analysis
            result <- myanalysis(
                data = mydata,
                outcome = "survival_time",
                event = "event_occurred"
            )
```

---

## 4. The `options` Section: Complete Reference

The `options` section is the heart of the `.a.yaml` file. It defines every user interface element and analysis parameter.

### Basic Structure

```yaml
options:
    - name: data          # Data option (always required)
      type: Data
      
    - name: parameter1    # First analysis parameter
      title: First parameter
      type: OptionType
      # ... type-specific properties
      
    - name: parameter2    # Second analysis parameter  
      title: Second parameter
      type: AnotherType
      # ... more properties
```

### Universal Option Properties

These properties can be used with any option type, except that not every type accepts `default` (see below):

#### `name` (Required)

- **Type**: String
- **Purpose**: Internal identifier used in R code to access the option value
- **Rules**: Must be a valid R **and JavaScript** identifier — camelCase or snake_case, starts with a letter, **no dots** (`.`). Although `test.value` is valid in R, a dot breaks JavaScript `ui.<name>` access in `.events.js` (forcing bracket workarounds) and cannot be used in `.u.yaml` `enable:` binding expressions (2026-09-16 jjstatsplot [LOW]: `jjhistostats`; `tools/release_gate.py` `check_dotted_options`). Map camelCase option names to dotted R package argument names at the call site inside `.b.R`.
- **Example**: `name: survivalTime`

`tools/release_gate.py` blocks dotted option names in shipped analyses; D/P/T analyses are
reported as promotion debt. Renaming a shipped option can reset its saved value in existing
`.omv` files, so document the compatibility effect when making the change. Map `testValue` to
the third-party `test.value` argument inside `.b.R`, leaving dotted names out of the schema.

#### `title` (Recommended)

- **Type**: String  
- **Purpose**: Label displayed to users in the jamovi interface whenever `.u.yaml` omits an explicit `label:`
- **Guidelines**:
  - Use **sentence case** for individual control options (`Bool`, `Number`, `Integer`, `String`, `List`, and `List` choice titles) — e.g. `title: Point transparency`, not `Point Transparency` (2026-12-05 jjstatsplot [LOW]: ~90 controls stayed Title Case because `.u.yaml` inherited `.a.yaml` `title:`; enforced by `check_control_sentencecase`). Reserve Title Case for `Variable`/`Variables` target-box headings and `CollapseBox` headings.
  - Omit R package and ggplot helper names (`(ggpubr)`, `Default (theme_minimal)` → `Publication plot`, `Default (minimal)`; `"ggstatsplot theme"` is the one named visual-style exception) and keep eponym diacritics (`Cramér's V`, literal UTF-8 in YAML; enforced by `check_label_notation`).
- **Example**: `title: Confidence level` (control) / `title: Survival Time` (variable box)

#### `description` (Optional)

- **Type**: String or Object
- **Purpose**: Provides help text and documentation

```yaml
description:
    ui: >
        Help text shown in jamovi interface tooltips.
    R: >
        Technical description for R developers.
    jamovi: >
        Additional jamovi-specific guidance.
```

#### `default` (Optional)

- **Type**: Varies by option type
- **Purpose**: Default value when analysis is first loaded
- **Example**: `default: true` (for Bool), `default: 0.05` (for Number)
- **Not every type takes one**: `Level` and `File` have no `default:` property, and the compiler rejects one. A `Level` is therefore always a required argument of the generated R wrapper; a `File` gets `= NULL` in the wrapper automatically; in `.b.R` an unset File option reads `NULL` (`list()` when `multiple: true`). See [`File`](#file-jamovi-283).

---

## 5. Option Types: Detailed Coverage

### Core Data Types

#### `Data`

The dataset option - required for every analysis.

```yaml
- name: data
  type: Data
  description:
      R: The data as a data frame.
```

**Properties**:

- No additional properties needed
- Always required as first option
- Provides access to the dataset in R code

#### `Variable`

Single variable selection from the dataset.

```yaml
- name: outcomeVar
  title: Outcome Variable
  type: Variable
  suggested: [continuous]
  permitted: [numeric]
  default: NULL
  description:
      ui: Select the primary outcome variable for analysis.
      R: Variable containing outcome measurements.
```

**Properties**:

- `suggested: [continuous, ordinal, nominal]` - Measure types the option is meant for (`continuous`, `ordinal`, `nominal`, `id`); a hint only, other types can still be assigned
- `permitted: [numeric, factor]` - Data types accepted (`numeric`, `factor`, `id`); defaults to `[numeric, factor]`
- `rejectInf` - errors on infinite values; the default is `false` (upstream `5205396`, 2026-12-23) (an earlier copy of the page said `true`)
- `default: NULL` - Use NULL for optional variables

#### `Variables`

Multiple variable selection from the dataset.

```yaml
- name: covariates
  title: Covariate Variables
  type: Variables
  suggested: [continuous, ordinal, nominal]
  permitted: [numeric, factor]
  description:
      ui: Select variables to include as covariates.
      R: Vector of covariate variable names.
```

**Properties**:

- Same `suggested` and `permitted` as Variable
- Returns vector of variable names in R; with nothing assigned it is `NULL` (upstream 2026-12-23), so test `length(self$options$covariates) == 0` rather than `character(0)`
- Users can select multiple variables

#### `Group` (option) and `Array` with `template`

A `Group` *option* combines several values into one option (each is an `elements:` entry with its own `name` and `type`); it does **not** arrange controls in the UI (use `Label`, `LayoutBox` or `CollapseBox` for that) and the old `items:` property is gone. It is mostly the `template` of an `Array` option; in R each item is a named list (`for (c in self$options$contrasts) c$type`). Example and details: vendored `development-documentations-dev.jamovi.org-master/api_option-group.md`; jmv example: `jamovi/anovarm.a.yaml`. Do not confuse it with the results `Group` in `.r.yaml`, which does take `items:`.

#### `Level`

Specific level selection from a factor variable.

```yaml
- name: eventLevel
  title: Event level
  type: Level
  variable: (event)  # References another Variable option
  description:
      ui: Select which level indicates event occurrence.
      R: Character string of the selected level.
```

**Properties**:

- `variable: (variableName)` - Must reference another Variable option
- Dynamically populated based on selected variable's levels

### Numeric Input Types

#### `Number`

Numeric input with decimal precision.

```yaml
- name: significanceLevel
  title: Significance level
  type: Number
  default: 0.05
  min: 0.001
  max: 0.10
  description:
      ui: Alpha level for statistical tests (0.001 to 0.10).
      R: Numeric value for significance threshold.
```

**Properties**:

- `min: value` - Minimum allowed value
- `max: value` - Maximum allowed value  
- `default: value` - Default numeric value

#### `Integer`

Whole number input only.

```yaml
- name: bootstrapReps
  title: Bootstrap repetitions
  type: Integer
  default: 1000
  min: 100
  max: 10000
  description:
      ui: Number of bootstrap replications (100-10000).
      R: Integer number of bootstrap samples.
```

**Properties**:

- Same as Number but restricts to integers
- Useful for counts, repetitions, sample sizes

### Text Input Types

#### `String`

Short text input field.

```yaml
- name: analysisTitle
  title: Analysis title
  type: String
  default: ""
  description:
      ui: Custom title for analysis output.
      R: Character string for plot/table titles.
```

**Properties**:

- `default: ""` - Usually empty string
- Best for short labels, titles, custom text
- Not for a file the analysis reads: use [`File`](#file-jamovi-283)
- Not for the name of a column: see below

**A column is a `Variable`, never a typed name.** "First reader column name" as a `String` fails on a typo or a
different capital letter (2026-12-29 OncoPath [MEDIUM], five options). Use `type: Variable` with `default: null`, in a
`TargetLayoutBox` whose list has `maxItemCount: 1`. A column that already sits in another box can be chosen again
when the `VariableSupplier` has `persistentItems: true`. Keep the backend check that the column is one of the
selected readers.

**Changing a published `String` to `Variable` breaks saved files unless you map the old value.** An analysis saved
earlier holds `""` for a box that was never filled, and jmvcore rejects `""` as an unknown column. Turn it into `NULL`
before the options are checked:

```r
public = list(initialize = function(options, ...) {
    for (name in c("readerPair1", "readerPair2")) {
        option <- options$option(name)
        if (identical(option$value, "")) { option$value <- NULL; options$.addOption(option) }
    }
    super$initialize(options = options, ...)
})
```

Test it with the old value (`readerPair1 = ""`), and open a file saved by the released version in jamovi.

### Boolean Types

#### `Bool`

Checkbox for true/false options.

```yaml
- name: includeConfidenceIntervals
  title: Include 95% confidence intervals
  type: Bool
  default: true
  description:
      ui: Calculate and display confidence intervals.
      R: Logical value controlling CI calculation.
```

**Properties**:

- `default: true` or `default: false`
- Creates checkbox in interface
- Returns logical value in R

### Selection Types

#### `List`

Single selection from predefined options.

```yaml
- name: survivalMethod
  title: Survival analysis method
  type: List
  options:
    - name: kaplan_meier
      title: Kaplan-Meier estimator
    - name: cox_ph
      title: Cox proportional hazards
    - name: parametric
      title: Parametric survival models
    - name: competing_risks
      title: Competing risks analysis
  default: kaplan_meier
  description:
      ui: Choose the primary survival analysis method.
      R: Character string indicating selected method.
```

**Properties**:

- `options:` - List of available choices
  - `name:` - Internal value passed to R
  - `title:` - Display text shown to user
- `default:` - Must match one of the option names

**Rules for the titles** (2026-12-29 jjstatsplot [MEDIUM]):

- A title is a choice in words. `bonferroni`, `everything`, `parametric` and `none` are arguments of an R function; write
  "Bonferroni", "All comparisons", "Parametric (Welch's t-test)", "No correction". `check_raw_choices` (**FAIL**).
- Two choices that give the same result say so: "Robust (same chi-squared test)", "False discovery rate (same as
  Benjamini-Hochberg)".
- No divider lines. `title: "--- Prism ---"` is an ordinary entry that a user can select, and the code then receives
  its `name:`. `check_divider_choices` (**FAIL**).
- Change a `title:` freely, a `name:` never: saved files and R scripts hold the name. To **remove** an entry, map the
  old name to a current one in the options class before the check, or old files stop with an error. The public
  `initialize = function(...)` of `raincloud.b.R` is the worked example.
- When a checkbox and a "None" entry switch the same thing, keep one. Hide the option that lost
  (`hidden: true`) instead of deleting it, so old scripts still run.
- The same holds for an option that another one replaced or that no longer changes anything: `hidden: true`, and no
  control in the `.u.yaml`. `check_dead_controls` (**FAIL**).
- No "Decimal places" option for tables. The user sets that in jamovi.

#### `NMXList`

Multiple selection list (Non-Mutual eXclusive).

```yaml
- name: summaryStatistics
  title: Summary statistics to include
  type: NMXList
  options:
    - name: mean_sd
      title: Mean (SD)
    - name: median_iqr  
      title: Median (IQR)
    - name: min_max
      title: Min, max
    - name: n_missing
      title: N, missing
  default: [mean_sd, median_iqr]
  description:
      ui: Select which summary statistics to calculate.
      R: Character vector of selected statistic types.
```

**Properties**:

- Same structure as List but allows multiple selections
- `default:` - Array of selected option names
- Returns character vector in R

### Output Types

#### `Output`

Creates new columns in the dataset.

```yaml
- name: calculatedRisk
  title: Add risk score to data
  type: Output
  description:
      ui: Create new variable with calculated risk scores.
      R: Column name for output variable.
```

**Properties**:

- No additional properties needed
- User specifies name for new variable
- Analysis can write results to this column

### File Input Types

#### `File` (jamovi 28.3+)

The user picks a file (a lexicon, stimulus list or reference table) that the analysis reads alongside the dataset. This is jamovi's sanctioned way for analyses to consume files. It replaces String options holding a path, which do not work on jamovi cloud and relied on deprecated Electron features (legacy in-repo example: `trainingFile` in `jamovi/ihcpredict.a.yaml`). (jamovi 28.4+ per the current docs; module-wide `minApp: 28.4.0` - see [jamovi 28.3 Features](jamovi_module_patterns_guide.md#jamovi-283-features-file-text-vector-images).)

```yaml
- name: lexicon
  title: Lexicon
  type: File
  extensions:
    - csv
    - txt
```

**Properties**:

- `name`, `title`, `hidden`, `description` - as for other options
- `extensions` - array of extensions **without the dot** (at least one, unique). It only filters the file browser
- `multiple` - `true` lets the user pick several files
- **No `default:`** - the schema has no default property, so writing one is a compiler error

**Generated code**: the R wrapper gives a File option `= NULL` automatically (as it gives Action `= FALSE`), and the header builds `jmvcore::OptionFile$new("lexicon", lexicon, extensions=list("csv","txt"))`, adding `multiple=TRUE` when set.

**Value in R** (`self$options$lexicon`):

| Option | Unset | Set |
| --- | --- | --- |
| single file | `NULL` | `list(path = , filename = )` |
| `multiple: true` | `list()` | a list of `list(path = , filename = )` entries |

`path` is a copy of the file in the session temp directory; `filename` is the user's original file name.

- From plain R (tests, the wrapper) pass a path string (a character vector for `multiple: true`) or `list(path = , filename = )`.
- A path that does not exist is rejected at option check, before `.run()`: `The file '<filename>' needs to be re-selected`. The same message appears when an `.omv` is reopened without the file.
- When the analysis is saved, the file is stored inside the `.omv`.
- Syntax mode / `asSource()` emits only the bare filename (`lexicon = "x.csv"`), never the session path; unset emits `lexicon = NULL`.

**Backend rules** (the file is untrusted input):

- `extensions` is not enforced in R: a `.xlsx` passed to a `[csv, txt]` option is accepted. Validate format, columns and size in `.b.R`.
- Never `source()`, `eval()`, `parse()`, `readRDS()` or `load()` the file; prefer plain-text readers.
- `filename` is user-controlled text: escape it before it goes into Html, and markdown-escape it before it goes into a Text result (helper: [Text Content Population](jamovi_b_R_guide.md#text-content-population-jamovi-283)).

Read pattern: [Reading a `File` Option](jamovi_b_R_guide.md#reading-a-file-option-jamovi-283). UI control: [`FileSelector`](jamovi_u_yaml_guide.md#fileselector). Tests under CRAN jmvcore: [Testing Under CRAN jmvcore](jamovi_module_patterns_guide.md#testing-under-cran-jmvcore).

### Color Input Type

#### `Color` (jamovi 28.14+; compile with jmvtools 28.17+)

Documented upstream 2026-11-10 (`api/option-color`, vendored as `development-documentations-dev.jamovi.org-master/api_option-color.md`). The user picks a colour for the analysis to use, such as a plot fill. The UI control is a `ColorPicker` (swatch plus hex box); the compiler adds it to `.u.yaml` automatically, as for `File`. Module-wide `minApp: 28.14.0` is needed; older jmvtools reject `Color` as an unknown option type. Not adopted in this repo: existing colour choices are `List` palettes.

```yaml
- name: fill
  type: Color
  title: Fill colour
  default: '#3e6da9'    # six-digit #rrggbb, quoted (a bare # starts a YAML comment); omitted default is '#000000'
```

- Properties: `name`, `type`, `title`, `default`, `hidden`, `description`. The compiler schema pins `default` to `^#[0-9a-fA-F]{6}$`.
- R side: `self$options$fill` is a lowercase `#rrggbb` string, passable straight to `fill =`/`col =`. Called from R, `'steelblue'`, `'#rgb'` and codes without `#` are also accepted and normalised; transparency (alpha) is rejected.
- The analysis reruns only once the user stops dragging the picker. In a plot, still list the option in `clearWith` of the Image.

---

## 6. Advanced Features and Patterns

### Conditional Logic and Dependencies

Options can be made conditional based on other option values (implemented in `.u.yaml`):

```yaml
# Base option
- name: performBootstrap
  title: Bootstrap validation
  type: Bool
  default: false

# Dependent option (visibility controlled in .u.yaml)  
- name: bootstrapReps
  title: Bootstrap repetitions
  type: Integer
  default: 1000
  min: 100
  max: 5000
```

### Complex Data Structures

#### Hierarchical Options

For complex analyses with multiple levels:

```yaml
- name: analysisType
  title: Analysis complexity
  type: List
  options:
    - name: basic
      title: Basic analysis
    - name: standard
      title: Standard analysis
    - name: comprehensive
      title: Comprehensive analysis
  default: standard

- name: advancedOptions
  title: Advanced statistical methods
  type: NMXList
  options:
    - name: bootstrap_validation
      title: Bootstrap validation
    - name: cross_validation
      title: Cross-validation
    - name: sensitivity_analysis
      title: Sensitivity analysis
    - name: multiple_imputation
      title: Multiple imputation
  default: []
```

### Professional Configuration Patterns

#### Time-Based Options

```yaml
- name: timePoints
  title: Analysis time points (months)
  type: String
  default: "12, 24, 36, 60"
  description:
      ui: Comma-separated time points for survival analysis.
      R: Parsed as numeric vector of time points.

- name: followUpPeriod
  title: Maximum follow-up (months)
  type: Number
  default: 120
  min: 12
  max: 240
```

#### Clinical Decision Parameters

```yaml
- name: riskThresholds
  title: Clinical risk thresholds
  type: String
  default: "0.1, 0.25, 0.5, 0.75"
  description:
      ui: Comma-separated risk thresholds for clinical decisions.
      
- name: costPerQALY
  title: Cost per QALY threshold
  type: Number
  default: 50000
  min: 10000
  max: 200000
```

#### Advanced Statistical Controls

```yaml
- name: multipleTestingCorrection
  title: Multiple testing correction
  type: List
  options:
    - name: none
      title: No correction
    - name: bonferroni
      title: Bonferroni
    - name: holm
      title: Holm-Bonferroni
    - name: benjamini_hochberg
      title: Benjamini-Hochberg (FDR)
    - name: benjamini_yekutieli
      title: Benjamini-Yekutieli
  default: benjamini_hochberg
```

### Validation and Constraints

#### Range Validation

```yaml
- name: confidenceLevel
  title: Confidence level
  type: Number
  default: 0.95
  min: 0.80
  max: 0.99
  description:
      ui: Confidence level for intervals (80% to 99%).
```

#### Multi-Variable Dependencies

```yaml
- name: primaryEndpoint
  title: Primary Endpoint
  type: Variable
  suggested: [continuous]
  permitted: [numeric]

- name: eventIndicator
  title: Event Indicator  
  type: Variable
  suggested: [ordinal, nominal]
  permitted: [factor, numeric]

- name: eventLevel
  title: Event level
  type: Level
  variable: (eventIndicator)
```

---

## 7. Clinical and Scientific Use Cases

### Survival Analysis Configuration

```yaml
---
name: advancedsurvival
title: Advanced Survival Analysis
menuGroup: SurvivalD
menuSubgroup: Extended Methods
version: '0.0.3'
jas: '1.2'

options:
    - name: data
      type: Data
      
    # Core Variables
    - name: timeVar
      title: Time to Event
      type: Variable
      suggested: [continuous]
      permitted: [numeric]
      description:
          ui: Select time-to-event or censoring variable.
          
    - name: eventVar
      title: Event Indicator
      type: Variable  
      suggested: [ordinal, nominal]
      permitted: [factor, numeric]
      
    - name: eventLevel
      title: Event level
      type: Level
      variable: (eventVar)
      
    # Analysis Methods
    - name: survivalMethods
      title: Analysis methods
      type: NMXList
      options:
        - name: kaplan_meier
          title: Kaplan-Meier curves
        - name: cox_regression
          title: Cox proportional hazards
        - name: competing_risks
          title: Competing risks analysis
        - name: frailty_models
          title: Frailty models
      default: [kaplan_meier, cox_regression]
      
    # Advanced Options
    - name: performBootstrap
      title: Bootstrap validation
      type: Bool
      default: false
      
    - name: bootstrapReps
      title: Bootstrap repetitions
      type: Integer
      default: 1000
      min: 100
      max: 5000
```

### Clinical Trial Design

```yaml
---
name: clinicaltrialpoweranalysis
title: Clinical Trial Power Analysis
menuGroup: SampleSizeD
menuSubgroup: Trial Design
version: '0.0.3'
jas: '1.2'

options:
    - name: data
      type: Data
      
    - name: studyDesign
      title: Study design
      type: List
      options:
        - name: two_sample_ttest
          title: Two-sample t-test
        - name: chi_square
          title: Chi-square test
        - name: survival_logrank
          title: Survival (log-rank)
        - name: correlation
          title: Correlation analysis
      default: two_sample_ttest
      
    - name: powerLevel
      title: Desired power
      type: Number
      default: 0.80
      min: 0.50
      max: 0.99
      
    - name: significanceLevel
      title: Type I error rate (α)
      type: Number
      default: 0.05
      min: 0.01
      max: 0.10
      
    - name: effectSize
      title: Expected effect size
      type: Number
      default: 0.5
      min: 0.1
      max: 3.0
      
    - name: allocationRatio
      title: Allocation ratio (control:treatment)
      type: List
      options:
        - name: "1:1"
          title: "1:1 (equal)"
        - name: "2:1"
          title: "2:1"
        - name: "3:1"
          title: "3:1"
      default: "1:1"
```

### Diagnostic Test Analysis

```yaml
---
name: diagnostictestanalysis
title: Diagnostic Test Accuracy Analysis
menuGroup: DiagnosticsD  
menuSubgroup: Test Performance
version: '0.0.3'
jas: '1.2'

options:
    - name: data
      type: Data
      
    - name: testResult
      title: Test Result
      type: Variable
      suggested: [ordinal, nominal]
      permitted: [factor, numeric]
      
    - name: goldStandard
      title: Gold Standard (Reference)
      type: Variable
      suggested: [ordinal, nominal]
      permitted: [factor]
      
    - name: positiveLevel
      title: Positive result level
      type: Level
      variable: (testResult)
      
    - name: diseaseLevel
      title: Disease present level
      type: Level
      variable: (goldStandard)
      
    - name: analysisMetrics
      title: Diagnostic metrics
      type: NMXList
      options:
        - name: sensitivity_specificity
          title: Sensitivity & specificity
        - name: predictive_values
          title: Predictive values (PPV/NPV)
        - name: likelihood_ratios
          title: Likelihood ratios
        - name: diagnostic_odds_ratio
          title: Diagnostic odds ratio
        - name: auc_roc
          title: AUC-ROC analysis
      default: [sensitivity_specificity, predictive_values]
      
    - name: confidenceLevel
      title: Confidence level
      type: Number
      default: 0.95
      min: 0.90
      max: 0.99
```

---

## 8. Best Practices and Design Patterns

### Organization and Structure

#### 1. Logical Grouping

Group related options together and order them logically:

```yaml
options:
    # Always start with data
    - name: data
      type: Data
      
    # Core variables next
    - name: outcome
      title: Outcome Variable
      type: Variable
      
    - name: predictors
      title: Predictor Variables
      type: Variables
      
    # Analysis options
    - name: method
      title: Analysis method
      type: List
      
    # Advanced options last
    - name: performBootstrap
      title: Bootstrap validation
      type: Bool
```

#### 2. Clear Naming Conventions

- Use descriptive, consistent names
- Follow camelCase convention
- Make purpose obvious from the name

```yaml
# Good naming
- name: survivalTime
- name: censoringIndicator  
- name: includeConfidenceIntervals
- name: bootstrapRepetitions

# Poor naming
- name: var1
- name: opt
- name: flag
- name: n
```

#### 3. Comprehensive Descriptions

Provide helpful descriptions for complex options:

```yaml
- name: multipleTestingCorrection
  title: Multiple testing correction
  type: List
  options:
    - name: benjamini_hochberg
      title: Benjamini-Hochberg (FDR)
  default: benjamini_hochberg
  description:
      ui: >
        Controls false discovery rate when testing multiple hypotheses.
        Benjamini-Hochberg is recommended for most applications.
      R: >
        Method for p-value adjustment. Returns character string
        compatible with p.adjust() function.
```

### User Experience Design

#### 4. Sensible Defaults

Choose defaults that work for most common use cases:

```yaml
# Statistical defaults
- name: confidenceLevel
  type: Number
  default: 0.95  # Standard 95% CI

- name: significanceLevel
  type: Number
  default: 0.05  # Standard α = 0.05

# Analysis defaults
- name: includeConfidenceIntervals
  type: Bool
  default: true  # Usually want CIs

- name: showSummaryTable
  type: Bool  
  default: true  # Always show key results
```

#### 5. Appropriate Constraints

Set reasonable min/max values:

```yaml
# Reasonable bounds
- name: bootstrapReps
  type: Integer
  default: 1000
  min: 100     # Minimum for stability
  max: 10000   # Maximum for reasonable computation time

- name: confidenceLevel
  type: Number
  default: 0.95
  min: 0.80    # Lower bound for practical use
  max: 0.99    # Upper bound for practical use
```

#### 6. Progressive Disclosure

Structure options from basic to advanced:

```yaml
# Basic options first
- name: outcome
  title: Outcome Variable
  type: Variable
  
- name: method
  title: Analysis method
  type: List
  
# Advanced options later (can be hidden in UI)
- name: performSensitivityAnalysis
  title: Sensitivity analysis
  type: Bool
  default: false
  
- name: customBootstrapMethod
  title: Custom bootstrap method
  type: List
```

### Technical Best Practices

#### 7. Validation Strategy

Include options that validate analysis assumptions:

```yaml
- name: checkAssumptions
  title: Check model assumptions
  type: Bool
  default: true
  
- name: residualAnalysis
  title: Residual analysis
  type: Bool
  default: false
  
- name: goodnessOfFit
  title: Goodness-of-fit tests
  type: Bool
  default: false
```

#### 8. Flexible Configuration

Allow customization while maintaining simplicity:

```yaml
- name: analysisComplexity
  title: Analysis level
  type: List
  options:
    - name: basic
      title: Basic analysis
    - name: standard  
      title: Standard analysis
    - name: comprehensive
      title: Comprehensive analysis
    - name: custom
      title: Custom configuration
  default: standard
```

#### 9. Clinical Relevance

Include clinically meaningful parameters:

```yaml
- name: clinicalSignificanceThreshold
  title: Minimum clinically important difference
  type: Number
  default: 0.5
  description:
      ui: >
        Smallest difference considered clinically meaningful.
        Used for effect size interpretation and power analysis.
```

---

## 9. Debugging and Troubleshooting

### Common Issues and Solutions

#### Issue 1: Analysis Not Appearing in Menu

**Symptoms**: Analysis missing from jamovi interface

**Causes & Solutions**:

```yaml
# Problem: Missing required properties
name: myanalysis    # ✓ Required
title: My Analysis  # ✓ Required  
menuGroup: SurvivalD # ✓ Required
version: '0.0.3'    # ✓ Required
jas: '1.2'          # ✓ Required

# Problem: Invalid characters in name
name: my-analysis   # ✗ Hyphens not allowed
name: myanalysis    # ✓ Correct

# Problem: Inconsistent filenames
# Files must all use same name:
# myanalysis.a.yaml ✓
# myanalysis.r.yaml ✓
# myanalysis.u.yaml ✓
# myanalysis.b.R    ✓
```

#### Issue 2: Options Not Working

**Symptoms**: Options don't appear or behave incorrectly

**Debugging Checklist**:

```yaml
# Check required properties
- name: option1      # ✓ Required for all options
  type: List         # ✓ Required for all options
  title: My option   # ✓ Recommended for UI

# Check option-specific requirements  
- name: myList
  type: List
  options:           # ✓ Required for List type
    - name: value1   # ✓ Required for each option
      title: Label1  # ✓ Required for each option
  default: value1    # ✓ Must match an option name

# Check variable references
- name: eventLevel
  type: Level
  variable: (eventVar)  # ✓ Must reference another Variable option
```

#### Issue 3: Default Values Not Working

**Common Problems**:

```yaml
# Problem: Wrong data type
- name: significance
  type: Number
  default: "0.05"    # ✗ String instead of number
  default: 0.05      # ✓ Correct

# Problem: Invalid default for List
- name: method
  type: List
  options:
    - name: option_a
      title: Option A
  default: option_b  # ✗ Not in options list
  default: option_a  # ✓ Correct

# Problem: Invalid default for NMXList
- name: statistics
  type: NMXList
  options:
    - name: mean
      title: Mean
    - name: median
      title: Median
  default: mean        # ✗ Should be array
  default: [mean]      # ✓ Correct

# Problem: default on a File option
- name: lexicon
  type: File
  default: NULL      # ✗ compiler error - File has no default property
                     # ✓ omit it; the wrapper gets lexicon = NULL automatically
```

### Validation Tools

#### YAML Syntax Validation

Use online YAML validators or:

```bash
# Command line validation
python -c "import yaml; yaml.safe_load(open('analysis.a.yaml'))"
```

#### jamovi Module Testing

```r
# In R, test module loading
devtools::install()
library(YourModule)

# Check if analysis loads
jmv::YourModule::youranalysis(data = data.frame())
```

Setup (jamovi app, jmvtools and jmvcore): [Installing Current jmvtools and jmvcore](jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore). Analyses with `File` options or `Text` results fail under CRAN jmvcore: see [Testing Under CRAN jmvcore](jamovi_module_patterns_guide.md#testing-under-cran-jmvcore).

---

## 10. Complete Examples

### Example 1: Simple Analysis

Basic two-sample t-test with essential options:

```yaml
---
name: simplettest
title: Two-Sample t-Test
menuGroup: T-Tests
version: '0.0.1'
jas: '1.2'

description:
    main: |
        Performs two-sample t-test comparing means between groups
        with options for equal or unequal variances.

options:
    - name: data
      type: Data

    - name: outcome
      title: Dependent Variable
      type: Variable
      suggested: [continuous]
      permitted: [numeric]
      description:
          ui: Select the continuous outcome variable to compare.

    - name: grouping
      title: Grouping Variable
      type: Variable
      suggested: [nominal]
      permitted: [factor]
      description:
          ui: Select the grouping variable (should have exactly 2 levels).

    - name: equalVariances
      title: Assume equal variances
      type: Bool
      default: true
      description:
          ui: Check if group variances can be assumed equal (Student's t-test vs Welch's t-test).

    - name: confidenceLevel
      title: Confidence level
      type: Number
      default: 0.95
      min: 0.80
      max: 0.99

    - name: alternative
      title: Alternative hypothesis
      type: List
      options:
        - name: two.sided
          title: Two-sided (≠)
        - name: greater
          title: Greater (>)
        - name: less
          title: Less (<)
      default: two.sided
...
```

### Example 2: Intermediate Analysis

Survival analysis with multiple options:

```yaml
---
name: kaplanmeier
title: Kaplan-Meier Survival Analysis
menuGroup: SurvivalD
menuSubgroup: Non-Parametric
menuSubtitle: Survival Curves with Log-Rank Test
version: '0.0.3'
jas: '1.2'

description:
    main: |
        Non-parametric survival analysis using Kaplan-Meier estimation
        with optional group comparisons using log-rank test.
    R:
        dontrun: true
        usage: |
            kaplanmeier(
                data = survival_data,
                time = "months_to_event", 
                event = "death_occurred",
                grouping = "treatment_group",
                alpha = 0.05
            )

options:
    - name: data
      type: Data

    # Core Variables
    - name: time
      title: Survival Time
      type: Variable
      suggested: [continuous]
      permitted: [numeric]
      description:
          ui: Time to event or censoring (must be positive).
          R: Numeric variable with survival times.

    - name: event
      title: Event Indicator
      type: Variable
      suggested: [ordinal, nominal] 
      permitted: [factor, numeric]
      description:
          ui: Variable indicating whether event occurred (1/TRUE) or was censored (0/FALSE).

    - name: eventLevel
      title: Event level
      type: Level
      variable: (event)
      description:
          ui: Level that indicates event occurrence.

    - name: grouping
      title: Grouping Variable
      type: Variable
      suggested: [nominal, ordinal]
      permitted: [factor]
      default: NULL
      description:
          ui: Optional grouping variable for comparing survival curves.

    # Analysis Options
    - name: confidenceLevel
      title: Confidence level
      type: Number
      default: 0.95
      min: 0.80
      max: 0.99
      description:
          ui: Confidence level for survival curve confidence bands.

    - name: performLogRank
      title: Log-rank test
      type: Bool
      default: true
      description:
          ui: Perform log-rank test when grouping variable is specified.

    - name: riskTable
      title: Show risk table
      type: Bool
      default: true
      description:
          ui: Display number at risk below survival curves.

    # Advanced Options
    - name: censoringMarks
      title: Show censoring marks
      type: Bool
      default: true
      description:
          ui: Mark censored observations on survival curves.

    - name: survivalTable
      title: Life table
      type: Bool
      default: false
      description:
          ui: Generate detailed life table with survival estimates.

    - name: medianSurvival
      title: Median survival times
      type: Bool
      default: true
      description:
          ui: Calculate median survival time for each group.

    - name: plotTimeRange
      title: Plot time range
      type: String
      default: ""
      description:
          ui: >
            Maximum time for plots (leave blank for automatic).
            Example: "60" for 60-month follow-up.
...
```

### Example 3: Complex Analysis

Advanced analysis with multiple subsections:

```yaml
---
name: advancedcoxregression
title: Advanced Cox Proportional Hazards Regression
menuGroup: SurvivalD
menuSubgroup: Regression Models
menuSubtitle: Extended Cox Models with Diagnostics
version: '0.0.3'
jas: '1.2'

description:
    main: |
        Advanced Cox proportional hazards regression with model diagnostics,
        variable selection, and extended features including stratification,
        time-varying coefficients, and frailty models.
    R:
        dontrun: true
        usage: |
            # Basic Cox regression
            result <- advancedcoxregression(
                data = cancer_data,
                time = "survival_months",
                event = "death", 
                covariates = c("age", "stage", "treatment"),
                performDiagnostics = TRUE
            )

options:
    - name: data
      type: Data

    # ===== CORE VARIABLES =====
    - name: time
      title: Survival Time
      type: Variable
      suggested: [continuous]
      permitted: [numeric]
      description:
          ui: Time to event or censoring in consistent units.

    - name: event
      title: Event Indicator
      type: Variable
      suggested: [ordinal, nominal]
      permitted: [factor, numeric]

    - name: eventLevel
      title: Event level
      type: Level
      variable: (event)

    - name: covariates
      title: Covariates
      type: Variables
      suggested: [continuous, ordinal, nominal]
      permitted: [numeric, factor]
      description:
          ui: Variables to include in Cox regression model.

    # ===== MODEL SPECIFICATION =====
    - name: modelType
      title: Model type
      type: List
      options:
        - name: standard
          title: Standard Cox model
        - name: stratified
          title: Stratified Cox model
        - name: frailty
          title: Frailty model (random effects)
        - name: extended
          title: Extended Cox model
      default: standard
      description:
          ui: Type of Cox model to fit.

    - name: stratificationVar
      title: Stratification Variable
      type: Variable
      suggested: [nominal, ordinal]
      permitted: [factor]
      default: NULL
      description:
          ui: Variable for stratified Cox model (different baseline hazards per stratum).

    - name: frailtyVar
      title: Frailty Variable
      type: Variable
      suggested: [nominal]
      permitted: [factor]
      default: NULL
      description:
          ui: Clustering variable for frailty model (e.g., hospital, family).

    # ===== VARIABLE SELECTION =====
    - name: performSelection
      title: Variable selection
      type: Bool
      default: false

    - name: selectionMethod
      title: Selection method
      type: List
      options:
        - name: forward
          title: Forward selection
        - name: backward
          title: Backward elimination
        - name: bidirectional
          title: Bidirectional (forward/backward)
        - name: lasso
          title: LASSO regularization
      default: backward

    - name: selectionCriteria
      title: Selection criteria
      type: List
      options:
        - name: aic
          title: Akaike information criterion (AIC)
        - name: bic
          title: Bayesian information criterion (BIC)
        - name: pvalue
          title: P-value based
      default: aic

    - name: pEntry
      title: Entry p-value
      type: Number
      default: 0.05
      min: 0.01
      max: 0.20
      description:
          ui: P-value threshold for variable entry (forward/bidirectional selection).

    - name: pRemoval
      title: Removal p-value
      type: Number
      default: 0.10
      min: 0.01
      max: 0.50
      description:
          ui: P-value threshold for variable removal (backward/bidirectional selection).

    # ===== MODEL DIAGNOSTICS =====
    - name: performDiagnostics
      title: Model diagnostics
      type: Bool
      default: true

    - name: diagnosticTests
      title: Diagnostic tests
      type: NMXList
      options:
        - name: proportional_hazards
          title: Proportional hazards assumption
        - name: influential_observations
          title: Influential observations
        - name: nonlinearity
          title: Non-linearity assessment
        - name: interactions
          title: Interaction effects
      default: [proportional_hazards, influential_observations]

    - name: residualPlots
      title: Residual plots
      type: NMXList
      options:
        - name: schoenfeld
          title: Schoenfeld residuals
        - name: martingale
          title: Martingale residuals
        - name: deviance
          title: Deviance residuals
        - name: dfbeta
          title: DfBeta residuals
      default: [schoenfeld, martingale]

    # ===== ADVANCED FEATURES =====
    - name: timeVaryingEffects
      title: Time-varying coefficients
      type: Bool
      default: false
      description:
          ui: Allow coefficients to change over time.

    - name: timeVaryingVars
      title: Time-Varying Variables
      type: Variables
      suggested: [continuous, ordinal, nominal]
      permitted: [numeric, factor]
      description:
          ui: Variables with potentially time-varying effects.

    - name: robustVariance
      title: Robust variance estimation
      type: Bool
      default: false
      description:
          ui: Use robust sandwich variance estimator.

    - name: clusterVar
      title: Cluster Variable
      type: Variable
      suggested: [nominal]
      permitted: [factor]
      default: NULL
      description:
          ui: Variable defining clusters for robust variance estimation.

    # ===== OUTPUT OPTIONS =====
    - name: outputOptions
      title: Output components
      type: NMXList
      options:
        - name: coefficients_table
          title: Coefficients table
        - name: hazard_ratios
          title: Hazard ratios with CI
        - name: model_summary
          title: Model summary statistics
        - name: concordance_index
          title: Concordance index (C-statistic)
        - name: likelihood_ratio_test
          title: Likelihood ratio test
      default: [coefficients_table, hazard_ratios, model_summary]

    - name: confidenceLevel
      title: Confidence level
      type: Number
      default: 0.95
      min: 0.80
      max: 0.99

    - name: showCorrelations
      title: Covariate correlations
      type: Bool
      default: false
      description:
          ui: Display correlation matrix of model covariates.

    # ===== PRESENTATION =====
    - name: roundingDigits
      title: Rounding digits
      type: Integer
      default: 3
      min: 1
      max: 6
      description:
          ui: Number of decimal places for results.

    - name: formatPValues
      title: P-value formatting
      type: List
      options:
        - name: exact
          title: Exact values
        - name: scientific
          title: Scientific notation
        - name: threshold
          title: Threshold (< 0.001)
      default: threshold
...
```

---

## Conclusion

This comprehensive guide covers all aspects of writing `.a.yaml` files for jamovi development. Key takeaways:

1. **Start Simple**: Begin with basic options and add complexity gradually
2. **User-Focused Design**: Always consider the end user's workflow and expertise level
3. **Consistent Patterns**: Follow established conventions for naming, organization, and defaults
4. **Comprehensive Documentation**: Provide clear descriptions for all options
5. **Clinical Relevance**: Include parameters that matter for real-world analysis

### Additional Resources

- [Official jamovi Developer Documentation](https://dev.jamovi.org/api_analysis-definition.html)
- [jamovi Module Examples](https://github.com/jamovi/jmv/tree/master/jamovi)
- [ClinicoPath Module Examples](https://github.com/sbalci/ClinicoPathJamoviModule/tree/master/jamovi)

### Next Steps

After mastering `.a.yaml` files, explore:

- `.r.yaml` files for results definition
- `.u.yaml` files for interface layout
- `.b.R` files for R implementation  
- Integration patterns between all four components

This guide provides the foundation for creating professional, user-friendly jamovi analyses that serve the clinical and research community effectively.
