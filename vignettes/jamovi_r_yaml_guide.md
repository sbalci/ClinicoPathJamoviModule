# The Complete Guide to Writing `.r.yaml` Files for jamovi Development

This is the definitive, comprehensive guide to writing `.r.yaml` files for developing jamovi modules. These files define the structure and format of all output elements that your analysis will produce, from tables and plots to HTML content and data exports.

## Table of Contents

1. [Introduction: The Role of `.r.yaml`](#1-introduction-the-role-of-ryaml)
2. [File Structure and Core Components](#2-file-structure-and-core-components)
3. [Essential Top-Level Properties](#3-essential-top-level-properties)
4. [The `items` Section: Complete Reference](#4-the-items-section-complete-reference)
5. [Result Element Types: Detailed Coverage](#5-result-element-types-detailed-coverage)
6. [Table Design and Column Specifications](#6-table-design-and-column-specifications)
7. [Advanced Features and Patterns](#7-advanced-features-and-patterns)
8. [Clinical and Scientific Output Examples](#8-clinical-and-scientific-output-examples)
9. [Best Practices and Design Guidelines](#9-best-practices-and-design-guidelines)
10. [Integration with `.b.R` Implementation](#10-integration-with-br-implementation)
11. [Complete Examples](#11-complete-examples)

---

## 1. Introduction: The Role of `.r.yaml`

The `.r.yaml` file serves as the **results definition** for a jamovi analysis, acting as a blueprint that specifies:

- **Output Structure**: What types of results will be displayed (tables, plots, HTML content, Markdown text)
- **Table Schemas**: Column definitions, data types, and formatting for all tables
- **Plot Specifications**: Dimensions, rendering functions, and display conditions for graphics
- **Content Organization**: How results are grouped and presented to users
- **Dynamic Elements**: Conditional visibility and context-sensitive titles

### The jamovi Module Architecture Integration

The `.r.yaml` file works in concert with:

- **`.a.yaml`** - Defines input parameters and UI elements
- **`.u.yaml`** - Defines visual layout and interface design  
- **`.b.R`** - Contains the R implementation that populates the results structure

**Compilation Process**: The `.r.yaml` file is compiled into `.h.R` header files that provide base classes with predefined result structures for your R implementation.

---

## 2. File Structure and Core Components

Every `.r.yaml` file follows a consistent hierarchical structure:

```yaml
---
name: analysisname
title: Human Readable Results Title
jrs: '1.1'

items:
    - name: result1
      title: First Result
      type: ResultType
      # ... result-specific properties
      
    - name: result2
      title: Second Result  
      type: AnotherType
      # ... more properties

refs:
    - reference1
    - reference2

...
```

---

## 3. Essential Top-Level Properties

### Core Identification Properties

#### `name` (Required)
- **Type**: String
- **Purpose**: Must exactly match the corresponding `.a.yaml`, `.u.yaml`, and `.b.R` files
- **Rules**: Single word, no spaces, valid R identifier
- **Example**: `name: advancedsurvival`

#### `title` (Required)
- **Type**: String (can include dynamic variables)
- **Purpose**: Primary title displayed at the top of results
- **Dynamic Syntax**: Use `${variableName}` to reference analysis options
- **Examples**:
  ```yaml
  title: Advanced Survival Analysis
  title: '`Survival Analysis - ${explanatory}`'
  title: '`Cross Table - ${group} by ${outcome}`'
  ```

#### `jrs` (Required)
- **Type**: String (quoted)
- **Purpose**: jamovi Results Specification version
- **Current Standard**: `'1.1'`
- **Example**: `jrs: '1.1'`

### Documentation Properties

#### `refs` (Optional)
- **Type**: Array of strings
- **Purpose**: References to R packages, methodologies, or citations
- **Usage**: Appears in jamovi output for proper attribution
- **Examples**:
  ```yaml
  refs:
      - survival
      - survminer
      - ClinicoPathJamoviModule
  ```

---

## 4. The `items` Section: Complete Reference

The `items` section defines every element that will appear in the analysis results. Each item is a YAML object with specific properties.

### Universal Item Properties

These properties can be used with any result element type:

#### `name` (Required)
- **Type**: String
- **Purpose**: Unique identifier used in R code to access the result element
- **Rules**: Valid R variable name, unique within the analysis
- **Example**: `name: medianSurvivalTable`

#### `title` (Required)
- **Type**: String (supports dynamic variables)
- **Purpose**: Display title shown to users
- **Examples**:
  ```yaml
  title: Summary Statistics
  title: '`Median Survival Table: Levels for ${explanatory}`'
  title: Cox Regression Results
  ```

#### `type` (Required)
- **Type**: String
- **Purpose**: Specifies the result element type
- **Common Types**: `Table`, `Image`, `Html`, `Text` (jamovi 28.3+), `Preformatted`, `Output`, `Group`

#### `visible` (Optional)
- **Type**: Boolean or condition string
- **Purpose**: Controls when the element appears in output
- **Examples**:
  ```yaml
  visible: true                    # Always visible
  visible: false                   # Never visible (hidden)
  visible: (showTable)             # Visible when showTable option is true
  visible: (method:cox_regression) # Visible when method equals "cox_regression"
  visible: (addPValue)             # Visible when addPValue option is checked
  ```

#### `clearWith` (Optional; explicit lists require a dependency review)
- **Type**: Array of option names
- **Purpose**: Clears element content when specified options change
- **Critical**: Ensures results stay synchronized with analysis parameters
- **Examples**:
  ```yaml
  clearWith:
      - outcome
      - covariates
      - method
  ```

Omitting this property keeps jamovi's default of clearing on any option change. A selective list
must include every option that changes the result, directly or through preprocessing/helpers.
The example above is complete only if those three options are its entire dependency set.
Seed, event/reference level, start time, subject ID, correction method and thresholds are common
omissions. Check nested Array templates and saved Output columns as well as tables and images.
`visible:` and a new `setState()` payload do not prove that an old cached result was invalidated.

`clearWith:` may come after a long `columns:` list. Judge whether a table has one from the parsed
YAML (or the generated `.h.R`), not from the first lines of its block: the 2026-10-23 meddecide
[LOW] "no clearWith on display toggles" named eight tables, and every one had a `clearWith` below
its columns that excluded the toggles. A blink on a display toggle more often comes from rows
built with `addRow()` in `.run()`: `Table$fromProtoBuf` restores cells only for rows that exist
after `.init()` (library review guide section 6).

The release gate checks that entries **exist**, not that the list is **complete**. Reuse an
analysis at A, change one dependency to B, and compare with a fresh analysis at B. Retain renderer
NULL guards; review cache-reuse guards in `.run()` separately. See
[external audit recipe 1](jamovi_external_audit_learning_guide.md#1-trace-invalidation-through-every-result-dependency)
and the [official state contract](https://dev.jamovi.org/tutorial/tuts0203-state).

#### `description` (Optional)
- **Type**: String
- **Purpose**: Additional information or help text
- **Example**: `description: Kaplan-Meier survival curves with risk tables`

---

## 5. Result Element Types: Detailed Coverage

### The complete list of valid `type:` values

The jamovi compiler validates `.r.yaml` against a fixed enum. Anything else is a
hard compile failure. In **jmvtools 28.3.1** (released with jamovi 28.3):

```
Table   Group   Array   Image   Preformatted   Text   Html   Svg
State   Property   Output   Notification   Action
```

The jamovi 28.3 additions:

- **`Text`** — Markdown prose. Needs jamovi 28.3+ (and, for R-side tests, a
  jmvcore that exports `Text`); see [`Text`](#text-jamovi-283).
- **`Svg`** — interactive SVG graphic (`setContent()` markup + optional `setScripts()` JavaScript from `inst/`); copied/exported like an image; sized by the `<svg>` `width`/`height`. Documented upstream since 2026-10-10 (`/api/svg`), `minApp: 28.3.0`. Poor fit for one-shape-per-observation plots. We have no analysis that needs it: do not adopt it without a concrete interactive use case (see the 2026-11 sync report). Vendored copy: `development-documentations-dev.jamovi.org-master/api_svg.md`.

Two traps in that list:

- **`Notice` is NOT valid** (still absent in 28.3.1), despite being the obvious home for warnings and the
  thing the jamovi library reviewer recommends. `jmvtools::prepare()` fails with
  `results.items[0].type is not one of enum values: ...`. jamovi's protobuf
  defines `ResultsNotice` and `compiler.js` has a `Notice` branch, but the schema
  enum has not caught up. Re-test after every jmvtools upgrade.
- **`Notification` compiles but breaks at runtime.** `resultsify()` emits
  `jmvcore::Notification$new(...)` — and `jmvcore::Notification` does not exist,
  so the generated `.h.R` adds a plain `list()` where a results element is
  expected.

Until the enum gains `Notice`, use `type: Html` for inline warnings (styled per
`vignettes/jamovi_notices_guide.md` §13.2) and `jmvcore::reject()` for fatal
validation.

### `setVisible(FALSE)` is not an error mechanism

**[MEDIUM/HIGH] — raised by the jamovi library reviewer against three of five modules.**

jamovi already has a presentation for a failed analysis: it greys the results pane
and shows an analysis-level error. **That presentation depends on the results
staying in place.** Removing an element instead makes the pane collapse and
re-expand as the user types through invalid intermediate states, which reads as
the interface glitching rather than as a diagnosable problem.

| Situation | Correct mechanism |
|---|---|
| Element depends on an option | `visible: (optionName)` — **declarative** |
| Element depends on several options | `visible: (a \|\| b)` |
| Fatal; the user must change something | `jmvcore::reject(.("..."), code = "...")` |
| Non-fatal warning, rest of output still valid | an always-visible `Html` notice element |
| Deliberate methodological guard (no post-hoc when the omnibus test is n.s.) | hide it **and** explain why — this one is fine |
| Onboarding panel before variables are chosen | `setVisible()` is fine — that is option state |

**Never pair an imperative `setVisible(FALSE)` in `.init()` with a
`setVisible(TRUE)` in `.run()`.** That pair overrides the declarative `visible:`
binding and can drift out of sync — in `psychopdaroc` four plots were computed and
then thrown away because `.run()` restored some elements and never those four.
Ticking the checkbox did nothing: no plot, no error, no explanation. The
declarative form cannot drift.

**Never write a note or content to an element you just hid** — it is not
rendered, so the explanation is never shown.

### Core Output Types

#### `Html`
Renders rich HTML content with full formatting capability.

```yaml
- name: summaryText
  title: Analysis Summary
  type: Html
  visible: (showSummary)
  clearWith:
      - method
      - variables
```

**Use Cases** (content that needs real HTML structure):
- Tables built by gt, gtsummary or kableExtra
- Styled inline notice panels (`jamovi_notices_guide.md` §13.2)
- Custom formatted statistical output

For narrative or explanatory text (instructions, summaries, interpretation), the
official jamovi dev docs say: *"For narrative or explanatory text, prefer Text,
which supports basic inline formatting without the overhead and inconsistency of
hand-rolled HTML."* `Text` needs jamovi 28.11+ (docs checked 2026-11-09) and a module-wide `minApp: 28.11.0`,
so existing Html narrative stays Html until the module deliberately raises
`minApp` — see [`Text`](#text-jamovi-283).

**R Implementation Access**:
```r
# In your .b.R file
self$results$summaryText$setContent(html_content)
```

#### `Text` (jamovi 28.3+)
Renders one string as a small subset of Markdown, sanitized by the jamovi client.

> **Availability:** jamovi 28.11+ per the current docs (first documented as 28.3, bumped to 28.11 upstream on 2026-10-13); module-wide `minApp: 28.11.0`; for R-side
> development and tests, a jmvcore that exports `Text` — see [jamovi 28.3 Features](jamovi_module_patterns_guide.md#jamovi-283-features-file-text-vector-images)
> and [Installing Current jmvtools and jmvcore](jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore).

```yaml
- name: summary
  title: Summary
  type: Text
```

**Keys**: `name`, `type`, `title`, `description`, `content`, `visible`,
`clearWith`, `refs` — no others. A static `content:` is translated and is
extracted by the i18n compiler.

**Filling it**: `self$results$summary$setContent(txt)` with **one** character
string. Non-character input is `capture.output()`'d, so `setContent(1:3)` shows
`[1] 1 2 3`. Build translatable text with `jmvcore::format()` named placeholders
(no underscores in placeholder names), not `sprintf()`. The fill pattern and the
`.mdEscape` helper live in
[Text Content Population](jamovi_b_R_guide.md#text-content-population-jamovi-283).

**What renders** (marked with GFM, `breaks: false`, then a sanitizer):
- Paragraphs split on a blank line (`\n\n`); a single `\n` does not break the line.
- `**bold**`, `*italic*`, `~~strike~~`, `- item` / `1. item` lists.
- Links `[text](url)` with `http`, `https`, `mailto` or `tel` only.
- Kept raw tags: `b`/`strong`, `em`/`i`, `s`/`strike`/`del`, `sub`/`sup`, `a`, `ol`/`ul`/`li`.
  Any other HTML is stripped, so `Text` is XSS-safe.
- Headings and blockquotes are flattened to plain paragraphs; code blocks,
  tables and images are not supported.

**Escaping traps**:
- `*` and `_` are Markdown syntax: `5.2*` or `p < .001**` get swallowed into
  italics/bold. Escape as `\*` in Markdown, i.e. `"p < .001\\*\\*"` in an R
  string literal. Any ASCII punctuation can be backslash-escaped.
- HTML entities (`&mdash;`, `&nbsp;`, `&#8212;`) are **not** decoded (only
  `&lt; &gt; &amp; &quot; &#39;` are). Write the real character, as a `\uXXXX`
  escape in R source: `"\u2014"`.
- User-supplied strings (variable names, level labels, filenames) can inject
  formatting or links — GFM autolinks turn `http://...`, `www.x.com` and
  `a@b.org` into links. Pass them through `.mdEscape` before inserting them.

**Testing**: `$content` returns the raw Markdown (testthat sees the `**`
markers); `isFilled()` is `FALSE` for `""`; the R console print strips HTML
tags but keeps the Markdown markers. Under CRAN jmvcore the class does not
exist, so guard the tests:

```r
skip_if_not(exists("Text", envir = asNamespace("jmvcore"), inherits = FALSE),
            "needs jmvcore with Text (install from jamovi/jamovi main)")
```

**Not the table column type**: a column's `type: text` (lowercase, see
[Column Data Types](#column-data-types)) formats one cell; `type: Text` is a
whole results element. For how `Text` compares with `setNote()`, `Notice` and
`Html`, see [Which Text Renderer?](jamovi_notices_guide.md#which-text-renderer-notice-setnote-html-or-text).

#### `Preformatted`
Displays plain text with preserved formatting and monospace font.

```yaml
- name: codeOutput
  title: R Code
  type: Preformatted
  visible: (showCode)
  clearWith:
      - allOptions
```

**Use Cases**:
- R code display
- Console output
- Fixed-width formatted text
- Algorithm descriptions

**Not a heading.** A `Preformatted` that is never filled, shown only for its title, is treated as
content by Copy and Export (2026-10-23 meddecide [LOW]: 15 in `agreement`). Put the heading's
elements in a `type: Group` with them as `items:`; the Group's title is the heading and the Group
hides itself when all its children are hidden. `release_gate.py` `check_empty_preformatted` WARNs.

#### `Table`
The most complex and powerful result type for tabular data.

```yaml
- name: coefficientsTable
  title: Regression Coefficients
  type: Table
  rows: 0
  clearWith:
      - covariates
      - method
  columns:
      - name: term
        title: Term
        type: text
      - name: estimate
        title: Estimate
        type: number
      - name: pvalue
        title: p
        type: number
        format: zto,pvalue
```

**Key Properties**:
- `rows`: Number of rows (`0` = dynamic based on data)
- `columns`: Array of column definitions (detailed in Section 6)

#### `Image`
For plots, graphs, and other visual outputs.

```yaml
- name: survivalPlot
  title: '`Survival Curves - ${grouping}`'
  type: Image
  width: 700
  height: 500
  renderFun: .plotSurvival
  visible: (showPlot)
  requiresData: true
  clearWith:
      - outcome
      - grouping
      - timeVar
```

**Properties**:
- `width`: Plot width in pixels
- `height`: Plot height in pixels  
- `renderFun`: R function name that generates the plot
- `requiresData`: `true` makes jamovi re-read the dataset before the renderer runs outside `.run()` (resize, `.omv` reopen, export). Set it **only** when the renderer, or a `private$` helper it calls, reads `self$data`; omit it (default `FALSE`) when it draws from `image$state`. See `jamovi_library_review_guide.md` §15
- `mode` (jamovi 28.3+): `raster` (default) or `vector` (rendered with `grDevices::svg()`; crisper on high-resolution screens). Bounded-mark plots only — a scatter, QQ or large KM plot becomes a multi-MB SVG. Set it statically here. See [Rendering Mode: raster vs vector](jamovi_plots_guide.md#rendering-mode-raster-vs-vector-jamovi-283)

#### `Output`
Creates new variables in the original dataset.

```yaml
- name: riskScore
  title: Calculated Risk Score
  type: Output
  varTitle: '`Risk Score - ${model}`'
  varDescription: Calculated risk score from logistic regression model
  measureType: continuous
  clearWith:
      - predictors
      - model
```

**Properties**:
- `varTitle`: Name for the new variable
- `varDescription`: Description of the variable
- `measureType`: Data type (`continuous`, `nominal`, `ordinal`; `id` is no longer listed upstream as of 2026-12-23)

#### `Group`
Organizes multiple result elements into collapsible sections.

```yaml
- name: diagnosticTests
  title: Model Diagnostics
  type: Group
  visible: (performDiagnostics)
  items:
      - name: residualPlots
        title: Residual Plots
        type: Image
        # ... plot properties
        
      - name: goodnessOfFit
        title: Goodness of Fit
        type: Table
        # ... table properties
```

---

## 6. Table Design and Column Specifications

Tables are the most complex result elements, requiring detailed column specifications.

### Column Definition Properties

#### Basic Column Properties

```yaml
columns:
    - name: variableName        # Required: Column identifier
      title: Display Name       # Required: Header text
      type: text                # Required: Data type
      superTitle: Group Header  # Optional: Spanning header
      visible: true            # Optional: Visibility condition
```

#### Column Data Types

**`text`** - String data
```yaml
- name: term
  title: Variable
  type: text
```

**`number`** - Numeric data with formatting options
```yaml
- name: estimate
  title: Estimate
  type: number
```

**`integer`** - Whole numbers
```yaml
- name: n
  title: N
  type: integer
```

### Formatting Options

#### Numeric Formats

jamovi reads four tokens in a column's `format:`, separated by commas. Anything else is ignored without a
message, and that includes `dp:2`, `sf:3`, `zto3` and `currency`:

```yaml
format: zto          # a value between 0 and 1, such as a kappa or an AUC
format: zto,pvalue   # a p-value: "< .001" when it is that small
format: pc           # a proportion shown as a percentage: 0.452 becomes 45.2 %
format: log10        # the cell holds a log10; jamovi shows the original value
```

A column of other numbers (means, months, odds ratios) needs no `format:` at all. The number of decimals is the
user's own setting. For a percentage, store the unrounded proportion and leave "%" out of the title. The full
grammar is in the [tables guide](jamovi_tables_guide.md#the-token-grammar--read-this-before-writing-any-format).

#### Advanced Formatting Examples

```yaml
# Confidence intervals
- name: ci_lower
  title: Lower
  superTitle: 95% Confidence Interval
  type: number

- name: ci_upper
  title: Upper  
  superTitle: 95% Confidence Interval
  type: number

# Statistical results
- name: statistic
  title: χ²
  type: number

- name: pvalue
  title: p
  type: number
  format: zto,pvalue
```

### Complex Table Examples

#### Survival Analysis Table
```yaml
- name: medianTable
  title: '`Median Survival: ${grouping}`'
  type: Table
  rows: 0
  clearWith:
      - grouping
      - timeVar
      - eventVar
  columns:
      - name: group
        title: Group
        type: text
      - name: n
        title: N
        type: integer
      - name: events
        title: Events
        type: integer
      - name: median
        title: Median Survival
        type: number
      - name: lcl
        title: Lower
        superTitle: 95% CI
        type: number
      - name: ucl
        title: Upper
        superTitle: 95% CI
        type: number
```

#### Regression Results Table
```yaml
- name: coefficientsTable
  title: Regression Coefficients
  type: Table
  rows: 0
  clearWith:
      - covariates
      - method
  columns:
      - name: term
        title: Term
        type: text
      - name: estimate
        title: Estimate
        type: number
      - name: se
        title: SE
        type: number
      - name: statistic
        title: z
        type: number
      - name: pvalue
        title: p
        type: number
        format: zto,pvalue
      - name: ci_lower
        title: Lower
        superTitle: 95% CI
        type: number
      - name: ci_upper
        title: Upper
        superTitle: 95% CI
        type: number
```

---

## 7. Advanced Features and Patterns

### Conditional Visibility Patterns

#### Simple Boolean Conditions
```yaml
visible: (showTable)              # When option is true
```

> **A leading `!` NEVER works and fails silently.** `jmvcore::Options$eval()`
> routes a `visible:` string to the expression evaluator with
> `regexpr("^\\([\\$A-Za-z].*\\)$", value)` — the character after `(` must be `$`
> or a **letter**. `(!hideResults)` does not match, so the string is returned
> verbatim; `.update()` then falls through to `visibleValue = (length(vis) > 0)`,
> which is `TRUE` for any non-empty string. **The element is always visible, on
> every run, with no error.**
>
> ```yaml
> visible: (!hideResults)          # WRONG - always visible, silently
> visible: (hideResults == FALSE)  # RIGHT - starts with a letter
>
> visible: (!method:none)          # WRONG
> visible: (method:none == FALSE)  # RIGHT
> ```
>
> For an unset `Variable` option, drive visibility from `.run()` with
> `setVisible()` instead — see `jamovi/agepyramid.r.yaml`, which documents the
> same trap inline.

#### Value-Based Conditions
```yaml
visible: (method:cox_regression)  # When method equals specific value
visible: (analysisType:advanced)  # When analysisType equals "advanced"
```

#### Multiple Conditions
```yaml
visible: (showTable && hasData)   # Both conditions must be true
visible: (method:cox || method:parametric)  # Either condition true
```

### Dynamic Titles and Content

#### Variable Substitution
```yaml
title: '`Analysis Results - ${outcome} by ${grouping}`'
title: '`${method} - ${n} subjects`'
title: '`Survival Analysis: ${eventVar} over ${timeVar}`'
```

#### Contextual Information
```yaml
title: '`Median Survival Table: Levels for ${explanatory}`'
varTitle: '`Predicted Risk - ${model} Model`'
varDescription: '`Risk prediction using ${predictors}`'
```

### Titles that tell results apart

Two tables, or two plots, that sit side by side need titles that say how they differ. "Diagnostic Style Group
Summary" and "Diagnostic Style Groups Summary" were two results of one analysis, and a reader had to compare the
contents to find out that both listed the same groups (2026-12-29 OncoPath [LOW]). A table and the plot drawn from
it may share a title. `check_twin_titles` fails on pairs that match apart from a plural.

First ask whether both are needed. If they are, name what is different: "Rater Dendrogram, Colored by Style Group"
and "Rater Dendrogram, Style Groups Boxed". Column titles are finished text as well: "Balanced accuracy", not "Ba".

### Result Organization Patterns

#### Sequential Results Flow
```yaml
items:
    # Instructions/Overview
    - name: overview
      title: Analysis Overview
      # narrative: prefer type: Text once the module sets minApp: 28.11.0 (see #text-jamovi-283)
      type: Html
      visible: (showInstructions)
      
    # Main Results
    - name: primaryTable
      title: Primary Results
      type: Table
      
    # Supporting Tables  
    - name: detailsTable
      title: Detailed Results
      type: Table
      visible: (showDetails)
      
    # Visualizations
    - name: mainPlot
      title: Results Plot
      type: Image
      visible: (showPlot)
```

#### Grouped Organization
```yaml
items:
    - name: basicResults
      title: Basic Analysis
      type: Group
      items:
          - name: summaryTable
            title: Summary Statistics
            type: Table
            
    - name: advancedResults  
      title: Advanced Analysis
      type: Group
      visible: (performAdvanced)
      items:
          - name: detailedTable
            title: Detailed Results
            type: Table
```

### Content Synchronization

#### Comprehensive `clearWith` Usage
```yaml
clearWith:
    # Core variables
    - outcome
    - predictors
    - grouping
    
    # Analysis options
    - method
    - performBootstrap
    - confidenceLevel
    
    # Display options
    - showDetails
    - includeConfidenceIntervals
```

---

## 8. Clinical and Scientific Output Examples

### Survival Analysis Results

```yaml
---
name: advancedsurvival
title: '`Advanced Survival Analysis - ${outcome}`'
jrs: '1.1'

items:
    # Analysis Overview
    - name: analysisOverview
      title: Analysis Summary
      type: Html
      visible: (showSummary)
      
    # Survival Summary Statistics
    - name: survivalSummary
      title: '`Survival Summary - ${grouping}`'
      type: Table
      rows: 0
      clearWith:
          - outcome
          - eventVar
          - timeVar
          - grouping
      columns:
          - name: group
            title: Group
            type: text
          - name: n
            title: N
            type: integer
          - name: events
            title: Events
            type: integer
          - name: median
            title: Median
            type: number
          - name: ci_lower
            title: Lower
            superTitle: 95% CI
            type: number
          - name: ci_upper
            title: Upper
            superTitle: 95% CI
            type: number
            
    # Kaplan-Meier Plot
    - name: survivalPlot
      title: '`Survival Curves - ${grouping}`'
      type: Image
      width: 700
      height: 500
      renderFun: .plotKM
      visible: (showPlot)
      requiresData: true
      clearWith:
          - outcome
          - grouping
          - timeVar
          
    # Log-rank Test Results
    - name: logRankTest
      title: Log-Rank Test
      type: Table
      visible: (performLogRank)
      rows: 1
      clearWith:
          - grouping
          - outcome
      columns:
          - name: statistic
            title: χ²
            type: number
          - name: df
            title: df
            type: integer
          - name: pvalue
            title: p
            type: number
            format: zto,pvalue
```

### Diagnostic Test Analysis

```yaml
---
name: diagnosticaccuracy
title: Diagnostic Test Accuracy Analysis
jrs: '1.1'

items:
    # 2x2 Contingency Table
    - name: contingencyTable
      title: Contingency Table
      type: Table
      rows: 2
      clearWith:
          - testResult
          - goldStandard
      columns:
          - name: test_result
            title: Test Result
            type: text
          - name: disease_pos
            title: Disease+
            type: integer
          - name: disease_neg
            title: Disease-
            type: integer
          - name: total
            title: Total
            type: integer
            
    # Diagnostic Accuracy Metrics
    - name: accuracyMetrics
      title: Diagnostic Accuracy Metrics
      type: Table
      rows: 0
      clearWith:
          - testResult
          - goldStandard
      columns:
          - name: metric
            title: Metric
            type: text
          - name: estimate
            title: Estimate
            type: number
          - name: ci_lower
            title: Lower
            superTitle: 95% CI
            type: number
          - name: ci_upper
            title: Upper
            superTitle: 95% CI
            type: number
            
    # ROC Curve
    - name: rocCurve
      title: ROC Curve
      type: Image
      width: 600
      height: 500
      renderFun: .plotROC
      visible: (showROC)
      requiresData: true
```

### Cox Regression Analysis

```yaml
---
name: coxregression
title: Cox Proportional Hazards Regression
jrs: '1.1'

items:
    # Model Summary
    - name: modelSummary
      title: Model Summary
      type: Table
      rows: 1
      clearWith:
          - covariates
          - outcome
      columns:
          - name: n
            title: N
            type: integer
          - name: events
            title: Events
            type: integer
          - name: concordance
            title: Concordance
            type: number
          - name: logLikelihood
            title: Log Likelihood
            type: number
          - name: aic
            title: AIC
            type: number
            
    # Coefficients Table
    - name: coefficientsTable
      title: Regression Coefficients
      type: Table
      rows: 0
      clearWith:
          - covariates
          - outcome
      columns:
          - name: term
            title: Term
            type: text
          - name: coef
            title: Coefficient
            type: number
          - name: se
            title: SE
            type: number
          - name: z
            title: z
            type: number
          - name: pvalue
            title: p
            type: number
            format: zto,pvalue
            
    # Hazard Ratios Table  
    - name: hazardRatios
      title: Hazard Ratios
      type: Table
      visible: (showHazardRatios)
      rows: 0
      clearWith:
          - covariates
          - outcome
      columns:
          - name: term
            title: Term
            type: text
          - name: hr
            title: Hazard Ratio
            type: number
          - name: hr_lower
            title: Lower
            superTitle: 95% CI
            type: number
          - name: hr_upper
            title: Upper
            superTitle: 95% CI
            type: number
```

---

## 9. Best Practices and Design Guidelines

### Organization and Structure

#### 1. Logical Result Flow
Organize results from general to specific:

```yaml
items:
    # 1. Overview/Instructions (if needed)
    - name: instructions
      title: Analysis Guide
      # narrative: prefer type: Text once the module sets minApp: 28.11.0 (see #text-jamovi-283)
      type: Html
      visible: (showInstructions)
      
    # 2. Primary Results
    - name: mainResults
      title: Primary Results
      type: Table
      
    # 3. Supporting Statistics
    - name: supportingStats
      title: Supporting Statistics  
      type: Table
      visible: (showDetails)
      
    # 4. Visualizations
    - name: primaryPlot
      title: Results Visualization
      type: Image
      visible: (showPlots)
      
    # 5. Advanced/Optional Results
    - name: advancedResults
      title: Advanced Analysis
      type: Group
      visible: (performAdvanced)
```

#### 2. Clear Naming Conventions
Use descriptive, consistent names:

```yaml
# Good naming patterns
- name: baselineCharacteristics  # Descriptive purpose
- name: survivalAnalysisResults   # Clear content type
- name: diagnosticAccuracyMetrics # Specific analysis type

# Avoid generic names
- name: table1                    # Not descriptive
- name: results                   # Too generic
- name: output                    # Unclear purpose
```

#### 3. Comprehensive Documentation
Include helpful titles and descriptions:

```yaml
- name: complexAnalysisTable
  title: '`Multivariate Analysis - ${method}`'
  type: Table
  description: >
    Multivariate analysis results showing adjusted associations
    between predictors and outcomes, controlling for confounders.
  visible: (performMultivariate)
  clearWith:
      - predictors
      - outcome
      - adjustmentVariables
      - method
```

### User Experience Design

#### 4. Progressive Disclosure
Show basic results by default, advanced results conditionally:

```yaml
# Always shown - essential results
- name: primaryResults
  title: Primary Analysis Results
  type: Table
  
# Conditionally shown - detailed results  
- name: detailedResults
  title: Detailed Results
  type: Table
  visible: (showDetails)
  
# Expert-level results
- name: diagnosticResults
  title: Model Diagnostics
  type: Group
  visible: (performDiagnostics)
```

#### 5. Context-Sensitive Titles
Use dynamic titles that provide context:

```yaml
# Dynamic context
title: '`Cox Regression - ${outcome} over ${timeVar}`'
title: '`Survival Analysis: ${n} subjects, ${events} events`'
title: '`Diagnostic Accuracy - ${testName} vs ${goldStandard}`'

# Group-specific context
title: '`Results by ${groupingVariable}`'
title: '`Stratified Analysis - ${stratifyBy}`'
```

#### 6. Appropriate Precision
Choose formatting that matches clinical/scientific context:

```yaml
# P-values - use pvalue format
- name: pvalue
  title: p
  type: number
  format: zto,pvalue

# Proportions - use appropriate decimals
- name: sensitivity
  title: Sensitivity
  type: number

# Counts - use integers
- name: sample_size
  title: N
  type: integer         # No decimal places

# Clinical measurements - match precision
- name: survival_time
  title: Median Survival
  type: number
```

### Technical Best Practices

#### 7. Robust Content Synchronization
Always use comprehensive `clearWith`:

```yaml
clearWith:
    # Include ALL options that affect this result
    - primaryVariable
    - adjustmentVariables  
    - analysisMethod
    - confidenceLevel
    - bootstrapOptions
    - displayOptions
```

#### 8. Conditional Logic Strategy
Use clear, readable conditions:

```yaml
# Simple boolean
visible: (showAdvanced)

# Value comparison  
visible: (method:multivariate)

# Multiple conditions
visible: (showPlots && hasGrouping)

# Complex logic
visible: (analysisType:survival && (showKM || showCox))
```

#### 9. Performance Considerations
Structure for efficient rendering:

```yaml
# Group expensive computations
- name: computationallyIntensive
  title: Advanced Analysis
  type: Group
  visible: (performAdvanced)    # Only compute when needed
  items:
      # Multiple related results that share computations
      - name: bootstrapResults
      - name: permutationTests
      - name: crossValidation
```

---

## 10. Integration with `.b.R` Implementation

### Accessing Result Elements in R Code

Your `.b.R` file interacts with result elements through the `self$results` object:

#### Table Population
```r
# In your .b.R file .run() function
populateTable <- function() {
    # Get the table object
    table <- self$results$coefficientsTable
    
    # Set data
    table$setRow(rowNo = 1, values = list(
        term = "Age",
        estimate = 0.045,
        se = 0.012,
        pvalue = 0.0003
    ))
}
```

#### Plot Generation
```r
# Render function referenced in renderFun
.plotSurvival <- function(image, ggtheme, theme, ...) {
    # Create plot
    plot <- ggplot(data) + 
        geom_step(aes(x = time, y = surv)) +
        theme_minimal()
    
    # Return the plot object
    return(plot)
}
```

#### HTML Content
```r
# Set HTML content
self$results$summaryText$setContent(
    "<h3>Analysis Summary</h3>
     <p>This analysis included <strong>500</strong> subjects...</p>"
)
```

#### Text Content (jamovi 28.3+)

Fill a `Text` element with one Markdown string. The pattern (with `.mdEscape` for
user-supplied names) is in
[Text Content Population](jamovi_b_R_guide.md#text-content-population-jamovi-283);
escaping rules are in [`Text`](#text-jamovi-283).

### Error Handling and Validation

#### Conditional Result Population
```r
.run <- function() {
    # Only populate if conditions are met
    if (self$options$showTable && !is.null(data)) {
        self$populateTable()
    }
    
    # Handle missing data gracefully
    if (nrow(data) == 0) {
        self$results$errorMessage$setVisible(TRUE)
        return()
    }
}
```

---

## 11. Complete Examples

### Example 1: Simple T-Test Results

```yaml
---
name: simplettest
title: Two-Sample t-Test Results
jrs: '1.1'

items:
    # Test Results Table
    - name: ttestResults
      title: t-Test Results
      type: Table
      rows: 1
      clearWith:
          - outcome
          - grouping
          - equalVariances
      columns:
          - name: test_type
            title: Test Type
            type: text
          - name: statistic
            title: t
            type: number
          - name: df
            title: df
            type: number
          - name: pvalue
            title: p
            type: number
            format: zto,pvalue
          - name: mean_diff
            title: Mean Difference
            type: number
          - name: ci_lower
            title: Lower
            superTitle: 95% CI
            type: number
          - name: ci_upper
            title: Upper
            superTitle: 95% CI
            type: number
            
    # Descriptive Statistics
    - name: descriptives
      title: Descriptive Statistics
      type: Table
      visible: (showDescriptives)
      rows: 0
      clearWith:
          - outcome
          - grouping
      columns:
          - name: group
            title: Group
            type: text
          - name: n
            title: N
            type: integer
          - name: mean
            title: Mean
            type: number
          - name: sd
            title: SD
            type: number
          - name: se
            title: SE
            type: number

refs:
    - ClinicoPathJamoviModule
...
```

### Example 2: Advanced Survival Analysis

```yaml
---
name: comprehensivesurvival
title: '`Comprehensive Survival Analysis - ${outcome}`'
jrs: '1.1'

items:
    # Analysis Overview
    - name: analysisOverview
      title: Analysis Overview
      type: Html
      visible: (showOverview)
      clearWith:
          - outcome
          - timeVar
          - eventVar
          
    # Study Population Summary
    - name: populationSummary
      title: Study Population
      type: Table
      rows: 1
      clearWith:
          - outcome
          - timeVar
          - eventVar
          - grouping
      columns:
          - name: total_n
            title: Total N
            type: integer
          - name: events
            title: Events
            type: integer
          - name: censored
            title: Censored
            type: integer
          - name: median_followup
            title: Median Follow-up
            type: number
          - name: max_followup
            title: Max Follow-up
            type: number
            
    # Kaplan-Meier Results
    - name: kmResults
      title: Kaplan-Meier Analysis
      type: Group
      visible: (performKM)
      items:
          # Survival Summary by Group
          - name: kmSummary
            title: '`Survival Summary by ${grouping}`'
            type: Table
            rows: 0
            clearWith:
                - outcome
                - grouping
                - timeVar
                - eventVar
            columns:
                - name: group
                  title: '`${grouping}`'
                  type: text
                - name: n
                  title: N
                  type: integer
                - name: events
                  title: Events
                  type: integer
                - name: median
                  title: Median
                  type: number
                - name: ci_lower
                  title: Lower
                  superTitle: 95% CI
                  type: number
                - name: ci_upper
                  title: Upper
                  superTitle: 95% CI
                  type: number
                - name: rmst
                  title: RMST
                  type: number
                  
          # Log-rank Test
          - name: logRankTest
            title: Log-rank Test
            type: Table
            visible: (performLogRank)
            rows: 1
            clearWith:
                - grouping
                - outcome
            columns:
                - name: statistic
                  title: χ²
                  type: number
                - name: df
                  title: df
                  type: integer
                - name: pvalue
                  title: p
                  type: number
                  format: zto,pvalue
                  
          # Survival Plot
          - name: kmPlot
            title: '`Kaplan-Meier Curves - ${grouping}`'
            type: Image
            width: 700
            height: 500
            renderFun: .plotKM
            visible: (showPlot)
            requiresData: true
            clearWith:
                - outcome
                - grouping
                - timeVar
                - eventVar
                
    # Cox Regression Results
    - name: coxResults
      title: Cox Proportional Hazards
      type: Group
      visible: (performCox)
      items:
          # Model Summary
          - name: coxModelSummary
            title: Model Summary
            type: Table
            rows: 1
            clearWith:
                - covariates
                - outcome
            columns:
                - name: n
                  title: N
                  type: integer
                - name: events
                  title: Events
                  type: integer
                - name: concordance
                  title: Concordance
                  type: number
                - name: rsquared
                  title: R²
                  type: number
                - name: aic
                  title: AIC
                  type: number
                  
          # Coefficients
          - name: coxCoefficients
            title: Regression Coefficients
            type: Table
            rows: 0
            clearWith:
                - covariates
                - outcome
            columns:
                - name: term
                  title: Variable
                  type: text
                - name: coef
                  title: β
                  type: number
                - name: se
                  title: SE(β)
                  type: number
                - name: z
                  title: z
                  type: number
                - name: pvalue
                  title: p
                  type: number
                  format: zto,pvalue
                  
          # Hazard Ratios
          - name: hazardRatios
            title: Hazard Ratios
            type: Table
            rows: 0
            clearWith:
                - covariates
                - outcome
                - confidenceLevel
            columns:
                - name: term
                  title: Variable
                  type: text
                - name: hr
                  title: Hazard Ratio
                  type: number
                - name: hr_lower
                  title: Lower
                  superTitle: '`${confidenceLevel*100}% CI`'
                  type: number
                - name: hr_upper
                  title: Upper
                  superTitle: '`${confidenceLevel*100}% CI`'
                  type: number
                  
    # Model Diagnostics
    - name: diagnostics
      title: Model Diagnostics
      type: Group
      visible: (performDiagnostics)
      items:
          # Proportional Hazards Test
          - name: phTest
            title: Proportional Hazards Test
            type: Table
            rows: 0
            clearWith:
                - covariates
                - outcome
            columns:
                - name: variable
                  title: Variable
                  type: text
                - name: rho
                  title: ρ
                  type: number
                - name: chisq
                  title: χ²
                  type: number
                - name: pvalue
                  title: p
                  type: number
                  format: zto,pvalue
                  
          # Diagnostic Plots
          - name: diagnosticPlots
            title: Diagnostic Plots
            type: Image
            width: 800
            height: 600
            renderFun: .plotDiagnostics
            visible: (showDiagnosticPlots)
            requiresData: true

refs:
    - survival
    - survminer
    - ClinicoPathJamoviModule
    
...
```

### Example 3: Clinical Decision Analysis

```yaml
---
name: clinicaldecision
title: Clinical Decision Analysis
jrs: '1.1'

items:
    # Decision Tree Visualization
    - name: treeVisualization
      title: Decision Tree
      type: Image
      width: 800
      height: 600
      renderFun: .plotDecisionTree
      clearWith:
          - decisions
          - probabilities
          - costs
          - utilities
          
    # Expected Value Analysis
    - name: expectedValues
      title: Expected Values
      type: Table
      rows: 0
      clearWith:
          - decisions
          - probabilities
          - costs
          - utilities
      columns:
          - name: strategy
            title: Strategy
            type: text
          - name: expected_cost
            title: Expected Cost
            type: number
          - name: expected_utility
            title: Expected Utility
            type: number
          - name: net_benefit
            title: Net Benefit
            type: number
          - name: rank
            title: Rank
            type: integer
            
    # Cost-Effectiveness Analysis
    - name: costEffectiveness
      title: Cost-Effectiveness Analysis
      type: Table
      visible: (performCEA)
      rows: 0
      clearWith:
          - decisions
          - costs
          - utilities
          - willingnessToPay
      columns:
          - name: strategy
            title: Strategy
            type: text
          - name: incremental_cost
            title: Incremental Cost
            type: number
          - name: incremental_utility
            title: Incremental Utility
            type: number
          - name: icer
            title: ICER
            type: number
          - name: dominated
            title: Dominated
            type: text
            
    # Sensitivity Analysis Results
    - name: sensitivityResults
      title: Sensitivity Analysis
      type: Group
      visible: (performSensitivity)
      items:
          - name: tornadoDiagram
            title: Tornado Diagram
            type: Image
            width: 600
            height: 400
            renderFun: .plotTornado
            
          - name: sensitivityTable
            title: One-Way Sensitivity
            type: Table
            rows: 0
            columns:
                - name: parameter
                  title: Parameter
                  type: text
                - name: base_value
                  title: Base Value
                  type: number
                - name: low_value
                  title: Low Value
                  type: number
                - name: high_value
                  title: High Value
                  type: number
                - name: range
                  title: NMB Range
                  type: number

refs:
    - DecisionAnalysis
    - ClinicoPathJamoviModule
    
...
```

---

## Conclusion

This comprehensive guide provides everything needed to create professional, well-structured `.r.yaml` files for jamovi development. Key principles:

1. **Clear Structure**: Organize results logically from general to specific
2. **Dynamic Content**: Use variable substitution for context-sensitive titles
3. **Robust Synchronization**: Always use `clearWith` to maintain result integrity
4. **User-Focused Design**: Show essential results by default, advanced results conditionally
5. **Clinical Relevance**: Format numbers appropriately for clinical/scientific context

### Additional Resources

- [Official jamovi Results Definition Documentation](https://dev.jamovi.org/api_results-definition.html)
- [jamovi Results Elements Documentation](https://dev.jamovi.org/api_results-elements.html)
- [jamovi 28.3 Features (File, Text, Vector Images)](jamovi_module_patterns_guide.md#jamovi-283-features-file-text-vector-images) — including [Installing Current jmvtools and jmvcore](jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore)
- [Rendering Mode: raster vs vector](jamovi_plots_guide.md#rendering-mode-raster-vs-vector-jamovi-283)
- [ClinicoPath Module Examples](https://github.com/sbalci/ClinicoPathJamoviModule/tree/master/jamovi)

### Next Steps

After mastering `.r.yaml` files, explore:
- `.u.yaml` files for interface layout design
- `.b.R` files for R implementation that populates results
- Integration patterns between all jamovi module components

This guide establishes the foundation for creating publication-quality analysis results that serve researchers and clinicians effectively.

---

## Upstream reference corrections (dev.jamovi.org `5205396`, 2026-12-23)

- **`Notice` is not declared in `.r.yaml`.** The upstream `api/notice` page was rewritten: notices are created in R (`jmvcore::Notice$new(options=, name=, type=)`, then `self$results$insert(pos, notice)`; each needs a unique `name`; methods `setContent()` and `set(type, content)`; `ERROR` if no type). This now agrees with our empirical result that `type: Notice` does not compile (jamovi-compiler 29.3 results enum: `Table, Group, Array, Image, Preformatted, Text, Html, Svg, State, Property, Output, Notification, Action`). See [notices guide](jamovi_notices_guide.md).
- **`Array` takes `template:`** (not `items:`) for the element definition; `items: (option)` may additionally bind one element per value of an option. Keys come from `addRow(rowKey=)`; `columns: []` compiles, but then the table has no columns until the run ends: declare them, or add them in `.init()` when the options decide them (review guide, section 32).
- **Versions:** `jrs: '1.1'`, and the `.a.yaml` `jas: '1.2'`, as we already use.
- **Cell-addressing methods** (`setRow`, `setCell`, ...): always name `rowKey=` or `rowNo=`, as upstream now stresses; `Output` `setValues(values, key, index)`, `setTitle(title, index)`, `setDescription(description, index)`.

