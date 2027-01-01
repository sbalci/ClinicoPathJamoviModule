# The Complete Guide to Creating and Managing Tables in jamovi Development

This is the definitive, comprehensive guide to creating, defining, and managing tables in jamovi module development. Tables are fundamental for presenting statistical results in a professional, structured format. This guide covers everything from basic table definitions to advanced population techniques and clinical applications.

## Table of Contents

1. [Introduction: The jamovi Table Architecture](#1-introduction-the-jamovi-table-architecture)
2. [Table Definition in .r.yaml Files](#2-table-definition-in-ryaml-files)
3. [Table Population in .b.R Files](#3-table-population-in-br-files)
4. [Column Types and Formatting](#4-column-types-and-formatting)
5. [Advanced Table Features](#5-advanced-table-features)
6. [Table State Management and Performance](#6-table-state-management-and-performance)
7. [HTML Tables and Custom Content](#7-html-tables-and-custom-content)
8. [Clinical and Research Table Patterns](#8-clinical-and-research-table-patterns)
9. [Dynamic Tables and Conditional Display](#9-dynamic-tables-and-conditional-display)
10. [Best Practices and Design Principles](#10-best-practices-and-design-principles)
11. [Complete Examples](#11-complete-examples)

---

## 1. Introduction: The jamovi Table Architecture

### The Two-File Table System

Creating tables in jamovi follows a coordinated two-file architecture:

1. **`.r.yaml` file** - **Table Structure Definition**
   - Defines table schema, columns, and metadata
   - Acts as the blueprint for table creation
   - Specifies data types, formatting, and visibility conditions

2. **`.b.R` file** - **Table Population and Logic**
   - Contains R code to populate tables with data
   - Implements statistical calculations and data processing
   - Manages table state and dynamic updates

### Table Integration with jamovi Module Components

Tables integrate seamlessly with other module components:

- **`.a.yaml`** - Options control table content and visibility
- **`.u.yaml`** - UI elements trigger table updates
- **`.r.yaml`** - Tables work alongside plots and other results

### Table Compilation Process

```
.r.yaml definition → jamovi compiler → Table object → .b.R population → User interface
```

---

## 2. Table Definition in .r.yaml Files

### Basic Table Structure

Every table in jamovi is defined as a result item of type `Table`:

```yaml
- name: myAnalysisTable
  title: Statistical Analysis Results
  type: Table
  rows: 0
  columns:
    - name: variable
      title: "Variable"
      type: text
    - name: estimate
      title: "Estimate"
      type: number
    - name: pvalue
      title: "p-value"
      type: number
      format: zto,pvalue
  clearWith:
    - analysisMethod
    - selectedVariables
  visible: true
```

### Core Table Properties

#### `name` (Required)
- **Type**: String
- **Purpose**: Unique identifier for the table
- **Usage**: Referenced in `.b.R` file as `self$results$tableName`
- **Rules**: Must be valid R identifier (no spaces, numbers, special characters)

```yaml
name: medianSurvivalTable    # Good
name: median-survival-table  # Bad - contains hyphens
name: 1stTable              # Bad - starts with number
```

#### `title` (Required)

Never `''`, also when the table is the only item under a heading. An exported or copied table carries no
heading, only its title (`check_untitled_tables`, **FAIL**).
- **Type**: String
- **Purpose**: Display title shown above the table
- **Features**: Supports dynamic content using `${}` syntax
- **Examples**:

```yaml
title: "Summary Statistics"                           # Static title
title: "Survival Analysis Results"                    # Static descriptive title
title: "`Median Survival - ${explanatory}`"          # Dynamic with variable
title: "`Cox Regression for ${outcome} vs ${covariates}`"  # Multiple variables
```

#### `type` (Required)
- **Value**: Must be `Table`
- **Purpose**: Identifies this result item as a table

#### `rows` (Required)
- **Type**: Integer
- **Purpose**: Initial number of rows in table
- **Common Practice**: Use `rows: 0` for dynamic tables where row count depends on data
- **Fixed Tables**: Use specific number for tables with predetermined structure

```yaml
rows: 0        # Dynamic - row count determined by data
rows: 5        # Fixed - exactly 5 rows always
rows: 1        # Single-row summary table
```

### Column Definitions

#### Basic Column Properties

Each column is defined as a dictionary with required and optional properties:

```yaml
columns:
  - name: columnName      # Required - unique identifier
    title: "Display Name" # Required - header text
    type: text           # Required - data type
    format: zto,pvalue   # Optional - only for a p-value, a 0-1 value or a percentage
    superTitle: "Group"  # Optional - spanning header
    visible: true        # Optional - conditional visibility
```

#### Column Data Types

##### `text` Type
For categorical data, labels, and string content:

```yaml
- name: variable_name
  title: "Variable"
  type: text
```

**Use Cases**:
- Variable names and labels
- Factor levels and categories
- Text descriptions and notes
- Formatted statistical results as strings

Not to be confused with `type: Text` (capital T), the separate jamovi 28.3+ results element for Markdown prose — see [`Text`](jamovi_r_yaml_guide.md#text-jamovi-283).

##### `integer` Type
For whole numbers and count data:

```yaml
- name: sample_size
  title: "N"
  type: integer
```

**Use Cases**:
- Sample sizes and counts
- Number of events or observations
- Degrees of freedom
- Time periods (years, months)

##### `number` Type
For continuous numerical data:

```yaml
- name: mean_value
  title: "Mean"
  type: number
```

**Use Cases**:
- Statistical estimates and coefficients
- p-values and confidence intervals
- Percentages and proportions
- Measurement values

### Column Formatting Options

#### The token grammar — read this before writing any `format:`

`format:` is a **comma-separated list of exact tokens**. Both sides of jamovi parse it
the same way, and both do exact membership on the split result:

```r
# jmvcore, Column$initialize
private$.format <- strsplit(format, ",", fixed = TRUE)[[1]]
# ... and then, in .measure() and .cellForPrint():
zto <- ("zto" %in% private$.format)
```

```js
// jamovi client, results renderer
let w = []; if (I !== "") w = I.split(",");
... w.includes("zto") ... w.includes("pvalue") ... w.includes("pc") ... w.includes("log10")
```

The complete valid set:

| token | effect |
|---|---|
| `zto` | value is bounded 0–1: strip the leading zero, never use scientific notation |
| `pvalue` | render as a p-value (`< .001` below the displayed precision) |
| `pc` | render as a percentage |
| `log10` | the stored value is a log10; exponentiate before display |

**`dp:N` and `sf:N` do nothing.** The compiler accepts them and this guide used to list them, but the client never
reads them: decimals come only from the user's Number format setting (read in the 28.3, 28.13 and 29.0.1 clients;
2026-12-29 OncoPath [LOW], 13 columns). Write neither. `check_inert_formats` fails on a shipped one.

Anything else is **dropped in silence**. There is no error, no warning, and no visible
difference in the `.r.yaml` — the column simply renders unformatted, and it will look
plausible enough that nobody notices.

**A separator that is not a comma is the trap.** `zto:4` reads like "zto with 4
decimal places". It is one token, spelled `zto:4`, and `"zto" %in% "zto:4"` is `FALSE`:

```r
for (f in c("zto", "zto,pvalue", "zto:4", "zto3", "zto;pvalue", "zto,p:.3")) {
  toks <- strsplit(f, ",", fixed = TRUE)[[1]]
  cat(sprintf("%-12s -> [%s]  zto=%s pvalue=%s\n", f, paste(toks, collapse = "|"),
      "zto" %in% toks, "pvalue" %in% toks))
}
# zto          -> [zto]           zto=TRUE  pvalue=FALSE
# zto,pvalue   -> [zto|pvalue]    zto=TRUE  pvalue=TRUE     <- correct
# zto:4        -> [zto:4]         zto=FALSE pvalue=FALSE    <- zto lost
# zto3         -> [zto3]          zto=FALSE pvalue=FALSE    <- zto lost
# zto;pvalue   -> [zto;pvalue]    zto=FALSE pvalue=FALSE    <- BOTH lost
# zto,p:.3     -> [zto|p:.3]      zto=TRUE  pvalue=FALSE    <- p-value lost
```

| written | what jamovi sees | meant |
|---|---|---|
| `zto:4` | one unknown token | `zto` |
| `zto3` | one unknown token | `zto` |
| `zto(3)` | one unknown token | `zto` |
| `zto;pvalue` | one unknown token | `zto,pvalue` |
| `zto:pvalue` | one unknown token | `zto,pvalue` |
| `zto,p:.3` | `zto` kept, `p:.3` unknown | `zto,pvalue` |
| `currency` / `proportion` / `percent` | unknown | `pc` (there is no currency token) |

This cost this module 519 columns before anyone noticed, because the rest of this
section documented the tokens without ever naming the separator. `python3
tools/release_gate.py` now runs `check_column_formats` over every `.r.yaml` and fails
on a shipped analysis.

**The user's setting always wins.** Decimals come from the number format the user sets once
in jamovi. A column cannot override it, and a number formatted in R to get around it
disagrees with every other table in the document.

**A percentage is a proportion with `format: pc`.** Store 0.825, not 82.5 and not `"82.5%"`,
and leave "%" out of the title. An estimate with its interval is three columns, not
`"82.5% (70.1, 91.3)"`. A table whose single value column mixes percentages with counts can
have only one format, so there the value stays 82.5 and the row label carries the "%".
Changing a published column from 82.5 to 0.825 changes what scripts read: say so in
`NEWS.md`. Gates: `check_percent_titles`, `check_text_percentages` (both **FAIL**).

#### Number Format Patterns

##### `zto` - a value that cannot leave 0 to 1
```yaml
format: zto        # a kappa, an AUC, Cramér's V, a probability
```

Write `zto` only for a quantity that is **always** between 0 and 1. A mean, a difference, a ratio, a test
statistic, Cohen's d or their confidence limits have no `format:` at all: jamovi already applies the user's
number format, and `zto` turns off scientific notation, which a value such as 0.00001 or 1200000 needs. This guide
used to show `zto` as the standard number format, and `jjridges` was built that way (2026-12-29 jjstatsplot [LOW],
11 columns). `check_zto_unbounded` (**FAIL**).

##### `pc` - Percentage Format
```yaml
format: pc         # 0.1234 → 12.3%
format: pc         # 0.0567 → 5.7%
```

##### `pvalue` - P-value Format
```yaml
format: zto,pvalue # 0.0001 → < 0.001
format: zto,pvalue # 0.045 → 0.045
```

#### Advanced Formatting Examples

```yaml
# Confidence interval columns: no format, the user's number format applies
- name: ci_lower
  title: "Lower"
  superTitle: "95% CI"
  type: number
- name: ci_upper
  title: "Upper"
  superTitle: "95% CI"
  type: number

# Percentage with specific precision
- name: survival_rate
  title: "5-Year Survival"
  type: number
  format: pc

# P-values with proper formatting
- name: log_rank_p
  title: "Log-Rank p"
  type: number
  format: zto,pvalue
```

### Column Grouping with superTitle

Create spanning headers that group related columns:

```yaml
columns:
  - name: variable
    title: "Variable"
    type: text
  
  # Confidence interval group
  - name: estimate
    title: "Estimate"
    type: number
  - name: ci_lower
    title: "Lower"
    superTitle: "95% Confidence Interval"
    type: number
  - name: ci_upper
    title: "Upper"
    superTitle: "95% Confidence Interval"
    type: number
  
  # Statistical test group
  - name: statistic
    title: "Statistic"
    superTitle: "Test Results"
    type: number
    format: zto
  - name: p_value
    title: "p-value"
    superTitle: "Test Results"
    type: number
    format: zto,pvalue
```

### Table Metadata and State Management

#### `clearWith` Property
Specifies which options trigger table clearing and recalculation:

```yaml
clearWith:
  - outcome          # Clear when outcome variable changes
  - explanatory      # Clear when explanatory variable changes
  - analysisMethod   # Clear when analysis method changes
  - includeCI        # Clear when confidence interval option changes
```

#### `visible` Property
Controls when tables are displayed:

```yaml
visible: true                    # Always visible
visible: false                   # Never visible (for debugging)
visible: (performAnalysis)       # Conditional on boolean option
visible: (method:survival)       # Conditional on specific list value
visible: (outcome && covariates) # Multiple conditions
```

#### `refs` Property
Links to external packages or references:

```yaml
refs:
  - survival      # Links to survival package documentation
  - survminer     # Links to survminer package
  - finalfit      # Links to finalfit package
```

---

## 3. Table Population in .b.R Files

### Accessing Tables

Tables defined in `.r.yaml` are accessed in `.b.R` files through the results object:

```r
# Access a table by its name
medianTable <- self$results$medianTable
survivalTable <- self$results$survivalTable
coxTable <- self$results$coxTable
```

### FIRST: decide whether the rows belong in `.init()` or `.run()`

**[MEDIUM] — raised by the jamovi library reviewer against four of five modules.**

jamovi builds results in two phases, and **where you declare a table's structure
decides what the user sees while the analysis runs**. A table declared `rows: 0`
and filled with `addRow()` from `.run()` first appears empty, then visibly
restructures once computation finishes — a jump on every single run. Declaring
the structure up front means the table appears complete and only the values fill
in.

#### The test

> Does the **row set** depend on a computed result, or only on options and data shape?

| Row set depends on | Where it belongs |
|---|---|
| Nothing — always the same rows | `.init()` (or `rows: N` in `.r.yaml`) |
| Option values (one row per selected variable) | `.init()` |
| Data shape (numeric vs categorical variable) | `.init()` |
| The **levels of a factor**, or pairs of levels | `.init()`: `levels()` is known before the run |
| A **computed result** — computed bins, pairs that turn out significant, RECIST categories actually present in the data | `.run()`, correct as is |

Real examples the reviewer flagged: `checkdata`'s `missingVals` (always exactly
four rows), `benford`'s `summary` (always rowKeys 1–6), `venn`'s `summary` (one
row per selected variable), `crosstable`'s `tab` (one row per `vars` entry),
`sequentialtests`' `cost_analysis_table` (always Test 1 / Test 2 / Total),
`diagnosticmeta`'s `bivariateresults` (always sensitivity / specificity / plr /
nlr / dor).

Real examples the reviewer explicitly did **not** flag: `agepyramid`'s
`pyramidTable`, `categorize`'s break and frequency tables, `chisqposttest`'s
`posthocTable`, `waterfall`'s `summaryTable`. Those have genuinely
result-dependent structure.

#### The pattern

```r
.init = function() {
    table <- self$results$missingVals
    table$addRow(rowKey = "total_obs",      values = list(metric = .("Total observations")))
    table$addRow(rowKey = "missing_vals",   values = list(metric = .("Missing values")))
    table$addRow(rowKey = "complete_cases", values = list(metric = .("Complete cases")))
    table$addRow(rowKey = "unique_vals",    values = list(metric = .("Unique values")))
},

.run = function() {
    ...
    table <- self$results$missingVals
    table$setRow(rowKey = "total_obs",      values = list(value = n_total))
    table$setRow(rowKey = "missing_vals",   values = list(value = n_missing))
    table$setRow(rowKey = "complete_cases", values = list(value = n_complete))
    table$setRow(rowKey = "unique_vals",    values = list(value = n_unique))
}
```

> **`setRow()` on a rowKey that does not exist throws.** Every key you `setRow()`
> in `.run()` must be created in `.init()` on **every** path that reaches it. If a
> row is genuinely conditional, create it unconditionally in `.init()` and leave
> it blank rather than skipping it.

#### `setRow()` matches rowKeys with `identical()` — attributes count

This is the trap that actually bit. `jmvcore::Table$setRow()` finds the row with
`base::identical()`, so the key must match in **type and attributes**, not just in
printed value:

```r
key <- c(num = "num")          # a NAMED character
identical(key, "num")          # FALSE
tab$setRow(rowKey = key, ...)  # Error: rowKey 'num' not found  -> aborts the analysis
```

A named character is easy to produce by accident — `mapping[name]` (single
bracket) keeps the name, `mapping[[name]]` drops it. Likewise `1` is not
`identical()` to `1L`, so an integer key created in `.init()` will not match a
double literal in `.run()`.

Defensive habits:

- Build keys with `unname(as.character(x))` in `.init()`.
- Use `[[` not `[` in any helper that resolves a display name.
- Use `1L`, not `1`, for integer rowKeys on both sides.

**None of this is visible to a parse check, a grep, or a schema-consistency
test.** It aborts on the happy path at runtime. Any table whose rows move into
`.init()` needs a test that actually *runs* the analysis and asserts `rowCount` —
see `tests/testthat/test-zzz-init-row-structure-runtime.R`.

#### Checking it: `release_gate.py` → `check_init_row_structure`

A bare `grep "addRow(rowKey"` is useless here — 620 hits umbrella-wide, almost all of
them one extra *conditional* row added to a table that already has an `.init()`
skeleton, which is fine and does not blink. The gate asks the question at the **table**
level instead: no `rows:` in the `.r.yaml`, nothing reachable from `.init()` names the
table, and every `addRow()` it gets uses a literal string `rowKey`. That is 1 shipped
hit across all five modules (2026-09-23).

It is **blind to a loop index** — `for (i in 1:nrow(res)) tbl$addRow(rowKey = i, ...)`
over a result whose length is always the same. That is the exact shape the 2026-09-16
meddecide audit found in `decision.b.R` (an `epiR::epi.tests()` table that is always
LR+, LR-, DOR, Youden, NNDx). When you write a loop like that, answer the question in
the table above yourself; the check will not do it for you.

#### One row per selected variable: `check_option_rows_in_run`

The commonest leftover is a loop over an option, or over the list of selected markers or their pairs, with
`addRow()` inside a compute function. Round 11 (2026-12-29 meddecide [MEDIUM]) found 26 such sites, the fifth
round to raise the class. The gate now fails on them. Lay the rows once, and fill them in place:

```r
.markers = function() self$options$dependentVars      # one place decides the keys

.init = function() {
    for (v in private$.markers())
        self$results$aucTable$addRow(rowKey = v, values = list(marker = v))
},

.run = function() {
    ...
    for (v in private$.markers()) {
        fit <- fits[[v]]
        if (is.null(fit)) {                            # the row stays and says why
            self$results$aucTable$setRow(rowKey = v, values = list(auc = "", lower = "", upper = ""))
            self$results$aucTable$addFootnote(rowKey = v, "marker", .("Not computed: every value is the same."))
        } else
            self$results$aucTable$setRow(rowKey = v, values = fit)
    }
}
```

- A blank cell is `""`. `NA_real_` prints as `NaN`.
- Group rows, and rows for pairs of groups, come from `levels()` of the grouping variable. jamovi calls `.init()` with
  the levels but no rows. An empty level keeps its row, blank, with a footnote. This guide used to call factor-level
  pairs a computed result; the reviewer disagreed (2026-12-29 jjstatsplot [MEDIUM], six analyses).
  `check_level_rows_in_run` (**FAIL**).
- Cap the number of rows where a user can pick an identifier as the group (200 in `raincloud` and `hullplot`), and
  list only the groups that have data above the cap.
- A table whose rows really are computed says so at the call: `# rows-in-run: <why>`.
- If `.run()` can be called again on the same object (R users, tests), clear with the same helper that lays the
  rows, so the two never disagree.
- Rows ordered by a computed value (a ranking) belong in `.run()`.

#### A list of numbers in HTML is a table

`<li>Group A: 2 outliers</li>` is a table without columns: it cannot be sorted, copied as a grid or read with `$asDF`.
Give it a `type: Table` with a label column and one typed column for each kind of number. When one list mixes a count, a
decimal and a name (degree 4, held by node B), use `count: integer`, `value: number` and `details: text`, and write `""`
in the cells that do not apply. Sentences that interpret the numbers stay in an Html item below it. If the item keeps its
name, a file saved by the old version opens with the table empty and fills it on the next run; scripts that read
`$content` must change, so ask the author and write it in `NEWS.md`. `check_html_number_lists` (**FAIL**;
2026-12-29 jjstatsplot [MEDIUM]).

#### `deleteRows()` at the top of a population method is a tell

It exists to stop rows accumulating across runs, and it becomes unnecessary once
the rows are created once in `.init()` — jamovi rebuilds the results skeleton
from the schema on every run anyway.

#### Don't push numbers through a `type: text` column

Summary tables that declare `value` as `type: text` and feed it `as.character()`, `format()`,
`.fmtNum()`, or `paste0(round(x, 1), "%")` give up jamovi's global decimal-places setting and
right-alignment (`tools/release_gate.py` `check_text_number_cells`, **FAIL**). Split mixed
key-value summary tables into typed columns (`count: integer`, `value: number`,
`percentage: number` with `format: pc`, and `details: text` for genuinely non-numeric rows such as
group names or range strings) and pass raw unrounded numbers.

**Blank cells in split typed columns (`""` vs `NA_real_`):** pass `""` — not `NA_real_` — for
inapplicable cells in `type: number` and `type: integer` columns. Verified via `asProtoBuf()`:
`NA_real_` serialises to `d: nan` (displaying literal `NaN` in jamovi's UI), whereas `""`
serialises to `s: ""` (blank in the UI and `NA` in `$asDF`). Also remember: `Table$new(rows = 1)`
does not populate rows until `addRow()` runs in `.init()`; `Table$addFootnote()` attaches to a
specific cell (`Table$setNote()` is for table-wide notes); and `Table$rowCount` returns a `double`
(use `expect_equal()`, not `expect_identical(..., 1L)`).

**Checking what the user sees (2026-12-06).** The rule holds for *every* numeric column, not only
split summary tables. An untestable statistic (skewness for n < 3, Shapiro-Wilk on a constant
group, a non-estimable pairwise p) is the usual source, and it reaches the cell as `NA_real_`
through a variable, so no static check sees it. An assertion on `$asDF` cannot catch it either:
`expect_false(any(is.nan(df$p)))` tells R's `NA` from `NaN`, but jamovi prints `NaN` for both.
The 2026-12-05 `raincloud` migration passed exactly that assertion and showed 9 `NaN` cells for two
constant groups. Check the cell values, and the wire format with a positive control:

```r
# every visible cell of every visible table: a double NA is a "NaN" on screen
for (col in tbl$columns) if (isTRUE(col$visible)) for (i in seq_len(tbl$rowCount)) {
  v <- tbl$getCell(col$name, rowNo = i)$value
  expect_false(is.double(v) && length(v) == 1 && is.na(v), info = paste(col$name, i))
}
# wire format (helper-protobuf.R binds RProtoBuf outside the engine)
local_jamovi_protobuf()
expect_false(grepl("d: nan", as.character(tbl$asProtoBuf()), fixed = TRUE))
```

Use an edge fixture that actually makes the statistic untestable; a happy-path fixture has no NA
to find. The fix is `""` plus `addFootnote()` on that cell (in that order: `setRow()`/`setCell()`
clear footnotes). A `NULL` cell is sent as MISSING, which the 28.13 client renders as `"."`
rather than a blank (read from `resultsview-*.js`, not yet observed in the app).

Cover each route that creates a missing statistic. For the Round 10 follow-up, `jjsegmentedtotalbar`
needed separate 2 × 2 and larger Fisher tables. Its 2 × 2 odds ratio and the p-value remained
numeric while the inapplicable cells became blank. `advancedraincloud` needed identical inputs and
`jjridges` needed constant groups to exercise their separate comparison paths. See the
[jjstatsplot audit follow-up](jamovi_library_review_guide.md#round-10-follow-up-2026-12-08).

### Table Population Methods

#### Method 1: `addRow()` - Row-by-Row Addition

Most common method for populating tables with data:

```r
# Basic addRow usage
medianTable <- self$results$medianTable

# Add single row with named list
medianTable$addRow(
    rowKey = 1, 
    values = list(
        factor = "Treatment A",
        records = 45,
        events = 12,
        median = 24.5,
        ci_lower = 18.2,
        ci_upper = 30.8
    )
)

# Add rows from data frame
results_df <- data.frame(
    factor = c("Treatment A", "Treatment B", "Control"),
    records = c(45, 52, 48),
    events = c(12, 18, 25),
    median = c(24.5, 18.3, 12.1),
    ci_lower = c(18.2, 14.1, 8.9),
    ci_upper = c(30.8, 22.5, 15.3)
)

# Loop through data frame
for (i in seq_len(nrow(results_df))) {
    medianTable$addRow(
        rowKey = i, 
        values = as.list(results_df[i, ])
    )
}
```

#### Method 2: `setRow()` - Direct Row Setting

Set entire row at specific position:

```r
# Set row at specific position
coxTable$setRow(
    rowNo = 1,
    values = list(
        variable = "Age",
        hazard_ratio = 1.05,
        ci_lower = 1.01,
        ci_upper = 1.09,
        p_value = 0.023
    )
)

# Set row with row key
coxTable$setRow(
    rowKey = "age_variable",
    values = list(
        variable = "Age",
        hazard_ratio = 1.05,
        ci_lower = 1.01,
        ci_upper = 1.09,
        p_value = 0.023
    )
)
```

#### Method 3: `setCell()` - Individual Cell Updates

Update specific cells within existing rows:

```r
# Set individual cell values
diagnosticTable$setCell(
    rowKey = 1,
    col = "sensitivity",
    value = 0.856
)

diagnosticTable$setCell(
    rowKey = 1,
    col = "specificity",
    value = 0.924
)

# Update multiple cells for the same row
row_key <- "roc_analysis"
diagnosticTable$setCell(rowKey = row_key, col = "auc", value = 0.89)
diagnosticTable$setCell(rowKey = row_key, col = "ci_lower", value = 0.81)
diagnosticTable$setCell(rowKey = row_key, col = "ci_upper", value = 0.97)
```

### Advanced Population Patterns

#### Populating from Statistical Results

```r
# Example: Cox regression results
library(survival)

# Perform analysis
cox_model <- coxph(Surv(time, status) ~ age + sex + ph.ecog, data = lung)
cox_summary <- summary(cox_model)

# Extract results
coefficients <- cox_summary$coefficients
conf_int <- cox_summary$conf.int

# Populate table
coxTable <- self$results$coxTable

for (i in seq_len(nrow(coefficients))) {
    variable_name <- rownames(coefficients)[i]
    
    coxTable$addRow(
        rowKey = i,
        values = list(
            variable = variable_name,
            coefficient = coefficients[i, "coef"],
            hazard_ratio = coefficients[i, "exp(coef)"],
            se = coefficients[i, "se(coef)"],
            z_score = coefficients[i, "z"],
            p_value = coefficients[i, "Pr(>|z|)"],
            ci_lower = conf_int[i, "lower .95"],
            ci_upper = conf_int[i, "upper .95"]
        )
    )
}
```

#### Conditional Table Population

```r
# Only populate if specific options are selected
if (self$options$performSurvivalAnalysis) {
    
    # Perform survival analysis
    surv_fit <- survfit(Surv(time, status) ~ group, data = mydata)
    surv_summary <- summary(surv_fit, times = c(12, 36, 60))
    
    # Populate survival table
    survTable <- self$results$survivalTable
    
    # Check if results exist
    if (!is.null(surv_summary$strata)) {
        for (i in seq_along(surv_summary$time)) {
            survTable$addRow(
                rowKey = i,
                values = list(
                    group = surv_summary$strata[i],
                    time = surv_summary$time[i],
                    n_risk = surv_summary$n.risk[i],
                    n_event = surv_summary$n.event[i],
                    survival = surv_summary$surv[i],
                    ci_lower = surv_summary$lower[i],
                    ci_upper = surv_summary$upper[i]
                )
            )
        }
    }
}
```

#### Error Handling in Table Population

```r
# Robust table population with error handling
tryCatch({
    
    # Attempt statistical analysis
    model_results <- performComplexAnalysis(data)
    
    # Clear any existing rows
    analysisTable$deleteRows()
    
    # Populate with new results
    if (!is.null(model_results) && nrow(model_results) > 0) {
        for (i in seq_len(nrow(model_results))) {
            analysisTable$addRow(
                rowKey = i,
                values = list(
                    parameter = model_results$parameter[i],
                    estimate = model_results$estimate[i],
                    std_error = model_results$se[i],
                    p_value = model_results$p_value[i]
                )
            )
        }
    } else {
        # Add placeholder row if no results
        analysisTable$addRow(
            rowKey = 1,
            values = list(
                parameter = "No results",
                estimate = NA,
                std_error = NA,
                p_value = NA
            )
        )
    }
    
}, error = function(e) {
    # Handle errors gracefully
    analysisTable$addRow(
        rowKey = 1,
        values = list(
            parameter = paste("Error:", e$message),
            estimate = NA,
            std_error = NA,
            p_value = NA
        )
    )
})
```

---

## 4. Column Types and Formatting

### Text Columns

#### Basic Text Display
```yaml
- name: variable_label
  title: "Variable"
  type: text
```

#### Estimates with an Interval: Number Columns, Not One Text Cell

A cell such as `"1.45 (1.10-1.92, p=0.009)"` cannot be sorted, ignores the user's number format and is hard to
export. Give the ratio, each limit and the p-value a column of its own (review guide, section 32):

```yaml
- name: hr
  title: "HR"
  type: number
- name: lower
  title: "Lower"
  superTitle: "95% Confidence Interval"
  type: number
- name: upper
  title: "Upper"
  superTitle: "95% Confidence Interval"
  type: number
- name: p
  title: "p"
  type: number
  format: zto,pvalue
- name: HR_text               # optional: the publication style, for copying
  title: "HR (95% CI, p)"
  type: text
  visible: (combinedText)     # a checkbox, off by default
```

```r
coxTable$addRow(rowKey = i, values = list(
    hr = fit$hr[i], lower = fit$lower[i], upper = fit$upper[i], p = fit$p[i],   # unrounded
    HR_text = text[i]))
coxTable$setRow(rowKey = reference, values = list(hr = "", lower = "", upper = "", p = ""))  # "" is blank, NA prints NaN
coxTable$addFootnote(rowKey = reference, col = "hr", note = .("Reference level"))
```

### Numeric Columns

#### Integer Columns for Counts
```yaml
- name: sample_size
  title: "N"
  type: integer

- name: events
  title: "Events"
  type: integer

- name: degrees_freedom
  title: "df"
  type: integer
```

#### Number Columns for Continuous Data
```yaml
- name: mean_value
  title: "Mean"
  type: number

- name: standard_error
  title: "SE"
  type: number
  format: zto

- name: confidence_level
  title: "CI Level"
  type: number
  format: pc
```

### Specialized Formatting

#### P-value Formatting
```yaml
# P-values with proper scientific notation
- name: p_value
  title: "p-value"
  type: number
  format: zto,pvalue
```

Results in display:
- `0.045` → `0.045`
- `0.0001` → `< 0.001`
- `0.99` → `0.990`

#### Percentage Formatting
```yaml
# Percentages with automatic % symbol
- name: survival_rate
  title: "5-Year Survival"
  type: number
  format: pc
```

Results in display:
- `0.856` → `85.6%`
- `0.12` → `12.0%`
- `1.0` → `100.0%`

#### Unbounded Numbers
```yaml
# No format: decimals follow the user's Number format setting
- name: coefficient
  title: "β"
  type: number

- name: odds_ratio
  title: "OR"
  type: number
```

### Complex Column Patterns

#### Confidence Interval Pairs
```yaml
# Paired columns for confidence intervals
- name: estimate
  title: "Estimate"
  type: number
  format: zto

- name: ci_lower
  title: "Lower"
  superTitle: "95% Confidence Interval"
  type: number
  format: zto

- name: ci_upper
  title: "Upper"
  superTitle: "95% Confidence Interval"
  type: number
  format: zto
```

#### Statistical Test Results
```yaml
# Complete statistical test reporting
- name: test_statistic
  title: "Statistic"
  superTitle: "Test Results"
  type: number
  format: zto

- name: degrees_freedom
  title: "df"
  superTitle: "Test Results"
  type: integer

- name: p_value
  title: "p-value"
  superTitle: "Test Results"
  type: number
  format: zto,pvalue

- name: effect_size
  title: "Effect Size"
  superTitle: "Test Results"
  type: number
  format: zto
```

---

## 5. Advanced Table Features

### Table Footnotes and Annotations

#### Adding Footnotes
```r
# Add footnote to explain methods or assumptions
pairwiseTable$setNote(
    key = "adjustment_method",
    note = paste0("p-value adjustment method: ", self$options$padjustmethod)
)

# Add footnote about missing data
analysisTable$setNote(
    key = "missing_data",
    note = sprintf("Analysis excludes %d observations with missing data", 
                   n_missing)
)

# Add footnote about statistical methods
survivalTable$setNote(
    key = "methods",
    note = "Survival estimates calculated using Kaplan-Meier method"
)
```

#### Multiple Footnotes
```r
# Multiple footnotes for complex tables
table <- self$results$complexAnalysisTable

table$setNote("method", "Analysis performed using Cox proportional hazards model")
table$setNote("assumptions", "Proportional hazards assumption tested and satisfied")
table$setNote("missing", sprintf("Complete case analysis: %d/%d observations used", 
                                n_complete, n_total))
table$setNote("ci", "Confidence intervals calculated using profile likelihood")
```

#### Formatting Notes (Limited HTML)

`setNote()` renders a **small, fixed subset of HTML tags**. (jamovi's original intention
was Markdown, but because many modules were already embedding HTML in notes, the
developers settled on a short allow-list of HTML tags instead.) As of the current jamovi
version, only these inline tags are honored:

| Tag | Effect |
| --- | --- |
| `<i>`, `<em>` | italic |
| `<b>`, `<strong>` | bold |
| `<sub>` | subscript |
| `<sup>` | superscript |

**Paragraph / line breaks:** use **two newlines** (`\n\n`, i.e. a blank line) for a
paragraph break. A single `\n` is collapsed like ordinary HTML whitespace and does *not*
produce a visible break.

Any other HTML (links, lists, headings, tables, colours, `<br>`, etc.) is **not** in the
allow-list - do not rely on it.

```r
# Bold / italic emphasis
table$setNote("method", "Estimates from <i>Cox</i> proportional hazards regression")
table$setNote("warn",   "<b>Caution:</b> fewer than 10 events per variable")

# Subscript / superscript (e.g. units, chemical formulae, math notation)
table$setNote("units", "Concentration in mg/cm<sup>2</sup>; baseline at t<sub>0</sub>")

# Paragraph break: TWO newlines (a single \n is collapsed)
table$setNote("multiline", paste0(
    "Complete-case analysis.\n\n",   # <- blank line => paragraph break
    "Confidence intervals use the profile likelihood."
))
```

This limited-HTML support applies only to table footnotes set with `setNote()`.
`jmvcore::Notice` content is plain text, and a `type: Text` element (jamovi 28.3+) is
Markdown; all four renderers are compared in
[Which Text Renderer?](jamovi_notices_guide.md#which-text-renderer-notice-setnote-html-or-text).

A note moved into `Text` must be escaped, because `*` and `_` are Markdown syntax there:

```r
table$setNote("sig", "* p < .05; ** p < .01")                    # setNote: literal
self$results$summary$setContent("\\* p < .05; \\*\\* p < .01")  # Text: escaped
```

### Dynamic Column Addition

#### Counts by two factors: one integer column per level

Never one row per cell with a row-level and a column-level column: a 3 x 3 table becomes nine rows
(`check_cell_lists`, **FAIL**). For several statistics per cell, name the columns `1[observed]`, `1[expected]`,
`1[residual]` as jmv's `conttables` does: jamovi stacks them as rows, and each keeps its own number format.
`chisqposttest` is the worked example.

A cross-tabulation is a grid. Add a column for each level of the second factor in `.init()`, where the levels are
already known, and put the variable's name over them. Fill the counts in `.run()`:

```r
.init = function() {
    tbl <- self$results$crosstab
    tbl$getColumn("row")$setTitle(rows)                      # first variable over the row labels
    for (lv in levels(self$data[[cols]]))
        tbl$addColumn(name = paste0("n_", lv), title = lv, type = "integer", superTitle = cols)
    for (lv in levels(self$data[[rows]]))
        tbl$addRow(rowKey = lv, values = list(row = lv))
},
.run = function() {
    tbl <- self$results$crosstab
    counts <- table(self$data[[rows]], self$data[[cols]])
    for (lv in rownames(counts))
        tbl$setRow(rowKey = lv, values = stats::setNames(as.list(counts[lv, ]), paste0("n_", colnames(counts))))
}
```

Never `paste(colnames(counts), counts[i, ], sep = ": ", collapse = ", ")`. That puts "Benign: 38, EIN: 6" into one
text cell: the diagonal cannot be seen, and Excel receives text (2026-12-29 OncoPath [MEDIUM]).
`check_joined_counts` (**FAIL**).

#### Adding Columns Programmatically
```r
# Add column based on user options
if (self$options$showConfidenceIntervals) {
    analysisTable$addColumn(
        name = "ci_lower",
        title = "Lower CI",
        type = "number",
        format = "zto"
    )
    
    analysisTable$addColumn(
        name = "ci_upper", 
        title = "Upper CI",
        type = "number",
        format = "zto"
    )
}

# Add method-specific columns
if (self$options$analysisMethod == "bootstrap") {
    analysisTable$addColumn(
        name = "bootstrap_se",
        title = "Bootstrap SE",
        type = "number",
        format = "zto"
    )
}
```

### Table Sorting and Organization

#### Row Keys for Organization
```r
# Use meaningful row keys for organization
diagnosticTable <- self$results$diagnosticTable

diagnosticTable$addRow(
    rowKey = "sensitivity",
    values = list(
        metric = "Sensitivity",
        value = sens_value,
        ci_lower = sens_ci_lower,
        ci_upper = sens_ci_upper
    )
)

diagnosticTable$addRow(
    rowKey = "specificity",
    values = list(
        metric = "Specificity", 
        value = spec_value,
        ci_lower = spec_ci_lower,
        ci_upper = spec_ci_upper
    )
)

diagnosticTable$addRow(
    rowKey = "ppv",
    values = list(
        metric = "Positive Predictive Value",
        value = ppv_value,
        ci_lower = ppv_ci_lower,
        ci_upper = ppv_ci_upper
    )
)
```

### Row and Cell Styling

#### Conditional Cell Highlighting
```r
# Highlight significant p-values
for (i in seq_len(nrow(results))) {
    p_val <- results$p_value[i]
    
    # Add row
    table$addRow(
        rowKey = i,
        values = list(
            variable = results$variable[i],
            estimate = results$estimate[i],
            p_value = p_val
        )
    )
    
    # Highlight significant results
    if (p_val < 0.05) {
        table$addFormat(
            rowKey = i,
            col = "p_value",
            format = "bold"
        )
    }
}
```

### Table State Management

#### Clearing and Resetting Tables

**You normally do not need to clear a table at all.** Tables are built from their
`.r.yaml` definition and populated from scratch on each run, and `clearWith` handles
invalidation when an option changes. Calling `deleteRows()` at the top of every
populate method is redundant — keep the populate method to the code that fills it.

```r
# There is exactly ONE delete method, and it removes ALL rows:
analysisTable$deleteRows()

# There is NO single-row delete. `deleteRow()` (singular) does not exist -
# calling it fails at runtime with "attempt to apply non-function", the same
# way any undefined method does. Only these exist:
#   jmvcore::Table  ->  deleteRows()
```

Use `deleteRows()` only where a table really is written more than once in a single
run — for example a populate method that can be re-entered, or a path that replaces
already-written rows with an error row.

```r
# Reset table state
analysisTable$setState(NULL)
```

> **Empty tables and `$asDF`:** reading `$asDF` on a table with zero rows throws
> `invalid 'row.names' length`. Use `$rowCount` to test for emptiness in tests and
> in code — `nrow(tbl$asDF)` is not safe on an empty table.

#### Preserving Table State
```r
# Save table state for reuse
current_state <- list(
    data = processed_data,
    results = analysis_results,
    options = current_options
)

analysisTable$setState(current_state)
```

---

## 6. Table State Management and Performance

### State Management with `clearWith`

The `clearWith` property in `.r.yaml` files controls when tables are automatically cleared:

```yaml
- name: survivalAnalysisTable
  title: "Survival Analysis Results"
  type: Table
  rows: 0
  clearWith:
    - outcome           # Clear when outcome variable changes
    - explanatory       # Clear when grouping variable changes
    - analysisMethod    # Clear when method changes
    - timeVariable      # Clear when time variable changes
    - includeCI         # Clear when CI option changes
  columns:
    # ... column definitions
```

### Performance Optimization

#### Efficient Table Population
```r
# Inefficient: Multiple individual operations
# for (i in 1:1000) {
#     table$addRow(rowKey = i, values = slow_calculation(i))
# }

# Efficient: Batch processing
results_list <- lapply(1:1000, function(i) {
    # Perform all calculations first
    slow_calculation(i)
})

# Then populate table in batch
for (i in seq_along(results_list)) {
    table$addRow(rowKey = i, values = results_list[[i]])
}
```

#### Memory Management
```r
# Clear large intermediate objects
tryCatch({
    # Perform analysis
    large_dataset <- processLargeData(self$data)
    results <- performAnalysis(large_dataset)
    
    # Populate table
    populateTable(self$results$analysisTable, results)
    
    # Clean up memory
    rm(large_dataset)
    gc()
    
}, error = function(e) {
    # Handle errors
    self$results$analysisTable$setNote("error", paste("Analysis failed:", e$message))
})
```

### Conditional Table Display

#### Complex Visibility Conditions
```yaml
# Multiple conditions for table visibility
- name: advancedResultsTable
  title: "Advanced Analysis Results"
  type: Table
  visible: (performAdvanced && (method:cox || method:parametric) && covariates)
  rows: 0
  columns:
    # ... column definitions
```

#### Dynamic Table Management
```r
# Show/hide tables based on results
if (analysis_successful && has_results) {
    self$results$mainTable$setVisible(TRUE)
    self$results$errorTable$setVisible(FALSE)
} else {
    self$results$mainTable$setVisible(FALSE)
    self$results$errorTable$setVisible(TRUE)
    
    # Populate error information
    self$results$errorTable$addRow(
        rowKey = 1,
        values = list(
            error_type = "Analysis Failed",
            description = error_message,
            suggestion = "Check data format and variable selection"
        )
    )
}
```

---

## 7. HTML Tables and Custom Content

### HTML Result Items

For complex formatting beyond standard tables, use `Html` result type:

```yaml
- name: customFormattedTable
  title: "Custom Formatted Results"
  type: Html
  visible: true
```

`Html` is **not** the home for a table of results, however it is drawn: a
`knitr::kable(format = "html")` cross-tab was one of the four sites in the
2026-10-23 meddecide [HIGH] (`decisioncompare`). Results go in a `Table`. A table that
a package lays out (a `gtsummary` Table 1) is a second, optional view: fill a native `Table`
from the package's data (`$table_body`) as the default output, and show the package's own layout
only when the user ticks a "Styled table" checkbox, off by default. Four analyses that showed
only the package's HTML were rated HIGH on 2026-12-29 (ClinicoPathDescriptives, update refused). For narrative or
explanatory text about a table (interpretation, methods summary), the official jamovi
dev docs say to prefer `type: Text` over hand-rolled HTML - see
[`Text`](jamovi_r_yaml_guide.md#text-jamovi-283) (jamovi 28.11+; module-wide
`minApp: 28.11.0` - see [jamovi 28.3 Features](jamovi_module_patterns_guide.md#jamovi-283-features-file-text-vector-images)).

### Integration with R Table Packages

#### Using `gtsummary`
```r
# Create publication-ready table with gtsummary
library(gtsummary)

# Create summary table
summary_table <- self$data %>%
    select(age, sex, outcome, treatment) %>%
    tbl_summary(
        by = treatment,
        statistic = list(
            all_continuous() ~ "{mean} ({sd})",
            all_categorical() ~ "{n} ({p}%)"
        ),
        missing = "no"
    ) %>%
    add_p() %>%
    add_overall() %>%
    bold_p() %>%
    modify_header(label = "**Variable**") %>%
    modify_caption("**Table 1. Patient Characteristics**")

# Convert to HTML
html_content <- summary_table %>%
    as_kable_extra(format = "html") %>%
    kableExtra::kable_styling(
        bootstrap_options = c("striped", "hover"),
        full_width = FALSE,
        position = "center"
    )

# Set HTML content
self$results$customFormattedTable$setContent(html_content)
```

#### Using `gt` Package
```r
# Create table with gt package
library(gt)

# Prepare data
results_df <- data.frame(
    Treatment = c("A", "B", "C"),
    N = c(45, 52, 48),
    `Mean (SD)` = c("12.3 (2.1)", "14.7 (3.2)", "11.9 (2.8)"),
    `Median [IQR]` = c("12.1 [10.8-13.9]", "14.2 [12.1-16.8]", "11.7 [9.8-13.2]"),
    `p-value` = c("", "0.023", "0.567")
)

# Create gt table
gt_table <- results_df %>%
    gt() %>%
    tab_header(
        title = "Treatment Comparison Results",
        subtitle = "Statistical Summary by Treatment Group"
    ) %>%
    tab_source_note("Statistical tests: ANOVA for continuous variables") %>%
    cols_align(align = "center", columns = everything()) %>%
    cols_align(align = "left", columns = Treatment) %>%
    tab_style(
        style = list(cell_text(weight = "bold")),
        locations = cells_column_labels()
    ) %>%
    tab_style(
        style = list(cell_fill(color = "#f0f0f0")),
        locations = cells_body(rows = `p-value` < 0.05)
    )

# Convert to HTML
html_content <- as_raw_html(gt_table)
self$results$customFormattedTable$setContent(html_content)
```

### Custom HTML Generation

#### Tabular Data Belongs in a `Table` Result (Not Raw HTML)

Do **not** generate manual HTML `<table>` elements for tabular data results. Hand-crafted HTML tables ignore jamovi's dark results theme (fixed light-theme borders like `#ddd` and pastel backgrounds become unreadable or stark), cannot be copied as data grids or LaTeX (`Copy` puts raw HTML markup on the clipboard instead of a spreadsheet grid), and bypass localization (`.()`).

Tabular data must be declared as a `type: Table` element in `.r.yaml`, with static rows scaffolded in `.init()` and computed values populated in `.run()`. Use `setNote()` for table footnotes.

Reserve `type: Html` solely for:
1. A whole publication table that a dedicated package lays out (`gtsummary`), beside the native
   `Table` with the same values and behind a checkbox - never a 2x2, a confusion matrix, a cross-tab or a check list, and never
   `knitr::kable(format = "html")` or a `table()` printed into a `Preformatted`, or
2. Non-tabular empty-state and instructional panels (quick-start guides, glossaries, format diagrams).

A verdict is words (a `setNote()` or a footnote marker), never red/amber/green text: APA tables do
not encode meaning in colour. The shapes to copy are already in meddecide: an Array of `Table` whose
two count columns share a `superTitle` and are renamed to the criterion levels in `.init()`
(the reviewer's `sensSpecTable` suggestion), and `decision.r.yaml`'s `rawContingency`/`rawCounts`.
A printed object is the same defect in another form: `setContent(paste(capture.output(print(zph)),
collapse = "\n"))` shows fixed-width console text where a `Table` with `number` columns belongs.
Read the fields of the object (`zph$table`, a nomogram's `$points`), never its `print()`. And a
help-like method name is not an exemption: since 2026-11-22 the check judges a `...Guide` or
`...Explanation` method by its cells and also reads file-level helpers (review guide section 26,
round 9).

`release_gate.py` `check_html_tables` WARNs on a `<table` or an HTML `kable()` outside a help-named
method (and inside help-named methods that interpolate non-`.()` values, plus printed objects and
file-level helpers; rounds 8–10). Treat any shipped `check_html_tables` hit as release-blocking:
`raincloud`'s three methods / four tables were already flagged on `cfe895f` and became a HIGH in
round 10 (2026-12-05 jjstatsplot).

A number pushed through `format()`/`sprintf()`/`private$.fmtNum()` into a `type: text` column
ignores the user's global decimal-places setting and loses numeric right-alignment
(`check_text_number_cells`, upgraded 2026-12-05 to scan multi-line `setRow()` calls and custom
`.fmt*` helpers per table). A key/value summary table mixing a text row ("Group Names", range
string) with numeric statistics (`linechart`, `lollipop`) needs separate `text`, `integer` (counts),
and `number` columns so raw numbers pass through to jamovi unformatted.

See [jamovi Library Review Guide §26](jamovi_library_review_guide.md#26-rule-tabular-data-belongs-in-a-table-result).

---

## 8. Clinical and Research Table Patterns

### Survival Analysis Tables

#### Kaplan-Meier Results Table
```yaml
# Median survival table definition
- name: medianSurvivalTable
  title: "`Median Survival by ${explanatory}`"
  type: Table
  rows: 0
  columns:
    - name: group
      title: "Group"
      type: text
    - name: n_total
      title: "N"
      type: integer
    - name: n_events
      title: "Events"
      type: integer
    - name: median_survival
      title: "Median"
      superTitle: "Survival Time"
      type: number
      format: zto
    - name: ci_lower
      title: "Lower"
      superTitle: "95% CI"
      type: number
      format: zto
    - name: ci_upper
      title: "Upper"
      superTitle: "95% CI"
      type: number
      format: zto
    - name: restricted_mean
      title: "RMST"
      type: number
      format: zto
```

#### Cox Regression Results Table
```yaml
# Cox regression results
- name: coxRegressionTable
  title: "Cox Proportional Hazards Analysis"
  type: Table
  rows: 0
  columns:
    - name: variable
      title: "Variable"
      type: text
    - name: level
      title: "Level"
      type: text
    - name: hazard_ratio
      title: "HR"
      superTitle: "Hazard Ratio"
      type: number
      format: zto
    - name: ci_lower
      title: "Lower"
      superTitle: "95% CI"
      type: number
      format: zto
    - name: ci_upper
      title: "Upper"
      superTitle: "95% CI"
      type: number
      format: zto
    - name: p_value
      title: "p-value"
      type: number
      format: zto,pvalue
    - name: significance
      title: "Sig."
      type: text
```

### Diagnostic Accuracy Tables

#### ROC Analysis Results
```yaml
- name: rocAnalysisTable
  title: "ROC Curve Analysis"
  type: Table
  rows: 0
  columns:
    - name: cutoff
      title: "Cutoff"
      type: number
      format: zto
    - name: sensitivity
      title: "Sensitivity"
      type: number
      format: pc
    - name: specificity
      title: "Specificity"
      type: number
      format: pc
    - name: ppv
      title: "PPV"
      superTitle: "Predictive Values"
      type: number
      format: pc
    - name: npv
      title: "NPV"
      superTitle: "Predictive Values"
      type: number
      format: pc
    - name: auc
      title: "AUC"
      type: number
      format: zto
    - name: auc_ci_lower
      title: "Lower"
      superTitle: "AUC 95% CI"
      type: number
      format: zto
    - name: auc_ci_upper
      title: "Upper"
      superTitle: "AUC 95% CI"
      type: number
      format: zto
```

### Clinical Trial Tables

#### Baseline Characteristics Table
```yaml
- name: baselineCharacteristics
  title: "Baseline Patient Characteristics"
  type: Table
  rows: 0
  columns:
    - name: characteristic
      title: "Characteristic"
      type: text
    - name: overall
      title: "Overall\n(N=${total_n})"
      type: text
    - name: treatment_a
      title: "Treatment A\n(N=${treatment_a_n})"
      type: text
    - name: treatment_b
      title: "Treatment B\n(N=${treatment_b_n})"
      type: text
    - name: p_value
      title: "p-value"
      type: number
      format: zto,pvalue
    - name: test_statistic
      title: "Test"
      type: text
```

#### Adverse Events Table
```yaml
- name: adverseEventsTable
  title: "Adverse Events Summary"
  type: Table
  rows: 0
  columns:
    - name: system_organ_class
      title: "System Organ Class"
      type: text
    - name: preferred_term
      title: "Preferred Term"
      type: text
    - name: grade
      title: "Grade"
      type: text
    - name: treatment_n
      title: "n"
      superTitle: "Treatment (N=${treatment_n})"
      type: integer
    - name: treatment_percent
      title: "%"
      superTitle: "Treatment (N=${treatment_n})"
      type: number
      format: pc
    - name: control_n
      title: "n"
      superTitle: "Control (N=${control_n})"
      type: integer
    - name: control_percent
      title: "%"
      superTitle: "Control (N=${control_n})"
      type: number
      format: pc
    - name: risk_difference
      title: "Risk Diff"
      type: number
      format: zto
    - name: p_value
      title: "p-value"
      type: number
      format: zto,pvalue
```

### Population Tables in Clinical Context

#### Survival Analysis Population
```r
# Population of median survival table
populate_median_survival_table <- function(surv_fit, table) {
    
    # Extract median survival times
    surv_summary <- summary(surv_fit)
    median_data <- surv_summary$table
    
    # Extract group information
    if (is.null(names(surv_fit$strata))) {
        # Single group analysis
        table$addRow(
            rowKey = 1,
            values = list(
                group = "Overall",
                n_total = median_data["records"],
                n_events = median_data["events"],
                median_survival = median_data["median"],
                ci_lower = median_data["0.95LCL"],
                ci_upper = median_data["0.95UCL"],
                restricted_mean = median_data["rmean"]
            )
        )
    } else {
        # Multi-group analysis
        group_names <- names(surv_fit$strata)
        
        for (i in seq_along(group_names)) {
            group_data <- median_data[i, ]
            
            table$addRow(
                rowKey = i,
                values = list(
                    group = gsub(".*=", "", group_names[i]),
                    n_total = group_data["records"],
                    n_events = group_data["events"],
                    median_survival = group_data["median"],
                    ci_lower = group_data["0.95LCL"],
                    ci_upper = group_data["0.95UCL"],
                    restricted_mean = group_data["rmean"]
                )
            )
        }
    }
    
    # Add footnotes
    table$setNote("method", "Median survival calculated using Kaplan-Meier estimator")
    table$setNote("ci", "95% confidence intervals calculated using log-log transformation")
}
```

#### ROC Analysis Population
```r
# Population of ROC analysis table
populate_roc_table <- function(roc_obj, optimal_cutoffs, table) {
    
    # Calculate metrics for each cutoff
    for (i in seq_along(optimal_cutoffs)) {
        cutoff <- optimal_cutoffs[i]
        
        # Find closest threshold in ROC object
        threshold_idx <- which.min(abs(roc_obj$thresholds - cutoff))
        
        # Extract metrics
        sens <- roc_obj$sensitivities[threshold_idx]
        spec <- roc_obj$specificities[threshold_idx]
        
        # Calculate predictive values (assuming prevalence)
        prevalence <- sum(roc_obj$response == levels(roc_obj$response)[2]) / length(roc_obj$response)
        ppv <- (sens * prevalence) / (sens * prevalence + (1 - spec) * (1 - prevalence))
        npv <- (spec * (1 - prevalence)) / ((1 - sens) * prevalence + spec * (1 - prevalence))
        
        table$addRow(
            rowKey = i,
            values = list(
                cutoff = cutoff,
                sensitivity = sens,
                specificity = spec,
                ppv = ppv,
                npv = npv,
                auc = as.numeric(roc_obj$auc),
                auc_ci_lower = as.numeric(roc_obj$ci)[1],
                auc_ci_upper = as.numeric(roc_obj$ci)[3]
            )
        )
    }
    
    # Add footnotes
    table$setNote("auc", sprintf("AUC: %.3f (95%% CI: %.3f-%.3f)", 
                                 as.numeric(roc_obj$auc),
                                 as.numeric(roc_obj$ci)[1],
                                 as.numeric(roc_obj$ci)[3]))
    table$setNote("prevalence", sprintf("Disease prevalence in sample: %.1f%%", 
                                        prevalence * 100))
}
```

---

## 9. Dynamic Tables and Conditional Display

### Conditional Table Visibility

#### Method-Based Conditional Display
```yaml
# Different tables for different analysis methods
- name: parametricSurvivalTable
  title: "Parametric Survival Analysis"
  type: Table
  visible: (analysisMethod:parametric)
  rows: 0
  columns:
    - name: distribution
      title: "Distribution"
      type: text
    - name: aic
      title: "AIC"
      type: number
      format: zto
    - name: bic
      title: "BIC"
      type: number
      format: zto

- name: semiparametricTable
  title: "Cox Proportional Hazards"
  type: Table
  visible: (analysisMethod:cox)
  rows: 0
  columns:
    - name: variable
      title: "Variable"
      type: text
    - name: hazard_ratio
      title: "HR"
      type: number
      format: zto
```

#### Complex Conditional Logic
```yaml
# Table visible only with specific combinations
- name: advancedAnalysisTable
  title: "Advanced Analysis Results"
  type: Table
  visible: (performAdvanced && covariates && (analysisMethod:cox || analysisMethod:parametric))
  rows: 0
  columns:
    # ... column definitions
```

### Dynamic Column Management

#### Adding Columns Based on Options
```r
# Add columns dynamically based on user selections
initialize_analysis_table <- function(self) {
    
    table <- self$results$analysisTable
    
    # Always include basic columns
    if (!table$hasColumn("variable")) {
        table$addColumn(name = "variable", title = "Variable", type = "text")
        table$addColumn(name = "estimate", title = "Estimate", type = "number", format = "zto")
    }
    
    # Add confidence intervals if requested
    if (self$options$includeConfidenceIntervals) {
        if (!table$hasColumn("ci_lower")) {
            table$addColumn(name = "ci_lower", title = "Lower", 
                          superTitle = "95% CI", type = "number", format = "zto")
            table$addColumn(name = "ci_upper", title = "Upper",
                          superTitle = "95% CI", type = "number", format = "zto")
        }
    }
    
    # Add p-values if statistical testing is enabled
    if (self$options$performTests) {
        if (!table$hasColumn("p_value")) {
            table$addColumn(name = "p_value", title = "p-value", 
                          type = "number", format = "zto,pvalue")
        }
    }
    
    # Add method-specific columns
    if (self$options$analysisMethod == "bootstrap") {
        if (!table$hasColumn("bootstrap_se")) {
            table$addColumn(name = "bootstrap_se", title = "Bootstrap SE",
                          type = "number", format = "zto")
        }
    }
}
```

### Progressive Table Building

#### Multi-Stage Table Population
```r
# Build tables progressively based on analysis stages
progressive_analysis <- function(self) {
    
    # Stage 1: Basic descriptives
    populate_descriptive_statistics(self)
    
    # Stage 2: Primary analysis (if data adequate)
    if (check_sample_size(self$data)) {
        populate_primary_analysis(self)
        
        # Stage 3: Advanced analysis (if options selected)
        if (self$options$performAdvanced) {
            populate_advanced_analysis(self)
            
            # Stage 4: Sensitivity analysis (if requested)
            if (self$options$performSensitivity) {
                populate_sensitivity_analysis(self)
            }
        }
    } else {
        # Add warning about insufficient data
        self$results$primaryAnalysisTable$addRow(
            rowKey = 1,
            values = list(
                message = "Insufficient data for primary analysis",
                required_n = "Minimum 30 observations required",
                current_n = nrow(self$data)
            )
        )
    }
}
```

### Responsive Table Content

#### Content Adaptation Based on Data
```r
# Adapt table content based on data characteristics
adaptive_table_population <- function(self, results) {
    
    table <- self$results$adaptiveTable
    
    # Check data structure
    n_groups <- length(unique(results$group))
    has_missing <- any(is.na(results$outcome))
    n_events <- sum(results$event, na.rm = TRUE)
    
    # Populate based on data characteristics
    if (n_groups == 1) {
        # Single group analysis
        populate_single_group_table(table, results)
        table$setNote("design", "Single-arm analysis")
        
    } else if (n_groups == 2) {
        # Two-group comparison
        populate_two_group_comparison(table, results)
        table$setNote("design", "Two-group comparison")
        
        # Add effect size if appropriate
        if (n_events >= 20) {
            add_effect_size_columns(table, results)
        }
        
    } else {
        # Multi-group analysis
        populate_multi_group_analysis(table, results)
        table$setNote("design", sprintf("Multi-group analysis (%d groups)", n_groups))
        
        # Add post-hoc comparisons if warranted
        if (self$options$performPostHoc) {
            populate_posthoc_table(self$results$postHocTable, results)
        }
    }
    
    # Handle missing data
    if (has_missing) {
        missing_count <- sum(is.na(results$outcome))
        table$setNote("missing", 
                      sprintf("Analysis excludes %d observations with missing outcome data", 
                              missing_count))
    }
}
```

---

## 10. Best Practices and Design Principles

### User Experience Design

#### 1. Clear and Descriptive Headers
```yaml
# Good: Descriptive and informative
- name: hazard_ratio
  title: "Hazard Ratio"
  type: number
  format: zto

- name: ci_lower
  title: "Lower"
  superTitle: "95% Confidence Interval"
  type: number
  format: zto

# Better: Even more specific
- name: adjusted_hazard_ratio
  title: "Adjusted HR"
  superTitle: "Multivariable Analysis"
  type: number
  format: zto
```

#### 2. Logical Column Organization
```yaml
# Organize columns in logical reading order
columns:
  # 1. Identification
  - name: variable
    title: "Variable"
    type: text
    
  - name: level
    title: "Level"
    type: text
  
  # 2. Sample size information
  - name: n_total
    title: "N"
    type: integer
    
  - name: n_events
    title: "Events"
    type: integer
  
  # 3. Main results
  - name: estimate
    title: "Estimate"
    type: number
    format: zto
  
  # 4. Uncertainty measures
  - name: ci_lower
    title: "Lower"
    superTitle: "95% CI"
    type: number
    format: zto
    
  - name: ci_upper
    title: "Upper"
    superTitle: "95% CI"
    type: number
    format: zto
  
  # 5. Statistical significance
  - name: p_value
    title: "p-value"
    type: number
    format: zto,pvalue
```

#### 3. Consistent Formatting Standards
```yaml
# Establish consistent formatting rules
formatting_standards:
  p_values: "zto,pvalue"      # Always use scientific notation cutoff
  percentages: "pc"           # Always show as percentages
  estimates: "zto"            # Standard decimal places
  confidence_intervals: "zto" # Match estimate formatting
  integers: "integer"         # No decimal places for counts
```

### Technical Best Practices

#### 4. Robust Error Handling
```r
# Comprehensive error handling for table population
safe_table_population <- function(self) {
    
    tryCatch({
        
        # Validate data before analysis
        if (is.null(self$data) || nrow(self$data) == 0) {
            add_error_message(self$results$analysisTable, "No data available")
            return()
        }
        
        # Check required variables
        required_vars <- c("outcome", "time", "group")
        missing_vars <- required_vars[!required_vars %in% names(self$data)]
        
        if (length(missing_vars) > 0) {
            add_error_message(self$results$analysisTable, 
                             paste("Missing required variables:", paste(missing_vars, collapse = ", ")))
            return()
        }
        
        # Perform analysis with error checking
        results <- perform_analysis_safely(self$data, self$options)
        
        if (is.null(results)) {
            add_error_message(self$results$analysisTable, "Analysis failed to produce results")
            return()
        }
        
        # Populate table
        populate_table_safely(self$results$analysisTable, results)
        
    }, error = function(e) {
        # Log error for debugging
        cat("Table population error:", e$message, "\n")
        
        # Provide user-friendly error message
        add_error_message(self$results$analysisTable, 
                         "Analysis encountered an error. Please check your data and variable selections.")
    })
}

add_error_message <- function(table, message) {
    table$deleteRows()  # Clear any existing content
    table$addRow(
        rowKey = 1,
        values = list(
            error = message,
            suggestion = "Please review your data and analysis options"
        )
    )
}
```

#### 5. Performance Optimization
```r
# Optimize table population for large datasets
optimize_table_population <- function(self, results) {
    
    table <- self$results$largeAnalysisTable
    
    # Pre-allocate and batch process
    n_results <- nrow(results)
    
    # Process in chunks for very large results
    chunk_size <- 100
    
    for (chunk_start in seq(1, n_results, chunk_size)) {
        chunk_end <- min(chunk_start + chunk_size - 1, n_results)
        chunk_data <- results[chunk_start:chunk_end, ]
        
        # Process chunk
        for (i in seq_len(nrow(chunk_data))) {
            row_idx <- chunk_start + i - 1
            
            table$addRow(
                rowKey = row_idx,
                values = list(
                    variable = chunk_data$variable[i],
                    estimate = chunk_data$estimate[i],
                    p_value = chunk_data$p_value[i]
                )
            )
        }
        
        # Force garbage collection periodically
        if (chunk_start %% 500 == 1) {
            gc()
        }
    }
}
```

#### 6. Data Validation and Quality Checks
```r
# Validate data before table population
validate_analysis_data <- function(data, options) {
    
    validation_results <- list(
        valid = TRUE,
        warnings = character(),
        errors = character()
    )
    
    # Check sample size
    if (nrow(data) < 10) {
        validation_results$warnings <- c(validation_results$warnings,
                                       "Small sample size may affect reliability of results")
    }
    
    # Check for missing data
    outcome_var <- options$outcome
    if (sum(is.na(data[[outcome_var]])) > nrow(data) * 0.5) {
        validation_results$errors <- c(validation_results$errors,
                                     "More than 50% of outcome data is missing")
        validation_results$valid <- FALSE
    }
    
    # Check for sufficient events (survival analysis)
    if (options$analysisType == "survival") {
        n_events <- sum(data[[options$event]], na.rm = TRUE)
        if (n_events < 10) {
            validation_results$errors <- c(validation_results$errors,
                                         "Insufficient events for survival analysis (minimum 10 required)")
            validation_results$valid <- FALSE
        }
    }
    
    return(validation_results)
}
```

### Clinical Research Standards

#### 7. Statistical Reporting Standards

Do not format estimates or p-values in R for a table. Pass unrounded numbers to `number` columns and let jamovi apply
the user's settings (`format: zto,pvalue` for p). A sentence may quote a rounded figure; a cell may not.

#### 8. Comprehensive Documentation
```r
# Add comprehensive footnotes for clinical tables
add_clinical_footnotes <- function(table, analysis_type, options) {
    
    # Method footnote
    if (analysis_type == "survival") {
        table$setNote("method", 
                     "Survival analysis performed using Kaplan-Meier method and Cox proportional hazards regression")
    } else if (analysis_type == "diagnostic") {
        table$setNote("method",
                     "Diagnostic accuracy calculated with exact binomial confidence intervals")
    }
    
    # Sample size footnote
    table$setNote("sample", 
                 sprintf("Analysis includes %d participants with complete data", 
                         options$analysis_n))
    
    # Statistical significance footnote
    table$setNote("significance", 
                 sprintf("Statistical significance defined as p < %.2f (two-sided)", 
                         options$alpha_level))
    
    # Missing data footnote
    if (options$missing_n > 0) {
        table$setNote("missing",
                     sprintf("%d participants excluded due to missing data", 
                             options$missing_n))
    }
    
    # Software footnote
    table$setNote("software",
                 "Analysis conducted using R statistical software with jamovi interface")
}
```

---

## 11. Complete Examples

### Example 1: Basic Clinical Characteristics Table

#### .r.yaml Definition
```yaml
- name: clinicalCharacteristicsTable
  title: "Patient Clinical Characteristics"
  type: Table
  rows: 0
  columns:
    - name: characteristic
      title: "Characteristic"
      type: text
    - name: overall
      title: "Overall\n(N = ${total_n})"
      type: text
    - name: group_a
      title: "Group A\n(N = ${group_a_n})"
      type: text
    - name: group_b
      title: "Group B\n(N = ${group_b_n})"
      type: text
    - name: p_value
      title: "p-value"
      type: number
      format: zto,pvalue
    - name: test_used
      title: "Test"
      type: text
  clearWith:
    - outcome
    - grouping
    - includeTests
  visible: true
```

#### .b.R Implementation
```r
# Populate clinical characteristics table
populate_clinical_characteristics <- function(self) {
    
    table <- self$results$clinicalCharacteristicsTable
    data <- self$data
    
    # Define characteristics to analyze
    characteristics <- c("age", "sex", "bmi", "smoking_status", "comorbidities")
    
    for (char in characteristics) {
        if (char %in% names(data)) {
            
            if (is.numeric(data[[char]])) {
                # Continuous variable
                result <- analyze_continuous_variable(data, char, self$options$grouping)
                
                table$addRow(
                    rowKey = char,
                    values = list(
                        characteristic = get_variable_label(char),
                        overall = sprintf("%.1f (%.1f)", result$overall_mean, result$overall_sd),
                        group_a = sprintf("%.1f (%.1f)", result$group_a_mean, result$group_a_sd),
                        group_b = sprintf("%.1f (%.1f)", result$group_b_mean, result$group_b_sd),
                        p_value = result$p_value,
                        test_used = "t-test"
                    )
                )
                
            } else {
                # Categorical variable
                result <- analyze_categorical_variable(data, char, self$options$grouping)
                
                # Add main category row
                table$addRow(
                    rowKey = paste0(char, "_main"),
                    values = list(
                        characteristic = get_variable_label(char),
                        overall = "",
                        group_a = "",
                        group_b = "",
                        p_value = result$p_value,
                        test_used = "Chi-square"
                    )
                )
                
                # Add subcategory rows
                for (level in names(result$levels)) {
                    level_result <- result$levels[[level]]
                    
                    table$addRow(
                        rowKey = paste0(char, "_", level),
                        values = list(
                            characteristic = paste0("  ", level),
                            overall = sprintf("%d (%.1f%%)", level_result$overall_n, level_result$overall_pct),
                            group_a = sprintf("%d (%.1f%%)", level_result$group_a_n, level_result$group_a_pct),
                            group_b = sprintf("%d (%.1f%%)", level_result$group_b_n, level_result$group_b_pct),
                            p_value = NA,
                            test_used = ""
                        )
                    )
                }
            }
        }
    }
    
    # Add footnotes
    table$setNote("continuous", "Continuous variables presented as mean (standard deviation)")
    table$setNote("categorical", "Categorical variables presented as n (%)")
    table$setNote("tests", "p-values from t-tests for continuous and chi-square tests for categorical variables")
}
```

### Example 2: Comprehensive Survival Analysis Table

#### .r.yaml Definition
```yaml
- name: comprehensiveSurvivalTable
  title: "`Survival Analysis Results - ${outcome}`"
  type: Table
  rows: 0
  columns:
    - name: analysis_type
      title: "Analysis"
      type: text
    - name: group
      title: "Group"
      type: text
    - name: n_total
      title: "N"
      superTitle: "Sample Size"
      type: integer
    - name: n_events
      title: "Events"
      superTitle: "Sample Size"
      type: integer
    - name: person_time
      title: "Person-Time"
      type: number
      format: zto
    - name: median_survival
      title: "Median"
      superTitle: "Survival Time"
      type: number
      format: zto
    - name: survival_ci_lower
      title: "Lower"
      superTitle: "95% CI"
      type: number
      format: zto
    - name: survival_ci_upper
      title: "Upper"
      superTitle: "95% CI"
      type: number
      format: zto
    - name: hazard_ratio
      title: "HR"
      superTitle: "Hazard Ratio"
      type: number
      format: zto
    - name: hr_ci_lower
      title: "Lower"
      superTitle: "HR 95% CI"
      type: number
      format: zto
    - name: hr_ci_upper
      title: "Upper"
      superTitle: "HR 95% CI"
      type: number
      format: zto
    - name: log_rank_p
      title: "Log-rank p"
      type: number
      format: zto,pvalue
    - name: cox_p
      title: "Cox p"
      type: number
      format: zto,pvalue
  clearWith:
    - outcome
    - timevar
    - grouping
    - covariates
  visible: true
```

#### .b.R Implementation
```r
# Comprehensive survival analysis table population
populate_comprehensive_survival_table <- function(self) {
    
    table <- self$results$comprehensiveSurvivalTable
    data <- self$data
    
    # Prepare survival formula
    time_var <- self$options$timevar
    event_var <- self$options$outcome
    group_var <- self$options$grouping
    
    surv_formula <- as.formula(paste0("Surv(", time_var, ", ", event_var, ") ~ ", group_var))
    
    tryCatch({
        
        # Kaplan-Meier analysis
        km_fit <- survfit(surv_formula, data = data)
        km_summary <- summary(km_fit)
        
        # Log-rank test
        logrank_test <- survdiff(surv_formula, data = data)
        logrank_p <- 1 - pchisq(logrank_test$chisq, length(logrank_test$n) - 1)
        
        # Cox regression
        cox_fit <- coxph(surv_formula, data = data)
        cox_summary <- summary(cox_fit)
        
        # Extract group information
        groups <- names(km_fit$strata)
        if (is.null(groups)) {
            groups <- "Overall"
        } else {
            groups <- gsub(".*=", "", groups)
        }
        
        # Populate table for each group
        for (i in seq_along(groups)) {
            
            # Extract Kaplan-Meier results
            if (length(groups) == 1) {
                km_data <- km_summary$table
                median_surv <- km_data["median"]
                median_ci_lower <- km_data["0.95LCL"]
                median_ci_upper <- km_data["0.95UCL"]
                n_total <- km_data["records"]
                n_events <- km_data["events"]
                
            } else {
                km_data <- km_summary$table[i, ]
                median_surv <- km_data["median"]
                median_ci_lower <- km_data["0.95LCL"]
                median_ci_upper <- km_data["0.95UCL"]
                n_total <- km_data["records"]
                n_events <- km_data["events"]
            }
            
            # Extract Cox regression results
            if (i == 1) {
                # Reference group
                hazard_ratio <- 1.0
                hr_ci_lower <- NA
                hr_ci_upper <- NA
                cox_p <- NA
            } else {
                # Comparison groups
                cox_coef_idx <- i - 1
                hazard_ratio <- cox_summary$coefficients[cox_coef_idx, "exp(coef)"]
                hr_ci_lower <- cox_summary$conf.int[cox_coef_idx, "lower .95"]
                hr_ci_upper <- cox_summary$conf.int[cox_coef_idx, "upper .95"]
                cox_p <- cox_summary$coefficients[cox_coef_idx, "Pr(>|z|)"]
            }
            
            # Calculate person-time
            person_time <- sum(data[[time_var]][data[[group_var]] == groups[i]], na.rm = TRUE)
            
            # Add row to table
            table$addRow(
                rowKey = i,
                values = list(
                    analysis_type = ifelse(i == 1, "Kaplan-Meier", ""),
                    group = groups[i],
                    n_total = n_total,
                    n_events = n_events,
                    person_time = person_time,
                    median_survival = median_surv,
                    survival_ci_lower = median_ci_lower,
                    survival_ci_upper = median_ci_upper,
                    hazard_ratio = hazard_ratio,
                    hr_ci_lower = hr_ci_lower,
                    hr_ci_upper = hr_ci_upper,
                    log_rank_p = ifelse(i == 1, logrank_p, NA),
                    cox_p = cox_p
                )
            )
        }
        
        # Add comprehensive footnotes
        add_survival_footnotes(table, km_fit, cox_fit, logrank_test)
        
    }, error = function(e) {
        # Handle errors gracefully
        table$addRow(
            rowKey = 1,
            values = list(
                analysis_type = "Error",
                group = paste("Analysis failed:", e$message),
                n_total = NA,
                n_events = NA,
                person_time = NA,
                median_survival = NA,
                survival_ci_lower = NA,
                survival_ci_upper = NA,
                hazard_ratio = NA,
                hr_ci_lower = NA,
                hr_ci_upper = NA,
                log_rank_p = NA,
                cox_p = NA
            )
        )
    })
}

# Helper function for footnotes
add_survival_footnotes <- function(table, km_fit, cox_fit, logrank_test) {
    
    table$setNote("km_method", 
                 "Median survival times calculated using Kaplan-Meier method")
    table$setNote("km_ci", 
                 "95% confidence intervals for survival times calculated using log-log transformation")
    table$setNote("cox_method", 
                 "Hazard ratios calculated using Cox proportional hazards regression")
    table$setNote("cox_assumptions", 
                 "Cox model assumes proportional hazards over time")
    table$setNote("reference", 
                 sprintf("Reference group: %s", names(km_fit$strata)[1]))
    table$setNote("logrank", 
                 sprintf("Log-rank test statistic: %.2f (df = %d)", 
                         logrank_test$chisq, length(logrank_test$n) - 1))
    table$setNote("person_time", 
                 "Person-time calculated as sum of individual follow-up times")
}
```

### Example 3: Diagnostic Accuracy Analysis Table

#### .r.yaml Definition
```yaml
- name: diagnosticAccuracyTable
  title: "Diagnostic Test Performance"
  type: Table
  rows: 0
  columns:
    - name: metric
      title: "Metric"
      type: text
    - name: estimate
      title: "Estimate"
      type: number
      format: pc
    - name: ci_lower
      title: "Lower"
      superTitle: "95% Confidence Interval"
      type: number
      format: pc
    - name: ci_upper
      title: "Upper"  
      superTitle: "95% Confidence Interval"
      type: number
      format: pc
    - name: interpretation
      title: "Clinical Interpretation"
      type: text
  clearWith:
    - testResult
    - goldStandard
    - prevalenceCorrection
  visible: true
```

#### .b.R Implementation
```r
# Populate diagnostic accuracy table
populate_diagnostic_accuracy_table <- function(self) {
    
    table <- self$results$diagnosticAccuracyTable
    data <- self$data
    
    test_var <- self$options$testResult
    gold_var <- self$options$goldStandard
    
    tryCatch({
        
        # Create confusion matrix
        confusion_matrix <- table(data[[test_var]], data[[gold_var]])
        
        # Extract values (assuming 2x2 table)
        if (all(dim(confusion_matrix) == c(2, 2))) {
            
            # Standard 2x2 confusion matrix
            # Rows: Test result (Negative, Positive)
            # Cols: True status (Negative, Positive)
            tn <- confusion_matrix[1, 1]  # True negatives
            fp <- confusion_matrix[2, 1]  # False positives
            fn <- confusion_matrix[1, 2]  # False negatives
            tp <- confusion_matrix[2, 2]  # True positives
            
            # Calculate diagnostic metrics with confidence intervals
            metrics <- calculate_diagnostic_metrics(tp, fp, fn, tn)
            
            # Populate table
            table$addRow(
                rowKey = "sensitivity",
                values = list(
                    metric = "Sensitivity",
                    estimate = metrics$sensitivity$estimate,
                    ci_lower = metrics$sensitivity$ci_lower,
                    ci_upper = metrics$sensitivity$ci_upper,
                    interpretation = interpret_sensitivity(metrics$sensitivity$estimate)
                )
            )
            
            table$addRow(
                rowKey = "specificity",
                values = list(
                    metric = "Specificity",
                    estimate = metrics$specificity$estimate,
                    ci_lower = metrics$specificity$ci_lower,
                    ci_upper = metrics$specificity$ci_upper,
                    interpretation = interpret_specificity(metrics$specificity$estimate)
                )
            )
            
            table$addRow(
                rowKey = "ppv",
                values = list(
                    metric = "Positive Predictive Value",
                    estimate = metrics$ppv$estimate,
                    ci_lower = metrics$ppv$ci_lower,
                    ci_upper = metrics$ppv$ci_upper,
                    interpretation = interpret_ppv(metrics$ppv$estimate)
                )
            )
            
            table$addRow(
                rowKey = "npv",
                values = list(
                    metric = "Negative Predictive Value",
                    estimate = metrics$npv$estimate,
                    ci_lower = metrics$npv$ci_lower,
                    ci_upper = metrics$npv$ci_upper,
                    interpretation = interpret_npv(metrics$npv$estimate)
                )
            )
            
            table$addRow(
                rowKey = "accuracy",
                values = list(
                    metric = "Overall Accuracy",
                    estimate = metrics$accuracy$estimate,
                    ci_lower = metrics$accuracy$ci_lower,
                    ci_upper = metrics$accuracy$ci_upper,
                    interpretation = interpret_accuracy(metrics$accuracy$estimate)
                )
            )
            
            # Add likelihood ratios
            table$addRow(
                rowKey = "lr_positive",
                values = list(
                    metric = "Positive Likelihood Ratio",
                    estimate = metrics$lr_positive$estimate,
                    ci_lower = metrics$lr_positive$ci_lower,
                    ci_upper = metrics$lr_positive$ci_upper,
                    interpretation = interpret_lr_positive(metrics$lr_positive$estimate)
                )
            )
            
            table$addRow(
                rowKey = "lr_negative",
                values = list(
                    metric = "Negative Likelihood Ratio",
                    estimate = metrics$lr_negative$estimate,
                    ci_lower = metrics$lr_negative$ci_lower,
                    ci_upper = metrics$lr_negative$ci_upper,
                    interpretation = interpret_lr_negative(metrics$lr_negative$estimate)
                )
            )
            
            # Add diagnostic footnotes
            add_diagnostic_footnotes(table, confusion_matrix, metrics)
            
        } else {
            # Handle non-2x2 tables
            table$addRow(
                rowKey = 1,
                values = list(
                    metric = "Error",
                    estimate = NA,
                    ci_lower = NA,
                    ci_upper = NA,
                    interpretation = "Analysis requires binary test and reference standard"
                )
            )
        }
        
    }, error = function(e) {
        table$addRow(
            rowKey = 1,
            values = list(
                metric = "Error",
                estimate = NA,
                ci_lower = NA,
                ci_upper = NA,
                interpretation = paste("Analysis failed:", e$message)
            )
        )
    })
}

# Helper functions for diagnostic metrics
calculate_diagnostic_metrics <- function(tp, fp, fn, tn) {
    
    # Calculate estimates
    sensitivity <- tp / (tp + fn)
    specificity <- tn / (tn + fp)
    ppv <- tp / (tp + fp)
    npv <- tn / (tn + fn)
    accuracy <- (tp + tn) / (tp + fp + fn + tn)
    lr_positive <- sensitivity / (1 - specificity)
    lr_negative <- (1 - sensitivity) / specificity
    
    # Calculate confidence intervals using exact binomial method
    sens_ci <- binom.test(tp, tp + fn)$conf.int
    spec_ci <- binom.test(tn, tn + fp)$conf.int
    ppv_ci <- binom.test(tp, tp + fp)$conf.int
    npv_ci <- binom.test(tn, tn + fn)$conf.int
    acc_ci <- binom.test(tp + tn, tp + fp + fn + tn)$conf.int
    
    # Return structured results
    return(list(
        sensitivity = list(estimate = sensitivity, ci_lower = sens_ci[1], ci_upper = sens_ci[2]),
        specificity = list(estimate = specificity, ci_lower = spec_ci[1], ci_upper = spec_ci[2]),
        ppv = list(estimate = ppv, ci_lower = ppv_ci[1], ci_upper = ppv_ci[2]),
        npv = list(estimate = npv, ci_lower = npv_ci[1], ci_upper = npv_ci[2]),
        accuracy = list(estimate = accuracy, ci_lower = acc_ci[1], ci_upper = acc_ci[2]),
        lr_positive = list(estimate = lr_positive, ci_lower = NA, ci_upper = NA),
        lr_negative = list(estimate = lr_negative, ci_lower = NA, ci_upper = NA)
    ))
}

# Clinical interpretation functions
interpret_sensitivity <- function(value) {
    if (value >= 0.95) return("Excellent - very few false negatives")
    if (value >= 0.85) return("Good - acceptable false negative rate")
    if (value >= 0.70) return("Moderate - consider impact of missed cases")
    return("Poor - high false negative rate")
}

interpret_specificity <- function(value) {
    if (value >= 0.95) return("Excellent - very few false positives")
    if (value >= 0.85) return("Good - acceptable false positive rate")
    if (value >= 0.70) return("Moderate - consider impact of false alarms")
    return("Poor - high false positive rate")
}

add_diagnostic_footnotes <- function(table, confusion_matrix, metrics) {
    
    table$setNote("method", "95% confidence intervals calculated using exact binomial method")
    table$setNote("confusion_matrix", 
                 sprintf("2×2 contingency table: TP=%d, FP=%d, FN=%d, TN=%d",
                         confusion_matrix[2,2], confusion_matrix[2,1], 
                         confusion_matrix[1,2], confusion_matrix[1,1]))
    table$setNote("prevalence", 
                 sprintf("Disease prevalence in sample: %.1f%%",
                         sum(confusion_matrix[,2]) / sum(confusion_matrix) * 100))
    table$setNote("interpretation", 
                 "Clinical interpretation based on established diagnostic accuracy thresholds")
}
```

---

## Conclusion

This comprehensive guide provides everything needed to create professional, sophisticated tables in jamovi modules. Key principles for success:

### Essential Guidelines

1. **User-Centered Design** - Structure tables to match clinical and research workflows
2. **Consistent Standards** - Apply formatting and organization patterns consistently
3. **Robust Implementation** - Include error handling and validation at every step
4. **Clear Communication** - Use descriptive headers, logical organization, and helpful footnotes
5. **Performance Optimization** - Implement efficient population methods for large datasets

### Advanced Capabilities

- **Dynamic Tables** - Adapt content based on user selections and data characteristics
- **HTML Integration** - Leverage R packages for publication-ready formatting
- **Clinical Standards** - Follow established reporting guidelines for medical research
- **Error Resilience** - Gracefully handle edge cases and data quality issues

### Next Steps

After mastering table creation, explore:
- Integration with plot generation for comprehensive results
- Advanced conditional logic for sophisticated user interfaces
- `Text` results for narrative interpretation alongside tables (jamovi 28.3+)
- Performance optimization for large-scale analyses

This guide establishes the foundation for creating professional, reliable tables that effectively communicate statistical results in clinical and research contexts. The patterns and practices outlined here scale from simple descriptive tables to complex multi-dimensional analyses, ensuring your jamovi modules provide users with clear, actionable insights.