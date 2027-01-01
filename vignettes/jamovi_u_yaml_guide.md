# The Complete Guide to Writing `.u.yaml` Files for jamovi Development

This is the definitive, comprehensive guide to writing `.u.yaml` files for developing jamovi modules. These files define the user interface layout and visual organization of your analysis, transforming the parameter definitions from `.a.yaml` into an intuitive, user-friendly interface.

## Table of Contents

1. [Introduction: The Role of `.u.yaml`](#1-introduction-the-role-of-uyaml)
2. [File Structure and Core Properties](#2-file-structure-and-core-properties)
3. [Essential Top-Level Properties](#3-essential-top-level-properties)
4. [UI Component Architecture](#4-ui-component-architecture)
5. [Core UI Components: Complete Reference](#5-core-ui-components-complete-reference)
6. [Layout and Organization Patterns](#6-layout-and-organization-patterns)
7. [Dynamic and Conditional Interfaces](#7-dynamic-and-conditional-interfaces)
8. [Advanced UI Features and Customization](#8-advanced-ui-features-and-customization)
9. [Clinical and Scientific Interface Design](#9-clinical-and-scientific-interface-design)
10. [Best Practices and Design Principles](#10-best-practices-and-design-principles)
11. [Complete Examples](#11-complete-examples)
12. [Patterns Adopted from the SummaryTables Module](#12-patterns-adopted-from-the-summarytables-module)
    - 12.1 Manual Run Gate (Defer Computation)
    - 12.2 Per-Variable Customization via Templated ListBox
    - 12.3 Inline JavaScript `enable` Expressions
    - 12.4 Two-Column `cell`-Addressed Options Panel
    - 12.5 The Standard "Appearance" Block
    - 12.6 The "Save to Word" Export Block
    - 12.7 `Supplier` + `format: term` Model Builder
    - 12.8 `RadioButton` with `optionName` / `optionPart`
    - 12.9 Compact UI Niceties
    - 12.10 Component Quick-Reference (Additions)

---

## 1. Introduction: The Role of `.u.yaml`

The `.u.yaml` file serves as the **user interface definition** for a jamovi analysis, acting as the bridge between parameter specifications and user experience. It transforms the options defined in `.a.yaml` into a structured, intuitive interface.

### Key Responsibilities

- **Visual Layout**: How UI elements are arranged and grouped
- **User Experience**: Progressive disclosure, logical flow, accessibility
- **Dynamic Behavior**: Conditional visibility, enabling/disabling elements
- **Information Architecture**: Organizing complex interfaces into manageable sections

### The jamovi Module Integration

The `.u.yaml` file works in coordination with:

- **`.a.yaml`** - References option definitions by name
- **`.r.yaml`** - Interface affects result visibility through option values
- **`.b.R`** - UI selections control R code execution paths

**Compilation Process**: The `.u.yaml` file is compiled into interface code that creates the actual UI elements users interact with in jamovi.

---

## 2. File Structure and Core Properties

Every `.u.yaml` file follows a hierarchical tree structure:

```yaml
title: Analysis Title
name: analysisname  
jus: '3.0'
stage: 0
compilerMode: tame
children:
    - type: ComponentType1
      property1: value1
      # ... component-specific properties
      children:
          - type: NestedComponent
            # ... nested properties
    - type: ComponentType2
      property2: value2
      # ... more components
```

---

## 3. Essential Top-Level Properties

### Core Identification Properties

#### `title` (Required)
- **Type**: String
- **Purpose**: Display title shown in jamovi analysis selection
- **Guidelines**: Should match or complement the `.a.yaml` title
- **Example**: `title: Advanced Survival Analysis`

#### `name` (Required)
- **Type**: String
- **Purpose**: Must exactly match corresponding `.a.yaml`, `.r.yaml`, and `.b.R` files
- **Rules**: Single word, no spaces, valid identifier
- **Example**: `name: advancedsurvival`

#### `jus` (Required)
- **Type**: String (quoted)
- **Purpose**: jamovi UI Specification version
- **Current Standard**: `'3.0'`
- **Example**: `jus: '3.0'`

### Development and Compilation Properties

#### `stage` (Required)
- **Type**: Integer
- **Purpose**: Development stage indicator
- **Common Values**: 
  - `0` - Development/testing
  - `1` - Beta release
  - `2` - Production release
- **Example**: `stage: 0`

#### `compilerMode` (Required)
- **Type**: String
- **Purpose**: UI compilation optimization level
- **Options**:
  - `tame` - Conservative compilation (recommended)
  - `aggressive` - Advanced optimizations
- **Example**: `compilerMode: tame`

---

## 4. UI Component Architecture

### Component Hierarchy

jamovi UI components follow a tree structure where each component can contain child components:

```yaml
children:
    - type: LayoutBox           # Container component
      children:
          - type: ComboBox      # Input component
          - type: CheckBox      # Input component
    - type: CollapseBox         # Grouping component
      children:
          - type: VariableSupplier  # Complex container
            children:
                - type: TargetLayoutBox
                  children:
                      - type: VariablesListBox
```

### Component Categories

#### 1. Container Components
- **Purpose**: Organize and group other components
- **Examples**: `LayoutBox`, `CollapseBox`, `VariableSupplier`

#### 2. Input Components
- **Purpose**: Allow user input and selection
- **Examples**: `ComboBox`, `CheckBox`, `TextBox`, `VariablesListBox`, `FileSelector` (jamovi 28.3+), `ColorPicker` (jamovi 28.14+, generated automatically for a `Color` option; see the [`Color` option](jamovi_a_yaml_guide.md#color-input-type))

#### 3. Display Components
- **Purpose**: Provide information and labels
- **Examples**: `Label`, `Separator`

#### 4. Specialized Components
- **Purpose**: Complex, domain-specific functionality
- **Examples**: `LevelSelector`, `TargetLayoutBox`

---

## 5. Core UI Components: Complete Reference

### Container Components

#### `LayoutBox`
General-purpose container for organizing elements.

```yaml
- type: LayoutBox
  margin: large
  stretchFactor: 1
  children:
      - type: ComboBox
        name: analysisMethod
      - type: CheckBox
        name: includeConfidenceIntervals
```

**Properties**:
- `margin`: Spacing around the box (`none`, `small`, `normal`, `large`)
- `stretchFactor`: Proportional sizing weight
- `children`: List of child components

**Use Cases**:
- Grouping related controls
- Creating vertical or horizontal layouts
- Managing spacing and alignment

#### `CollapseBox`
Collapsible container for organizing advanced options.

```yaml
- type: CollapseBox
  label: Advanced Options
  collapsed: true
  stretchFactor: 1
  children:
      - type: CheckBox
        name: performBootstrap
      - type: TextBox
        name: bootstrapReps
        enable: performBootstrap
```

**Properties**:
- `label`: Header text displayed on the collapse bar
- `collapsed`: Initial state (`true` = collapsed, `false` = expanded)
- `stretchFactor`: Sizing behavior
- `children`: Components shown when expanded

**Use Cases**:
- Progressive disclosure of advanced features
- Reducing interface complexity
- Grouping expert-level options

#### `VariableSupplier`
Sophisticated container for variable selection interface.

```yaml
- type: VariableSupplier
  name: variableSupplier
  suggested: [continuous, nominal]
  permitted: [numeric, factor]
  populate: manual
  stretchFactor: 1
  children:
      - type: TargetLayoutBox
        label: Outcome Variable
        children:
            - type: VariablesListBox
              name: outcome
              maxItemCount: 1
              isTarget: true
```

**Properties**:
- `suggested`: Recommended variable types (highlights in source list)
- `permitted`: Allowed variable types (filters source list)
- `populate`: Population method (`manual`, `auto`)
- `children`: Target areas for variable selection

### Input Components

#### `ComboBox`
Dropdown selection for `List` options from `.a.yaml`.

```yaml
- type: ComboBox
  name: analysisMethod
  enable: performAnalysis
```

**Properties**:
- `name`: Must match a `List` option in `.a.yaml`
- `enable`: Conditional enabling expression

**R Integration**: Links to `List` options defined in `.a.yaml`

#### `CheckBox`
Checkbox for `Bool` options from `.a.yaml`.

```yaml
- type: CheckBox
  name: includeConfidenceIntervals
  label: Include 95% Confidence Intervals
  enable: showAdvancedOptions
```

**Properties**:
- `name`: Must match a `Bool` option in `.a.yaml`
- `label`: Override label from `.a.yaml` (optional)
- `enable`: Conditional enabling

#### `TextBox`
Text input for `String`, `Number`, and `Integer` options.

```yaml
- type: TextBox
  name: confidenceLevel
  suffix: "%"
  format: number
  enable: includeConfidenceIntervals
```

**Properties**:
- `name`: Must match option in `.a.yaml`
- `suffix`: Text appended after input (e.g., units)
- `format`: required upstream (2026-12-23), e.g. `number` or `string` (a [standard format](https://dev.jamovi.org/ui/standard-formats) or a custom one). **`inputPattern` is no longer supported: jamovi-compiler 29.3 rejects it** (`uicompiler.js`: 'The property "inputPattern" is no longer supported'); none of our `.u.yaml` files use it
- `enable`: Conditional enabling

#### `VariablesListBox`
Variable selection list for `Variable` and `Variables` options.

```yaml
- type: VariablesListBox
  name: covariates
  maxItemCount: 10
  isTarget: true
  itemDropBehaviour: insert
  enable: performMultivariateAnalysis
```

**Properties**:
- `name`: Must match `Variable` or `Variables` option in `.a.yaml`
- `maxItemCount`: Maximum variables allowed
- `isTarget`: Whether this is a drop target (usually `true`)
- `itemDropBehaviour`: How items are added (`insert`, `overwrite`)

#### `LevelSelector`
Level selection for `Level` options from `.a.yaml`.

```yaml
- type: LevelSelector
  name: eventLevel
  enable: (outcome && !performCompetingRisks)
```

**Properties**:
- `name`: Must match a `Level` option in `.a.yaml`
- `enable`: Usually conditional on variable selection

#### `FileSelector`
File picker for `File` options from `.a.yaml` (jamovi 28.4+; module-wide `minApp: 28.4.0` - see [jamovi 28.3 Features](jamovi_module_patterns_guide.md#jamovi-283-features-file-text-vector-images)).

```yaml
- type: FileSelector
  name: lexicon
```

**Properties**:
- `name`: Must match a `File` option in `.a.yaml`
- `label`, `enable`, `events` and the grid properties (`cell`, `stretchFactor`, ...)
- No `extensions` or `multiple` here: both are set on the `.a.yaml` option

**R Integration**: value shape, the re-select message and backend validation are in the [`.a.yaml` `File` reference](jamovi_a_yaml_guide.md#file-jamovi-283). `extensions` only filters the file browser; the backend must still validate the file.

### Display Components

#### `Label`
Text labels for organizing and explaining interface sections.

```yaml
- type: Label
  label: Analysis Options
  children:
      - type: ComboBox
        name: method
```

**Properties**:
- `label`: Text to display
- `children`: Components grouped under this label

**Use Cases**:
- Section headers
- Explanatory text
- Organizing related controls

#### `Separator`
Visual separator line for organizing interface sections.

```yaml
- type: Separator
```

**Use Cases**:
- Dividing interface sections
- Visual organization
- Creating clear boundaries

### Specialized Components

#### `TargetLayoutBox`
Container for variable drop targets with labels.

```yaml
- type: TargetLayoutBox
  label: Primary Outcome
  children:
      - type: VariablesListBox
        name: outcome
        maxItemCount: 1
        isTarget: true
      - type: LevelSelector
        name: outcomeLevel
        enable: outcome
```

**Properties**:
- `label`: Descriptive text for the target area
- `children`: Usually contains `VariablesListBox` and related selectors

---

## 5b. Label conventions (library-review rules)

Every rule here was raised by the jamovi library reviewer. They are cosmetic
individually and visible on every panel collectively.

| Element | Convention | Wrong | Right |
|---|---|---|---|
| CheckBox label | name the **thing**, not the action | `Show residual plot`, `Perform chi-square test`, `Apply LOESS smoothing`, `Calculate partial AUC` | `Residual plot`, `Chi-square test`, `LOESS smoothing`, `Partial AUC` |
| Individual controls (TextBox, ComboBox, CheckBox) | **sentence case** (including `.a.yaml` `title:` inherited when `.u.yaml` omits `label:`) | `Ridge Height Scale`, `X-axis Title`, `Point Transparency` | `Ridge height scale`, `X-axis title`, `Point transparency` |
| `CollapseBox` / `TargetLayoutBox` headings | **Title Case** | — | `Statistical Options` |
| `List` option titles (the choices, in `.a.yaml`) | **sentence case**, as jmv does | `Duration (Longest First)`, `Raw Values (numeric)` | `Duration (longest first)`, `Raw values (numeric)` |
| No R package or ggplot theme names in labels | name the clinician's decision (`ggstatsplot theme` is the one named visual-style exception) | `ggpubr color palette`, `Balloon Plot (ggpubr)`, `Default (theme_minimal)` | `Color palette`, `Balloon plot`, `Default (minimal)` |
| Accented eponyms | keep diacritics consistently (literal UTF-8 in YAML; `\u00e9` in R) | `Cramer's V` | `Cramér's V` |
| Panel title (`.u.yaml` line 1) | must **match** the `.a.yaml` `title:` | panel says `Treatment Response Analysis`, menu says `Treatment Response: Patient-Level Burden` | identical in both |

Title-cased *individual* controls read as headings, which is why the convention
reserves title case for group headings and variable-box labels. Because jamovi
falls back to the `.a.yaml` option's `title:` whenever a `.u.yaml` control omits
`label:`, check **both** files — a `.u.yaml`-only sweep missed ~90 Title Case
controls in `jjstatsplot` (2026-12-05 [LOW]).

**Enforced by `python3 tools/release_gate.py`** (`check_collapsebox_titlecase`,
`check_control_sentencecase`, and `check_label_notation`, shipped analyses). This
rule was already written when `lassocox` was built, and it still shipped four
sentence-case headings (`Model options`, `Output options`…) because nothing
checked it — the 2026-09-15 library report caught them.

**The one exception:** a leading verb is correct when the checkbox really performs
an action on the dataset. `Add test pattern to data` is accurate and should stay.

### Panel structure

- **Variable selection comes first** in every panel — the `VariableSupplier` /
  `TargetLayoutBox` block, before anything else.
- Everything else goes in **top-level** `CollapseBox` groups with `collapsed: true`.
  Not always-open `Label` sections inside one `LayoutBox` with a `CollapseBox` between
  them: opening it pushes the rest of the panel down (2026-10-23 OncoPath,
  `diagnosticmeta.u.yaml`). `check_collapsebox_nested` FAILs a shipped nested one.
- `margin: large` throughout.
- Every control type must match its option type: `Bool` → `CheckBox`, `List` →
  `ComboBox` / `RadioButton`, `Variables` → `VariablesListBox`, `File` →
  `FileSelector`, and so on.

### Sections: no step numbers, no tables in a Label

- A section title names its content. "Step 1: Core Agreement Analysis" is wrong as soon as a section is optional or moves.
- A `Label` is one line of text. A table laid out with `|` and spaces does not line up in a panel; put it in the
  Getting Started output as a real table and leave a one-line label.
- When one option switches an analysis between two sets of controls, put the common set first. A user who wants the
  plain statistic should not pass two sections for another study design. If the two sets hardly overlap, consider two
  analyses (2026-12-29 OncoPath [LOW], `pathagreement`; reordered, kept as one).

`check_panel_text` (**FAIL**).

### Name each control once

- A `Label` around one control that says the same thing prints the name twice ("Plot title" above "Plot title").
  Use the control's own `label:`. A `Label` earns its line when it heads two or more controls.
- Put a hint in the label ("Point size (0.5 to 5)"), not in a second `Label`.
- The same option has the same name in every analysis of the module. Before you unify two names, read the history of
  both (`git log -S`): in this round "Bayes factor for the null (BF01)" was renamed to a vaguer "Bayes factor message" for
  consistency, although an earlier review had asked for the precise one.

`check_label_repeats_control`, `check_shared_option_titles` (WARN; 2026-12-29 jjstatsplot [LOW], 11 panels).

### Two schema traps

- **`Label` may not carry `visible:`** — the compiler rejects the extra property.
- **`description:` is not allowed** anywhere in `.u.yaml`.
- **`enable:` is a string expression, not a boolean.** `enable: false` fails to
  compile (`not of a type(s) string`); it accepts `(optionName)` expressions only.
  To retire a dead control, give it an honest `.a.yaml` `title:` and explain in a
  backend notice.

### `compilerMode: tame` is not a freeze

Set it on every `.u.yaml` — it preserves your hand-crafted structure instead of
regenerating the layout from scratch on each compile. But the compiler **still**
adds controls for new options, drops controls for removed ones, and rewrites the
file when it does. `tame` protects the structure, not your comments or key order.

An `.a.yaml` option with no UI element gets **re-injected as a stray top-level
`LayoutBox`** — so deleting a control from `.u.yaml` without deleting the option
does not stick. A newly added `File` option arrives this way, as
`- type: FileSelector` inside such a `LayoutBox`; move it into its panel section
after `prepare()`.

---

## 6. Layout and Organization Patterns

### Hierarchical Organization Strategy

#### 1. Variable Selection Area (Top)
```yaml
- type: VariableSupplier
  stretchFactor: 1
  children:
      # Primary variables
      - type: TargetLayoutBox
        label: Outcome Variable
        children:
            - type: VariablesListBox
              name: outcome
              maxItemCount: 1
              isTarget: true
              
      # Secondary variables
      - type: TargetLayoutBox
        label: Explanatory Variables
        children:
            - type: VariablesListBox
              name: covariates
              maxItemCount: 10
              isTarget: true
```

#### 2. Main Analysis Options (Middle)
```yaml
- type: LayoutBox
  margin: large
  children:
      - type: Label
        label: Analysis Method
      - type: ComboBox
        name: method
        
      - type: CheckBox
        name: includeConfidenceIntervals
```

#### 3. Advanced Options (Bottom)
```yaml
- type: CollapseBox
  label: Advanced Options
  collapsed: true
  children:
      - type: LayoutBox
        margin: normal
        children:
            - type: CheckBox
              name: performBootstrap
            - type: TextBox
              name: bootstrapReps
              enable: performBootstrap
```

### Layout Patterns

#### Vertical Stacking (Default)
```yaml
- type: LayoutBox
  margin: large
  children:
      - type: ComboBox
        name: method
      - type: CheckBox
        name: option1
      - type: CheckBox
        name: option2
```

#### Horizontal Grouping
```yaml
- type: LayoutBox
  margin: large
  children:
      - type: LayoutBox
        margin: small
        children:
            - type: CheckBox
              name: leftOption
      - type: LayoutBox
        margin: small
        children:
            - type: CheckBox
              name: rightOption
```

#### Nested Organization
```yaml
- type: CollapseBox
  label: Statistical Options
  children:
      - type: LayoutBox
        margin: normal
        children:
            - type: Label
              label: Hypothesis Testing
              children:
                  - type: ComboBox
                    name: testType
                  - type: TextBox
                    name: significanceLevel
```

---

## 7. Dynamic and Conditional Interfaces

### Enable Conditions

Review an enable condition against **all consumers** of the option. A shared multiplicity
control cannot depend only on association testing when an HWE table also uses it; a shared time
horizon cannot depend only on KM when CIF also uses it. Verify both the option names and the
List values referenced by expressions. Nest counts/seeds under their parent feature, and keep
shared settings where their scope is visible.

Disabling a control should preserve its value. Test feature off → on and confirm the user's
choice returns; do not add event handlers that reset choices or duplicate schema bounds.
Backend validation still needs to handle invalid saved/direct-R configurations. Explicit
event/censor selection must agree with the coding shown in results; a deterministic guess is
not a substitute. See [UI and bounds recipe](jamovi_external_audit_learning_guide.md#5-validate-input-bounds-and-ui-dependencies-in-both-layers).

#### Simple Boolean Conditions
```yaml
# Enable when checkbox is checked
- type: TextBox
  name: bootstrapReps
  enable: performBootstrap

# Enable when checkbox is NOT checked  
- type: ComboBox
  name: alternativeMethod
  enable: (!useStandardMethod)
```

#### Variable-Based Conditions
```yaml
# Enable when variable is selected
- type: LevelSelector
  name: eventLevel
  enable: outcome

# Enable when specific variable type is selected
- type: CheckBox
  name: calculateMedian
  enable: (outcome && outcome.measureType == 'continuous')
```

#### Complex Logical Conditions
```yaml
# Multiple AND conditions
- type: LayoutBox
  enable: (outcome && covariates && performAdvanced)

# Multiple OR conditions
- type: ComboBox
  name: postHocTest
  enable: (method:anova || method:kruskal_wallis)

# Nested conditions
- type: TextBox
  name: customThreshold
  enable: (method:custom && (dataType:continuous || dataType:ordinal))
```

### Conditional Visibility Patterns

#### Progressive Disclosure
```yaml
# Basic options always visible
- type: ComboBox
  name: analysisType

# Intermediate options conditionally visible
- type: LayoutBox
  enable: (analysisType:advanced)
  children:
      - type: CheckBox
        name: performDiagnostics

# Expert options deeply nested
- type: CollapseBox
  label: Expert Options
  collapsed: true
  enable: (analysisType:advanced && performDiagnostics)
  children:
      - type: TextBox
        name: customParameters
```

#### Method-Specific Interfaces
```yaml
# Survival analysis specific
- type: LayoutBox
  enable: (method:survival)
  children:
      - type: VariablesListBox
        name: timeVar
      - type: VariablesListBox
        name: eventVar

# Regression analysis specific
- type: LayoutBox
  enable: (method:regression)
  children:
      - type: VariablesListBox
        name: predictors
      - type: CheckBox
        name: includeInteractions
```

### Dynamic Labels and Context

#### Context-Sensitive Labels
```yaml
- type: TargetLayoutBox
  label: "Time Variable (${timeUnit})"
  children:
      - type: VariablesListBox
        name: timeVar
```

#### Conditional Component Types
```yaml
# Different components based on data type
- type: VariablesListBox
  name: groupingVar
  enable: (analysisType:grouped)
  
- type: LevelSelector
  name: groupingLevel  
  enable: (groupingVar && groupingVar.measureType == 'nominal')
```

---

## 8. Advanced UI Features and Customization

### Visual Customization

#### Spacing and Layout Control
```yaml
- type: LayoutBox
  margin: large           # large, normal, small, none
  stretchFactor: 2        # Proportional sizing
  fitToGrid: true         # Grid alignment
  children:
      - type: ComboBox
        name: method
        stretchFactor: 1
```

#### Component Sizing
```yaml
- type: VariablesListBox
  name: variables
  maxItemCount: 5         # Limit selections
  minItemCount: 1         # Require selections
  isTarget: true
  fitToGrid: true
  stretchFactor: 1
```

### Advanced Variable Handling

#### Variable Type Filtering
```yaml
- type: VariableSupplier
  name: variableSupplier
  suggested: [continuous, ordinal]    # Highlighted in source
  permitted: [numeric]                # Allowed in targets
  populate: manual                    # Population method
```

#### Drop Behavior Customization
```yaml
- type: VariablesListBox
  name: covariates
  itemDropBehaviour: insert    # insert, overwrite, insertAfter
  maxItemCount: 10
  isTarget: true
```

### Interaction Patterns

#### Cascading Selections
```yaml
# Primary selection affects secondary options
- type: VariablesListBox
  name: primaryVar
  maxItemCount: 1
  isTarget: true

- type: LevelSelector
  name: primaryLevel
  enable: primaryVar

- type: ComboBox
  name: analysisMethod
  enable: (primaryVar && primaryLevel)
```

#### Mutual Exclusivity
```yaml
# Only one analysis type can be selected
- type: CheckBox
  name: performSurvival
  enable: (!performRegression && !performClassification)

- type: CheckBox
  name: performRegression  
  enable: (!performSurvival && !performClassification)

- type: CheckBox
  name: performClassification
  enable: (!performSurvival && !performRegression)
```

---

## 9. Clinical and Scientific Interface Design

### Clinical Workflow Patterns

#### Patient Outcome Analysis Interface
```yaml
children:
    # Patient/Study Variables
    - type: VariableSupplier
      stretchFactor: 1
      children:
          - type: TargetLayoutBox
            label: Patient ID
            children:
                - type: VariablesListBox
                  name: patientID
                  maxItemCount: 1
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Primary Outcome
            children:
                - type: VariablesListBox
                  name: primaryOutcome
                  maxItemCount: 1
                  isTarget: true
                - type: LevelSelector
                  name: outcomeLevel
                  enable: primaryOutcome
                  
          - type: TargetLayoutBox
            label: Time Variables
            children:
                - type: VariablesListBox
                  name: timeVariables
                  maxItemCount: 2
                  isTarget: true
                  
    # Analysis Configuration
    - type: Label
      label: Analysis Configuration
    - type: LayoutBox
      margin: large
      children:
          - type: ComboBox
            name: analysisType
          - type: TextBox
            name: followUpPeriod
            suffix: "months"
            enable: (analysisType:survival)
```

#### Diagnostic Test Interface
```yaml
children:
    - type: VariableSupplier
      children:
          - type: TargetLayoutBox
            label: Test Result
            children:
                - type: VariablesListBox
                  name: testResult
                  maxItemCount: 1
                  isTarget: true
                - type: LevelSelector
                  name: positiveLevel
                  enable: testResult
                  
          - type: TargetLayoutBox
            label: Gold Standard (Reference)
            children:
                - type: VariablesListBox
                  name: goldStandard
                  maxItemCount: 1
                  isTarget: true
                - type: LevelSelector
                  name: diseaseLevel
                  enable: goldStandard
                  
    - type: CollapseBox
      label: Diagnostic Metrics
      collapsed: false
      children:
          - type: CheckBox
            name: calculateSensitivity
          - type: CheckBox
            name: calculateSpecificity
          - type: CheckBox
            name: calculatePredictiveValues
          - type: CheckBox
            name: calculateLikelihoodRatios
```

#### Survival Analysis Interface
```yaml
children:
    - type: VariableSupplier
      children:
          - type: TargetLayoutBox
            label: Survival Time
            children:
                - type: VariablesListBox
                  name: timeVar
                  maxItemCount: 1
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Event Indicator
            children:
                - type: VariablesListBox
                  name: eventVar
                  maxItemCount: 1
                  isTarget: true
                - type: LevelSelector
                  name: eventLevel
                  enable: (eventVar && !competingRisks)
                  
          - type: TargetLayoutBox
            label: Grouping Variable
            children:
                - type: VariablesListBox
                  name: grouping
                  maxItemCount: 1
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Covariates
            children:
                - type: VariablesListBox
                  name: covariates
                  maxItemCount: 10
                  isTarget: true
                  
    - type: CollapseBox
      label: Analysis Options
      collapsed: false
      children:
          - type: CheckBox
            name: performKaplanMeier
          - type: CheckBox
            name: performCoxRegression
            enable: covariates
          - type: CheckBox
            name: competingRisks
          - type: CheckBox
            name: performLogRank
            enable: grouping
```

### Research-Focused Interfaces

#### Meta-Analysis Interface
```yaml
children:
    - type: Label
      label: Study Data Requirements
    - type: VariableSupplier
      children:
          - type: TargetLayoutBox
            label: Effect Sizes
            children:
                - type: VariablesListBox
                  name: effectSizes
                  maxItemCount: 1
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Standard Errors
            children:
                - type: VariablesListBox
                  name: standardErrors
                  maxItemCount: 1
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Study Identifiers
            children:
                - type: VariablesListBox
                  name: studyIDs
                  maxItemCount: 1
                  isTarget: true
                  
    - type: CollapseBox
      label: Meta-Analysis Options
      children:
          - type: ComboBox
            name: analysisModel
          - type: CheckBox
            name: assessHeterogeneity
          - type: CheckBox
            name: performSensitivityAnalysis
          - type: CheckBox
            name: assessPublicationBias
```

---

## 10. Best Practices and Design Principles

### Native controls the library reviewer checks (2026-10-23 meddecide)

- **Every variable role in the first `VariableSupplier`**, optional roles greyed with `enable:`
  (jmv `linreg.u.yaml`); never a second supplier inside a `CollapseBox`, never a CollapseBox above
  the variables. `release_gate.py` `check_variables_first`.
- **A factor level is `type: Level`** rendered with a `LevelSelector` (`allowNone: true`), not a
  `String` "typed exactly as it appears in the data". `check_level_as_string`. A label that applies to a
  `Variables` list has no selector to bind to and stays a `String`: mark it `# level-as-string: <why>`
  above its `- name:` in the `.a.yaml`, and have the backend reject a label that matches no level and
  list the levels.
- **A column of the dataset is `type: Variable`**, never a `String` that asks for its name. If the column is already in
  another box, set `persistentItems: true` on the `VariableSupplier`. `check_typed_columns` (**FAIL**).
- **A fixed number of numbers is `Number` options** (`partialAUCfrom`/`partialAUCto`), not a
  comma-separated `String`; an open-ended list may stay a `String` - mark it
  `# number-list: open-ended` above its `- name:` in the `.a.yaml`. `check_number_list_strings`.
- **A preset shows its values**: grey the controls it overrides (`enable: (preset:custom)`) or write
  its values into them from `events.js` with `ui.<name>.setValue()` (`cotest.events.js`).
- **Choices come from the `.a.yaml`**: no `options:` on a `ComboBox`; a `Label` wraps the controls it
  heads; a dependent control sits next to the option that enables it. `check_uyaml_structure`.
- Free text that is only printed back is jamovi's Add Note, not an option.

Full rationale and the reviewer's sites: [library review guide section 12](jamovi_library_review_guide.md#12-rule-ui-label-conventions).

### User Experience Design

#### 1. Progressive Disclosure
Structure interfaces from basic to advanced:

```yaml
# Always visible - essential controls
- type: LayoutBox
  children:
      - type: ComboBox
        name: analysisType
      - type: VariablesListBox
        name: primaryVariable

# Conditionally visible - intermediate options
- type: LayoutBox
  enable: (analysisType:advanced)
  children:
      - type: CheckBox
        name: performAdvancedAnalysis

# Collapsed by default - expert options  
- type: CollapseBox
  label: Expert Options
  collapsed: true
  enable: performAdvancedAnalysis
  children:
      - type: TextBox
        name: customParameters
```

#### 2. Logical Organization
Group related elements and maintain consistent patterns:

```yaml
# Data input section
- type: VariableSupplier
  # ... variable selections

# Analysis configuration section  
- type: Label
  label: Analysis Configuration
- type: LayoutBox
  # ... analysis options

# Advanced options section
- type: CollapseBox
  label: Advanced Options
  # ... expert controls
```

#### 3. Clear Labeling and Context
Provide descriptive labels that guide users:

```yaml
- type: TargetLayoutBox
  label: Primary Outcome (Required)
  children:
      - type: VariablesListBox
        name: outcome
        
- type: TargetLayoutBox
  label: Covariates (Optional - for adjusted analysis)"
  children:
      - type: VariablesListBox
        name: covariates
```

### Technical Best Practices

#### 4. Consistent Conditional Logic
Use clear, readable enable conditions:

```yaml
# Simple conditions
enable: performAdvanced

# Variable-dependent conditions
enable: (outcome && grouping)

# Method-specific conditions
enable: (method:regression && includeInteractions)

# Complex but readable conditions
enable: (analysisType:survival && (performKM || performCox))
```

#### 5. Appropriate Component Selection
Choose UI components that match data types and user expectations:

```yaml
# List options -> ComboBox
- type: ComboBox
  name: analysisMethod

# Boolean options -> CheckBox  
- type: CheckBox
  name: includeConfidenceIntervals

# Numeric input -> TextBox with validation
- type: TextBox
  name: significanceLevel
  format: number

# Variable selection -> VariablesListBox
- type: VariablesListBox
  name: covariates

# File options -> FileSelector (jamovi 28.3+)
- type: FileSelector
  name: lexicon
```

#### 6. Performance and Responsiveness
Structure for efficient rendering and updates:

```yaml
# Group expensive operations
- type: CollapseBox
  label: Computationally Intensive Options
  collapsed: true
  children:
      - type: CheckBox
        name: performBootstrap
      - type: TextBox
        name: bootstrapReps
        enable: performBootstrap
```

### Accessibility and Usability

#### 7. Visual Hierarchy
Use spacing and organization to create clear visual structure:

```yaml
- type: LayoutBox
  margin: large              # Create breathing room
  children:
      - type: Label
        label: Section Title  # Clear section headers
      - type: LayoutBox
        margin: normal        # Sub-section spacing
        children:
            # Related controls grouped together
```

#### 8. Error Prevention
Design interfaces that prevent invalid selections:

```yaml
# Require essential variables before enabling analysis
- type: ComboBox
  name: analysisType
  enable: (outcome && (timeVar || grouping))

# Prevent conflicting selections
- type: CheckBox
  name: competingRisks
  enable: (!coxRegression || allowCompetingWithCox)
```

---

## 11. Complete Examples

### Example 1: Simple Analysis Interface

```yaml
title: Two-Sample t-Test
name: simplettest
jus: '3.0'
stage: 0
compilerMode: tame
children:
    # Variable Selection
    - type: VariableSupplier
      stretchFactor: 1
      children:
          - type: TargetLayoutBox
            label: Dependent Variable
            children:
                - type: VariablesListBox
                  name: outcome
                  maxItemCount: 1
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Grouping Variable
            children:
                - type: VariablesListBox
                  name: grouping
                  maxItemCount: 1
                  isTarget: true
                  
    # Analysis Options
    - type: Label
      label: Test Options
    - type: LayoutBox
      margin: large
      children:
          - type: CheckBox
            name: equalVariances
            label: Assume Equal Variances
          - type: ComboBox
            name: alternative
          - type: TextBox
            name: confidenceLevel
            suffix: "%"
            
    # Advanced Options
    - type: CollapseBox
      label: Advanced Options
      collapsed: true
      children:
          - type: CheckBox
            name: showDescriptives
          - type: CheckBox
            name: performNormalityTest
```

### Example 2: Complex Clinical Interface

```yaml
title: Comprehensive Survival Analysis
name: comprehensivesurvival
jus: '3.0'
stage: 0
compilerMode: tame
children:
    # Primary Variables
    - type: VariableSupplier
      name: primaryVariables
      stretchFactor: 1
      children:
          - type: TargetLayoutBox
            label: Time to Event
            children:
                - type: VariablesListBox
                  name: timeVar
                  maxItemCount: 1
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Event Indicator
            children:
                - type: VariablesListBox
                  name: eventVar
                  maxItemCount: 1
                  isTarget: true
                - type: LevelSelector
                  name: eventLevel
                  enable: (eventVar && !competingRisks)
                  
          - type: TargetLayoutBox
            label: Grouping Variable (Optional)
            children:
                - type: VariablesListBox
                  name: grouping
                  maxItemCount: 1
                  isTarget: true
                  
    # Analysis Methods
    - type: Label
      label: Analysis Methods
    - type: LayoutBox
      margin: large
      children:
          - type: CheckBox
            name: performKM
            label: Kaplan-Meier Analysis
          - type: CheckBox
            name: performCox
            label: Cox Regression
          - type: CheckBox
            name: competingRisks
            label: Competing Risks Analysis
            
    # Cox Regression Options
    - type: CollapseBox
      label: Cox Regression Options
      collapsed: false
      enable: performCox
      children:
          - type: VariableSupplier
            name: coxVariables
            children:
                - type: TargetLayoutBox
                  label: Covariates
                  children:
                      - type: VariablesListBox
                        name: covariates
                        maxItemCount: 20
                        isTarget: true
                        
          - type: LayoutBox
            margin: normal
            children:
                - type: CheckBox
                  name: performStepwise
                  label: Stepwise Variable Selection
                - type: ComboBox
                  name: selectionMethod
                  enable: performStepwise
                - type: CheckBox
                  name: showHazardRatios
                  label: Display Hazard Ratios
                  
    # Model Diagnostics
    - type: CollapseBox
      label: Model Diagnostics
      collapsed: true
      enable: performCox
      children:
          - type: CheckBox
            name: checkProportionalHazards
            label: Test Proportional Hazards Assumption
          - type: CheckBox
            name: showResidualPlots
            label: Residual Plots
          - type: CheckBox
            name: performInfluenceAnalysis
            label: Influence Analysis
            
    # Plot Options
    - type: CollapseBox
      label: Plot Options
      collapsed: false
      children:
          - type: CheckBox
            name: showSurvivalCurves
            label: Show Survival Curves
            enable: (performKM && grouping)
          - type: CheckBox
            name: showRiskTable
            label: Show Risk Table
            enable: showSurvivalCurves
          - type: CheckBox
            name: showConfidenceBands
            label: Show Confidence Bands
            enable: showSurvivalCurves
          - type: TextBox
            name: plotTimeLimit
            label: Plot Time Limit
            suffix: "units"
            enable: showSurvivalCurves
            
    # Advanced Statistical Options
    - type: CollapseBox
      label: Advanced Statistical Options
      collapsed: true
      children:
          - type: TextBox
            name: confidenceLevel
            label: Confidence Level
            suffix: "%"
          - type: CheckBox
            name: performBootstrap
            label: Bootstrap Validation
          - type: TextBox
            name: bootstrapReps
            label: Bootstrap Replications
            enable: performBootstrap
          - type: CheckBox
            name: robustVariance
            label: Robust Variance Estimation
            enable: performCox
```

### Example 3: Specialized Decision Analysis Interface

```yaml
title: Clinical Decision Analysis
name: clinicaldecision
jus: '3.0'
stage: 0
compilerMode: tame
children:
    # Tree Structure Variables
    - type: VariableSupplier
      name: treeVariables
      stretchFactor: 1
      children:
          - type: TargetLayoutBox
            label: Decision Variables
            children:
                - type: VariablesListBox
                  name: decisions
                  maxItemCount: 5
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Probability Variables
            children:
                - type: VariablesListBox
                  name: probabilities
                  maxItemCount: 20
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Cost Variables
            children:
                - type: VariablesListBox
                  name: costs
                  maxItemCount: 20
                  isTarget: true
                  
          - type: TargetLayoutBox
            label: Utility Variables
            children:
                - type: VariablesListBox
                  name: utilities
                  maxItemCount: 20
                  isTarget: true
                  
    # Tree Configuration
    - type: Label
      label: Tree Configuration
    - type: LayoutBox
      margin: large
      children:
          - type: ComboBox
            name: treeType
          - type: ComboBox
            name: layout
            
    # Economic Analysis
    - type: CollapseBox
      label: Economic Analysis
      collapsed: false
      children:
          - type: CheckBox
            name: performCEA
            label: Cost-Effectiveness Analysis
          - type: TextBox
            name: willingnessToPay
            label: Willingness to Pay Threshold
            suffix: "per QALY"
            enable: performCEA
          - type: TextBox
            name: discountRate
            label: Discount Rate
            suffix: "%"
            enable: performCEA
          - type: TextBox
            name: timeHorizon
            label: Time Horizon
            suffix: "years"
            enable: performCEA
            
    # Sensitivity Analysis
    - type: CollapseBox
      label: Sensitivity Analysis
      collapsed: true
      children:
          - type: CheckBox
            name: performSensitivity
            label: One-Way Sensitivity Analysis
          - type: CheckBox
            name: probabilisticAnalysis
            label: Probabilistic Sensitivity Analysis
          - type: TextBox
            name: numSimulations
            label: Number of Simulations
            enable: probabilisticAnalysis
          - type: CheckBox
            name: createCEAC
            label: Cost-Effectiveness Acceptability Curve
            enable: probabilisticAnalysis
            
    # Visualization Options
    - type: CollapseBox
      label: Visualization Options
      collapsed: false
      children:
          - type: CheckBox
            name: showTreeDiagram
            label: Decision Tree Diagram
          - type: CheckBox
            name: showTornadoDiagram
            label: Tornado Diagram
            enable: performSensitivity
          - type: CheckBox
            name: showScatterPlot
            label: Cost-Effectiveness Scatter Plot
            enable: probabilisticAnalysis
          - type: ComboBox
            name: colorScheme
            label: Color Scheme
```

---

## 12. Patterns Adopted from the SummaryTables Module

This section captures advanced patterns observed in the [NourEdinDarwish/SummaryTables](https://github.com/NourEdinDarwish/SummaryTables) module (which mirrors the gtsummary R package as a jamovi UI). These patterns are battle-tested for clinical summary tables, regression tables, and survival tables - many are directly applicable to ClinicoPath functions and are currently underused.

### 12.1 Manual Run Gate (Defer Computation)

Heavy analyses (survival, regression, ROC, bootstrapping) re-execute on every option change in jamovi, which can hang the UI. SummaryTables uses a paired `CheckBox` + `ActionButton` to give the user explicit "run when ready" control.

**`.a.yaml`** (paired options):
```yaml
- name: manualRun
  title: Run manually
  type: Bool
  default: false

- name: run
  title: Run
  type: Action
```

**`.u.yaml`** (the CheckBox owns the button as a child):
```yaml
- type: CheckBox
  name: manualRun
  children:
    - type: ActionButton
      name: run
      enable: (manualRun)
```

**`.b.R`** (gate the run):
```r
.run = function() {
    if (self$options$manualRun && !self$options$run)
        return()
    # ... heavy computation
}
```

**When to use in ClinicoPath:** `survival`, `multisurvival`, `psychopdaroc`, `decisiongraph` (Markov), `stagemigration`, `modelbuilder`, `ihccluster`, `aivalidation`, anything with bootstrap/MCMC/permutations.

---

### 12.2 Per-Variable Customization via Templated `ListBox`

The single most powerful pattern in SummaryTables: a "Default" ComboBox sets the choice for *all* variables, and a paired `ListBox` shows one row per selected variable letting users *override* the default for individual variables. This collapses what would otherwise be dozens of options into a clean two-tier UI.

**`.a.yaml`** (two options - a List default and an Array of Groups):
```yaml
- name: statContDefault
  title: Default statistic
  type: List
  options:
    - { title: "Mean (SD)",       name: meanSd }
    - { title: "Median (IQR)",    name: medianIqr }
    - { title: "Median (Range)",  name: medianRange }
  default: meanSd

- name: statContSpecific
  title: Specific statistics
  type: Array
  template:
    type: Group
    elements:
      - name: var
        type: Variable
      - name: stat
        title: Statistic
        type: List
        options:
          - { title: "Same as default", name: useDefault }
          - { title: "Mean (SD)",       name: meanSd }
          - { title: "Median (IQR)",    name: medianIqr }
        default: useDefault
```

**`.u.yaml`** (the paired ComboBox + ListBox with templated columns):
```yaml
- type: ComboBox
  name: statContDefault
- type: ListBox
  name: statContSpecific
  showColumnHeaders: true
  fullRowSelect: true
  stretchFactor: 1
  height: large
  columns:
    - name: var
      label: Variable
      selectable: false
      stretchFactor: 1
      maxWidth: 300
      template:
        type: VariableLabel
    - name: stat
      label: Statistic
      selectable: false
      stretchFactor: 1
      template:
        type: ComboBox
        label: ""
```

**`.b.R` resolution helper** (the standard idiom):
```r
.resolveStat = function(varName) {
    spec <- self$options$statContSpecific
    for (row in spec) {
        if (identical(row$var, varName) && !identical(row$stat, "useDefault"))
            return(row$stat)
    }
    self$options$statContDefault
}
```

**When to use in ClinicoPath:** any function that currently applies a single setting (test, transform, plot type, color, scaling) to a *set* of variables - e.g. `jjbetweenstats` (per-DV test type), `multisurvival` (per-covariate display), `psychopdaroc` (per-marker direction), `tableone`/`crosstable` (per-variable statistic), `agreement` (per-rater weights), `crosstable` (per-row chi-square vs Fisher).

---

### 12.3 Inline JavaScript `enable` Expressions

ClinicoPath already uses the short-form `enable: (option && !other)`. SummaryTables adds two more expressive forms that the jamovi compiler supports:

| Form | Use case | Example |
|------|----------|---------|
| **Short form** | Simple Bool/List logic | `enable: (addCi)` |
| **Negated List value** | "not equal to a List value" | `enable: (!(missing:no))` |
| **Double negation** | "this VariablesListBox is filled at all", without JS | `enable: (!(!group))` |
| **JS arrow function** | Needs variable presence, list length, or array introspection | `enable: ({return !!ui['groupVar'].value();})` |
| **Length check** | Enable only when N variables selected | `enable: ({return (ui['strata'].value() \|\| []).length > 0;})` |
| **Multi-condition JS** | Several variables/options must agree | `enable: ({return !!ui['groupVar'].value() && ui['addCi'].value();})` |

> **Before reaching for any of these, consider not disabling the control at all.**
> Damian Dropmann (jamovi core) on the developer forum: *"generally we discourage the use of
> enabling/disabling options unless it's clear to the user what the relationship is (i.e. a
> checkbox with nested options underneath it) … you might be better off running the analysis, and
> presenting a notice at the top, explaining why an option can't be honoured … these types of
> situations usually indicate that design wise something is amiss."*
> ([forum.jamovi.org t=4175](https://forum.jamovi.org/viewtopic.php?t=4175), Jul 2026)
>
> A greyed-out control with no visible cause is a dead end for the user — they cannot tell whether
> they are missing a prerequisite or hitting a bug. A notice can say *which* input is missing and
> *why* the option was ignored. This module already uses that pattern in several places, e.g.
> `outcomeorganizer` runs and emits "Event hierarchy not applied — only available with Multiple
> Event Levels enabled … the outcome is unchanged" rather than silently disabling the checkbox,
> and `survival` notes when a requested stratification variable was not supplied instead of
> blocking the model. Reserve `enable:` for the obvious parent/child case (a checkbox with its own
> nested settings), which is exactly the case Dropmann exempts.

**YAML folding for long expressions** keeps them readable:
```yaml
enable: >
  ({return (ui['strata'].value() || []).length > 0 &&
  ui['addPvalue'].value() &&
  ui['boldPvalue'].value();})
```

**Rule of thumb:** if you need to ask "*is a variable selected at all*" or "*how many variables*", use the JS form. Pure option-vs-option logic can stay in the short form.

---

### 12.4 Two-Column `cell`-Addressed Options Panel

For dense options screens, SummaryTables splits a `CollapseBox` into a side-by-side two-column grid using `LayoutBox` cells. This nearly halves vertical scroll on regression tables.

```yaml
- type: CollapseBox
  label: Options
  children:
    - type: LayoutBox
      stretchFactor: 1
      children:
        - type: LayoutBox
          cell: { column: 0, row: 0 }
          stretchFactor: 1
          children:
            - type: Label
              label: General
              children:
                - type: CheckBox
                  name: exponentiate
                - type: ComboBox
                  name: digitsCoef
        - type: LayoutBox
          cell: { column: 1, row: 0 }
          stretchFactor: 1
          children:
            - type: Label
              label: P-value
              children:
                - type: ComboBox
                  name: digitsPvalue
                - type: CheckBox
                  name: boldPvalue
```

This is more compact than nested `fitToGrid` and avoids the 2×N checkbox-grid limitation.

---

### 12.5 The Standard "Appearance" Block (Journal Style + Typography)

SummaryTables uses an identical `Appearance` `CollapseBox` across every analysis - a strong UX win because users learn it once. The pattern: theme picker, compact toggle, language selector, then a 2×2 typography grid.

```yaml
- type: CollapseBox
  label: Appearance
  collapsed: true
  children:
    - type: ComboBox
      name: journal           # default | jama | lancet | nejm | qjecon
    - type: CheckBox
      name: compact
    - type: ComboBox
      name: language          # en, fr, de, es, ja, kr, zh-cn, tr, ...
    - type: LayoutBox
      fitToGrid: true
      children:
        - type: CheckBox
          name: boldLabels
          cell: { row: 0, column: 0 }
        - type: CheckBox
          name: boldLevels
          cell: { row: 0, column: 1 }
        - type: CheckBox
          name: italicizeLabels
          cell: { row: 1, column: 0 }
        - type: CheckBox
          name: italicizeLevels
          cell: { row: 1, column: 1 }
```

The `journal` value is read in `.b.R` to switch CSS / table styling (e.g. `gtsummary::theme_gtsummary_journal("jama")`). ClinicoPath table-producing functions (`tableone`, `crosstable`, `summarydata`) should adopt this exact block for visual consistency.

---

### 12.6 The "Save to Word" Export Block

SummaryTables ships a trailing `CollapseBox` that lets users export the rendered table directly to `.docx`. This is more polished than asking users to copy/paste from the results panel.

**`.a.yaml`**:
```yaml
- name: path
  title: File path
  type: String
  default: ""

- name: export
  title: Save
  type: Action
```

**`.u.yaml`**:
```yaml
- type: CollapseBox
  label: Save to Word
  collapsed: true
  children:
    - type: TextBox
      name: path
      format: string
      stretchFactor: 1
    - type: ActionButton
      name: export
```

**`.b.R`** (responds to the button click via `.run()` checking the action option):
```r
.run = function() {
    # ... build table ...
    if (isTRUE(self$options$export) && nzchar(self$options$path %||% "")) {
        flextable::save_as_docx(my_flextable, path = self$options$path)
    }
}
```

**Security note:** validate the `path` value before writing - restrict to known directories or use `tools::file_path_sans_ext()` + a controlled extension. See `feedback_skip_approval_prompt_when_clean.md` for related guidance.

**Reading a file is different:** this String `path` + `TextBox` pattern is for *writing* an export. To read a user-supplied file, do not use a String path option: use a `type: File` option with a [`FileSelector`](#fileselector) (jamovi 28.3+), the sanctioned way for analyses to consume files. String options holding a path to read from do not work on jamovi cloud and relied on deprecated Electron features. See [`File`](jamovi_a_yaml_guide.md#file-jamovi-283).

---

### 12.7 `Supplier` + `format: term` + `transferAction: interactions` (Model Builder)

SummaryTables exposes a model-term builder (drag covariates → "Add interaction") for its multivariable regression analyses. This is the *same* mechanism jamovi's built-in Linear Regression uses, and it's missing from ClinicoPath's regression-style functions (`multisurvival`, `modelbuilder`, `hierarchicalbayes`).

**`.a.yaml`**:
```yaml
- name: modelTerms
  title: Model terms
  type: Terms                   # NOT Variables - Terms supports interactions
  default: []
```

**`.u.yaml`**:
```yaml
- type: Supplier
  name: modelSupplier
  label: Predictors
  persistentItems: true
  stretchFactor: 1
  format: term
  higherOrders: true            # enables 3+ way interactions
  children:
    - type: TargetLayoutBox
      transferAction: interactions   # adds the "Interactions" transfer button
      children:
        - type: ListBox
          name: modelTerms
          valueFilter: unique
          isTarget: true
          template:
            type: TermLabel       # renders "covA:covB" interaction labels
```

**`.b.R`** uses `jmvcore::composeTerms()` to render the formula:
```r
rhs <- jmvcore::composeTerms(self$options$modelTerms)
formula <- as.formula(paste0(lhs, " ~ ", paste(rhs, collapse = " + ")))
```

---

### 12.8 `RadioButton` with `optionName` / `optionPart`

When a List option has only 2 - 3 mutually exclusive choices *and* each branch should reveal different sub-controls, `RadioButton` is more discoverable than ComboBox. The `optionName` + `optionPart` binding lets each radio control one value of a shared List option:

```yaml
# .a.yaml
- name: statistic
  type: List
  options:
    - { name: times,  title: "At specific times" }
    - { name: median, title: "Median survival" }
  default: median

# .u.yaml
- type: RadioButton
  name: statistic_times
  optionName: statistic
  optionPart: times
  children:                       # only shown when "times" is selected
    - type: TextBox
      name: times
      enable: (statistic:times)
    - type: ComboBox
      name: type
      enable: (statistic:times)
- type: RadioButton
  name: statistic_median
  optionName: statistic
  optionPart: median
```

Use cases in ClinicoPath: `survival` (timepoint vs median vs landmark), `decisiongraph` (tree type), `psychopdaroc` (Youden vs cost-based threshold), `multisurvival` (analysis subtype).

---

### 12.9 Compact UI Niceties

Small details that lift the perceived polish of SummaryTables:

| Pattern | Example | Use |
|---------|---------|-----|
| Numeric suffix | `suffix: "%"` on `TextBox` | percentages, units (`"months"`, `"per QALY"`) |
| `format: number` | `format: number` on TextBox | numeric validation w/o regex |
| `width: large` | `width: large` on TextBox | wide free-text fields (label overrides, paths) |
| `height: large` | `height: large` on ListBox | per-variable customization grids |
| `maxWidth: 300` | column property | prevent runaway widths in templated grids |
| `persistentItems: false` | on `VariableSupplier` | clear variable list when source changes |
| `valueFilter: unique` | on `ListBox` | reject duplicate terms in model builder |
| `selectable: false` | on ListBox columns | columns are display-only, not draggable |

---

### 12.10 Component Quick-Reference (Additions)

| Component | Notable property | Purpose |
|-----------|------------------|---------|
| `Supplier` | `format: term`, `higherOrders: true` | model-builder source |
| `TargetLayoutBox` | `transferAction: interactions` | adds "Interactions" button |
| `ListBox` | `columns: [...] template: { type: ... }` | per-row editable grid |
| `ListBox` column template | `VariableLabel`, `ComboBox`, `TermLabel` | inline editors |
| `ActionButton` | bound to `type: Action` option | manual run / export trigger |
| `RadioButton` | `optionName` + `optionPart` | mutually exclusive sub-panels |
| `VariableSupplier` | `persistentItems: false` | reset on dataset change |
| `LayoutBox` | `cell: { column: N, row: M }` | side-by-side columns |
| `FileSelector` | bound to `type: File` option (`extensions` / `multiple` set in `.a.yaml`) | file picker; jamovi 28.4+ (module `minApp: 28.4.0`) |

---

## Conclusion

This comprehensive guide provides everything needed to create professional, user-friendly `.u.yaml` files for jamovi development. Key principles:

1. **User-Centered Design**: Organize interfaces to match user workflows and mental models
2. **Progressive Disclosure**: Show basic options first, advanced options conditionally
3. **Logical Organization**: Group related controls and maintain consistent patterns
4. **Dynamic Behavior**: Use conditional logic to create responsive, intelligent interfaces
5. **Clinical Focus**: Design interfaces that support clinical and research workflows

### Additional Resources

- [Official jamovi UI Definition Documentation](https://dev.jamovi.org/api_ui-definition.html)
- [jamovi Basic UI Design](https://dev.jamovi.org/ui-basic-design.html)
- [jamovi Advanced UI Design](https://dev.jamovi.org/ui-advanced-design.html)
- [jamovi Advanced UI Customization](https://dev.jamovi.org/ui-advanced-customisation.html)
- [Installing Current jmvtools and jmvcore](jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore) - needed to compile and test jamovi 28.3 controls such as `FileSelector`
- [ClinicoPath Module Examples](https://github.com/sbalci/ClinicoPathJamoviModule/tree/master/jamovi)

### Next Steps

After mastering `.u.yaml` files, explore:
- Integration patterns with `.a.yaml` and `.r.yaml` files
- `.b.R` files for implementing the logic behind UI interactions
- Advanced UI customization and theming
- Accessibility and internationalization considerations

This guide establishes the foundation for creating intuitive, professional interfaces that make complex statistical analyses accessible to clinical and research users.

---

## Upstream reference corrections (dev.jamovi.org `5205396`, 2026-12-23)

The upstream UI reference was reconciled with jmv on 2026-12-23. Differences from what older copies of the pages (and this guide) said:

- **`ListBox` needs `template` or `columns`** (a module without either does not compile). `template` is one control (`TermLabel`, `VariableLabel`, a `LayoutBox`); `columns` is a list of `{name, template, label, selectable}` for side-by-side values. It displays `Terms`, `Array`, `Variable` (with `maxItemCount: 1`), `Variables` and `Pairs` options; the old "bound to `List`/`NMXList`" text is gone. Other properties: `isTarget`, `valueFilter: unique`, `maxItemCount`, `showColumnHeaders`, `addButton`, `height`. For variables use `VariablesListBox`.
- **`TermLabel` and `VariableLabel`** are mainly the `template` of a `ListBox`; `name` is not needed in that position. `Variable`/`Variables` options compile to a `TargetLayoutBox` holding a `VariablesListBox`, no longer a bare `VariableLabel`. `TargetLayoutBox` and `Supplier` `children` are required.
- **`Supplier` does not fill itself**: it needs a `<name>_updated` handler in the analysis JavaScript that calls `ui.<name>.setValue()` (see [js guide](jamovi_js_guide.md)). `format` (e.g. `term`) and `persistentItems` are supplier properties.
- **`jus: '3.0'`** is what new analyses get (jamovi-compiler 29.3 accepts `1.0`-`4.0`); with it handlers attach by name and the `events:` map is not needed. The view event is `updated`, the control event `changed` (older pages said `update` / `change`).
- **`compilerMode`** is set to `aggressive` when an analysis is created; a missing property is treated as `tame` (no longer described as the default).
- Example in jmv: `jamovi/anovarm.u.yaml` (`ListBox` with `columns`). Vendored pages: `development-documentations-dev.jamovi.org-master/ui_listbox.md`, `ui_supplier.md`, `ui_textbox.md` and siblings.
