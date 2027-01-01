---
name: create-function
description: Create a new jamovi function from scratch. Generates .a.yaml, .b.R, .r.yaml, .u.yaml with interactive wizard or templates
interactive: true
args:
  function_name:
    description: Name of the new jamovi function
    required: true
  function_type:
    description: Type of function (survival, descriptive, plot, decision, diagnostic, agreement)
    required: false
  --wizard:
    description: Launch interactive wizard to gather requirements
    required: false
    default: false
  --template:
    description: Use specific template (minimal, standard, comprehensive, clinical)
    required: false
    default: standard
  --skip-examples:
    description: Skip generating example usage code
    required: false
    default: false
usage: /create-function <function_name> [function_type] [--wizard] [--template=standard]
examples:
  /create-function myanalysis --wizard                    # Interactive wizard mode
  /create-function survival_analysis survival             # Quick create with type
  /create-function diagnostic_test diagnostic --template=clinical
---

# New Jamovi Function Scaffolding with Interactive Wizard

**Consult these guides** before generating code:
- `vignettes/jamovi_module_patterns_guide.md` -- comprehensive patterns (START HERE)
- `vignettes/jamovi_a_yaml_guide.md` -- options/arguments
- `vignettes/jamovi_b_R_guide.md` -- backend R6 classes
- `vignettes/jamovi_r_yaml_guide.md` -- results/outputs
- `vignettes/jamovi_u_yaml_guide.md` -- UI definitions
- `vignettes/jamovi_tables_guide.md`, `jamovi_plots_guide.md`, `jamovi_formula_guide.md` -- as needed

You are an expert jamovi developer creating a complete, well-structured jamovi function named `$ARGUMENTS`. Generate all 4 required files following best practices and module conventions.

## Wizard Mode

When `--wizard` is specified, guide the user through an interactive questionnaire to gather requirements before generating code. This ensures the generated function matches exact needs.

### Wizard Flow

**Step 1: Function Type Classification**
```
🧙 Jamovi Function Creation Wizard
═══════════════════════════════════

Creating function: {function_name}

❓ What type of analysis will this function perform?

1. Descriptive Statistics (summary tables, frequencies, distributions)
2. Survival Analysis (Kaplan-Meier, Cox regression, competing risks)
3. Diagnostic/ROC Analysis (sensitivity, specificity, AUC, decision curves)
4. Agreement Analysis (kappa, ICC, Bland-Altman)
5. Decision Analysis (decision trees, Markov models, cost-effectiveness)
6. Plot/Visualization (specialized statistical plots)
7. Other/Custom

Your choice [1-7]:
```

**Step 2: Input Variables**
```
❓ What types of input variables will this function use?

☐ Continuous variables (numeric measurements)
☐ Categorical variables (groups, factors)
☐ Time-to-event data (survival times, censoring)
☐ Paired/matched data
☐ Multiple groups
☐ Covariates/adjustment variables
☐ A user-supplied file (lexicon, lookup table) → `type: File` option (jamovi 28.4+) — needs module-wide `minApp: 28.4.0`; ask before choosing

Select all that apply [space to toggle, enter when done]:
```

**Step 3: Primary Output**
```
❓ What is the primary output?

1. Statistical table (estimates, CIs, p-values)
2. Plot/graph
3. Both table and plot
4. Text summary (markdown; needs module-wide `minApp: 28.11.0`) or Html report
5. Multiple outputs (will configure later)

Your choice [1-5]:
```

**Step 4: Statistical Methods**
```
❓ What statistical methods will be used?

Examples for {detected_type}:
- For Survival: Kaplan-Meier, Log-rank test, Cox regression
- For Diagnostic: ROC curves, DeLong test, Youden index
- For Descriptive: Mean/SD, Median/IQR, Frequencies

Enter methods (comma-separated):
```

**Step 5: Special Features**
```
❓ Which features should be included?

☐ Explanatory text for clinicians (showExplanations option)
☐ Reproducible R code generation (showRCode option)
☐ Multiple testing corrections (Bonferroni, BH, BY)
☐ Bootstrapping/resampling options
☐ Subgroup analysis capabilities
☐ Export options (CSV, clipboard)

Select all that apply:
```

**Step 6: Template Selection**
```
❓ Choose template complexity:

1. Minimal - Basic structure, you'll add most logic
2. Standard - Common patterns, moderate scaffolding
3. Comprehensive - Full error handling, validation, notices
4. Clinical - Comprehensive + clinical thresholds, interpretations

Your choice [1-4]:
```

**Step 7: Confirmation**
```
📋 Function Specification Summary
═════════════════════════════════

Function name: {function_name}
Type: {function_type}
Inputs: {input_types}
Primary output: {output_type}
Methods: {methods}
Features: {features}
Template: {template}

Proceed with generation? [Y/n]:
```

## Templates

### Minimal Template
- Basic R6 class structure
- Placeholder `.init()` and `.run()` methods
- TODO comments for key areas
- Minimal error handling
- **Use when:** You want maximum flexibility

### Standard Template (default)
- R6 class with common patterns
- Input validation stubs
- Error handling framework
- TODO output generation
- Help text placeholders
- **Use when:** Normal development

### Comprehensive Template
- Full error handling with jmvcore::Notice
- Complete input validation
- Data preparation helpers
- Explanatory content scaffolding
- Best practices comments
- **Use when:** Production-ready function

### Clinical Template
- All comprehensive features PLUS:
- Clinical threshold checks (EPV, sample size, prevalence)
- Domain-specific validation (pathology/oncology)
- Plain-language explanations
- Clinical interpretation helpers
- **Use when:** Clinical/pathology module functions

## Function Specification

**Function Name:** `$ARGUMENTS`
**Function Type:** $ARGUMENTS (if specified)
**Module:** ClinicoPath

## Implementation Requirements

Create a complete jamovi function with:

1. **Proper R6 class structure** following module patterns
2. **Comprehensive error handling** with user-friendly messages
3. **Educational content** with explanatory outputs
4. **Well-organized UI** with logical grouping
5. **Complete integration** between all files

### jamovi Library Review Gate

These are the findings the jamovi library reviewer raised against this project's
five submodules in the 2026-08 and 2026-09 rounds. Full rationale and fixes:
`vignettes/jamovi_library_review_guide.md`.

```bash
python3 tools/check_state_guards.py    # image$state read with no is.null() guard
python3 tools/theme_safe_html.py       # opaque light-theme background (dark-mode unreadable)
grep -oh "&[a-zA-Z][a-zA-Z0-9]\{1,12\};" R/<fn>.b.R | sort -u   # only &lt; &gt; &amp; &quot; &apos; are safe
grep -n "setVisible(FALSE)" R/<fn>.b.R # every hit must be OPTION-driven, never a failure signal
grep -n "^\s*warning(" R/<fn>.b.R      # jamovi never shows R warnings to the user
python3 tools/release_gate.py | grep "fixed rows built"   # a table whose whole row set is fixed belongs in .init() (bare grep = 620 unreadable hits; blind to a loop-index rowKey)
grep -n "set\.seed(" R/<fn>.b.R        # one R process per session: use withr::local_seed() so the seed does not leak into the next analysis
grep -n "visible: *( *!" jamovi/<fn>.r.yaml   # a leading "!" is silently ALWAYS VISIBLE
grep -nE '\.\(\s*"[[:space:],;:.]|\.\(\s*"[^"]*[[:space:]]"\s*[,)]' R/<fn>.b.R   # separator/padding inside .()
grep -nE '^\s*(type: *(File|Text)|mode: *vector)\s*$' jamovi/<fn>.a.yaml jamovi/<fn>.r.yaml; grep -n '^minApp' jamovi/0000.yaml   # File/Text need module-wide `minApp: 28.4.0` (File) / `28.11.0` (Text) (Text table columns are false hits); vector = bounded-mark plots only
python3 tools/release_gate.py          # requiresData contract, CollapseBox Title Case, refs, column format tokens, fabricated statistics (FAIL = blocking)
grep -n "format:" jamovi/<fn>.r.yaml   # comma-separated zto|pvalue|pc|log10 ONLY (dp:N and sf:N do nothing) - "zto:4" is one unknown token and is dropped in silence
Rscript -e 'testthat::test_file("tests/testthat/test-zzz-results-rendering-contract.R")'
```

Checklist:

- [ ] Build a dependency map before adding selective `clearWith` lists. Include preprocessing,
      model, seed, level/ID and drawing dependencies; keep default clearing if completeness is
      uncertain. Reuse A → B and compare with fresh B; a schema-name check cannot prove freshness.
- [ ] Save outputs with original row IDs from the same frame/order as the computed values; test
      filters plus missingness. Never use spreadsheet IDs as positions in a shortened vector.
- [ ] Use exact numerical fixtures for class encodings and metric labels, not only object-class
      assertions. Prepare all sibling plot state before rendering and test native restoration/export.
      Recipes: `vignettes/jamovi_external_audit_learning_guide.md`.
- [ ] Every `x <- image$state` read is followed by `if (is.null(x)) return(FALSE)`;
      every `image$state$field` read is preceded by a guard on the parent.
- [ ] No `style=` attribute sets a hex `background-color` without a `color:`. Pale
      panel fills are translucent `rgba()` + `color: inherit`; saturated chips keep
      their fill but declare an explicit foreground.
- [ ] Only the five structural HTML entities appear. Everything else is a `\uXXXX` escape — never braced `\u{}` inside `.()`, which the catalog extractor cannot read.
- [ ] `setVisible(FALSE)` never signals failure; nothing is written to a hidden element;
      no `.init()`-hides / `.run()`-restores pair (use the declarative `visible:`).
- [ ] Table rows that depend only on options, data shape or factor levels are created in `.init()` and
      filled with `setRow()` in `.run()`.
- [ ] `warning()` is reserved for internal diagnostics; anything the user would notice
      goes to a notice element.
- [ ] Every `.()` wraps a complete sentence with `{}` placeholders — no `paste0()` splices,
      no leading/trailing space, no `\n` inside the string. `jmvcore::reject()` messages
      are wrapped too — but never `.()` inside a file-level (non-R6) helper (#122).
- [ ] Every `Image` whose renderer reaches `self$data` — directly or through any `private$`
      helper (`.cleandata()`, `.getData()`, a model refit) — declares `requiresData: true`;
      an `Image` that draws only from `image$state` does not.
- [ ] `setState()` stores extracted drawing data — never a fitted model (`coxph`, `glm`,
      `survfit`, `cv.glmnet`), a finished `ggplot` object, or the cleaned dataset. Measure serialized
      bytes at realistic sample sizes; round-trip the state with `unserialize(serialize(st, NULL))`
      and render on a fresh instance without `.run()`. For `requiresData: true`, use the counting
      dataset source and `.createImage()` recipe in `vignettes/jamovi_plots_guide.md`; a private
      renderer call with `data = d` does not test dataset reload or native `.omv` reopen.
- [ ] If a plot must be drawn from rows (a Kaplan-Meier curve), the state holds the drawn columns
      only, goes only to images that are switched on (`setState(NULL)` for the rest), and carries
      a `# state-payload:` line with the measured size. Titles and labels travel in state.
- [ ] No `tryCatch(error = )` wraps code that calls `jmvcore::reject()`, and no error
      handler deletes table rows. Wrap only the third-party call.
- [ ] Every package reached via `::` or `importFrom()` is in `Imports:` — `grDevices`,
      `grid`, `stats`, `utils` included. When shipping in a sibling, inspect its own `DESCRIPTION`:
      pin the minimum version required by each version-specific API and remove inert `Remotes:`
      entries. An umbrella metadata check cannot establish the sibling's dependency contract (§10).
- [ ] Checkbox labels name the thing, not the action; individual control labels are
      sentence case **in `.a.yaml` `title:` as well as `.u.yaml` `label:`** (jamovi falls back
      to `.a.yaml` whenever `.u.yaml` omits `label:`; `check_control_sentencecase`); `CollapseBox`
      and `TargetLayoutBox` headings are Title Case; the `.u.yaml` panel title matches `.a.yaml`.
      Omit R package and ggplot helper names (`(ggpubr)`, `theme_minimal`; `ggstatsplot theme`
      exempt) and keep eponym diacritics (`Cramér's V`, written `Cram\u00e9r's V` in R;
      `check_label_notation`, §12).
- [ ] `List` titles are choices in words, not R argument values, and no entry is a divider line; no `Label`
      repeats the name of its only control (guide §12 round 13).
- [ ] Warnings are notices or table notes, never amber or red HTML panels (§13); counts and statistics are a
      Table, never an HTML list (§26); `zto` is only for values that stay between 0 and 1 (§21).
- [ ] No option, result, or `ui.<name>` in `.events.js` refers to a schema entry that is
      commented out or removed.
- [ ] Every `.r.yaml` column `format:` is comma-separated tokens from `zto | pvalue | pc |
      log10`; `dp:N` and `sf:N` do nothing. `zto:4`, `zto3` and `zto;pvalue` are each ONE unknown token, so
      jamovi silently drops the formatting — 519 columns in this module had it (§21). Grammar
      and rewrites: `vignettes/jamovi_tables_guide.md` → *The token grammar*. Decimals are the
      user's global preference. A percentage is a proportion with `format: pc`.
- [ ] Every plot offers `jamovi (follow global)` in its palette option and draws it with
      `jmvcore::colorPalette(n, theme$palette)` — `theme` is already a parameter of every
      render function. A user sets the palette once in jamovi's preferences and expects a
      document's plots to agree. Apply the scales BEFORE `ggtheme`, which replaces them (§23).
- [ ] **Do not add `type: Notice` to `.r.yaml`** — it is not in the compiler enum and
      `jmvtools::prepare()` fails on it. `type: Notification` compiles but breaks at runtime.
- [ ] **A `type: File` option or `type: Text` result needs `minApp: 28.4.0` (File) / `28.11.0` (Text)** in
      `jamovi/0000.yaml`; `python3 tools/release_gate.py` fails otherwise. minApp is
      module-wide (jamovi 28.2 and older can no longer install any of the module), so raising
      it is a release decision — ask first. Image `mode: vector` only on bounded-mark plots
      (forest, bar, flow diagram, nomogram), never scatter/QQ/jitter/large KM/heatmap. Setup
      and gating: [Installing Current jmvtools and jmvcore](../../vignettes/jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore),
      [Version Gating: minApp](../../vignettes/jamovi_module_patterns_guide.md#version-gating-minapp).
- [ ] **An unconfigured analysis is not an error** — opening an analysis with no variables selected
      must return quietly behind the welcome/instructions panel without emitting an ERROR notice.
      A partial selection gets an INFO notice naming the empty boxes. A fatal data processing
      failure calls `jmvcore::reject()`, never an ERROR notice banner followed by `return(NULL)` (§25).
- [ ] **Tabular data belongs in a `type: Table` result in `.r.yaml`**, not hand-built HTML `<table>`
      markup. Hand-crafted HTML tables break dark themes, lose Copy/Copy LaTeX grid operations, and
      cannot be translated (§26). The same holds for a printed object
      (`setContent(paste(capture.output(print(fit)), ...))`): read its fields into `number` columns.
      A method named `...Guide` or `...Explanation` is not exempt when its cells carry values.
      A package's own layout (gtsummary, finalfit) is an optional extra behind a "Styled table"
      checkbox, off, beside the native table.
- [ ] **Only results show by default.** Explanations, assumptions, interpretation and report
      sentences each have a checkbox, `default: false`. A caution about the user's own data is a
      notice or a table note, not part of such a panel (`check_always_panels`).
- [ ] **A cross-tabulation has one column per level of the column variable**, built in `.init()`;
      never one row per cell (`check_cell_lists`).
- [ ] **No control that does nothing**, and no "Decimal places" option for tables (§12, §26).
- [ ] **Every sentence a user reads is the argument of `.()`** — explanation panels, summaries and
      headings included, one sentence per call, values through `{}` placeholders. No `paste()` or
      single-word `ifelse()` splicing across `.()` boundaries (`check_i18n_splices`), and no bare
      English severity prefixes (`"ERROR: "`, `"WARNING: "`) in notice renderers
      (`check_notice_channels`). In a file-level helper, shadow `.` with the caller's translator
      (`.callerTranslator(parent.frame())`, §9).
- [ ] **One notice presentation per module** — prefer native `jmvcore::Notice` (putting
      `{title}: {detail}` via `jmvcore::format()` when concise), never populate two notice
      channels in one analysis (e.g. `notices` Preformatted + hidden `warnings` Html), and check
      `check_notice_channels` (§13).
- [ ] **One route per plot** — what is drawn is in `image$state` (labels and titles too), or the
      image has `requiresData: true` and the renderer reads the data; never both (§17).
- [ ] **`jmvcore::reject()` takes values after `code =`** — `reject("Unknown type: ", x)` passes
      `x` as the code and the message loses it; use one `.fmt(.("... {x}"), x = x)` template (§16).
- [ ] **The panel and results use jamovi's native shapes** (2026-10-23 meddecide, §5/§12/§26) —
      every variable role in the first `VariableSupplier` (optional ones greyed with `enable:`);
      a factor level is `type: Level` + `LevelSelector`, a fixed set of numbers is `Number` options;
      a preset greys or rewrites the controls it overrides; help only in the empty state
      (`showGuidance` defaults to `false`); a section heading is a `Group` title, never an empty
      `Preformatted`; numbers go to `number` columns, not `format()`ed text; plots draw with
      `ggtheme`, no theme option. On failure, nothing is hidden or blanked before `reject()`, each
      error is reported once, and an optional sub-analysis that cannot run is a WARNING notice, not
      a `setNote("error", ...)`. `tools/release_gate.py` WARNs on each.
- [ ] **Metadata self-consistency** — `description: main:` must be one `>` folded paragraph with no
      blank lines (`tools/release_gate.py` `check_description_newlines`); bug-report URL must match
      across `DESCRIPTION`, `jamovi/0000.yaml`, and `README.md`; example datasets must have distinct
      descriptions (§27). A new example dataset is a small, PII-free `.omv` (or `.csv`) in `data/`
      with a `0000.yaml` `datasets:` entry carrying a unique `name`, a `path` and a `description`
      (§30; `check_dataset_descriptions`). If the module has `jamovi/icon.svg`, declare it under
      `menuIcons:` in `jamovi/0000.yaml` keyed by exact `menuGroup` and keep no duplicate
      `inst/jamovi/icon.svg` (`check_menu_icons`, §30).

## Response Format

### 🚀 NEW FUNCTION: `$ARGUMENTS`

#### 📁 **FILE STRUCTURE**

I'll create these 4 files:
- `jamovi/$ARGUMENTS.a.yaml` - Analysis definition
- `jamovi/$ARGUMENTS.r.yaml` - Results definition  
- `jamovi/$ARGUMENTS.u.yaml` - User interface definition
- `R/$ARGUMENTS.b.R` - Backend implementation

#### ⚙️ **1. ANALYSIS DEFINITION (.a.yaml)**

```yaml
---
name: $ARGUMENTS
title: [Descriptive Title]
menuGroup: [Appropriate Group]
menuSubgroup: [Subgroup]
version: '0.0.1'
jas: '1.2'

description:
    main: [Function description]
    R:
        dontrun: false
        usage: |
            # Usage example

options:
    - name: data
      type: Data
      description:
          R: The data as a data frame.
    
    # Core analysis options
    [... specific options ...]
    
    # Explanatory options
    - name: showExplanations
      title: Method explanations
      type: Bool
      default: false
      description:
          R: Display detailed explanations and methodology notes.

...
```

#### 📊 **2. RESULTS DEFINITION (.r.yaml)**

```yaml
---
name: $ARGUMENTS
title: [Function Title]
jrs: '1.1'

items:
    - name: todo
      title: To Do
      type: Html
      clearWith:
          - [relevant options]

    # Main results
    [... result definitions ...]
    
    # Explanatory outputs
    - name: methodologyExplanation
      title: Understanding [Method]
      type: Html
      visible: (showExplanations)
      clearWith:
          - showExplanations

refs:
    - [relevant packages/references]

...
```

#### 🎨 **3. USER INTERFACE (.u.yaml)**

```yaml
---
name: $ARGUMENTS
title: [Function Title]
jus: '3.0'
stage: 0
compilerMode: tame

children:
  - type: LayoutBox
    margin: large
    children:
      - type: Label
        label: [Section Title]
        children:
          # UI elements with logical grouping
          [... UI structure ...]

...
```

#### 💻 **4. BACKEND IMPLEMENTATION (.b.R)**

```r
# [Function Name] Implementation
# [Brief description]

$ARGUMENTSClass <- R6::R6Class(
    "$ARGUMENTSClass",
    inherit = $ARGUMENTSBase,
    private = list(
        .init = function() {
            # Rows that follow from the options (one per selected variable, a fixed set) are laid here
            # and filled in place by .run() (jamovi_library_review_guide.md section 6).
            private$.layRows()   # adapt the option and table names

            # Initialize TODO and explanatory content
            private$.initializeTodo()
            
            if (self$options$showExplanations) {
                private$.populateExplanations()
            }
        },
        
        .run = function() {
            # Main analysis logic. Let jmvcore::reject() propagate: jamovi then
            # shows the message and keeps the results in place. Wrap only
            # third-party calls in tryCatch (jamovi_library_review_guide.md §16).
            # Order: every reject() first, then clearing, then computing (§5). A refused run must leave
            # the previous results as they are.
            data <- private$.prepareData()
            private$.validateData(data)   # jmvcore::reject(.("<what is wrong and where to change it>"), code = "...")
            results <- private$.performAnalysis(data)
            private$.populateResults(results)
        },
        
        .layRows = function() {
            for (v in self$options$vars)
                self$results$mainTable$addRow(rowKey = v, values = list(variable = v))
        },

        .prepareData = function() {
            # Data preparation with validation
            # Return cleaned data
        },
        
        .validateData = function(data) {
            # Comprehensive data validation
            # Throw informative errors for issues
        },
        
        .performAnalysis = function(data) {
            # Core analysis implementation
            # Return results object
        },
        
        .populateResults = function(results) {
            # Fill the rows laid in .init() with setRow(rowKey = ...). A row that cannot be computed
            # stays: "" in its value cells and a footnote with the reason.
        },
        
        .initializeTodo = function() {
            # Generate helpful TODO content
        },
        
        .populateExplanations = function() {
            # Educational content for users
        },
        
        .generateErrorMessage = function(error) {
            # User-friendly error messages
        }
    )
)
```

#### 🔧 **SETUP COMMANDS**

**Toolchain (once per machine):** the jamovi app 28.3 or newer from
<https://www.jamovi.org/download.html>, then:

```r
install.packages("jmvtools", repos = "https://repo.jamovi.org")
remotes::install_github("jamovi/jamovi", subdir = "jmvcore")
exists("OptionFile", envir = asNamespace("jmvcore"), inherits = FALSE)   # TRUE
```

CRAN jmvcore carries the same version label but lacks `OptionFile`/`Text`, so check the class,
not `packageVersion()`. `prepare()` refuses to run when `minApp` is newer than the installed app.
Details, sparse-clone alternative and revert: [Installing Current jmvtools and jmvcore](../../vignettes/jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore).

**Create Files:**
```bash
# Commands to create all files
touch jamovi/$ARGUMENTS.a.yaml
touch jamovi/$ARGUMENTS.r.yaml  
touch jamovi/$ARGUMENTS.u.yaml
touch R/$ARGUMENTS.b.R
```

**Generate Headers:**
```bash
Rscript -e "jmvtools::prepare()"
```

**Test Function:**
```r
library(ClinicoPath)
data('histopathology')
result <- $ARGUMENTS(data = histopathology, ...)
```

A `type: File` option takes a path string from R (write a fixture to `tempfile(fileext = ".csv")`
in the test) or `list(path =, filename =)`. Under CRAN jmvcore the generated header fails with
"'OptionFile' is not an exported object from 'namespace:jmvcore'", so File/Text tests start with
(use `"Text"` in place of `"OptionFile"` for a Text result):

```r
skip_if_not(exists("OptionFile", envir = asNamespace("jmvcore"), inherits = FALSE),
            "needs jmvcore with OptionFile (install from jamovi/jamovi main)")
```

#### ✅ **QUALITY CHECKLIST**

**Architecture:**
- [ ] R6 class properly inherits from base
- [ ] Error handling implemented throughout
- [ ] Data validation comprehensive
- [ ] Results properly populated

**Integration:**
- [ ] All .a.yaml options used in .b.R
- [ ] All .r.yaml outputs populated
- [ ] UI elements match options
- [ ] Help text informative
- [ ] `type: File` option: `NULL` handled; format, columns and size validated in R (`extensions:` only
      filters the file browser); never `source()`d/`eval()`d ([Reading a `File` Option](../../vignettes/jamovi_b_R_guide.md#reading-a-file-option-jamovi-283))
- [ ] `type: Text` result: one string per `setContent()`; user-controlled names markdown-escaped
      ([Text Content Population](../../vignettes/jamovi_b_R_guide.md#text-content-population-jamovi-283))

**User Experience:**
- [ ] TODO content helpful
- [ ] Error messages user-friendly
- [ ] Explanatory content available
- [ ] UI logically organized

#### 📚 **DEVELOPMENT NOTES**

**Best Practices Applied:**
1. [List specific patterns used]
2. [Error handling approach]
3. [UI organization principles]

**Next Steps:**
1. Customize the template for specific functionality
2. Add domain-specific validation
3. Implement specialized analysis methods
4. Test with real data scenarios

Provide a complete, functional template that follows ClinicoPath module patterns and jamovi best practices.

---

## Related Commands

- `/generate-test-data` -- Create test datasets and test files for the new function
- `/check-function` -- Validate the new function's structure and wiring
- `/document-function` -- Generate documentation suite
