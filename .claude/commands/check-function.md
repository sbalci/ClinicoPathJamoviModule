---
name: check-function
description: Validate, lint, and auto-fix a jamovi function. Checks schema wiring, variable safety, outputs, UI. Profiles: quick/standard/production/release
interactive: true
args:
  function_name:
    description: Name of the jamovi function to check
    required: true
    autocomplete: functions
  --profile:
    description: Preset profile (quick, standard, production, release, custom)
    required: false
    default: standard
  --dry-run:
    description: Show what would be done without making changes
    required: false
    default: false
  apply_escape_vars:
    description: Enforce/implement escapeVariableNames logic for variables with spaces/special chars
    required: false
    default: true
  align_labelled_logic:
    description: Apply labelled logic parity (e.g., as in oddsratio) where relevant
    required: false
    default: true
  regroup_ui:
    description: Update .u.yaml to group related UI controls logically and improve usability
    required: false
    default: true
  remove_placeholders:
    description: Remove dummy code/hardcoded values; wire all behavior to inputs
    required: false
    default: true
  defaults_false:
    description: Set all checkbox defaults to false in .a.yaml to reduce compute
    required: false
    default: true
  style_welcome:
    description: Implement decisionpanel-style welcome/intro message
    required: false
    default: true
  run_prepare:
    description: Run jmvtools::prepare() after changes
    required: false
    default: true
  run_document:
    description: Run devtools::document() after changes
    required: false
    default: true
  gen_test_data:
    description: Generate realistic test data (data-raw/) and write CSV to data/
    required: false
    default: true
  move_project_files:
    description: Move CSVs to data/, generators to data-raw/, docs to vignettes/
    required: false
    default: true
  check_external:
    description: Compare against upstream docs on CRAN/GitHub (reference manuals, pkgdown, NEWS)
    required: false
    default: false
  cran_pkg:
    description: Upstream CRAN package name to compare against (e.g., jmv)
    required: false
  github_repo:
    description: Upstream GitHub repo in owner/name form (e.g., jamovi/jmv)
    required: false
  upstream_fn:
    description: Upstream function name if it differs from SANITIZED_FN
    required: false
usage: /check-function <function_name> [--profile=standard] [--dry-run] [options]
examples:
  /check-function tableone                           # Standard check with defaults
  /check-function tableone --profile=quick           # Fast check, critical issues only
  /check-function tableone --profile=release         # Full pre-release validation
  /check-function tableone --dry-run                 # Preview changes without applying
  /check-function tableone --profile=custom --apply_escape_vars --remove_placeholders
---

# Jamovi Function Check & Fixer with Preset Profiles

**When to use this command:** Day-to-day development. Runs checks AND applies fixes based on preset profiles. For comprehensive audit-only analysis (notices audit, external docs comparison, differential runs), use `/check-function-full`.

**Consult these guides** for correct patterns: `vignettes/jamovi_module_patterns_guide.md` (comprehensive), `vignettes/jamovi_a_yaml_guide.md`, `vignettes/jamovi_b_R_guide.md`, `vignettes/jamovi_r_yaml_guide.md`, `vignettes/jamovi_u_yaml_guide.md`.

Perform concrete checks and apply fixes for `$ARGUMENTS` across `.a.yaml`, `.b.R`, `.r.yaml`, `.u.yaml`. Minimize prose; output concise checklists, diffs, and exact edits.

## Analysis Target

Function: **`$ARGUMENTS`**

## Preset Profiles

Profiles provide predefined combinations of flags for common workflows. When `--profile` is specified, individual flags are ignored unless using `--profile=custom`.

### Quick Profile (`--profile=quick`)
**Purpose:** Fast iteration during development
**Time:** ~30 seconds
**Flags activated:**
```
apply_escape_vars: false
align_labelled_logic: false
regroup_ui: false
remove_placeholders: false
defaults_false: false
style_welcome: false
run_prepare: true
run_document: false
gen_test_data: false
move_project_files: false
```
**Use when:** Rapid prototyping, checking basic integration

### Standard Profile (`--profile=standard`, default)
**Purpose:** Balanced check for regular development
**Time:** ~2 minutes
**Flags activated:**
```
apply_escape_vars: true
align_labelled_logic: true
regroup_ui: false
remove_placeholders: false
defaults_false: false
style_welcome: false
run_prepare: true
run_document: true
gen_test_data: false
move_project_files: false
```
**Use when:** Normal development workflow, pre-commit checks

### Production Profile (`--profile=production`)
**Purpose:** Prepare function for production use
**Time:** ~5 minutes
**Flags activated:**
```
apply_escape_vars: true
align_labelled_logic: true
regroup_ui: true
remove_placeholders: true
defaults_false: true
style_welcome: true
run_prepare: true
run_document: true
gen_test_data: true
move_project_files: true
```
**Use when:** Function nearing completion, preparing for distribution

### Release Profile (`--profile=release`)
**Purpose:** Full pre-release validation
**Time:** ~10 minutes
**Flags activated:**
```
All production flags PLUS:
check_external: true
run comprehensive validation
generate release checklist
verify all tests pass
check documentation completeness
```
**Use when:** Final validation before module release

### Custom Profile (`--profile=custom`)
**Purpose:** Use explicit flags for fine-grained control
**Time:** Varies
**Flags activated:** Only those explicitly specified
**Use when:** You need specific combination of checks

## Dry-Run Mode

When `--dry-run` is enabled:
- ✅ All checks are performed
- ✅ All fixes are identified and shown
- ✅ Diffs/patches are displayed
- ❌ NO files are modified
- ❌ NO commands are executed (prepare/document)
- 📋 Summary shows "Would apply X changes"

**Use for:** Previewing changes, understanding what would happen, CI/CD validation

### Argument normalization (safety)

Before proceeding, sanitize `$ARGUMENTS` to a base function name (call it **SANITIZED_FN**): drop any leading paths, then strip any of these suffixes: .a.yaml, .b.R, .r.yaml, .u.yaml. Use **SANITIZED_FN** consistently for all file paths and references below.

Please analyze these files:

- `jamovi/SANITIZED_FN.a.yaml` - Analysis definition (options/arguments)
- `R/SANITIZED_FN.b.R` - Backend implementation
- `jamovi/SANITIZED_FN.r.yaml` - Results definition (outputs)
- `jamovi/SANITIZED_FN.u.yaml` - User interface definition

External sources (if available and check_external=true):

- CRAN reference manual PDF – `https://cran.r-project.org/web/packages/$ARG_cran_pkg/$ARG_cran_pkg.pdf`
- CRAN NEWS – `https://cran.r-project.org/web/packages/$ARG_cran_pkg/NEWS`
- pkgdown reference – `https://$ARG_cran_pkg.tidyverse.org/` or project site if known
- GitHub repo – `https://github.com/$ARG_github_repo` (read `R/*.R`, `man/*.Rd`, `NEWS.md`, `README.md`)

- When `apply_escape_vars=true`, ensure **escapeVariableNames**-style handling for variables with spaces/special characters is present in `.b.R` and UI lookups; otherwise emit exact patch.

### Quick Actions (feature flags)

| Flag | Action |
|---|---|
| apply_escape_vars | Add/verify `escapeVariableNames` (or equivalent) for variable handling across options, results, and rendering. |
| align_labelled_logic | Mirror labelled-handling behavior used in `oddsratio` where applicable (factor levels, labels in tables/plots). |
| regroup_ui | Rewrite `.u.yaml` panels: group related options; co-locate toggles and their parameters; ensure `visible` rules are consistent. |
| remove_placeholders | Replace stubs and hardcoded values with input-driven logic; delete `TODO` scaffolds. |
| defaults_false | Set all checkbox defaults in `.a.yaml` to `false` to reduce compute cost. |
| style_welcome | Introduce decisionpanel-like welcome/intro HTML block with consistent styling. |
| run_prepare | Run `jmvtools::prepare()` and capture errors. |
| run_document | Run `devtools::document()` and capture errors. |
| gen_test_data | Create realistic generators under `data-raw/` and write CSVs into `data/`. |
| move_project_files | Ensure CSVs are under `data/`, generators under `data-raw/`, docs under `vignettes/`. |

## Systematic Evaluation Framework

### Core Checks (Actionable)

1) **Args Wiring (.a.yaml ↔ .b.R)**
   - Map every option: `.a.yaml` → `self$options$*` usage in `.b.R` (no unused options).
   - Enforce defaults; remove hardcoded constants.
   - A `type: File` option takes no `default:` (compiler error). It reads `NULL` when unset, else `list(path =, filename =)`;
     with `multiple: true` it reads `list()` when unset, else a list of such entries. The backend guards
     `NULL` (`length(x) == 0` for `multiple: true`), reads `$path`, and
     validates format/columns/size itself (`extensions:` only filters the file browser):
     [Reading a `File` Option](../../vignettes/jamovi_b_R_guide.md#reading-a-file-option-jamovi-283).
   - If `defaults_false=true`, set all checkbox defaults to `false` and verify logic still computes.

2) **Outputs Wiring (.r.yaml ↔ .b.R)**
   - Ensure each output has a setter (`setContent()`, `setRow()`, `addColumn()`, `setState()` + renderer) and visibility rules are honored.
   - A `type: Text` item gets `setContent()` with ONE character string (anything else is `capture.output()`'d:
     `setContent(1:3)` shows `[1] 1 2 3`). An `Image` with `mode: vector` must be a bounded-mark plot.
   - Emit a table of UNPOPULATED items with exact fixes.

3) **Variable Safety**
   - Implement/verify `escapeVariableNames` logic when `apply_escape_vars=true`.
   - Add tests for variables with spaces, punctuation, Unicode.
   - User-controlled strings (variable names, level labels, a File option's `filename`) are markdown-escaped
     when written into a `Text` item ([`.mdEscape`](../../vignettes/jamovi_b_R_guide.md#text-content-population-jamovi-283);
     `_` and `*` otherwise turn into italics/bold) and HTML-escaped when written into `Html`.

4) **Labelled Logic Parity**
   - When `align_labelled_logic=true`, mirror handling used in `oddsratio` (label display, level ordering, NA handling) and document diffs.

5) **UI Regrouping (.u.yaml)**
   - When `regroup_ui=true`, group related controls; colocate toggles with params; simplify panels; ensure `clearWith`/`refs` are correct.

6) **Remove Placeholders**
   - When `remove_placeholders=true`, replace template text and constant outputs; ensure computations read `self$data` and options.

7) **Welcome/Intro Styling**
   - When `style_welcome=true`, add decisionpanel-style intro (HTML/markdown) visible when no variables are selected.
     The snippet below stays `type: Html` (its `<h3>` heading would be flattened by `Text`); a plain-paragraph
     intro may be `type: Text` once the module has `minApp: 28.11.0`.

8) **Validation & Errors**
   - Validate required vars; handle empty data and missing values; surface friendly errors.

9) **Post-Change Checks**
   - If `run_prepare=true`, run `jmvtools::prepare()` and report. Toolchain setup (jamovi 28.3, jmvtools, jmvcore):
     [Installing Current jmvtools and jmvcore](../../vignettes/jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore).
   - If `run_document=true`, run `devtools::document()` and report.

10) **Test Data & Layout**
   - If `gen_test_data=true`, add generator under `data-raw/` producing comprehensive CSV(s) under `data/`.
   - If `move_project_files=true`, move CSVs → `data/`, generators → `data-raw/`, docs → `vignettes/`.

### Output Format (Concise)

- **SUMMARY**: status + counts (args used / outputs populated).
- **ARG EFFECTS**: compact table (default → changed, effect YES/NO).
- **OUTPUT POPULATION**: compact table with missing setters.
- **PATCHES**: exact YAML/R snippets to insert/replace.
- **ERRORS**: results of `prepare()`/`document()`.

### Snippet Templates

**escapeVariableNames utility (inject into `.b.R` if missing):**
```r
.escapeVar <- function(x) {
  # mimic modelbuilder behavior
  gsub("[^A-Za-z0-9_]+", "_", make.names(x))
}
```

**Decision panel welcome block (.r.yaml item + .b.R population):**
```yaml
# in .r.yaml outputs
- name: welcome
  title: "Welcome"
  type: Html
  visible: (len(vars) == 0)
```
```r
# in .b.R
self$results$welcome$setContent("<div class='jmv-welcome'><h3>Start by selecting variables</h3><p>Configure options in the left panel.</p></div>")
```

**Checkbox defaults to false (.a.yaml example):**
```yaml
- name: use_bootstrap
  title: "Bootstrap CIs"
  type: Bool
  default: false
```

**UI regrouping (.u.yaml panel example):**
```yaml
- type: CollapseBox
  label: "Confidence Intervals"
  children:
    - type: CheckBox
      name: use_bootstrap
    - type: TextBox
      name: ci_level
```

### Minimal Differential Harness
(unchanged from previous, keep for quick effectiveness checks.)

#### TESTING CHECKLIST

- [ ] Variables with spaces/special chars
- [ ] Labelled factors parity
- [ ] All outputs populated
- [ ] All checkboxes default false
- [ ] Empty dataset handling
- [ ] `type: File` option: unset (`NULL`), valid file, and a wrong-extension/malformed file rejected by the
      backend; File/Text tests skip when jmvcore lacks the class
      ([Testing Under CRAN jmvcore](../../vignettes/jamovi_module_patterns_guide.md#testing-under-cran-jmvcore))
- [ ] prepare()/document() pass cleanly

---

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
grep -n "addRow(rowKey" R/<fn>.b.R     # a row set known from options or factor levels belongs in .init()
grep -n "visible: *( *!" jamovi/<fn>.r.yaml   # a leading "!" is silently ALWAYS VISIBLE
grep -nE '\.\(\s*"[[:space:],;:.]|\.\(\s*"[^"]*[[:space:]]"\s*[,)]' R/<fn>.b.R   # separator/padding inside .()
grep -nE '^\s*(type: *(File|Text)|mode: *vector)\s*$' jamovi/<fn>.a.yaml jamovi/<fn>.r.yaml; grep -n '^minApp' jamovi/0000.yaml   # File/Text need module-wide `minApp: 28.4.0` (File) / `28.11.0` (Text) (Text table columns are false hits); vector = bounded-mark plots only
python3 tools/release_gate.py          # requiresData, CollapseBox Title Case, refs, .() " [..]"/\u{}/padding, translation %-specifiers, notice title colours, column format tokens, fabricated statistics (FAIL = blocking)
grep -n "format:" jamovi/<fn>.r.yaml   # comma-separated zto|pvalue|pc|log10 ONLY (dp:N and sf:N do nothing) - "zto:4" is one unknown token and is dropped in silence
grep -nE '(grepl?|sub|gsub|regexpr)\(' R/<fn>.b.R   # a pattern built from a user column name needs fixed = TRUE / startsWith() / .stripPrefix()
Rscript -e 'testthat::test_file("tests/testthat/test-zzz-results-rendering-contract.R")'
```

Checklist:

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
      `survfit`, `cv.glmnet`) or the cleaned dataset.
- [ ] No `tryCatch(error = )` wraps code that calls `jmvcore::reject()`, and no error
      handler deletes table rows. Wrap only the third-party call.
- [ ] Every package reached via `::` or `importFrom()` is in `Imports:` — `grDevices`,
      `grid`, `stats`, `utils` included.
- [ ] Checkbox labels name the thing, not the action; individual control labels are
      sentence case; `CollapseBox` headings are Title Case; the `.u.yaml` panel title
      matches the `.a.yaml` title.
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
- [ ] No user column name or level label is pasted into a `grep`/`grepl`/`sub`/`gsub`/`regexpr`
      pattern. `Age (years)`, `BMI-1` and `A+B` are read as a group, a quantifier and a
      wildcard, so the match fails or hits the wrong thing and a result label is corrupted.
      Use `fixed = TRUE`, `startsWith()`/`endsWith()`, or `.stripPrefix(x, prefix)` from
      `R/utils.R`; `jmvcore::composeTerm()` only when the target is a model term (§22).
- [ ] **Do not add `type: Notice` to `.r.yaml`** — it is not in the compiler enum and
      `jmvtools::prepare()` fails on it. `type: Notification` compiles but breaks at runtime.
- [ ] **A `type: File` option or `type: Text` result needs `minApp: 28.4.0` (File) / `28.11.0` (Text)** in
      `jamovi/0000.yaml`; `python3 tools/release_gate.py` fails otherwise. minApp is
      module-wide (jamovi 28.2 and older can no longer install any of the module), so raising
      it is a release decision — ask first. Image `mode: vector` only on bounded-mark plots
      (forest, bar, flow diagram, nomogram), never scatter/QQ/jitter/large KM/heatmap. Setup
      and gating: [Installing Current jmvtools and jmvcore](../../vignettes/jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore),
      [Version Gating: minApp](../../vignettes/jamovi_module_patterns_guide.md#version-gating-minapp).

## Related Commands

- `/fix-function` -- Apply targeted fixes for specific issues
- `/fix-notices` -- Add or fix user-facing warning/error notices
- `/check-function-full` -- Deep audit with notices, external docs, differential runs
- `/check-module` -- Batch check all functions in a module
