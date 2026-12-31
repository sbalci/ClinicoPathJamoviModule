---
name: check-function-full
description: Deep audit of a jamovi function: notices coverage, external docs comparison, differential runs, clinical readiness. Report-only
interactive: true
args:
  function_name:
    description: Name of the jamovi function to check
    required: true
    autocomplete: functions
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
  notices_mode:
    description: Notices check mode — (create), audit-only (report only), or off
    required: false
    default: enforce
    enum: [enforce, audit-only, off]
  notices_min_severity:
    description: Minimum severity to surface (info, warning, strong_warning, error)
    required: false
    default: info
    enum: [info, warning, strong_warning, error]
  clinical_profile:
    description: Apply clinical-pathology notice templates and thresholds (AUC, events-per-variable, etc.)
    required: false
    default: true
  notice_insert_position:
    description: Preferred default insert position for notices (top, mid, bottom, auto)
    required: false
    default: auto
    enum: [top, mid, bottom, auto]
usage: /check-function-full <function_name> [options]
---

# Comprehensive Jamovi Function Quality Check (Full Analysis with Notices Audit)

You are an expert jamovi module developer performing a **comprehensive quality assessment** of the jamovi function `$ARGUMENTS`. You will systematically evaluate the integration between the 4 core jamovi files (.a.yaml, .b.R, .r.yaml, .u.yaml), **and enforce jamovi Notice best‑practices** (via `jmvcore::Notice`) for errors, strong warnings, warnings, and info messages.

**When to use this command:** Thorough audit-only analysis including differential runs, placeholder detection, external documentation comparison, and notices audit. Does not apply fixes automatically.

**For day-to-day development with auto-fix:** Use `/check-function` with profiles (quick/standard/production/release).

**Consult these guides** for correct patterns: `vignettes/jamovi_module_patterns_guide.md`, `vignettes/jamovi_notices_guide.md`, `vignettes/jamovi_b_R_guide.md`.

> **Why:** Notices surface user‑facing guidance directly in results and are the canonical UX pattern in jamovi (`jmvcore::Notice` and `jmvcore::NoticeType`). Follow the API recommendations and the internal ClinicoPath guide to produce consistent, actionable messages. 

**Jamovi Notices references:**  
• Official API overview (Notice/NoticeType, insert positions)  
• ClinicoPath internal guide (content patterns, clinical thresholds, wording)

## Analysis Target

Function: **`$ARGUMENTS`**

### Argument normalization (safety)

Before proceeding, sanitize `$ARGUMENTS` to a base function name (call it **SANITIZED_FN**): drop any leading paths, then strip any of these suffixes: .a.yaml, .b.R, .r.yaml, .u.yaml. Use **SANITIZED_FN** consistently for all file paths and references below.

Please analyze these files:

- `jamovi/SANITIZED_FN.a.yaml` - Analysis definition (options/arguments)
- `R/SANITIZED_FN.b.R` - Backend implementation
- `jamovi/SANITIZED_FN.r.yaml` - Results definition (outputs)
- `jamovi/SANITIZED_FN.u.yaml` - User interface definition

External sources (if available and `check_external=true`):

- CRAN reference manual PDF – `https://cran.r-project.org/web/packages/$ARG_cran_pkg/$ARG_cran_pkg.pdf`
- CRAN NEWS – `https://cran.r-project.org/web/packages/$ARG_cran_pkg/NEWS`
- pkgdown reference – `https://$ARG_cran_pkg.tidyverse.org/` or project site if known
- GitHub repo – `https://github.com/$ARG_github_repo` (read `R/*.R`, `man/*.Rd`, `NEWS.md`, `README.md`)

---

## Systematic Evaluation Framework

### Core Integration Checks

1. **Argument Integration (.a.yaml ↔ .b.R)**
   - All .a.yaml options referenced in .b.R via `self$options$[argname]`
   - Arguments actually used in meaningful logic
   - Default values properly handled
   - Behavior changes when argument values change

2. **Output Population (.r.yaml ↔ .b.R)**
   - All .r.yaml outputs populated in .b.R via `self$results$[outputname]`
   - Data structures match definitions (Table/Image/Html/Text/Preformatted)
   - Column schemas align between definition and implementation
   - **Declared-but-never-populated** items (no setter anywhere) → dead schema, remove or wire
   - **Computed-but-permanently-invisible** items (`visible: false`, populated, but no `setVisible(TRUE)` / `visible: (opt)`) → wasted compute the user never sees
   - **clearWith completeness**: any option that changes the DATA (NA-exclusion `excl`/`exclude`, filters/subsets) must appear in the result's `clearWith` (else stale results on toggle)
   - **Dead/disabled code vs schema**: `if (FALSE)` blocks or `self$options$X` reads for an X removed from `.a.yaml` → latent crash; debug scaffolding shipped
   - **Citation integrity**: every `refs:` key resolves in `00refs.yaml` (no undefined/case-mismatch/empty-author-year; no option-names inside `refs:`) — `/update-refs <fn> --validate`
   - Visibility and clear conditions work correctly

3. **Error Handling & Robustness**
   - Input validation for required variables
   - Missing data handling (empty datasets, NA values)
   - User-friendly error messages (via Notices)
   - Graceful degradation when analysis cannot proceed

4. **Code Quality & User Experience**
   - Functions are modular and well-organized
   - UI elements appropriately grouped and labeled
   - Explanatory content available for complex outputs
   - Performance acceptable for typical datasets

5. **Documentation Consistency (Code ↔ Docs)**
   - Inline comments and roxygen documentation
   - Help files and examples

6. **External Documentation Consistency (CRAN/GitHub)**
   - Function signature & arguments match upstream (names, order, defaults)
   - Behavioral notes (assumptions, auto-switches) match upstream docs
   - Deprecations/renames in upstream are reflected locally
   - NEWS changelog items accounted for (version bumps, argument changes)

7. **Argument Behavior Change Verification (Differential Runs)**
   - For **each** `.a.yaml` option, run the analysis twice: (a) with defaults and (b) with the option toggled/changed to a non-default valid value.
   - Compare the resulting `self$results` contents (tables, figures, html) and any side effects (e.g., column schemas, test selection, filtering).
   - Mark an argument **NON-EFFECTIVE** if no observable change occurs in results or visible logic paths.
   - Pay special attention to flags that gate computation (e.g., `assume_equal_var`, `paired`, `use_bootstrap`), thresholds, and choice selectors.
   - A `type: File` option gets three runs: unset (`NULL`), a valid fixture (path string or `list(path =, filename =)`),
     and a wrong-extension or malformed file, which the backend must reject (R does not enforce `extensions:`).
     A nonexistent path never reaches `.run()`: the option check stops it with `The file '<filename>' needs to be re-selected`.

8. **Output Population Verification (Programmatic)**
   - Crosswalk **every** item in `.r.yaml` to the corresponding setter in `.b.R`:
     - `Html` → `setContent()`, `setVisible()`
     - `Table` → `setRow()`, `addColumn()`, `setNote()`
     - `Image`/`Plot` → `setState()` + renderer function; `mode: vector` only on a bounded-mark plot (a scatter, QQ, jitter, large KM, big heatmap or many-flow alluvial becomes a multi-MB SVG)
     - `Text` → `setContent()` with ONE markdown string: `*`/`_` in statistics escaped, user-controlled names markdown-escaped, no HTML entities
   - Confirm visibility rules (`visible`, `clearWith`, `refs`) and that conditional panels appear only when enabled.
   - Flag an output **UNPOPULATED** if there is no setter call or if it is always hidden.

9. **Placeholder Detection Heuristics (Does the function do real work?)**
   - Check whether `.b.R` references dataset columns (`self$data`) and options (`self$options$*`) in actual computations (not only in labels).
   - Search for signs of placeholders: constant return values, unused options, empty/zero-length tables, `TODO/FIXME`, stubs that only echo inputs, or results populated with template text.
   - If most options are unused and results are constant regardless of inputs, classify as **PLACEHOLDER / SCAFFOLD** and provide concrete remediation.

---

## **Jamovi Notices Audit & Enforcement**

Apply this **in addition** to the framework above. Create, review, or refactor notices in `R/SANITIZED_FN.b.R` using `jmvcore::Notice` and `jmvcore::NoticeType`:

### A. Required notice types & triggers

- **ERROR** (`NoticeType$ERROR`)  
  Use when analysis **cannot proceed** (missing inputs, invalid types, fatal calc errors). Immediately `insert(1, ...)` and `return()`.
- **STRONG_WARNING** (`NoticeType$STRONG_WARNING`)  
  Use when results may be unreliable (assumption violations, very small n/events, extreme prevalence).
- **WARNING** (`NoticeType$WARNING`)  
  Use for minor concerns and methodological notes.
- **INFO** (`NoticeType$INFO`)  
  Use for confirmations, methodology summaries, success/end notices.

> Follow the official jamovi API notice semantics and positioning guidance.  

### B. Positioning policy

Respect `$ARG_notices_mode` and `$ARG_notice_insert_position`:

- `auto` (default): ERROR/STRONG_WARNING at top (`insert(1, ...)` on a non-empty results tree), contextual WARNING before the related table, INFO at bottom (`self$results$add(...)` — never `insert(999, ...)`, which corrupts the tree; review guide §13).
- `top`/`mid`/`bottom`: prefer requested band while keeping ERROR at top.

### C. Content rules

- Plain text only (no HTML).  
- **Single-line content only**: do not use `\n` or any other newline characters inside a notice; each notice must fit on a single line.  
- Specific, measurable, and **actionable**: quantify counts/percentages, state implications, and list next steps, but keep everything in one sentence where possible.  
- If you need a “bullet-like” structure, emulate it within a single line using separators such as ` • ` or `; ` instead of real line breaks.  
- Keep names unique (`name='...'`) and deterministic.

### D. Clinical profile (if `$ARG_clinical_profile`)

Add domain‑specific notices for clinical/pathology modules, for example:

- Diagnostic models with **AUC &lt; 0.5** → ERROR; **AUC &lt; 0.7** → STRONG_WARNING with clinical implications.  
- Survival analysis: enforce minimum events (e.g., **&lt; 10 events → ERROR**, 10–19 → STRONG_WARNING, 20–49 → WARNING) and surface EPV considerations.  
- Diagnostic prevalence extremes (**&lt;5% or &gt;95%**) → STRONG_WARNING about PPV/NPV/generalizability.

### E. Minimal code patterns to implement

**Create & insert a notice**
```r
notice <- jmvcore::Notice$new(options=self$options, name='validationError', type=jmvcore::NoticeType$ERROR)
notice$setContent('Time and event variables are required. Please select both and re-run.')
self$results$insert(1, notice)
```

**Priority insertion (error → strong_warning → warning → info)**
```r
position <- 1
for (n in notices_in_priority) { self$results$insert(position, n); position <- position + 1 }
```

**Success summary at bottom**
```r
ok <- jmvcore::Notice$new(options=self$options, name='analysisComplete', type=jmvcore::NoticeType$INFO)
ok$setContent(sprintf('Analysis completed using %d observations.', nrow(self$data)))
self$results$add(ok)   # append; insert(999, ...) corrupts the results tree - review guide §13
```


> **Current limitation & co-existence with Html outputs:**  
> Notices are currently **single-line only** and cannot contain line breaks. For rich, multi-line explanations, keep using your existing Html results (e.g., summary paragraphs, detailed interpretation blocks) **in addition to** Notices. New narrative prose in a module with `minApp: 28.11.0` prefers a `type: Text` result (markdown; the jamovi dev docs: "For narrative or explanatory text, prefer Text") — see [`Text`](../../vignettes/jamovi_r_yaml_guide.md#text-jamovi-283); Html stays for headings, tables and other structure Text cannot render. Use Notices as concise, single-line banners (errors, strong warnings, key info) that point to the more detailed Html/Text content instead of trying to replace it.

---

## Response Format

### SYSTEMATIC CHECK: `$ARGUMENTS`

**Status**: PASS / MINOR ISSUES / NEEDS WORK  
**Priority**: Critical / High / Medium / Enhancement

#### QUICK SUMMARY

- **Arguments**: X defined → X/X used in .b.R  
- **Outputs**: X defined → X/X populated in .b.R  
- **Error Handling (Notices)**: [Brief assessment of ERROR/STRONG_WARNING/WARNING/INFO coverage and placement]  
- **Integration Quality**: [Brief assessment]

#### ARGUMENT BEHAVIOR MATRIX (Does each argument change behavior?)

| Argument (.a.yaml) | Default → Changed Value | Observed Change in Results | Effective? | Evidence (file:line / diff) |
|---|---|---|:---:|---|
| `arg1` | `false` → `true` | Table rows changed (N=…), CI method switched | YES/NO | [pointer] |

#### OUTPUT POPULATION MATRIX (Is each output populated?)

| Output (.r.yaml) | Type | Setter in .b.R | Visibility Rule | Populated? | Notes |
|---|---|---|---|:---:|---|
| `report` | Html | `setContent()` | always | YES/NO |  |

#### **NOTICES COVERAGE MATRIX**

| Trigger | Type | Insert Position | Present? | Message quality | Notes |
|---|---|---|---:|---|---|
| Missing required inputs | ERROR | top (1) | ✅/❌ | specific/actionable |  |
| Low events / small n | STRONG_WARNING/WARNING | top/mid | ✅/❌ | quantifies thresholds |  |
| Assumption violation | STRONG_WARNING | top | ✅/❌ | suggests remedies |  |
| Methodology summary | INFO | bottom (999) | ✅/❌ | concise & numeric |  |

#### PLACEHOLDER ASSESSMENT

- **Data used?** YES/NO  
- **Options used in logic?** YES/NO  
- **Constant results regardless of inputs?** YES/NO  
- **Placeholder indicators**: …  
- **Classification**: FUNCTIONAL / PARTIAL PLACEHOLDER / PLACEHOLDER

#### CRITICAL ISSUES (Fix immediately)

1. [Specific issue with file:line reference if possible]

#### INTEGRATION ISSUES (Schema mismatches, unused elements)

1. [Specific issue with exact fix needed]

#### CODE QUALITY ISSUES (Improvements recommended)

1. [Specific suggestion with rationale]

#### STRENGTHS (What's working well)

1. [Positive findings]

#### DOCS CONSISTENCY (Code ↔ Docs)

[Summary of inline comments, roxygen, help files, and examples.]

#### EXTERNAL DOCS COMPARISON (CRAN / GitHub)

State which upstreams were checked (CRAN pkg: `$ARG_cran_pkg`, GitHub: `$ARG_github_repo`) and summarize diffs.

| Aspect             | Local (jamovi) | Upstream (CRAN/GitHub) | Status | Action |
|--------------------|----------------|------------------------|:------:|--------|
| Function signature  |                |                        |        |        |
| Arguments/defaults  |                |                        |        |        |
| Behavior notes     |                |                        |        |        |
| Deprecations       |                |                        |        |        |
| Examples           |                |                        |        |        |

#### ACTIONABLE FIXES

**Immediate (Critical):**
```yaml
# Exact code changes needed
```

**Schema Updates:**
```yaml
# Specific .yaml file changes
```

**Code Improvements (.b.R):**
```r
# Implement/adjust notices per findings
```

**Upstream Sync Tasks:**
- Align argument names/defaults with upstream or document intentional divergence
- Port missing behavior notes (assumptions, edge-case handling) into docs
- Reflect deprecations/renames; add migration notes
- Update examples to match upstream signatures

#### DIFFERENTIAL TEST HARNESS (example)

```r
# Minimal differential-run harness for behavior checks
run_with_opts <- function(opts) {
  results <- run_analysis(data = demo_df, options = modifyList(default_opts, opts))
  digest_results(results)  # compact comparable representation
}

# Compare default vs. changed argument (example)
res_default <- run_with_opts(list())
res_changed <- run_with_opts(list(assume_equal_var = TRUE))
if (!identical(res_default, res_changed)) message("assume_equal_var = effective.") else warning("assume_equal_var = NON-EFFECTIVE.")
```

#### TESTING CHECKLIST

- [ ] Test with [specific scenario]
- [ ] Validate [specific behavior]
- [ ] Check [edge case]
- [ ] Verify notices presence/positioning and message quality
- [ ] Compare local function signature against upstream (CRAN/GitHub) and reconcile
- [ ] Re-run examples from upstream docs with local function; fix divergences or document them

#### READINESS ASSESSMENT

- **File Integration**: ✅❌  
- **Error Handling (Notices)**: ✅⚠️❌  
- **User Experience**: ✅⚠️❌  
- **Production Ready**: YES/NO

---

### Notes for Claude CLI integration

- This file lives in `.claude/commands/` and is executed via `/check-function-full <function_name>`.
- **Legacy alias:** `/check-function-base` still works but is deprecated.
- `$ARGUMENTS` injects whatever follows the command name; multi‑word args are supported.
- Additional flags can be passed inline, e.g.:
  `/check-function-full myFn notices_mode=audit-only clinical_profile=false`

### Note

This command was previously named `/check-function-base`. Use `/check-function-full` going forward.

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
python3 tools/release_gate.py          # requiresData contract, CollapseBox Title Case, refs, column format tokens, fabricated statistics (FAIL = blocking)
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

- `/check-function` -- Quick validate and auto-fix with preset profiles
- `/fix-function` -- Apply targeted fixes for specific issues
- `/review-function` -- Detailed code review with clinical readiness assessment
