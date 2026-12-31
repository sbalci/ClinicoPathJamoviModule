---
name: fix-notices
description: Add or fix user-facing warnings and error notices (jmvcore::Notice) in a jamovi function. Covers ERROR, WARNING, INFO
interactive: true
args:
  function_name:
    description: Name of the jamovi function to fix (accepts SANITIZED_FN or any of the 4 core filenames)
    required: true
    autocomplete: functions
  --dry-run:
    description: Preview fixes without applying (default true for safety)
    required: false
    default: true
  --apply:
    description: Apply patches to files immediately
    required: false
    default: false
  --backup:
    description: Create timestamped backups before applying changes
    required: false
    default: true
  min_severity:
    description: Minimum notice severity to generate (info, warning, strong_warning, error)
    required: false
    default: info
    enum: [info, warning, strong_warning, error]
  clinical_profile:
    description: Use ClinicoPath clinical thresholds/templates (EPV, AUC, prevalence)
    required: false
    default: true
  insert_position:
    description: Preferred band for insertions. top -> insert(1, n) on a non-empty results tree;
      bottom -> add(n). There is no numeric "bottom" index - see guide section 13.
    required: false
    default: auto
    enum: [top, bottom, auto]
  patch_format:
    description: Output patch format (unified or context)
    required: false
    default: unified
usage: /fix-notices <function_name> [--dry-run] [--apply] [options]
examples:
  /fix-notices coxph                               # Preview notice fixes (safe)
  /fix-notices logreg --apply                      # Apply notice fixes
  /fix-notices diagnostic --dry-run --min_severity=warning
---

# Jamovi Notices Auto-Fixer

**Consult:** `vignettes/jamovi_notices_guide.md` for notice patterns, severity levels, and content rules. Also see `vignettes/jamovi_b_R_guide.md` for backend patterns.

Audit `R/SANITIZED_FN.b.R` for missing/weak **jamovi Notices** and propose **minimal patches** to add or improve `jmvcore::Notice` usage, aligned with the official jamovi API and the ClinicoPath internal guide.

**Checks include**
- Missing **ERROR** on fatal preconditions (no selected vars, invalid types, zero rows after filtering)
- Missing **STRONG_WARNING** for reliability threats (assumption violations, few events, extreme prevalence)
- Missing **WARNING** for milder concerns (imputation performed, ties handling, convergence retries)
- Missing **INFO** summarizing key run parameters/sample sizes
- Positioning &amp; naming (unique `name=...`; ERROR at top via `insert(1, n)`; INFO at bottom via `add(n)`)

## Behavior
1. **Normalize** to `SANITIZED_FN` (strip paths/suffixes .a.yaml/.b.R/.r.yaml/.u.yaml).
2. **Parse &amp; scan** `R/SANITIZED_FN.b.R` (and `jamovi/SANITIZED_FN.r.yaml` if needed).
3. **Detect triggers** using heuristics:
   - Required options referenced without guards (e.g., `self$options$time` used without precheck)
   - Early returns lacking a user-visible notice
   - Clinical edge-cases: EPV, AUC, prevalence, complete separation, NA inflation
4. **Synthesize notices** with correct `NoticeType`, wording, and **insert band** based on `insert_position` (or `auto`), ensuring that each notice message is a **single-line, plain-text string** (no `\n` or other newline characters).
5. **Generate patches** (unified diff) that:
   - Insert `jmvcore::Notice$new(...)` with deterministic, unique names
   - Place each notice with `self$results$insert(1, notice)` for the top or `self$results$add(notice)` for the bottom.
     **Never pass a sentinel index.** `jmvcore::Group$insert()` has no bounds check: any index above
     `length(self$results$items)` slices `.items[index:length(.items)]`, R's `:` counts DOWN, and the results
     tree is padded with `NULL`s until the next traversal dies with `attempt to apply non-function` from the
     serialization path. `insert(999, ...)` written into this file in 2025-11 spread to 321 call sites and
     produced the crashes then misdiagnosed as "Notice objects cannot be serialized"
     ([guide section 13](../../vignettes/jamovi_library_review_guide.md#13-notices-the-native-element-and-the-insert-trap)).
   - Never remove or downgrade existing Html results; Html blocks (or, in a module with `minApp: 28.11.0`, a `type: Text` result) hold rich, multi-line explanations, while notices act as concise, single-line banners pointing to them
   - Keep code idempotent by guarding with minimal helper blocks if needed
6. If `apply=true`, write the patches; otherwise, emit patch text only. Patches **must not** introduce newline characters inside `notice$setContent()` strings.

## Output
- **Audit summary** (counts by severity; missing vs present)
- **Proposed patches** as a single diff to `R/SANITIZED_FN.b.R` (and `.r.yaml` if needed)
- **Post-patch checklist**

## Content & co-existence rules

- Notices must be **plain text only** (no HTML markup).
- Notices are currently **single-line only**: do not include `\n` or any other newline characters inside `notice$setContent()`.
- Keep messages specific, numeric where possible, and actionable, but compact enough to fit on one line. If you need a “bullet-like” structure, emulate it within one string using separators such as ` • `, commas, or semicolons.
- Do **not** delete or replace existing Html results unasked. Keep Html outputs for detailed, multi-line explanations and use notices as concise, single-line banners that reference or summarize those Html sections. For new narrative prose in a module with `minApp: 28.11.0`, prefer a `type: Text` result (markdown: bold, italic, lists, links, `<sub>`/`<sup>`; paragraphs split on a blank line). Notices stay notices. Which markup each renderer takes: [Which Text Renderer?](../../vignettes/jamovi_notices_guide.md#which-text-renderer-notice-setnote-html-or-text).
- **Symbols in notice/Html text use literal UTF-8, not named HTML entities.** Write `±`, `≥`, `≤`, `×`, `≈`, `β`, `θ`, `α`, `µ`, `→` — not `&plusmn;`, `&ge;`, `&le;`, `&times;`, `&asymp;`, `&beta;`, … . Named entities render literally after an upcoming jamovi fix and don't survive Word/PDF export. (Structural `&lt;`/`&gt;`/`&amp;`/`&quot;` inside literal HTML are fine; a non-breaking space is `\u00a0`.) A `Text` result decodes only `&lt;`/`&gt;`/`&amp;`/`&quot;`/`&#39;`; `&nbsp;` and every other entity show literally, so write the character itself as a `\uXXXX` escape in R source.
- **Prefer `jmvcore::reject()` over hand-rolled red-HTML error panels for FATAL validation** (missing required inputs, insufficient data) — jamovi renders a clean analysis-level error. Reserve red-HTML/notice panels for *partial* failures where other outputs still populate (there `reject()` would wrongly halt everything).
- **Keep one notice channel per analysis and per module** (2026-12-05 jjstatsplot [MEDIUM]; guide §13). Never write the same warnings to two channels (e.g. a hidden `warnings` `Html` element plus a `notices` `Preformatted` element or native `jmvcore::Notice`), and wrap any severity prefixes in `.()` rather than bare English `"ERROR: "` / `"WARNING: "` literals (`tools/release_gate.py` `check_notice_channels`). When migrating an analysis to native `jmvcore::Notice`, combine short title and detail via `jmvcore::format(.("{title}: {detail}"), ...)` and remove the obsolete `notices`/`warnings` items from `.r.yaml` once approved.

## Patch templates

### ERROR — missing required inputs
```diff
*** R/SANITIZED_FN.b.R
@@
+    # --- Jamovi Notice: required inputs ---
+    if (is.null(self$options$time) || is.null(self$options$event)) {
+        notice <- jmvcore::Notice$new(options=self$options, name='requiredInputs', type=jmvcore::NoticeType$ERROR)
+        notice$setContent('Time and Event variables are required. Please select both and re-run.')
+        self$results$insert(1, notice)
+        return()
+    }
```

### STRONG_WARNING / ERROR — low events (clinical profile)
```diff
*** R/SANITIZED_FN.b.R
@@
+    # --- Jamovi Notice: events per variable ---
+    if (!is.null(self$options$event) && exists('df', inherits=FALSE)) {
+        ev <- sum(df[[ self$options$event ]] == 1, na.rm=TRUE)
+        if (ev < 10) {
+            n <- jmvcore::Notice$new(options=self$options, name='tooFewEvents', type=jmvcore::NoticeType$ERROR)
+            n$setContent(sprintf('Too few events for reliable modeling (events=%d < 10). Consider simpler models or gathering more data.', ev))
+            self$results$insert(1, n)
+            return()
+        } else if (ev < 20) {
+            n <- jmvcore::Notice$new(options=self$options, name='lowEvents', type=jmvcore::NoticeType$STRONG_WARNING)
+            n$setContent(sprintf('Low number of events may compromise reliability (events=%d). Interpret coefficients and CIs with caution.', ev))
+            self$results$insert(1, n)
+        }
+    }
```

### STRONG_WARNING — extreme prevalence
```diff
*** R/SANITIZED_FN.b.R
@@
+    # --- Jamovi Notice: extreme prevalence ---
+    if (exists('df', inherits=FALSE) && !is.null(self$options$event)) {
+        p <- mean(df[[ self$options$event ]] == 1, na.rm=TRUE)
+        if (p < 0.05 || p > 0.95) {
+            n <- jmvcore::Notice$new(options=self$options, name='extremePrev', type=jmvcore::NoticeType$STRONG_WARNING)
+            n$setContent(sprintf('Outcome prevalence is extreme (%.1f%%). Predictive values and calibration may be unstable.', 100*p))
+            self$results$insert(1, n)
+        }
+    }
```

### INFO — analysis summary (bottom)
```diff
*** R/SANITIZED_FN.b.R
@@
+    # --- Jamovi Notice: completion summary ---
+    {
+        n <- jmvcore::Notice$new(options=self$options, name='analysisComplete', type=jmvcore::NoticeType$INFO)
+        n$setContent(sprintf('Analysis completed on %d rows%s.', nrow(self$data), if (!is.null(self$options$weights)) ' (weights applied)' else ''))
+        self$results$add(n)   # append; NEVER insert(999, n) - see guide section 13
+    }
```

## Usage examples
```
/fix-notices coxph
/fix-notices logreg apply=true
/fix-notices diagnostic_test min_severity=warning clinical_profile=true insert_position=top
```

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
python3 tools/release_gate.py          # requiresData, CollapseBox Title Case, refs, .() " [..]"/\u{}/padding, translation %-specifiers, notice title colours (FAIL = blocking)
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
- [ ] **Do not add `type: Notice` to `.r.yaml`** — it is not in the compiler enum and
      `jmvtools::prepare()` fails on it. `type: Notification` compiles but breaks at runtime.
- [ ] **A `type: File` option or `type: Text` result needs `minApp: 28.4.0` (File) / `28.11.0` (Text)** in
      `jamovi/0000.yaml`; `python3 tools/release_gate.py` fails otherwise. minApp is
      module-wide (jamovi 28.2 and older can no longer install any of the module), so raising
      it is a release decision — ask first. Image `mode: vector` only on bounded-mark plots
      (forest, bar, flow diagram, nomogram), never scatter/QQ/jitter/large KM/heatmap. Setup
      and gating: [Installing Current jmvtools and jmvcore](../../vignettes/jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore),
      [Version Gating: minApp](../../vignettes/jamovi_module_patterns_guide.md#version-gating-minapp).

## Post‑patch checklist
- [ ] ERROR at top for fatal conditions
- [ ] STRONG_WARNING/WARNING where needed with numeric thresholds
- [ ] INFO summary at bottom
- [ ] Plain-text, specific, actionable wording
- [ ] Unique `name=` values; no collisions
- [ ] Re-run `/check-function-full` to verify coverage

---

## Related Commands

- `/check-function-full` -- Deep audit including notices coverage matrix
- `/fix-function` -- Apply broader fixes beyond notices
