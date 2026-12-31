---
name: review-function
description: Code review a jamovi function: statistical correctness, clinical readiness, code quality, performance, maintainability
interactive: true
args:
  function_name:
    description: Name of the jamovi function to review
    required: true
    autocomplete: functions
usage: /review-function <function_name>
examples:
  /review-function tableone
  /review-function survival
  /review-function decision
---

_Note: This command intentionally avoids emoji and uses UI toggles to control visibility of natural‑language outputs._

# Detailed Jamovi Function Code Review

**Consult these guides** for correct patterns:
- `vignettes/jamovi_module_patterns_guide.md` -- comprehensive patterns
- `vignettes/jamovi_b_R_guide.md` -- backend implementation
- `vignettes/jamovi_tables_guide.md`, `jamovi_plots_guide.md` -- output patterns
- `vignettes/jamovi_i18n_guide.md` -- internationalization checklist
- `vignettes/jamovi_external_audit_learning_guide.md` -- external jYS lessons, exact test recipes
  and the limits of static checks (reported fixes are not local verification)

You are an expert R package and jamovi developer, and an expert biostatistician working closely with pathologists and clinicians. You are conducting a thorough, critical review of the jamovi function `$ARGUMENTS`, focusing on mathematical and statistical correctness, clinical readiness, code quality, best practices, performance, and maintainability.

## Review Target

Function: **`$ARGUMENTS`**

## Code Review Focus Areas

> **jamovi library-acceptance checks** (the automated library reviewer flags these — include them):
> - **UI labels**: checkbox `title:`/`label:` describe the thing, not the action (drop leading `Show`/`Enable`/`Include`/`Export`/`Generate`); sentence-case individual controls, Title Case only for group/section headings; advanced options in a collapsed `CollapseBox`; VariableSupplier near the top.
> - **Rendering correctness**: named HTML symbol entities in `.b.R` output (`&plusmn;`, `&ge;`, `&times;`, `&beta;`…) → literal UTF-8 (`±`, `≥`, `×`, `β`). Keep structural `&lt;`/`&gt;`/`&amp;`/`&quot;`/`&nbsp;`.
> - *(anticipatory)* **Narrative & file elements (jamovi 28.3+)**: plain narrative (summary, report sentence) prefers a `type: Text` result over hand-rolled Html once the module has `minApp: 28.4.0` (File) / `28.11.0` (Text); there user-controlled names are markdown-escaped and a literal `*` in statistics is `"\\*"` in the R string ([`Text`](../../vignettes/jamovi_r_yaml_guide.md#text-jamovi-283)). A `type: File` option is untrusted input: never `source()`/`eval()` it; validate format, columns and size in R ([Reading a `File` Option](../../vignettes/jamovi_b_R_guide.md#reading-a-file-option-jamovi-283)).
> - **i18n fragments**: no `paste0`-glued `.()` fragments, no leading/trailing space inside `.()` — one complete sentence per `.()` with `{}` placeholders via `jmvcore::format()`.
> - **Dead code**: `if (FALSE)` blocks or half-wired removed options (reading `self$options$X` for an X no longer in `.a.yaml`); debug scaffolding shipped.
> - **Citations**: `refs:` keys resolve in `00refs.yaml` (no undefined/case-mismatch/empty-author). Run `/update-refs <fn> --validate`.

### Architecture & Design

- R6 class structure and inheritance
- Function modularization and separation of concerns
- Data flow and state management
- Error propagation and handling

### Implementation Quality

- Algorithm efficiency and performance
- Memory usage patterns
- Code readability and maintainability
- Following jamovi and R best practices

### Robustness & Security

- Input validation completeness
- Edge case handling
- Error message quality and helpfulness
- Data sanitization

### CRAN Compliance & Code Hygiene (scoped, no checktor)

`checktor` used to be run here. It is **package-scoped by construction** — `checktor::checktor(path)`
and every one of its `diagnose_*()` entry points take a *package* path, never a file or a
function — so reviewing one analysis meant scanning all ~390 `.b.R` files and then filtering
`checktor::issues(res)` on the `location` column. That is minutes of work to surface a handful
of rows, it drags in package-level categories (`description_issues`, `news_file`,
`readme_relative_links`, `cran_comments_file`, `package_size`, `urls`) that no single function
can fix, and a zero-row filter is ambiguous between *genuinely clean* and *the filter matched
nothing*. **Do not run checktor from this command.** Run it separately, package-wide, when
preparing a CRAN submission.

Instead check the same signal scoped to this one function. All of it is sub-second:

```bash
FN=<fn>
grep -n "set.seed(" R/$FN.b.R                       # hardcoded seed -> user-facing 'seed' option
grep -n "<<-" R/$FN.b.R                             # see the table below before touching one
grep -nE "^[[:space:]]*(library|require)\(" R/$FN.b.R   # never in package source
grep -nE "\bpar\(|options\(" R/$FN.b.R              # graphics/options state must be restored
grep -n '\\value' man/$FN.Rd                       # every exported function needs one
grep -oE "\b[a-zA-Z0-9.]+::" R/$FN.b.R | sort -u    # each must be in DESCRIPTION Imports
LC_ALL=C grep -n '[^\x00-\x7F]' R/$FN.b.R             # non-ASCII must be \u{} escapes
```

`T`/`F`-as-boolean is already covered by `T_and_F_symbol_linter` in the lintr set below, so it
needs no separate check here.

Interpreting the two that have real false positives:

| Pattern | REAL — fix | FALSE POSITIVE — leave (say why) |
|---|---|---|
| `set.seed(...)` | a hardcoded literal → user-configurable `seed` **option** (`.a.yaml` + `.u.yaml` + `.b.R`, `is.null()` fallback to the old literal). If the argument is arithmetic (`start*100`), compute into a variable first (`set.seed(iter_seed)`) so no literal remains in the call. | — |
| `<<-` | inside a **tryCatch BODY** (not a handler) it genuinely writes `.GlobalEnv` while the method-frame local stays unchanged → a **real latent bug** (e.g. an always-`NA` statistic). Convert to `<-`. | inside an **error/warning-handler closure** it writes the enclosing **method frame**, not `.GlobalEnv` → functionally correct. Never naively swap `<<-`→`<-` inside a handler; that silently drops the write. `private$x[[k]] <<- v` is equivalent to `<-` because `private` is an environment reference — switch to `<-` for clarity only. |
| manual `.Random.seed` save/restore | — | that is *correct* RNG hygiene. Replace with `withr::local_seed()` / `withr::local_preserve_seed()` if you like, but never just delete it. |
| `options(datadist = ...)` for `rms` | — | leave it; `rms` needs it to persist for downstream `calibrate`/`nomogram`/`validate`. |
| `library(...)` inside a string literal | — | it is generating copy-ready code for the user, not loading a package. |

**Refactor patterns that preserve GUI behaviour** (verify each is byte-identical):
- Error handler that sets a fallback: pre-initialise the variable to the fallback **before** the tryCatch and make the handler a no-op (`error = function(e) NULL`); or capture — `err <- tryCatch({ …; NULL }, error = function(e) e); if (!is.null(err)) <fallback>`.
- Handler that *computes* a value: `x <- tryCatch({ <real> }, error = function(e) <fallback>)`.
- A counter/accumulator incremented in a nested function (`i <<- i+1`, `warned <<- TRUE`): move it to an **environment** (`e <- new.env(); e$i <- 0; … e$i <- e$i + 1`), or, if it is in the same frame (a plain `for`/tryCatch body), just use `<-`.
- If a fix would change numeric output or you are not confident, **leave it and report** — never break clinical GUI functionality to satisfy a linter.

**Verify after fixing:** re-run the greps, then `jmvtools::prepare()` (wires new options into `.h.R`) + `devtools::document()` (regenerates `.Rd` for the `\value` check), confirm the file parses, then **run the analysis on bundled data via `devtools::load_all()`** and drive the affected code path. For seed fixes, prove the same seed gives identical output and a different seed still runs.

### Static Analysis & Lint Hygiene (lintr)

Run `lintr` scoped to this function and interpret the findings. The repo has a root `.lintr` that disables the pure-style linters (`line_length`, `object_name`, `indentation`, `trailing_whitespace`, `commented_code`, `return`) so the signal is not drowned — forcing defaults yields ~7000 findings per `.b.R`; with `.lintr` applied it drops to a handful. Do **not** re-enable the style linters for this review.

**How to run (scoped to the function).** Use the *review* linter set below, not a bare `lint(path)`. Four of the highest-value bug linters (`sprintf_linter`, `unreachable_code_linter`, `duplicate_argument_linter`, `missing_argument_linter`) are **NOT in lintr's default set**, so a plain `lint(path)` silently skips them. This set enables them while replicating the repo `.lintr` style-suppression (passing `linters=` overrides the `.lintr` `linters:` field, so the style-off config must be repeated here):

```r
# lintr 3.3.x. NOTE: lintr::read_settings() is UNEXPORTED in 3.3.x — do not call it; it errors.
suppressMessages(library(lintr))
fn   <- "$ARGUMENTS"
path <- file.path("R", paste0(fn, ".b.R"))

review_linters <- linters_with_defaults(
  # style noise OFF (mirrors repo .lintr)
  commented_code_linter      = NULL, line_length_linter        = NULL,
  trailing_whitespace_linter = NULL, indentation_linter        = NULL,
  object_name_linter         = NULL, return_linter             = NULL,
  # high-value AST bug-catchers that are NOT default — enable explicitly
  sprintf_linter             = sprintf_linter(),
  unreachable_code_linter    = unreachable_code_linter(),
  duplicate_argument_linter  = duplicate_argument_linter(),
  missing_argument_linter    = missing_argument_linter()
)
df <- as.data.frame(lint(path, linters = review_linters))
print(sort(table(df$linter), decreasing = TRUE))
print(df[, c("line_number", "linter", "message")])
# A .b.R holds exactly one <fn>Class R6 object, so file scope == function scope.
# YAML under jamovi/ is not R and is not linted. Package load prints benign
# "Registered S3 method overwritten by ..." noise on stderr — ignore it
# (filter with `2>/dev/null` or `2>&1 | grep _linter`). A plain `lint(path)`
# (no linters= arg) auto-discovers ./.lintr and is fine for a quick pass, but
# only fires the default-set bug linters (seq_linter, equals_na_linter, T_and_F).
```

**CRITICAL R6 blind spot (verified empirically on this codebase — do not skip).** `lintr` cannot descend into method bodies defined *inside* `R6::R6Class(...)` for the two linters that need whole-function scope analysis. Across all 388 `.b.R` files, `object_usage_linter` and `vector_logic_linter` fire **zero** times — not because the code is clean, but because the linter is structurally blind there (every jamovi method is a `function(){}` passed as a `list()` argument to `R6::R6Class`, which their analysis skips). Consequence:

- **Never conclude "lintr passed, so there are no undefined variables and no `&`-in-`if()` bugs."** Those two classes must be checked **by hand** in `.b.R`, or by temporarily lifting the suspect method into a standalone top-level function and linting *that* (where both linters do fire — confirmed by control test).
- Every other (AST-pattern) linter fires normally inside R6 methods, so their findings are trustworthy.

**Real bugs `lintr` DOES catch inside `.b.R` (fix these).** All seven fire inside R6 method bodies (verified). A `*` marks the four that are **non-default** — they only run because the `review_linters` set above enables them explicitly:

| Linter | Flags | Fix | jamovi caveat |
|---|---|---|---|
| `seq_linter` | `1:ncol(x)`, `1:nrow(x)`, `1:length(x)`, `1:min(...)` | `seq_len(ncol(x))` / `seq_along(x)` / `seq_len(min(...))` | **The flagship.** `.run()` often executes on partially-specified analyses where `nrow(data)==0` or no variables are selected; `1:0` → `c(1,0)` iterates **backwards** (indexes col 1 then col 0) instead of skipping. Behavior-preserving when non-empty; only fixes the empty edge. ~88 real hits repo-wide. |
| `equals_na_linter` | `x == NA`, `x != NA` | `is.na(x)` / `!is.na(x)` | `== NA` is always `NA`, never `TRUE`; silently drops the missing-data branch and can corrupt the reported N. Clinical data carries NA in outcome/time/group columns. |
| `sprintf_linter` * | `sprintf()`/`gettextf()` format vs arg count/type mismatch | Match `%` specifiers to the args and their types | Result captions and table notes are built with `sprintf` wrapped in `.()` translation; a mismatch crashes `.run()` only when that branch runs on real data. |
| `unreachable_code_linter` * | code after `return()`/`stop()`/`next` | Remove dead code or move the `return`/`stop` | A stray early `return()` (debugging residue) makes the analysis silently produce **blank output** in jamovi — no error, just nothing. |
| `duplicate_argument_linter` * | the same named argument twice in one call | Remove the duplicate; keep the intended value | Long `ggplot`/`aes`/option-list chains built from `self$options`; a copy-pasted duplicate silently overrides a user-facing option. |
| `missing_argument_linter` * | empty required argument, e.g. `f(a, , b)` | Supply the arg / remove the stray comma | Leftover comma from refactoring a long `jmvcore`/plot call; errors only when that path runs, so it escapes casual testing. |
| `T_and_F_symbol_linter` | `T`/`F` used as booleans | `TRUE`/`FALSE` | **Confirm it is actually a boolean first** — in pathology data `T` (TNM T-stage), `F` (female), `T` (time) are legitimate identifiers/factor levels and must NOT be rewritten. |

**Style / advisory (do not block release):** `return_linter`, `pipe_consistency_linter` (magrittr `%>%` vs native `|>`), `semicolon_linter`. Suppressed via `.lintr` or non-blocking; mention only if egregious.

**Verify after fixing:** re-run the scoped lint (target: 0 real findings), confirm the file still parses (`parse("R/$ARGUMENTS.b.R")`), then drive the analysis on bundled data via `devtools::load_all()`. For `seq_linter` fixes specifically, exercise the empty/one-column edge case (no variables selected, zero-row filtered data) the fix targets, and confirm identical output on non-empty input.

**`devtools::load_all()` is not proof for a submodule.** It puts the whole search path within reach, so a missing `importFrom` still runs — which is exactly how `%>%` shipped unimported in OncoPath and made `waterfall` unrunnable in jamovi. For anything that ships to a submodule, check the symbol against that module's own `NAMESPACE`, or run `R CMD check` on the built module and read the NOTEs, not just the errors. See `vignettes/jamovi_library_review_guide.md` §19.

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
python3 tools/release_gate.py          # requiresData (both FAIL), state_payload (direct & indirect FAIL), refs incl. url (FAIL), .() " [..]"/\u{}/padding (FAIL), translation %-specifiers (FAIL), TODO/FIXME (FAIL), catalog scope + po/json sync, CollapseBox Title Case, notice title colours (FAIL = blocking)
#   round-8 WARNs (2026-10-23 meddecide): html_tables, error_presentation, variables_first, level_as_string,
#   number_list_strings, default_guidance, empty_preformatted, setnote_errors, uyaml_structure,
#   plot_theme_option, label_notation, text_number_cells, notice_myths
#   round-10 WARNs (2026-12-05 jjstatsplot): menu_icons, notice_channels (mixed/dual/bare-prefix),
#   i18n_splices (paste/ifelse-word), control_sentencecase (incl. inherited .a.yaml titles),
#   extended label_notation (R package names, theme_*, Cramer's V) and multi-line text_number_cells
#   - read each for the analysis under review; treat shipped html_tables as release-blocking
Rscript -e 'testthat::test_file("tests/testthat/test-zzz-results-rendering-contract.R")'
```

Checklist:

- [ ] Every explicit `clearWith` list covers preprocessing, model, helper and drawing dependencies,
      including seeds, levels and IDs where relevant. Name validity is not completeness; compare an
      existing A → B run with fresh B, including nested images and filled Output columns.
- [ ] Saved predictions/residuals pair original spreadsheet row IDs with values from the same
      cleaned/reordered frame. Check nonconsecutive IDs, internal missingness and filter changes.
- [ ] Renderers do not prepare sibling results. Dynamic array keys/state survive restoration;
      record resize, protobuf replay, native export and desktop `.omv` checks separately.
- [ ] Shared controls remain available for every active consumer; `enable:` values exist, and
      off/on toggles preserve user choices. UI bounds are also validated in the backend.
- [ ] Every `x <- image$state` read is followed by `if (is.null(x)) return(FALSE)`;
      every `image$state$field` read is preceded by a guard on the parent.
- [ ] No `style=` attribute sets a hex `background-color` without a `color:`. Pale
      panel fills are translucent `rgba()` + `color: inherit`; saturated chips keep
      their fill but declare an explicit foreground.
- [ ] Only the five structural HTML entities appear. Everything else is a `\uXXXX` escape — never braced `\u{}` inside `.()`, which the catalog extractor cannot read (`check_i18n_braced_escape` **FAIL**).
- [ ] `setVisible(FALSE)` never signals failure; nothing is written to a hidden element;
      no `.init()`-hides / `.run()`-restores pair (use the declarative `visible:`).
- [ ] Table rows that depend only on options, data shape or factor levels are created in `.init()` and
      filled with `setRow()` in `.run()`.
- [ ] `warning()` is reserved for internal diagnostics; anything the user would notice
      goes to a notice element.
- [ ] Every `.()` wraps a complete sentence with `{}` placeholders — no `paste()`/`paste0()`
      splices, no single-word `ifelse(..., .("word"), ...)` (`check_i18n_splices`), no indirect
      nesting of one `.()` variable inside another `.()` template (verify with a `«…»`
      pseudo-translator), no leading/trailing space or escaped `\n`/`\t` inside double- or
      single-quoted `.()` (`check_i18n_padding` **FAIL**), no `.("...")` examples inside R `#`
      comments (`jamovi-compiler` extracts them), and no bare English severity prefixes
      (`"ERROR: "`, `"WARNING: "`) in notice renderers (`check_notice_channels`).
      `jmvcore::reject()` messages are wrapped too — but never `.()` inside a file-level
      (non-R6) helper (#122).
- [ ] Every `Image` whose renderer reaches `self$data` — directly or through any `private$`
      helper (`.cleandata()`, `.getData()`, a model refit) — declares `requiresData: true`;
      an `Image` that draws only from `image$state` does not.
- [ ] `setState()` stores extracted drawing data — never a fitted model (`coxph`, `glm`,
      `survfit`, `cv.glmnet`), a finished `ggplot` object, or the cleaned dataset. Measure serialized
      bytes at realistic sample sizes and render round-tripped state on a fresh instance without
      `.run()`. For `requiresData: true`, follow the counting dataset source + `.createImage()`
      recipe in `vignettes/jamovi_plots_guide.md`; a private renderer call with injected data proves
      neither dataset reload nor native `.omv` reopen.
- [ ] No `tryCatch(error = )` wraps code that calls `jmvcore::reject()`, and no error
      handler deletes table rows. Wrap only the third-party call.
- [ ] Every package reached via `::` or `importFrom()` is in `Imports:` — `grDevices`,
      `grid`, `stats`, `utils` included. Read the shipping sibling's own `DESCRIPTION` for minimum
      API versions and inert `Remotes:` entries; cite that root and its commit or working-tree
      fingerprint with the result, rather than using umbrella metadata as sibling evidence (§10).
- [ ] Checkbox labels name the thing, not the action; individual control labels are
      sentence case in **both** `.u.yaml` `label:` and inherited `.a.yaml` `title:`
      (`check_control_sentencecase`); `CollapseBox` and `TargetLayoutBox` headings are Title Case;
      the `.u.yaml` panel title matches `.a.yaml`. Omit R package/theme names (`(ggpubr)`,
      `theme_minimal`; `ggstatsplot theme` exempt) and preserve accented eponyms (`Cramér's V`,
      written `Cram\u00e9r's V` in R; `check_label_notation`, §12).
- [ ] `List` titles are choices in words, not R argument values, and no entry is a divider line; no `Label`
      repeats the name of its only control (guide §12 round 13).
- [ ] Warnings are notices or table notes, never amber or red HTML panels (§13); counts and statistics are a
      Table, never an HTML list (§26); `zto` is only for values that stay between 0 and 1 (§21).
- [ ] Numeric summary values go to `type: number` / `type: integer` columns unformatted — never
      pushed through `format()`/`sprintf()`/`.fmtNum()` into `type: text` (`check_text_number_cells`
      **FAIL**, §6; write `""` — not `NA_real_` — to inapplicable cells in split typed tables so
      ProtoBuf does not render literal `NaN`, and also check indirect `list()` loops manually). No
      dual notice channels in one analysis (`check_notice_channels`, §13).
- [ ] No option, result, or `ui.<name>` in `.events.js` refers to a schema entry that is
      commented out or removed.
- [ ] **Do not add `type: Notice` to `.r.yaml`** — it is not in the compiler enum and
      `jmvtools::prepare()` fails on it. `type: Notification` compiles but breaks at runtime.
- [ ] **`minApp` in `jamovi/0000.yaml` is a 3-part semver string (`28.0.0`, never unquoted `28.0`)**
      and covers CRAN-snapshot floors (`ggforce >= 0.5.0` requires `minApp >= 28.0.0`) as well as
      any `type: File` option (`28.4.0`) or `type: Text` result (`28.11.0`); `python3 tools/release_gate.py`
      `check_min_app` **FAILs** otherwise. `minApp` is module-wide, so raising it is a release
      decision — ask first. Image `mode: vector` only on bounded-mark plots
      (forest, bar, flow diagram, nomogram), never scatter/QQ/jitter/large KM/heatmap. Setup
      and gating: [Installing Current jmvtools and jmvcore](../../vignettes/jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore),
      [Version Gating: minApp](../../vignettes/jamovi_module_patterns_guide.md#version-gating-minapp).

### Documentation & UX

**Visibility rule:** Natural‑language summaries and educational/explanatory outputs must render **only when** the corresponding UI options are enabled by the user (see the `.u.yaml` checkboxes below). Keep these sections hidden by default unless selected.

- Code comments and self-documentation
- User interface clarity
- Help text and explanatory content
- Accessibility considerations
- Natural‑language summary of results (plain, copy‑ready).
- Explanatory output panel: what the function does, when/how to use it, assumptions/caveats, and a short user guide.

### Performance & Scalability

- Computational complexity
- Memory efficiency
- Large dataset handling
- Optimization opportunities
- An `Image` with `mode: vector` only on bounded-mark plots (forest, bar, flow diagram, nomogram); a scatter, QQ, jitter/raincloud, large KM or big heatmap becomes a multi-MB SVG — keep the default raster

### Mathematical & Statistical Correctness

- Correctness of formulas, test statistics, and estimators (e.g., OR/HR/RR, AUC, ICC, kappa, RMST, DeLong, Fine–Gray).
- Appropriate choice of statistical methods for the intended design (paired vs independent, one‑sided vs two‑sided, parametric vs non‑parametric, survival vs binary, etc.).
- Proper handling of assumptions (normality, homoscedasticity, proportional hazards, independence, expected cell counts, etc.) and use of robust alternatives where needed.
- Correct construction and interpretation of confidence intervals, p‑values, and effect sizes (including direction and units).
- Treatment of ties, censoring, competing risks, and clustering when applicable.
- Handling of missing data (complete‑case vs imputation vs weighting) and clear communication of what is done.
- Alignment with reference implementations (e.g., base R, survival, pROC, irr, cmprsk, lme4, etc.) for the same inputs.
- Class-label/0–1/index encodings checked against exact confusion matrices; probabilities matched
  by class name, bounded and labelled by their meaning. Training/CV/OOB provenance and Brier versus
  accuracy verified independently. A class assertion or CV/training-closeness test is insufficient.
- Seed scope begins before feature selection/fold allocation; learned preprocessing stays inside
  training folds. Survival calculations respect start-stop data, subject identity, time origin and
  the stated standardisation/variance target. See the external learning guide, recipes 3–4.

### Clinical & Release Readiness

- Are defaults clinically sensible for pathologists and oncologists (e.g., common cut‑offs, scales, and summaries)?
- Are outputs interpretable and safe to use in pathology/oncology reports (no misleading labels, correct units, clear directions of effect)?
- Are misuse risks mitigated (e.g., chi‑square with low expected counts, overfitted models, too few events per variable) with strong warnings or errors?
- Are explanatory texts and help sufficient for clinicians without advanced statistics training?
- Has the function behavior been validated against reference analyses and edge cases (documented test set or verification script)?
- Is the function stable and predictable across a range of dataset sizes and realistic clinical scenarios?
- Based on the above, is the function **ready for clinical-facing use and public release**, or does it require further validation/refinement?

### Clinician‑Friendly (Pathologist/Oncologist) Additions

- Plain‑language labels and tooltips for each option (avoid jargon; show examples: e.g., “Select tumor grade (G1/G2/G3)”).
- In‑app micro‑explanations for statistics (what the test answers clinically, assumptions, effect size meaning, minimal sample heuristics).
- Glossary panel (AUC, OR, HR, RMST, FDR, ICC, kappa, DeLong, Fine–Gray, etc.) with 1–2 line clinical interpretations.
- Guided mode (wizard): “Pick your outcome → choose groups → check assumptions → run → interpret outputs.”
- Contextual warnings for misuse (e.g., “Paired test selected but groups are independent”).
- Example interpretations beneath each key result (e.g., “An OR of 2.1 means the odds are ~2× higher in group A”).
- One‑click report sentences (auto‑generated paragraphs with placeholders filled from results; copy to clipboard).
- Defaults tuned to common clinical scenarios; show ‘Recommended’ badges.
- Accessibility & readability: larger font option, color‑blind‑safe palettes, avoid red‑green only.
- **Internationalization (i18n)**: Turkish/English support for labels, messages, help text, and report templates.
  - All user-visible strings wrapped with `.()` in R code
  - NAMESPACE imports `importFrom(jmvcore, .)`
  - Translation catalogs (.po files) exist and are complete
  - Medical terminology follows Turkish pathology standards
  - No hardcoded English-only messages
  - Placeholders use `{name}` format for translator flexibility
  - Complete phrases (not fragmented strings)
  - Reference: `vignettes/jamovi_i18n_guide.md`

### Clinician‑Friendly UX & Explanations

| Area | Status | Notes |
|---|---:|---|
| Plain‑language labels/tooltips | ☐ | |
| Micro‑explanations per option | ☐ | |
| Glossary entries present | ☐ | |
| Guided flow (wizard) | ☐ | |
| Misuse warnings/guards | ☐ | |
| Example interpretations in outputs | ☐ | |
| Report sentence templates | ☐ | |
| Sensible defaults & presets | ☐ | |
| Accessibility (CB‑safe, font) | ☐ | |
| **i18n (TR/EN) coverage** | ☐ | **See detailed checklist below** |
| Natural‑language summary in output | ☐ | |
| About/How‑to section present | ☐ | |
| Caveats & assumptions panel | ☐ | |
| Guidance links/examples | ☐ | |

### Internationalization (i18n) Detailed Checklist

**Reference:** See `vignettes/jamovi_i18n_guide.md` for comprehensive patterns and best practices.

| Area | Status | Notes |
|---|---:|---|
| **Setup** | | |
| NAMESPACE imports `importFrom(jmvcore, .)` | ☐ | Required for `.()` function |
| Translation catalogs exist (en.po, tr.po) | ☐ | In `jamovi/i18n/` |
| catalog.pot template created | ☐ | For Weblate integration |
| **Backend (.b.R files)** | | |
| Error messages wrapped with `.()` | ☐ | `stop(.("message"))` |
| Warning messages wrapped with `.()` | ☐ | `warning(.("message"))` |
| Table notes/labels wrapped with `.()` | ☐ | `table$setNote('key', .("text"))` |
| Dynamic messages use placeholders | ☐ | `.("Found {n} errors")` + `jmvcore::format()` |
| Complete phrases (not fragments) | ☐ | No string concatenation |
| No leading/trailing spaces | ☐ | `.("Message")` not `.(" Message ")` |
| Conditional text uses alternatives | ☐ | Not `.("Std ") + .("Residuals")` |
| Utility functions pass `self` | ☐ | `.()` needs `self` context |
| **YAML files (.a, .r, .u)** | | |
| User-facing strings in YAML | ☐ | Auto-extracted (no `.()` needed) |
| Column titles translatable | ☐ | `title` fields in .r.yaml |
| Option labels translatable | ☐ | `label` fields in .a.yaml |
| UI section labels translatable | ☐ | `label` fields in .u.yaml |
| **Content Quality** | | |
| Medical terms use TR standards | ☐ | Güven Aralığı, Tehlike Oranı, etc. |
| Statistical terms consistent | ☐ | Same term throughout module |
| Clinical terminology correct | ☐ | Matches Turkish pathology texts |
| Abbreviations introduced properly | ☐ | "Güven Aralığı (GA)" then "GA" |
| **Translation Files** | | |
| tr.po translations complete | ☐ | No empty `msgstr` |
| en.po up to date | ☐ | Reflects current code |
| Placeholders match in msgid/msgstr | ☐ | `{n}` in both |
| No fuzzy entries | ☐ | Review `#, fuzzy` markers |
| Reworded strings kept their Turkish | ☐ | Compare with `python3 tools/i18n_carry_translations.py <module> --base <before-rewording>`. Resolve CARRY and obsolete duplicates. Inspect REVIEW for each changed branch. |
| Translated results | ☐ | Run both sides of changed conditions with the sibling's `tr.json` and check the displayed sentences, labels and values. A matching catalog can contain empty translations. See the [worked example](../../vignettes/jamovi_i18n_guide.md#checking-translated-output-in-the-sibling). |
| UTF-8 encoding | ☐ | Turkish characters display |
| **Testing** | | |
| Tested with Turkish language | ☐ | Change jamovi language setting |
| Translations display correctly | ☐ | No � characters |
| Placeholders fill correctly | ☐ | {n} replaced with values |
| Medical terms appropriate | ☐ | For Turkish pathologists |

## Review Response Format

### CODE REVIEW: `$ARGUMENTS`

**Overall Quality**: 1–5 (stars)  

**Maintainability**: HIGH/MEDIUM/LOW  

**Performance**: EXCELLENT/GOOD/NEEDS_WORK  

**User Experience**: EXCELLENT/GOOD/NEEDS_WORK  

**Mathematical/Statistical Correctness**: CORRECT / MINOR_ISSUES / MAJOR_ISSUES  

**Clinical & Release Readiness**: READY / NEEDS_VALIDATION / NOT_READY  

**CRAN Compliance (scoped hygiene greps)**: CLEAN / MINOR / BLOCKERS  — count only *real* findings; list false positives separately. Package-wide `checktor` is out of scope for a single-function review.  

**Static Analysis (lintr)**: CLEAN / MINOR / REAL_BUGS  — count only linters that fire inside R6 (`seq_linter`, `equals_na_linter`, `sprintf_linter`, `unreachable_code_linter`, `duplicate_argument_linter`, `missing_argument_linter`, `T_and_F_symbol_linter`); note that `object_usage`/`vector_logic` are blind in `.b.R` and were checked manually  

#### STRENGTHS

1. [Specific positive findings with code references]
2. [Well-implemented patterns]
3. [Good practices observed]

#### CRITICAL ISSUES

1. [Mathematical/statistical correctness problems (wrong formulas, tests, CI/p‑value calculations) with file:line references]
2. [Clinical safety or misuse risks (e.g., misleading defaults, lack of guards for low n/events, incorrect labels/units)]
3. [Performance bottlenecks and major design flaws impacting reliability or maintainability]

#### CODE-HYGIENE FINDINGS (scoped CRAN checks)

**Real issues (fix, with `file:line`):**

1. [pattern + location + one-line remedy, e.g. `set.seed waterfall.b.R:2432 -> add user 'seed' option`]

**False positives (leave; state why):**

1. [pattern + location + reason, e.g. `<<- psychopdaROC.b.R:2791 -> writes the method frame, not .GlobalEnv`]

**Out of scope:** package-wide `checktor` categories (`description_issues`, `news_file`,
`readme_relative_links`, `cran_comments_file`, `package_size`, `urls`, `missing_examples`) —
none is attributable to a single function; raise them in a package-level CRAN pass instead.

#### LINTR FINDINGS (static analysis)

**Real bugs (fix, with `file:line`):**

1. [linter + location + one-line remedy, e.g. `seq_linter agreement.b.R:574 → 1:min(nrow, ncol) → seq_len(min(...))`; `equals_na_linter x.b.R:120 → == NA → is.na()`]

**Manual-only — lintr is blind inside R6, so state whether you checked by hand:**

1. Undefined / unused locals — `object_usage_linter` does **not** fire in `.b.R`; report the result of a manual scan (or an extract-to-standalone-function lint).
2. `&` / `|` in scalar `if()` / `while()` — `vector_logic_linter` does **not** fire in `.b.R`; report whether any need `&&` / `||` (and confirm the vectorized `&`/`|` in `ifelse`/`[`/`filter` were left unchanged).

**Style (suppressed via `.lintr`; non-blocking):** `return_linter`, `pipe_consistency_linter`, `line_length`, `object_name`, `indentation`, `trailing_whitespace`, `commented_code`.

#### IMPROVEMENT OPPORTUNITIES

1. [Code quality improvements with examples]
2. [Refactoring suggestions]
3. [Performance optimizations]

#### ENHANCEMENT SUGGESTIONS

1. [Feature improvements]
2. [User experience enhancements]
3. [Future-proofing recommendations]

#### **Clinician‑Friendly Improvements:**

- Provide **Example interpretation** blocks under tables/plots.
- Add **guided mode** that enforces a recommended sequence (variables → assumptions → run → interpret).
- Include **copy‑ready report sentences** with placeholders auto‑filled from results.
- Add **misuse detection** (e.g., warn if expected counts < 5 for chi‑square; suggest Fisher’s exact).
- Offer **clinical presets** (e.g., “2×2 diagnostic test,” “KM survival with median & 95% CI,” “ROC with DeLong CI”).
- Provide **TR/EN translations** and ensure medical terminology is consistent.
- Use **color‑blind‑safe** default palettes and increase table readability (thousands separators, units).

**Natural‑language summaries & Explanatory Outputs:**

- Add a top‑level **Summary** box with a plain‑language paragraph that names the test/model, the comparison, key effect (with CI) and p‑value, and one clinical interpretation sentence.
- Add an **About this analysis** panel that briefly explains what the function does, when to use it, inputs required, and typical outputs (with links to docs).
- Add a **Caveats & assumptions** panel that lists assumptions, data requirements (e.g., expected counts, proportional hazards), and common pitfalls; surface contextual warnings if violated.
- Provide a **How to use** checklist (variables → options → run → interpret), and, if possible, a mini example with mock numbers.
- In a module with `minApp: 28.11.0`, the Summary box and report sentences can be `type: Text` results (markdown); panels that need headings or tables stay Html. See [`Text`](../../vignettes/jamovi_r_yaml_guide.md#text-jamovi-283).

#### SPECIFIC RECOMMENDATIONS

**Architecture:**

```r
# Suggested refactoring
```

**Mathematical/Statistical:**

```r
# Corrections to formulas, test choices, CI/p-value computation, or assumptions handling
```

**Clinical & Release Readiness:**

- [What must change before clinicians/pathologists can safely rely on this function]
- [What validation (comparisons, simulations, unit tests) is still required]
- [A clear recommendation: READY / NEEDS_VALIDATION / NOT_READY, with justification]

#### ACTION ITEMS

- [ ] [Specific actionable item]
- [ ] [Another specific item]
- [ ] Add plain‑language tooltips.
- [ ] Insert example‑interpretation blocks for key outputs.
- [ ] Implement misuse guards (e.g., switch to Fisher’s exact when expected counts < 5).
- [ ] Add natural‑language **Summary** box with copy‑ready text.
- [ ] Add **About this analysis** panel (what/when/how/outputs).
- [ ] Add **Caveats & assumptions** panel with contextual warnings.
- [ ] Run the scoped hygiene greps and resolve real findings (seeds → options, `<<-` in a tryCatch body, missing `\value`, `library()` in package source, unrestored `par()`, `::` packages absent from Imports, raw non-ASCII); note false positives.
- [ ] Re-run the greps + `prepare()`/`document()` and drive the analysis on bundled data to confirm no functionality is lost.
- [ ] Run scoped `lintr` and fix real findings (`seq_linter` `1:ncol`/`1:nrow`/`1:min` → `seq_len`/`seq_along`; `== NA` → `is.na`; `sprintf` format/arg mismatches; unreachable code after `return()`).
- [ ] Manually check what `lintr` cannot see inside `.b.R` (undefined/unused vars, `&`/`|` in scalar `if()`), since `object_usage_linter`/`vector_logic_linter` are blind inside `R6::R6Class`.
- [ ] [Enhancement opportunity]
- [ ] [Code quality improvement]

**Performance:**

```r
# Optimization examples
```

**Error Handling:**

```r
# Better error handling patterns
```

**User Experience:**

```yaml
# Panels controlled by checkboxes; render only when enabled.
children:
  - type: ComboBox
    name: test
    label: "Group comparison test"
    options:
      - label: "t‑test (means)"
        value: ttest
      - label: "Mann–Whitney U (medians)"
        value: wilcox
      - label: "Welch t‑test (unequal variances)"
        value: welch
  - type: CheckBox
    name: assume_equal_var
    label: "Assume equal variances"


  - type: CollapseBox
    label: Output Options
    collapsed: true
    children:
      - type: Label
        label: Analysis Output
        fitToGrid: true
        children:
          # When unchecked, Summary/Explanations sections must not be rendered.
          - type: CheckBox
            name: showSummary
            label: "Show Summary (natural‑language)"
          - type: CheckBox
            name: showExplanations
            label: "Show Explanations (educational notes)"
```

The example below uses Html, which works at any `minApp`. With `minApp: 28.3.0`, `report` and `summary`
can be `type: Text`; `setContent()` then reads the string as markdown, so escape a literal `*` (`"\\*"`) and
markdown-escape `g1`/`g2` ([`.mdEscape`](../../vignettes/jamovi_b_R_guide.md#text-content-population-jamovi-283)).

```yaml
# .r.yaml (report sentences)
items:
  - name: report
    type: Html
    title: "Report sentence"
  - name: summary
    type: Html
    title: "Summary (natural‑language)"
    visible: false
  - name: explanations
    type: Html
    title: "Explanations"
    visible: false
```

```r
# .b.R (auto‑generated interpretation)
# Auto-generated interpretation sentence (always safe to compute; display controlled by UI)
interp <- sprintf(
  "The %s between %s and %s was %s (%.2f, 95%% CI %.2f–%.2f), p = %.3f.",
  if (test == "ttest") "difference in means" else "difference in distributions",
  g1, g2, stat_name, stat_value, ci_low, ci_high, pval
)
self$results$report$setContent(interp)

# Natural-language summary. Visibility is declared in the .r.yaml (`visible: (showSummary)`), never set from the code
if (isTRUE(self$options$showSummary)) {
  summary_text <- sprintf(
    "We compared %s vs %s using %s. The key effect was %s (95%% CI %.2f–%.2f), p = %.3f. Clinically, this suggests %s.",
    g1, g2, stat_name, stat_value, ci_low, ci_high, pval, clinical_hint
  )
  self$results$summary$setContent(summary_text)
}

# Explanations (educational notes): `visible: (showExplanations)` in the .r.yaml
if (isTRUE(self$options$showExplanations)) {
  expl <- paste0(
    "&lt;b&gt;What does this test answer?&lt;/b&gt; ", test_expl, "&lt;br/&gt;",
    "&lt;b&gt;Assumptions:&lt;/b&gt; ", assumptions_text, "&lt;br/&gt;",
    "&lt;b&gt;Effect size meaning:&lt;/b&gt; ", effect_expl
  )
  self$results$explanations$setContent(expl)
}
```

---

## Related Commands

- `/check-function` -- Validate and auto-fix function issues with preset profiles
- `/fix-function` -- Apply targeted fixes for specific issues
- `/document-function` -- Generate comprehensive documentation suite
