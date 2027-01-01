# The jamovi Library Review Guide

**What the jamovi library reviewer actually checks — and how to pass first time.**

This guide is distilled from the real audit reports issued by the jamovi library
reviewer against this project's submodules, with external learning sources identified separately:

| Report | Module | Date |
|---|---|---|
| `jamovi-library-audit/2026-07-13 <Module>.md` (×5) | all five modules (round 1) | 2026-07-13 |
| `jamovi-library-audit/2026-08-17 ClinicoPathDescriptives.md` | ClinicoPathDescriptives | 2026-08-17 |
| `jamovi-library-audit/2026-08-17 jsurvival.md` | jsurvival | 2026-08-17 |
| `jamovi-library-audit/2026-08-17 meddecide.md` | meddecide | 2026-08-17 |
| `jamovi-library-audit/2026-08-18 OncoPath.md` | OncoPath | 2026-08-18 |
| `jamovi-library-audit/2026-08-18 jjstatsplot.md` | jjstatsplot | 2026-08-18 |
| `jamovi-library-audit/2026-09-15 jsurvival.md` | jsurvival (round 3) | 2026-09-15 |
| `jamovi-library-audit/2026-09-16 <Module>.md` (×4) | OncoPath, ClinicoPathDescriptives, jjstatsplot, meddecide (round 4) | 2026-09-16 |
| `jamovi-library-audit/2026-09-22 OncoPath.md` | OncoPath (round 5) | 2026-09-22 |
| `jamovi-library-audit/2026-10-23 jamovi library OncoPath 1.1.2 is on its way.md` | OncoPath (round 7; the report arrives in the library's "on its way" email for a release it is already publishing) | 2026-10-23 |
| `jamovi-library-audit/2026-10-23 jamovi library meddecide 1-1-2 is on its way.md` | meddecide (round 8; the first round to inspect the options panels and results, 20 findings on a build the gate called clean) | 2026-10-23 |
| `jamovi-library-audit/2026-11-20 jsurvival.md` | jsurvival 1.1.5 (round 9; "on its way" email, six findings, one HIGH on a build whose gate read 0 for that class) | 2026-11-20 |
| `jamovi-library-audit/2026-12-05 jjstatsplot.md` | jjstatsplot 1.1.9 (round 10; "on its way" email on `cfe895f`, eight findings: 1 HIGH, 1 MEDIUM, 6 LOW; report dated 2026-12-03) | 2026-12-03 / 2026-12-05 |
| `jamovi-library-audit/2026-12-29 meddecide.md` | meddecide 1.2.2 (round 11; "on its way" email on `c7e89a6`, fifteen findings: 1 HIGH, 3 MEDIUM, 10 LOW, 1 INFO, on a build the gate read as 0 blocking; report dated 2026-12-27) | 2026-12-27 / 2026-12-29 |
| `jamovi-library-audit/2026-12-29 OncoPath.md` | OncoPath 1.2.2 (round 12; "on its way" email on `16aa9b7`, twelve findings: 2 MEDIUM, 10 LOW, most of them about the new `pathagreement`; the gate read 0 blocking; report dated 2026-12-27) | 2026-12-27 / 2026-12-29 |
| `jamovi-library-audit/2026-12-29 jjstatsplot.md` | jjstatsplot 1.2.2 (round 13; audited at `8eda266`, ten findings: 5 MEDIUM, 4 LOW, 1 INFO; **the update was rejected**) | 2026-12-29 |
| `jamovi-library-audit/2026-12-29 ClinicoPathDescriptives.md` | ClinicoPathDescriptives 1.2.2 (round 14; eleven findings, one HIGH; **the update was rejected**) | 2026-12-29 |
| `jamovi-library-audit/2027-01-01 jsurvival.md` | jsurvival 1.2.2 (round 15; ten findings: 1 HIGH, 4 MEDIUM, 5 LOW; two of them were already fixed in 1.2.3) | 2027-01-01 |
| User-supplied `2026-10-03 jYS.md` and `MODIFICATIONS_REPORT_EN.md` | external jYS 1.1.5; audit plus remediation account, not our closure evidence | 2026-10-03 / 2026-10-10 |

Every rule below is something the reviewer *actually raised*, on real files, with
severity attached. Nothing here is speculative. The only exception is the few items
marked **anticipatory**: they cover the jamovi 28.3 features (File option, Text result,
Image `mode: vector`), come from the release and dev.jamovi.org, and have not been
raised by the reviewer yet. [Section 30](#30-the-official-process-requirements-submission-updates)
is jamovi's own published submission and update process, not reviewer findings.
The external jYS pair is reconciled in [section 31](#31-learning-from-external-audits):
reported remedies and test counts remain attributed until independently verified.

---

## Table of Contents

1. [The pre-submission checklist](#1-the-pre-submission-checklist)
2. [Findings that recur across every module](#2-findings-that-recur-across-every-module)
3. [Rule: render functions must NULL-guard `image$state`](#3-rule-render-functions-must-null-guard-imagestate)
4. [Rule: HTML output must be theme-safe](#4-rule-html-output-must-be-theme-safe)
5. [Rule: `setVisible(FALSE)` is not an error mechanism](#5-rule-setvisiblefalse-is-not-an-error-mechanism)
6. [Rule: row structure that isn't result-dependent belongs in `.init()`](#6-rule-row-structure-that-isnt-result-dependent-belongs-in-init)
7. [Rule: no named HTML entities except the structural five](#7-rule-no-named-html-entities-except-the-structural-five)
8. [Rule: `warning()` is invisible to jamovi users](#8-rule-warning-is-invisible-to-jamovi-users)
9. [Rule: translatable strings are whole sentences](#9-rule-translatable-strings-are-whole-sentences)
10. [Rule: every package used must be declared — including base packages](#10-rule-every-package-used-must-be-declared--including-base-packages)
11. [Rule: dead code must not reference a schema that no longer exists](#11-rule-dead-code-must-not-reference-a-schema-that-no-longer-exists)
12. [Rule: UI label conventions](#12-rule-ui-label-conventions)
13. [Notices: the native element, and the `insert()` trap](#13-notices-the-native-element-and-the-insert-trap)
14. [Encoding review findings as tests](#14-encoding-review-findings-as-tests)
15. [Rule: `requiresData` is a contract with `self$data` at render time](#15-rule-requiresdata-is-a-contract-with-selfdata-at-render-time)
16. [Rule: never wrap `jmvcore::reject()` in a catch-all `tryCatch`](#16-rule-never-wrap-jmvcorereject-in-a-catch-all-trycatch)
17. [Rule: image state holds drawing data, not models or datasets](#17-rule-image-state-holds-drawing-data-not-models-or-datasets)
18. [Why round 3 still found things: how rules decay](#18-why-round-3-still-found-things-how-rules-decay)
19. [Rule: a bare symbol must be importable from the submodule's own namespace](#19-rule-a-bare-symbol-must-be-importable-from-the-submodules-own-namespace)
20. [Rule: a displayed statistic is computed, never defaulted](#20-rule-a-displayed-statistic-is-computed-never-defaulted)
21. [Rule: column `format:` tokens are comma-separated and exact](#21-rule-column-format-tokens-are-comma-separated-and-exact)
22. [Rule: a user's column name is not a regular expression](#22-rule-a-users-column-name-is-not-a-regular-expression)
23. [Rule: plot colours come from jamovi's palette](#23-rule-plot-colours-come-from-jamovis-palette)
24. [Where the debt actually lives: promotion, not release](#24-where-the-debt-actually-lives-promotion-not-release)
25. [Rule: an unconfigured analysis is not an error](#25-rule-an-unconfigured-analysis-is-not-an-error)
26. [Rule: tabular data belongs in a `Table` result](#26-rule-tabular-data-belongs-in-a-table-result)
27. [Rule: the module's own prose must agree with itself](#27-rule-the-modules-own-prose-must-agree-with-itself)
28. [Rule: seeding the RNG must not outlive the function that did it](#28-rule-seeding-the-rng-must-not-outlive-the-function-that-did-it)
29. [Rule: nothing may be derived from which analyses a module holds today](#29-rule-nothing-may-be-derived-from-which-analyses-a-module-holds-today)
30. [The official process: requirements, submission, updates](#30-the-official-process-requirements-submission-updates)
31. [Learning from external audits](#31-learning-from-external-audits)
32. [Rule: an estimate, its interval and its p-value are columns](#32-rule-an-estimate-its-interval-and-its-p-value-are-columns)

---

## 1. The pre-submission checklist

Run these before asking for a library review. Each one maps to a finding that was
actually raised, except item 10 (anticipatory).

```bash
# 1. Render functions that read image$state without a NULL guard        [MEDIUM]
python3 tools/check_state_guards.py

# 2. Opaque light-theme backgrounds in HTML output                      [MEDIUM]
python3 tools/theme_safe_html.py            # dry run; must report 0

# 3. Named HTML entities other than &lt; &gt; &amp; &quot; &apos;       [MEDIUM]
grep -oh "&[a-zA-Z][a-zA-Z0-9]\{1,12\};" R/*.R | sort -u

# 4. setVisible(FALSE) used to signal failure rather than option state   [MEDIUM]
grep -n "setVisible(FALSE)" R/*.b.R      # each hit must be option-driven

# 5. addRow() in .run() against a fixed / option-determined row set      [MEDIUM]
#    the bare grep is 620 hits umbrella-wide and so is never read: most are one
#    extra conditional row on top of an .init() skeleton, which does not blink.
#    release_gate.py check_init_row_structure (item 9) asks the table-level
#    question instead; check_option_rows_in_run asks what the loop runs over.
python3 tools/release_gate.py --root ../<Module> | grep -E "fixed rows built|per-variable rows"

# 6. Bare warning() reaching a user-relevant condition                   [MEDIUM]
grep -n "^\s*warning(" R/*.b.R

# 7. Spliced .() fragments                                              [LOW]
grep -nE '\.\("[^"]*"\)\s*,\s*[a-zA-Z_]|paste0\(\s*\.\(' R/*.b.R
grep -nE '\.\(\s*"[[:space:],;:.]' R/*.b.R            # leading space/punctuation inside .()
grep -nE '\.\(\s*"[^"]*[[:space:]]"\s*[,)]' R/*.b.R   # trailing space inside .()
# (the old pattern '\.\(" |\ "\)' matched every `collapse = ", "` - 200 hits on
#  jsurvival, burying the 14 real sites the 2026-09-15 audit then found)

# 8. Undeclared packages and unimportable bare symbols (`%>%`)          [LOW..CRITICAL]
#    --vanilla: ~/.Rprofile attaches magrittr outside the umbrella and hides the break
Rscript --vanilla -e 'testthat::test_file("tests/testthat/test-zzz-dependency-declaration.R")'
Rscript --vanilla tools/submodule_smoke.R ../<Module>   # installed namespace of a submodule (section 19)

# 9. requiresData contract, CollapseBox Title Case, .() padding, refs,
#    clearWith, renderFun, entities, versions, NEWS.md heading,
#    catalog scope, " [..]" and \u{} inside .(), translated sprintf
#    specifiers, notice title colours, sentinel $insert() index,
#    description block scalars, bug-report URL, dataset descriptions,
#    heavy setState payloads (key or value side, section 17),
#    text-number cells (FAIL), minApp 3-part semver & dep floors (FAIL),
#    notice channels, menuIcons, i18n splices, control sentence case,
#    notice channels, menuIcons, i18n splices, control sentence case,
#    counts joined into one cell, percentages as text, column names typed
#    into a String, one state for several plots, "Step N:" labels (FAIL),
#    dp:/sf: tokens, "%" titles, twin titles, reviews tracked in docs/,
#    and label notation / package names / eponyms                     [CRITICAL..LOW]
# In the umbrella omit --root so the gate distinguishes parked analyses from shipped ones.
python3 tools/release_gate.py      # FAIL lines block; read every WARN for shipped analyses
python3 tools/release_gate.py --root ../<Module>   # the same checks on the tree the reviewer reads

# 10. minApp format, CRAN-snapshot floors, and jamovi 28.3 features
grep -n '^minApp' jamovi/0000.yaml          # must be 3-part semver (e.g. 28.0.0; unquoted 28.0 parses as YAML float and crashes jamovi-compiler)
grep -nE 'type: (File|Text) *$|mode: vector' jamovi/*.a.yaml jamovi/*.r.yaml
#    a `type: Text` table COLUMN is not a Text result (false hit); release_gate.py
#    check_min_app (run in item 9) skips columns, FAILs non-3-part minApp (e.g. float 28.0),
#    FAILs shipped modules declaring ggforce >= 0.5.0 under minApp < 28.0.0 (jamovi 2.7 ships 0.4.2),
#    FAILs File/Text under minApp < 28.3.0 (should be 28.4.0 for File, 28.11.0 for Text),
#    and WARNs on mode: vector

# 11. An ERROR the user sees before they have configured anything      [MEDIUM]
#     each hit must be INFO (partial selection) or silent (nothing selected)
grep -nE '\.addNotice\(\s*["\x27]ERROR' R/*.b.R      # then trace each guard (section 25)
grep -nB3 'return\(NULL\)' R/*.b.R | grep -i 'ERROR'  # fatal via banner - use jmvcore::reject()

# 12. Everything still compiles
Rscript -e 'Sys.unsetenv("ELECTRON_RUN_AS_NODE"); jmvtools::prepare(".")'
```

Plus the cheap metadata gates the reviewer checks first:

- `Version:` is past `1.0` and **identical** in `DESCRIPTION`, `jamovi/0000.yaml`,
  every `.a.yaml`, and `CITATION.cff`.
- `License: GPL (>= 2)` (OSI-approved) and a review of license choices in the newest
  `build/R*/`. The library excludes AGPL-3 and accepts OSL-3.0 as a license option.
  [Section 30](#30-the-official-process-requirements-submission-updates)
- Every key in `jamovi/00refs.yaml` is cited **and** every cited key resolves,
  with exact casing. Every entry has `title`, `author`, `year`, `url`. Check this in the
  **generated submodule**, not only the umbrella: the umbrella keeps every entry on
  purpose, and `_updateModules.R` trims each submodule's copy to the keys it cites.
  `tools/release_gate.py` `check_refs` **FAIL**s on missing/empty `author`, `year`, `title`,
  or `url` (missing `url` promoted to FAIL on 2026-12-06 after `dichotomizing` and
  `AltmanRoyston2006`; `bulmer1979` still regressed into `ClinicoPathDescriptives` `6fc77a2`
  on 2026-12-16 and was fixed in `1a27eb2`). Since 2026-12-17 it reads both
  `refs: key` and `refs:` lists. Previously a dangling scalar key passed.
  The count covers only YAML uses. Check R callers before treating a difference as an unused entry
  (`meddecide` `bba8a19` has 141 definitions and 140 YAML citations because `decision.b.R`
  passes `Schuetz2012` in `refs =`). The gate also **FAIL**s on an unquoted number in `type`,
  `author`, `title`, `publisher`, `url` or `pages`. For example, jmvcore cannot serialize `pages: 355`
  into a string field, so the analysis can show nothing in jamovi.
- Every `Remotes:` entry in the **sibling's** `DESCRIPTION` belongs to a declared dependency
  (`Imports`/`Suggests`/`Depends`) and is pinned to a full commit SHA (`check_dead_remotes` WARN);
  pin a minimum version in `Imports:` whenever code relies on a version-specific API
  (`ggstatsplot (>= 1.0.0)`, [section 10](#10-rule-every-package-used-must-be-declared--including-base-packages)).
- No dots in `.a.yaml` option names (`check_dotted_options` FAIL for shipped analyses;
  [section 12](#12-rule-ui-label-conventions)).
- Every `clearWith` entry resolves to a real option name.
- Trace **all dependencies** of each cached result, including seed, reference/event level,
  preprocessing and nested image/Output dependencies. `check_clearwith` validates names only;
  compare an existing A → B analysis with a fresh B analysis to detect stale results (§31).
- Saved outputs preserve original spreadsheet row IDs through filtering, missingness and sorting:
  `setRowNums()` and `setValues()` use the same prediction frame and order (§31).
- Numerical tests assert the displayed value against an independent oracle, including class
  coding, metric definition and training/CV/OOB population; an object-class test is insufficient.
- Every `renderFun:` resolves to a real `function(image, ...)` method.
- No committed build artifacts (`*.tar.gz`, `*.jmo`, anything under `build/` or `dist/`),
  and `.gitignore` covers `build/`, `dist/` and `*.jmo` (an official requirement).
- `compilerMode: tame` on every `.u.yaml`.
- *(anticipatory)* A `type: File` option or `type: Text` result needs `minApp: 28.4.0` (File) / `28.11.0` (Text) in
  `jamovi/0000.yaml`. `minApp` is module-wide, so raising it locks every jamovi 28.2-or-older
  user out of the whole module: a deliberate release decision, never a side effect. Setup,
  gating and testing: [jamovi 28.3 Features](jamovi_module_patterns_guide.md#jamovi-283-features-file-text-vector-images)
  and [Installing Current jmvtools and jmvcore](jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore).
- `NEWS.md` has a heading the **release workflow** can match, for any version it would actually
  publish. `.github/workflows/release.yaml` extracts the release body with
  `(^|[^0-9.])<version>([^0-9.]|$)` and falls back to the placeholder `Release <v>.` on a miss;
  a four-component version publishes nothing at all, and a three-component one with a multi-digit
  last part is a pre-release. `_updateModules.R` rewrites `Version:` in `DESCRIPTION`,
  `CITATION.cff`, `0000.yaml` and every `.a.yaml` on every regeneration and never touches
  `NEWS.md`. **Write the heading before the version bump** - the workflow skips a version whose
  tag exists, so a release cannot be re-cut (2026-09-16 and 2026-09-22 OncoPath; 14 of the 16
  workflow-era releases shipped with the placeholder). The release *body* can still be corrected
  afterwards with `gh release edit v<version> --notes-file <file>`; only the tag is fixed. Round 7
  (2026-10-23): `check_news` warned, the tag went out anyway, and three of the five October
  releases (OncoPath 1.1.2, meddecide 1.1.2, jsurvival 1.1.1) were published as *Latest* with the
  placeholder. The release workflow runs on push and does not read the gate, so run
  `release_gate.py --root <sibling>` and write the heading **before** the version bump. Since
  2026-12-30 the updater refuses to plan a three-component version whose heading is missing
  (`_updateModules_plan.R`), because a warning did not stop OncoPath 1.2.1 and 1.2.2 either. The **newest** heading must also be three-component (`check_news` WARNs on a
  four-component one; older four-component headings are history and are not judged).
- The module's own test suite is green at the commit you tag, and nothing under
  `tests/testthat/_problems/` or `testthat-problems.rds` is tracked. testthat writes both only
  when tests fail, so a committed copy is proof the release shipped a red suite (2026-10-23
  OncoPath: three failing tests). No personal config either: `.claude/settings.local.json` holds
  a local absolute path, and it was tracked in all five siblings. A `.gitignore` entry does not
  untrack a file; `git rm --cached` does. `check_artifacts` FAILs on all three (since 2026-10-24,
  when all six repositories were cleaned). The same goes for internal reviews under `docs/audit/`:
  `docs/` is the published website, and one old review with a local path was still tracked
  in OncoPath after the folder had been ignored (2026-12-29 [LOW]; `check_artifacts` WARN).
- User-visible text: notice titles in sentence case, one spelling convention, one name per
  concept, and no pointer to an analysis that has not shipped
  ([section 12](#12-rule-ui-label-conventions), [section 27](#27-rule-the-modules-own-prose-must-agree-with-itself)).
- Every panel puts variables first and every other group in a **top-level** `CollapseBox`
  ([section 12](#12-rule-ui-label-conventions)).
- Every variable role in that first `VariableSupplier` (greyed with `enable:`, never inside a
  CollapseBox); a level is a `Level`, a fixed set of numbers is `Number` options, and a preset
  shows its values in the controls it overrides ([section 12](#12-rule-ui-label-conventions)).
- Nothing hidden or blanked on the way to `reject()`; one report per error; a failed optional
  sub-analysis is a WARNING notice ([section 5](#5-rule-setvisiblefalse-is-not-an-error-mechanism),
  [section 13](#13-notices-the-native-element-and-the-insert-trap)).
- Every list item is a choice in words, no list holds a divider line, a `Label` never repeats the control
  under it, and a shared option has one title in every analysis ([section 12](#12-rule-ui-label-conventions),
  round 13).
- A warning is a notice or a table note, never an amber or red box
  ([section 13](#13-notices-the-native-element-and-the-insert-trap)); a figure per group is a Table, never
  a bullet list ([section 26](#26-rule-tabular-data-belongs-in-a-table-result)); one row per group is laid
  out in `.init()` ([section 6](#6-rule-row-structure-that-isnt-result-dependent-belongs-in-init)).
- Data in a `Table`, numbers in `number` columns, headings as `Group` titles, help only in the
  empty state, and `ggtheme` rather than a module theme option (sections 6, 11, 23, 25, 26).
  Every one of these is a `release_gate.py` WARN since round 8 (2026-10-24): read them for the
  shipped analyses before the version bump.
- Every estimate, confidence limit and p-value has its own `number` column, every table declares its columns, and
  no panel lists the main numbers as text lines
  ([section 32](#32-rule-an-estimate-its-interval-and-its-p-value-are-columns)).
- No `library-audit` tag in `README.md`, `DESCRIPTION` or `NEWS.md`, and no test that requires one
  ([section 14](#14-encoding-review-findings-as-tests)).
- `description: main:` is one `>` folded paragraph with no blank line, in every `.a.yaml`
  ([section 27](#27-rule-the-modules-own-prose-must-agree-with-itself)).
- One bug-report URL across `DESCRIPTION`, `jamovi/0000.yaml`, `README.md` and `CITATION.cff`, and
  no two example datasets sharing a `description:`. Every `datasets:` entry has `name`, `path` and
  `description`, `name` is unique, and the file is a small, PII-free `.omv` or `.csv`
  ([section 30](#30-the-official-process-requirements-submission-updates)).
- No `$insert()` at a sentinel index ([section 13](#13-notices-the-native-element-and-the-insert-trap)).
- `jamovi/i18n` holds only this module's strings: the updater copies the umbrella catalog and
  `jmvtools::i18nUpdate()` trims it at build ([section 9](#9-rule-translatable-strings-are-whole-sentences)).
- No computed value in an HTML cell and no printed object in a result, **whatever the method is
  called**: a method named `...Guide` or `...Explanation` that fills `<td>` cells with values is
  data, and so is `setContent(paste(capture.output(print(x)), ...))`
  ([section 26](#26-rule-tabular-data-belongs-in-a-table-result), round 9).
- Every sentence a user reads is the argument of `.()`. `check_untranslated_prose` lists the
  functions that build English outside it
  ([section 9](#9-rule-translatable-strings-are-whole-sentences), round 9).
- One route per plot: what is drawn is in `image$state`, **or** the image has `requiresData: true`
  and the renderer reads the data. Not both, and not the dataset for one label
  ([section 17](#17-rule-image-state-holds-drawing-data-not-models-or-datasets), round 9).
- Rows that must be in state go only to the images that are switched on (`setState(NULL)` for the
  rest), cut to the columns that are drawn, with the measured size in a `# state-payload:` line.
- `jmvcore::reject()` gets its values after `code =`; a second positional argument is the code
  ([section 16](#16-rule-never-wrap-jmvcorereject-in-a-catch-all-trycatch)).
- If the module ships a ribbon icon (`jamovi/icon.svg`), declare it under `menuIcons:` in
  `jamovi/0000.yaml` keyed by exact `menuGroup`, and delete any duplicate `inst/jamovi/icon.svg`
  (`check_menu_icons`, [section 30](#30-the-official-process-requirements-submission-updates)).
- One notice presentation per module (prefer `jmvcore::Notice`), no analysis writing to two notice
  channels at once, and no bare English severity prefixes bypassing `.()`
  (`check_notice_channels`, [section 13](#13-notices-the-native-element-and-the-insert-trap)).
- Individual UI controls (`TextBox`, `ComboBox`, `CheckBox`) are sentence case even when they
  inherit `.a.yaml`'s `title:`; no R package or ggplot theme names (`(ggpubr)`, `theme_minimal`)
  in clinician-facing labels (`ggstatsplot` theme exempt); accented eponyms keep their diacritics
  (`Cramér's V`, written `Cram\u00e9r's V` in R) (`check_control_sentencecase`,
  `check_label_notation`, [section 12](#12-rule-ui-label-conventions)).
- No `paste()` or single-word `ifelse()` splicing of `.()` fragments (`check_i18n_splices`,
  [section 9](#9-rule-translatable-strings-are-whole-sentences)), and no R-formatted numbers pushed
  into `type: text` table cells (`check_text_number_cells` **FAIL** since 2026-12-05, 0 shipped
  across all five siblings; use `""` — not `NA_real_` — for inapplicable cells in split typed
  columns, [section 6](#6-rule-row-structure-that-isnt-result-dependent-belongs-in-init)).
- `minApp` in `jamovi/0000.yaml` is a 3-part semver string (e.g. `28.0.0`, never unquoted `28.0`
  which parses as a YAML float and crashes `jamovi-compiler/index.js:323`) and satisfies the
  target jamovi series' CRAN snapshot (`ggforce >= 0.5.0` requires `minApp >= 28.0.0`;
  `check_min_app` **FAIL**, [section 30](#30-the-official-process-requirements-submission-updates)).

---

## 2. Findings that recur across every module

Sorted by how many of the five audits raised them. **These are house-style
problems, not one-off bugs** — when one function does it, the whole module does.

| # | Finding | Modules hit | Severity |
|---|---|---|---|
| 1 | Render function reads `image$state` with no NULL guard | 3 of 5 | MEDIUM |
| 2 | `.run()` methods far past ~120 lines | 5 of 5 | LOW |
| 3 | Fixed-structure tables built with `addRow()` in `.run()` | 4 of 5; meddecide in **all three** of its rounds | MEDIUM→LOW |
| 4 | Spliced `.()` translation fragments | 5 of 5 | LOW |
| 5 | Named HTML entities that will render literally | 3 of 5 | MEDIUM |
| 6 | `setVisible(FALSE)` used to signal a failure | 3 of 5 | MEDIUM–HIGH |
| 7 | Packages used but not declared in `Imports:` | 2 of 5 | LOW–MEDIUM |
| 8 | HTML that ignores the dark theme (opaque pastels; fixed title hues on a tint) | 2 of 5 | MEDIUM–INFO |
| 9 | Bare `warning()` the user never sees | 1 of 5 | MEDIUM |
| 10 | Dead code referencing commented-out schema | 2 of 5 | MEDIUM |
| 11 | `requiresData: true` on renderers that draw from state only | 5 of 5 (rounds 3–4) | LOW |
| 12 | Translation catalogs inherited from the umbrella | 3 of 5 (round 4) | MEDIUM–LOW |
| 13 | `NEWS.md` behind the `DESCRIPTION` version | 3 of 5 (rounds 4–7); round 7: 3 of the 5 October releases published the placeholder | LOW–INFO |
| 14 | Tabular data drawn as hand-built HTML instead of a `Table` | 5 of 5 (round 5 sweep) | MEDIUM |
| 15 | Red ERROR on an analysis the user has not configured yet; fatal condition via a banner instead of `jmvcore::reject()` | 4 of 5 (rounds 1, 2, 5) | MEDIUM |
| 16 | `description: main:` keeps newlines, so the library listing breaks or truncates | 4 of 5 (round 5 sweep) | LOW |
| 17 | The module's own prose disagrees with itself (capability claims, bug-report URL) | 4 of 6 trees (round 5) | LOW |
| 18 | Bare `set.seed()` leaking a fixed RNG stream into the shared engine process | 1 of 5 (round 4) | LOW |
| 19 | Config or a test derived from which analyses a module holds today (`prune_imports`, hard-coded analysis lists) | 4 of 5 (round 6) | LOW |
| 20 | Committed local scratch: failing-test output, personal editor config | 5 of 5 (`.claude/settings.local.json`, round 7 sweep) | LOW |
| 21 | All-caps notice titles; British and American spelling mixed in one module | caps 3 of 5, spelling 5 of 5 (round 7 sweep) | LOW |
| 22 | Variable boxes buried in CollapseBoxes or placed after other controls | 5 of 5 (round 8 sweep: MD 4, JS 8, OP 2, JJ 2, CPD 1 panels) | MEDIUM |
| 23 | A level or a fixed set of numbers typed into a `String` | MD level 2, number lists 8; JS 10, JJ 1 number lists (round 8) | MEDIUM |
| 24 | Results hidden or blanked on a failure path (`on.exit` hide, blank before `reject()`) | MD 6 (round 8; §5 class, first raised round 2; the OP and JJ hits were detector false positives, fixed) | MEDIUM |
| 25 | Empty `Preformatted` used as a heading | MD 15, JS 40, CPD 2 (round 8; round 2 named two) | LOW |
| 26 | A failed optional sub-analysis reported as a table footnote | MD 102, JS 22, OP 7 (round 8) | LOW |
| 27 | Computed values in an HTML grid under a help-like method name, in a file-level helper, or as printed console text | JS 5 (round 9, the module's HIGH); MD 1, JJ 9, CPD 11 with the corrected check | HIGH |
| 28 | User-visible English sentences outside `.()` in a module that ships a translation | JS 67 functions, JJ 67, MD 30, CPD 29, OP 4 (round 9); JS 52 after the implement pass, 0 since 2026-11-23 (three functions marked `# i18n-exempt:`) | LOW |
| 29 | Patient rows in image state through a variable payload; a renderer that draws from state and still loads the dataset | JS 12 payloads and 8 renderers, CPD 2 and 5 (round 9; §17 class, first raised round 1); JS 17 once the check knew `cutoffdata`, 0 and 0 after the implement pass | LOW |
| 30 | A value passed to `jmvcore::reject()` in the `code` position | JS 1 (round 9), fixed; 0 shipped in all five modules, so the check is a FAIL since 2026-11-22; 64 in unshipped analyses | INFO |
| 31 | Dotted `.a.yaml` option names (`test.value`, `conf.level`, `bf.message`) | Audited JJ 3; 2026-11-28 umbrella/five-sibling sweep 0; `check_dotted_options` now FAIL for shipped analyses | LOW |
| 32 | Inert `Remotes:` entry left in a sibling `DESCRIPTION` after vendoring/dropping | Audited JJ 1 (`arcdiagram`, rounds 2 & 4); current five-sibling count 0 on 2026-11-28; `check_dead_remotes` WARN | LOW–INFO |
| 33 | Finished `ggplot` object or bare/wrapped raw data frame passed to `setState()` | Audited JJ 5 sites; current detector catches 4/5, helper-return hullplot needs runtime size measurement; current JJ count 0 | LOW |
| 34 | Ribbon icon (`jamovi/icon.svg`) undeclared in `0000.yaml` `menuIcons:` + duplicate `inst/jamovi/icon.svg` | 5 of 5 siblings + umbrella (round 10 sweep, 2026-12-05); JJ 0 post-implement, 4 siblings open; `check_menu_icons` WARN | LOW |
| 35 | Multiple notice systems / dual-channel notices in one module, plus bare English severity prefixes | JJ 3 presentations, 3 dual-channel, 21 bare prefixes → 0 post-implement (all 18 on native `jmvcore::Notice` via `.renderNativeNotices()`); MD 3 presentations; CPD 2 presentations, 6 bare prefixes → native 13, 0 bare (2026-12-17); `check_notice_channels` WARN | MEDIUM |
| 36 | Title Case individual controls (inherited from `.a.yaml` `title:`), R package names in labels (`ggpubr`, `easyalluvial`, `RColorBrewer`, `theme_minimal`), and unaccented `Cramér's V` | JJ 10 analyses (90 controls) + 34 package/theme + 3 `Cramer's V` → 0 post-implement; JS 6 analyses (40 controls) + 2 hits; CPD 26 hits (incl. `easyalluvial`); OP 1 hit; `check_control_sentencecase` + `check_label_notation` WARN | LOW |
| 37 | `paste()` / single-word `ifelse()` splicing `.()` fragments without interior padding | JJ 7 sites → 0 post-implement, CPD 2, OP/MD/JS 0; `check_i18n_splices` WARN | LOW |
| 38 | R-formatted numbers pushed into `type: text` table columns | R2 JJ, R8 MD, R10 JJ (`linechart`, `lollipop`, plus indirect `list()` in `jjsegmentedtotalbar::detailed_stats`) → 0 shipped across all five siblings since 2026-12-05 (2 unshipped debt); `check_text_number_cells` **FAIL** | LOW |
| 39 | Non-3-part semver `minApp` (YAML float `28.0` crashes `jamovi-compiler`) or CRAN-snapshot dependency floor exceeding `minApp` (`ggforce >= 0.5.0` vs jamovi 2.7's `0.4.2`) | JJ 1.1.9 maintainer build feedback (2026-12-05) → `minApp: 28.0.0`, 0 across all six trees; `check_min_app` **FAIL** | HIGH (build break) |
| 40 | One row per selected variable (or per pair) added in `.run()` under a computed key | MD 25 tables in `enhancedROC`, `psychopdaROC` and `agreement` (round 11; the §6 class for the fifth round in this module) → 0 shipped in all five modules; `check_option_rows_in_run` **FAIL** | MEDIUM |
| 41 | Results emptied in `.run()` before the last validation | MD 5 (round 11), then 41 across all five modules (CPD 13, JJ 18, OP 5, JS 3, MD 2) → 0 everywhere since 2026-12-31 (26 unshipped fixed the same day); `check_cleared_before_validation` **FAIL** | MEDIUM |
| 42 | An analysis whose answer exists only as text | MD 3 (kappa planners, round 11) → 0 everywhere; `check_answer_without_table` **FAIL** | MEDIUM |
| 43 | An error whose text names no problem ("Validation failed") | MD 1 analysis, 12 sites (round 11) → 0 everywhere; `check_generic_error_text` **FAIL** | LOW |
| 44 | `title: ''` on a Table | MD 7 tables (round 11) → 0 everywhere; `check_untitled_tables` **FAIL** | LOW |
| 45 | One concept in several spellings (cutoff, cutpoint, cut-off, cut-point; Youden index) | MD 132 and 35 strings (round 11) → 0; JS 170, CPD 31, OP 10, JJ 3; `check_term_variants` WARN | LOW |
| 46 | A note or refusal drawn as a coloured box beside native notices | MD 4 methods (round 11) → 0; OP 2, CPD 2, JJ 2, JS 1; `check_boxed_status` WARN | LOW |
| 47 | A row of counts pasted into one text cell | OP 1 (round 12) → 0 everywhere; `check_joined_counts` **FAIL** | MEDIUM |
| 48 | A column of the dataset named in a text box | OP 5 options (round 12) → 0 shipped, 5 unshipped; `check_typed_columns` **FAIL** | MEDIUM |
| 49 | `dp:N` / `sf:N` in a column format, which jamovi ignores | OP 13 → 0 (round 12); JJ 31, MD 20, JS 1 → 0 (2026-12-31), 295 unshipped; our own guides taught it; `check_inert_formats` **FAIL** | LOW |
| 50 | A percentage stored as 82.5 under a "%" or "Percent" title, or written as text | OP 21 columns and 1 method → 0 (round 12); MD 4, CPD 1, JJ 2, JS 2 → 0 (2026-12-31); `check_percent_titles` **FAIL**, `check_text_percentages` **FAIL** | LOW |
| 51 | One state handed to several plots | OP 1 (12 plots, round 12) → 0 shipped, 4 unshipped; `check_shared_plot_state` **FAIL** | LOW |
| 52 | Two tables or plots with the same title apart from a plural | OP 1 (round 12), JS 1, JJ 1 → 0 (2026-12-31); `check_twin_titles` **FAIL** | LOW |
| 53 | Numbered sections or a table drawn in a panel label | OP 4 (round 12) → 0 shipped, 3 unshipped; `check_panel_text` **FAIL** | LOW |
| 54 | A plot or table hidden from the code, so a refused run leaves an empty pane | JJ 3 analyses (round 13), JS 4, OP 1, CPD 5 → 0 (2026-12-31); `check_hidden_plots` **FAIL** | MEDIUM |
| 55 | List items that are R argument values (`biased`, `everything`) | JJ 4 lists (round 13), JS 12 → 0 (2026-12-31); `check_raw_choices` **FAIL** | MEDIUM |
| 56 | One figure per group written as an HTML list | JJ 6 methods (round 13), MD 1, CPD 2 → 0 (2026-12-31); `check_html_number_lists` **FAIL** | MEDIUM |
| 57 | One row per factor level added in `.run()` | JJ 6 tables, 5 detected (round 13), JS 2, OP 3, MD 3, CPD 1 → 0 detected (2026-12-31). It follows only level names that the method itself computes; the tables it cannot see were read by hand in all five modules and laid out the same day; `check_level_rows_in_run` **FAIL** | MEDIUM |
| 58 | A warning drawn as an amber or red box beside native notices | JJ 17 methods (round 13), JS 1, OP 3, MD 3, CPD 13 → 0 (2026-12-31); `check_warning_boxes` **FAIL** | MEDIUM |
| 59 | `zto` on a value that can exceed 1 | JJ 11 columns (round 13), JS 32, OP 27, MD 3 → 0 (2026-12-31); `check_zto_unbounded` **FAIL** | LOW |
| 60 | A divider line that can be selected | JJ 2 (round 13) → 0 everywhere; `check_divider_choices` **FAIL** | LOW |
| 61 | A `Label` that repeats its only control; one option with several titles | JJ 11 panels and 5 titles (round 13), JS 5 and 0, MD 8 and 2, CPD 2 and 1 → 0 (2026-12-31); `check_label_repeats_control` **FAIL**, `check_shared_option_titles` WARN (in this repository it also compares names between modules, where 5 still differ) | LOW |
| 62 | A method over 350 lines | JJ 5 (round 13), JS 3, OP 1, MD 4, CPD 9 → 0 (2026-12-31); `check_method_length` **FAIL** | LOW |
| 63 | An estimate, its interval and its p-value in one text cell | JS 3 analyses detected, 4 named (round 15), OP 1 → 0 shipped (2027-01-01); `check_combined_cells` | MEDIUM |
| 64 | `columns: []`, filled while the analysis runs | JS 9 tables in 6 analyses (round 15), CPD 1 → 0 shipped (2027-01-01); `check_undeclared_columns` | MEDIUM |
| 65 | The main numbers as "Label: value" lines in a text panel | JS 2 (round 15) → 0 shipped (2027-01-01); `check_number_lines` | HIGH |

**The lesson:** when a review names one instance, grep for the class and fix all
of it. The reviewer explicitly rewards this — "several of them by fixing the
class of problem rather than the instance."

External lessons are recorded separately in the [jYS classification table](jamovi_external_audit_learning_guide.md#8-finding-classification-and-check-coverage).
Its 35 findings are not additional hits in the five-module counts above.

---

## 3. Rule: render functions must NULL-guard `image$state`

### Why

A render function can run when `.run()` did **not** set the state. Three real paths:

1. **`.run()` returned early.** Validation failed, so `setState()` was never
   reached — but the plot element still exists and still renders.
2. **Resize / redraw.** jamovi re-invokes the renderer without re-running.
3. **Reopening a saved `.omv`.** `jmvcore`'s `.load()` restores an analysis from
   disk without re-running it.

The concrete case the reviewer walked through for `venn`: the user has `var1` and
`var2` configured and a working diagram on screen, then selects `var3`. That
clears the cached state (it's in the top-level `clearWith`), and validation now
fails because `var3true` hasn't been chosen — so `.run()` returns before any
`setState()`. The renderer's own guards (`is.null(self$options$var1)`,
`nrow(self$data) == 0`) both pass. `image$state` is `NULL`, `results$mydata`
silently yields `NULL`, and a raw ggplot/library error is shown instead of the
clean validation message the analysis already built.

### The house pattern

```r
.plotSomething = function(image, ggtheme, theme, ...) {
    private$.checkpoint()

    plotData <- image$state
    if (is.null(plotData))
        return(FALSE)

    ...
    print(plot)
    TRUE
}
```

`return(FALSE)` — not bare `return()` — is the jamovi convention for "nothing was
drawn". Reference implementations in this repo: `R/agepyramid.b.R`,
`R/benford.b.R`, `R/dataquality.b.R`, `R/outlierdetection.b.R`.

### Sub-field reads

When the renderer reads a sub-field, guard the **parent** before the read:

```r
# WRONG - image$state may be NULL
predicted <- image$state$predicted

# RIGHT
if (is.null(image$state))
    return(FALSE)
predicted <- image$state$predicted
```

### Not enough on its own

A `NULL` state is not the same as an *empty* state. If a downstream builder
returns a bare `data.frame()` with **no columns**, `ggplot2::aes(x = metric)`
still fails because the mapping can't resolve. Guard both:

```r
df <- private$.buildBarPlotData(plotData)
if (is.null(df) || nrow(df) == 0)
    return(FALSE)
```

(That was the `decisioncompare` finding: `.buildBarPlotData()` correctly returned
an empty frame, and the renderer crashed on it anyway.)

### A `private$` field as a *fallback* is fine; as the *only* gate it is not

`.run()` fills `private$` fields; the export path never calls `.run()`. So the
question is never "does this renderer touch a `private$` field" but "can it still
answer when that field is `NULL`".

Safe — state is consulted first, and the private field only refines the answer
(`R/survival.b.R:582`):

```r
isTRUE(state$has_competing) ||
    isTRUE(private$.eventRecode$has_competing) ||
    (isTRUE(self$options$multievent) && identical(self$options$analysistype, "compete"))
```

Broken — the private field is the sole gate, so on export it holds its initial
value and the renderer returns before drawing anything (`R/jjdotchart.b.R:459`,
a HIGH finding):

```r
if (!isTRUE(private$.inputsValid)) return()
```

Also broken, and harder to see: a helper that *could* read state but is called
without it. `multisurvival`'s `.isCompetingRisk(state = NULL)` has the safe shape
above, but `.plot_adj` reaches it through `.adjustedEstimandNote()`, which calls
`private$.isCompetingRisk()` with no argument — so on export the guard silently
degrades to the options-only test the comment right above it warns against. Trace
the *call*, not just the definition.

`check_render_private_state` in `tools/release_gate.py` knows the first pattern
and FAILs on the other two. Where the safety is real but indirect, mark it
`# render-state: <field>` rather than reshaping the code to satisfy a regex.

---

## 4. Rule: HTML output must be theme-safe

### Why

jamovi has a dark theme. Every `Html` result in this module was styled with a
fixed light-theme hex background, and the large majority set **no text colour at
all**. In light mode the inherited text colour is dark and it reads fine. In dark
mode the inherited text colour is light, and it lands on a pale pastel
(`#f8d7da`, `#fff3cd`, `#e3f2fd`, `#f8f9fa`) — low-contrast to genuinely
unreadable. Those blocks carry the error messages, warnings and clinical
interpretations, so the dark-theme user loses exactly the output that matters
most when something has gone wrong.

Blocks that *did* set both a background and a foreground stayed legible, but then
read as a light-theme island pasted into a dark results pane. Either way the
panel ignores the user's chosen theme.

### The rule

> **Never set a `background-color` without also controlling the foreground, and
> prefer a translucent tint over an opaque fill.**

A translucent background *tints* whatever is behind it instead of replacing it,
so one declaration is correct in both themes.

### The transform (and why light theme doesn't change)

Compositing an `rgba` fill over a background is:

```
result = (1 - a) * bg + a * tint
```

Given the original pastel `P` (which was designed against a white pane), solve
for the tint that reproduces it exactly over white:

```
T = (P - (1 - a) * 255) / a
```

`T` stays in `[0, 255]` as long as `a >= max_channel((255 - P) / 255)`. So pick
that minimum alpha with a little headroom and the light theme is **pixel-identical**,
while the same declaration becomes a proper hue-preserving tint over a dark pane.

```
#f8d7da  ->  rgba(216, 33, 50, 0.18)     composites to #f8d7da over white
#fff3cd  ->  rgba(255, 202, 33, 0.23)    composites to #fff3cc over white
#e3f2fd  ->  rgba(33, 152, 239, 0.13)    composites to #e2f2fd over white
#f8f9fa  ->  rgba(138, 155, 172, 0.06)   composites to #f8f9fa over white
```

`tools/theme_safe_html.py` in this repo implements exactly this and is safe to
re-run — it is idempotent, because an `rgba()` value no longer matches the hex
pattern it looks for.

### Writing new panels

```r
# WRONG - opaque pastel, no foreground. Unreadable in dark mode.
"<div style='background-color: #f8d7da; border-left: 4px solid #dc3545;
             padding: 15px;'>"

# RIGHT - translucent tint, foreground follows the pane, saturated accent on
# the border (a saturated border reads correctly in both themes).
"<div style='background-color: rgba(216, 33, 50, 0.18);
             border-left: 4px solid #dc3545;
             padding: 15px; color: inherit;'>"
```

Rules of thumb:

- **Panel tints** (pale fills, HSL lightness above ~0.80): translucent + `color: inherit`.
- **Badges / chips** (saturated opaque fills like `#dc3545`, `#007bff`): keep the
  fill, but *always* set an explicit `color:` — white on a dark chip, near-black
  on a light one. These are deliberate and self-contained.
- **Borders and accents**: leave saturated hexes alone. They read in both themes.
- **Explicit dark text** (`color: #721c24`, `#856404`, `#155724`) inside a panel
  you made translucent: change to `color: inherit`. The semantic colour is
  already carried by the border accent.
- **Saturated text on a tint is not safe either.** Round 4 (2026-09-16 OncoPath [INFO])
  found notice titles coloured by severity (`#dc2626`, `#ea580c`, `#ca8a04`, `#2563eb`)
  above a translucent tint, with a comment claiming they were "saturated enough to read on
  both" themes. Measured (WCAG, against a dark pane `#2b2b2b`): ERROR 2.93:1 and INFO
  2.74:1 — below the 3:1 floor even for large bold text; WARNING was 2.94:1 on white. A
  hue that passes on one background fails on the other. Titles take `color: inherit`; the
  border and the tint carry the severity. Measure a colour claim before writing it in a comment.

```r
# WRONG - a fixed title hue on a translucent tint
"<strong style='color: ", style$color, ";'>", title, "</strong>"
# RIGHT - the title follows the pane; severity lives in the border and tint
"<strong style='color: inherit;'>", title, "</strong>"
```

### Enforce it

`python3 tools/theme_safe_html.py` (opaque pastels; must report 0) and
`python3 tools/release_gate.py` `check_notice_title_colour` (fixed title hues in a
`.renderNotices()`; WARN — 9 shipped renderers in jjstatsplot, meddecide and jsurvival
at round 4). `theme_safe_html.py` cannot see coloured text on a translucent tint.

### What you cannot do

You cannot fix this by declaring a `Notice` in `.r.yaml` — see
[section 13](#13-notices-the-native-element-and-the-insert-trap).

*(anticipatory)* What you can do from jamovi 28.3: move plain narrative with no severity to a
`type: Text` element (module-wide `minApp: 28.11.0`, see [Version Gating: minApp](jamovi_module_patterns_guide.md#version-gating-minapp)).
The Text sanitizer strips style attributes and every tag outside its whitelist, so a module
cannot add CSS to it ([renderer table](jamovi_notices_guide.md#which-text-renderer-notice-setnote-html-or-text)).

---

## 5. Rule: `setVisible(FALSE)` is not an error mechanism

### Why

jamovi already has a presentation for a failed analysis: it greys the results
pane and shows an analysis-level error. **That presentation depends on the
results staying in place.** Removing an element instead makes the pane collapse
and re-expand as the user types through invalid intermediate states, which reads
as the interface glitching rather than as a diagnosable problem.

`setVisible()` is for **option-driven** visibility — showing a table because a
checkbox is ticked. Nothing else.

### The three real failures the reviewer found

**HIGH — `psychopdaroc`: four options silently did nothing.** `.init()` called
`setVisible(FALSE)` on `criterionPlot`, `prevalencePlot`, `dotPlot` and
`precisionRecallPlot`, overriding the `visible: (showCriterionPlot)` binding
already declared in `.r.yaml`. `.run()` restored *some* elements but never those
four. The plots were computed and thrown away. Ticking the checkbox did nothing —
no plot, no error, no explanation.

> The imperative pair (`setVisible(FALSE)` in `.init()` + `setVisible(TRUE)` in
> `.run()`) can drift out of sync. The declarative `visible:` expression cannot.
> Delete the imperative pair and let `.r.yaml` express it.

**MEDIUM — `agreement`: a note written to an element that was just hidden.**

```r
# WRONG - the note is never rendered
self$results$blandAltmanStats$setVisible(FALSE)
self$results$blandAltmanStats$setNote("error", "Requires exactly 2 raters.")
```

A note on a hidden table is not rendered. The user got a silent disappearance and
never saw the (genuinely helpful) explanation.

**MEDIUM — `chisqposttest`: the post-hoc table hidden on failure.** Deleting the
`setVisible(FALSE)` and letting the empty table stand with its explanatory
message beside it is the fix.

### The decision table

| Situation | Correct mechanism |
|---|---|
| Element depends on an option | `visible: (optionName)` in `.r.yaml` — declarative |
| Element depends on several options | `visible: (a \|\| b)` in `.r.yaml` |
| Fatal, user must change something | `jmvcore::reject(.("..."), code = "...")` |
| Non-fatal warning, rest of output still valid | An always-visible `Html` notice element |
| Explanatory / narrative text, no severity *(anticipatory)* | A `type: Text` element (jamovi 28.11+, module-wide `minApp: 28.11.0`); otherwise the `Html` element |
| Deliberate methodological guard (e.g. no post-hoc when omnibus n.s.) | Hide it **and** explain why — this one is fine |
| Onboarding / welcome panel before variables are chosen | `setVisible()` is fine — this is option state |

### Round 8: hiding, and blanking, on the way to `reject()` (2026-10-23 meddecide [MEDIUM])

The reviewer found three shapes the earlier rounds had not named:

- **Hidden until filled.** `decisioncombine` hid three tables at the top of every run and
  turned them back on only when populated, so after any validation failure they vanished.
- **An `on.exit()` visibility rule.** `decisioncalculator`'s `.run()` hid every narrative panel
  still empty on exit, which is exactly the state a validation return leaves.
  `enhancedROC` and `psychopdaROC` had the same `on.exit()`; the reviewer did not name them.
- **Blanking before `reject()`.** The three `kappaSize` analyses wrote `""` / `"<div></div>"` to
  their panels and then rejected.

What jmvcore actually restores between runs (read from jmvcore 2.7.38, jamovi build, 2026-10-24 —
`ResultsElement`, `Html`, `Preformatted` and `Table` `$fromProtoBuf`):

| Carried from the previous run | Restored? |
|---|---|
| visibility set with `setVisible()` | **never** — `fromProtoBuf` does not read it |
| `image$state` | yes, unless a `clearWith` option changed |
| `Preformatted` content | **always**, even when a `clearWith` option changed (only marked stale) |
| `Html` content | yes (marked stale when a `clearWith` option changed) |
| `Table` cells | only for rows that exist after `.init()`, and only when no `clearWith` option changed |

So the reviewer is right that nothing needs a `setVisible()` to *undo* a previous run, and
**wrong** that "nothing an earlier run set with `setContent()` carries into the next one":
`Html`/`Preformatted` content does, by design. Both conclusions still hold:

- Delete the error-driven `setVisible()` and the `on.exit()` rule; let `visible:` decide.
- Clearing a panel at the top of `.run()` is still right **when the run can end normally
  without rewriting it** (an early return for an emptied variable box). Clearing it **right
  before `reject()`** is not: the stale, greyed content under the error *is* jamovi's
  presentation of a failed analysis.

**Enforce it:** `release_gate.py` `check_error_presentation` (WARN) — an `on.exit()` that calls
`setVisible` inside its own argument, and a method that blanks a panel (not an onboarding
`todo`/`welcome`/`instructions` one) and then reaches `reject()` with no `return(` in between.
Both scopes were narrowed after the first sweep: a 400-character window flagged
`ihcheterogeneity`'s `on.exit(private$.renderNotices())` beside an unrelated onboarding
`setVisible`, and `raincloud`'s clearing of its `todo` panel read as a blank. Reconciled on the
audited meddecide build: 6 hits = the reviewer's
`decisioncalculator` and three `kappaSize` sites plus the two `on.exit()`s they missed. It is
**blind to hide-until-filled** (`decisioncombine`): a `setVisible(FALSE)` that a populate method
undoes looks like an onboarding panel to any static rule, so checklist item 4 still needs a
reader for each `setVisible(FALSE)` (21 in meddecide).

### Round 11: emptied at the top, refused at the bottom (2026-12-29 meddecide [MEDIUM])

Round 8 fixed the analyses that blanked a panel in the line before `reject()`. The same thing
survived in five analyses at a distance: a loop over `self$results$items` at the start of `.run()`
cleared every table and plot, and the first `reject()` came a few hundred lines or two helpers later.
The user mistypes one setting and the whole pane collapses, then rebuilds once the setting is right.

**The rule:** `.run()` has three parts in this order.

```r
.run = function() {
    checked <- private$.checkSettings()   # every reject() lives here; touches no result
    private$.startRun()                   # the only place that clears
    if (is.null(checked)) return()        # not configured yet: say what to choose
    private$.computeAndFill(checked)
}
```

Two things to know when splitting an existing method:

- A validator that raises warnings on its way must not show them if it then rejects. `psychopdaROC`
  holds them back while `private$.checking` is TRUE.
- Checks that need prepared data (a class with one case, a subgroup level with none) belong in the
  first part too. Prepare the data there and hand it over; do not prepare it twice.

**Enforce it:** `check_cleared_before_validation` (**FAIL** since 2026-12-31) reads `.run()` in order: a
clearing write, or a helper that makes one, followed by a `reject()` or a helper that reaches one. Not a
hit: a block that clears and returns, `todo` and help panels, a validator that already passed. When a
later helper cannot refuse, say why beside the call: `# late-reject: .helper <why>` (two in use:
`jjbetweenstats`, `psychopdaROC`). The proof is a run-time test: fill the results, set one invalid
option, run again, and require identical results (`test-<module>-refused-run-audit.R`, one per module).

### Follow-up in the other modules (2026-12-31)

The first version of the check followed only helpers with names like `clear` and `valid` and listed 24
shipped analyses. Read in order, `.run()` showed the same fault in 39, and tests found two more. All
are fixed, and so are the 26 parked analyses the check listed: the count is 0 everywhere. On the old
code, 10 of those 26 lost results or hid the refusal (a `reject()` inside a catch-all `tryCatch`, section 16);
the other 16 only cleared a panel that was already empty. `test-zzz-unpublished-refused-run.R` covers them.

**A refusal must carry its own explanation.** A refused run shows no notices, so a detail that used to
sit in a warning beside the error belongs in the `reject()` text: which constant predictors were
removed (`lassocox`), how many studies were left out and why (`diagnosticmeta`).

**What the user keeps is part of the old pane, not all of it.** After a refused run jamovi itself drops
every table and plot whose `clearWith` names the changed option or variable, and table rows that
`.init()` does not lay down. `Html` and `Preformatted` text stays. In 181 save, reload and run tests
the share of values that stayed ranged from 2% to 100%, with a median of 25%. So a narrow, correct
`clearWith` and rows in `.init()` (section 6) decide how much is left to grey.

Traps met on the way:

- **Visibility is not restored.** A panel that `.run()` had shown with `setVisible(TRUE)` is hidden again
  when the next run is refused, although its text is still there. Show it before validating if it holds
  text (`reportcat`, `crosstable`).
- **`.init()` can empty the pane too.** `jjwithinstats` hid its plot there.
- **Held-back warnings.** While validating, `.addNotice()` stores and does not render (`.checking`). If
  a renderer calls the same method, add `# render-state: .checking (FALSE on a fresh object)`.
- **`Output` columns are different.** A column written to the data sheet is not greyed, so a refused run
  still clears it (`lassocox`, `multisurvival`).
- **An explanation given only as a warning is lost with the refusal.** Put the reason in the error text.
- **Old tests can demand the fault.** 44 older test files had to change, most because they required
  empty results after an error. Search for `rowCount, 0` and `expect_null(...state)` after an
  `expect_error()`.

---

### Round 13: hidden in one method, refused in another (2026-12-29 jjstatsplot [MEDIUM])

`jjwithinstats` hid its two plots in `.clearResults()` and showed them again after validation. A refused run
therefore removed the plot instead of greying it. `check_error_presentation` read 0, because it wanted the
hiding and the `reject()` in one method. `raincloud` did the same to its pairwise table when only two groups were left.

Rule: `visible:` in the `.r.yaml` decides from the options, and the code does not call `setVisible()` on a plot or
table. When a table has nothing to say, keep it, leave the cells blank and say why in a note. If only the data can
give the reason to hide, write `# hidden-result: <item> <why>` in the `.b.R`.

**Enforce it:** `check_hidden_plots` (**FAIL** since 2026-12-31).

---

## 6. Rule: row structure that isn't result-dependent belongs in `.init()`

### Why

jamovi builds results in two phases, and **where you declare a table's structure
decides what the user sees while the analysis runs**. A table declared `rows: 0`
and filled with `addRow()` from `.run()` first appears empty, then restructures
once computation finishes — a visible jump on every single run. Declaring the
structure up front means the table appears complete and only the values fill in.

### The test

> Does the **row set** depend on a computed result, or only on options and data shape?

| Depends on | Where the rows belong |
|---|---|
| Nothing — always the same rows | `.init()` (or `rows: N` in `.r.yaml`) |
| Option values (one row per selected variable) | `.init()` |
| Data shape (numeric vs categorical variable) | `.init()` |
| Factor levels, or pairs of levels, of a chosen variable | `.init()` — `self$data` has no rows there, but its columns keep their levels |
| A computed result (computed bins, RECIST categories actually present, rows ranked by the result) | `.run()` — correct as is |

### The pattern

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
    table$setRow(rowKey = "total_obs",    values = list(value = n_total))
    table$setRow(rowKey = "missing_vals", values = list(value = n_missing))
    ...
}
```

**`setRow()` on a rowKey that does not exist throws.** Every key you `setRow()`
in `.run()` must be created in `.init()` on every path that reaches it. If a row
is genuinely conditional, create it unconditionally in `.init()` and leave it
blank.

### Bonus

A `deleteRows()` call at the top of a population method is a tell — it exists to
stop rows accumulating across runs, and it becomes unnecessary once the rows are
created once in `.init()`. jamovi rebuilds the results skeleton from the schema
on every run anyway.

### Enforce it

`tools/release_gate.py` → `check_init_row_structure` (WARN). The unit it checks is the
**table**, not the `addRow()` call. It flags a table only when all three hold:

- the `.r.yaml` declares no `rows:`,
- nothing reachable from `.init()` (following `private$.helper()` calls transitively) scaffolds rows on it (`$addRow()`/`$setRows()` — a bare `$setVisible(FALSE)` in `.init()` does not count; `linechart::correlation` in 2026-09-16 jjstatsplot hid behind `setVisible(FALSE)` until 2026-11-26),
- **every** `addRow()` it receives uses a literal string `rowKey` — **or** it receives ≥ 3 sequential `addRow(rowKey = <counter>)` calls (with `<counter> <- <counter> + 1`) carrying literal row labels (`linechart::correlation`, 2026-09-16 jjstatsplot [LOW]).

A counter row counts only when it is added **unconditionally**, at the brace depth where the
counter starts, and a table is flagged when at least two of its three or more counter rows are
unconditional (`enhancedtwowayfrequency::associationMeasuresTable`: two fixed rows and a phi row
for 2x2 tables only). Until 2026-12-18 the counter rule also flagged `checkdata::patterns` (8 rows) and
`ihcheterogeneity::compartmentComparison` (5 rows), where every `addRow()` sits inside an `if` or
`for` on a computed result: a pattern row exists only when the data show that pattern, a
compartment row only for a compartment found in the data. Those are the last line of the table
above, correct in `.run()`. The class test "checkdata pattern rows follow the data, not the
options" runs two variables under the same options and requires different row sets. The depth
rule cannot tell a block that tests the data from one that tests an option, so it shares the blind
spot below.

The third condition is the proof: a literal key means the row set was known when the code was
written. A table that has an `.init()` skeleton and gains one extra *conditional* row in `.run()`
— `waterfall`'s `recist_Unknown`, `checkdata`'s `rare_categories` — does not blink and is not
flagged; a call-level detector reported 8 shipped hits of which 6 were exactly that shape.

**Known blind spot:** a loop index over a fixed-length result
(`for (i in 1:nrow(res)) tbl$addRow(rowKey = i, ...)`) is not a literal key, so it is invisible
here. That is the shape the 2026-09-16 meddecide report named in `decision.b.R` and
`decisioncalculator.b.R` — always-four `epiR` rows written under a loop index. **A 0 from this
check is not proof**; when you touch a table built in `.run()`, ask the question in "The test"
above yourself.

**Round 8 (2026-10-23 meddecide [MEDIUM]), the fourth round running for this module:** 8 tables
whose row set follows from the options alone — one row per selected test (`comparisonTable`),
per pair (`mcnemarTable`, `diffTable`), per pattern (`combinationTable*`), per target prevalence
(`screeningWorkload`). The check reported **0**: every key is computed (`rowKey = row_key`,
`as.character(i)`). A static rule cannot tell an options-derived key from a data-derived one, so
the property needs the runtime test — call `.init()` alone with the analysis's options, record
the row keys, run, and assert the keys did not change. `tests/testthat/test-zzz-init-row-structure-runtime.R`
does this for named tables, and the meddecide audit test ("option-fixed rows exist after .init()")
for the eight round-8 tables; add each table you fix to one of them. The pattern that fixed them:
compute the keys from the options in one private method, lay the rows down from `.init()` **and**
at the start of `.run()` in place of `deleteRows()`, and fill them with `.fillRow()` (`R/utils.R`:
`setRow()` for a scaffolded key, `addRow()` otherwise). Reuse the helpers `.run()` already uses to
name its rows (decisioncombine builds its pattern labels from `.patternConditions()` on a
zero-row frame), so the two paths cannot disagree. Parse an option string such as
`prevalenceScenarios` in `.init()` too, and report a parse error from `.run()`.

This is also the likelier source of the "blink" the same report attributes to missing `clearWith`
(*inferred* from `Table$fromProtoBuf`, not observed in the client): cells are restored only for
rows that exist after `.init()`, so a `rows: 0` table refilled by `addRow()` in `.run()` starts
empty on **every** re-run, display toggle or not.

**Round 11 (2026-12-29 meddecide [MEDIUM]), the fifth round for this module.** The reviewer listed 26 more
`addRow()` sites in `enhancedROC`, `psychopdaROC` and `agreement`, and wrote that they should have listed them
in round 8. So should we: round 8 fixed eight named tables and wrote that a static rule cannot see the
rest. It can see most of them. `check_option_rows_in_run` (**FAIL**) asks what the loop around the
`addRow()` runs over: an option, a list held per selected variable, or pairs of them. On the audited build it
finds 25 tables. Thresholds and cases are drawn from the data and are left alone. Factor levels were
left alone too, which was wrong (round 13 below). What the conversion taught:

- **A row that cannot be computed stays.** Give it `""` in every value cell and a footnote on its label
  with the reason, instead of leaving it out and raising a banner. A reader then sees which marker failed.
- **Subgroups come from the factor's levels, not from the rows.** A level nobody has keeps its row with
  "no analyzed observations".
- **Use one function for the keys**, called from `.init()` and again wherever the run clears its tables.
- **An order that depends on the result** (a ranking by kappa) stays in `.run()`.

**Round 13 (2026-12-29 jjstatsplot [MEDIUM]): factor levels are known before the run.** `raincloud`,
`hullplot`, `jjcorrmat`, `jjdotchart` and `jjridges` added one row per group, or per pair of groups, in `.run()`.
Our own table above called that correct, so round 11's check skipped it. In `.init()` jamovi gives `self$data`
with zero rows and full factor levels, and one row per level can be laid out there. What the conversion taught:

- **A level without rows keeps its row**, with blank cells (`""`, never `NA`) and a footnote. This changes what an
  R script reads, so ask the author and write it in `NEWS.md`.
- **Fill with `setRow(rowKey = )`, and use one type for the key.** `setRow()` compares keys with `identical()`, so `1`
  and `1L` are different rows.
- **Limit the rows** when the variable can have hundreds of levels. `raincloud` and `hullplot` lay out at most 200
  and above that add only the groups that have data.
- **A text or numeric grouping variable has no levels in `.init()`.** Fall back to adding the rows in `.run()`.
- Rows that only the computation can decide stay in `.run()`, with `# rows-in-run: <table> <why>` in the code.

**Four rules from laying out the rest (2026-12-31, all five modules):**

1. **Lay out rows, not promises.** A row exists beforehand only if the run always reaches it. `chisqposttest` first laid
   out its pairwise rows, and a test that was not significant left 24 + 168 blank rows on screen. Those rows depend on
   the overall test, so they stay in `.run()`, and a note gives the reason when there are none.
2. **A count of nobody is 0; a statistic of nobody is blank.** Frequency tables list an unused level with 0. A mean, a
   hazard ratio or a p-value that cannot be computed is `""` with a footnote.
3. **Nothing under the welcome text (user decision).** `agreement` and `pathagreement` can show about 50 tables. None is
   visible before two raters are chosen; after that, only ticked ones. A ticked table that cannot be calculated stays,
   and its own note says why, because the notice with the reason can be many screens above it.
   Watch `setVisible()` later in `.run()`: a reset method made two of the tables visible again.
4. **A text variable has no levels in `.init()`.** Its rows come in `.run()`. Above 200 rows, lay out nothing.

**Enforce it:** `check_level_rows_in_run` (**FAIL**). It missed `hullplot`, whose level list came through a helper's
argument, so a 0 is not proof.

### Related: don't push numbers through a text column

Two summary tables declared `value` as `type: text` and pushed numbers through
`as.character()`. That gives up jamovi's own number formatting and decimal-place
handling, and text columns don't right-align, so a column of numbers reads
ragged. Split numeric statistics into a `type: number` column.

Round 8 (2026-10-23 meddecide [LOW]) found it again in `agreement`'s sample-size table
(`value = base::format(k0, digits = 3)`). A key/value table mixing a text row (the metric) with
numeric rows needs two columns or two tables; a single `number` column cannot hold the label.

Round 10 (2026-12-05 jjstatsplot [LOW]) raised `linechart` and `lollipop` **again** for the exact
same two summary tables first named in round 2 (`2026-08-18`). Round 2's response marked the
finding `DONE` while noting "splitting the `type: text` column … out of scope here", leaving no
PARTIAL status and no breadcrumb, and `check_text_number_cells` read 0 on `cfe895f` for two
reasons: its single-line regex missed multi-line `table$setRow(\n  ..., value = base::format(...))`
(`lollipop.b.R:895`), and it did not recognise custom numeric formatters like `private$.fmtNum()`
(`linechart.b.R:647`).

**Enforce it:** `check_text_number_cells` (**FAIL**, promoted 2026-12-05 after sweeping shipped
hits to 0 across all five siblings and the umbrella; 2 unshipped debt) — parses multi-line
`setRow()`/`addRow()`/`setCell()` calls per method, matches `format()`/`formatC()`/`sprintf()`/`prettyNum()`
and custom `private$.fmt*()` helpers, checks each table's `.r.yaml` column types so `type: number`
columns (e.g. `checkdata::distribution` `round()`) are not falsely flagged, and skips `object.size()`
and composite unit strings. Note one remaining blind spot found during the Round 10 implement sweep:
indirect `list()` packing before a loop (`stats_values <- list(total = private$.fmtTotal(...), min_pct = paste0(min_pct, "%"))` fed to `setRow(rowKey = key, values = list(value = stats_values[[key]]))` in `jjsegmentedtotalbar::detailed_stats`) bypasses call-local matching — guard that shape with a class test asserting no shipped `value` column is `type: text` and checking unrounded numeric `asDF` values. When splitting a key-value summary table into typed columns (`count: integer`, `value: number`, `percentage: number`/`format: pc`, `details: text`), write `""` — **never `NA_real_`** — into inapplicable numeric cells: `NA_real_` serialises to ProtoBuf `d: nan` (rendering literal `NaN` in jamovi's UI), whereas `""` serialises to `s: ""` (blank in UI, `NA_real_` in `$asDF`).

---

## 7. Rule: no named HTML entities except the structural five

### Why

Only five named entities are **structural** — they stand for characters that have
special meaning in HTML and *must* be escaped:

```
&lt;   &gt;   &amp;   &quot;   &apos;
```

Everything else (`&nbsp;`, `&mdash;`, `&ndash;`, `&rarr;`, `&minus;`, `&alpha;`,
`&kappa;`, `&times;`, `&beta;`, `&ge;`, `&plusmn;`, `&eacute;` …) works only
because jamovi's Html renderer *currently happens to* expand arbitrary named
entities. That behaviour is incidental. **A documented upcoming jamovi fix
corrects that rendering path, after which they display literally** — your
methodology note starts reading `Cohen's &kappa;`.

They also already fail non-HTML export today: copy the panel into Word or export
to PDF and the raw entity text comes through.

### The fix

Use the real character — but written as a `\uXXXX` escape (exactly four hex digits,
**no braces**), because `R CMD check` flags literal non-ASCII bytes in R source.

**Why no braces:** R reads `\u{2265}` and `\u2265` identically, but the jamovi catalog
extractor (`jmvtools::i18nUpdate()`) reads the *source text* and decodes only `\uXXXX`.
Inside `.()` a braced escape reaches the catalog as the literal msgid `\u{2265}…`, which never
matches the runtime string — the sentence stays English in every language even when `tr.po`
"translates" it (round 4: 110 shipped sites across four modules). This table used to show the
braced form. `R` reads at most four hex digits after `\u`, so `\u22655` is `≥5` — no ambiguity.

| Entity | Char | Escape |
|---|---|---|
| `&minus;` | − | `\u2212` |
| `&mdash;` | — | `\u2014` |
| `&ndash;` | – | `\u2013` |
| `&rarr;` | → | `\u2192` |
| `&times;` | × | `\u00D7` |
| `&plusmn;` | ± | `\u00B1` |
| `&alpha;` | α | `\u03B1` |
| `&beta;` | β | `\u03B2` |
| `&kappa;` | κ | `\u03BA` |
| `&ge;` | ≥ | `\u2265` |
| `&eacute;` | é | `\u00E9` |
| `&nbsp;` | (nbsp) | `\u00A0` |

Placeholder tokens such as `[[APPROX]]` replaced by a helper after translation are not an
alternative inside `.()`: a space before `[` truncates the string ([section 9](#9-rule-translatable-strings-are-whole-sentences)).

For `&nbsp;` used purely as a table-cell spacer, the simplest fix is to drop it:
`<td></td>` renders the same in HTML and exports cleanly.

**Caveat for very large HTML literals.** In a string literal longer than ~10,000
characters, `\u` escapes can hit a parse trap in a non-UTF-8 locale. In those
specific cases use HTML *numeric* entities (`&#x2192;`) instead — numeric
entities are part of the HTML spec and are not affected by the named-entity
change. See `reference_nonascii_conversion_pitfalls`.

### What is fine

- `gsub("&nbsp;", " ", x)` — code that *strips* entities is correct as it stands.
- `htmltools::htmlEscape()` output — it produces only the structural five.

*(anticipatory)* A `type: Text` element (jamovi 28.3+) decodes only `&lt; &gt; &amp; &quot; &#39;`:
named **and** numeric entities (`&mdash;`, `&#8212;`) show literally, so the numeric-entity caveat
does not apply there. `&apos;`, safe in Html, is not decoded either; use `&#39;` or a plain apostrophe. Use `\uXXXX`. Text escapes differently too: markdown-escape user text
([`.mdEscape`](jamovi_b_R_guide.md#text-content-population-jamovi-283)), not `htmlEscape()`.

---

## 8. Rule: `warning()` is invisible to jamovi users

### Why

**jamovi does not surface R condition warnings in the results pane.** Every
`warning()` in an analysis is written to a console the user is not looking at.

The reviewer found 24 of them across six analyses in `jjstatsplot`, and several
described a plot that *silently differs from what was requested*: falling back to
plain geoms when `ggrain` errored, disabling covariate mapping when the covariate
had NAs, substituting `'l'` for an invalid `rain.side`, falling back to default
colours when palette generation failed. The user ticks an option, gets a plot
that doesn't reflect it, and there is nothing on screen explaining why.

> That is the failure mode that's hardest to diagnose from a bug report.

### The rule

> **Any condition that changes what the user sees must be reported in the
> results pane.** `warning()` is for genuinely internal diagnostics only, and
> that list should be short and deliberate.

Route user-relevant conditions through the module's notice machinery —
`private$.addNotice()` / `.addAnalysisNote()` feeding an always-visible `Html`
element.

### The awkward case: conditions detected inside `.plot()`

You cannot populate a results element from the render phase. Detect the same
condition in `.run()` — the covariate-NA check and an option-validity check are
both cheap and data-only — and record the note there.

---

## 9. Rule: translatable strings are whole sentences

### Why

A `.()` call wrapping a *fragment* cannot be translated correctly even in
principle. The translator opening the catalog sees:

```
"Adjusted Survival Curves for "          <- trailing space, load-bearing
" label(s) provided for "                <- starts and ends mid-clause
", using defaults"                       <- starts with punctuation
```

They can't tell the padding space is deliberate, and they can't reorder the
pieces — word order around an interpolated value differs between languages, so a
sentence assembled label-then-fragment-then-label often has no correct
translation at all.

Hard-wrapping is the same problem: a paragraph split across seven `.()` calls,
each carrying its own `\n`, bakes the *English* line breaks into the catalog and
hands the translator four disconnected fragments.

### The pattern

```r
# WRONG - fragments spliced with paste0/sprintf, padding inside .()
paste0(.("Treatment arm labels were ignored: "), length(arm_labels),
       .(" label(s) provided for "), length(x_levels), .(" group(s)."))

# WRONG - one paragraph hard-wrapped across many .() calls
.("  rules of thumb, not validated reference ranges, so they may not suit\n"),
.("  paediatric, ICU, oncology or athlete populations. Which checks run is\n"),

# RIGHT - one complete sentence, {} placeholders, wrapping applied in R
jmvcore::format(
    .("Treatment arm labels were ignored: {n_labels} label(s) provided for {n_groups} group(s). Provide one comma-separated label per group."),
    n_labels = length(arm_labels), n_groups = length(x_levels))
```

Rules:

- One `.()` = one complete, self-contained sentence or paragraph.
- Interpolate with `jmvcore::format()` and `{}` placeholders — never `paste0()`,
  `sprintf()` or `glue::glue()` across a `.()` boundary.
- No leading or trailing space inside a `.()` string; put separators in the
  surrounding template.
- No `\n` and no indentation inside a `.()` string; apply layout in R afterwards.

### Also: wrap your `reject()` messages

56 of 77 `jmvcore::reject()` calls in `jsurvival` passed a bare string. Those are
precisely the strings a struggling user reads — the "you selected the wrong
thing" messages — and they stay English on a translated install.

```r
jmvcore::reject(
    jmvcore::format(.("Unsupported date format: {format}"), format = format),
    code = "bad_date_format")
```

**Not in file-level helpers.** `.()` is `self <- eval.parent(str2lang("self"))` —
it only works where `self` is in scope. The 2026-09-15 report suggested wrapping the
two `reject()` calls in `.eventIndicator()`, a top-level helper in
`R/multisurvival.b.R`, with `.()`; doing that literally brings back GitHub issue #122
("object 'self' not found", data-dependent). Either give the helper a `self`
parameter passed from the method, or return a sentinel and call `reject()` from the
R6 method. See `vignettes/jamovi_i18n_guide.md` → "`.()` needs `self` in the caller
frame".

### Coverage should be even

Two thoroughly translated analyses and two untranslated ones in the same menu
"reads as broken rather than as partial." If you internationalise, do the whole
module.

### Round 4: wrapping a string in `.()` is not the end (2026-09-16 OncoPath)

The August coverage work took `diagnosticmeta` from 1 to 214 `.()` calls. It also created
four defects that only show outside English:

1. **Band words spliced into a sentence.** `.("strong")` substituted into
   `.("… provides %s evidence …")`. In Turkish a spliced phrase doubled a postposition
   ("…ölçümleri **ile ile** …"). Bake each band into its own whole sentence and pick with
   `switch()`; don't splice nouns either — Turkish marks case on the noun itself.
2. **A translated word compared with English.** `plr_class <- .("not estimable")` then
   `if (plr_class != "not estimable")` — always TRUE once translated, so Turkish printed
   "LR+ = Inf … tahmin edilemiyor kanıt" and LR− = NaN stopped the summary with
   *missing value where TRUE/FALSE needed*. Branch on untranslated keys or on the numbers;
   `.()` only at the point of display.
3. **`" ["` inside `.()`.** jmvcore's `Translator` splits `"(.*) \\[(.*)\\]"` as a context
   marker. With no catalog entry — any language without a catalog, or the umbrella during
   development — everything from the space-bracket on disappears: the LR notes ended at
   "(specificity". Write `≈` as `\u2248`, a CI as "95% CI %s to %s". A trailing
   ` [ctx]` also becomes msgctxt at extraction (see `jamovi_i18n_guide.md`).
4. **A translation that breaks `sprintf()`.** Turkish puts `%` before the number; the
   translator turned `100%%` into `%%%100` and `50%%` into `%%%50`, leaving `%100` / `%50'`,
   which `sprintf()` rejects with *unrecognised format specification* — in Turkish only
   (`diagnosticmeta`, and jsurvival `singlearm`). A translation must keep every conversion
   of its msgid. Templates formatted twice keep `%%%%` in both.

Plus two catalog rules from the same round:

- **Ship only the module's own strings.** Copying the umbrella's catalog put 31,690 msgids
  (7.3 MB of runtime json) into a module that uses 1,499. `_updateModules.R` `build_module()`
  now runs `jmvtools::i18nUpdate()`, which keeps a translation for every string still used
  and deletes the rest.
- **Braced escapes never translate** — see [section 7](#7-rule-no-named-html-entities-except-the-structural-five).

**Test it without a translator.** A pseudo-catalog that wraps every `.()` literal as
`«…»` makes all four visible in English: nesting `«…«…»…»` is a splice, a space next to a
mark is padding, and leaked `Inf`/`NaN` is a translated-word comparison
(`tests/testthat/test-oncopath-library-audit.R` → "report sentences translate as whole
sentences"). `jmvcore::Options$new()$translate(s)` has no catalog, so
`identical(translate(s), s)` catches the `" ["` truncation for every literal.

### Enforce it

`python3 tools/release_gate.py` (add `--root ../<Module>` for a submodule):

| Check | Level | Shipped count (dated) |
|---|---|---|
| `check_i18n_padding` — separator inside `.()`, whole literals across lines, single/double quotes, escaped `\n`/`\t`, and `R/*.R` helpers | **FAIL** since 2026-12-06 (hardened 2026-12-17) | round 4: OP 0; CPD 3 (`checkdata` ×2, `crosstable` multi-line), JJ 3, MD 6. 2026-12-17: 0 in all five siblings; umbrella 8 promotion debt |
| same check, second part — another sentence attached through a placeholder after a full stop (`….{caveat}`, `….%s`) | **FAIL** since 2026-12-17 | 2026-12-17: JJ 10 (`84c8375`: `jjarcdiagram` 8, `jjpiestats` 2), JS 5 (`2b32cee`: `survival` 3, `outcomeorganizer`, `timeinterval`), CPD 1 (`1a27eb2`) → **0** in all five siblings |
| `check_i18n_bracket` — `" [..]"` inside `.()` | **FAIL** | 0 in all five siblings; umbrella 1 debt |
| `check_i18n_braced_escape` — `\u{…}` inside `.()` (single/double quotes, multi-line) | **FAIL** since 2026-12-17 | round 4: OP 21, CPD 32, MD 51, JS 6. 2026-12-17: **0** in all five siblings; umbrella 17 promotion debt |
| `check_i18n_po_formats` — translation drops or reorders a conversion | **FAIL** since 2026-12-06 | round 4: CPD 25 (`f42da2c`) / 8 reordered (`19ee212`, seven errors and one lookup miss in the [branch checks](#descriptives-verification-on-2026-12-19)). 2026-12-17: 0 across all six trees |
| `check_i18n_catalog_scope` — unused `catalog.pot` msgids, missing shipped `R/*.R` `.()` strings, and `.po` vs `inst/i18n/*.json` drift | WARN (extended 2026-12-17) | round 4: CPD 29,334 unused (`f42da2c`), 12 unused / 14 missing (`19ee212`). 2026-12-17: **0** unused, **0** missing, **0** `.po`/`.json` drift in all four catalog-shipping siblings (`OP`, `CPD`, `MD`, `JS`); umbrella 113 unused / 274 shipped missing at `f7c03f99b` (its catalog is the translation source, not a shipped file) |
| `check_i18n_umbrella_sync` — a module translation the umbrella `tr.po` lacks or words differently; regeneration overwrites it | WARN (added 2026-12-17; modules with `i18n_files` only) | 2026-12-17: CPD 1 → 0 (added to the umbrella), OP 1 → 0 (module wording matched to the umbrella), MD 0 |

Check the last commit **before the wording changed** with `i18n_carry_translations.py --base`.
A synced catalog can still contain empty translations. Run the affected branches with the sibling's
`tr.json` and check the resulting sentences and values. See the [executable example](jamovi_i18n_guide.md#checking-translated-output-in-the-sibling).

Indirect splices and translated-word comparisons need runtime checks (a lowercase `.()` word is
usually a legitimate label: 46 hits in OncoPath, 19 of them fine); the pseudo-translation test
is the check. **Do not silence `check_i18n_padding` by moving the space or punctuation outside
`.()`.** In `jjstatsplot` after 2026-09-16, `.(" nodes")` became `sprintf("... %d %s", ..., .("nodes"))`
(`R/jjarcdiagram.b.R`) and `.("; split panels use Pearson's chi-squared test")` became
`paste0(method_name, "; ", .("split panels use Pearson's chi-squared test"))` (`R/jjpiestats.b.R`).
That dropped `check_i18n_padding` from 3 to 0 while keeping the exact same untranslatable word-order
splice; rewrite the whole sentence as one `.fmt()` / `.pasteT()` template instead. Both sites were
rewritten that way on 2026-11-26 (`.("<strong>{group}:</strong> {n} nodes")`,
`.("{method}; split panels use Pearson's chi-squared test")`); the check read 0 both with the splice and after the rewrite,
so only reading the site tells the two apart.

### Round 9: text that never enters the catalogue (2026-11-20 jsurvival [LOW])

Rounds 1 to 4 policed the *shape* of what is inside `.()`: no fragments, no padding, no spliced
words. Nothing counted what is outside it. jsurvival 1.1.5 had every `reject()` translated, no
fragment left and a full Turkish catalogue, and the reviewer still found the outcome recode
summary (shown on every run of five analyses), the explanation panels and several section
headings as literal English: "a Turkish user gets translated tables next to English explanations".

**The rule.** A sentence or heading a user reads is the argument of `.()`: one sentence or heading
per call, values through `{}` placeholders, markup outside the string.

```r
# WRONG - the catalogue never sees either string
paste0("<b>Statistical Assumptions Check:</b><br>", "Level(s) ", cens, " are treated as censored.")

# RIGHT
paste0("<b>", .("Statistical Assumptions Check:"), "</b><br>",
       .fmt(.("Level(s) {levels} are treated as censored."), levels = cens))
```

A file-level helper called from analysis methods cannot use jmvcore's `.()`, which looks for
`self` in the helper's own frame. Take the translator from the caller instead, as
`.callerTranslator()` in `R/utils-eventindicator.R` does:

```r
.fillEventRecodeTable <- function(table, res) {
    . <- .callerTranslator(parent.frame())   # the caller's self$options$translate, or identity
    ...
    category = .("Event level")
```

`.callerTranslator()` ships only where `utils-eventindicator.R` does. A module without survival
analyses does not have it, so a helper used there takes the translator as an argument with an
identity default, and the analysis passes `self$options$translate` (meddecide, 2026-12-18:
`bootstrapNRI()`, `bootstrapIDI()`, `validate_clinical_data()`). A direct R caller still gets
English:

```r
bootstrapIDI <- function(new_values, ref_values, actual, ..., translate = function(text) text) {
    . <- translate
    ...
    warning(.("Low number of bootstrap iterations may produce unreliable results"))
```

Two things the untranslated-sentence check counts are not defects, and each has one answer. A
**citation list** goes in a small method of its own that carries
`# i18n-exempt: citations are not translated`; the marker exempts the whole function it sits in,
so on the panel builder it would hide the prose around the citations as well. A **lookup of
English keys** (`known[[message]]`, each value in `.()`) is exempt only after comparing it with
every message its helper can raise: enhancedROC's `.frozenError()` lacked three, which reached the
user in English. And when a `.()` call is followed by a bare literal that ends the same sentence,
merge them into one msgid: agreement had 24 such sentences, and no half had ever been translated.

**How the static panels were closed (2026-11-22).** `tools/i18n_wrap_html_literals.py` rewrites a
static HTML literal inside an R6 method into `paste0(markup, .("text"), ...)`: block tags outside
the string, inline tags (`<strong>`, `<i>`, `<sub>`) inside it, so a sentence is never cut into
fragments. `tools/i18n_wrap_html_literals_check.R` evaluates every old and new literal with `.` as
identity and compares them (jsurvival: 124 literals, 767 calls, 0 differ). The Turkish for the 673
strings this produced was written as a batch and checked mechanically against each source: same
inline tags, same numbers, same closing punctuation and edge whitespace, no placeholder introduced,
every string covered. Then every analysis was run with the real `tr.json` and a translator that
logs each lookup returned unchanged; none of the batch came back in English. Option names quoted
in a panel take the label the catalogue already gives that option.

Moving a block into a `Table` settles part of this for free: column titles come from the
`.r.yaml`, which the extractor reads. Every string wrapped this way is a new msgid, so the
translation has to be written in the same change (pitfalls in
[`jamovi_i18n_guide.md`](jamovi_i18n_guide.md)).

**Enforce it:** `check_untranslated_prose` (WARN) - a run of four or more English words in a
string literal that is not the argument of `.()`, counted per function and listed from three up.
On 2026-11-22: jsurvival 67 functions (every site the reviewer names is among them; they named
about a dozen as examples), jjstatsplot 67, meddecide 30, ClinicoPathDescriptives 29, OncoPath 4.
It is blind to headings under four words, to text assembled from single words and to `.(x)` on a
non-literal, which the extractor never sees; and it counts developer-only `stop()` and
`message()` text. That is too many and too mixed to promote: read the list for the analysis being
released, do not sum it.

### Round 10: `paste()` and `ifelse()` splices carry no padding inside `.()` (2026-12-05 jjstatsplot [LOW])

`check_i18n_padding` read 0 on `jjstatsplot` 1.1.9 (`cfe895f`), and the reviewer still found three
classic word-order splices plus three unwrapped explanation notes:

- `paste(.('Sample size:'), n_eff, .('weighted observations (from'), nrow(df), .('tabulated rows)'))`
  (`R/jjpiestats.b.R:297–302`, introduced in `3c1825d` after round 4)
- `paste(.("Lollipop Chart:"), dep_var, .("by"), group_var)` (`R/lollipop.b.R:1200`)
- `ifelse(network_data$density > 0.5, .("highly"), ifelse(..., .("moderately"), .("sparsely")))`
  spliced into `sprintf(.("(%s connected)"), density_interp)` (`R/jjarcdiagram.b.R:1220, :1249–1250`)
- Three unwrapped notes in `R/statsplot2.b.R:343, :349, :354` (already flagged under
  `check_untranslated_prose`: `statsplot2::.generateExplanationMessage (23)`).

Because `paste()` inserts spaces automatically, none of those `.()` literals has leading or trailing
whitespace, so `check_i18n_padding` is blind to them. Replace each `paste()` splice with one `.()`
template using `{}` placeholders and `jmvcore::format()` (or `.fmt()`), and translate whole phrases
(`"highly connected"`, `"moderately connected"`, `"sparsely connected"`) rather than standalone
adverbs.

**Enforce it:** `check_i18n_splices` (WARN, added 2026-12-05) catches `paste()`/`paste0()`
splicing two `.()` literals around a non-literal expression (ignoring literal HTML separators like
`"</b> "` between a bold label and a complete sentence), single-word lowercase `.()` inside
`ifelse()`, and `paste(.("..."), val, sprintf(.("...")))`. The check covers direct calls across
line breaks. Trace strings held in variables and run a pseudo-translator to detect splices that
depend on data flow. Configure `testthat::with_mocked_bindings()` with `.package` set to the module
and a translator that wraps each msgid in `«…»`. Check that the complete sentence has one pair of
markers and retains every interpolated value. See the
[i18n guide](jamovi_i18n_guide.md#5-best-practices-for-translatable-strings).

---

## 10. Rule: every package used must be declared — including base packages

### Why

`grDevices`, `grid`, `stats` and `utils` ship with every R installation and
cannot go missing, so there is no runtime fragility. But `R CMD check` treats an
undeclared `::` call or `importFrom()` as a **declaration error**, not a style
nit:

```
WARNING: '::' or ':::' import not declared from: 'grDevices'
WARNING: Namespace dependencies not required: 'stats' 'utils'
```

That's a check failure standing between you and a clean build, and it's easy to
miss because the module runs perfectly well in jamovi regardless.

### The rule

> If a package is reached via `pkg::fn()` **or** appears in an `importFrom()` in
> `NAMESPACE`, it must be in `Imports:` — base-priority packages included.

### Why the dependency guard missed it

`tests/testthat/test-zzz-dependency-declaration.R` excluded base-priority
packages wholesale. Narrow the exclusion to `base` itself and the guard covers
`grDevices`/`grid`/`stats`/`utils` too.

### Related declaration hygiene

- **Runtime deps belong in `Imports`, never `Suggests`.** jamovi installs
  `Imports` on first run and cannot install a missing package on demand — a
  `requireNamespace()`-guarded runtime dependency in `Suggests` is a broken
  analysis for the user. Accept the CRAN "unused Imports" NOTE.
- **Declared-but-unused packages are a finding too.** `cluster` and `tidyr` in
  OncoPath were held alive only by an `@importFrom` roxygen tag with no call site
  — two packages every user installs for nothing.
- **A `Remotes:` entry must be pinned to a full commit SHA**, and must be removed
  from the **sibling's** `DESCRIPTION` when the dependency is vendored or dropped.
  In 2026-08-20 we marked `jjstatsplot`'s dead `gastonstat/arcdiagram` `Remotes:` entry
  DONE after grepping the umbrella `DESCRIPTION` (where it had been removed in July),
  so the entry stayed in `jjstatsplot/DESCRIPTION` and recurred on 2026-09-16 (`check_dead_remotes` WARN).
- **Pin a minimum version in `Imports:` when code relies on a version-specific API.**
  2026-09-16 jjstatsplot [LOW]: `R/jjbarstats.b.R` passed `"RColorBrewer::Dark2"` with a
  comment `# ggstatsplot >= 0.13 wants "package::palette"`, while `DESCRIPTION` listed bare
  `ggstatsplot,`. The comment itself was wrong: the tagged 0.13.0 code prepends its package
  argument to that string and does not consume `subject.id`. The 2026-11-28 release repair
  establishes `ggstatsplot (>= 1.0.0)` and R >= 4.3.0 in both package descriptions, with actual
  1.0.0 runtime checks. A comment or a passing test with a newer dependency does not establish
  a compatible minimum; inspect the tagged API and qualify the exact declared floor.
- `Imports` *declares* the dependency; `Remotes` says *where to find it*. List
  every real runtime dependency in `Imports` even when it also appears in
  `Remotes`.
- **A package in `Imports:` is still not in scope.** `Imports:` controls
  installation; only `importFrom()`/`import()` puts a name within reach of the
  code. For bare symbols such as `%>%` the difference is the whole bug — see
  §19.

---

## 11. Rule: dead code must not reference a schema that no longer exists

### Why

Commenting a feature out in `.a.yaml` / `.r.yaml` while leaving its
implementation in the shipping `.b.R` creates a landmine. The bodies reference
option and result names that now resolve to `NULL`, so the day someone
re-enables a single `renderFun:` or call site they get:

```
argument is of length zero          <- if (self$options$use_tree)
attempt to apply non-function       <- self$results$tree_summary$setContent(...)
```

...including inside the `tryCatch` error handler, which then swallows the real
cause and fails on its own. In `multisurvival` this was ~1,470 lines referencing
46 commented-out options and 11 commented-out results.

The same class in the JavaScript: `waterfall.events.js` still called
`ui.clinicalPreset.value()` after `clinicalPreset` had been removed from both the
`.a.yaml` and the `.b.R`. `ui.clinicalPreset` was `undefined`, so **four
handlers bound to live options threw a `TypeError` partway through** — every time
the user picked an input type, changed colour-by, dropped a variable into the
group box, or toggled guided mode. The analysis still computed, so it looked fine.

### The rule

> Code and schema move together. If an option goes, everything that reads it goes
> — `.b.R`, `.u.yaml`, `clearWith` lists, **and the `.events.js`**.

Park experimental work on a branch or in a directory excluded from the build. If
it's close to landing, restore the options and results behind a `visible:`
expression so the compiler keeps you honest.

### Also check

- **Options that are declared and never read.** `messages` in `jjbarstats` was in
  the UI and in `clearWith`, but no longer forwarded to `ggbarstats` — the user
  ticks a checkbox and nothing happens, and toggling it pointlessly clears the
  results.
- **Result elements declared and never populated.** Two `Preformatted` headings
  in `agreement` rendered as empty boxes.
- **Exported helpers with no call site.** Anything exported is a public API
  commitment.
- **Stale TODOs describing bugs you already fixed.** They send the next reader
  hunting for something that isn't there. "Stale TODOs are how a real backlog
  loses credibility."


**Round 8 (2026-10-23 meddecide [LOW]): the same shape, fifteen times.** Round 2 named two empty
`Preformatted` headings in `agreement`; both were fixed and the class was not. Round 8 found 15
more (`irrtableHeading` … `pairedAgreementHeading`), each shown only for its title, so Copy and
Export treat it as content, and each with a long `visible:` repeating its tables' visibility. Turn
each heading and its tables into a `type: Group` with the tables as `items:` — a Group's title is
the section heading, and it hides itself when all its children are hidden. Remove an option whose
own label says it has no effect (`iotaStandardize`), make an index into a list a `Variable`
(`predictionColumn`), and prefer two `Variables` boxes to a column-naming convention
(`interIntraSeparator`). **Enforce it:** `check_empty_preformatted` (WARN; a Preformatted with no
`setContent` directly, through `[["name"]]`, or through a helper) — MD 15, exactly the reviewer's;
JS 40, CPD 2.

---

## 12. Rule: UI label conventions

| Element | Convention | Example |
|---|---|---|
| CheckBox label | Name the **thing**, not the action | "Residual plot", not "Show residual plot" |
| Individual controls (TextBox, ComboBox, CheckBox) | Sentence case | "Ridge height scale", not "Ridge Height Scale" |
| `CollapseBox` / `TargetLayoutBox` headings | Title Case | "Statistical Options" |
| Options panel title (`.u.yaml:1`) | **Must match** `.a.yaml` `title:` | otherwise the user clicks one name and lands on a panel labelled another |
| `menuSubgroup` | Must describe the analysis | a diagnostic-accuracy meta-analysis does not belong under "IHC Analysis" |

| Notice titles and status labels | Sentence case, never capitals | "Bivariate model did not converge", not "PERCENT CHANGE LOOKS LIKE PROPORTIONS" |
| `List` option titles (the choices) | Sentence case, as jmv does | "Equal variances assumed", "Duration (longest first)" |
| One concept, one name | The same words in every analysis of the module | one colour-blind palette name, not "Color-blind safe" / "Colorblind-Safe (Okabe-Ito)" / "Colorblind Safe (Viridis)" |
| Spelling | One convention per module, in `.()` strings and `.a.yaml`/`.r.yaml` titles | not "tumour" in one analysis and "tumor" in the next |
| Option `name:` in `.a.yaml` | camelCase or snake_case, **never dots** | `testValue`, `confLevel`, `bfMessage` (map to R's `test.value` at the call site) |

**No dots in `.a.yaml` option names** (2026-09-16 jjstatsplot [LOW]: `jjhistostats` `test.value`,
`conf.level`, `bf.message`). A dot is legal in an R identifier, so it compiles — and then breaks
everything on the jamovi side: JavaScript `ui.test.value` throws (forcing defensive bracket lookups
in `.events.js`), and `.u.yaml` `enable:` binding expressions cannot reference a dotted option name
at all (`bfprior` had to stay ungated). Name options with camelCase or snake_case and translate to
dotted third-party argument names inside `.b.R`. Note that renaming an already-shipped option drops
its saved value in existing `.omv` files, so weigh backward compatibility before changing legacy
options — but never introduce a new dotted option. `check_dotted_options` is a FAIL for shipped
analyses and reports parked analyses as promotion debt. The audited `081a5de` build has three;
the 2026-11-28 sweep found zero in the umbrella and all five siblings, permitting the promotion
from WARN to FAIL (`tools/test_release_gate.py` checks both shipped failures and parked debt).

Exception: a verb is correct when the checkbox really performs an action on the
dataset — "Add test pattern to data" is fine.

Variable selection comes **first** in every panel; everything else goes in
collapsed `CollapseBox` groups **at the top level**. 2026-10-23 OncoPath [LOW]:
`diagnosticmeta.u.yaml` put seventeen controls under three always-open `Label`
sections inside one `LayoutBox`, with its only `CollapseBox` between the first two;
opening it pushed the plot and reporting options down. Make each section its own
top-level `CollapseBox` (`collapsed: true` for all but the first), as
`waterfall.u.yaml` and jamovi's own `jmvplots/scat.u.yaml` do. `enable:` conditions
carry over unchanged.

Capitals read as shouting in the results and are harder to translate; 37 of
`waterfall`'s notice titles were capitals while the module's other analyses used
sentence case, so the module read as if different people wrote it. Changing a
title or a `List` title renames no option, so no saved analysis breaks, but each
changed msgid orphans its Turkish translation: re-key `tr.po` (section 9).

**Spelling: American** (project decision, 2026-10-24): `tumor`, `analyzed`, `color`,
`labeled`, `modeled`, `summarize`, `millimeter`. "Analyses" (plural noun) and
"characteristic" are American too; a regex for `analys`/`characteris` flags them
falsely. OncoPath was swept first (2026-10-23 OncoPath [LOW]), then the other four modules on
2026-10-24, and `check_label_case` now FAILs on any British form in shipped text (not only
on a module that mixes both). Sweep with an explicit word map, never a regex on
stems: `analys`, `characteris`, `optimis` and `organis` also match "analyses",
"characteristic", "optimism" and "organism".
Changing a msgid needs the Turkish re-keyed: add the new msgid with the old
translation (sentence-cased when the casing changed) and keep the old entry, because
another module may still use it; `i18nUpdate()` drops it where it is unused. After
`i18nUpdate()`, `python3 tools/i18n_carry_translations.py <module> --base <rev>` lists what the
rewording lost. It carries case and spelling changes with `--write`. It lists meaning changes, where
a copied translation would keep the dropped "(kappa0)", for a person to rewrite. It also lists live
msgids that duplicate an obsolete `#~` entry, which make `msgfmt -c` fail. i18n guide §11.4. In the
meddecide 250-label pass, a one-off script read the old strings out of the R source and lost 4
translations to `\u2014` escapes; the tool found them.

**Enforce it:** `tools/release_gate.py` `check_label_case` (all-caps `.()` strings;
when added: OncoPath 46, ClinicoPathDescriptives 8, meddecide 4, jjstatsplot and
jsurvival 0; **FAIL** since 2026-10-24, when the sweep reached 0 shipped everywhere), `check_collapsebox_nested` (**FAIL** since 2026-10-24: it found exactly
the reviewer's one site, `diagnosticmeta`, which is regrouped; 0 shipped everywhere, 32 in
parked analyses as promotion debt) and `check_collapsebox_titlecase`, which covers variable boxes
(`TargetLayoutBox`) as well as `CollapseBox` headings since 2026-10-26. Its parenthetical-stripping
still lets "Test 1 (required)" through; meddecide's audit test checks the words inside the parentheses
too. The British-spelling list gained `equalis` and `standardis` that day. `optimis` was tried and
dropped, because it also matches "optimism" and would have failed jsurvival. List-title casing and
"one concept, one name" have no detector: judging them needs a reader.

### Round 8: labels a clinician reads (2026-10-23 meddecide [LOW])

| Convention | Wrong | Right |
|---|---|---|
| Variable boxes and group headings Title Case; individual controls sentence case | "Patient identifier" box beside "Outcome Variable"; "Step Size" checkbox | "Patient Identifier"; "Step size" |
| No R notation in a label | "Wald (symmetric, matches psych::cohen.kappa)", "Anticipated kappa (kappa0)" | "Wald (symmetric)", "Anticipated kappa" or "κ₀" (renames no option) |
| Name the thing, not the toggle | "Explain the imbalance warning in full" | "Imbalance warning details" |
| Eponyms possessive | "Fleiss kappa", "weighted Cohen kappa" | "Fleiss' kappa", "weighted Cohen's kappa" |
| One name per statistic | "Youden's Index" / "Youden Index" / "Youden's J" / "Youden index" | one of them, everywhere |
| One scale per neighbourhood | `confLevel` 0.95 beside `tdiCoverage` 90 | percent with `suffix: "%"`, as jmv's `ciWidth` |
| A stated range matches the option | "(0.001-0.999)" on an option accepting 1e-9 to 0.999999999 | the option's real `min`/`max` |
| Two options, two titles | `pp` and `pprob` both "Prior probability (prevalence)" | distinct titles |

**Enforce it:** `check_label_notation` (WARN) — `pkg::fn` or a camelCase argument in brackets in
any `.a/.u/.r.yaml` title or label, a label starting "Explain", and "Fleiss kappa"/"Cohen kappa"
in `.()` text. On the audited build: the reviewer's sites plus the `kappaSize` siblings and three
"(kappaSize)" results titles they did not name. Case, synonyms, units and ranges need a reader.

### Round 10: inherited `.a.yaml` titles, R package names, and accented eponyms (2026-12-05 jjstatsplot [LOW])

Three label gaps surfaced on `jjstatsplot` 1.1.9 (`cfe895f`):

1. **Title Case individual controls live in `.a.yaml` when `.u.yaml` omits `label:`.** Round 2
   (`2026-08-20`) sentence-cased explicit `label:` overrides in 9 `.u.yaml` files and stopped; the
   other 10 analyses omit `label:` in `.u.yaml`, so jamovi displays `.a.yaml`'s `title:` directly.
   Roughly 90 TextBox and ComboBox controls therefore stayed Title Case (`Point Transparency`,
   `X-Axis Label`, `Statistical Test Type`), while newer analyses (`jjdotchart`, `jjbetweenstats`,
   `jjwithinstats`) used sentence case. Remember: `jamovi_a_yaml_guide.md` previously showed Title
   Case `title:` examples, teaching the anti-pattern.
2. **No R package or ggplot theme names in user-facing labels.** Labels like `ggpubr color palette`,
   `Correlation Method (ggpubr)`, `Publication-Ready Plots (ggpubr)` and `Default (theme_minimal)`
   expose implementation details clinicians neither know nor need — name the decision instead
   (`Color palette`, `Correlation method`, `Publication plots`, `Default (minimal)`). The one
   explicit reviewer exception is `"ggstatsplot theme"`, which names a recognisable visual style in
   a ggstatsplot wrapper. Note that `check_collapsebox_titlecase` previously carried a comment
   condoning `"(ggpubr)"` and `"(visdat)"` — that condonation is removed.
3. **Accented eponyms keep their diacritics consistently.** `Cramér's V` appeared as unaccented
   `Cramer's V` in `jamovi/jjsegmentedtotalbar.r.yaml:215` (a published table column title) and
   `R/statsplot2.b.R:349, :354`, while `jjbarstats.a.yaml` and `jjpiestats.a.yaml` used `Cramér's V`.
   In `.yaml` write the literal UTF-8 character (`Cramér's V`); in `.R` write the unbraced escape
   `Cram\u00e9r's V` (never braced `\u{00e9}` inside `.()`, which the i18n extractor fails to
   decode — [section 7](#7-rule-no-named-html-entities-except-the-structural-five) and
   [section 9](#9-rule-translatable-strings-are-whole-sentences)). None of these edits renames an
   option, so no saved `.omv` breaks.

**Enforce it:**
- `check_control_sentencecase` (WARN, added 2026-12-05) — resolves every `TextBox`, `ComboBox` and
  `CheckBox` in `jamovi/*.u.yaml` to its effective displayed label (`u.yaml` `label:` if present,
  else matching `.a.yaml` `title:`) and flags Title Case. On 2026-12-05: jjstatsplot 10 analyses
  (90 controls: `advancedraincloud` 25, `jjscatterstats` 18, `jjcorrmat` 14, `jjdotplotstats` 14,
  `hullplot` 10, `raincloud` 3, `statsplot2` 3, `jjpiestats` 1, `jjridges` 1, `jwaffle` 1),
  jsurvival 6 analyses (40 controls), OncoPath/ClinicoPathDescriptives/meddecide 0.
- `check_label_notation` (WARN, extended 2026-12-05) — now also flags snake_case ggplot helpers
  (`theme_*`, `geom_*`, `scale_*`), R implementation package names (`ggpubr`, `ggalluvial`,
  `easyalluvial`, `RColorBrewer`, `visdat`, `ggplot2`, etc.; `ggstatsplot` exempt), and unaccented
  `Cramer's V` across YAML titles and R string literals (including outside `.()`). Post-implement
  2026-12-05: jjstatsplot **0** (down from 33 + 4 `easyalluvial`/`RColorBrewer` sites caught by
  manual sweep), ClinicoPathDescriptives 26 (now includes `alluvial.a.yaml:216` `easyalluvial`),
  jsurvival 2, OncoPath 1 (`pathagreement.b.R:6105`), meddecide 0.

### Round 11: one concept, one word (2026-12-29 meddecide [LOW])

Four analyses wrote "cutoff", "cutpoint", "cut-off" and "cut-point" for the same thing, and two of them mixed
several. The project writes **cutoff** and **Youden's index**. Other points from the same finding:

- A Table needs a title, also when it is the only one under a heading: exported, it has no heading.
- A level given as a proportion beside levels given as percentages states its unit in the label. Changing
  the scale of a saved option would change the meaning of saved files, so change the label.
- A group heading and the control under it do not share a label.
- Relabelling orphans translations: re-key `tr.po` with the same transformation, then run
  `tools/i18n_carry_translations.py`.

**Enforce it:** `check_untitled_tables` (**FAIL**) and `check_term_variants` (WARN, reads the msgids of the
catalog). The unit and repeated-label points need a reader.

### Round 13: the panel read as R code (2026-12-29 jjstatsplot [MEDIUM], [LOW])

| Convention | Wrong | Right |
|---|---|---|
| A list item is a choice in words; `name:` keeps the R value | `biased`, `everything`, `fdr` | "Cohen's d", "All comparisons", "Benjamini-Hochberg (FDR)" |
| No divider lines in a list | "--- Prism palettes ---", which can be selected | a prefix in the titles, or a shorter list |
| A `Label` is a heading for several controls | "Hull Transparency" above "Hull transparency" | the control alone, or one heading for the group |
| One option, one title | "ggstatsplot theme", "Original ggstatsplot theme", "GGStatsPlot theme layer" | "ggstatsplot theme" |

- Changing a `title:` breaks nothing. Removing a list item does: an old file or script still sends its `name`, and jamovi
  refuses the unknown value. `raincloud` maps the two divider values to a real one in a public `initialize(...)`
  before the options are checked.
- Before giving a shared option one title, read the history of the title you are about to drop. "Bayes factor for the
  null (BF01)" looked like a stray variant of "Bayes factor message". It was a correction from an earlier review,
  and an older test caught the change back.

**Enforce it:** `check_divider_choices` (**FAIL**), `check_raw_choices`, `check_label_repeats_control` and
`check_shared_option_titles` (WARN).

### Native controls for the value's shape (2026-10-23 meddecide [MEDIUM]/[LOW])

The panel is part of the analysis. The reviewer's stance, stated once in the report: if the native
shape cannot express what you need, open a feature request at
<https://github.com/jamovi/jamovi/issues> rather than building around it.

| Value | Native shape | What the reviewer found |
|---|---|---|
| Every variable role | one top-level `VariableSupplier`; optional roles greyed with `enable:` (jmv `linreg.u.yaml`) | `agreement`: six suppliers inside collapsed boxes, each with its own variable list; `decisioncurve`: one; `decision`/`decisioncompare`: a CollapseBox above the variables |
| A column of the dataset | `type: Variable`, `default: null`, in a box with `maxItemCount: 1`; `persistentItems: true` on the supplier when the column is already in another box | `pathagreement` (round 12): five options asked for "First reader column name" as text. Files saved with the text box hold `""`: map it to `NULL` before the options are checked ([options guide](jamovi_a_yaml_guide.md#text-input-types)) |
| A factor level | `type: Level` + `LevelSelector` (`allowNone: true`) | `enhancedROC validationNegative` typed as `String`; `agreement specificPositiveCategory` draws on several variables — a LevelSelector for a multi-variable box is a feature request, not a workaround |
| A fixed number of numbers | one `Number` option each (`partialAUCfrom`/`partialAUCto` already did) | `partialRange "0.8,1.0"` → `partialAucFrom`/`partialAucTo`, `treatmentThreshold "0.05,0.5,0.05"` → `treatmentThresholdMin/Max/Step` (done 2026-10-24). The `kappaSize` `props` stay one string by decision: one proportion per outcome category, 2–5 set by another option, so five greyed `p1..p5` boxes would show unused fields and break saved values |
| An open-ended list | a `String` is fine — jamovi has no number-list control | `customCutoffs`, `prevalenceScenarios`, `nriThresholds` |
| A preset that overrides controls | grey the overridden controls (`enable: (clinicalPresets:custom)`) or write the preset's values into them from `events.js` (`cotest.events.js` does) | `enhancedROC` presets changed three thresholds while the boxes kept showing the user's values; a notice explaining it afterwards does not fix the panel |
| Free text only printed back | jamovi's Add Note | `cohortRole`, `samplingDesign`, `analysisUnit` …; keep a field that feeds a check (`modelVersion` for a frozen cohort), and give it the `enable:` its siblings have |
| A dependent control | next to the option that enables it | `agreement nBoot` enabled from three other boxes; `psychopdaROC costratioFP` far from its method |
| A section heading | a `Label` **wrapping** its controls; a `CollapseBox` per question | childless Title Case Labels (`psychopdaROC`); `cotest`'s "Display Options" a Label, not a CollapseBox |
| ComboBox choices | from the `.a.yaml` only | `nogoldstandard` repeated `options:` in a different order |

**Enforce it:** `check_variables_first` (exactly the reviewer's four panels; one more variable
role, `conditionBVars`, than they listed), `check_level_as_string` (keyed on option names ending
`Positive`/`Negative`/`Level`/`Category`/`Class`; the reviewer's two), `check_number_list_strings`
(any `String` default of 2–6 numbers; 8 on the audited build — the reviewer's 5 plus 3 open-ended
lists, which take a `# number-list: open-ended` comment above `- name:` once judged) and
`check_uyaml_structure` (`options:` on a ComboBox; childless Title Case Labels). All WARN.
Presets, free text and grouping by the user's question have no detector.

**When a label cannot be a `Level` (2026-12-18, OncoPath `pathagreement`).** A `LevelSelector` lists the
levels of one `Variable` option. A label that applies to a `Variables` list (`readerPositive` over
every reader column) has no selector to bind to. A label of an optional variable (`referencePositive`)
could be a `Level`, but a `Level` takes no default, so it becomes a required argument of the R wrapper
and breaks every existing call. Such an option stays a `String` and takes a
`# level-as-string: <why>` comment within three lines above its `- name:`; the check then skips it. The
comment is a promise about the backend: a typed label that matches no level stops the analysis with
the available levels listed, never a silent "no cases". `pathagreement` kept that promise for the
reader and reference labels and broke it for `readerNondiagnosticLevel`, where a typo left the real
nondiagnostic level in the ordinal scale; the marker was added together with the missing check.

**Round 12 (2026-12-29 OncoPath).** The reviewer accepted that reasoning for the labels and asked for a feature
request instead: a `Level` that can be optional in R. A draft is ready. The same report raised what a panel should not
contain: "Step N:" prefixes, a table laid out in a `Label`, and an option that prints the analysis's own R code, which
jamovi's syntax mode already does. When two study designs share one panel, the common one comes first. `check_panel_text`
(**FAIL**) covers the first two; the others need a reader.

### A control that does nothing leaves the panel (2026-12-29 ClinicoPathDescriptives [LOW])

An option that another one replaced, or that no longer changes the result, stays in the `.a.yaml` with `hidden: true`,
and its control goes out of the `.u.yaml`. Saved files and scripts still load. The description says "no effect, kept so
that scripts and saved analyses load". When the old option can still change something in a script, say in one notice
which setting to use. `check_dead_controls` (**FAIL**) reads the title and description of every option in the panel.

Name a choice by what the user gets ("Custom layout (weights, curves, node labels)"), never by the R package, and put it
above the controls that depend on it.

---

## 13. Notices: the native element, and the `insert()` trap

Two separate facts, held apart for a year by one sentence that merged them. Round 2 suggested a
native notice, we rejected it, and round 5 (2026-09-22 OncoPath [LOW]) came back to correct *us*:

> "You were right to reject that suggestion as written, and I owe you a correction. The audit on
> 2026-09-16 pointed you at `type: Notice` in `.r.yaml`. That's the wrong place, and the schema is
> correct to refuse it. jamovi's notices aren't declared in the results definition. They're created
> in R and inserted into the results tree at run time."

### 13.1 `type: Notice` in `.r.yaml` does not compile — still true

Verified against jamovi 28.1.0 / jmvtools 28.3 / jamovi-compiler 0.3.5, re-verified 2026-09-17
(jmvtools 28.3) and 2026-09-19 against the jmvtools 28.3.1 schema:

```
Unable to compile 'nt.r.yaml':
	results.items[0].type is not one of enum values:
	Table,Group,Array,Image,Preformatted,Text,Html,Svg,State,Property,Output,Notification,Action
```

No `Notice`. **`Notification` is worse:** it *is* in the enum, so it compiles, and emits
`self$add(list(name=..., type="Notification"))` — a plain list, because `jmvcore::Notification`
does not exist. It fails at run time instead of at compile time. `Svg` is a valid, documented results element since 2026-10-10 (`minApp: 28.3.0`; see the patterns guide); we do not use it.

### 13.2 `jmvcore::Notice` at run time works — the old claim here was FALSE

This guide used to say Notice objects "hold function references that jamovi's protobuf layer cannot
serialize". **That is wrong, and it was never measured.** `Notice$asProtoBuf` is two scalar
assignments; `Notice`'s only private fields are `.content` and `.type`. jamovi's own `jmv` uses the
API in four shipping places (`setAnalysisNotice`, `conttables`, `linReg`, `descriptives`).

Measured 2026-09-22, jmvcore 2.7.38 as bundled by jamovi 28.3.0.0, on a real analysis
(`waterfall`, 21 results items), through `Analysis$asProtoBuf(final = TRUE)` — the call the engine
makes to send results to the client and to write the `.omv` — then `RProtoBuf::serialize` and read
back:

| insert index | items after | `NULL`s | serialize |
|---|---|---|---|
| — (baseline) | 21 | 0 | OK, 12419 B |
| `insert(1, Notice)` | 22 | 0 | **OK** — `type` and `content` intact after the round trip |
| `insert(21, …)` (== length) | 22 | 0 | OK |
| `insert(22, …)` (length + 1) | 24 | 1 | **`attempt to apply non-function`** |
| `insert(999, Notice)` | 1978 | 1955 | **`attempt to apply non-function`** |
| **`insert(999, jmvcore::Html)`** | 1978 | 1955 | **fails identically** |

### 13.3 The real defect: `Group$insert()` has no bounds check

```r
Group$insert = function (index, item) {
    ...
    after <- private$.items[index:length(private$.items)]   # 999:21 counts DOWN
    private$.items <- c(before, between, after)
}
```

R's `:` counts down when the left operand is larger, so both slices run off the end and fill with
`NULL`. `Group$asProtoBuf` then walks `private$.items` and calls `item$asProtoBuf(...)`;
`NULL$asProtoBuf` is `NULL`, and `NULL(...)` is `attempt to apply non-function`. The element type
never enters into it. The body of `Group$insert` is byte-identical in every jmvcore from 2.3.4
(2022) to 2.7.38, so this is not version-specific.

**There is no append index.** The traps, all measured:

| You want | Use | Never |
|---|---|---|
| bottom of the results | `self$results$add(item)` | `insert(999, item)` — and `insert(length+1, item)` is the same bug |
| top | `self$results$insert(1, item)` on a **non-empty** group | `insert(1, item)` into an **empty** group — `1:0` is `c(1, 0)`, so it inserts a `NULL` too |
| a notice on an `Array` | `array$setHeader(notice)` | `array$insert(...)` — Arrays have no `insert` |
| the content | `notice$setContent(...)` after construction | `Notice$new(..., content = )` alone — it leaves `.stale = TRUE`, `results$isFilled()` goes FALSE and the analysis never reaches `complete` |

Two more measured properties, both **within one results tree**: three inserts of the same `name`
ship as three elements, and `Group$remove()` removes nothing — its own `after` slice re-includes
the item it was asked to drop. Neither carries over **between run cycles**: each cycle builds a
fresh tree, and `Group$fromProtoBuf()` restores only items that tree already declares, so a
`Notice` inserted in `.run()` appears exactly once per cycle. What *does* pile up across cycles is
the hand-rolled pattern, appending to a declared `Html` item's content: that item is restored
every cycle with its old content (measured 2026-10-24, `tests/testthat/test-zzz-jmvcore-notice-run-cycle.R`;
section 13.6). jamovi's `jmv` sites we have read (`conttables`, `linreg`'s Mahalanobis note) insert
from `.init()` or an `.init*()` helper it calls.

### 13.4 How the false claim happened, and what it cost

Worth reading as a case study in inference dressed as measurement.

1. **2025-11-14 `9ab6a3114`** — the first `jmvcore::Notice` use lands, *and* `.claude/commands/fix-notices.md`
   lands with it, teaching `self$results$insert(999, n)` for "INFO — analysis summary (bottom)".
2. The template is followed faithfully. Active `insert(` calls go 91 → **450, of which 321 at `999`**,
   across 47 files by 2025-12-29.
3. **2025-12-27** — `survival` crashes. `tests/SURVIVAL_SERIALIZATION_FIX.md` blames
   `insert(1, na_notice)`; removing it does not help (the one `insert(999,)` at `survival.b.R:1468`
   is still live). All ten notices are removed; the error goes. `tests/SURVIVAL_ALL_NOTICES_REMOVED.md`
   records the conclusion: *"ALL dynamically inserted `jmvcore::Notice` objects cause serialization errors."*
4. **2025-11-16 `68c2065fa`** had already written that into `CLAUDE.md` as mechanism —
   *"contain function references that cannot be serialized"* — six weeks before the incident it
   purports to explain. Every later write-up cites `CLAUDE.md` as its authority. None tests it.
5. **2026-06-07 `d1b6465f7`** replaces the API with hand-rolled HTML. Today: **80 `.addNotice()`
   helpers, 1,408 call sites, 0 uses of the native element.**

The *symptom* was real and was observed in the app, twice. The *cause* was inferred once, from a
file that mixed nine valid indices with one sentinel, and then propagated into `CLAUDE.md`, this
guide, the notices guide, five command files and a code breadcrumb the reviewer reads.

### 13.5 What this does and does not license

It does **not** license migrating the HTML helpers back to `Notice`. They are kept for reasons the
experiment never touched: notice content renders as **escaped plain text** and takes **no
newlines** (standing user decision, reaffirmed), and this project wants multi-line panels. The
rendering side has never been measured. Change it only on evidence about *rendering*, not about
serialization.

### 13.6 Round 7: the retraction invented a second mechanism

Our 2026-09-22 response retracted the serialization claim and, in the same paragraph, gave a new
reason to keep the HTML helpers: *"Dynamic notices accumulate across run cycles … `jmv` analyses
like `conttables.b.R` only insert notices during `.init()`."* The breadcrumb above three
`.addNotice()` helpers said *"insert() in .run() accumulates across runs (Group$remove cannot drop
items)"*. Nobody ran it. The reviewer disputed it on 2026-10-23.

The experiment took ten minutes (`test-zzz-jmvcore-notice-run-cycle.R`): a `Notice` inserted in
`.run()`, three cycles, each a fresh analysis restored from the previous cycle's protobuf, gives
one notice every time. Appended `Html` content gives one, two, three. Our stated reason was
backwards: the pattern we kept is the one that accumulates, and our own `survival`, `bayesianci`
and `categorize` already reset their notice Html at the top of `.run()` for exactly that reason.

The reviewer's counter-example was not exact either. Both `jmv` sites they cited insert from
`.init()` (`conttables` directly, `linreg` via `.initMahalTable()`), not from `.run()`. Our
location claim was right and our mechanism was wrong; their mechanism was right and their
location was wrong. Write down only what was run.

What stands: one `Notice` holds one plain-text content string with no separate title, which
cannot express a bold title plus a paragraph. The reviewer agrees that is a real limit. Their two
suggestions are both cheap:

1. **Ask jamovi** for a Notice with a title and a multi-paragraph body
  (<https://github.com/jamovi/jamovi/issues>). OncoPath alone has 60+ distinct notices across four
  analyses, each a short title plus a paragraph, ordered by severity.
2. **Until then, one presentation.** OncoPath had two: three analyses drew `rgba()` banners with
   fixed-hue borders, and `swimmerplot` wrote a plain-text block with `ERROR:` / `STRONG WARNING:`
   prefixes. Done 2026-10-24: `R/utils-notices.R` (`notice_append()`, `notice_panel_html(self, …)`)
   is the one renderer. It draws the banner, puts the severity in words in the title (so it does not
   rest on colour alone), sorts most severe first, keeps newlines, and returns `"<div></div>"` for an
   empty panel. That last point fixed a real bug: `waterfall` cleared with `""`, which the client
   skips, so the previous run's notices stayed on screen.

**Superseded in round 12 (2026-12-30).** The reviewer answered that messages without a title need no HTML at all, and
the maintainer chose native notices for all five analyses. `R/utils-notices.R` is deleted. A titled message is one
string, "title: content", raised through `.renderNativeNotices()` in `R/utils-native-notices.R`. A new analysis
calls that helper. Reading every message once for the conversion also found two duplicates that no check had seen:
`swimmerplot` drew its fatal error again in two red boxes, and `waterfall` in a "Validation Messages" panel.

### Where this leaves you

| Need | Use |
|---|---|
| Fatal validation error | `jmvcore::reject(.("..."), code = "...")` — see [section 25](#25-rule-an-unconfigured-analysis-is-not-an-error) |
| Warning, note or error the user should see | `.renderNativeNotices(self, entries)` (`R/utils-native-notices.R`): native in meddecide, OncoPath, jjstatsplot and ClinicoPathDescriptives. `jsurvival` still draws HTML panels; do not mix the two in one module |
| Narrative / explanatory text, no severity | `type: Text` (jamovi 28.11+, module-wide `minApp: 28.11.0`) |
| Tabular reference data | a `Table` result, never HTML ([section 26](#26-rule-tabular-data-belongs-in-a-table-result)) |

### Enforce it

`tools/release_gate.py` `check_sentinel_insert` — **FAIL**, and green at 0 hits in the umbrella and
all five siblings on 2026-09-22, so it is a gate that can stay red-free. It flags any
`$insert(<literal ≥ 100>, …)` in `R/`; the largest results tree measured in this project has 21
items, so a three-digit literal is always the sentinel bug.

### Say so in the code

The breadcrumb above every `.addNotice()` helper used to read *"REJECTED: no native notice
element"*. Those three words were the false part, and the reviewer read them and wrote a finding to
correct them. The channel worked; the content was wrong. Replace with:

```r
# library-audit 2026-09-22 OncoPath [LOW]: a native notice DOES exist - jmvcore::Notice built in R
#   and inserted with $add()/insert(1, ...). Not adopted here because notice content renders as
#   escaped plain text with no newlines, and these panels are multi-line. `type: Notice` in .r.yaml
#   is separately impossible (not in the compiler enum). Guide section 13.
.addNotice = function(type, title, content) {
```



### Round 8: the retracted reason still in the code (2026-10-23 meddecide [LOW])

The reviewer quoted `nogoldstandard.b.R:16-19` — "avoids BOTH the jmvcore::Notice serialization
error from `insert(999, Notice)`" — and set it beside `kappaSizeCI.b.R:892`, which already says
the opposite. The umbrella's correction of 2026-09-22 rewrote the comments it knew about; a
templated comment copied into dozens of files was not among them. The reason left in the code is
the one the reviewer reads as our position.

The same finding repeats the round-7 asks for meddecide: colour as the only severity marker
(`decisioncompare` sets `icon = ""`), an error reported two or three ways (a `<b>Error:</b>`
summary, an ERROR notice and `reject()` for one condition in `psychopdaROC`), a missing package
reported as a banner followed by a normal return (`lassologistic`, glmnet — §25's fatal half),
and untranslated lines in `agreement`'s computed-variables message. Report each error once,
through `reject()`; a failed **optional** sub-analysis is a WARNING `jmvcore::Notice` naming it,
not a `setNote("error", …)` on an empty table (`agreement`, about 30 sites by the reviewer's
count; 102 by the gate, which reads calls that span lines).

**Enforce it:** `check_notice_myths` (WARN) — a comment within two lines of "Notice" that
mentions serialisation and not the correction; on 2026-10-24 meddecide 3 (the reviewer's one, and
two they missed), CPD 29, JJ 10, JS 9, OP 2. `check_setnote_errors` (WARN) for the footnotes.

### Round 9: the same reason in different words (2026-11-20 jsurvival [LOW])

`check_notice_myths` read 0 for jsurvival, and the reviewer quoted `R/survival.b.R`: "rendered as
HTML to avoid Notice protobuf issues". The check looked for the word *serialisation*; the comment
said *protobuf*. It now matches both (jsurvival 1, the quoted line; 0 once the comment was
corrected). A check keyed on one word of a retracted claim misses its paraphrase: when a claim is
withdrawn, search for the mechanism's other names as well.

The finding itself, hand-styled banners in all nine analyses, was DEFERRED by the maintainer on
2026-11-22. The message helper of each analysis carries the breadcrumb and its trigger: revisit
when these messages have been tried as `jmvcore::Notice` in the jamovi application.

### Round 10: four notice systems in one module escalated notices to MEDIUM (2026-12-05 jjstatsplot [MEDIUM])

Prior rounds raised custom notices at LOW. On `jjstatsplot` 1.1.9 (`cfe895f`), the reviewer raised
it to **MEDIUM** because a user moving across the 19 analyses sees four incompatible mechanisms:

1. Plain text in a `Preformatted` element with text severity prefixes (7 analyses: `lollipop`,
   `statsplot2`, `jjridges`, `jwaffle`, `jjbarstats`, `jjpiestats`, `jjarcdiagram`).
2. Hand-styled `<div>` banners in an `Html` element (`hullplot`, `jjcorrmat`, `jjdotchart`,
   `jjdotplotstats`, `jjsegmentedtotalbar`, plus `advancedraincloud`'s `analysisNotes`).
3. Native `jmvcore::Notice` (`linechart`, `jjscatterstats`, `jjbetweenstats`).
4. Dual-channel output in a single analysis: `jwaffle` writes the same messages to both a hidden
   `warnings` `Html` element and a `notices` `Preformatted` element (and reconciling the new
   detector also flagged `jjridges` and `jjscatterstats` writing to two channels).

Compounding the split: 21 severity labels across 7 analyses (`"ERROR: "`, `"IMPORTANT WARNING: "`,
`" STRONG WARNING:"`) are bare English strings outside `.()`, below `check_untranslated_prose`'s
4-word threshold. The reviewer explicitly acknowledged the title-plus-detail limitation documented
in `lollipop.b.R:75` and `jjridges.b.R:38` and repeated the platform stance: standardise on native
`jmvcore::Notice` (putting `{title}: {detail}` in one content sentence via `jmvcore::format()` for
now, following `jjscatterstats::.setNativeNotice()` and `linechart::.emitNotice()`) and **file**
the jamovi feature request drafted in round 7
(`jamovi-library-audit/drafts/2026-10-24 jamovi feature request - Notice with title and body.md`,
still unfiled as of 2026-12-05) at <https://github.com/jamovi/jamovi/issues>.

**Enforce it:** `check_notice_channels` (WARN, added 2026-12-05) — flags (1) dual-channel analyses
writing notices to two outputs, (2) bare English severity prefixes in notice renderers not wrapped
in `.()`, and (3) on single-module trees (`--root`), mixing ≥2 notice presentations across shipped
analyses (recognises shared `.renderNativeNotices()` as native). Post-implement 2026-12-05:
jjstatsplot **native 18, 0 dual, 0 bare** (consolidated via `.renderNativeNotices()`, in `R/utils-native-notices.R` since 2026-12-17);
meddecide 3 presentations, 0 dual, 0 bare; ClinicoPathDescriptives 2 presentations, 0 dual, 6 bare
(**native 13, 0, 0** at `1a27eb2`, 2026-12-17); OncoPath and jsurvival clean (1 presentation each,
0 dual, 0 bare). `test-zzz-jmvcore-notice-run-cycle.R` runs the shared renderer over a warning,
clean, warning cycle restored from ProtoBuf.

**Those counts were too low (corrected 2026-12-19).** Until then the check knew three item names
(`notices`, `warnings`, `analysisNotes`), so `crosstable` shipped two Html panels (`errorNotice`,
`dataQualityNotice`) beside native banners and ClinicoPathDescriptives read "native 13, 0 dual".
A panel is now found by its **name or its title** (`notice`, `warn`, `error`, `alert`, `caution`,
a trailing `message(s)`; help-named items are exempt) when the backend refers to it by `$name` or
a quoted `"name"`. Measured the same day: ClinicoPathDescriptives 3 dual (`alluvial`, `benford`,
`reportcat`), meddecide 1 (`psychopdaROC`), jjstatsplot 2 (`jjbarstats`, `jjpiestats`), OncoPath
html 5 and jsurvival html 8 with 0 dual. The three ClinicoPathDescriptives analyses were converted
the same day (two of the three panels only repeated banners the analysis already raised), which
returned that module to native 13, 0 dual. `psychopdaROC` followed (its dot-plot note became an
INFO banner; its meta-analysis panel only repeated a banner), and the `assumptions` panel of
`jjbarstats` and `jjpiestats` was waived as an option-gated report, so meddecide reads native 15
and jjstatsplot native 19, 0 dual. `test-zzz-native-notice-serialization.R` restores and
saves each converted analysis through every warning and stop. A panel that belongs beside the table it qualifies, or
that the user opens with an option, is not a notice channel: record the decision in the `.r.yaml`
as `# notice-panel: <item name> <why>` and the check stops counting it. Known ceiling: a warning
panel whose name and title are both neutral (`tableone`'s `assumptions`) is still not seen.

**Round 11 (2026-12-29 meddecide [LOW]).** A module that read "native 15, 0 dual" still drew a red "Not Generated"
box and three blue "Note:" boxes, because the check looks at result items and these sat inside a report or a
method panel. `check_boxed_status` (WARN) looks for a bordered `<div>` and a bold Note/Warning word in one
method. Say each status once. If the same reason appears in a notice, a panel and a table note, keep the
notice. "These results are from the previous run" is a WARNING, never a plain line in a summary.

The same report found the opposite split in `decisioncompare`: the notice held the useful sentence and the
error said "Validation failed". jamovi prints the error text over the greyed results, so the sentence belongs in
`jmvcore::reject()` and the notice goes. `check_generic_error_text` (**FAIL**).

**Round 13 (2026-12-29 jjstatsplot [MEDIUM]).** `jjbetweenstats` and `advancedraincloud` raised native notices and also
drew amber panels for other warnings. `check_boxed_status` wants the word "Warning" in bold, and these had none. The
colour is the steadier sign: `check_warning_boxes` (**FAIL**) looks for the amber and red backgrounds outside
help methods. The audited build had 17 such methods.

- A statement about the whole result becomes a notice. A statement about one table becomes a note under it.
- A caution about the data belongs in the same notice list as the other warnings, so it appears once.
- Advice that is always true ("check the assumptions") is help. Put it in the help panel or drop it.

**Empirical `jmvcore::Group` hazards when updating native notices across reruns (2026-12-05):**
- `jmvcore::Group$remove(name)` has an off-by-one bug (`after <- private$.items[index:length(private$.items)]` retains the target item instead of removing it). Do **not** call `$remove()` to clear stale `.notice*` slots on rerun; instead update existing slots in place via `Notice$set()` / `$setContent()` / `$setVisible(TRUE)` and hide unused slots via `$setVisible(FALSE)`.
- `jmvcore::Group$insert(i, item)` duplicates items when `i > length(items)` (`i:length(items)` counts backwards). Always branch `if (i <= length(items)) insert(i, item) else add(item)`. See `R/utils-native-notices.R::.renderNativeNotices()`.

---

## 14. Encoding review findings as tests

The reviewer noticed, and called out approvingly:

> "the new `test-clinicopath-descriptives-audit.R` alongside it suggests you're
> building a habit of encoding review findings as tests. That's the right
> instinct."

and, on why a whole class of finding did not recur:

> "The dependency regression test is still the standout. `test-zzz-dependency-declaration.R`
> catching the `MASS`/`boot` class of problem is why that finding didn't recur."

### The habit

Every audit finding becomes a test **before** you fix it, at the level of the
**class**, not the instance:

- `tests/testthat/test-zzz-dependency-declaration.R` — every `::` and
  `importFrom` is declared
- `tests/testthat/test-zzz-results-rendering-contract.R` — no unguarded
  `image$state`; no opaque light-theme background; no non-structural HTML entity
- `tests/testthat/test-<module>-library-audit.R` — one `test_that()` per finding
  from that module's report

A test written at the class level is what turns "we fixed the four `venn`
renderers" into "this can't come back anywhere in the module."

### Checking a build in jamovi without installing it

The server and the R engine find modules in different ways. The server follows `HOME`; the engine reads the real
home folder. Give both a folder of modules explicitly, and leave the installed module alone:

```sh
sys=<scratch>/sys; mkdir -p "$sys"
for d in /Applications/jamovi.app/Contents/Resources/modules/*; do ln -sfn "$d" "$sys/$(basename "$d")"; done
ln -sfn <scratch>/<unpacked .jmo>/OncoPath "$sys/OncoPath"
# in the server's environment, together with a throwaway HOME:
JAMOVI_MODULES_PATH="$sys" JAMOVI_SUPPRESS_USER_MODULES=1
```

Then prove which code ran. Look for something only the new build prints, or list the libraries the engine has open:
`lsof -p <pid of jamovi-engine> | grep <Module>` (jamovi 29.0.1, 2026-12-31).

### What a finding test must not assert

2026-10-23 OncoPath [LOW]: OncoPath 1.1.2 shipped with three failing audit tests, and their
`tests/testthat/_problems/` output committed alongside. Only one of the three caught a real defect
(the missing `NEWS.md` heading). The other two were bad tests:

- **A breadcrumb in a file users read.** One test required
  `library-audit 2026-09-22 OncoPath [LOW] DONE:` to appear in `README.md` or `DESCRIPTION`, and
  another asserted one in `NEWS.md`, which is the GitHub release body. Breadcrumbs go in code
  comments, never in user-facing files (the library-audit breadcrumb conventions
  already said so). A test that *requires* one there turns review bookkeeping into published
  text. Test the claim the finding was about.
- **The wording instead of the claim.** A test pinned the README heading
  `Adapted RECIST (v1.1 )?Thresholds`. The README was rewritten more accurately, with a section that
  says plainly the analysis is not a RECIST v1.1 implementation, and the test failed. Assert what
  must be true (the disclaimer sentence exists; the unqualified claim does not), never a heading
  someone may improve.
- **A red suite at the tag.** A failing test is a release blocker. If a test is wrong, fix the
  test in the same commit, with a breadcrumb saying why.

`tools/release_gate.py` `check_review_breadcrumbs` (**FAIL** since 2026-10-24) flags a `library-audit` tag in
`README.md`/`README.Rmd`/`DESCRIPTION`/`NEWS.md` and on a test line that greps for one in those
files. `check_artifacts` FAILs on tracked `_problems/` and `testthat-problems.rds`.

### A finished finding leaves no tag (2026-12-29 ClinicoPathDescriptives [INFO])

The reviewer counted 23 `library-audit` comments in shipped files and asked for the finished ones to go. The code keeps
the reason ("draw from image$state only; export never runs .run()"), without the report, severity and status. A tag
stays in shipped files only for DEFERRED, PARTIAL and REJECTED, where it tells the next reviewer something. Tags above
tests stay: tests are not shipped to users. `python3 tools/strip_audit_tags.py --write` removes them, and
`check_finished_tags` (**FAIL**) finds new ones.

---

## 15. Rule: `requiresData` is a contract with `self$data` at render time

**[HIGH] — 2026-09-15 jsurvival: `multisurvival` `plot_adj` and `survMetricsPlot`.**

### Why

Read from jmvcore 2.7.38's own source:

- `Analysis$run()` sets `private$.data <- NULL` as soon as `.run()` returns, unless the
  data frame was handed in by the caller.
- `Analysis$.createImage()` (every redraw) and `Analysis$.savePart()` (*Export…*) re-read
  the dataset **only** when `image$requiresData && is.null(private$.data)`, keep it while the
  renderer runs, and null it afterwards.
- `Analysis$.createPlotObject()` — behind the R-side `image$.render()` — also re-reads it, but
  restores `NULL` in an `on.exit()` *before* the wrapped renderer runs. **A test that renders a
  `requiresData: true` image through `$.render()` never sees the data the flag provides**; use
  `analysis$.createImage(image$.__enclos_env__$private$.renderFun, image)` to reproduce the engine.
- `jmvcore::Image`'s default is `requiresData = FALSE`.

So a render function that runs *outside* `.run()` — on resize, on reopening a saved
`.omv`, on export — sees `self$data` as `NULL` unless its image declares
`requiresData: true`. In `multisurvival`, both renderers called
`private$.cox_model()`, whose cold-cache path goes `.cleandata()` → `.getData()` →
`self$data` → `jmvcore::reject("Data contains no (complete) rows")`. No `tryCatch`, so
the **whole analysis** flipped to an error state instead of drawing a plot. It works
in the run that fits the model (caches still warm), which is why nobody saw it.

It is also invisible to testthat: the R wrapper passes `data =` in, jmvcore never
clears it, and every renderer finds its data.

This is the reasoning of [section 3](#3-rule-render-functions-must-null-guard-imagestate)
("the renderer runs without `.run()`") — section 3 applied it to `image$state` only.

### The rule

| The renderer, **following every `private$` helper it calls**, reads | `requiresData` |
|---|---|
| only `image$state` (and options) | omit it — the default is `FALSE` |
| `self$data`, `.cleandata()`, `.getData()`, or a helper that refits a model from data | `true` |

The opposite mistake is cheaper but still a finding (LOW, 29 images in jsurvival):
`requiresData: true` on a renderer that never touches the data makes jamovi read the
whole dataset from disk before every redraw and every export, for nothing.

**Better than the flag:** compute in `.run()`, store the small drawing frame with
`setState()` ([section 17](#17-rule-image-state-holds-drawing-data-not-models-or-datasets)),
and make the renderer draw only. Refitting in the renderer is a legitimate trade-off
only when the stored object would be huge (the `rms` nomogram) — and then it needs
`requiresData: true`.

### Enforce it

`python3 tools/release_gate.py` traces each `renderFun` through the `private$`
helpers it calls. Both directions are **FAIL** for shipped analyses (missing `requiresData: true`
since round 3; surplus `requiresData: true` since 2026-12-06, at 0 shipped across all five
siblings).

**Round 4 (2026-09-16):** the surplus WARN came back in OncoPath (5), ClinicoPathDescriptives (5),
jjstatsplot (7) and meddecide (18) — a WARN only jsurvival had been swept against. OncoPath is 0;
the rest are answered in their own reports. The reviewer named six OncoPath images and was wrong
about one: `waterfall` `.waterfallplot()` → `.annotationTrack()` reads `self$data`. Removing the
flag there raises no error; the annotation tracks silently vanish on resize, reopen and export.
Trace helpers, then prove it on the engine path — a fresh analysis with a counting
`.setReadDatasetSource()`, `private$.data <- NULL` after `init()` (init leaves a 0-row header frame
that suppresses the re-read), state restored, `.createImage()`: 1 read per render with the flag,
0 without, and the output compared. `tests/testthat/test-oncopath-library-audit.R` carries an R port
of the trace for a module's own tests.

**Restore guards (2026-11-27, OncoPath `pathagreement`).** Some renderers start with
`private$.restorePlotState(image)`, which copies the saved values into private fields and sets
`private$.restored_plot <- TRUE`. The helpers they call then open with
`if (private$.restored_plot) return(private$.plot_reference)`. Their `self$data` lines never run on
the render path, so the trace read them as four missing flags. The gate now skips a helper whose
first statement returns early on a flag that the renderer's own restore call sets TRUE. Adding
`requiresData: true` to silence those four would have re-read the dataset for nothing. One of the
four was real, though: `.trendOrder()` had no guard. It read `sequenceVariable` from the `NULL`
dataset, fell back to row order, and the exported trend plot grouped cases differently from its
table, while still drawing. The fix stores the order in state the way the reference values are
stored. A guard proves nothing unless its fallback is also right, so test the restore path with
every option that feeds the helper set (the lifecycle test never set `sequenceVariable`).

---

## 16. Rule: never wrap `jmvcore::reject()` in a catch-all `tryCatch`

**[MEDIUM] — 2026-09-15 jsurvival: `lassocox` `.run()`.**

### Why

`jmvcore::reject()` is `stop(createError(...))` — a plain `simpleError`, the same
class as any library error. So an `error =` handler around validation code catches
every validation message:

- jamovi's own failure presentation (pane greyed, message shown, results left in
  place) never happens — the user gets a hand-built red box on a complete-looking pane;
- a handler that clears outputs (`deleteRows()`, a `.clearAnalysisOutputs()` helper)
  deletes the fixed rows `.init()` built, so tables collapse and restructure while the
  user clicks through an invalid intermediate selection;
- an inner `tryCatch` that re-wraps the message corrupts it:
  *"Error creating design matrix: At least two … engine.. Check factor coding …"*;
- it also swallows the `.checkpoint()` restart, which is error-class too.

### The pattern

```r
# WRONG - every reject() below lands in the handler
.run = function() {
    tryCatch({
        data <- private$.cleanData()          # 33 jmvcore::reject() calls inside
        fit  <- private$.fitModel(data)
        private$.populate(fit)
    }, error = function(e) {
        private$.clearAnalysisOutputs()       # tables collapse
        self$results$todo$setContent(e$message)
    })
}

# RIGHT - validation propagates; tryCatch wraps only the third-party call
.run = function() {
    data <- private$.cleanData()              # rejects reach jamovi verbatim
    fit <- tryCatch(
        glmnet::cv.glmnet(data$x, data$y, family = "cox"),
        error = function(e) jmvcore::reject(
            jmvcore::format(.("The LASSO Cox fit failed: {msg}"), msg = conditionMessage(e)),
            code = "fit_failed"))
    private$.populate(fit)
}
```

If a broad safety net must stay, re-raise first:

```r
error = function(e) {
    if (!is.null(e$code)) stop(e)             # coded reject() and the .checkpoint() restart
    ...
}
```

— but `reject()` **without** `code =` leaves `e$code` `NULL`, indistinguishable from a
library error. That test only works if every `reject()` in the guarded region passes a
`code`. Narrowing the `tryCatch` is the reliable fix.

`withCallingHandlers(warning = …)` that collects warnings into a notice is fine and
worth keeping — it does not intercept errors.

### Enforce it

`tools/release_gate.py` `check_reject_swallowed` (WARN, added 2026-11-27) lists every
`tryCatch(..., error = function(e) ...)` outside a render function whose expression calls
`reject()` or a `private$` method that reaches one (followed transitively). Until then the rule
was prose only. On its first run it found 27 sites in shipped code; one was ClinicoPathDescriptives
`outlierdetection`, where a multivariate method's own `reject("Multivariate methods require
multiple variables")` became a generic "Outlier Detection Error" panel with the advice "try
Robust Z-Score", on an analysis jamovi marked complete. That site is fixed (only
`performance::check_outliers()` is wrapped). The other 26 are OncoPath 1, ClinicoPathDescriptives 1,
jjstatsplot 7, meddecide 4 and jsurvival 13 (`multisurvival` alone has 10). Some are deliberate,
such as a failed bootstrap replicate becoming `NULL`, so read each site before changing it, and
say in a comment why the catch stays. Promote the check to FAIL at 0 shipped.

Render functions are skipped: `.run()` has already rejected bad input before the image state
exists. A catch-all in a renderer still turns an error into a blank plot, though, so
`linechart`'s `tryCatch(private$.cleanData(), error = function(e) NULL)` was removed too.

### Where the anti-pattern came from

The `.b.R` template in `.claude/commands/create-function.md` and
`vignettes/jamovi_notices_guide.md` §8 both wrapped the whole `.run()` in `tryCatch`.
Both are corrected. New analyses copy templates faithfully.

### Related: the second positional argument of `reject()` is `code`

The signature is `jmvcore::reject(formats, code = NULL, ...)`. A value written second is taken as
the code and never reaches the message (2026-11-20 jsurvival [INFO], `R/multisurvival-formula.R`,
in a branch no caller reaches):

```r
# WRONG - the type is passed as `code`; the user reads "Unknown survival type: "
jmvcore::reject("Unknown survival type: ", survival_type)

# RIGHT - one translatable template, the value by name
jmvcore::reject(.fmt(.("Unknown survival type: {type}"), type = survival_type))

# ALSO RIGHT where .() is not available (a file-level helper): the value after `code =`
jmvcore::reject("Unknown survival type: {}", code = NULL, survival_type)
```

**Enforce it:** `check_reject_positional` (**FAIL** since 2026-11-22) - a `reject()` call with
two or more unnamed arguments and no `code =`. 0 shipped across all five siblings (2026-12-17);
64 in unshipped analyses (promotion debt).

---

## 17. Rule: image state holds drawing data, not models or datasets

**[LOW] — 2026-09-15 jsurvival: `multisurvival` `plot`/`plot3`/`plotKM`/`plot_adj`,
`oddsratio` `plot_nomogram`.**

### Why

`image$state` is serialised into the saved `.omv`. A `survival::coxph` fit carries its
model frame, `x` matrix, call and environment; a cleaned dataset is a second copy of
the data. Neither bears any relation to the handful of numbers a plot draws. The
reviewer cites jamovi's image-state guidance: don't store the model object, extract
what the plot needs.

### The rule

```r
# WRONG
self$results$plot$setState(c(cleaneddata, list(cox_model = cox_model)))

# RIGHT - the extracted frame the renderer draws
self$results$plot3$setState(list(
    coef = data.frame(term = ..., HR = ..., lower = ..., upper = ..., p = ...),
    plot_title = self$options$plot_title))       # visual options still belong here
```

- Forest plot → the coefficient table. Adjusted curves / hazard plot → a small
  `time × estimate × group` frame. KM plot → the `summary(survfit)` columns.
- Reference implementations: `multisurvival` `riskGroupPlot` state, `lassocox`
  `.savePlotData()` (vectors and small frames, never the `cv.glmnet` object).
- **Never store a finished `ggplot` object in `image$state`** (2026-09-16 jjstatsplot [LOW]:
  `jjridges.b.R` `setState(plot)`). A ggplot object serialises its data, layers, scales and
  enclosing environments into the `.omv` — far larger than the summary data — and a ggplot
  serialised under one `ggplot2` version is not guaranteed to `print()` under a later version.
  Store the small prepared summary data and rebuild the plot inside `.plot()`.
- If the plot truly needs raw rows, use `requiresData: true` + `self$data`
  ([section 15](#15-rule-requiresdata-is-a-contract-with-selfdata-at-render-time)) —
  don't stash the dataset in state.
- Still convert to a base `data.frame` before `setState()` (protobuf).

Detect: `python3 tools/release_gate.py` → `check_state_payload`. Both branches are **FAIL**
for shipped analyses: the direct form flags a heavy name used as a key (`list(cox_model = ...)`),
as the whole payload (`setState(zph)`) or, since 2026-10-30, as the value of an innocent key
(`list(data = mydata)`); the indirect form (promoted to **FAIL** on 2026-12-06) resolves variable
`list()` payloads — including `as.data.frame(<dataset>)` wrappers (`dataquality`, 2026-09-16 CPD) —
and flags bare/unwrapped `setState(plot)`, `setState(analysis_data)`, `setState(state_df)`
and `setState(data)` / `setState(as.data.frame(data))` (added 2026-11-26 from 2026-09-16 jjstatsplot;
helper returns such as `hullplot`'s `prepared` and numbered copies such as `mydata2` remain
runtime-measured via `serialize()` size). A measured exception carries `# state-payload: <why>`
on or just above the call.


**Round 8 (2026-10-23 meddecide [LOW]): rows the plot really draws.** A dot plot of one point per
patient and a rater profile of every rating need the raw rows, so they are drawing data — and
`check_state_payload`, which matches names (`fit`, `model`, `cleanData` …), reported 0 for
`dotImage$setState(rawData)` and `raterProfilePlot$setState(list(plot_data = …))`. But the state
is copied into the `.omv` once per image: the dot plot is an Array, so once per marker. When the
state grows with n × images, prefer `requiresData: true` and build the frame from `self$data` in
the renderer, keeping only scalars (threshold, direction, labels) in state
(<https://dev.jamovi.org/tutorial/tuts0301-image-state-performance>). This is the other side of the
round-5 `waterfall` trade-off, where one value per patient was the cheaper choice. jmvcore itself
prints `WARNING: state object … is too large` above 500 KB of **compressed** state
(`ResultsElement$asProtoBuf`), so the runtime check is
`length(memCompress(serialize(image$state, NULL)))` at a realistic n, not a name match. What we did (2026-10-25), and why
it differs between the two plots: `agreement`'s rater profile draws bars, so its state now holds the
counts per rater and category (about 250 bytes whatever n is). `psychopdaROC`'s dot plot draws one point
per patient, so the values are the drawing data; rebuilding them from `self$data` would rerun the
outcome coding, which writes the outcome-coding table, from inside a renderer, and a renderer must have
no side effects. It keeps one value and one class flag per patient (about 3 KB per 1,000 patients,
compressed) with the threshold, direction and labels stored once. **Read at render time only when the
rows can be rebuilt without the analysis's own side effects; otherwise keep the marks, drop the repeated
columns, and measure.** Both renderers still draw a state saved in the old shape.

**Closing the 2026-09-15 jsurvival PARTIAL (2026-10-30): the drawn object can be the drawing data.**
`oddsratio` `plot_nomogram` stored `list(data = mydata, dependent, explanatory, labels)` so the
renderer could refit `rms::lrm` after a reload: 246 patient rows, about 11.7 KB at n = 250, growing
with n. Two things had kept it open. First, `check_state_payload` matched heavy names only as keys,
so `data = mydata` read as clean; the check now also matches the value side. Second, the response
assumed the fix needed the model-preparation code moved into a helper so the renderer could read
`self$data`. It did not: what the plot draws is the `rms::nomogram` object, which is axis scales
only (about 4 KB, longest vector 15 elements whatever n is, no function or environment), so the
state is now `list(nom = <that object>)`. The fit is heavy; the object the library draws from the
fit can be light. Before storing a library object, measure `length(serialize(x, NULL))` at two
sample sizes, search it for functions and environments, and plot it after a serialise round trip.
The PARTIAL's deferred half had no breadcrumb in the code, so the reviewer could not have seen it
(conventions: a PARTIAL needs a DEFERRED breadcrumb at the site). Test:
`test-jsurvival-library-audit.R` "jsurvival image states hold drawing data, not patient rows".

### Round 9: the payload was a variable, and the renderer read the data anyway (2026-11-20 jsurvival [LOW])

`check_state_payload` read `0 shipped`. The reviewer found `singlearm` storing one `plotData` that
holds `cleanData` in up to seven images, and `survival` storing it in five, where each of the five
renderers also runs `private$.getData()` (name cleaning, relabelling, row bookkeeping) under
`requiresData: true` to recover one display name. The check reads the text inside `setState(...)`,
and there the payload is a single identifier: the `list(cleanData = ...)` was assigned thirty lines
above.

**The rule: one route per plot.** Either the state holds what is drawn and the renderer reads
nothing else, or the image has `requiresData: true` and the renderer builds from the data. A
title, a display name or a level label the renderer needs is a string, put into the state in
`.run()`. When the rows themselves must be in state (a Kaplan-Meier curve needs them), store them
only in the images that are switched on, measure the size, and write the waiver
(`# state-payload: <why>`).

**Enforce it:** two WARNs, both reconciled with the reviewer's list on the audited build.

- `check_state_payload` now resolves a bare-identifier payload to the nearest `name <- list(`
  above it. jsurvival 12 = `singlearm` 7 + `survival` 5, the reviewer's counts;
  ClinicoPathDescriptives 2 (`venn`); the others 0. It stays a WARN until the shipped count is 0,
  then joins the FAIL for the direct form.
- `check_render_state_and_data` lists renderers of `requiresData` images that read `$state` and
  also load the dataset. jsurvival 8 = the reviewer's five `survival` renderers plus
  `multisurvival::.plotKM`, `survivalcont::.plot4` and `oddsratio::.plot` (the last is a guard,
  `nrow(self$data) == 0`); ClinicoPathDescriptives 5; the others 0.

The reviewer's two `oddsratio` sites do not hold rows in the audited build: the list at the first
carries names and labels only (`stateVersion = 2L`, the 2026-10-30 fix), and the second is the code
that strips rows from a legacy saved state. Read the audited source before answering a site list.

**How it was closed (2026-11-22), and what the work added to the rule.**

- *The label travels in state.* `survival::.cleandata()` stores the display name (`title2`); the
  five renderers dropped `.getData()` and the five images dropped `requiresData: true`. A state
  saved before the change has no `title2`, so the renderer falls back to the column name.
- *Rows go to switched-on images only.* jamovi saves a hidden image's state all the same, so the
  loop sets `NULL` on the rest:

  ```r
  shown <- c(plot = self$options$sc, plot2 = self$options$ce, plot3 = self$options$ch)
  for (name in names(shown)) {
      # state-payload: a Kaplan-Meier curve is drawn from rows; three columns, about 4 KB per
      #   1000 patients compressed
      self$results[[name]]$setState(if (isTRUE(shown[[name]])) plotData else NULL)
  }
  ```

- *"A three-column frame" was not true until measured.* The frame in state also carried one or two
  row-bookkeeping columns. Cut to the drawn columns it went from 7.3 to 3.9 KB per image per 1000
  patients in `survival` (`length(memCompress(serialize(state, NULL)))`). Measure the columns and
  the size; the number goes into the `# state-payload:` line.
- *A name list is still a name.* `survivalcont` gave the same patient frame to five images under
  the name `cutoffdata`, which the check's list of heavy names did not hold. Neither the reviewer
  nor the gate listed it; it was found by reading the sibling analysis for the same shape. The
  name is in the list now (jsurvival read 17, not 12, on the audited build), and the check also
  resolves a payload behind `if (...) x else NULL`. The class test asserts the column count, which
  no name list can.
- *Which image is shown is decided in code.* The first version chose between `singlearm`'s two
  survival curves from the `visible:` expressions in the `.r.yaml`. `.run()` overrides both with
  `setVisible()` from the recode, because a pre-recoded competing-risk outcome arrives with
  `multievent` off. Before gating a state on visibility, grep the backend for `setVisible(` on
  that item.
- *A test must not read results through a plot state.* Four assertions in
  `test-survival-validation.R` used `plot$state$cleanData` as a window onto the cleaned data, so
  trimming the state broke them. They read `.cleandata()` now.
- *A data-route renderer with a rowless state says so.* `multisurvival::.plotKM`,
  `survivalcont::.plot4` and `oddsratio::.plot` rebuild from the dataset and keep only a flag, a
  version stamp or column names in state. Each carries `# render-route: data - <what the state
  holds>`, which `check_render_state_and_data` reads. A waiver the check cannot read is not a
  waiver: `# state-payload:` was only honoured above a line starting with `image` or `self$`
  until 2026-11-22.

Counts after the pass (2026-11-22), in jsurvival: both checks 0, three measured `# state-payload:`
sites. ClinicoPathDescriptives then read 2 and 5 (`venn`, `categorize`); by 2026-12-17 both
`check_state_payload` (direct and indirect, both **FAIL**) and `check_render_state_and_data` (WARN)
read **0 shipped across all five siblings** (`categorize::.plot` carries `# render-route: data`
since `6fc77a2`).

### Round 12: twelve plots, one state (2026-12-29 OncoPath [LOW])

`pathagreement` built one list (two copies of the rating matrix, the reference, the labels, the whole clustering) and
gave it to every enabled plot in a loop. `check_state_payload` read 0: it looks at what a payload is called, and
`state` is a neutral name. Each plot now gets its own small list, and the total went from 114.6 KB to 23.4 KB at 480
cases. `check_shared_plot_state` (**FAIL**) looks for the loop, and for three or more images given the same variable,
when the list holds the analysis's own data. The class test compares the size of each state at 60 and 240 cases,
which no name can hide from.

The test also paid for itself by being slow: it took 81 s, and the profile showed the case labels being rebuilt inside
four loops, a cost that grows with the square of the number of cases and that no reviewer had seen.

---

## 18. Why round 3 still found things: how rules decay

Round 2 closed its findings and wrote every one down as a rule. Round 3 (2026-09-15
jsurvival) still found nine. Four were classes we *already had rules for*. The lessons
are about the rules, not the code:

| Finding | Rule existed? | Why it recurred |
|---|---|---|
| `requiresData` missing / surplus (HIGH + LOW) | No | Every example in the plots and r.yaml guides showed `requiresData: true` as boilerplate, and the plots guide's property table claimed the default is `true` (jmvcore's is `FALSE`). Section 3's "renderers run without `.run()`" was applied to `image$state` and never to `self$data`. |
| Catch-all `tryCatch` swallows `reject()` (MEDIUM) | No — the opposite was taught | The `create-function` template and notices guide §8 wrapped the whole `.run()` in `tryCatch`; `lassocox` followed that shape. |
| Model object / dataset in image state (LOW) | No — the opposite was taught | The plots guide's "Recommended State Structure" had `data = cleanedDataFrame`; the b.R guide stored `fit =` and `model =`; CLAUDE.md's quick reference said nothing about size. |
| Sentence-case `CollapseBox` headings (LOW) | Yes, §12 | Checked by eye only. `lassocox` was new code written after the rule; nothing machine-checked it. |
| Leading space/punctuation in `.()` (LOW) | Yes, §9 + checklist grep | The checklist grep returned **200 hits** on jsurvival — almost all `collapse = ", "` — so the 14 real sites were invisible. And August fixed the named *sites*, not the *class*. |
| Two untranslated `reject()`s (LOW) | Yes, §9 | Left bare on purpose: they sit in a file-level helper whose file header forbids `.()` (#122). The reviewer's suggested fix is unsafe as written — see §9. |
| Dead `ggstatsplot` ref (LOW) | Yes, §1 | `_updateModules.R` `collect_used_refs()` counted a **commented-out** `#   refs: ggstatsplot` as a citation, so the per-submodule trim kept the entry. Fixed in the generator. |
| Ref with no `url` (LOW) | Yes, §1 | `release_gate.py` reports it as one WARN listing 18 umbrella entries; WARN lines get skimmed. |
| Long methods (LOW) | Known | Deferred by decision. |

**What to do differently:**

1. **A rule without a machine check is a wish.** Every new rule gets a line in
   `tools/release_gate.py` or a `test-zzz-*` test the same day. Round 3 added the
   `requiresData` trace, the `CollapseBox` Title Case check and the `.()` padding check.
2. **Test the check against the reviewer's list before trusting it.** A check that
   reports 200 hits is never read; a check that reports 0 may be blind. The new checks
   reproduce this report exactly (2 missing / 29 surplus `requiresData`; 4 headings;
   all 14 `.()` sites — the report names 13 locations; the 14th is `survivalcont.b.R:1554`).
3. **Fix the teaching material, not just the code.** Templates and guide examples are
   copied faithfully. When a finding traces back to an example, the example is the bug.
4. **Fix the class, then scan the whole module.** "The sites flagged in August are all
   fixed; these are a different set of 14" is the reviewer telling us we fixed instances.
5. **Generalise the mechanism, not the symptom.** "jamovi re-renders without `.run()`"
   constrains *every* renderer input — state, `self$data`, caches.
6. **Verify the reviewer's fix too.** The reviewer is usually right about the problem and
   occasionally wrong about the fix (`.()` in a file-level helper here; 2026-08's
   "unused" packages that the umbrella does use).

### Round 4 (2026-09-16 OncoPath)

Eight findings; five were caused by our own earlier remediation.

| Finding | Rule existed? | Why it came back |
|---|---|---|
| `%>%` not importable — `waterfall` could not run (CRITICAL) | No | Round 2's cleanup added `magrittr` to OncoPath's `prune_imports` (commit `55a4e7186`). Every local check passed because `~/.Rprofile` attaches magrittr and `load_all()` sees everything. Now §19, the bare-symbol guard and `tools/submodule_smoke.R` (installed namespace, `--vanilla`). |
| Catalogs 93% another module's strings (MEDIUM) | No | Round 2 answered "no catalogs" by copying the umbrella catalog (`i18n_files`, commit `99779adfe`); nothing trimmed it, and the meddecide audit test asserted the copy. Now `i18nUpdate()` in `build_module()` + `check_i18n_catalog_scope`. |
| `requiresData: true` on state-only renderers (LOW) | Yes, §15 | A WARN, swept in jsurvival only. The reviewer's list included one site that must keep the flag. |
| `.()` padding and spliced band words (LOW) | Yes, §9 | Padding: WARN, skimmed. Fragments: no detector; the August coverage work wrote them, plus a translated-word comparison and a `" ["` string that only fail outside English. |
| `NEWS.md` one release behind (LOW) | No | The updater bumps `Version:` on every regeneration; `NEWS.md` belongs to a person and nothing checked it. Now `check_news`. |
| Long functions (LOW) | Known | Deferred by decision. |
| Two TODOs (INFO) | — | Both hid real defects: `[[APPROX]]` after a space truncated two sentences; the other named ~1,800 untranslated words. |
| Native `Notice` instead of HTML (INFO) | Yes, §13 (rejected) | NO-CHANNEL: the rejection lived in a report the reviewer never sees. The theme point was right — our round-2 comment "titles saturated enough to read on both" was never measured (2.7–2.9:1). |

**What to do differently (round 4):**

1. **Check the tree that ships, in the environment that ships.** `--vanilla`, `release_gate.py
   --root <sibling>`, `submodule_smoke.R`. The CRITICAL passed every umbrella check.
2. **Our fixes are the main source of new findings.** A `prune_imports` entry, a catalog copy, an
   i18n pass and a theme comment each created a finding. Treat remediation commits as code under
   review: a class test, a breadcrumb, and a check on the shipped tree.
3. **Translation work needs a non-English test.** English output cannot show splices, padding,
   translated-word comparisons, `" ["` truncation or broken `%` in a translation; a pseudo-catalog
   (§9) and the Turkish catalog can.
4. **A comment that asserts a measurable property must have been measured.** Contrast, sizes,
   counts.

### Round 4 (2026-09-16 meddecide)

Fifteen findings. The module's **third** audit, and the third time two of the same classes came
back — the interesting part is *which* ones, and why.

| Finding | Rule existed? | Why it came back |
|---|---|---|
| Forest plot exports blank — renderer reads a `private$` cache, not `image$state` (HIGH) | Yes, §3 + §15 | INSTANCE. `psychopdaROC` set the state correctly and then never read it; every *other* plot in the same file reads `image$state`. §3 was written about a missing NULL guard, and nobody generalised it to "the renderer's only input is its state". Now `check_render_private_state`, which traces each `renderFun` through its `private$` helpers. |
| ROC overlays drawn from `private$.rocDataList` (MEDIUM) | Same | Same class, same file, and **worse than a crash**: the guards made `NULL` degrade silently, so the exported figure simply lacked the confidence bands the user ticked. A failure that does not fail is the expensive kind. |
| Fixed-row `epiR` tables still built with `addRow()` in `.run()` (LOW) | Yes, §6 — raised in **all three** meddecide rounds | NO-CHECK. §6 has been written since round 1; the only enforcement was checklist item 5, a grep returning **620 hits** umbrella-wide, so it was never read (the same failure mode as the `.()` padding grep in round 3). Now `check_init_row_structure`, which asks the question at the **table** level: 1 shipped hit across all five modules. |
| `.()` fragments and padded literals (LOW) | Yes, §9 — raised in all three rounds | INSTANCE ×3. Rounds 1 and 2 fixed the *named sites*; the class detector (`check_i18n_padding`) arrived only in round 4 and reads 0 in the umbrella against 6 in the shipped tree — the sibling had not been regenerated, which is why this one is answered PARTIAL rather than DONE. |
| Catalogs inherited from the umbrella, 15 MB, 2/3 of the module's strings missing (LOW) | No | OUR-FIX, exactly as in OncoPath: rounds 1 and 2 said "no catalogs", we answered by copying the umbrella's. The remedy (`i18nUpdate()` at build + `check_i18n_catalog_scope`) also **orphans 576 translated Turkish entries**, because closing the fragment finding rewrote the msgids. Recorded on the response as a measured, deliberate trade: an orphan falls back to English, an unreorderable multi-conversion template makes `sprintf()` raise mid-analysis. |
| Bare `set.seed()` leaks a fixed RNG stream into the engine (LOW) | No | NO-RULE. Three idioms coexisted in one module — `withr::local_seed()`, a hand-rolled save/restore, and a bare call. Nothing user-visible fails; the *next* analysis in the same session quietly resamples from a deterministic stream. Now `check_bare_set_seed`. |
| Six declared dependencies never used (LOW) | Yes, §10 | §10 was written for the *opposite* direction (used but undeclared). `R/zzz_imports.R` existed to silence the R CMD check NOTE, which is precisely what let unused entries sit there. Now `check_unused_imports`; `rlang` was correctly kept — the reviewer missed the `.data` pronouns. |
| Surplus `requiresData: true` on eighteen images (LOW) | Yes, §15 | WARN-SKIMMED, the same as OncoPath the same day: the check existed and reported, and the WARN was not acted on. |
| Tables/plots with no `clearWith` blink on a display toggle (LOW) | Partly, §1 | `check_clearwith` verifies that entries *resolve*; nothing asks whether an element that has **no** `clearWith` should have one. Still no detector — the judgement ("is this option purely cosmetic?") is not mechanical. Recorded as a known gap. |
| Error-handling scaffolding grows a stack per panel open (LOW) | No | NEW, and a real leak: `clinicopath_init()` appended to a package-level vector and captured `sys.calls()`; the only popper was never called. Fixed by making init **set** rather than append. |
| `caret` cited nowhere while `enhancedROC` computes its metrics with it (LOW) | Yes, §1 | `check_refs` already reports dangling keys; the fix is one line in a `refs:` list. |
| Long `.run()` methods (LOW) | Known | Deferred for the fourth time. |
| One-choice combo box, `NEWS.md` heading, three `TODO`s (INFO) | Mixed | The `TODO`s were raised in all three rounds and deferred all three times — NO-CHANNEL: the reasoning lives in the report the reviewer cannot see, so a comment that *records a decision* still reads as forgotten work. If a marker is deliberate, say so on the line and drop the `TODO` keyword. |

**What to do differently (round 4, meddecide):**

1. **A grep with 620 hits is not a check.** Item 5 had been in the checklist since round 1 and the
   class came back three times. The fix was not a better grep but a better *unit*: asking the
   question of the table instead of the `addRow()` call took 620 unreadable hits down to 1
   actionable one, because "one extra conditional row on an `.init()` skeleton" is not the defect.
2. **Silent degradation outranks a crash.** The ROC overlays were `NULL`-guarded so well that the
   export simply lost the bands. Guard to a state the user can *see* — a missing plot, a note —
   not to a plausible-looking wrong one.
3. **State is the renderer's only input.** §3 said "NULL-guard `image$state`"; the defect was a
   renderer that never *read* it. State the mechanism (the renderer runs without `.run()`), not
   the symptom.
4. **Answering "it is missing" by copying the umbrella's version creates the next finding.**
   Twice now, for catalogs. Whatever we copy in has to be trimmed to the module at build time.
5. **A deliberate `TODO` is a contradiction.** Three rounds of "these are intentional" never
   reached the reviewer. Write the decision as a decision; keep the keyword for real debt.

### Round 4 (2026-09-16 jjstatsplot, version 1.0.81)

Fourteen findings (1 HIGH, 9 LOW, 4 INFO) on commit `081a5de`. Almost every round-1/2 HIGH and
MEDIUM stayed closed — version, read-only preset mutation, `boot`/`tools`, `clearWith`, bare
`import()`, HTML entities, `compilerMode: tame` — and yet four classes recurred, one round-2
"DONE" was false, and reconciling the gate against the audited build exposed two parser blind spots
in `release_gate.py` itself.

**Learning refresh: 2026-11-28.** The table separates the audited `081a5de` build from the
current sibling `2acabfa`. The report records 13 DONE and one standing DEFERRED (length).
Count pairs below mean audited/current detector counts, not new implementation evidence.

| Finding | Class | Recurrence | Root cause | Detector (audited → current sibling) | Docs updated |
|---|---|---|---|---|---|
| 1. Blank dot-plot exports (HIGH) | Private render flags/caches | NEW in JJ | NO-CHECK, TAUGHT | `check_render_private_state`: 7 → 0 images; reviewer named 4; extra 3 are `advancedraincloud`, `jjsegmentedtotalbar`, `statsplot2` | §3, §15, §17; plots guide; create/review commands |
| 2. Raw rows and finished ggplot in state (LOW) | Heavy image state | RECURRED class; no exact-site reversion established | NO-CHECK, INSTANCE | `check_state_payload` indirect branch: 4/5 → 0; `hullplot` helper return is runtime-only; compact-state fixture measures all five | §17; plots guide; create/review commands |
| 3. Surplus requiresData (LOW) | State-only images loading data | NEW in JJ; known across modules | INSTANCE, NO-CHECK | `check_requires_data`: 4/4 → 0 surplus; comma-first method parser previously added three false `jjpiestats` hits | §15; plots guide; engine-path verification boundary below |
| 4. Dotted options (LOW) | Option/UI binding contract | NEW | NO-RULE, TAUGHT | `check_dotted_options`: 3/3 → 0; promoted to FAIL after six-tree zero sweep; parked hits remain debt | §12; a.yaml guide; audit/release skills |
| 5. Tables blink on cosmetic toggles (LOW) | Cache dependency selection | NEW | NO-RULE | `check_clearwith` resolves names only; selective dependency fixture exists for `lollipop`, semantic completeness still needs A → B versus fresh B | §3, §31; tables guide; check-module command |
| 6. Correlation rows built in run (LOW) | Fixed row scaffolding | RECURRED class | INSTANCE, NO-CHECK | `check_init_row_structure`: 1/1 → 0; literal row keys and counter variables covered, computed fixed-set loops remain a gap | §6; tables guide; audit class test |
| 7. Three translation fragments (LOW) | Incomplete translation units | RECURRED class; interim splice remedy unverified | INSTANCE, UNVERIFIED | `check_i18n_padding`: 3/3 → 0; moving separators outside `.()` also reads 0, so inspect whole templates and test a pseudo-catalog | §9; i18n guide; learn skill |
| 8. No ggstatsplot floor (LOW) | Version-specific dependency API | NEW; the original 0.13.0 floor was insufficient | NO-RULE | Target-specific DESCRIPTION test requires `>= 1.0.0`; tagged-source proof and actual minimum-version runtime checks supplement the contract test (2026-11-28). No generic API-floor inference from comments | §10; patterns guide; create/review/check-module commands |
| 9. Empty ggdist author/year (LOW) | Citation field completeness | NEW subcase of recurrent citation class | INSTANCE, NO-CHECK | `check_refs`: 1/1 → 0 incomplete entries; missing author/year/title now FAIL | §1; this table; recurring-class reference |
| 10. Growing function lengths (LOW) | Maintainability | NO-CHANNEL; standing deferral | Standing decision | No length FAIL by decision; revisit during planned feature/refactor work with behavior comparisons | §2; conventions; response remains DEFERRED |
| 11. Leftover scaffolding (INFO) | Dead Remote and packaging context | WRONG-DONE for Remote; recurring comment class | UMBRELLA-SCOPE, UNVERIFIED, INSTANCE | `check_dead_remotes`: 1/1 → 0; comments and referenced test ownership require source inspection | §10; patterns guide; check-module command |
| 12. Runtime S3 shield (INFO) | Compatibility test coverage | NEW observation, not a defect | NO-CHECK | Three-group parametric subtitle fixture with `formula.tools` loaded exists and passes; future R compatibility is unproven | §14; this table; existing audit test |
| 13. Remaining annotations (INFO) | Decisions versus keyword counts | NO-CHANNEL; earlier standing deferral | INSTANCE | Shipped-analysis marker class test passes; substring-based linechart dispatch already removed in `d2dd087` | §18; existing audit test; standing length deferral unchanged |
| 14. Only dependency test ships (INFO) | Sibling behavioral coverage | NEW | UMBRELLA-SCOPE, NO-CHECK | Sibling audit file: 89 pass, 0 fail/error, 1 explicit umbrella-only skip; package identity checked | §14; create/review/check-module commands; learn skill |

**History that establishes the classifications.** The private render guard was introduced in
`jjdotplotstats` by sibling commit `14efe5a` (2026-07-14) to avoid duplicate validation notices;
`jjdotchart` already had it when introduced in `427cad7` (2026-08-13). August's row fix `729c062`
changed summary scaffolding while leaving correlation rows dynamic: finding 6 is an incomplete
class sweep, not a reverted correlation fix. The August Remote response said “Already removed”
after a no-match grep; umbrella removal was `f78966d93` (2026-07-05), but sibling removal and the
API floor arrive in `bd15f6e` (2026-11-28). This proves WRONG-DONE from checking the wrong tree.
`jjarcdiagram`'s padded count predates the August i18n pass (`60479ef`, 2025-12-31); the pie suffix
arrived later (`8865c46`, 2026-09-07). Do not attribute every fragment to that pass.

**Executed evidence and its limits.** The 2026-11-28 sweep uses the current gate on all five
sibling trees and an exported `081a5de` tree. All five siblings have zero private render-state,
dotted-option, missing requiresData, incomplete citation, and dead-Remote hits. Remaining counts
for the other report classes are shown below; these are detector hits, not verified defects.
All sibling trees were clean (SHA1 of `git diff` plus porcelain status: `da39a3ee...`).

| Root at 2026-11-28 | HEAD | Gate blocking/advisory | Indirect state payload | Surplus requiresData | Fixed rows | Padding |
|---|---|---|---|---|---|---|
| OncoPath | `cffc516` | 0/13 | 0 | 0 | 1 | 0 |
| ClinicoPathDescriptives | `ebdebad` | 0/19 | 2 | 4 | 1 | 2 |
| jjstatsplot | `2acabfa` | 1/3 | 0 | 0 | 0 | 0 |
| meddecide | `9b4e8f1` | 0/4 | 0 | 0 | 0 | 0 |
| jsurvival | `02bf256` | 0/1 | 0 | 0 | 0 | 0 |

JJ's existing blocker is British spelling in `R/jjscatterstats.b.R`'s translated colour warning.
It is outside this learning pass; a zero count for the report's classes is not a clean release gate.

The sibling audit test was executed under `Rscript --vanilla` with installed ClinicoPath refused
(`ClinicoPath loaded at the end: FALSE`): 89 expectations pass, zero fail/error, one skip for
umbrella-only pending analyses. This rerun does not refresh the previous whole-suite totals.
The fresh-render tests inject `data = d`, transfer the same state object, and call private
renderers. They establish rendering without `.run()` and measure serialized state size;
they do **not** establish a serialize/unserialize round trip, engine dataset reload, or desktop
`.omv` reopening. To test requiresData, use `.createImage()` and a counting dataset source (plots
guide); a desktop save/reopen remains separate evidence. Non-NULL subtitle checks also do not
validate the statistic's numerical value. No analysis backend, schema, module version or
disposition was changed in this learning pass.

**Strengths retained.** The report credits read-only options and client-side presets, declared
dependencies and selective imports, valid render wiring and image dimensions, tame UI compilation,
clean clearWith names, escaped user text and controlled dynamic calls, and removal of dead XSS
helpers. The learning changes do not alter those runtime contracts.

**What to do differently (round 4, jjstatsplot):**

1. **Reconciling a detector against an audited commit tests the detector, not just the code.**
   Running `release_gate.py` on `081a5de` found two real bugs in the gate itself: `_METHOD` skipped
   comma-first R6 methods (3 false `requiresData` hits on `jjpiestats`) and `check_init_row_structure`
   mistook `setVisible(FALSE)` in `.init()` for row scaffolding (hiding `linechart::correlation`).
2. **Never verify a sibling finding by grepping the umbrella.** Marking `arcdiagram` `Remotes:`
   DONE on 2026-08-20 from the umbrella `DESCRIPTION` left the dead remote in `jjstatsplot` across
   two rounds. Every metadata check runs on `--root ../<Module>`.
3. **Never silence a padding check by moving the separator outside `.()`.** Turning
   `.("; split panels...")` into `paste0(x, "; ", .("split panels..."))` turns a flagged padding
   hit into an invisible word-order splice.
4. **R-legal is not jamovi-legal.** A dotted option name (`test.value`) is valid R and breaks both
   `.events.js` and `.u.yaml` `enable:` bindings; `jamovi_a_yaml_guide.md` must teach what breaks on
   both sides.
5. **A round table written before the fixes goes stale the day they land.** This table was
   written on 2026-11-26 ahead of the implement pass, and three rows (state, `clearWith`, `.()`)
   still said "still open" a day after the responses said DONE. After implement, re-read the round's
   rows against the code, not against the responses.
6. **Date the measured tree and name the test boundary.** An audit-build count, a current
   sibling count and a report's earlier test total are different evidence. A private renderer
   with data injected does not exercise requiresData; serialization size is not a round trip.
   Repeated learn passes update the existing table and coverage limits rather than duplicating rules.

### Round 4 (2026-09-16 ClinicoPathDescriptives)

Report `2026-09-16 ClinicoPathDescriptives.md`, audited build 1.0.81 (`f42da2c`), 9 findings
(1 MEDIUM, 7 LOW, 1 INFO). Implement pass closed on 2026-12-06: 8 DONE, 1 standing DEFERRED
(`.run()` length). The earlier reviews covered these themes, but the inherited catalog
was a new consequence of adding catalog distribution. See the [dated verification](#descriptives-verification-on-2026-12-19)
for the current evidence and the distinction between a repeat class and a reverted fix.

| Finding | Rule existed? | Why it recurred | Now enforced by (shipped, 2026-12-06) |
|---|---|---|---|
| `venn` `summary` table built by `addRow()` in `.run()` (MEDIUM) | Yes, §6 | REVERTED: the **same table** as round 2, whose fix cleanup commit `e3696ba86` undid. The `deleteRows()` left in `.run()` hid the duplicate rows without moving them to `.init()` | `check_init_row_structure` WARN: `venn` 0. CPD keeps 1 (`checkdata::patterns`, data-driven rows, read and kept) |
| `dataquality` copies the dataset into `image$state` ×3 (LOW) | Yes, §17 | NO-CHECK for the wrapped form: `plotData <- list(data = as.data.frame(analysis_data))`. The payload check matched a bare name only | indirect payload check, **FAIL** since 2026-12-06 (0 in all five; umbrella 18 debt) |
| Six surplus `requiresData: true` (LOW) | Yes, §15 | The September 9 build predates the surplus check. Later, `benford` kept `true` in the sibling while parked in the umbrella (§29) | `check_requires_data` surplus **FAIL** (0 in all five) |
| `chisqposttest` heatmap reruns the chi-square on every redraw (LOW) | Partly, §15/§17 | No detector can tell a recomputing renderer from a legitimate data route; the heatmap really did read the data, so its `requiresData: true` was *correct* | moved to state (`requiresData: false`); `check_render_state_and_data` WARN covers state + data in one renderer (CPD 1, `categorize::.plot`). Recomputation itself: no static check |
| `.run()` length, `checkdata` ~1,190 lines (LOW) | Known | Standing decision | DEFERRED; trigger recorded in the umbrella `TODO.md` |
| Fragments with a leading space spliced via `%s` (LOW) | Yes, §9 | INSTANCE, and the detector was line-based. `crosstable`'s finalfit note was one `.()` literal hard-wrapped over six lines; its msgid opened with `<br>` and a newline, and no line showed the padding | `check_i18n_padding` reads whole literals, **FAIL** (0 in all five; umbrella 6 → 8 debt once multi-line literals were visible). CPD audit test parses `R/*.b.R` with `getParseData()` |
| Two citations with no `url` (LOW) | Yes, §1 | The same `dichotomizing` key appeared in round 3 jsurvival. Verify each sibling and each `url` separately | `check_refs` missing url **FAIL** |
| Catalog inherited and out of sync (LOW) | Round 2 concerned an absent catalog | OUR-FIX. The updater copied the umbrella catalog without trimming it. During cleanup the format check also flagged eight reordered Turkish templates | `check_i18n_catalog_scope` and `check_i18n_po_formats`. The audit test exercises translated, unnumbered source templates it can format |
| Four `TODO` comments (INFO) | Yes (NO-CHANNEL, every round) | A `TODO` that records a decision reads as an open bug to the reviewer | `check_todo_comments` **FAIL** (0 in all five; umbrella 294 debt); follow-ups moved to `TODO.md` |

**What this round adds:**

1. **Test each warning on a branch that uses the string.** The eight Turkish format warnings
   included seven reachable errors and one numeric swap in an entry the translator missed.
   A mismatch can block release even if the analysis returns. Check the displayed values.
2. **Scan the unit the class lives in.** `.()` padding is a property of a string literal, and
   literals cross lines. A line-at-a-time regex is blind to a hard-wrapped literal in the same way
   the round-8 `setNote` grep missed calls that span lines. Parse (R: `getParseData()`), or match
   the whole literal over the whole file.
3. **A workaround that hides the symptom is the next finding.** `deleteRows()` before `addRow()`
   kept the `venn` table from accumulating rows without fixing its structure, and the reviewer named
   the workaround as the symptom. When a fix needs a cleanup call to work, the structure is still wrong.
4. **A parked analysis drifts in the sibling.** `benford` and `summarydata` were parked in the
   umbrella on 2026-12-06 while still shipped in the submodule. The mirror trimmed their citations,
   `benford`'s shipped `requiresData` lagged the umbrella fix, and a full regeneration would have
   deleted both. Un-park, or say so in the plan, before regenerating. (Both were un-parked back to
   `menuGroup: Exploration` by 2026-12-16; see the follow-up below.)

#### Round 4 (ClinicoPathDescriptives) follow-up (2026-12-17)

`ClinicoPathDescriptives` has since advanced from the 2026-12-06 close (`63bfdcb`) to a local
**1.2.0** candidate (`6fc77a2`, 2026-12-16, 1 commit ahead of `origin/master`, no `v1.2.0` tag —
newest tag `v1.1.6`; 71 files changed across 13 analyses and i18n catalogs). All 14 shipped
analyses now route to `menuGroup: Exploration` in the umbrella (`dccf99e2c`), closing the
2026-12-06 parking risk (`_updateModules.R --dry-run ClinicoPathDescriptives`: `14 analyses, 0 add, 3 update (po/pot), 0 delete, 111 unchanged`).

Replaying the current gate (with the 2026-12-17 i18n detector hardenings) across the audited
build (`f42da2c`, 1.0.81), the already trimmed catalog before its final refresh (`19ee212`), and all five then-current 1.2.0
sibling checkouts plus the umbrella:

| Tree (clean source, 2026-12-17) | Missing citation `url` | Surplus `requiresData` | Indirect `setState` | `render_state_and_data` | `.()` padding | Braced `\u{}` | `po` formats | Catalog unused / missing / json drift | `TODO` comments | Fixed `.run()` rows | Gate blockers / advisories |
|---|---:|---:|---:|---:|---:|---:|---:|---|---:|---:|---:|
| CPD `f42da2c` (1.0.81 audited) | 2 | 5 | 6 | 5 | 3 | 32 | 25 | 29,334 / 0 / 0 | 4 | 1 | 9 / 21 (with braced `\u{}` FAIL) |
| CPD `19ee212` (2026-12-06 before catalog refresh) | 0 | 0 | 0 | 1 | 3 | 32 | 8 | 12 / 14 / 0 | 4 | 1 | 4 / — (subset replay) |
| **CPD `6fc77a2` (2026-12-16; superseded, see the refresh below)** | **1** (`bulmer1979`) | 0 | 0 | 0 | 0 | 0 | 0 | 0 / 0 / 0 (3,577 msgids) | 0 | 1 (`checkdata::patterns`, data-driven) | **1 / 9** |
| OncoPath `af13e3e` (1.2.0) | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 / 0 / 0 (3,416 msgids) | 0 | 1 (`ihcheterogeneity`, data-driven) | 0 / 10 |
| jjstatsplot `0256236` (1.2.0) | 0 | 0 | 0 | 0 | 0 | 0 | 0 | none | 0 | 0 | 0 / 1 |
| meddecide `8e54653` (1.2.0) | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 / 0 / 0 (8,011 msgids) | 0 | 0 | 0 / 5 |
| jsurvival `b277f72` (1.2.0) | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 / 0 / 0 (4,356 msgids) | 0 | 0 | 0 / 4 |
| Umbrella `dccf99e2c` (1.1.6; shipped / debt) | **1** (`bulmer1979`) | 0 / 206 | 0 / 18 | 0 / 3 | 0 / 8 | 0 / 17 | 0 | 1 / 2 / — | 0 / 294 | 2 / 68 | **1 / 17** |

#### Classification of the nine Descriptives findings

The disposition belongs to the September report. RECURRED refers to a class seen in earlier
reviews, sometimes in another module. For a prior PARTIAL or DEFERRED, the table names that
status explicitly. The preceding table preserves the December 17 counts. The last column
below uses the December 19 checks. Counts can change when the detector changes.

| Finding and disposition | Recurrence and root cause | Audited build `f42da2c` and subsequent history | CPD `78ac10f` on 2026-12-19 |
|---|---|---|---|
| 1. MEDIUM • `venn` summary rows • DONE | REGRESSION / REVERTED, NO-CHECK | Round 2 said “All five tables now build their row structure in `.init()`”. Umbrella `89f0045b7` → `e3696ba86` and CPD `fd9b3b3` → `5097717` reversed the scaffold. `0bc806c` added `deleteRows()`. `5554076` restored the scaffold. | §6. The static row check misses the audited loop index. After a `show_ggvenn` change, restored keys `var1,var2,var4` retained counts `2,1,2`. The audit test separately checks repeat runs and blank pending cells. |
| 2. LOW • `dataquality` stored three selections • DONE | RECURRED class / NO-CHECK | The wrapped frame predates the round 3 jsurvival finding (CPD `e864b21`). The indirect check now finds all three, plus `outlierdetection` and two `venn` sites. It misses `mydata2`. | §17. Zero heavy payload hits. The sibling test compares 200 and 2,000 rows. Three restored images each read the data once, then released it. |
| 3. LOW • Six surplus `requiresData` flags • DONE | RECURRED class / INSTANCE, UMBRELLA-SCOPE | Round 3 jsurvival “Removed `requiresData: true` from all 29 images”. The surplus check (`777424adf`, September 15) postdates the September 9 build. Five surplus hits were `benford`, `outlierdetection` and the three in finding 2. A separate state-plus-data check caught four `venn` guards and `categorize`. | §15. Zero missing, surplus or mixed-route hits. Six restored images drew with zero reads. `Tumor grade` survived. The four obsolete `outlierdetection` key and size assertions at `6fc77a2` were updated by `1a27eb2`. |
| 4. LOW • `chisqposttest` recomputation • DONE | RECURRED / INSTANCE | Round 1 named `alluvial`. A renderer genuinely using the dataset can still repeat a calculation. Only a targeted comparison establishes agreement. | §17. Restored `stdres` and `critical` matched the oracle. Three redraws took zero reads. The [plot check](jamovi_plots_guide.md#checking-a-restored-heatmap) also tests the stars on each tile. |
| 5. LOW • Long methods • DEFERRED | NO-CHANNEL / standing decision | Round 2 DEFERRED. The reviewer estimated 43. Counting all `FUNCTION` expressions spanning more than 120 physical lines in 14 backends gives 40/511 at `f42da2c`, 42/539 at `63bfdcb`, 60/708 at `6fc77a2` and 60/704 at `1a27eb2`. | §2. 57/711 by the same parse, including `checkdata::.run` at 1,518 lines. Split by responsibility during planned feature or bug work. No length gate. |
| 6. LOW • Translated fragments • DONE | RECURRED / INSTANCE, NO-CHECK | Round 2 said “No spliced `.()` fragments remain anywhere in the file.” `0247c20ff` / CPD `c85f05b` then wrapped two padded `checkdata` literals. The third hit was a multiline `crosstable` note. The newer check also finds `checkdata`'s trailing `%s` at line 1853. | §9. Zero padding, attached sentences or direct splices. The indirect `checkdata` and `dataquality` cases at `6fc77a2` were repaired in `1a27eb2`. Five more `dataquality` and `outlierdetection` fixes reached `5d97c4c`. |
| 7. LOW • Two missing citation URLs • DONE | RECURRED / INSTANCE, UMBRELLA-SCOPE | Round 3 jsurvival also named `dichotomizing`. CPD added its URL at `33d208f` (September 16). `AltmanRoyston2006` still had only a DOI there. Its URL arrived at `fb4480b` (November 23), after umbrella `7e95b90f2`. `bulmer1979` was a separate recurrence at `6fc77a2`, fixed at `1a27eb2`. | §1. 79 defined and cited, zero missing URLs, incomplete or dangling entries. `5d97c4c` also quoted `visdat` page 355. This checks source fields only. |
| 8. LOW • Inherited catalog • DONE | REGRESSION / OUR-FIX, WARN-SKIMMED | Round 2 CPD deferred the absent catalog. `99779adfe` introduced copying for meddecide. `fd5c3b5ec` enabled CPD and `4df9104` received the copy. Mismatched formats fell from 25 to 8 at `19ee212` and zero at `63bfdcb`. | §9. 3,757 keys, zero unused, missing extracted R literals, Turkish JSON differences or umbrella sync warnings. [Runtime checks](#descriptives-verification-on-2026-12-19) found English fallback despite these zeros. |
| 9. INFO • Four open code comments • DONE | NO-CHANNEL / prior PARTIAL | Round 2 left “12 TODOs” open. The detector finds all four audited comments at `f42da2c` and `19ee212`. Three remained after the `checkdata` promotion. | §18. Zero shipped markers. `TODO.md` holds the remaining tasks, including finding 5. |

**Verification and release-readiness summary at `6fc77a2` (2026-12-17, learn mode — no runtime fixes applied):**

- `submodule_smoke.R`: `RESULT ClinicoPathDescriptives PASS (0 findings, 919 functions scanned)`. `check_test_namespaces.R`: `3 R test files; 0 foreign umbrella resolutions`. `check_state_guards.py` (0), `theme_safe_html.py` (0), `check_uyaml_duplicate_names.py` (OK).
- Sibling test suite (`Rscript --vanilla`, installed `ClinicoPath` refused, `ClinicoPath loaded at the end: FALSE`): `test-zzz-dependency-declaration.R` `5 pass, 0 fail`; `test-clinicopath-descriptives-audit.R` **`318 pass, 7 fail, 0 err, 0 skip`** — 1 real regression (`bulmer1979` missing `url`), 4 stale state-key/size assertions (`outlierdetection` added `row_id`/`row_id_is_orig`), and 2 stale option assertions (`vartree::text2` now requires `pattern = TRUE` matching `.u.yaml`/`r.yaml`; passes `nrow = 3, sum(n) = 5` with `pattern = TRUE`).
- **Release blockers / hazards at `6fc77a2` (1-3 closed at `1a27eb2`):** (1) `bulmer1979` missing `url` (gate FAIL); (2) `NEWS.md` has no `1.2.0` heading (newest `1.1.6`; `.github/workflows/release.yaml`'s `awk` extraction outputs **0 lines** and would tag `v1.2.0` with `"Release 1.2.0."` — same on OncoPath, meddecide, jsurvival 1.2.0); (3) `build/R4.6.0-arm64-macos` ships `RhpcBLASctl` with an unresolved AGPL declaration (`check_license` WARN); (4) desktop `.omv` save/reopen, resize, clipboard/SVG export, and interactive jamovi UI rendering remain outside R-side ProtoBuf verification.

#### Refresh at `1a27eb2` (2026-12-17, later the same day)

The December 17 comparison started at `6fc77a2`. An implement pass followed and was committed the same evening
(`ClinicoPathDescriptives` `1a27eb2`, umbrella `f7c03f99b`). Everything below was re-run on
`1a27eb2`, clean tree, `Rscript --vanilla`, `ClinicoPath` and `bigutilsr` refused in the suite.

| Open at `6fc77a2` | At `1a27eb2` |
|---|---|
| Gate 1 blocking / 9 advisory | **0 / 2** (`checkdata::patterns`, data-driven, and two third-party HTML tables), plus the new translation-sync WARN below |
| `bulmer1979` without `url` | closed; 79 defined, 79 cited, 0 dangling |
| Audit suite 318 pass, 7 fail | **387 pass, 0 fail, 0 skip** (audit 382, dependency guard 5) |
| `NEWS.md` without a 1.2.0 heading | the `release.yaml` extraction returns 39 lines; non-empty in all five siblings |
| `RhpcBLASctl` AGPL in `build/` | gone with `bigutilsr`; the base-R OGK distance equals `bigutilsr::dist_ogk()` (difference 0) on 40 simulated datasets with planted outliers and on tied, collinear and n = 6 data, and stops with the same error on a half-zero column |
| Notices: 2 presentations, 6 bare prefixes | **native 13**, 0 dual, 0 bare by the then-current detector. See §13 for the panels that check missed |
| Nested "Not assessed" reason, dash-split bullet | closed; `checkdata` shows no nested marker under the pseudo-translator |
| Methods over 120 lines 60/708 | 60/704; `checkdata::.run` 1,392 → 1,518 (its prose is now wrapped). Standing DEFERRED |
| Turkish 2,565 of 3,577 | 2,801 of 3,796 (73.8%); `i18n_carry_translations.py` reads 0 to review from `6fc77a2` and **760 from `63bfdcb`**, so quote the base with the count |

Notice lifecycle: each of the 13 analyses ran a warning input, a clean input and the warning input
again, each restored from the previous ProtoBuf into a fresh instance. Every restored run showed
exactly the notices of a fresh run. Desktop save and reopen was not exercised.

**What this refresh adds:**

1. **A regex over YAML had a blind half.** `check_refs` read `refs:` lists only, so the scalar form
   (`refs: tableone`) was never counted: 30 shipped scalars (CPD 10, meddecide 3, jsurvival 17), and a
   dangling one would have passed a FAIL gate. The clue was its own output, "79 defined, 75 cited",
   printed beside a clean verdict. It walks the parsed YAML now; 0 dangling in all six trees.
   When a gate prints two numbers that should agree, explain the difference.
2. **A translation written only in the sibling is lost at the next regeneration**, without an error.
   The rule was prose (220 entries in round 8) and it happened again: CPD `Total Observations: {n}`,
   OncoPath `Group Variable`. `check_i18n_umbrella_sync` (WARN) names them.
3. **An empty probe is not a pass.** `crosstable` and `summarydata` first "passed" the notice cycle
   with no notice in either state; both were repeated with an input that warns.
4. **The pseudo-translator still finds fragments inside sentences** that no static check sees:
   `dataquality.b.R` puts a translated "numeric" and "proportion" into the middle of a sentence, and
   `outlierdetection.b.R` a translated "your dataset of %d observations". A static prototype missed all
   three and returned about 100 mixed hits in the other modules, so none was added. A label or a
   `{title}: {detail}` pair filling a placeholder is fine; a word that needs a case ending is not.
   *Closed the same day, committed in CPD `5d97c4c` on December 19.* Tracing translated values through the R parse tree (a variable
   assigned from `.()` that reaches another `.()` template) listed 73 fills in CPD and two sites the
   pseudo-translator run had not reached: "no" in `dataquality`'s constant-variable advice (Turkish
   showed "yok" inside an English sentence) and `{methodDesc}.{samplingCaveat}` in `outlierdetection`.
   A run only shows the branches it enters. The sentence-after-a-full-stop shape is a check now.
5. **A learning table ages within hours.** Name the commit in each "current" claim, and re-run before
   repeating it.

#### Descriptives verification on 2026-12-19

The [nine findings](#classification-of-the-nine-descriptives-findings) still have eight DONE
responses and one DEFERRED. The reviewed build was **1.0.81**. The local **1.2.0** source
(`../ClinicoPathDescriptives` at `78ac10f`) has no local `v1.2.0` tag. The release workflow's
`NEWS.md` extraction returned 68 lines. These are source checks only.

- Using the gate at umbrella `1c8c8bd6a`, CPD, OncoPath `2efd499`, jjstatsplot `e9c85cc`,
  meddecide `bba8a19` and jsurvival `a8aa0b9` each returned **0 blocking, 0 advisory**.
  CPD's earlier two advisories disappeared for different reasons. The counter check now
  excludes conditional rows (`6cc752ee5`), while `5d97c4c` changed the two HTML grids to Tables.
  The same row check also returns zero on the faulty `f42da2c` loop. Keep the runtime test.
- The umbrella had **0 blocking, 8 advisory**. Its warnings covered release notes, build
  licenses, imports, remotes, unused and missing catalog keys, menu icons and untranslated
  prose. Run `python3 tools/release_gate.py` there and add `--root ../<Module>` for a sibling.
  Passing the umbrella itself to `--root` sets `FULL`. Then `_file_shipped()` counts even parked
  files as shipped. The 294 comment hits in that invocation belong to promotion debt.
- `Rscript --vanilla` ran 498 audit and 5 dependency assertions with zero failures, errors,
  skips or warnings. `ClinicoPath` stayed unloaded. The separate installed smoke check scanned
  912 functions with zero findings. The additional R probe serialized and read the results
  through RProtoBuf and restored them on fresh instances before `.createImage()`. UpSetR emitted
  three ggplot2 deprecation warnings. Desktop save, reopen and export were outside these checks.
- The audit counted 31,691 `msgid` lines including the header. The gate counts 31,690 keys,
  29,334 unused at `f42da2c`. At `19ee212` it found 12 unused and 14 absent shipped R literals.
  The reviewer's 549 came from a different inventory. The gate's normalized literal scan returned
  zero missing on `f42da2c` and cannot reproduce that figure.

**Which of the eight Turkish format findings affected output?** Nine runs per revision used
each sibling archive's own `inst/i18n/tr.json` through jmvcore 2.7.38. At `19ee212` seven
configurations hit seven different errors (six `%d`, one `%g`). Two controls returned normally.
All nine returned at `63bfdcb` and `78ac10f`. Check the output as well as the return status.

| Fixture | What the replay established |
|---|---|
| `chisqposttest`, counts (54, 6), (30, 30), (6, 54) | Default, no post hoc, and copy-ready sentences each reached a different bad template. Fisher with no post hoc was the control. |
| `crosstable`, 40 rows | One remaining group and both Bonferroni summary branches failed. At `78ac10f` both adjusted summaries end in English. |
| `venn`, three sets with ggVennDiagram | The unsupported triangle reached the broken warning. The circle returned normally. |
| Separate power helper | Direct formatting swapped two numbers in the eighth entry. The catalog stored literal `\u{3B1}` while R requested α, so the helper returned English at both earlier revisions. At `78ac10f` it showed Turkish with power 37.8% and α 0.05 for `.checkPower(40, 2, .05)`. |

**Open translation coverage.** `msgfmt -c` passed for both catalogs. Turkish contains 2,768
translated and 989 untranslated entries. We confirmed **12 distinct English messages** in
the tested Turkish outputs. Other branches may contain more.

| Output | Empty translations seen at `78ac10f` |
|---|---|
| `crosstable` adjusted summaries | 2 sentences, with and without a significant difference |
| `reportcat` data completeness | 2 missing-rate sentences and 4 exclusion messages, singular and plural |
| `venn` warning plot | 4 English bullets under Turkish headings when `show_ggvenn` is enabled with five sets |

`i18n_carry_translations.py --base 1a27eb2` showed only the four exclusion messages changed
at `78ac10f`. The other eight keys were already empty at that base. Using `--base 63bfdcb`
included all 12 among 754 REVIEW entries. Both comparisons had zero to carry and zero
obsolete duplicates. The [translation probe](jamovi_i18n_guide.md#checking-translated-output-in-the-sibling)
isolates these branches. The follow-up concerns translation coverage, separate from the
original catalog distribution fix.

### Round 5 (2026-09-22 OncoPath)

| Finding | Rule existed? | Why it came back |
|---|---|---|
| Red ERROR before the user has configured anything; fatal via a banner (MEDIUM) | Yes, twice — R1 raised the fatal half, R2 the empty-state half, both marked DONE | INSTANCE, and OUR-FIX. R2's fix moved the banners into a new `notices` channel and re-created them there (`0dbd3d348`); `48b8edb13`, **one day before this audit**, fixed `swimmerplot` alone and wrote the reasoning the reviewer quoted back at us, without sweeping. No detector either time. Now §25, and a measured reason the gate is not on yet. |
| Reference tables drawn as HTML, not `Table` (MEDIUM) | No | NO-RULE. `theme_safe_html.py` cannot see them — the sites use `#ddd` borders and an `rgba(…,0.06)` header, and the script only flags opaque backgrounds. The sweep found **97 shipped blocks, not 2**. Now §26. |
| Notices: the reviewer corrects *their own* advice (LOW) | Yes, §13 — and §13 was half wrong | **WRONG-DONE, and the channel worked.** R4's remedy (a breadcrumb the reviewer can read) succeeded exactly as designed: they read it and answered. What failed was its content — three words, `no native notice element`, generalising a verified `.r.yaml`-schema fact into a claim about the platform. The underlying "Notice cannot be serialized" was inferred once in 2025-11, six weeks *before* the incident it explains, and never tested. See §13.4. |
| `stringr` declared, unused (LOW) | Yes, §10 | WARN-SKIMMED + OUR-FIX. `check_unused_imports` fired and named **two** packages — `psych` as well, which the reviewer missed. Our own rework (`8570f416f`, three days earlier) removed the last `str_to_title()`. Two standing written claims are now false: `R/zzz_imports.R` says "Every package below IS used … Do NOT prune them" and `_updateModules_config.yaml` repeats it naming `psych` and `stringr`. |
| `NEWS.md` has no 1.0.83 heading (LOW) | Yes, §1 + `check_news` | WARN-SKIMMED — and the check was **wrong**, not merely weak. It warned on four-component dev builds the release workflow never publishes, so all five modules sat permanently red and the one module about to ship a placeholder was invisible. Now the check mirrors the workflow's own cascade: 5/5 red → 1/5. |
| Module describes itself inconsistently (LOW) | No | NO-RULE, and UMBRELLA-SCOPE for the RECIST half: the careful wording was added where we author (`jamovi/waterfall.a.yaml`, `0000.yaml`) and never reached `DESCRIPTION` / `README.md`, which the updater does not write. Now §27 and three gate checks. |
| Long functions (LOW) | Known | Deferred, by the standing decision recorded in R2, R3 and R4. |
| `waterfall` `requiresData: true` is correct (INFO) | Yes, §15 | **Closed the right way.** Our R4 rejection lived in a breadcrumb in `jamovi/waterfall.r.yaml`; the reviewer read it and agreed on the record. The remedy for NO-CHANNEL works. |

**What to do differently (round 5):**

1. **A WARN that is red everywhere is a broken check, not a known problem.** `check_news` was
   5/5 red because it asked the wrong question. Before adding hits to the backlog, confirm the
   check's question matches the thing that actually breaks — here, what the release workflow
   publishes.
2. **When a suggestion is rejected, write down the narrow fact, not the general one.** `type:
   Notice` does not compile is verified and narrow. *No native notice element* is a claim about
   the platform, and it was wrong. A breadcrumb is read by someone who knows more than we do.
3. **An inferred cause must be labelled as inferred.** The 2025-11 claim was written into
   `CLAUDE.md` as mechanism six weeks before the incident it explains, then cited as authority by
   six later write-ups, none of which tested it. Cost: 80 hand-rolled helpers and 1,408 call
   sites, replacing an API that worked.
4. **Fixing the third instance is not sweeping the class.** `swimmerplot` was fixed one day
   before the audit that found the same shape in two siblings — and the audit missed
   `swimmerplot`'s *own* second instance.

### Round 6 (2026-09-16 meddecide, closing pass)

| Finding | Rule existed? | Why it came back |
|---|---|---|
| `prune_imports` deleted five packages `agreement` calls | §19 (partly) | §19 covers a tag leaving WITH a re-routed analysis. Nobody had written the inverse: the analysis leaves, its packages look unused, and the delete order outlives the routing. |
| Audit test errored on an absent analysis | no | The test's analysis list was a hard-coded snapshot of membership. No rule said membership is derived, not recorded. |

Both are one mechanism, now §29. Neither was a shipped defect: `prune_conflicts()` stopped
the first at plan time and the second only broke a test. What they cost was a day of
reading a clean module as a broken one — the gate said `6 unused Imports`, which looked
like a closed finding regressing, and the suite said eight failures, which looked like
code. Both were reporting a `menuGroup` suffix.

The lesson is narrower than "be careful": a measurement taken while an analysis is parked
is not a measurement of the module. Check the routing before believing the instrument.

### Round 7 (2026-10-23 OncoPath, release 1.1.2)

The report arrived in the library's "1.1.2 is on its way" email, so every finding below shipped.
Both round-5 MEDIUMs held; nothing was above LOW.

| Finding | Rule existed? | Why it came back |
|---|---|---|
| No `NEWS.md` heading for 1.1.2 (LOW) | Yes: §1, `check_news`, and an OncoPath audit test | **RECURRED, WARN-SKIMMED.** Three instruments flagged it (the gate's WARN, the module's own test and the red "R validation" run on the release commit); none can stop `release.yaml`, which runs on push, does not wait for validation, and falls back to a placeholder. Swept: meddecide 1.1.2 and jsurvival 1.1.1 shipped the same placeholder, both as *Latest*. |
| Failing-test output and personal config committed; two bad tests (LOW) | Conventions forbade breadcrumbs in user-facing files; no check | **NEW + OUR-FIX.** Our round-5 remediation wrote the README/DESCRIPTION breadcrumb test and the `NEWS.md` breadcrumb. `.claude/settings.local.json` was tracked in all five siblings, not one. Now §14 and `check_artifacts` / `check_review_breadcrumbs`. |
| All-caps notice titles, mixed spellings, list casing (LOW) | §12 covered controls and CollapseBoxes, not notices or `List` titles | **NEW, NO-RULE.** Swept: caps in 3 of 5 modules, mixed spelling in all five. Now §12 and `check_label_case`; spelling waits for a project decision. |
| Notices hand-styled two ways (LOW) | §13 | **NO-CHANNEL worked; WRONG-DONE content again.** The reviewer read the breadcrumb and answered it. Our reason ("accumulates across runs") was never run, and an experiment shows the opposite (§13.6). The other reason (no title in a Notice) is accepted. |
| `diagnosticmeta` panel mostly ungrouped (LOW) | §12 said "collapsed `CollapseBox` groups", nothing about where | **NEW, NO-CHECK.** Now `check_collapsebox_nested`; it finds exactly the reviewer's one site. |
| `waterfall` description points to an unshipped analysis (LOW) | §27 covered agreement between files, not promises | **NEW.** Now §27 and `check_forward_refs`, which also finds `crosstable`. |
| Long functions, the largest grew (LOW) | Known | DEFERRED, standing decision. The reviewer's next concrete step: lift `diagnosticmeta` `.run()`'s input cleaning (about lines 456–613) into `.prepareMetaData()`. |

**What to do differently (round 7):**

1. **A WARN is only read if someone runs the gate before the bump.** `check_news` was right twice
   and ignored twice; the release workflow publishes on push and never sees it. Run
   `release_gate.py --root <sibling>` before changing `Version:`, and treat a `NEWS.md` WARN there
   as blocking.
2. **A retraction is new code; measure it as such.** Round 5 replaced one unmeasured mechanism
   with another in the same paragraph. Any sentence of the form "X happens because Y" in a response
   or breadcrumb needs a run behind it, or the word *inferred*.
3. **Tests written to close a finding are code under review too.** Two of the three failing tests
   asserted bookkeeping and wording, not behaviour.
4. **Sweep the reviewer's finding across all five siblings before answering.** The reviewer saw
   one tracked `settings.local.json` and one placeholder release; there were five and three.

### Round 8 (2026-10-23 meddecide, release 1.1.2)

Another "on its way" email, so everything below shipped. Every item from 2026-07-13 held. The new
fact is scope: this was the first round to read the options panels and the results as a user
meets them, and `release_gate.py --root ../meddecide` on the audited build (073714f) said
**0 blocking, 1 advisory** — none of the 20 findings was visible to any detector.

| Finding | Rule existed? | Recurrence · why |
|---|---|---|
| Four tables drawn as HTML (HIGH) | §26 (round 5) | **INSTANCE, NO-CHECK.** Round 5 counted 47 meddecide blocks and specified a detector; nothing was built and only OncoPath's two sites were fixed. Now `check_html_tables`. |
| Hidden/blanked on failure (MEDIUM) | §5 (round 2) | **RECURRED, NO-CHECK** (a grep judged by eye). Three new shapes; the reviewer's mechanism is half wrong (§5 Round 8). Now `check_error_presentation`, blind to hide-until-filled. |
| Rows in `.run()` (MEDIUM) | §6 (round 1) | **RECURRED, fourth meddecide round.** The check is blind to computed keys and said 0 for 8 tables. Runtime test only (§6). |
| Variable boxes buried (MEDIUM) | §12 said "variables first" | **NEW (scope).** `check_variables_first`. |
| Level typed as text (MEDIUM) | none | **NEW.** `check_level_as_string`. |
| Number lists as strings (MEDIUM) | none | **NEW.** `check_number_list_strings` (open-ended lists waived by comment). |
| Presets override visible controls (MEDIUM) | none | **NEW**; our own comment described the defect and we answered it with a notice. No detector. |
| Hand-built notices (LOW) | §13 | **NO-CHANNEL + INSTANCE.** The retracted serialisation reason survives in 53 comments across four siblings (`check_notice_myths`). Native Notice still waits on the feature request drafted in round 7. |
| Guidance above results (LOW) | §25 | **NEW sub-shape** (help outside the empty state). `check_default_guidance`. |
| Raw rows in image state (LOW) | §17 | **NEW sub-shape, detector blind** (name-based). Runtime size check (§17). |
| No `clearWith` on display toggles (LOW) | R4 MD, DONE | **Reviewer error.** Every table named — `decision` `cTable`/`nTable`/`ratioTable`, `lassologistic` ×3, `agreement` `irrtable`/`krippTable` — has a `clearWith` placed after `columns:` that excludes the toggles; in the parsed YAML 0 of 53 `agreement` tables lack one, not 49 of 62. The blink, if real, comes from `.run()` rows (§6). Read the parsed tree before accepting a "missing key" finding. |
| Failed sub-analyses as footnotes (LOW) | none (our own TODO named it) | **NEW.** `check_setnote_errors`: 102 in `agreement`, where the reviewer's line grep saw about 30 — the calls span lines. |
| Free-text fields echoed (LOW) | none | **NEW**, plus a missing `enable:` in `decision`. No detector. |
| Panel grouping (LOW) | §12 (round 7) | **RECURRED class, new modules.** `check_uyaml_structure` covers the mechanical part (duplicated ComboBox `options:`, childless Title Case Labels). |
| `agreement` controls and 15 empty headings (LOW) | §11 (round 2 named two) | **INSTANCE.** `check_empty_preformatted`. |
| `plotTheme` over `ggtheme` (LOW) | §23 | **NEW sub-shape.** `check_plot_theme_option`. |
| Labels, casing, spelling (LOW) | §12 (round 7) | **RECURRED** for case/synonyms; the British spellings the reviewer read were swept the next day (a71b5c0). `check_label_notation` covers R notation, "Explain…", bare eponyms. |
| Numbers as text (LOW) | §6 "Related" | **RECURRED.** `check_text_number_cells`. |
| `style: list` (INFO) | none | Optional polish; no rule. |
| Six TODO markers (INFO) | standing | DEFERRED except `enhancedROC.b.R:2344`: a predictor named like `<LOD` displays blank in 18 tables, because table cells are HTML-parsed (memory `reference_table_cells_titles_are_html_parsed`). That one is a bug. |

**What to do differently (round 8):**

1. **The gate only knows the questions we were asked.** A clean gate on a module the reviewer then
   reads in a new way is expected, not reassuring. When a round opens a new dimension (panels,
   results), add a detector per class the same day, reconciled with the reviewer's list.
2. **A specified detector is not a detector.** §26 had a measured spec for six weeks and the class
   came back as a HIGH.
3. **The reviewer also makes reading errors.** The `clearWith` finding is wrong at every named site,
   and the `setContent()` half of the hidden-results mechanism contradicts jmvcore's source. Check
   the parsed YAML and the jmvcore source before accepting a mechanism — and say so in the code.
4. **A comment is the position the reviewer reads.** Correcting `CLAUDE.md` did not correct 53
   copies of the old reason.

---

### Round 9 (2026-11-20 jsurvival, release 1.1.5)

A third "on its way" email. Every finding from 2026-09-15 was closed, and the reviewer said the
module "keeps getting noticeably tighter between audits". Six findings, one HIGH, and for four of
the six the gate on the audited build (daefb1e) read 0.

| Finding | Rule existed? | Recurrence · why |
|---|---|---|
| Tables as HTML or printed text (HIGH) | §26 (rounds 5 and 8) | **RECURRED in a third module; OUR-FIX + INSTANCE.** Measured on the nine backends: the check counted 11 methods at `7e95b90f2^` and 0 at `7e95b90f2` (2026-11-07), the commit in which nine methods named `...Guide` first appear. In the audited build two of the nine still drew grids of computed values; the name alone exempted them. The recode helper lives outside `R/*.b.R`, which was all the check read, and a printed `cox.zph` had no rule at all. |
| Hand-styled banners (LOW) | §13 | **RECURRED by standing decision**, DEFERRED by the maintainer. The quoted comment is **NO-CHANNEL**: it still gave the retracted reason, in a wording the check did not match. |
| Untranslated text (LOW) | §9 covered the shape of `.()` strings only | **NEW sub-class, NO-CHECK.** Now `check_untranslated_prose`. DONE 2026-11-23: panels, recode caveats and every value-built sentence are templates (`.pasteT`), and the module's Turkish catalogue has no empty entry. |
| Rows in state, dataset read for a label (LOW) | §17 (round 3 PARTIAL, closed 2026-10-30) | **RECURRED, INSTANCE.** Round 3 fixed the two analyses it named. The check that was then promoted to FAIL cannot see a payload passed as a variable. Now two WARNs. DONE 2026-11-22; `survivalcont` had the same shape under a name the check did not know. |
| Long methods (LOW) | standing | "Much improved"; the standing deferral. |
| Two unreachable branches (INFO) | §11 | **RECURRED class, no detector** (a branch selected by an argument every caller passes as a constant is not mechanical). The `reject()` argument order in it is **NEW**: `check_reject_positional` (a FAIL since 2026-11-22). PARTIAL: the maintainer keeps the branches for R-side development; the message is fixed and a breadcrumb says the branches are intentional. |

**What to do differently (round 9):**

1. **An exemption keyed on a name is a door.** One commit took the jsurvival count from 11 to 0 by
   moving every `<table>` into a method whose name ends in `Guide`, a word on the exempt list. Judge by content wherever content can be judged, and when a count falls to 0 between
   rounds with no recorded sweep, find out how before believing it.
2. **A detector's glob is part of its claim.** `R/*.b.R` is not the module; the most-copied block
   in jsurvival was built by a file-level helper.
3. **Look for the native element that already shows it.** One of the four grids repeated an
   existing Table row for row; the fix was a deletion.
4. **Read the object, not its `print()`.** A result parsed back out of printed text has lost its
   numbers before it reaches the page.
5. **The reviewer's site list can include a clean site.** Two of the state sites named for
   `oddsratio` hold no rows. Section 18 round 8 lesson 3 again: read the audited build.
6. **A name list is still a name.** After a detector is reconciled with the reviewer's list, read
   the sibling analyses for the same shape under other names (`survivalcont`'s `cutoffdata`).
7. **Measure the claim you are about to rely on.** "A three-column frame" had five columns.
8. **What is shown is decided in code.** A `visible:` expression sees options only; `.run()` may
   override it with `setVisible()`. Run the umbrella tests that read `$state` for the analysis
   after changing what a state holds; the module's audit test alone did not catch this.
9. **Wrapping text exposes it.** Checks that read only `.()` strings (spelling, padding, brackets)
   start to apply the moment a literal is wrapped, and a test that calls a private method detached
   from its object breaks when the method gains `.()`.
10. **Code kept on purpose needs a line that says so.** The two branches the reviewer called
    unreachable are kept by maintainer decision; without a breadcrumb the next round, or the next
    cleanup, raises or removes them again.

### Round 10 (2026-12-05 jjstatsplot, release 1.1.9)

A fourth "on its way" email (report dated 2026-12-03, commit `cfe895f`, email received 2026-12-04).
The reviewer credited the earlier work on correctness, export, state, `requiresData`, `clearWith`,
imports, citations and presets in "What's Already Working Well". Eight findings remained
(1 HIGH, 1 MEDIUM, 6 LOW), focused on result presentation, UI polish, and icon metadata.

| # | Finding | Class | Recurrence | Root cause | Detector (audited `cfe895f`) | Docs updated |
|---|---|---|---|---|---|---|
| 1 | Raincloud HTML tables (HIGH) | Tabular data as HTML (§26) | RECURRED (4th module: OP, MD, JS, JJ) | WARN-SKIMMED, INSTANCE (`advancedraincloud` migrated, `raincloud` deferred) | `check_html_tables` (existing WARN): **3/3 methods, 4/4 tables exact** (`raincloud`) | §2, §18, §26; tables guide |
| 2 | Four notice systems, mostly bypassing `jmvcore::Notice` (MEDIUM) | Notice consolidation & bare severity prefixes (§13) | RECURRED (escalated LOW → MEDIUM) | NO-CHANNEL (draft feature request unfiled), INSTANCE, NO-CHECK (bare 1–2 word prefixes < 4-word threshold) | `check_notice_channels` (new WARN): **3 presentations** (`html 10, native 3, preformatted 7`), **3 dual-channel** (`jwaffle` + `jjridges`, `jjscatterstats` missed by reviewer), **21 bare prefixes** across 7 analyses | §1, §2, §13, §18; notices guide; commands/skills |
| 3 | `jamovi/icon.svg` not declared in `menuIcons:` + duplicate `inst/jamovi/icon.svg` (LOW) | Ribbon icon metadata (§30) | NEW | NO-RULE, NO-CHECK (all 5 siblings + umbrella affected) | `check_menu_icons` (new WARN): **2/2 issues exact** in JJ; 5/5 siblings + umbrella hit | §1, §2, §18, §30; module patterns guide; commands/skills |
| 4 | Numeric summary values sent as `type: text` (LOW) | R-formatted numbers in text columns (§6) | WRONG-DONE (R2 `2026-08-18` explicitly left the column split open) | NO-CHANNEL (partial fix marked DONE without a breadcrumb) + NO-CHECK (`check_text_number_cells` was single-line only and missed `.fmtNum()`) | `check_text_number_cells` (upgraded WARN): **6/6 cells exact** (`linechart:647, 650, 653`, `lollipop:895, 898, 901`), 0 in OP/CPD/MD/JS | §1, §6, §18; tables guide; commands/skills |
| 5 | Translatable sentences spliced from fragments + 3 unwrapped `statsplot2` notes (LOW) | Spliced `.()` fragments & untranslated prose (§9) | RECURRED (3rd JJ round: R2, R4, R10; `jjpiestats` splice added in `3c1825d` after R4) | INSTANCE, NO-CHECK (`paste()`/`ifelse()` carry no interior space, so `check_i18n_padding` read 0) + WARN-SKIMMED (`statsplot2` already flagged by `check_untranslated_prose`) | `check_i18n_splices` (new WARN): **7/7 sites exact** (`jjarcdiagram:1220,1249,1250`, `jjpiestats:297,299,302`, `lollipop:1200`); `check_untranslated_prose` flags `statsplot2::.generateExplanationMessage (23)` | §1, §2, §9, §18; i18n guide; commands/skills |
| 6 | Control labels: Title Case (~90) and R package names (`ggpubr`, `theme_minimal`) (LOW) | UI label case & implementation jargon (§12) | Title Case: RECURRED (R2 swept `.u.yaml` only); package names: NEW sub-class | INSTANCE + NO-CHECK (inherited `.a.yaml` `title:` unchecked) + TAUGHT (`jamovi_a_yaml_guide.md` showed Title Case `title:`; `check_collapsebox_titlecase` condoned `(ggpubr)`/`(visdat)`) | `check_control_sentencecase` (new WARN): **10/10 analyses, 90 labels**; `check_label_notation` (extended WARN): **30 package/theme hits** (incl. `.r.yaml` `ggpubr` titles; `ggstatsplot` exempt) | §1, §2, §12, §18; a.yaml & u.yaml guides; commands/skills |
| 7 | `Cramér's V` missing its accent in 2 files / 3 sites (LOW) | Accented statistical eponyms (§12) | NEW sub-class | NO-RULE, NO-CHECK (`check_label_notation` checked only non-possessive `Fleiss`/`Cohen kappa` inside `.()`) | `check_label_notation` (extended WARN): **3/3 exact** in JJ (`jjsegmentedtotalbar.r.yaml:215`, `statsplot2.b.R:349,:354`), plus OP 1, CPD 1 | §1, §12, §18; i18n & u.yaml guides |
| 8 | Function lengths keep growing (~80+ >120 lines; `.plot()` ~690) (LOW) | Maintainability (§2) | Recurring observation, standing DEFERRED | Revisit along existing phase boundaries during feature or bug-fix work | Historical scan reported 84 methods >120 lines on `cfe895f`. See the later matched parse-based comparison below. | §18; `recurring-classes.md` |

**Dated sibling sweep (2026-12-05, after adding/upgrading Round 10 checks; all new/upgraded checks WARN):**

| Tree (HEAD at 2026-12-05) | `html_tables` | `notice_channels` (kinds / dual / bare) | `menu_icons` issues | `text_number_cells` | `i18n_splices` | `control_sentencecase` (analyses) | `label_notation` (pkg / theme / eponym) |
|---|---|---|---|---|---|---|---|
| `jjstatsplot` (`cfe895f`) | 3 | 3 / 3 / 21 | 2 | 6 | 7 | 10 (90 labels) | 33 |
| `OncoPath` (`6466ec6`) | 0 | 1 / 0 / 0 | 2 | 0 | 0 | 0 | 1 |
| `ClinicoPathDescriptives` (`ebdebad`) | 11 | 2 / 0 / 6 | 2 | 0 | 2 | 0 | 25 |
| `meddecide` (`a73b89c`) | 0 | 3 / 0 / 0 | 2 | 0 | 0 | 0 | 0 |
| `jsurvival` (`c6207cb`) | 0 | 1 / 0 / 0 | 2 | 0 | 0 | 6 (40 labels) | 2 |

**Strengths recorded by the reviewer.** The report credits dataset and schema coverage, dependency
declarations, safer presets, tests, panel layout, export and state handling. The initial gate
found zero blockers on `cfe895f` under its rules at the time. The existing R plot tests inject data
and state into fresh instances and call their renderers. This is evidence for cache-free drawing
in those fixtures. State size measured by `serialize()` is a separate property from loading a
saved image in jamovi.

**What to do differently (round 10):**

1. **A known WARN on a HIGH class is still a HIGH on release day.** `check_html_tables` caught
   every single table in Finding 1 on `cfe895f`; it shipped only because the WARN was deferred
   after migrating `advancedraincloud`. Clear `check_html_tables` before tagging a release.
2. **Never mark a two-part finding DONE when half is deferred.** Round 2 closed the `.init()` row
   skeleton in `linechart` and `lollipop` and marked the finding DONE while leaving the `type: text`
   column split undone and un-breadcrumbed — guaranteeing it would return. Mark it PARTIAL with a
   breadcrumb, or fix both halves.
3. **A control's label lives in `.a.yaml` whenever `.u.yaml` omits `label:`.** Auditing `.u.yaml`
   alone missed ~90 Title Case controls across 10 analyses. Check the effective rendered label
   (`.u.yaml` `label:` fallback to `.a.yaml` `title:`), and keep `.a.yaml` guide examples in
   sentence case.
4. **Watch for condoning comments in your own detectors.** `check_collapsebox_titlecase` explicitly
   exempted `"(ggpubr)"` and `"(visdat)"` while the reviewer flags R package names in user-facing
   labels. Question exemptions whenever a reviewer raises the class.
5. **Single-line regexes and file-level alias maps both hide real hits.** `check_text_number_cells`
   missed `lollipop` because `setRow()` spanned lines, missed `linechart` on the first rewrite
   because a file-level `table` alias let `.populateCorrelation()` shadow `.populateSummary()`, and
   missed `private$.fmtNum()`. Parse balanced calls per method and check each table's column types.
6. **File drafted platform feature requests instead of keeping bespoke workarounds.** Mixing four
   notice systems in one module escalated notices from LOW to MEDIUM, while our round-7 feature
   request draft stayed unfiled in `drafts/`. Standardise on native `jmvcore::Notice` (or one shared
   helper while an upstream request is actually filed and open).
7. **Always check module-level metadata across all five siblings.** `jamovi/icon.svg` without
   `menuIcons:` plus duplicate `inst/jamovi/icon.svg` affects all 5 siblings and the umbrella alike.

**Post-implement second learn pass (2026-12-05, after implementing Findings 1–8 + jamovi 2.7 `minApp` fix):**
All 7 actionable findings in `2026-12-05 jjstatsplot.md` are DONE and Finding 8 (long functions) is
standing DEFERRED (`release_gate.py --root`: `0 blocking, 2 advisory`, down from 12; full sibling
suite 22/22 files, 2,092 pass, 0 fail, 0 err, 3 skips, `ClinicoPath` refused; `_updateModules.R --dry-run jjstatsplot`: `0 add, 0 update, 0 delete, 181 unchanged`).

| Tree (post-implement 2026-12-05) | `html_tables` | `notice_channels` (kinds / dual / bare) | `menu_icons` | `text_number_cells` (**FAIL**) | `i18n_splices` | `control_sentencecase` | `label_notation` | `minApp` (**FAIL** format/floor) |
|---|---|---|---|---|---|---|---|---|
| `jjstatsplot` (post-implement) | **0** | **1 (`native 18`) / 0 / 0** | **0** | **0** | **0** | **0** | **0** | **28.0.0 (0 FAIL)** |
| `OncoPath` (`6466ec6`) | 0 | 1 / 0 / 0 | 2 | 0 | 0 | 0 | 1 | 2.7.27 (0 FAIL) |
| `ClinicoPathDescriptives` (`ebdebad`) | 11 | 2 / 0 / 6 | 2 | 0 | 2 | 0 | 26 | 2.7.27 (0 FAIL) |
| `meddecide` (`a73b89c`) | 0 | 3 / 0 / 0 | 2 | 0 | 0 | 0 | 0 | 2.7.27 (0 FAIL) |
| `jsurvival` (`c6207cb`) | 0 | 1 / 0 / 0 | 2 | 0 | 0 | 6 | 2 | 2.7.27 (0 FAIL) |

Five lessons discovered while implementing the fixes:

8. **Unquoted `minApp: 28.0` crashes `jamovi-compiler`; CRAN-snapshot floors also require `minApp` bumps.**
   jamovi 2.7 builders failed lazy-loading `jjstatsplot 1.1.9` (`ggforce 0.4.2 is being loaded, but >= 0.5.0 is required`), and the maintainer suggested `minApp: 28.0`. Empirically, `js-yaml` parses unquoted `minApp: 28.0` as numeric `28`, crashing `jamovi-compiler/index.js:323` (`packageInfo.minApp.split is not a function`). Always write 3-part semver `minApp: 28.0.0`. Now enforced by `check_min_app` (**FAIL** on non-string or non-`x.y.z` `minApp`, and **FAIL** on shipped modules requiring `ggforce >= 0.5.0` under `minApp < 28.0.0`; 0 hits across all 6 trees).
9. **`jmvcore::Group$remove()` has an off-by-one bug, and `Group$insert()` duplicates past length.**
   Updating native notices in place via `Notice$set()` and hiding surplus slots via `$setVisible(FALSE)` (with `if (i <= length(items)) insert(i, item) else add(item)`) avoids both bugs (`R/utils-native-notices.R::.renderNativeNotices()`, recognised by `check_notice_channels`).
10. **Writing `NA_real_` into inapplicable `type: number` table cells renders literal `NaN` in jamovi.**
    When splitting a key-value summary table into typed columns (`count: integer`, `value: number`, `percentage: number`/`format: pc`, `details: text`), write `""` to inapplicable cells (`s: ""` in ProtoBuf → blank in UI, `NA` in `$asDF`). Also: `Table$new(rows = 1)` does not populate rows until `addRow()`, `Table$addFootnote()` is cell-only (`setNote()` for table-wide), and `Table$rowCount` returns `double`.
11. **A reconciled regex detector still misses indirect `list()` packing and unlisted R packages.**
    `check_text_number_cells` missed `jjsegmentedtotalbar::detailed_stats` (values packed into `stats_values <- list(...)` before a `setRow()` loop), and `_R_PKG_LABEL` missed `easyalluvial` and `RColorBrewer` (both now added to `_R_PKG_LABEL`, catching `ClinicoPathDescriptives` `alluvial.a.yaml:216` too). With all 5 siblings and the umbrella at 0 shipped hits, `check_text_number_cells` is promoted from WARN to **FAIL** (2 unshipped debt).
12. **Mocking `.()` for pseudo-translator tests requires patching the package imports environment.**
    `testthat::with_mocked_bindings(. = ..., .package = "jmvcore")` does not affect bare `.()` inside a loaded package because `parent.env(ns)` holds a copied binding. Patching `.` in `parent.env(get("<fn>Class")$parent_env)` with `on.exit()` restoration exposes every fragment splice in `«...»` guillemets (`test-jjstatsplot-library-audit.R`).

**Third learn pass (2026-12-06): evidence refreshed, three lessons corrected.**
Gate counts in the sibling checkouts on 2026-12-06 (`python3 tools/release_gate.py --root <sibling>`).
`jjstatsplot` reached `native 19` after `f8c44eb` migrated `jjhistostats`. The original Finding 2
response counted 18 of 19. `ClinicoPathDescriptives` `html_tables` fell from 11 to 2 through its
own remediation.

| Tree (HEAD, 2026-12-06) | `html_tables` | `notice_channels` (kinds / dual / bare) | `menu_icons` | `text_number_cells` | `i18n_splices` | `control_sentencecase` | `label_notation` | advisories |
|---|---|---|---|---|---|---|---|---|
| `jjstatsplot` (`f8c44eb`) | 0 | 1 (`native 19`) / 0 / 0 | 0 | 0 | 0 | 0 | 0 | 1 (`plot_theme`) |
| `OncoPath` (`3d7b828`) | 0 | 1 / 0 / 0 | 2 | 0 | 0 | 0 | 1 | 10 |
| `ClinicoPathDescriptives` (`2437901`) | 2 | 2 / 0 / 6 | 2 | 0 | 2 | 0 | 26 | 23 |
| `meddecide` (`a73b89c`) | 0 | 3 / 0 / 0 | 2 | 0 | 0 | 0 | 0 | 4 |
| `jsurvival` (`c6207cb`) | 0 | 1 / 0 / 0 | 2 | 0 | 0 | 6 | 2 | 3 |

Corrections to the lessons above:

- **To 9: what the source says.** jmvcore 2.7.38 `Group$remove()` builds
  `after <- .items[index:length]`, which keeps the target, so the call does nothing.
  `Group$insert(i, ...)` with `i > length + 1` pads with `NULL`s *and* repeats the last item
  (`i:length` counts down), as the CLAUDE.md measurement (21 items, `insert(999)` → 1978) shows.
  No shipped or umbrella `.b.R`/`utils*.R` calls `$remove(` today (swept 2026-12-06), so the
  hazard has no live site. It is an upstream jmvcore bug worth reporting.
- **To 10: the fix that taught the rule broke it.** `raincloud`, migrated earlier in the same pass,
  writes `NA_real_` for untestable statistics. Measured at `f8c44eb`: two constant groups beside a
  varying one give 9 visible `NaN` cells (4 + 4 + 1 `d: nan` in `statistics`, `normality`,
  `pairwise`), and a group of n = 2 gives 4. The class test asserts `!is.nan()` on `$asDF`, which
  cannot see it, and its protobuf check asserts only a length above 0. **Fixed 2026-12-06:**
  `private$.cellNum()` writes `""` for every untestable cell, and the sweep fixed three more literal
  sites (`advancedraincloud` `missingDataTable`, `jjsegmentedtotalbar` `summary` reset and its
  degenerate-panel `statistical_tests` row). Guarded in `test-jjstatsplot-library-audit.R` by a parsed
  static check (no `NA_real_`/`NaN` constant inside `addRow`/`setRow`/`setCell` in a shipped `.b.R`;
  5 hits on old code, 0 now) and a run-time check on edge fixtures with a positive control. The same
  literal shape remains in OncoPath (32 call sites), meddecide (18) and ClinicoPathDescriptives (3),
  for their own audits. The gate has no check: values that arrive through variables need the
  run-time sweep in the [tables guide → Checking what the user sees](jamovi_tables_guide.md#dont-push-numbers-through-a-type-text-column).
- **To 12: a smaller fix works.** `testthat::with_mocked_bindings(. = fake, .package = "<module>")`
  replaces the copy in the module's imports environment (verified, testthat 3.3.2: imports-env
  `.` is the fake with `.package = "jjstatsplot"`, not with `"jmvcore"`). Name the tree's own
  package (`ClinicoPath` in the umbrella; read it from `DESCRIPTION`) instead of hand-patching
  `parent.env(...)` with `on.exit()`.

**Release provenance.** The audit email identifies `cfe895f` as the 1.1.9 build on its way to the
library. The local `v1.1.9` tag points to `70deb0e`. `NEWS.md` gained its 1.1.9 heading in
`f8c44eb`, after the audited commit. The next check below records what is in the 1.2.0 checkout.

### Round 10 follow-up (2026-12-08)

The audit covers eight findings. The responses record seven DONE and one standing DEFERRED.
The counts above describe past sweeps. This pass replayed the current gate on the audited source
and on the current sibling checkouts. The current gate flags the old six formatted-number cells
and the `ggforce`/`minApp` mismatch as blockers on `cfe895f`. Its expanded notation detector finds
37 sites there (34 package/theme/label sites and three eponyms).

| Sibling (clean source) | HTML-table methods | Notice kinds / dual / bare | Icon issues | Formatted cells | Splices | Title Case analyses | Notation | Gate blockers / advisories |
|---|---:|---|---:|---:|---:|---:|---:|---:|
| jjstatsplot `da67510` | 0 | 1 (`native 19`) / 0 / 0 | 0 | 0 | 0 | 0 | 0 | 0 / 2 |
| OncoPath `3d7b828` | 0 | 1 / 0 / 0 | 2 | 0 | 0 | 0 | 1 | 0 / 10 |
| ClinicoPathDescriptives `63bfdcb` | 2 | 2 / 0 / 6 | 2 | 0 | 0 | 0 | 25 | 0 / 16 |
| meddecide `0ed8d42` | 0 | 3 / 0 / 0 | 2 | 0 | 0 | 0 | 0 | 0 / 4 |
| jsurvival `c6207cb` | 0 | 1 / 0 / 0 | 2 | 0 | 0 | 6 (40 controls) | 2 | 0 / 3 |

The multiline splice scan preserves all seven audited hits. It drops the `alluvial` false
positive in ClinicoPathDescriptives, where a list of translated labels fills one placeholder in a
whole sentence. It adds two genuine multiline splices in the umbrella's `riverplot`. Both the
ribbon mapping check and the splice check retain advisory severity.

| Finding | Classification | Current jjstatsplot evidence at `da67510` (1.2.0) |
|---|---|---|
| 1. Raincloud tables | RECURRED / WARN-SKIMMED, INSTANCE | Zero HTML-table methods. Typed tables pass cell and ProtoBuf checks for constant groups and groups with two observations. Later edge fixtures exercise `advancedraincloud`, `jjsegmentedtotalbar` and `jjridges`, with checks that valid Fisher results survive. |
| 2. Notice channels | RECURRED / INSTANCE, NO-CHECK | The detector recognizes native notices in all 19 analyses, including `jjhistostats`; zero dual channels and bare prefixes. See the run-cycle probe below. |
| 3. Ribbon icon | NEW / NO-RULE, NO-CHECK | One SVG and zero mapping or duplicate issues. Gate fixtures catch an empty mapping and a mapping that leaves the canonical icon without a shipped group. |
| 4. Formatted values in text columns | WRONG-DONE / NO-CHANNEL, NO-CHECK | Zero direct formatter-to-text hits. The class test checks raw precision and typed columns for `linechart`, `lollipop` and the indirect-list variant in `jjsegmentedtotalbar`. |
| 5. Translation fragments | RECURRED / INSTANCE, NO-CHECK, WARN-SKIMMED | The current sweep and pseudo-translator exercise direct splices, including the audited call shapes. The prose detector has separate coverage for unwrapped notes. The sibling has no translation catalog for a locale-specific run. |
| 6. Control case and package names | RECURRED for inherited titles, NEW sub-class for implementation labels / INSTANCE, NO-CHECK, TAUGHT | Zero effective Title Case and label-notation hits. Check nested choice titles and `LevelSelector` labels separately from the gate's `TextBox`, `ComboBox` and `CheckBox` scan. The notation check uses a finite package list. Guide examples use sentence case for individual controls and choices. |
| 7. Cramér’s V | NEW sub-class / NO-RULE, NO-CHECK | Three audited spellings across two files. The class test inspects the R result table heading and both `statsplot2` explanation branches. |
| 8. Long methods | Standing DEFERRED | A matched R parse of 19 backends counts 81 function expressions over 120 physical lines on `cfe895f` and 87 on `da67510`. `advancedraincloud::.plot()` spans 690 and 689 lines respectively. Historical scans used a different counting method. |

The sibling audit test and dependency guard passed 473 expectations in a vanilla R source session
with `ClinicoPath` absent. One pending-analysis test skipped as expected. The namespace scanner found
zero foreign umbrella resolutions in 29 test files. The notice class test clears the private queue
directly, and its byte-length check establishes serialization. A separate `jjcorrmat` probe restored
each preceding results message into a fresh analysis before `run()`. The small sample warning
appeared once in A, was absent in B, and returned once on A again. Restored B matched fresh B.
This exercises R-side result restoration and regeneration. Desktop save/reopen, ribbon display,
clipboard/export and alternate-locale behavior remain outside this verification.

The sibling's `DESCRIPTION` and `jamovi/0000.yaml` show 1.2.0 with `minApp: 28.0.0`. No local
`v1.2.0` tag was present during the check. `check_news` reports that the release workflow would
fall back to `Release 1.2.0.` because `NEWS.md` stops at a 1.1.9 heading. Check the workflow's
actual release-note extraction against the candidate version during release review. The other
jjstatsplot advisory covers four analyses with local plot theme overrides.

### External learning (2026-10-03 jYS; remediation account 2026-10-10)

The jYS audit passed schema-name consistency while finding incomplete `clearWith` dependencies,
wrong metric encodings and shifted saved predictions. The subsequent account reports an export
repair despite the audit's positive static rendering assessment. These are different checks:
schema validity, arithmetic, row identity, cache transitions and desktop lifecycle. None proves
the others. See the [external learning guide](jamovi_external_audit_learning_guide.md) for all
35 findings, concrete test recipes, existing detector limits and remedies not adopted verbatim.

### Round 11 (2026-12-29 meddecide, release 1.2.2)

Fifteen findings on a build the gate read as 0 blocking.

| Finding | Class | Why it was there |
|---|---|---|
| 1. DeLong printout beside a table [HIGH] | RECURRED / NO-CHECK | Round 8 fixed four other sites. The detector matched one code shape. |
| 2. Kappa planners answer only in text [MEDIUM] | NEW / NO-RULE | §26 spoke of tables drawn as text, not of a single number. |
| 3. Per-variable rows added in `.run()` [MEDIUM] | RECURRED / INSTANCE | Round 8 fixed the eight tables named. The guide declared the rest undetectable. |
| 4. Results emptied before validation [MEDIUM] | RECURRED / INSTANCE | Round 8 read one method at a time. The clearing and the `reject()` were in different ones. |
| 5. "Validation failed" [LOW] | NEW / NO-RULE | The real sentence was in a notice, so tests that read notices passed. |
| 6. Controls that do nothing yet [LOW] | RECURRED / NO-CHECK | Found one box at a time since round 8. Which output reads an option is not visible to a text scan. |
| 7. 36 guide checkboxes [LOW] | REJECTED | The author keeps them; the reason is in a comment at the options. |
| 8. Status in coloured boxes [LOW] | RECURRED / INSTANCE | The notice check looks at items, not inside a panel. |
| 9. Validation details as free text [LOW] | RECURRED / INSTANCE | Round 8 changed `enhancedROC` only. |
| 10. Typed positive category [LOW] | Standing | jamovi has no control that picks one level from several variables. |
| 11. Plot theme option [LOW] | NO-CHANNEL, now REJECTED | The author's decision of 2026-12-18 was not written at the option. |
| 12. Titles, spelling, units [LOW] | RECURRED / NO-CHECK | Round 8 listed them as "needs a reader", and nobody read. |
| 13. Clause spliced into a sentence [LOW] | RECURRED / OUR-FIX | The comment beside it called it a splicing defect. The splice check sees direct arguments, not a variable holding a translated clause. |
| 14. Very long `.run()` [LOW] | Standing, now DONE | Splitting it made finding 4 visible, so length was not only a matter of taste. |
| 15. `NEWS.md` two versions behind [INFO] | RECURRED / WARN-SKIMMED | `check_news` warned for both releases. |

Three lessons:

1. **"No static check can see this" was wrong twice** (findings 3 and 12). Before writing that in this guide, try
   the crude check on the audited build and compare it with the reviewer's list. Both took minutes.
2. **After fixing a named list, ask who else does it.** Five of the fifteen (1, 3, 4, 8 and 9) are the unnamed
   siblings of sites fixed in round 8.
3. **A decision nobody can see will be questioned again.** Findings 7 and 11 are the author's choices. The reviewer
   reads the code, so the reason has to be there.

### Round 12 (2026-12-29 OncoPath, release 1.2.2)

Twelve findings, none above MEDIUM, on a build the gate read as 0 blocking. Eight are about `pathagreement`, an
analysis that was new in this release.

| Finding | Class | Why it was there |
|---|---|---|
| 1. Counts joined in one cell [MEDIUM] | NEW / NO-CHECK | It was a native Table, and the checks look for tables drawn as text. |
| 2. Typed column names [MEDIUM] | NEW / NO-CHECK | Section 12 covered levels and lists of numbers, not columns. |
| 3. No `NEWS.md` heading [LOW] | RECURRED / WARN-SKIMMED | Raised in rounds 4, 5, 7 and 11. The gate warned each time. The updater now refuses. |
| 4. Overlapping clustering output [LOW] | NEW, PARTIAL | The maintainer keeps every plot and table. Titles now say how they differ. |
| 5. Two analyses in one panel [LOW] | NEW / NO-RULE | Reordered, kept as one analysis (maintainer's decision). |
| 6. Titles "Ba", "Call1" [LOW] | RECURRED / NO-CHECK | Internal names shown to users. Needs a reader. |
| 7. `dp:N`, hand-made percentages [LOW] | NEW / TAUGHT | Our guides listed `dp:N` as valid. |
| 8. One state for every plot [LOW] | RECURRED / INSTANCE | The state check reads names, and this payload was called `state`. |
| 9. R code checkbox [LOW] | NEW / NO-RULE | jamovi's syntax mode already shows the code. |
| 10. Old review in `docs/`, one branch only [LOW] | INSTANCE / NO-CHANNEL | Ignoring a folder does not untrack a file. In October we answered that the default branch is `master`, where the reviewer could not see it. |
| 11. HTML notices [LOW] | Standing, now DONE | Kept for the title, which most messages did not need. |
| 12. Long functions [LOW] | Standing, partly DONE | The two splits the reviewer described are made. |

Four lessons:

1. **A new analysis is where the findings are.** Eight of the twelve are about the one analysis no reviewer had seen
   before. Read a new panel and its results by hand, as a user, before the first release that contains it.
2. **Our own guide can be the source.** Before teaching a jamovi feature, check the client, not only that it compiles.
   A measured fact that contradicts a guide belongs in the guide the same day.
3. **A check on names is passed by a neutral name.** `state`, `values` and `tab` say nothing. Look at the shape (a
   loop, a joined row) or measure (the size at two sample sizes).
4. **Look at the running code before writing that something works in jamovi.** For this round a build of the changed
   module was loaded through a separate `HOME`. The options panel came from it, but the R engine kept using the
   installed module, and the first in-app check passed on the old code. Require a result that only the new code can
   produce. The setup is in section 14.

### Round 13 (2026-12-29 jjstatsplot, release 1.2.2, rejected)

Ten findings, none above MEDIUM, on a build the gate read as 0 blocking. The library
rejected the update.

| Finding | Class | Why it was there |
|---|---|---|
| 1. Plots hidden on a refusal [MEDIUM] | RECURRED / INSTANCE | Rounds 8 and 11 fixed other modules. The check wanted both steps in one method. |
| 2. Figures in HTML lists [MEDIUM] | NEW / NO-CHECK | The check looked for `<table>`. |
| 3. R values as choices [MEDIUM] | NEW / NO-CHECK | Section 12 covered labels, not list items. |
| 4. Rows added in `.run()` [MEDIUM] | RECURRED / TAUGHT | Our own table in section 6 called factor-level rows correct. |
| 5. Warnings in amber panels [MEDIUM] | RECURRED / INSTANCE | Round 10 converted the notices and left the panels. |
| 6. Formats [LOW] | RECURRED / TAUGHT | The tables guide showed `zto` as the standard number format, on means and confidence limits. |
| 7. Divider lines [LOW] | NEW / NO-RULE | Never raised before. |
| 8. Double labels [LOW] | NEW / NO-RULE | The case and wording checks read one label at a time. |
| 9. Long functions [LOW] | Standing, now DONE | Deferred round after round, and the functions kept growing. |
| 10. No `NEWS.md` section for 1.2.2 [INFO] | RECURRED / WARN-SKIMMED | Same cause as round 12. The updater refuses such a version now. |

Four lessons:

1. **Low findings add up to a rejection.** Nothing here was wrong statistically. The reviewer had raised six of the
   ten classes before, in this module or in a sibling. After each round, run the new checks on all five modules and fix the hits.
2. **A rule we wrote can protect the fault.** Finding 4 was exempt by our own table. When the reviewer names something
   the guide calls correct, test the guide's reason first. Here one line of code (`levels(self$data$g)` in `.init()`) settled it.
3. **A deferral needs an end.** "Long functions" was a standing decision with no limit, so nothing stopped the growth.
   `check_method_length` (**FAIL**) sets one: 350 lines of code. Split along the phases (validate, compute, fill the
   tables, build the plot, write the text). Then run old and new code on the same configurations and compare every
   cell, note and plot. That comparison covered more than 500 configurations here and found no unintended difference.
4. **Run the older tests of the umbrella too.** The module's own suite was green, while an older test in the umbrella
   showed that one new label undid an earlier correction.

### Round 14 (2026-12-29 ClinicoPathDescriptives, release 1.2.2, rejected)

Eleven findings, one HIGH, on a build the gate read as 0 blocking.

| Finding | Class | Why it was there |
|---|---|---|
| 1. Main tables are HTML or printed text [HIGH] | RECURRED / DOCUMENTED | Section 26 listed these styles as an open design decision for eleven days. The check looks for HTML in our source, and here the package writes it. |
| 2. Results hidden on an input error [MEDIUM] | RECURRED / INSTANCE | Same class as rounds 8, 11 and 13. Fixed in all modules before this report was read. |
| 3. Structure built in `.run()` [MEDIUM] | RECURRED / INSTANCE | Fixed in all modules on 2026-12-31. |
| 4. Contingency table with one row per cell [LOW] | NEW / NO-CHECK | It was a native Table, so every check passed. |
| 5. Controls that do nothing [LOW] | NEW / TAUGHT | We kept old options for saved files and left them in the panel. |
| 6. Panel named after R packages [LOW] | RECURRED / DETECTOR-GAP | The package list had no Hmisc, janitor or gtExtras. |
| 7. Panels that always show [LOW] | NEW / NO-RULE | The gate read what a panel says, not when it shows. |
| 8. Styled banners [LOW] | RECURRED / INSTANCE | Round 13 class. |
| 9. Decimals option, repeated table [LOW] | NEW / NO-RULE | jamovi formats numbers itself. |
| 10. Long `.run()` methods [LOW] | RECURRED | The limit of 350 lines came after this build. |
| 11. Developer notes out of date [INFO] | RECURRED / TAUGHT | Our own convention asked for a comment per finished finding. |

Four lessons:

1. **An open question written down is still open.** "A design decision that has not been taken" stood in this guide
   while the module was submitted. Ask the author before the release, with the choices and what each one costs.
2. **Native beside HTML is not enough when the HTML is the default.** The reviewer reads what appears first. The native
   table is the default for every style; the styled version is a checkbox, off.
3. **Backward compatibility belongs in the option, not in the panel.** `hidden: true` in the `.a.yaml` and no control
   in the `.u.yaml` keep scripts and saved files working.
4. **Our comments are read too.** A finished finding leaves the reason in the code and no record of the process.

### Round 15 (2027-01-01 jsurvival, release 1.2.2)

Ten findings, one HIGH, on a build the gate read as 0 blocking.

| Finding | Class | Why it was there |
|---|---|---|
| 1. Main numbers as text lines [HIGH] | RECURRED / DETECTOR-GAP | Same class as rounds 8, 9 and 13. The checks looked for `<table>` and lists, and here it was "Mean: 4.2" line by line. |
| 2. Ratio, interval and p-value in one cell [MEDIUM] | NEW / TAUGHT | Our tables guide showed this cell as the example to follow. |
| 3. Nine tables without declared columns [MEDIUM] | NEW / OUR-FIX | The round 9 conversion from HTML used one helper that adds the columns while the analysis runs. |
| 4. Lists of R codes [MEDIUM] | Answered | Round 13 class, fixed in 1.2.3 before this report. |
| 5. Adjusted results disappear [MEDIUM] | Answered | Same. |
| 6. `dp:` and `sf:` in number formats [LOW] | RECURRED / DETECTOR-GAP | The check read the `.r.yaml` and not the formats written in R code. |
| 7. HTML banners [LOW] | Standing, now DONE | Deferred in round 9. The author chose native notices for all nine analyses. |
| 8. Controls that do not apply [LOW] | RECURRED / INSTANCE | The time box stayed active while dates gave the time. |
| 9. One option, several names [LOW] | RECURRED / DETECTOR-GAP | The check compares checkboxes that five analyses share; these are shared by three or four, and some are text boxes. |
| 10. Long methods [LOW] | RECURRED | Under the limit of 350 lines, but still doing several jobs. Split while their results moved into tables. |

Four lessons:

1. **Converting HTML to a Table is half the work.** Round 9 was closed when the grids were native. A table with
   `column1`, `column2` and "1.45 (1.10-1.92, p=0.009)" still cannot be sorted, rounded or read from R.
2. **Read our own examples when a class is new.** The combined cell and `columns: []` both stood in the guides. Until
   the example changes, the next analysis repeats it.
3. **A formatted string hides how the number was obtained.** Each number column now comes straight from the model, and the
   old text is compared with it. Keep that text, if readers want it for a manuscript, behind a checkbox that is off.
4. **Replace a shared helper in one step.** The helper was removed from the common base before the analyses were converted,
   so no single copy could run the whole suite. Keep the old one until the merge, and delete it there.

---

## 19. Rule: a bare symbol must be importable from the submodule's own namespace

### Why

During development the umbrella package has everything attached, and
`devtools::load_all()` puts the entire search path within reach. A shipped
submodule has neither. Inside jamovi its code resolves a name from only four
places:

1. its own `R/` definitions,
2. packages attached in every R session (`base`, `stats`, `utils`, `graphics`,
   `grDevices`, `methods`, `datasets`),
3. names its `NAMESPACE` imports through `import(pkg)` or `importFrom(pkg, name)`,
4. explicit `pkg::fn()` calls.

The 2026-09-16 OncoPath audit found `%>%` used 114 times with `magrittr` absent
from `Imports:` and no `importFrom` anywhere. `waterfall` could not run at all —
`.processData()` is on every code path — and `swimmerplot` lost its person-time,
milestone and event-marker tables. Every local check passed, because
`load_all()` and any interactive `library(dplyr)` hide the failure, and
`R CMD check` reports only a NOTE:

```
no visible global function definition for '%>%'
```

A NOTE does not fail a build. The module installed cleanly and broke in users'
hands.

### Proof, not reasoning

```r
f <- function(d) d %>% nrow()
environment(f) <- new.env(parent = baseenv())   # nothing but base in scope
f(data.frame(a = 1:3))
#> Error: could not find function "%>%"
```

Run the same experiment with `:=` inside `dplyr::mutate()` and it **succeeds**:
tidy-eval quotes `:=` and never looks it up. So `:=` costs an `R CMD check`
NOTE, not a failed analysis — which is why the guard allows it by name and flags
`%>%`.

### The rule

> Every symbol called as a function, and every infix operator, must be defined in
> the module's own `R/` or imported by name in its `NAMESPACE`. `Imports:` alone
> is not enough: a package listed there with no `importFrom()` puts nothing in
> scope.

### Where the import belongs

Each submodule owns a hand-maintained `R/zzz_imports.R` carrying roxygen tags for
what `R CMD check` cannot see inside R6 method bodies. That is the natural home:

```r
#' @importFrom magrittr %>%
NULL
```

...together with the package in `Imports:`. For a generated submodule, also check
`_updateModules_config.yaml`:

- a `prune_imports` entry strips the package from the generated `DESCRIPTION`;
- `r_symbol_files` copies **named symbols** out of an umbrella helper file, so a
  roxygen-only re-export block (`#' @importFrom magrittr %>%` above a bare
  `NULL`) has no symbol to select and never travels to the submodule.

Both were true of OncoPath at once.

### Why the dependency guard missed it

`_updateModules_test_dependency_guard.R` matched `pkg::` calls and
`library()`/`require()` against `Imports`/`Depends`. A bare infix operator is
neither shape, so it was invisible. The guard now also walks every call head and
infix operator and requires each to resolve from the module's own definitions,
the always-attached packages, or a `NAMESPACE` import — expanding `import(pkg)`
through `getNamespaceExports()`. Failures name `symbol (file:line, N uses)`.

Function formals count as definitions; without that, every parameter called as
`fun(...)` is a false positive.

### Checking a submodule yourself

An umbrella-side check answers an umbrella-side question. For anything about a
submodule, test against that module's own tree:

```r
# does every called symbol resolve from this module's namespace?
usage <- .dependency_guard_symbol_use("<module>/R")
resolution <- .dependency_guard_importable("<module>/NAMESPACE", usage$defined)
setdiff(names(usage$used),
        c(resolution$importable, .dependency_guard_language_symbols()))
```

The authoritative check is `R CMD check` on the **built** submodule, reading the
NOTEs rather than only the errors. The quick equivalent installs the submodule
into a temporary library and resolves every function called inside every R6
method from the *installed* namespace:

```sh
Rscript --vanilla tools/submodule_smoke.R /Users/serdarbalci/Documents/GitHub/OncoPath
#> UNRESOLVED %>% in 13 function(s): swimmerplotClass (3), waterfallClass (10)   (pre-fix 1.0.81)
```

It also reports packages `NAMESPACE` imports but `DESCRIPTION` does not declare,
and install/load failures such as a stale `Collate:` field.

**Always `--vanilla`.** `~/.Rprofile` attaches magrittr in every directory that has
no `.Rprofile` of its own — every sibling repo. The umbrella's own (commented-out)
`.Rprofile` shadows it, so the same plain `Rscript` command passes in a sibling and
fails in the umbrella. Run the smoke check without `--vanilla` from `/tmp` and the
pre-fix OncoPath reports `PASS`; the script now refuses a session with anything
extra attached.

---

## References

- Audit reports: `jamovi-library-audit/*.md`
- `vignettes/jamovi_module_patterns_guide.md` — the primary development guide
- `vignettes/jamovi_notices_guide.md` — notices, HTML output, theme safety
- `vignettes/jamovi_plots_guide.md` — plots and `image$state`
- `vignettes/jamovi_tables_guide.md` — table structure and `.init()`
- `vignettes/jamovi_i18n_guide.md` — translatable strings
- `vignettes/jamovi_r_yaml_guide.md` — valid result element types
- `tools/theme_safe_html.py` — the theme-safety transform
- `R/waterfall.b.R` — reference Notice → Html conversion (`.addNotice()` / `.renderNotices()`)
- jamovi 28.3 features (anticipatory):
  [install jmvtools/jmvcore](jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore),
  [minApp gating](jamovi_module_patterns_guide.md#version-gating-minapp),
  [`File` option](jamovi_a_yaml_guide.md#file-jamovi-283),
  [reading it safely](jamovi_b_R_guide.md#reading-a-file-option-jamovi-283),
  [`Text` result](jamovi_r_yaml_guide.md#text-jamovi-283),
  [`mode: vector`](jamovi_plots_guide.md#rendering-mode-raster-vs-vector-jamovi-283),
  [renderer table](jamovi_notices_guide.md#which-text-renderer-notice-setnote-html-or-text)

---

## 20. Rule: a displayed statistic is computed, never defaulted

### Why

The 2026-09-16 CompositeSEM audit opened with this:

> When bootstrapping is off, `cSEM::summarize()` reports `Std_err` as `NA` for
> every path, so both `se1` and `se3` silently fall back to the literal constant
> `0.1`. […] A user who enables moderation without bootstrapping gets a table full
> of plausible-looking significance tests that have no basis in the data.

That is the worst failure a statistics module can have, because it is invisible.
A crash gets reported. A wrong number gets published. Nothing on the screen
distinguishes a standard error the model produced from one someone typed, and the
user has no way to find out.

We had twelve of them. All in `D`/`P` menuGroups, so none reached a user — but
the containment was a naming convention, nothing more:

```r
# R/hierarchicalbayes.b.R:526
corr_se <- 0.15  # Simplified standard error
# ... which then drives credible_lower, credible_upper, and
#     prob_positive <- ifelse(correlation > 0, 0.8, 0.2)

# R/treatmentoptim.b.R:396-397
response <- base_response + rnorm(1, 0, 0.05)   # the POINT ESTIMATE is random
se       <- 0.08                                 # and so is its interval
```

The sharpest form hides in a string, where no numeric check can see it:

```r
# R/treatmentoptim.b.R:494 - a p-value with no test behind it
statistical_difference = "p = 0.032 (significant)",
# R/imagingcorrelation.b.R:1174
description = "Moderate correlation between enhancement pattern and histologic grade (r=0.58, p=0.003)"
```

A *threshold* written into a label is fine and is not this — a plot subtitle reading
"Dashed lines at p = 0.05", or a `decision_criterion` of "HR < 0.8 with p < 0.025",
describes the design rather than reporting a result.

### The rule

A number a user can see is either computed from their data or it is absent.
There is no third option.

When the quantity genuinely is not available — a model class that does not report
an SE, a method that needs bootstrapping the user turned off:

1. Leave the cell `NULL`. `addRow()`/`setRow()` render an empty cell, which reads
   correctly as "not available".
2. Say why, once, in a `setNote()` on that table or a `jmvcore::Notice`:
   *"Confidence intervals require bootstrapping; enable it under Estimation."*
3. If a whole column is only meaningful under some option, gate it:
   `visible: (useBootstrap)` in the `.r.yaml`.

Never `else 0.1`. Never `# Placeholder` feeding `qnorm()`. If a draft analysis
needs stand-in numbers to develop against, that is what the `D` menuGroup is for
— and say so at the top of the file the way `R/populationhealth.b.R:30-55` does,
which inventories its own fabrication and ends `DO NOT promote to production menu`.

### Enforce it

```bash
python3 tools/release_gate.py     # check_fabricated_stats
```

It flags a literal assigned to an `se`/`sd`/`std_err`/`variance`/`sigma` name, and
placeholder comments, in any method that also writes to a result. Shipped hits
FAIL. Unshipped hits are counted as promotion debt (§24) — so a `menuGroup`
rename can no longer quietly promote invented numbers.

---

## 21. Rule: column `format:` tokens are comma-separated and exact

### Why

`format: zto:4` looks like "zto, to 4 decimal places". It is one token spelled
`zto:4`, and jamovi has never heard of it — so the column renders with no `zto`
formatting at all. Nothing warns you. The `.r.yaml` compiles, the analysis runs,
and the table just looks slightly wrong in a way nobody traces back to a colon.

Both sides of jamovi split on a comma and then test exact membership — jmvcore's
`Column$initialize` does `strsplit(format, ",", fixed = TRUE)` and the client does
`I.split(",")` followed by `w.includes("zto")`. We had **519** columns declaring a
format jamovi could not parse, 447 of them in the `zto:N` family, because the
tables guide documented the tokens and never named the separator.

### The rule

Valid tokens, comma-separated, nothing else: `zto`, `pvalue`, `pc`, `log10`.

`dp:N` and `sf:N` compile and do nothing. The client reads the four tokens above, and takes the decimals from the
user's Number format setting. This section listed them as valid until 2026-12-31, and so did the tables guide, the
commands and `CLAUDE.md`, although a memory note from September had already measured that they are ignored. The
reviewer found them in 13 OncoPath columns (2026-12-29 [LOW]).

```yaml
format: zto,pvalue      # correct
format: dp:3            # ignored - remove it
format: zto:4           # WRONG - one unknown token, zto is lost
format: zto;pvalue      # WRONG - one unknown token, both are lost
format: zto,p:.3        # WRONG - zto survives, the p-value format does not
```

The full grammar, the runnable proof and the table of wrong-to-right rewrites are
in `vignettes/jamovi_tables_guide.md` → *The token grammar*.

**A percentage is an unrounded proportion with `format: pc`.** Not 82.5 under a title with "%", not `"82.5%"`, and
not "82.5% (70.1, 91.3)" in one cell: the estimate and its limits are three columns. A single value column that mixes
percentages with counts can have one format only, so it keeps 82.5. This changes the number that scripts read, so it
goes into `NEWS.md` and needs the author's consent on a published analysis.

**`zto` is for a value between 0 and 1.** It fixes the number of decimals, so a mean of 0.0004 prints as 0.000. It fits a
p-value, a correlation or a proportion. It does not fit a mean, an SD, a test statistic or a ratio. The first sweep
removed only `dp:` and `sf:` from `jjridges` and left eleven plain `zto` (2026-12-29 jjstatsplot [LOW]).
`check_zto_unbounded` (**FAIL**) reads the column's name and title.

### Enforce it

```bash
python3 tools/release_gate.py     # check_column_formats, check_text_percentages,
                                  # check_inert_formats, check_percent_titles (all FAIL)
```

`check_text_number_cells` had skipped every `sprintf()` with a "%" in its format, because "12 (34%)" is a fair text
cell. A cell that is nothing but a percentage is not, and `check_text_percentages` now asks for exactly that.

`check_percent_titles` first looked only for a "%" sign, so it missed four published columns titled "Percent",
"Percentage" and "Missing Percentage" (2026-12-31). It now reads the word as well.

---

## 22. Rule: a user's column name is not a regular expression

### Why

Users name columns `Age (years)`, `BMI-1`, `A+B`, `Grade 2/3`. Paste one of those
into a pattern and the regex engine reads the parentheses as a group, the `+` as a
quantifier and the `.` as a wildcard. The match then fails, or — worse — succeeds
against the wrong thing, and a label in the results is silently corrupted.

The 2026-09-16 CompositeSEM audit found it in equation lookup. We had it in
`survival`, where the level name stripped off a Cox term builds the HR table's row
label, and in the RMST table's `Group` column:

```r
# R/survival.b.R:5879 - myfactor is a user column name
level_name <- sub(paste0("^", myfactor), "", term_name)

# R/survival.b.R:1454
gsub(paste0(myfactor, "="), "", names(km_fit$strata))
```

`R/oddsratio.b.R` is the instructive one: line 2168 pastes a name into a pattern,
and line **2169** — the very next line — passes `fixed = TRUE`. The discipline was
there. It just wasn't applied one line up, which is what an automated check is for.

### The rule

When a user-supplied name goes into `grep`/`grepl`/`sub`/`gsub`/`regexpr`:

- matching a literal → `fixed = TRUE`;
- testing a prefix → `startsWith()` / `endsWith()`, which are not regex at all;
- building a model term → `jmvcore::composeTerm()`, which back-ticks for you.

Formula construction in this module is already clean — 125 files use
`composeTerm`/`composeTerms`/`composeFormula` and no raw column name reaches a
formula. Pattern matching is the gap.

Related and distinct: `composeTerm()` output is **not** a `data[[...]]` key. It
returns a backtick-quoted string, so the lookup yields `NULL`. Use the raw name to
index a data frame and the composed name only inside formula text.

---

## 23. Rule: plot colours come from jamovi's palette

### Why

A user sets a colour palette once in jamovi's preferences and expects a document's
plots to agree. The 2026-09-21 jYS audit:

> jamovi carries a plot palette and a results number format that the user sets
> once and expects everywhere. Seven analyses offer their own Brewer palette
> combobox, so a document's plots can disagree with each other and with every
> other module's.

We are further from this than jYS was: `theme$palette` and `jmvcore::colorPalette`
appear **zero** times in `R/`, while 765 render functions already receive `theme`
in their signature and 159 palette-picker options exist across the module.
`ggtheme` is honoured in 253 files, so we respect the theme and ignore only the
palette.

### The rule

`theme` is already a parameter of every render function. Use it:

```r
.plot = function(image, ggtheme, theme, ...) {
    st <- image$state
    if (is.null(st)) return(FALSE)

    pal <- if (identical(self$options$color_palette, 'jamovi'))
               jmvcore::colorPalette(n = nlevels(st$group), pal = theme$palette)
           else
               <the named palette the user picked>

    ggplot(st, aes(x, y, fill = group)) + geom_col() +
        scale_fill_manual(values = pal) + ggtheme
}
```

Offer `jamovi (follow global)` as a choice in every palette option. A named
palette a user deliberately selects is a legitimate override — the rule is that
jamovi's own palette must be *reachable*, not that custom palettes are forbidden.

Remember §17's companion trap: `ggtheme` **replaces** earlier `theme()` and
`scale_*_manual()` calls, so apply your scales and then `ggtheme`, and add any
tweaks after it.


**Round 8 (2026-10-23 meddecide [LOW]):** a module-level theme option over `ggtheme` is the same
defect one layer up — `enhancedROC`'s `plotTheme` (Classic / Modern / Clinical) made its plots
disagree with the document. Draw with the `ggtheme` jamovi passes. **Enforce it:**
`check_plot_theme_option` (WARN; a `List` option whose name contains "theme") — MD 1, OP 1,
CPD 1, JJ 5, JS 0 on 2026-10-24.

The author kept `enhancedROC`'s option (2026-10-25) by giving it a first choice `jamovi` ("jamovi
(follow global)") that is also the default and adds nothing to `ggtheme`. Classic, Modern and Clinical
stay as explicit overrides. That is this section's palette pattern applied to themes.

**Decision (author, 2026-12-18): some plots have a look of their own by design, and jamovi's theme is
offered as a choice.** Do not replace a plot's default theme with `ggtheme`, and do not report the
default as a defect. Every theme list offers `jamovi (follow global)`; hullplot and swimmerplot already did,
jjridges and raincloud gained it, and lollipop's `default` key, which always followed `ggtheme`, now says so in its
title. The check follows the decision: a hit is a theme list with no such choice. (`pathagreement::heatmapTheme`
picks a colour gradient, not a plot theme. It gained the choice too, 2026-12-18: jamovi's palette is a set of
category colours and not an ordered scale, so the gradient runs from white to the palette's first colour.) For the jamovi choice, add only the
`theme` elements of `ggtheme`: it also carries colour scales, which would replace the plot's palette.

---

## 24. Where the debt actually lives: promotion, not release

§18 explained how rules decay between audit rounds. Round 4 showed a second
mechanism, and it is the bigger one.

Checking every class in this guide across all 390 analyses, sorted by whether the
analysis ships (a production `menuGroup`) or not (`D` draft / `P` pending /
`T` JamoviTest):

| Class | Shipped | Unshipped |
|---|---:|---:|
| Malformed `format:` tokens (§21) | 6 | 513 |
| Fabricated statistics (§20) | 0 | 12 |
| Action-verb / Title-Case labels (§12) | 97 | 1,479 |
| Renderer reads a `private$` cache (§3, §15) | 23 | 190 |
| Fitted object or dataset in state (§17) | 1 | 46 |
| Long loop with no `.checkpoint()` | 17 | 96 |
| `prune_imports` entry a parked analysis calls (§29) | 0 | 54 |

The shipped column is small **because the audits swept it**. The unshipped column
has never been swept, and none of it is inert: an analysis is promoted by editing
one line — `menuGroup: SurvivalD` → `menuGroup: Survival` — after which
`_updateModules.R` ships it and every defect it carries.

That is how five of the eight OncoPath findings in round 4 arose: they came out of
our own earlier remediation, travelling into the library with the code.

### The rule

**A sweep fixes the analyses that exist. A gate fixes the ones that don't yet.**
Every rule in this guide should end in a `release_gate.py` check that FAILs on a
shipped hit and *counts* an unshipped one. Those counts print as
`promotion debt` at the end of a gate run, and `tools/promotion_screen.py` folds
them into its ranking, so an analysis carrying this debt scores lower as a
promotion candidate.

Before moving any analysis out of a `D`/`P`/`T` group, run the gate and clear its
hits first. Promotion is a release.

---

## 25. Rule: an unconfigured analysis is not an error

### Why

2026-09-22 OncoPath [MEDIUM]:

> "In both analyses, opening the analysis on a loaded dataset runs `.run()` with no variables
> assigned. That run lands in this branch, so the first thing every user sees is a red
> 'ERROR: Variables required' banner next to the welcome panel. They haven't made a mistake."

This is the third round for it. 2026-07-13 raised the fatal half (*validation errors use raw
styled HTML instead of `jmvcore::reject()`*), 2026-08-18 raised the empty-state half (*"a
first-time user who hasn't picked variables yet can end up looking at error styling"*) and we
marked it DONE — by moving the banners to a dedicated `notices` channel and then re-creating
them there (`0dbd3d348`). One day before this audit we fixed `swimmerplot` alone (`48b8edb13`)
and wrote the reasoning the reviewer quoted back at us, without sweeping the class.

### The rule

Two distinct branches, two distinct mechanisms.

**Empty state.** Nothing assigned → emit **nothing** and let the instructions panel speak.
Partially assigned → **INFO** naming the boxes that are still empty, one whole translatable
sentence each. Never ERROR. Reference: `swimmerplot.b.R:2307-2338`.

```r
# WRONG - fires on open, before the user has done anything
if (!all_provided) {
    private$.addNotice("ERROR", .("Variables required"), .("Select the study identifier and ..."))
    return()
}

# RIGHT
n_set <- sum(!vapply(list(patientID, startTime, endTime), is.null, logical(1)))
if (n_set < 3L) {
    if (n_set > 0L) {                       # partial: guidance, named boxes, INFO
        still_empty <- c(if (is.null(patientID)) .("Patient ID is still empty."),
                         if (is.null(startTime)) .("Start time is still empty."))
        private$.addNotice('INFO', .("Keep going - a few variables to add"),
                           paste(still_empty, collapse = " "))
    }                                       # nothing set: no notice at all
    self$results$instructions$setContent(private$.generateInstructions())
    return()
}
```

Populate static panels (glossary, about, instructions) **before** the early return, or they ship
as empty shells.

**Fatal.** A genuine processing failure is not a banner. `jmvcore::reject()` greys the results and
gives jamovi's own analysis-level error presentation; a banner plus `return(NULL)` leaves the pane
looking like a normal, if empty, set of results. `reject()` is not `stop()` — it preserves the
message, so it is also the fix for a specific message being overwritten by an outer handler.

```r
# WRONG
private$.addNotice("ERROR", .("DATA PROCESSING ERROR"), processed$message); return(NULL)
# RIGHT
jmvcore::reject("{}", msg = processed$message)     # "{}" + msg= when the text carries user data
```

### Measured

Shipped hits when the class was first swept (2026-09-22), against the reviewer's three named sites:
**7 empty-state-as-ERROR** (OncoPath `diagnosticmeta.b.R:379`, `waterfall.b.R:1547`;
ClinicoPathDescriptives `alluvial.b.R:284`; meddecide `decisioncombine.b.R:527,:548`,
`enhancedROC.b.R:364,:727`) and **9 fatal-via-banner** — including **`swimmerplot.b.R:2392,:2410`,
which the reviewer missed** while holding swimmerplot up as the model: they examined only its
empty-state path. Debt: 34 and 13.

### Enforce it

No gate yet, and the honest reason is a measured false-positive rate: a detector keying on
"ERROR-severity emission inside a branch guarded by an unset option" runs at 53% false positives
on the shipped surface (it catches guards that are already unreachable behind a silent early
return, `type: String` options that carry a default, and data-content checks). Two refinements
drive it to 0/15 on this corpus — require the guard's option to be `Variable`/`Variables`/`Level`
in the `.a.yaml`, and suppress a guard whose options a *silent* earlier return already covers —
and it should be built with those before it is turned on. Note the known false **negative**: an
option unset into an `NA_character_` sentinel (`decision.b.R:477`) looks like a data check.


**Round 8 (2026-10-23 meddecide [LOW]): help that is not in the empty state.** `cotest` has no
empty state, and its `showGuidance` defaulted to true, so "Welcome to Co-Testing Analysis" sat
above every result; `enhancedROC`'s instructions were never hidden at all. The reviewer named six
analyses that do it right, and `decisioncurve.b.R:1376-1385` (hide once the outcome and
predictors are set) as the model. In-app help is coming to jamovi, so expect to move this content.
**Enforce it:** `check_default_guidance` (WARN) — a guidance-named `Bool` defaulting to `true`,
and an instructions-named `Html` that is always visible and never `setVisible()`'d; exactly the
two on the audited build.

---

## 26. Rule: tabular data belongs in a `Table` result

### Why

2026-09-22 OncoPath [MEDIUM], on two reference tables in the Clinical Interpretation panel:

> "as HTML they lose everything a jamovi table does. They ignore the results theme … there's no
> **Copy Latex**, and **Copy** puts markup on the clipboard instead of a grid."

And they cannot be translated: a `Table`'s column titles and row labels go through `.()` like any
other string, an HTML literal does not.

### The rule

If the rows carry values — computed or reference — declare a `Table`. Fill computed rows in
`.run()`, static rows in `.init()` (section 6), and put the explaining sentence in `setNote()`.

Exempt, and the reviewer says so explicitly: **empty-state help** — a quick-start panel, a
glossary, an illustration of the expected data format, a two-column layout scaffold. Those are
prose in a grid shape, not data.

**Second-order:** a static table beside numbers the analysis already computed is a missed
opportunity, and sometimes a defect. The reviewer's case is a PPV/NPV table hardcoded at
Sen = 90% / Spe = 80% while `private$.pooled_sensitivity` and `private$.pooled_specificity` sit in
the same object — the one table about predictive values says nothing about the user's own test.
Worse in the same class: `meddecide/R/agreement.b.R:413,:462` print linear and quadratic kappa
weights (`1.00 / 0.75 / 0.50 / 0.00`) as "the weights this analysis is applying", with no caveat.
The formula printed two lines above is `1 - |i - j| / (k - 1)`, so those numbers are correct only
at k = 5. That is [section 20](#20-rule-a-displayed-statistic-is-computed-never-defaulted) wearing
a table's clothes. Counter-example to copy: `meddecide/R/decisioncalculator.b.R:1279` renders the
same panel shape and derives every number.

### Measured

97 HTML `<table>` blocks across the shipped surface of the five modules (187 more in promotion
debt) — **not 2**. Of the shipped ones: 33 carry computed values, 25 are static numeric grids, 27
are all-prose, 12 are exempt help. Per module: meddecide 47, jsurvival 25, jjstatsplot 13,
ClinicoPathDescriptives 9, OncoPath 3.

### Enforce it

Not gated. A bare `grep '<table'` would fail all 97, 12 of which the reviewer explicitly blessed —
~40% noise, which is how a gate gets ignored. The measured pair worth building is: **interpolated
cells** (an R value spliced between `",` and `"`, or a glue `{obj$field}`) — 35 shipped hits, 33/33
precision once "at least one interpolated cell is not a bare `.()` call" is added; plus **static
numeric grid** (a header row and ≥2 threshold-shaped cells) — 16 shipped hits, catching both sites
the reviewer named. Union ≈ 51 shipped at ≈94% precision, with the exemption keyed on the
*calling method name* (`.populateInstructions`, `.populateIntro`, todo-style builders), not on the
markup. Note that the interpolation detector scores **zero** on the file the reviewer was reading —
all three `diagnosticmeta` tables are static literals.


### Round 8: the class reached a HIGH (2026-10-23 meddecide)

The round-5 sweep counted 47 shipped `<table>` blocks in meddecide and none was converted. The
reviewer took the four that are data, not help, as the module's one HIGH: `psychopdaROC`'s
confusion matrices (core output, a stylesheet forcing Arial 14 px), `decisioncalculator`'s
bordered 2×2 summary (repeating `ratioTable`), `decisioncompare`'s `kable(format = "html")`
cross-tabs beside a `table()` printed into a Preformatted, and `lassologistic`'s suitability check
with its verdict carried by red/amber/green text. The fixes they gave are all in the module
already: an Array of `Table` with the criterion levels as `superTitle`d columns renamed in
`.init()`, `decision.r.yaml`'s `rawContingency`/`rawCounts` pattern, and a `setNote()` for a
verdict in words. APA tables do not encode a verdict in colour.

**Enforce it:** `check_html_tables` (WARN) — a `<table` or `kable(format = "html")` in a method
whose **name** is not help-like (`instruction`, `intro`, `welcome`, `guide`, `help`, `about`,
`glossary`, `explan`, `tutorial`, `example`, `usecase`, `methodolog`). On the audited build: the
reviewer's four, plus `agreement::.createSummary` (a computed Raw agreement / Kappa card grid, the
same shape as `decisioncalculator`'s — reviewer missed it) and two in `agreement::.run` (a
two-column welcome layout, exempt; the computed-variables banner, raised under notices). Across the
siblings on 2026-10-24: MD 6, CPD 10, JJ 9, JS 12, OP 0. The interpolation/static-grid pair above
remains the more precise spec; the name exemption is what made a WARN readable today.

### Round 9: a help-like name is not an exemption (2026-11-20 jsurvival [HIGH])

jsurvival's gate read `HTML <table> outside help methods: 0`, and the module's one HIGH was five
methods in four groups: the outcome recode summary shown on every run of five analyses, a
data-quality grid, the nomogram scoring guide, and two `cox.zph` results printed into a
Preformatted. Three blind spots, all closed in `check_html_tables`:

| Blind spot | Site it hid | Now |
|---|---|---|
| Any method whose name contains `guide`, `explan`, ... was exempt | `.formatQualityAssessmentGuide`, `.nomogramPointsGuide` | a help-named method is judged by its cells: a `<td>`/`<th>` that splices anything but `.()`, `.fmt()` or `jmvcore::format()` is a value |
| Only `R/*.b.R` was read | `.describeEventIndicator()` in `R/utils-eventindicator.R` | file-level functions are scanned; one counts as shipped when a shipped analysis calls it |
| No rule for printed objects | `setContent(paste(capture.output(print(zph)), collapse = "\n"))` ×2 | flagged as `(printed)` |

What the fix itself taught:

1. **Before converting a grid, look for a Table that already shows it.** datetimeconverter's grid
   repeated its own `qualityCounts` table row for row. Deleting it was the whole fix.
2. **Read the object, not its `print()`.** The nomogram guide parsed
   `capture.output(print(nom))` with regular expressions. `rms:::print.nomogram` builds those
   lines from `nom[[i]][[1]]`, `$points`, `$x` and `$x.real`; reading the same fields gives real
   numbers for `number` columns, which is what the finding asks for.
3. **One filler per shape.** multisurvival's main proportional-hazards test became a Table on
   2026-07-29, and its adjusted model and the `survival` analysis went on printing the same object
   until this round. `.fillCoxZphTable()` now fills all three tables.
4. **Rows that follow from the options are scaffolded in `.init()`** even when a shared helper
   fills them: `.initEventRecodeTable()` adds the row keys, `.fillRow()` fills or adds
   ([section 6](#6-rule-row-structure-that-isnt-result-dependent-belongs-in-init)).
5. **A user's level label in a cell is parsed as HTML by the client.** Break a `<` before a letter
   at the sink (`gsub("<(?=[A-Za-z/!?])", "< ", x, perl = TRUE)`), never `htmlEscape()`.
6. **Seven test files asserted the HTML cells.** They now read `table$asDF` and `table$notes`. An
   assertion on markup locks the markup in.

**Enforce it:** `check_html_tables` (WARN). With the three corrections, on 2026-11-22: jsurvival 5
on the audited build, exactly the reviewer's list, and 0 after the fix; OncoPath 0; meddecide 1
(`agreement::.createAboutPanel`); jjstatsplot 9; ClinicoPathDescriptives 11, one of them a printed
object (`vartree::.run`). Fixtures: the round-9 block of `tools/test_release_gate.py`. Class test:
"jsurvival computed values are Table rows, not HTML grids or printed text" in
`tests/testthat/test-jsurvival-library-audit.R`.

### Round 10: caught by the gate, shipped as a deferred WARN (2026-12-05 jjstatsplot [HIGH])

Between rounds 9 and 10, `advancedraincloud` moved its statistics to native `Table`s (taking
`jjstatsplot` from 9 hits down to 3), while `raincloud`'s four HTML tables (`statistics`,
`normality`, pairwise and omnibus `comparison` across 3 methods) were deliberately deferred. On
audited commit `cfe895f`, `check_html_tables` flagged all three methods (`raincloud::.generate_statistics`,
`.generate_normality_tests`, `.generate_group_comparisons`) with 100% precision — no detector blind
spot remained. On 2026-12-05, three modules are at 0 (`OncoPath`, `meddecide`, `jsurvival`),
leaving `jjstatsplot` (3) and `ClinicoPathDescriptives` (11). Treat any shipped `check_html_tables`
WARN as release-blocking: the reviewer has rated this class HIGH in three consecutive modules.

### Round 11: the printout beside the table, and the answer without one (2026-12-29 meddecide [HIGH], [MEDIUM])

`psychopdaROC` had a native DeLong table and, under it, a `Preformatted` block printing the same
comparisons again, with two figures no table had. The three kappa planners printed the required sample size
only as a sentence. The gate read 0 for both: `check_html_tables` wanted `print()` inside the `setContent()`
call, and here the captured text went through a variable or a helper first. Any captured print counts now.

- Before deleting a printout, list what it says that no table says, and give each item a cell or a note.
- Check that two figures belong to the same sample before putting them in one table. The DeLong standard
  errors come from the cases complete for all markers, the AUC table uses each marker's own cases, so they
  went into a small table of their own instead of the column the reviewer suggested.
- A planner has one answer. `rows: 1`, the inputs and the computed value as columns.
- A package's own printout is English in every language. If it is worth keeping, it goes behind a checkbox
  that is off by default.

**Enforce it:** `check_html_tables`, and `check_answer_without_table` (**FAIL**): an analysis that declares
text results and neither a Table nor an Image.

### Round 12: a Table can still hide a grid (2026-12-29 OncoPath [MEDIUM])

The two-rater cross-tabulation was a native `Table`, so no check complained. Its second column held a sentence per
row: "Benign: 38, EIN: 6, Adenocarcinoma: 0". Add one integer column per level in `.init()`, with the second
variable's name as `superTitle`. The recipe is in the
[tables guide](jamovi_tables_guide.md#counts-by-two-factors-one-integer-column-per-level).

**Enforce it:** `check_joined_counts` (**FAIL**).

### Round 13: a list is a table too (2026-12-29 jjstatsplot [MEDIUM])

`raincloud` and `hullplot` listed the outliers per group as `<li>A: 2 outliers detected</li>`, and `jjarcdiagram`
listed the network statistics the same way. `check_html_tables` looks for `<table>`, so it read 0. The figures could not
be formatted, sorted or pasted as a grid.

- Keep the result's name and change its type, when the author agrees. In a saved file, the old Html text is not put
  into the new Table; the table fills on the next run. Test that with a file saved by the old version.
- A statistic with a whole number, a decimal and a name (degree 4, held by "B") needs three columns: `count`
  (integer), `value` (number) and `details` (text).
- Sentences that interpret the figures move to an Html item of their own.
- Tests that parsed the list read cells now (`tests/testthat/helper-jjstatsplot-tables.R`).

**Enforce it:** `check_html_number_lists` (**FAIL**). Sentences per group that are not figures stay, with
`# html-list: <method> <why>`.

### A styled layout stands beside the table (2026-12-31, updated 2027-01-01, user decisions)

Styled HTML tables (arsenal, finalfit, gtsummary, tangram, janitor) are what `crosstable` and `tableone` are for. **Never
replace one with a native table. Add the native table and keep the styled one.** The 2026-12-18 conversion below removed
the finalfit and janitor layouts; both came back on 2026-12-31.

- **The native table is the default output of every style.** The styled version shows with one Bool option, `styledTable`
  ("Styled table", default `false`, last option, next to the style list). Off means it is not computed.
- Both read the same computed values: arsenal's data frame, gtsummary's `table_body`, the tangram cells. The class test
  compares the cells of the two.
- p-values, counts and test statistics are number columns, unrounded. The name of the test is a footnote on p. A
  composite cell such as "48 (52.2)" stays text.
- Escape the user's labels (`kable(escape = TRUE)`), and write no colours of its own (results theme).
- Declare it at the method: `# styled-html: <method> <why>, beside <table>`. `check_html_tables` accepts it only when that
  table exists in the same file. The check cannot see a table that a package writes, so list the styles by hand.
- If a reviewer asks for the grid as a native table, the answer is the table beside it, not a removal.

### Round 14: what the main output looks like (2026-12-29 ClinicoPathDescriptives [HIGH], [LOW])

- **A cross-tabulation puts the categories across the top.** One column per level of the column variable, built in
  `.init()` with `addColumn(superTitle = )`; observed, expected and percentages are stacked with the `1[observed]`,
  `1[expected]` column names that jmv uses, so each statistic keeps its own format. Not one row per cell. Set a level's
  title after `addColumn()`, which would translate a category called "Yes". Limit the number of columns and say so in
  a note. `check_cell_lists` (**FAIL**) finds tables with a row-level and a column-level column.
- **Explanation panels need a checkbox, off.** Help in an empty analysis is fine. "About this analysis", assumptions,
  guidelines, interpretation and report sentences beside a result are optional. A caution about this user's data is not
  explanation: it is a notice or a table note and shows with the box off. Use the explanations checkbox the analysis
  already has before adding one, and read the panel first: two of the eleven moved on 2027-01-01 held a caution (the log
  scale in `raincloud`, the limits of "Equal variances" in `jjbetweenstats`). Start-up help leaves by itself:
  `visible: (length(dep) < 2)`, without a sentence such as "Ready for analysis" in its place. A panel that appears only
  when the data has a problem is declared with `# data-caution: <item> <why>`. `check_always_panels` (**FAIL**).
- **No "Decimal places" option for a table.** jamovi has that setting. Sentences take the precision of the data. Plot
  labels may have the option. No check: it cannot tell a plot from a table.
- **No second table with the same numbers.** Move the figures that only the "detailed" version had into the first one.

### ClinicoPathDescriptives, 2026-12-18: the last two shipped hits

`crosstable::.tableFinalfit` and `tableone::.renderTable` printed a data frame with
`kableExtra::kable(format = "html")`. Both are native tables now (`finalfitTable`,
`frequencyTable`), under new result names so a saved `.omv` never restores an Html element into a
Table (`Group$fromProtoBuf` skips a name it does not know). What the conversion taught:

1. **A composite cell stays text; the statistic beside it becomes a number.** finalfit's
   `"48 (52.2)"` cells are text. Its p-value was a 3-decimal string; the column is `number` with
   `format: zto,pvalue`, filled from the unrounded value the analysis already recomputed.
2. **Proportions go in a `pc` column.** janitor's `adorn_pct_formatting()` turned 0.667 into the
   string `"66.7%"`. The table stores 0.667 and jamovi formats it, so the user's decimal setting
   applies and the formatting step, with its own failure path and test, is gone.
3. **Columns that follow from the data header are laid down in `.init()`.** The finalfit table has
   one column per level of the grouping variable: `addColumn(index = ...)` from
   `levels(self$data[[group]])` in `.init()`; `.run()` hides the column of a level that has no
   rows left and adds any it did not foresee.
4. **Prose that sat around the grid becomes `setNote()`.** The "Not tabulated" box and the legend
   of the two percentage columns are table notes.
5. **About 35 assertions in 14 test files parsed the markup.** They read `asDF` through
   `tests/testthat/helper-descriptives-tables.R` now.

**Still HTML in these two analyses, and not seen by the detector:** the gtsummary, arsenal and
tangram styles of `crosstable`, and the gtsummary and arsenal styles and the printed `tableone`
style of `tableone`. They call the package's own HTML writer (`as_kable_extra()`,
`summary(text = "html")`, `tangram::html5()`), so no `<table` or `kable(format = "html")` literal
appears in our source. A 0 from `check_html_tables` for this module means the two `kable()` sites
are gone, not that every grid is a Table. The reviewer rated them HIGH on 2026-12-29; every style has a native table
since 2027-01-01 (round 14 above).

---

## 27. Rule: the module's own prose must agree with itself

### Why

2026-09-22 OncoPath [LOW]: four ways a module contradicts itself in the files a prospective user
reads first. `DESCRIPTION`, `README.md` and `jamovi/0000.yaml` are read by different people
through different doors, and only `0000.yaml` is generated from the umbrella — so a correction
made where we author does not reach where the user reads.

### The rule

**Capability claims.** If one file qualifies a named clinical standard, every file must.
OncoPath's `0000.yaml` says the waterfall thresholds are *"adapted from RECIST v1.1, but this is
NOT a RECIST v1.1 implementation"* and explains why; `DESCRIPTION:13` advertises *"RECIST …
criteria analysis"* and `README.md:59` promises *"Built-in … RECIST guidelines"* — 6 claim sites
against 1 disclaimer. For a clinical audience that is a claim they will act on. Worse, and found
in the same sweep: `jsurvival/README.md` advertises **five analyses the module does not contain**
(stage migration, alluvial, subgroup forest, time-dependent ROC, IDI — all of them `D`/`P` in the
umbrella or shipped elsewhere). Not gate-able: judging whether a claim is qualified needs a
reader. It belongs on the release checklist.

**One bug-report URL.** OncoPath sent `DESCRIPTION`'s readers to `sbalci/OncoPath/issues` and the
jamovi library's readers to `sbalci/ClinicoPathJamoviModule/issues`. Four of the six trees
disagreed with themselves. Watch for "Discussions" links that point at `/issues`.

**Description block scalars.** `description: main:` must be **one `>` folded paragraph with no
blank line**. A `|` literal block keeps every newline, and jamovi renders each as a paragraph
break; jmvtools additionally truncates at the first blank line and silently drops the rest.
Measured: `jjdotchart` lost 25 of its 28 lines, `crosstable` 11 of 12, `sequentialtests` 10 of 14 —
none of it visible except in the library listing. Test the **resolved value**, not the block style:
a `>` block containing a blank line folds to a newline too, and a single-line `|` is harmless.
`options[].description.R` is out of scope — it reaches `man/*.Rd`, where newlines do not matter.

**Dataset descriptions.** Two example datasets that describe themselves identically cannot be told
apart in the data picker. OncoPath's `waterfall_percentage_basic.omv` and
`waterfall_raw_longitudinal.omv` — the two input modes the waterfall description itself
distinguishes — both read *"Example analysis for Waterfall Plot."*

**No pointer to what has not shipped.** 2026-10-23 OncoPath [LOW]: the `waterfall` description in
`0000.yaml`, `waterfall.a.yaml` and the in-analysis guide (`R/waterfall.b.R`) ended *"use the
lesion-level RECIST v1.1 analysis. It will be available in upcoming releases."* The library listing
shows that text, and the user who follows it finds an empty menu. End the sentence at what the user
can do now ("sum the target lesions per visit first"), and add the pointer when the analysis ships.
The same sweep found `ClinicoPathDescriptives` `crosstable.a.yaml`: *"… are planned but not yet
available."*

### Enforce it

`check_forward_refs` (WARN; OncoPath 3, ClinicoPathDescriptives 1 when added; 0 in all five siblings since
2026-10-24. Promote to FAIL once the umbrella's generated `0000.yaml` is regenerated).
`tools/release_gate.py`: `check_description_newlines` (23 shipped / 139 debt when added — WARN
until the sweep clears it, then FAIL), `check_issue_urls` (4 of 6 trees red when added),
`check_dataset_descriptions` (1 hit; also FAILs a `datasets:` entry whose `.omv` is missing).
The capability-claim half has no detector and says so above.

---

## 28. Rule: seeding the RNG must not outlive the function that did it

### Why

Every analysis in a jamovi session runs in **one** R process. A bare `set.seed(42)` therefore
does not seed *your* bootstrap — it seeds the engine. The next analysis the user adds, which
resamples without setting a seed of its own because it has no reason to, now draws from a
deterministic stream and returns the same "random" bootstrap CI on every run, for the rest of
the session. Nothing errors and nothing looks wrong; the numbers are simply no longer random.

The 2026-09-16 meddecide audit found the same module using three idioms at once —
`withr::local_seed()` in `nogoldstandard` and `psychopdaROC`, a hand-rolled `.Random.seed`
save/restore in `enhancedROC` and `decisioncurve`, and six bare `set.seed()` calls in
`agreement` and `lassologistic`. Only the third shape leaks.

### The rule

Seed **scoped to the function**, never globally.

```r
# WRONG - the engine keeps this seed after the function returns
.bootstrapCI = function(x) {
    set.seed(self$options$random_seed)
    replicate(1000, mean(sample(x, replace = TRUE)))
}

# RIGHT - withr restores the previous RNG state on exit
.bootstrapCI = function(x) {
    withr::local_seed(self$options$random_seed)
    replicate(1000, mean(sample(x, replace = TRUE)))
}
```

`withr::local_seed()` is the house idiom. `withr::with_seed(seed, expr)` and an explicit
`.Random.seed` save/restore pair are equally correct and are not flagged; three idioms in one
module is a readability problem, not a defect.

The scope must begin **before the first random operation**, including feature selection,
preprocessing, fold allocation and threshold-CI bootstraps. A seed before the final fit can be
too late (external jYS mLR audit, 2026-10-03). Verify repeatability and restoration on normal/error
exits, with and without an existing `.Random.seed`. `check_bare_set_seed` does not prove timing.

**Say which seed produced the numbers.** Whenever the result the user reads depends on the
seed — bootstrap CIs, permutation p-values, MCMC — expose the seed as an option with a default
and print it beside the result, so the run can be reproduced. Which `statsExpressions` results
are seed-dependent is tabulated in the memory note `reference_statsexpressions_seed_dependent_results`.

### Enforce it

`tools/release_gate.py` → `check_bare_set_seed` (WARN). It splits each file into functions,
blanks string literals and comments first (so generated R code in a `.asSource()` template is
not a hit), and flags a function that calls `set.seed()` without also mentioning `.Random.seed`
or `preserve_seed`. Shipped count across all five modules on 2026-09-23: **0**.

---


## 29. Rule: nothing may be derived from which analyses a module holds today

### Why

A module's membership is not a property of the module. It is one line per analysis —
`menuGroup:` in `jamovi/<fn>.a.yaml` — and a `T` / `P` / `D` suffix moves an analysis out
of the production module for as long as someone is working on it. `_updateModules.R` then
deletes that analysis's files from the generated sibling. Membership is a *verb*.

Everything derived from a snapshot of that membership silently becomes a claim about a
moment rather than about the module. Three instances, all of them measured:

1. **The dependency list.** While `agreement` sat at `menuGroup: meddecideT` (2026-09-23),
   six packages it alone used — `DescTools`, `irrCAC`, `lme4`, `lmerTest`, `psych`, `vcd` —
   had no caller left in meddecide. They were added to `prune_imports` in
   `_updateModules_config.yaml` and their `@importFrom` tags deleted from the sibling's
   hand-maintained `R/zzz_imports.R`. Every signal agreed: the gate read
   `Imports: 31 checked, 6 unused`, and the module built and installed cleanly.
   `prune_imports` is a standing DELETE order — the only way to remove an Import — so this
   wrote a temporary state into permanent config. Restoring `menuGroup: meddecide` made
   `prune_conflicts()` raise a plan error naming five of the six. Without that guard
   meddecide would have shipped `agreement` installed but unable to run: the exact shape of
   the 2026-09-16 OncoPath CRITICAL, where pruning `magrittr` left `waterfall` unrunnable.

2. **The audit test's analysis list.** `tests/testthat/test-meddecide-library-audit.R`
   reads `R/<name>.b.R` for a hard-coded list of 15 analyses. With `agreement` parked, its
   files were absent from the sibling and seven tests ERRORED with `cannot open the
   connection`. Nothing in that output said "this analysis is not in this module" — a
   clean module read as eight failures. Bringing `agreement` back took it to zero with no
   change to any test.

3. **A sibling's `importFrom` tags** — §19, already documented: `swimmerplot` got
   jmvcore's `.()` from `waterfall.b.R`, so suffixing `waterfall`'s `menuGroup` with `T`
   took the only tag out of OncoPath.

### The rule

Derive membership; never record it. When you must record it, record *why*, and make the
recording fail loudly when the reason expires.

Concretely, before adding a `prune_imports` entry:

```sh
# Is any analysis of this module parked right now? If yes, the Imports you see are a lie.
grep -l 'menuGroup: <module>[TPD]' jamovi/*.a.yaml
```

WRONG — derived from what ships today, with no record that it was a snapshot:

```yaml
    prune_imports:
      - "DescTools"   # nothing in meddecide calls it
      - "vcd"
```

RIGHT — the entry names the condition under which it stops being true, or it is not made
at all:

```yaml
    prune_imports:
      # `psych` stays: every psych:: in agreement.b.R is a comment or a user-facing string
      # saying the result agrees with psych::cohen.kappa -- not one call. prune_conflicts()
      # PARSES, so comments are not uses; never re-implement it as a grep.
      - "psych"
```

For a test, derive the list instead of writing it down:

```r
# WRONG - a claim about a moment
analyses <- c("agreement", "cotest", "decision", ...)

# RIGHT - a claim about the tree under test
analyses <- sub("[.]a[.]yaml$", "",
                basename(list.files(file.path(root, "jamovi"), pattern = "[.]a[.]yaml$")))
```

and when a specific analysis genuinely must be present, say so by name:

```r
skip_if_not(file.exists(f), "agreement does not ship in this module")
```

A skip naming the analysis is diagnostic. `cannot open the connection` is not.

### A mention is not a use

Deciding "unused" is the load-bearing step, and grep cannot do it. Measured on
`R/agreement.b.R` against R's own parser (`SYMBOL_PACKAGE` tokens), 2026-09-23:

| package | raw grep | line-at-a-time masker | whole-file masker | R parser |
|---|---:|---:|---:|---:|
| `psych` | 7 | 1 | **0** | **0** |
| `vcd` | 18 | 4 | **3** | **3** |
| `DescTools` | 3 | 1 | **1** | **1** |

All seven `psych::` occurrences are comments or user-facing strings. A line-at-a-time
masker still reports one, because `agreement.b.R:7616`
(`<code>psych::cohen.kappa()</code>`) sits inside a multi-line HTML string whose own line
carries no quote character. That single false positive is the whole difference between
"psych is prunable" (true) and "psych is used" (false). Strip strings and comments across
the whole file, or use the parser.

### Enforce it

- `prune_conflicts()` (`_updateModules_utils.R:612`, called from `_updateModules_plan.R`)
  already refuses at **plan** time when a prune entry collides with a file the module will
  ship, so nothing broken reaches disk. It parses, and it deliberately counts only shipped
  files — `tests/testthat/test-update-modules-plan.R:396` and `:410` pin both behaviours.
  That guard fires on the way *back*, after the promotion work is already done.
- `tools/promotion_screen.py` now counts the collision *in advance*, as a promotion
  blocker weighted like any other (§24). Run it before promoting anything:

  ```sh
  python3 tools/promotion_screen.py --no-git   # ends with the prune_imports collision list
  ```

  Measured 2026-09-23: **0 shipped**, **54 parked analyses** across meddecide (29),
  OncoPath (17), jsurvival (4) and ClinicoPathDescriptives (3). Every one of those is a
  plan error waiting for whoever removes its suffix.
- The `learn` sweep that produced this section found the 54 only after the detector was
  widened to `(?:Extra)?[DPT]+$`: a hand-written sweep matching `[TPD]$` saw 30 and missed
  every `...ExtraD` group. Reconcile a detector against a hand list before trusting either.

---
## 30. The official process: requirements, submission, updates

Sections 2–29 come from the reviewer. This one comes from jamovi's own published process. The submission
form (added upstream 2026-09-30, linked from the tutorial 2026-10-07) replaced the old
"email contact@jamovi.org" route:
[Distributing Modules](https://dev.jamovi.org/tutorial/tuts0111-distributing-modules),
[Module Datasets](https://dev.jamovi.org/tutorial/tuts0110-module-datasets) and
[Submit a Module](https://dev.jamovi.org/submit). Copies are vendored (2026-10-08) in
`development-documentations-dev.jamovi.org-master/` as `tuts0111-distributing-modules.md`,
`tuts0110-module-datasets.md` and `submit.md`. The "here" column was measured on 2026-10-08
across the five submodules.

### A `.jmo` is not a release

`jmvtools::install()` writes `<Module>.jmo`, and a tester can side-load it: jamovi library
(the plus icon) → **Side-load** tab. But a `.jmo` runs only on the OS, the CPU architecture
**and** the jamovi series (solid or current) it was built on. That gives eight setups, because
R packages with compiled C/Fortran code are built per R version, OS and architecture. A `.jmo`
built on this Apple Silicon Mac does nothing for a Windows pathologist. Side-load only to
testers whose setup matches yours. Only a library listing reaches everyone, because jamovi
then builds the module for every platform and every future jamovi version.

### Step 1: the library requirements

| Requirement (official wording, condensed) | Here (2026-10-08) | Check |
|---|---|---|
| **Name** distinctive, no dot (jamovi fails to load it), does not embed "jamovi"; renaming later touches `0000.yaml`, `DESCRIPTION` and file names | ClinicoPathDescriptives, jjstatsplot, jsurvival, meddecide, OncoPath: all pass | `grep '^name:' jamovi/0000.yaml` |
| **Documentation**: clear analysis titles and descriptions | §12, §27 | `release_gate.py` |
| **Example data** bundled as module datasets, plus usage notes in `README.md` or the form's comments box | 17 datasets, all `.omv`, all tagged | see "Datasets" below |
| **Stability** with missing data, special characters in variable names, and empty datasets (via input checks) | §22, §25 | testthat |
| **Build**: `jmvtools::install()` runs without errors | checklist item 12 runs `prepare()`; `install()` is the official bar | `jmvtools::install()` |
| **Metadata**: accurate `DESCRIPTION` summary and authors | §27 | — |
| **Clean repository**: no `build/`, `dist/` or `*.jmo` in git; `.gitignore` covers them | nothing committed in any module; all five `.gitignore` list `build/` and `*.jmo`, **none lists `dist/`** | `check_artifacts` FAILs a tracked *or unignored* file under `build/`/`dist/` |
| **Licence**: OSI-approved, declared in `DESCRIPTION`; **AGPL-3 not accepted**; GPL2+ recommended; shipping a GPL package makes a combined work that must be GPL | all five `GPL (>= 2)` | `check_license` (below) |
| **English** at minimum | English is the source language | — |

**Keep the "or later".** `usethis::use_gpl_license(version = 2)` (2024-11-02, every repo) writes
`GPL (>= 2)`, not GPL-2-only, and the `(>= 2)` is what makes the dependencies fit. Each submodule
ships packages under GPL-3, LGPL-3 or Apache-2.0 (`pROC`, `insight`, `timechange`, `RColorBrewer`, …;
18–38 per module, 4 in OncoPath, measured 2026-10-08). None of those combines with GPL-2-only, but all
of them combine with `GPL (>= 2)` taken as GPL-3. Its SPDX form, in `CITATION.cff` and `codemeta.json`,
is `GPL-2.0-or-later`. Bare `GPL-2.0` is the deprecated id for *only* (all six aligned 2026-10-08).

**Inspect transitive dependencies in the module's `build/` folder.** R uses `|` to
offer a choice of licenses. For meddecide 1.1.9, `epiR` brings in `pander`, which
declares `AGPL-3 | file LICENSE`. The installed `LICENSE` contains OSL-3.0,
the option selected for the library submission. [Writing R Extensions](https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Licensing) ·
[Open Software License 3.0](https://opensource.org/license/OSL-3.0)

`check_license` recognizes an explicit OSL-3.0 alternative or an alternative
`file LICENSE` or `file LICENCE` headed Open Software License 3.0. An unresolved
AGPL declaration fails the check for the module itself and produces an advisory
for a bundled dependency. To trace a package to the import that brings it in, resolve
`tools::package_dependencies(<Imports>, recursive = TRUE)` against `installed.packages(fields = "License")`.

### Datasets: the `0000.yaml` contract

- Files sit in `data/` at the module root, as `.omv` (recommended: it keeps variable types,
  descriptions and analysis state) or `.csv`.
- A top-level `datasets:` block has one entry per file. `name` (a **unique** identifier),
  `path` (a filename inside `data/`) and `description` are **required**; `tags` is optional
  and groups datasets in the library.
- Datasets must be **small**, for demonstration only, and **public**: everyone who installs
  the module downloads them. They must hold no sensitive, confidential or personally
  identifiable information. In a pathology project this is the rule with teeth: ship only
  synthetic data or public de-identified data, never an export from a real cohort. The 17
  shipped files were not audited for this on 2026-10-08; the largest is 1.9 MB (jjstatsplot).
- Verify in the app: `jmvtools::install()`, then ☰ → **Open** → **Data Library** → the module.
- Here, `document_module_omv()` (`_updateModules_utils.R`) appends an entry for every
  undocumented `.omv`, and builds `name` and `description` from the file stem. Two files that
  share a stem (the `waterfall_*` pair, §27) therefore get one `name`. `check_dataset_descriptions`
  FAILs a missing required field, a repeated `name`, a format other than `.omv`/`.csv`, or a
  missing file, and WARNs on repeated descriptions. Its rules are pinned by
  `python3 tools/test_release_gate.py`.

### Ribbon icon: `menuIcons:` in `0000.yaml` (2026-12-05 jjstatsplot [LOW])

Placing an SVG at `jamovi/icon.svg` is not enough: jamovi shows the default ribbon icon unless
`jamovi/0000.yaml` declares a top-level `menuIcons:` mapping whose keys match each shipped
`menuGroup` **verbatim**:

```yaml
menuIcons:
  JJStatsPlot: icon.svg
```

Rules:

- **One copy only:** keep the SVG in `jamovi/icon.svg` (`viewBox="0 0 74 44"`, compact, no
  `<script>` tags, no external `http(s)://` references or editor bloat) and delete any duplicate
  `inst/jamovi/icon.svg`.
- **Exact `menuGroup` keys:** every key must match a shipped `menuGroup` in the module's
  `.a.yaml` files (`JJStatsPlot`, `OncoPath`, `Exploration`, `Survival`; note `meddecide` ships
  both `meddecide` and `Power`).
- **Upstream now documents it (2026-12-17):** `api_module-icons.md` (jamovi 28.21+; icons may also live in a
  `jamovi/icons/` subfolder; jmvtools 29.x fails the build with a message naming the menu group when the file
  is missing, not `.svg` or outside `jamovi/`).
- **`minApp` does not need to change:** `jamovi-compiler` (`0.3.5`) deep-copies top-level keys in
  `0000.yaml` into `jamovi.yaml` and `jamovi-full.yaml`, and older jamovi builds (verified against
  local jamovi `28.19.0.0` `modules.py`) safely ignore `menuIcons:`.
- **Sweep (2026-12-05, before the jjstatsplot fix):** all five siblings and the umbrella carried
  both copies and lacked `menuIcons:`. The [2026-12-08 follow-up](#round-10-follow-up-2026-12-08)
  verified the jjstatsplot declaration in source.
- **Enforce it:** `tools/release_gate.py` `check_menu_icons` (WARN). A shipped module with the
  canonical `jamovi/icon.svg` needs a mapping from a shipped group to that file. An empty map
  leaves the icon unused. The gate checks source metadata and assets. Use jamovi to verify the ribbon.

### `minApp` format and CRAN-snapshot dependency floors (2026-12-05 jamovi 2.7 build feedback)

- **Always use 3-part semver (`minApp: 28.0.0`), never unquoted 2-part `28.0`:** `js-yaml` parses
  unquoted `28.0` as numeric `28`, crashing `jamovi-compiler/index.js:323`
  (`packageInfo.minApp.split is not a function`).
- **CRAN-snapshot floors also require raising `minApp`:** jamovi 2.7 ships `ggforce 0.4.2`, so a
  module declaring `ggforce (>= 0.5.0)` in `DESCRIPTION` (`jjstatsplot` for built-in C++ concave
  hulls) fails lazy-load on 2.7 builders and requires `minApp: 28.0.0`.
- **Enforce it:** `tools/release_gate.py` `check_min_app` (**FAIL** on non-string or non-`x.y.z`
  `minApp` and on shipped modules declaring `ggforce (>= 0.5.0)` under `minApp < 28.0.0`).

### Step 2: submitting

- Use the form at <https://dev.jamovi.org/submit>. It asks for the GitHub repository URL
  (required), a subdirectory (optional; each of our modules sits at its repository root, so
  leave it empty), and comments (optional, up to 5000 characters). Use the comments to
  introduce the module and say how to use its example data.
- jamovi emails the **`maintainer:` in `jamovi/0000.yaml`** to confirm the submission, and
  emails the outcome there too. All five modules name
  `Serdar Balci <serdarbalci@serdarbalci.com>`; that inbox has to be read, or the submission
  stalls unconfirmed.
- Review takes 1–2 weeks, by the jamovi team or a community member. Feedback arrives as an
  email thread or as a GitHub issue on the repository.

### Step 3: updating a listed module (the path this project uses)

1. Increment the version in **both** `jamovi/0000.yaml` and `DESCRIPTION`. jamovi compares
   these to tell users an update exists.
2. Push to GitHub.
3. **Tell the jamovi team** by email or in the jamovi Slack. A push alone publishes nothing.
4. The team publishes, usually once a week, on Mondays. Plan hotfixes around that: a fix pushed
   and announced on a Tuesday can reach users six days later.

Two notes for this project:

- `_updateModules.R` already stamps one version into `DESCRIPTION`, `CITATION.cff`, `0000.yaml`
  and every `.a.yaml` (§1), so step 1 is done on every regeneration.
- `.github/workflows/release.yaml` runs on push, independently of "R validation", and writes the
  placeholder `Release <v>.` when no `NEWS.md` heading matches. 1.1.2 was tagged while validation
  was red on the same commit (2026-10-23). A published body can still be replaced with
  `gh release edit v<version> --notes-file <file>`; the tag cannot be re-cut.
- The page asks for [Semantic Versioning](https://semver.org/), e.g. `1.0.1` → `1.0.2`. Our
  versions are four components and zero-padded (`1.0.83.06`). SemVer allows three components
  and no leading zeros, and §1 already notes that the release workflow publishes nothing for a
  four-component version. Nobody has measured how jamovi orders such versions. Changing the
  scheme touches the updater and all five modules, so that decision is open, not settled here.

---

## 31. Learning from external audits

The user-supplied jYS audit of 2026-10-03 and modification report of 2026-10-10 cover jYS 1.1.5.
The audit has 35 headings (1 HIGH, 14 MEDIUM, 18 LOW, 2 INFO); the modification report addresses
the first 15 plus a plot export/restoration issue. Its 186 reported passing tests were not run
here. Neither document establishes the presence or absence of a defect in our modules.

The [external audit learning guide](jamovi_external_audit_learning_guide.md) contains source
fingerprints, a classification of every finding, detector limits and concrete regression recipes.
Use its checks when the corresponding surface is present:

- A → B cache transitions compared with fresh B, including nested images and Output columns.
- Exact original-row-ID/value pairs after filtering, missingness and reordering.
- Class-label encodings, probability meaning, Brier versus accuracy, and training/CV/OOB provenance.
- Scoped seeding before selection; preprocessing confined to training folds.
- Survival origin, start-stop compatibility, subject-level standardisation and variance labels.
- Shared UI controls, non-destructive enable conditions, structural row keys and numeric missingness.
- Separate resize, protobuf restoration, `.omv` reopen and native PNG/PDF export evidence.

**Enforcement boundary:** existing static gates catch some syntax and state patterns. They cannot
prove these semantic properties. Add analysis-specific numerical or lifecycle tests when working
on an affected analysis; do not mark a module clean because a generic gate passed. A documentation
learning pass records those gaps and updates the teaching material without inventing a fix count
or importing the external module's build restrictions, punctuation rules or unverified overrides.

---

## 32. Rule: an estimate, its interval and its p-value are columns

### Why

Round 15 (jsurvival 1.2.2, [HIGH] and two [MEDIUM]). The hazard ratio tables of four analyses held
`1.45 (1.10-1.92, p=0.009)` as text in one cell, Time Interval Calculator printed its mean and confidence limits as lines
in an HTML panel, and nine tables got `column1`, `column2` while the analysis ran. These are the numbers people copy
into papers. As text they ignore the user's number format, cannot be sorted and arrive in R as strings to take apart.

### The rule

- One `number` column each for the estimate, the lower limit, the upper limit and the p-value, filled with the
  unrounded value from the model. `superTitle:` keeps the limits together, and names the model when two stand side by side.
- A probability is a proportion with `format: pc`. A p-value has `format: zto,pvalue`. A ratio has no format.
- A value that does not exist is `""`, with a footnote on the estimate that gives the reason: reference level, not
  estimable, no patients. Never `NA`, which prints as `NaN`.
- The ready-made text for a manuscript may stay as one more column, `visible: (combinedText)`, behind a checkbox that is off.
- Every column is declared in the `.r.yaml` with a real name. If the options or the levels of a variable decide the
  columns, add them in `.init()`. `columns: []` without that is a fault.
- The main result of an analysis is a Table. A panel can explain it, not replace it.

```yaml
# WRONG
- name: fittedTable
  type: Table
  columns: []                 # or one text column, title: HR (95% CI, p)

# RIGHT
- name: fittedTable
  type: Table
  columns:
    - {name: variable, title: Variable, type: text}
    - {name: hr,    title: HR,    type: number}
    - {name: lower, title: Lower, type: number, superTitle: 95% Confidence Interval}
    - {name: upper, title: Upper, type: number, superTitle: 95% Confidence Interval}
    - {name: p,     title: p,     type: number, format: 'zto,pvalue'}
    - {name: HR_text, title: 'HR (95% CI, p)', type: text, visible: (combinedText)}
```

### Enforce it

`check_combined_cells`, `check_undeclared_columns`, `check_number_lines` and, for formats written in R code,
`check_inert_formats` in `tools/release_gate.py`. They read names, titles and `sprintf()` patterns, so a combined cell built
in a helper under a neutral title passes. Test the numbers as well: compare each column with the model at 1e-8, and read
the blank cells with `getCell()$value`, because `$asDF` shows `""` in a number column as `NA`.

Renaming or splitting a column breaks scripts that read it. List the old and new names in `NEWS.md`.
