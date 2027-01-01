# Guide Files Index

**Location:** `/vignettes/*_guide.md`

This directory contains comprehensive guides for jamovi module development in the ClinicoPath project.

**Setting up a dev machine?** Install jamovi 28.3+, jmvtools 28.3.1+ and the current jmvcore:
[`jamovi_module_patterns_guide.md` → Installing Current jmvtools and jmvcore](jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore).

---

## Primary Guide (START HERE)

### 📘 `jamovi_module_patterns_guide.md` - **Comprehensive Jamovi Development Guide**

**Created:** 2025-01-17
**Source:** Analysis of jmvbaseR official example module + ClinicoPath production implementations

**Use this guide for:**
- Starting a new jamovi analysis
- Understanding module structure
- Declaring package dependencies (DESCRIPTION `Imports` vs `Remotes`)
- Installing current jamovi, jmvtools and jmvcore
- jamovi 28.3 features (`File` option, `Text` result, `mode: vector` images), `minApp`
  gating, testing under CRAN jmvcore
- Data handling and state management
- Formula building for statistical models
- Plot rendering and state serialization
- Output patterns (tables, plots, HTML, Text, preformatted)
- Best practices and common pitfalls

**Contents:**
1. Module Structure & 4-File Architecture (incl. DESCRIPTION `Imports`/`Remotes`)
2. jamovi 28.3 Features: installing jmvtools/jmvcore, `minApp` gating, testing under CRAN jmvcore
3. Data Handling Patterns (jmvcore functions)
4. State Management (why & how)
5. State Serialization Solutions (tibble → list fixes)
6. Formula Building (from jmvbaseR)
7. Syntax Generation (.asSource methods)
8. Output Patterns (5 types)
9. Best Practices (DO/DON'T lists)
10. jmvcore Function Reference

---

## Release Gate (READ BEFORE SUBMITTING TO THE JAMOVI LIBRARY)

### 🚦 `jamovi_library_review_guide.md` - **What the jamovi library reviewer checks**

**Created:** 2026-08-20
**Source:** The real audit reports in `jamovi-library-audit/` (ClinicoPathDescriptives,
jsurvival, meddecide, OncoPath, jjstatsplot — rounds 2026-07-13, 2026-08-17/18, 2026-09-15, 2026-09-16, 2026-09-22, 2026-10-23, 2026-11-20, 2026-12-05 and 2026-12-29),
plus the same reviewer's audits of four OTHER modules — MetaJam, snowRMM, CompositeSEM and jYS
(2026-09-15 to 2026-09-21) — which is where §20–§23 come from. Reading an audit of someone else's
module is the cheapest way to find a class of defect before it is found in ours.
The user-supplied jYS follow-up (2026-10-03) and remediation account (2026-10-10) are reconciled
in §31 and the [external audit learning guide](jamovi_external_audit_learning_guide.md).

**Use this guide for:**
- The pre-submission checklist (runnable commands, one per finding class)
- The findings that recur across modules, and why each round's still came back (§18)
- [ClinicoPathDescriptives round 4](jamovi_library_review_guide.md#classification-of-the-nine-descriptives-findings)
  covers nine findings, [plot restoration](jamovi_plots_guide.md#checking-a-restored-heatmap)
  and [Turkish output checks](jamovi_i18n_guide.md#checking-translated-output-in-the-sibling)
- [jjstatsplot Round 10 follow-up](jamovi_library_review_guide.md#round-10-follow-up-2026-12-08), with audited and current gate counts, plus R-side notice and table checks
- Knowing which fixes the reviewer treats as MEDIUM/HIGH vs. polish
- **Promoting an analysis out of a `D`/`P`/`T` menuGroup (§24)** — promotion is a release, and
  the debt lives there, not in the shipped surface
- **Submitting a module or shipping an update (§30)**: jamovi's official requirements, the
  form at <https://dev.jamovi.org/submit>, example `datasets:`, and bump → push → notify → Monday

**Contents:**
1. Pre-submission checklist
2. Findings that recur across every module
3. Render functions must NULL-guard `image$state`
4. HTML output must be theme-safe (dark mode)
5. `setVisible(FALSE)` is not an error mechanism
6. Row structure that isn't result-dependent belongs in `.init()` — raised against meddecide in **all three** of its audits, because the rule existed and the detector did not; now `check_init_row_structure`, which judges the *table* rather than the `addRow()` call (620 unreadable grep hits → 1)
7. No named HTML entities except the structural five
8. `warning()` is invisible to jamovi users
9. Translatable strings are whole sentences
10. Every package used must be declared — including base packages
11. Dead code must not reference a schema that no longer exists
12. UI label conventions
13. **Notices: the native element, and the `insert()` trap** — `type: Notice` in `.r.yaml` does not compile (still absent from the jmvtools 28.3.1 schema), but `jmvcore::Notice` at run time DOES work. The crash we blamed on it for ten months was `Group$insert()`'s missing bounds check
14. Encoding review findings as tests
15. `requiresData` is a contract with `self$data` at render time
16. Never wrap `jmvcore::reject()` in a catch-all `tryCatch`
17. Image state holds drawing data, not models or datasets
18. Why round 3 still found things: how rules decay
19. A bare symbol must be importable from the submodule's own namespace
20. **A displayed statistic is computed, never defaulted** — no literal SE, no `rnorm()` estimate, no `# Placeholder` reaching a shown column
21. **Column `format:` tokens are comma-separated and exact** — `zto:4` is one unknown token and jamovi drops it in silence (cost us 519 columns)
22. **A user's column name is not a regular expression** — `.stripPrefix()` / `startsWith()` / `fixed = TRUE`
23. **Plot colours come from jamovi's palette** — `jmvcore::colorPalette(n, theme$palette)`
24. **Where the debt actually lives: promotion, not release**
25. **An unconfigured analysis is not an error** — nothing selected: silence; partly selected: INFO naming the empty boxes; fatal: `jmvcore::reject()`, never a banner
26. **Tabular data belongs in a `Table` result** — HTML loses the theme, Copy, Copy Latex and `.()`
27. **The module's own prose must agree with itself** — capability claims, one bug-report URL, `>` not `|` in `description: main:`, distinct dataset descriptions
28. **Seeding the RNG must not outlive the function that did it** — one R process per jamovi session, so a bare `set.seed()` leaves the *next* analysis resampling from a fixed stream; `withr::local_seed()`
29. **Nothing may be derived from which analyses a module holds today**: a parked analysis makes unused-Import and test readings lie
30. **The official process (dev.jamovi.org)** covers library requirements, dependency license alternatives, the `datasets:` contract, side-load limits, submission and updates.
31. **Learning from external audits**: all 35 jYS findings plus the reported export repair;
    row identity, complete cache dependencies, metric provenance, survival design and lifecycle
    checks. Reported external fixes/test counts are not local verification.

**Tooling that goes with it:**
- `tools/check_state_guards.py` — exits 1 on any unguarded `image$state` read
- `tools/theme_safe_html.py` — the dark-theme transform (idempotent; `--apply` to write)
- `tests/testthat/test-zzz-results-rendering-contract.R` — the same rules as tests
- `tests/testthat/test-zzz-column-formats.R` — §21 as a test; fails on a shipped malformed
  `format:` and reports the unshipped count as promotion debt
- `tools/release_gate.py` — `check_sentinel_insert` (§13, FAIL), `check_description_newlines`,
  `check_issue_urls`, `check_dataset_descriptions` (§27, and the §30 `datasets:` contract),
  `check_license` (§30 recognizes OSL-3.0 alternatives and flags unresolved AGPL declarations),
  `check_artifacts` (`*.jmo`, `*.tar.gz`, `build/`, `dist/`), and `check_news`, which mirrors the
  release workflow's own version cascade rather than warning on dev builds it never publishes
- `tools/test_release_gate.py` — self-check that the §30 gate rules fire on a module breaking each one
- `tools/release_gate.py` — implemented static checks; FAILs on a shipped hit and prints
  the rest as `promotion debt`. Includes `check_column_formats` (§21), `check_fabricated_stats` (§20),
  `check_state_payload` (direct & indirect **FAIL**, §17, with a measured `# state-payload:` waiver),
  `check_requires_data` (missing & surplus **FAIL**, §15), `check_refs` (dangling, incomplete, and
  missing `url` **FAIL**, §1), `check_todo_comments` (**FAIL**, §18), `check_i18n_padding` (whole
  literals across quotes/escapes/helpers **FAIL**, §9), `check_i18n_braced_escape` (**FAIL** since
  2026-12-17, §9), `check_i18n_po_formats` (**FAIL**, §9), `check_i18n_catalog_scope` (unused
  `catalog.pot` msgids, missing shipped `R/*.R` `.()` strings, and `.po`/`inst/i18n/*.json` sync, §9),
  `check_i18n_umbrella_sync` (module translations the next regeneration would overwrite, §9),
  `check_text_number_cells` (**FAIL** since 2026-12-05, §6), `check_min_app` (**FAIL** on non-3-part
  semver `minApp` floats, `ggforce >= 0.5.0` under `minApp < 28.0.0`, and File/Text below floor, §30),
  `check_menu_icons` (§30), `check_notice_channels` (§13, recognises `.renderNativeNotices()`),
  `check_i18n_splices` (§9), `check_control_sentencecase` (§12), and extended `check_label_notation`
  (R package names incl. `easyalluvial`/`RColorBrewer`, `theme_*`, unaccented `Cramer's V`, §12)
- `jamovi_external_audit_learning_guide.md` — per-finding coverage map and test recipes;
  explicitly records what the generic gates cannot prove, including `clearWith` completeness,
  numerical encodings, row mapping and saved-file/export behaviour
- `tools/promotion_screen.py` — ranks the 331 dev/test analyses; its `conventions` penalty is the
  §24 debt, so an analysis carrying it scores lower as a promotion candidate

---

## Specialized Guides (By Topic)

### File-Specific Guides

#### `jamovi_a_yaml_guide.md` - Analysis Definition (.a.yaml)
- Option types and properties
- Default values
- Descriptions for R and jamovi
- Variable selectors
- List options
- `File` option (jamovi 28.3+): no default, `extensions` is a browser filter only

#### `jamovi_b_R_guide.md` - Backend Implementation (.b.R)
- R6 class structure
- .init() and .run() methods
- Private vs public methods
- Helper function patterns
- Data access patterns
- Reading a `File` option (validation, untrusted input)
- `Text` content: `setContent()`, markdown escaping (`.mdEscape()`)

#### `jamovi_r_yaml_guide.md` - Results Definition (.r.yaml)
- Output types (Table, Image, Html, Text, Preformatted)
- `Text` result (jamovi 28.3+): keys, markdown subset, escaping, testing
- Column definitions
- clearWith dependencies
- Visibility rules

#### `jamovi_u_yaml_guide.md` - User Interface (.u.yaml)
- UI control types
- `FileSelector` (generated for `File` options)
- Layout organization
- VariableSupplier patterns
- Enable/visible conditions

### Feature-Specific Guides

#### `jamovi_tables_guide.md` - Table Output
- Table definitions in .r.yaml
- Populating tables in .b.R
- addRow() and setRow() methods
- Column formatting
- Nested tables

#### `jamovi_plots_guide.md` - Plot/Image Output
- Plot state management
- renderFun implementation
- ggtheme integration
- State serialization for plots
- Multiple plot types
- `mode: vector` (SVG, jamovi 28.3+): when to use it and when not

#### `jamovi_notices_guide.md` - User Notices
- jmvcore::Notice API
- NoticeType (ERROR, STRONG_WARNING, WARNING, INFO)
- Positioning strategies
- Single-line content requirement
- Clinical profile notices
- Which text renderer: Notice, `setNote`, Html or Text

#### `jamovi_formula_guide.md` - Statistical Formulas
- Building R formulas from options
- jmvcore::composeTerm() usage
- jmvcore::composeTerms() usage
- Model terms handling
- Full-factorial generation

#### `jamovi_js_guide.md` - Custom JavaScript
- When to use JavaScript
- Event handling
- Dynamic UI updates
- Custom control behavior

#### `jamovi_actions_guide.md` - UI Actions & Events
- onChange events
- UI state updates
- Conditional option visibility
- Custom validation

#### `jamovi_i18n_guide.md` - Internationalization (i18n)
- **Created:** 2026-01-31
- **Source:** jamovi i18n API documentation (dev.jamovi.org)
- Translation architecture and workflow
- Marking strings with `.()` function
- Working with .po and .pot files
- jmvtools translation commands
- Turkish medical terminology glossary
- Clinical pathology translation guidelines
- Weblate integration for collaborative translation
- Complete i18n implementation examples

**Use this guide for:**
- Adding multilingual support to jamovi modules
- Preparing Turkish translations for clinical users
- Setting up translation catalogs (.po files)
- Implementing gettext best practices
- Translating medical and statistical terminology
- Integrating with Weblate translation platform

---

## How to Use These Guides

### Workflow

```
0. Setting up or updating the toolchain (jamovi, jmvtools, jmvcore)?
   → Read: jamovi_module_patterns_guide.md > Installing Current jmvtools and jmvcore

1. Starting new analysis?
   → Read: jamovi_module_patterns_guide.md (overview)
   → Then: jamovi_a_yaml_guide.md + jamovi_u_yaml_guide.md (define interface)

2. Implementing backend logic?
   → Read: jamovi_b_R_guide.md (R6 class patterns)
   → Reference: jamovi_module_patterns_guide.md > Data Handling section

3. Adding table output?
   → Read: jamovi_r_yaml_guide.md (define structure)
   → Read: jamovi_tables_guide.md (populate data)

4. Adding plot output?
   → Read: jamovi_plots_guide.md (state management critical!)
   → Reference: jamovi_module_patterns_guide.md > State Management section

5. Adding user notices?
   → Read: jamovi_notices_guide.md (API usage)
   → Reference: jamovi_module_patterns_guide.md > Best Practices

6. Building statistical models?
   → Read: jamovi_formula_guide.md (formula patterns)
   → Reference: jmvbaseR example implementations
```

### Quick Reference: Common Problems & Solutions

| Problem | Guide to Consult | Section |
|---------|------------------|---------|
| Non-CRAN dependency: `Imports` vs `Remotes`, install fails/redundant | `jamovi_module_patterns_guide.md` | DESCRIPTION: Dependencies |
| Plot doesn't update when options change | `jamovi_module_patterns_guide.md` | State Management |
| `dplyr::pull()` error on plot data | `jamovi_module_patterns_guide.md` | State Serialization |
| Variable names with spaces/special chars | `jamovi_module_patterns_guide.md` | Data Handling |
| Formula building for regression/ANOVA | `jamovi_formula_guide.md` | All |
| "Cannot add bindings to locked environment" | `jamovi_module_patterns_guide.md` | State Management |
| Notice content with line breaks | `jamovi_notices_guide.md` | Content Rules |
| Table not populating | `jamovi_tables_guide.md` | Populate section |
| UI options not appearing | `jamovi_u_yaml_guide.md` | Control Types |
| Translations not appearing | `jamovi_i18n_guide.md` | Troubleshooting |
| Strings not being extracted to .po | `jamovi_i18n_guide.md` | Marking Strings |
| `self` scope issues with `.()` | `jamovi_i18n_guide.md` | Advanced Patterns |
| Installing/updating jamovi, jmvtools, jmvcore | `jamovi_module_patterns_guide.md` | [Installing Current jmvtools and jmvcore](jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore) |
| `'OptionFile'` / `'Text' is not an exported object from 'namespace:jmvcore'` | `jamovi_module_patterns_guide.md` | [Testing Under CRAN jmvcore](jamovi_module_patterns_guide.md#testing-under-cran-jmvcore) |
| `prepare()`: "This module requires a newer version of jamovi (minApp ...)" | `jamovi_module_patterns_guide.md` | [Version Gating: minApp](jamovi_module_patterns_guide.md#version-gating-minapp) |
| Analysis must read a user file (CSV/TXT) | `jamovi_b_R_guide.md` | [Reading a `File` Option](jamovi_b_R_guide.md#reading-a-file-option-jamovi-283) |
| "The file '...' needs to be re-selected" | `jamovi_a_yaml_guide.md` | [`File` (jamovi 28.3+)](jamovi_a_yaml_guide.md#file-jamovi-283) |
| Narrative text: Html or Text? | `jamovi_notices_guide.md` | [Which Text Renderer?](jamovi_notices_guide.md#which-text-renderer-notice-setnote-html-or-text) |
| Asterisks or underscores vanish in `Text` output | `jamovi_b_R_guide.md` | [Text Content Population](jamovi_b_R_guide.md#text-content-population-jamovi-283) |
| Plot blurry on hi-res screens / SVG output huge | `jamovi_plots_guide.md` | [Rendering Mode](jamovi_plots_guide.md#rendering-mode-raster-vs-vector-jamovi-283) |

---

## Guide Maintenance

### When to Update Guides

- ✅ New pattern discovered from example modules
- ✅ Solution found for recurring problem
- ✅ jamovi API changes
- ✅ Best practice emerges from production use

### How to Update

1. Update the relevant `*_guide.md` file
2. Add changelog entry at top of guide
3. Cross-reference from `jamovi_module_patterns_guide.md` if widely applicable
4. Update this README_GUIDES.md index if new guide created

### Guide Template

New guides should follow this structure:

```markdown
# Guide Title

**Created:** YYYY-MM-DD
**Last Updated:** YYYY-MM-DD
**Purpose:** One-sentence description

## When to Use This Guide

[Specific scenarios]

## Core Concepts

[Main patterns/concepts]

## Examples

[Code examples from jmvbaseR or ClinicoPath]

## Common Pitfalls

[What NOT to do]

## References

[Links to official docs, example code]
```

---

## References

- **jmvbaseR Example Module:** `/Users/serdarbalci/Documents/GitHub/jmvbaseR`
- **Official jamovi Documentation:** `./development-documentations-dev.jamovi.org-master/`
  (an old snapshot of the Rmd sources; the verbatim `.md` pages `api_*.md` (svg, option-action, option-file, image, text, notice, option-terms/group/output, ...), `misc_updates.md` and `tuts0111`-`tuts0112`, `tuts02xx`, `tuts03xx` were vendored from upstream commit `7145eb8` on 2026-11-09 (`api_option-color.md` from `22489b0` on 2026-12-01; `api_module-icons.md` and the refreshed `misc_updates.md` from `1ccf514` on 2026-12-20); the 2026-12-23 reference sweep (`5205396`, vendored 2027-01-01) added `api_analysis-definition.md`, `api_array.md`, `api_group.md`, `api_image.md`, `api_notice.md` (rewritten), `api_option-group.md`, `api_option-terms.md`, `api_option-variable.md`, `api_option-variables.md`, `api_options-api.md`, `api_output.md`, `api_results-definition.md`, `api_table.md`, `api_ui-definition.md` and `ui_basecontrol/label/listbox/optioncontrol/radiobutton/supplier/targetlayoutbox/termlabel/textbox/variablelabel/variablesupplier.md`; these `.md` pages supersede the same-named `.Rmd` files and are newer than the `*.Rmd` files; the old `condensed_*.md` notes are in `_superseded/`; live docs are at [dev.jamovi.org](https://dev.jamovi.org))
- **ClinicoPath Examples:** This repository (`R/*.b.R`, `jamovi/*.yaml`)

---

**Last Updated:** 2026-10-08

**Recent additions:**
- 2026-10-10: external jYS audit learning - 35 findings reconciled with the remediation account;
  cache transitions, row identity, metric provenance, survival design and restoration/export recipes;
  see `jamovi_external_audit_learning_guide.md` and library review guide §31
- 2026-10-08: docs sync (`jamovi_docs_sync_2026-10.md`) - `setSize2` (2.7.16), `weightsSupport`, upstream `type: Notice` docs vs our empirical result, 28.4-28.8 release notes (see `jamovi_module_patterns_guide.md` → "Later Releases")
- 2026-11-09: docs sync (`jamovi_docs_sync_2026-11.md`) - per-feature `minApp` now File 28.4 / Text 28.11 (were both 28.3), Action `openExternal` (28.4) and `export` (28.7) documented, `Svg` results element documented, Image `mode`/`setMode` (older jamovi ignores `mode`)
- 2026-09-19: jamovi 28.3 / jmvtools 28.3.1 - `File` option, `Text` result (markdown), Image `mode: vector`; installing current jmvtools and jmvcore, `minApp` gating and CRAN-jmvcore test guards (see `jamovi_module_patterns_guide.md` → "jamovi 28.3 Features")
- 2026-06-22: Documented jmvtools DESCRIPTION `Imports`/`Remotes` behavior - a package may now appear in both fields; jmvtools suppresses the CRAN-mirror download of an import when it also appears in `Remotes` (see `jamovi_module_patterns_guide.md` → "DESCRIPTION: Dependencies")
- 2026-01-31: Added `jamovi_i18n_guide.md` - Comprehensive internationalization guide
