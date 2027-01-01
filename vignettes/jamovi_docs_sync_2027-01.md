# jamovi docs sync - 2027-01

Run date 2027-01-01 (previous: `jamovi_docs_sync_2026-12.md`, last updated 2026-12-20). Unattended scheduled run. Reading taken: compare `jamovi/dev.jamovi.org` HEAD against the last vendoring (`1ccf514`), jmvtools HEAD, and jmv `main` against the recorded `f108f51`; fix guide text only.

Method: fresh `git clone` of `jamovi/dev.jamovi.org` (HEAD `5205396`, 2026-12-23) and `jamovi/jmvtools` (HEAD `a83b738`, Version 29.3, 2026-12-20) into scratch space; the local `dev.jamovi.org` folder is an old clone (`07352e9`, 2026-10-07) and was left alone. Release notes were checked in a follow-up on 2027-01-01 (section "jamovi release notes and jmvcore" below). jmvcore and jamovi-compiler live in the `jamovi/jamovi` monorepo (shallow clone HEAD `72cd921`, 2027-01-01), not in a standalone repo.

## Upstream changes since last run (dev.jamovi.org `1ccf514..5205396`, 41 files, 13 commits, all 2026-12-20..23)

No new pages, no removed pages, no new option or result types. The whole change is a **reference-correction sweep** that reconciled the API and UI reference with jmv's real behaviour (PRs #29, #31, #32 by Ravi Selker and a contributor):

| Area | Was | Now |
|------|-----|-----|
| `api/notice` | `type: Notice` in `.r.yaml`, `setContent()`, `setType()` | "Notices aren't defined in the `.r.yaml` file"; created in R with `insert()`; methods `setContent()` and `set(type, content)`; `ERROR` if no type |
| `api/option-group` | UI container with `items` | combines several values into one option: `elements`, R value is a named list; mostly the `template` of an `Array` option |
| `api/array` | `items:` template | `template:`; `items: (option)` binds one element per option value |
| `api/image` | `renderFun` must `print()` the plot | return the plot object (`ggtheme`, `return(p)`); `return(TRUE)` if drawn internally; `FALSE` if nothing to draw; `requiresData` keeps `self$data` available; state must be small |
| `api/option-variable(s)` | `permitted: [continuous, ordinal...]`, `rejectInf` default `true`, empty `Variables` = `character(0)` | `permitted: [numeric, factor, id]` (default `[numeric, factor]`), `suggested` = measure types, `rejectInf` default `false`, empty = `NULL`; `rejectMissing` removed |
| `api/options-api` | `self$options$as.list()`, option `title` | both removed |
| `api/output` | `measureType` incl. `id`; `setValues(values, index, key)` | `continuous`/`nominal`/`ordinal`; `setValues(values, key, index)`; `setTitle`/`setDescription` take `index` only |
| `api/analysis-definition`, `results-definition`, `ui-definition` | `jas '1.0'`, `jrs '1.0'`, `jus '2.0'` | `'1.2'`, `'1.1'`, `'3.0'`; `compilerMode` not "default aggressive"; `events` not needed with `jus 3.0` |
| `api/table` | - | always name `rowKey`/`rowNo`; `columns: []` allowed |
| `ui/listbox` | bound to `List`/`NMXList` | needs `template` or `columns`; shows `Terms`, `Array`, `Variable(s)`, `Pairs` |
| `ui/supplier`, `targetlayoutbox`, `termlabel`, `variablelabel`, `variablesupplier` | decorative examples | `children` required; `Supplier` needs a `_updated` JS handler; labels are `ListBox` templates |
| `ui/textbox` | `inputPattern`, format optional | `format` **required**, `inputPattern` removed |
| Tutorials (14 pages), cheat sheet | - | corrected examples (timeout, Image, plot themes, state, input checks); `hypothesis` option in the t-test tutorial |

Verification against the compiler: jamovi-compiler in jmvtools **29.3** (HEAD unchanged since 2026-12-20) still has no `Notice` in its results enum (`Table, Group, Array, Image, Preformatted, Text, Html, Svg, State, Property, Output, Notification, Action`), accepts `jus` 1.0-4.0, and **rejects** `inputPattern` ("no longer supported"), so upstream docs now match the compiler on both points. jmvtools: no new commits; no new option/result types or `minApp` changes found.

## Contradictions with our guides

| # | Our guides said | Upstream now | Fix |
|---|-----------------|--------------|-----|
| 1 | u.yaml guide recommended `inputPattern` on `TextBox` (2 examples) | removed; compiler rejects it; `format` required | replaced with `format: number`; none of our `.u.yaml` use `inputPattern` (checked) |
| 2 | patterns guide table: `api/notice` "contradicts our empirical result" | page corrected; agrees with us | row rewritten; notices guide marks the 2026-10-08 remark resolved |
| 3 | a.yaml guide: `Variables` gives a vector; no `rejectInf`/`permitted` detail | empty = `NULL`; defaults given | properties updated |
| 4 | patterns guide example `jus: '2.0'` | `'3.0'` for new analyses (we have 369 `3.0`, 21 `2.0`) | example changed |
| 5 | plots guide showed only `print(plot); return(TRUE)` | returning the plot is now the documented form | note added, no migration needed |
| 6 | r.yaml guide: `Output` `measureType` list | `id` dropped from docs | noted; plus new "reference corrections" section (Notice, `Array template`) |
| 7 | a.yaml guide had no `Group` option / `Array template` explanation | documented | section added |

Our `jas '1.2'` / `jrs '1.1'` usage already matched.

## jmv upstream changes

jmv upstream commit: d068cbc76a87c4b3ef581d05dfec4ebb70201332

- **Version:** jmv **29.0** (`DESCRIPTION`, `jamovi/0000.yaml`, unchanged); `jms: '1.0'`, `minApp: 1.0.8` unchanged. No NEWS change.
- **Fork state:** updated. Default branch confirmed `main` (`git ls-remote --symref upstream HEAD`). Folder connected and writable, delete permission granted, clean tree (`--ignore-submodules=all`). `git fetch upstream --tags`, then `git merge --ff-only upstream/main`: **`f108f51` -> `d068cbc`** (fast-forward, 3 files). `main` is checked out and tracks `upstream/main`. `master` (`7704a3a`) and other branches untouched; no `.lock` files; `jamovi/i18n` not touched (still shows as modified submodule pointer; leave as is). Next run should start from `d068cbc`.
- **Range reviewed** (OLD `f108f51`, from the 2026-12 report): 2 commits, 2026-12-30, 3 files, +38/-21.

### Findings (commit, example file)

1. **`proptestn.events.js`: ratios follow levels** (`7987454`, `jamovi/js/proptestn.events.js`). The `ratio` option is only a list of numbers, so the handler now remembers each ratio per level `importValue` (a `Map` in `context._ratioOf`, shown levels in `context._shown`), so a level that is filtered out gets its ratio back when it returns and renamed levels keep theirs; state is reset in `onChange_var`. Pattern for any `.events.js` that rebuilds a `ListBox`/`Array` from `requestData('column', {properties:['levels']})`: key stored values by `importValue`, not by position or label.
2. **Help text:** KMO now cites Kaiser & Rice (1974) in `jamovi/docs/efa.md` and `pca.md` (`d068cbc`); no pattern change (help documents already described in the 2026-12 report).
3. No change to `*.a.yaml`, `*.r.yaml`, `*.u.yaml`, `R/`, `tests/`, dependencies, or CI in this range. No new analyses, nothing deprecated.

## jamovi release notes and jmvcore (checked 2027-01-01)

Source: <https://www.jamovi.org/releases.html> (read through WebFetch; the shell cannot reach jamovi.org) and `git log` of the `jamovi/jamovi` monorepo.

- **Releases:** 28.1 (2026-07-28) to **28.25 (2026-12-27)**; latest 2.7.x is 2.7.41 (2026-10-21). Developer-relevant entries, all already in our guides: 28.3 `File` option and `Text` results element; 28.4 open-external-file support; 28.7 export support; 28.14 colour option. Everything after 28.14 is listed as "General bug-fixes and improvements" (28.17, 28.18, 28.19, 28.21, 28.23, 28.25), except 28.11 ("Markdown copy, clipboard"). The notes never mention jmvtools or jmvcore. **jamovi itself is still 28.x; jmv and jmvtools use 29.x numbering** (jmvtools 29.3 notes say the `jamovi` UI API needs "jamovi 29+", which is not released yet).
- **Discrepancy to keep open:** the release notes list the `Text` results element in **28.3**, while the dev docs page says 28.11 (our guides follow the docs page). The release notes do not settle it; keep `minApp` as is.
- **jmvcore** (`jmvcore/DESCRIPTION` still says Version 28.3): changes since 2026-11 that touch modules:
  - `6502c2a`, `72cd921` (2027-01-01): data-bindings in `.yaml` (`visible: (...)`, `enable:`, `items: (...)`) are now evaluated with a **whitelist** of functions: `( ! && || & | == != < <= > >= %in% * [ [[ c length is.null min unique as.numeric strsplit` plus `levels()`. Expressions using anything else (`sum`, `nchar`, `is.na`, ...) may stop working once this ships. A scan of our `jamovi/*.yaml` parenthesised `visible`/`enable`/`items`/`default`/`template` lines found **no function outside the whitelist** (heuristic scan, single-line expressions only). Example: `jmvcore/R/options.R` `bindingFunctions()`.
  - `62066ff` (2026-12-24): fix for setting `Output` titles and descriptions by key (the 2026-12-23 docs corrected the `setTitle`/`setDescription` signature to match); `0df3495` stale outputs when a variable changes; `ebe0482` stale table footnotes; `1d95e11` table rows added in linear time; `5d20e5b` `as.formula()` allows distribution functions; `5702793` migration from deprecated ggplot2 arguments.
  - Module API: `f1db386` module icons (2026-11-28), `9ce1e1f` menu icons on the plots tab (2026-12-17, 28.22); compiler `146d3ac` git-url handling, `52a92bf` duplicate data excluded.
- **Recommendation (not done):** keep `visible`/`enable` expressions to the whitelist above; add a check to `tools/release_gate.py` (the bindings scan is a 20-line script).

## Local dev.jamovi.org clone

At your request the clone `.../GitHub/dev.jamovi.org` was fast-forwarded from `07352e9` (2026-10-07) to `5205396` (2026-12-23) with `git fetch https://github.com/jamovi/dev.jamovi.org.git main` and `git merge --ff-only FETCH_HEAD` (51 files). Its `origin` is your fork `ClinicoPath/dev.jamovi.org`, whose default branch is `master` (upstream's is `main`), so no `upstream` remote was used or added; local `master` is now 26 commits ahead of `origin/master` and nothing was pushed. Tree was clean; no lock files.

## Files changed (text only, not committed)

- Vendored `.md` pages (provenance `5205396`, fetched 2027-01-01) in `development-documentations-dev.jamovi.org-master/`: `api_{analysis-definition,array,group,image,notice,option-group,option-terms,option-variable,option-variables,options-api,output,results-definition,table,ui-definition}.md` and `ui_{basecontrol,label,listbox,optioncontrol,radiobutton,supplier,targetlayoutbox,termlabel,textbox,variablelabel,variablesupplier}.md` (the same-named `api_*.md` that already existed were overwritten with the corrected text; same-named `.Rmd` snapshots left as they are). `misc_updates.md` unchanged upstream. Tutorial pages were not re-vendored (listed above).
- Guides: `vignettes/jamovi_a_yaml_guide.md`, `jamovi_u_yaml_guide.md`, `jamovi_r_yaml_guide.md`, `jamovi_plots_guide.md`, `jamovi_notices_guide.md`, `jamovi_module_patterns_guide.md`, `README_GUIDES.md`; same seven copied to `.claude/skills/audit-module/guides/`. No `.claude/commands` or skill descriptions changed, so `build_playbook_index.py` was not run. No `.h.R`/`.Rd`, `minApp` or analysis code touched.

## Open items / recommendations (not done)

1. Carried over: `tools/release_gate.py` `check_min_app()` uses 28.3.0 for File and Text (docs: 28.4 / 28.11) and `CLAUDE.md` ~line 464 says the same; teach the gate `Color` -> 28.14.0.
2. Carried over: `Color` option product decision (module-wide `minApp: 28.14.0`); `menuIcons`; help documents under `jamovi/docs/`; testthat edition 3 helpers; dependency review (2026-12 report items 1-5).
3. New: 21 of our `.u.yaml` still use `jus: '2.0'`; compiler accepts it, no action needed. Optional sweep for `TextBox` controls without `format` (upstream now marks it required; the compiler apparently still accepts it, not re-tested).
4. New: sweep our `.events.js` files that rebuild lists from column levels for the positional-ratio bug fixed in jmv `7987454`.
5. Release notes are now checked (below); re-check next month. The local `dev.jamovi.org` clone was fast-forwarded on request, see below.
6. The working tree has many unrelated uncommitted changes; review `git diff -- vignettes .claude development-documentations-dev.jamovi.org-master` separately.
