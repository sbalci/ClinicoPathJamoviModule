# jamovi docs sync - 2026-12

> Updated 2026-12-20 (manual run): the 2026-12-01 run covered the dev docs only; this update adds the dev docs changes up to `1ccf514`, jmvtools 29.3 and the new section "jmv upstream changes" at the end. The text below that section is the 2026-12-01 content, unchanged.

Run date 2026-12-01 (previous: `jamovi_docs_sync_2026-11.md`). Unattended run; reading taken: compare upstream `jamovi/dev.jamovi.org` HEAD against the last vendoring (`7145eb8`, 2026-10-13), plus jmvtools, then fix guide text only.

Method: fresh `git clone` of `jamovi/dev.jamovi.org` (HEAD `22489b0`, 2026-11-10) and `jamovi/jmvtools` (HEAD `dd06648`, Version 28.17, 2026-11-05) from the computer shell. `jamovi.org/releases` was not reachable (HTTP 000) and a web search found nothing newer, so release notes after 28.17 are **unchecked**. jmvcore is not a standalone repo; not checked.

## Upstream changes since last run (7145eb8..22489b0, 4 files, 2 commits)

| Date | Commit | Change |
|------|--------|--------|
| 2026-11-10 | `c65a287` | New page `api/option-color` (**`Color` option**, UI control `ColorPicker`); row added to `api/analysis-definition` option-type table and to the sidebar menu |
| 2026-11-10 | `275a063` | `resources/misc/updates`: "November 2026 - Color Option" entry |

Key facts of the new page: available in jamovi **28.14+** (`minApp: 28.14.0`); compiling needs **jmvtools 28.17+** (older ones reject `Color` as unknown type); `default` is a quoted `#rrggbb` (omitted = `#000000`); R value is a lowercase `#rrggbb` string; from R, any R colour name, `#rgb` or code without `#` is also accepted and normalised; alpha is rejected; analysis reruns only after the user settles on a colour. jmvtools 28.17 matches: `Color` in `analysisschema.yaml`/`optionschemas.yaml` (`default` pattern `^#[0-9a-fA-F]{6}$`) and `uicompiler.js` (creates a `ColorPicker`). No page removed or renamed. No other changes to option/result types.

## Contradictions with our guides

| # | Our guides said | Upstream now | Fix |
|---|-----------------|--------------|-----|
| 1 | "28.14 adds a colour analysis option; no developer-facing change" (patterns guide, Later Releases table) | It is a developer-facing option type, `Color`, documented 2026-11-10 | Row rewritten; new row for the option |
| 2 | Option-type lists had no `Color`; `ColorPicker` absent from the UI control list | Both exist | Added `Color` section in a.yaml guide, `ColorPicker` in u.yaml guide, feature table row + minApp row in patterns guide |

No contradictions found for `File`, `Text`, `Svg`, Action types or Image `mode` versus the 2026-11 state.

## Files changed (text only, not committed)

- New: `development-documentations-dev.jamovi.org-master/api_option-color.md` (verbatim, provenance comment). Refreshed: `misc_updates.md` (now includes the November 2026 entry).
- Guides: `vignettes/jamovi_a_yaml_guide.md` (new "Color Input Type" section; minApp sentence mentions 28.14), `jamovi_u_yaml_guide.md` (ColorPicker in input components), `jamovi_module_patterns_guide.md` (feature table, minApp table + sentence, Later Releases table), `README_GUIDES.md` (vendoring note). The same edits were applied to the copies in `.claude/skills/audit-module/guides/`.
- Not touched: `api_analysis-definition.Rmd` (old Rmd snapshot, lacks the new `Color` table row; the verbatim `.md` pages are the current source). No `.claude/commands` or skill descriptions changed, so `build_playbook_index.py` was not run.

## Open items / recommendations (not done)

1. Carried over from 2026-11 and still open: `tools/release_gate.py` `check_min_app()` uses 28.3.0 for both File and Text (docs: 28.4 / 28.11), and `CLAUDE.md` ~line 464 says the same. Suggest also teaching the gate `Color` -> 28.14.0.
2. Product decision: `Color` could replace `List`-based colour pickers (e.g. plot fill, highlight colours in `jjstatsplot`-style functions), but it forces module-wide `minApp: 28.14.0` and jmvtools >= 28.17 to build. `minApp` was not changed.
3. Re-test `type: Notice` with jmvtools 28.17 (open since 2026-10; the `api/notice` page is still ahead of the compiler schema as far as last checked; not re-run this month).
4. Whether the `Text` 28.11 bump is real remains unverified (see 2026-11 report).
5. Release notes after jamovi 28.17 were not reachable this run; re-check next month.
6. The working tree has many unrelated uncommitted changes; review `git diff -- vignettes .claude development-documentations-dev.jamovi.org-master` separately.


## Update 2026-12-20: dev.jamovi.org `22489b0..1ccf514` (3 commits, 5 files)

| Date | Commit | Change |
|------|--------|--------|
| 2026-12-17 / 12-19 | `116f03c`, `b6d4e8d`, `1ccf514` | New page `api/module-icons` (**`menuIcons`** in `0000.yaml`, jamovi **28.21+**, no `minApp` needed); `menuIcons` row in `api/module-definition`; link from the `menuGroup` row of `api/analysis-definition`; sidebar entry; "December 2026 - Module Icons" in `resources/misc/updates` |

Our guides already documented `menuIcons` (2026-12-05 jjstatsplot finding, review guide section 30) and agree with upstream on the key points (exact `menuGroup` match, no `minApp`, `viewBox="0 0 74 44"`). New details added: `icons/` subfolder is fine, palettes for the Analyses and Plots ribbons, "Other plots" menu keeps the generic icon, build error cases. Contradiction found: none (our `jamovi/icon.svg` is a convention, now stated as such). jmvtools: HEAD `a83b738`, **Version 29.3** (2026-12-20); `jamovi-compiler` additions since 28.17 (not on dev.jamovi.org yet): `menuIcons` copy and validation, `jamovi/docs/` copied into the module, `addonFor` as an object with `interfaceVersion`/`versions` plus `jmvcore::runAddon()` generated code, a `jamovi` UI API module (`import { FormatDef } from 'jamovi'`, needs jamovi 29+), `jmc --install <git url> [--ref] [--subdir]`, and `NEVER_INSTALL` (jmv, devtools, testthat... are never installed into a module). `jamovi.org` release notes still unchecked (not reachable earlier; no WebFetch of release pages this run).

## jmv upstream changes

jmv upstream commit: f108f51ea718aa80b5eb653dfe294a8d1ad9653c

- **Version:** jmv **29.0** (`DESCRIPTION` and `jamovi/0000.yaml`, 2026-12-17, commit "Version 29"); was 2.8.0 on the old `master`. `jms` unchanged (`'1.0'`), **`minApp` unchanged**. No NEWS file change. Default branch confirmed with `git ls-remote --symref upstream HEAD`: `main`.
- **Fork state:** updated. Working tree was clean, folder connected, delete permission granted. `git fetch upstream --tags`, then `git fetch upstream main:main` created local `main` at `f108f51` (identical to `upstream/main`), tracking `upstream/main`; `git switch main` done, so **`main` is now checked out**. Before: `master` at `7704a3a` (left untouched, as is `new-features`). Starting point OLD for this review: `b8c0e99` (merge-base of `master` and `main`; no earlier report had a `jmv upstream commit` line). Next run should start from `f108f51`. Note: `git status` in the fork now shows ` M jamovi/i18n` (submodule pointer differs from the checkout; not touched, probably needs `git submodule update`). No `.lock` files.
- **Range:** 186 commits, 149 files, +16452/-6032. Mostly Aug 2026 (help docs, validation) and 2026-11-25..12-17 (a bug-fix and test sweep by Ravi Selker).

### Findings (commit, example file)

1. **Help documents** `jamovi/docs/<analysis>.md`, `topics/*.md`, `index.md` (`5e46409`..`1d05ed4`, moved from `help/` in `0baf4ea`; refreshed `c2eb3db`, `f18a7e6`). 30 files; Overview / When to use / Assumptions / Options / Output / References; LaTeX effect-size formulas (`4357381`), package citations (`2c84403`). Example: `jamovi/docs/ttestis.md`. jmvtools 29.x copies them into the module. No dev.jamovi.org page yet.
2. **Notices:** `setAnalysisNotice()` honours `name`/`type` (`f18f9a8`, `R/utils.R`); lavaan and modification-index notices are `WARNING` (`413084a`, `cba06a6`, `R/cfa.b.R`); singularity notice renamed `singularityWarning`.
3. **Option and result changes:** new `freqTotal`, `freqGroupTotals`, `freqPc`, `freqCumPc` (`25b02ca`, `descriptives.a.yaml`/`.u.yaml`); removed `barCounts` (`61e9775`), logRegBin Box-Tidwell/Cook's (`eb26af4`); `efa.r.yaml` +200 lines (results synced with `pca`, `f4bb402`); `proptest2.a.yaml` test value limited to 0-1 (`09deba9`); explicit `visible:` spelling (`2205dcf`).
4. **clearWith / visible hygiene:** `anovarm.r.yaml` clearWith reduced to existing options (`8c45ba8`); `logregbin.r.yaml` `visible:` includes `pseudoR2:r2t` (`365cae1`).
5. **i18n:** whole-phrase translation instead of concatenation (`9135c9e`, `3a74612`, `9f409b2`, `cfb6509`), sentence-case titles (`aa9f3bb`), accents (`37f865d`, `03a138f`); "Updated i18n" commits (`550eb52`).
6. **Dependencies dropped:** `multcomp`, `vcdExtra`, `GGally`, `ROCR`, `Hmisc`, `semPlot` (`da2cacb`, `cb77252`, `59327fb`, `5c4e68a`, `f108fec`, `68634f0`); added `reshape2`, `rlang` (`ccfc958`).
7. **State and globals:** contrasts set on factors, not globally (`2df509a`, `ce0256b`, `11d5782`); `emmeans` options restored (`2ba9d87`); PCA/EFA reuse the parallel-analysis simulation (`ace84d1`).
8. **Validation:** one check per analysis in a shared helper (`e799e3a`, `5d2df6e`, `92d0269`, `8e90837`); unused data checks removed (`816ddd4`).
9. **Tests:** testthat edition 3 (`d56807b`), behaviour-named tests per analysis against references (`1cf0086` ... `7e6e6da`), helpers `cellValue()` and `expectRenders()` in `tests/testthat/helper-results.R` (`cb6a765`, `9c786b6`). Example: `tests/testthat/testttestis.R`.
10. **CI:** weekly cron on `main`, cancel superseded runs, 20-minute timeout, `actions/checkout@v7` (`69d917f`, `e98f7f1`, `28caa1f`, `d30c460`, `85b39f6`).
11. **Statistical fixes worth knowing** (no pattern change): weighted quantiles/median/ROC (`5c4e68a`, `82c53bf`, `5c65fc9`), VIF shown unrooted with factors (`700b99f`, `76c87c2`), pseudo-R2 uses correct n (`0719a36`, `127e7b8`), Cohen's d CI full precision (`9dbd826`).
12. **New analyses:** none. **Deprecated patterns:** global `options(contrasts=)`, `tidyverse` NA filtering (`ddb043d`), packages in item 6.

## Guide changes this update (text only, not committed)

- New vendored page `api_module-icons.md`; refreshed `misc_updates.md` (now includes December 2026), both with `1ccf514` provenance.
- `jamovi_module_patterns_guide.md`: `menuIcons` bullet extended with the upstream rules; Later Releases rows for 28.21 and jmv 29.0; new section "jmv 29.0 patterns".
- `jamovi_notices_guide.md`: "Notice names and types (jmv 29.0)". `jamovi_library_review_guide.md` section 30: upstream-documented line. `README_GUIDES.md`: vendoring note. Same four guides and README copied to `.claude/skills/audit-module/guides/`.
- No command or skill description changed, so `build_playbook_index.py` was not run. No `.h.R`/`.Rd`, `minApp` or code touched.

## Open items / recommendations (not done; need a decision)

1. Check our own `setAnalysisNotice`-style helpers for jmv's old bug (ignored `name`/`type`, duplicate notice names): a sweep of `R/utils*.R` in the umbrella and siblings.
2. Consider testthat edition 3 plus `helper-results.R`-style helpers (`cellValue`, `expectRenders`) in our `tests/`; jmv found edition 2 hid small-p errors.
3. Consider help documents under `jamovi/docs/` for ClinicoPath analyses; it is undocumented upstream, so adopt only as an experiment.
4. Review the dependency list of our modules against jmv's pattern (drop packages used for one helper); needs a per-module check.
5. Carried over: `tools/release_gate.py` `check_min_app()` 28.3.0 for File/Text vs docs 28.4/28.11, `Color` -> 28.14.0, Notice-type retest with jmvtools 29.3, and the `Color` product decision (items 1-4 of the 2026-12-01 list above). `check_menu_icons` could accept `icons/` subfolders.
6. jmv fork: `jamovi/i18n` shows modified (submodule); run `git submodule update` yourself if wanted. Local `master` is stale and can be deleted by you when no longer needed.
