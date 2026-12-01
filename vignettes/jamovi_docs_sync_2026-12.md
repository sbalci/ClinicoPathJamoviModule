# jamovi docs sync - 2026-12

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
